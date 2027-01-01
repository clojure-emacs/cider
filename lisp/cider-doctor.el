;;; cider-doctor.el --- Diagnose a CIDER setup           -*- lexical-binding: t; -*-

;; Copyright © 2026  Bozhidar Batsov and CIDER contributors

;; Author: Bozhidar Batsov <bozhidar@batsov.dev>

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; `cider-doctor' runs a series of sanity checks against the current Emacs
;; setup and (when connected) the active nREPL session, then renders a
;; copy-pasteable report.  The intent is to catch the most common "CIDER
;; won't start" and "feature X is dead" problems without a round of
;; back-and-forth on the issue tracker.
;;
;; Checks come in two flavors:
;;
;; - offline: environment sanity that needs no connection (Emacs/CIDER
;;   versions, dependencies, build tools on PATH, byte-compile staleness,
;;   leftover obsolete config);
;; - online: connection health that reuses the compatibility checks already
;;   living in `cider-connection' and `cider-session'.

;;; Code:

(require 'seq)
(require 'subr-x)

(require 'cider-util)
(eval-when-compile (require 'lisp-mnt)) ; for the `lm-with-file' macro

;;; Check results
;;
;; A check returns a plist with these keys:
;;   :status  - one of `ok', `warn', `error', `info'
;;   :label   - short headline string
;;   :detail  - optional longer explanation: a string, or a list of lines
;;   :section - optional manual anchor (see `cider--manual-button')
;;   :hint    - optional one-line remediation string
;;
;; A check function returns either a single plist or a list of them.

(defconst cider-doctor--status-glyphs
  '((ok    . "✓")
    (warn  . "⚠")
    (error . "✗")
    (info  . "•"))
  "Mapping of check status to the glyph shown in the report.")

(defun cider-doctor--result (status label &rest keys)
  "Build a check result plist with STATUS and LABEL.
KEYS may include :detail, :section and :hint."
  (append (list :status status :label label) keys))

;;; Offline checks

(defun cider-doctor--check-emacs-version ()
  "Check that Emacs meets CIDER's minimum version."
  (if (version< emacs-version "28")
      (cider-doctor--result 'error
                            (format "Emacs %s is too old" emacs-version)
                            :detail "CIDER requires Emacs 28 or newer."
                            :section "basics/installation.html")
    (cider-doctor--result 'ok (format "Emacs %s" emacs-version))))

(defun cider-doctor--check-cider-version ()
  "Report CIDER's version and how it was installed."
  (cider-doctor--result 'info (format "CIDER %s" (cider--version))
                        :detail (if-let* ((dir (cider-doctor--library-dir "cider")))
                                    (format "loaded from %s" dir)
                                  "load path unknown")))

(defun cider-doctor--check-clojure-mode ()
  "Check which Clojure major mode is available.
Having both `clojure-mode' and `clojure-ts-mode' installed is fine, but
worth surfacing since it is a common source of confusion."
  (let ((cm (featurep 'clojure-mode))
        (cts (featurep 'clojure-ts-mode)))
    (cond
     ((and cm cts)
      (cider-doctor--result 'info "clojure-mode and clojure-ts-mode both loaded"
                            :detail "CIDER supports either; be sure your hooks target the mode you actually use."))
     (cm (cider-doctor--result 'ok "clojure-mode loaded"))
     (cts (cider-doctor--result 'ok "clojure-ts-mode loaded"))
     (t (cider-doctor--result 'error "No Clojure major mode loaded"
                              :detail "Install clojure-mode or clojure-ts-mode."
                              :section "basics/installation.html")))))

(defun cider-doctor--check-dependencies ()
  "Check that each hard dependency is loaded, reporting its version."
  (mapcar
   (lambda (dep)
     (if (featurep dep)
         (cider-doctor--result 'ok
                               (format "%s %s" dep
                                       (or (cider-doctor--package-version dep) "(version unknown)")))
       (cider-doctor--result 'error (format "%s is not loaded" dep))))
   '(clojure-mode compat parseedn queue spinner sesman transient)))

(defun cider-doctor--check-build-tools ()
  "Check for the common Clojure build tools on the executable search path.
Absence is not fatal on its own (you might only use one), so a missing
tool is reported as info rather than an error."
  (mapcar
   (lambda (tool)
     (if-let* ((path (executable-find tool)))
         (cider-doctor--result 'ok (format "%s found" tool) :detail path)
       (cider-doctor--result 'info (format "%s not on PATH" tool))))
   '("lein" "clojure" "clj" "bb" "node")))

(defun cider-doctor--check-exec-path ()
  "Flag the classic GUI-Emacs PATH mismatch.
When Emacs was launched from a GUI on macOS it often inherits a minimal
PATH, so jack-in fails to find `clojure' or `lein' even though they work
in a shell."
  (if (or (not (memq window-system '(ns mac)))
          (seq-some #'executable-find '("clojure" "clj" "lein" "bb")))
      (cider-doctor--result 'ok "exec-path can find a Clojure build tool")
    (cider-doctor--result 'warn "No Clojure build tool on exec-path"
                          :detail "GUI Emacs may not inherit your shell PATH."
                          :hint "Try the exec-path-from-shell package."
                          :section "basics/installation.html")))

(defun cider-doctor--check-byte-compilation ()
  "Warn if CIDER's source files are newer than their byte-compiled output.
Stale .elc files lead to baffling behavior after an upgrade."
  (if-let* ((el (locate-library "cider.el"))
            (elc (concat el "c")))
      (if (and (file-exists-p elc)
               (file-newer-than-file-p el elc))
          (cider-doctor--result 'warn "CIDER byte-compiled files are stale"
                                :detail "cider.el is newer than cider.elc."
                                :hint "Recompile CIDER (e.g. M-x byte-recompile-directory).")
        (cider-doctor--result 'ok "Byte-compiled files are up to date"))
    (cider-doctor--result 'info "Running from source (not byte-compiled)")))

(defun cider-doctor--check-obsolete-config ()
  "Detect obsolete CIDER variables the user still has customized.
Leftover deprecated settings are a frequent cause of upgrade surprises."
  (let (found)
    (mapatoms
     (lambda (sym)
       (when (and (get sym 'byte-obsolete-variable)
                  (get sym 'saved-value)
                  (string-match-p "\\`\\(cider\\|nrepl\\)-" (symbol-name sym)))
         (push sym found))))
    (if found
        (cider-doctor--result 'warn
                              (format "%d obsolete option(s) still customized" (length found))
                              :detail (mapconcat #'symbol-name (sort found #'string<) ", ")
                              :hint "Migrate these to their replacements; see each variable's docstring.")
      (cider-doctor--result 'ok "No obsolete options customized"))))

;;; Online checks (active session)
;;
;; These reuse the compatibility helpers in `cider-connection' /
;; `cider-session'.  They are only run when there's a live REPL.

(declare-function cider-current-repl "cider-session")
(declare-function cider--clojure-version "cider-session")
(declare-function cider--nrepl-version "cider-session")
(declare-function cider--java-version "cider-session")
(declare-function cider-nrepl-op-supported-p "cider-client")
(declare-function cider-nrepl-op-available-p "cider-client")
(declare-function cider-eval-fallback-p "cider-eval-fallbacks")
(declare-function cider-runtime-clojure-p "cider-session")
(declare-function cider-runtime "cider-session")
(declare-function cider--runtime-get "cider-session")
(declare-function cider--runtime-call "cider-session")
(declare-function cider--runtime-description "cider-session")
(declare-function cider--runtime-op-supported-p "cider-session")
(declare-function cider--compatible-middleware-version-p "cider-connection")
(declare-function nrepl-aux-info "nrepl-client")
(declare-function nrepl-dict-get "nrepl-dict")
(defvar cider-required-nrepl-version)
(defvar cider-minimum-clojure-version)
(defvar cider-required-middleware-version)
(defvar cider-launch-params)
(defvar nrepl-ops)

;; An entry is (OP FEATURE STAND-IN LIMITS).  STAND-IN says what CIDER uses
;; when the server lacks OP and OP has no eval fallback (those are found in
;; their registry, see cider-eval-fallbacks.el): the name of an op built into
;; nREPL, or a predicate called with the REPL.  LIMITS says what the feature
;; loses without OP, and is nil when it loses nothing.
(defconst cider-doctor--expected-ops
  '(("cider/info" "symbol info, docs, source"
     "lookup" "nothing for Java classes and members, no see-also")
    ("cider/complete" "code completion"
     "completions" "prefix matches only, no local bindings or resource names")
    ("cider/eldoc" "eldoc"
     "lookup" "nothing for Java interop")
    ("cider/classpath" "classpath and navigation"
     cider-doctor--clojure-repl-p nil)
    ("cider/macroexpand" "macroexpansion"
     nil "the expansion isn't tidied up")
    ("cider/ns-path" "namespace navigation"
     nil "only namespaces with a var that was loaded from a file")
    ("cider/get-state" "dynamic font-locking and indentation"
     nil "only the namespaces of open buffers and the ones they alias")
    ("cider/analyze-last-stacktrace" "error rendering")
    ("cider/test" "test runner")
    ("cider/fn-refs" "xref / find references")
    ("cider/out-subscribe" "server output streaming"))
  "Representative cider-nrepl ops, the feature each enables and its stand-in.
Probed by `cider-doctor--check-ops' to explain why a feature might be dead,
or not quite what the manual describes.")

(defun cider-doctor--clojure-repl-p (repl)
  "Return non-nil when REPL is connected to a Clojure runtime."
  (and (buffer-live-p repl)
       (with-current-buffer repl (cider-runtime-clojure-p))))

(defun cider-doctor--stand-in-p (op stand-in repl)
  "Return non-nil when CIDER can do the work of OP on REPL without it.
That takes an eval fallback for OP, or STAND-IN."
  (or (cider-eval-fallback-p op repl)
      (and (stringp stand-in) (cider-nrepl-op-available-p stand-in repl))
      (and (functionp stand-in) (funcall stand-in repl))))

(defun cider-doctor--online-p ()
  "Return non-nil when there's an active REPL to inspect."
  (ignore-errors (cider-current-repl)))

(defun cider-doctor--other-runtime ()
  "Return the name of the current REPL's runtime when cider-nrepl can't be there.
That's a runtime CIDER recognizes and that cider-nrepl doesn't run on.  The
checks use it to tell what's wrong from what's normal for such a server."
  (let ((runtime (cider-runtime)))
    (unless (cider--runtime-get :cider-nrepl runtime)
      (cider--runtime-get :name runtime))))

(defun cider-doctor--check-nrepl-version ()
  "Check the connected nREPL server's version.
A runtime with an nREPL server of its own gets that named, as the version
that CIDER requires is one of nREPL itself."
  (let ((ver (cider--nrepl-version))
        (runtime (cider-doctor--other-runtime)))
    (cond
     ((and runtime (null ver))
      (cider-doctor--result
       'info (or (cider--runtime-call :server)
                 (format "The nREPL server of %s" runtime))))
     ((null ver)
      (cider-doctor--result 'warn "nREPL version unknown"))
     ((version< ver cider-required-nrepl-version)
      (cider-doctor--result 'error (format "nREPL %s is too old" ver)
                            :detail (format "CIDER requires nREPL %s or newer."
                                            cider-required-nrepl-version)
                            :section "troubleshooting.html#warning-saying-you-have-to-use-newer-nrepl"))
     (t (cider-doctor--result 'ok (format "nREPL %s" ver))))))

(defun cider-doctor--check-clojure-runtime ()
  "Check the connected runtime, and the version of Clojure when that's it."
  (if (cider-doctor--other-runtime)
      (cider-doctor--result 'ok (cider--runtime-description))
    (if-let* ((ver (cider--clojure-version))
              (trunc-ver (car (split-string ver "-"))))
        (if (version< trunc-ver cider-minimum-clojure-version)
            (cider-doctor--result 'error (format "Clojure %s is unsupported" ver)
                                  :detail (format "Minimum supported version is %s."
                                                  cider-minimum-clojure-version)
                                  :section "basics/installation.html#prerequisites")
          (cider-doctor--result 'ok (format "Clojure %s" ver)))
      (cider-doctor--result 'info "Clojure version unknown (non-JVM runtime?)"))))

(defun cider-doctor--check-middleware ()
  "Check that cider-nrepl is present and version-compatible.
Reuses `cider--compatible-middleware-version-p' so the doctor and the
connection-time warning agree on what \"compatible\" means.  Its absence
is no problem on a runtime that it doesn't run on, and one that bundles
it anyway (a recent Babashka) is checked like Clojure."
  (let* ((info (nrepl-aux-info "cider-version" (cider-current-repl)))
         (ver (and info (nrepl-dict-get info "version-string")))
         (runtime (cider-doctor--other-runtime)))
    (cond
     ((and runtime (null ver))
      (cider-doctor--result
       'info (format "cider-nrepl doesn't run on %s" runtime)
       :detail "CIDER uses the ops of the server and evaluations in place of the rest (see below)."))
     ((null ver)
      (cider-doctor--result 'warn "cider-nrepl middleware not detected"
                            :detail "The features that need it are unavailable, and some others do less (see below)."
                            :section "troubleshooting.html#cider-complains-of-the-cider-nrepl-version"))
     ((not (cider--compatible-middleware-version-p cider-required-middleware-version ver))
      (cider-doctor--result 'warn (format "cider-nrepl %s may be incompatible" ver)
                            :detail (format "CIDER %s expects cider-nrepl %s."
                                            (cider--version) cider-required-middleware-version)
                            :section "troubleshooting.html#cider-complains-of-the-cider-nrepl-version"))
     (t (cider-doctor--result 'ok (format "cider-nrepl %s" ver))))))

(defun cider-doctor--check-core-ops ()
  "Check for the ops of nREPL itself that some of its implementations lack.
Return a list of results, empty when the server didn't describe itself."
  (with-current-buffer (cider-current-repl)
    (when nrepl-ops
      (delq nil
            (list
             (unless (cider--runtime-op-supported-p "interrupt")
               (cider-doctor--result
                'warn "The server can't interrupt evaluations"
                :detail "An evaluation that doesn't end keeps its REPL busy until the server is restarted."))
             (unless (cider--runtime-op-supported-p "stdin")
               (cider-doctor--result
                'warn "The server can't ask for input"
                :detail "Code that reads the standard input gets nothing to read, or waits forever.")))))))

(defun cider-doctor--check-startup ()
  "Report how the current REPL was started.
The jack-in command spells out which aliases were used and which dependencies
CIDER injected, which is usually what explains a middleware version mismatch,
so it is reported right after the middleware check."
  (let* ((repl (cider-current-repl))
         (params (and repl (buffer-local-value 'cider-launch-params repl)))
         (cmd (plist-get params :jack-in-cmd)))
    (if cmd
        (cider-doctor--result 'info "Started via jack-in" :detail cmd)
      (cider-doctor--result
       'info "Connected to an external nREPL server"
       :detail "CIDER did not start this server, so it injected no dependencies."))))

(defun cider-doctor--check-ops ()
  "Probe `cider-doctor--expected-ops' and report what the server lacks.
A missing op is the usual reason a feature is silently dead, so the detail
names the affected feature.  A feature CIDER keeps going without its op is
reported apart from those, with what it loses that way.  Return a list of
results."
  (let ((repl (cider-current-repl))
        (runtime (cider-doctor--other-runtime))
        missing reduced)
    (pcase-dolist (`(,op ,feature ,stand-in ,limits) cider-doctor--expected-ops)
      (unless (cider-nrepl-op-supported-p op repl 'skip-ensure)
        (cond
         ((not (cider-doctor--stand-in-p op stand-in repl))
          (push (format "%s (%s)" op feature) missing))
         (limits
          (push (format "%s: %s" feature limits) reduced)))))
    (or (delq nil
              (list
               (when missing
                 (if runtime
                     (cider-doctor--result
                      'info (format "%d cider-nrepl feature(s) unavailable on %s"
                                    (length missing) runtime)
                      :detail (mapconcat #'identity (nreverse missing) ", "))
                   (cider-doctor--result
                    'warn (format "%d expected op(s) unavailable" (length missing))
                    :detail (mapconcat #'identity (nreverse missing) ", ")
                    :hint "These need cider-nrepl, or a newer version of it."
                    :section "troubleshooting.html#cider-complains-of-the-cider-nrepl-version")))
               (when reduced
                 (cider-doctor--result
                  'info (format "%d feature(s) working without their cider-nrepl op" (length reduced))
                  :detail (nreverse reduced)
                  :hint (if runtime
                            "They do less than the manual describes."
                          "They do less than the manual describes; cider-nrepl has the full versions.")))))
        (list (cider-doctor--result 'ok "All probed middleware ops available")))))

(defun cider-doctor--run-checks (checks)
  "Call each of the functions in CHECKS and return their results as one list.
A check returns a single result or a list of them."
  (seq-mapcat (lambda (check)
                (let ((r (funcall check)))
                  (if (plist-member r :status) (list r) r)))
              checks))

(defun cider-doctor--online-checks ()
  "Run the checks that need an active connection."
  (cider-doctor--run-checks '(cider-doctor--check-nrepl-version
                              cider-doctor--check-middleware
                              cider-doctor--check-startup
                              cider-doctor--check-clojure-runtime
                              cider-doctor--check-core-ops
                              cider-doctor--check-ops)))

;;; Assembly and rendering

(defun cider-doctor--offline-checks ()
  "Run the environment checks that need no connection."
  (cider-doctor--run-checks '(cider-doctor--check-emacs-version
                              cider-doctor--check-cider-version
                              cider-doctor--check-clojure-mode
                              cider-doctor--check-dependencies
                              cider-doctor--check-build-tools
                              cider-doctor--check-exec-path
                              cider-doctor--check-byte-compilation
                              cider-doctor--check-obsolete-config)))

(defun cider-doctor--insert-result (result)
  "Insert a single check RESULT into the current buffer."
  (let ((glyph (cdr (assq (plist-get result :status) cider-doctor--status-glyphs)))
        (detail (plist-get result :detail))
        (hint (plist-get result :hint))
        (section (plist-get result :section)))
    (insert (format "  %s  %s\n" glyph (plist-get result :label)))
    (dolist (line (ensure-list detail))
      (insert (format "       %s\n" line)))
    (when hint
      (insert (format "       → %s\n" hint)))
    (when section
      (insert (format "       %s\n" (cider--manual-button "Manual" section))))))

(defun cider-doctor--insert-section (title results)
  "Insert a section headed TITLE listing RESULTS."
  (insert (format "%s\n\n" title))
  (mapc #'cider-doctor--insert-result results)
  (insert "\n"))

(defun cider-doctor--render ()
  "Render the diagnostics report into the current buffer.
Runs the offline environment checks and, when a REPL is connected, the
connection-health checks."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert "CIDER Doctor\n")
    (insert "============\n\n")
    (cider-doctor--insert-section "Environment" (cider-doctor--offline-checks))
    (if (cider-doctor--online-p)
        (cider-doctor--insert-section "Connection" (cider-doctor--online-checks))
      (insert "Connection\n\nNo active REPL; connection checks skipped.\n\n"))
    (goto-char (point-min))))

(defun cider-doctor--revert (&rest _)
  "Re-run the checks and re-render the report.
Serves as the `revert-buffer-function', so \\[revert-buffer] refreshes the
report in place."
  (cider-doctor--render))

(define-derived-mode cider-doctor-mode special-mode "CIDER Doctor"
  "Major mode for the CIDER Doctor report.
Press \\[revert-buffer] to re-run the checks and refresh the report.

\\{cider-doctor-mode-map}"
  (setq-local revert-buffer-function #'cider-doctor--revert))

;;;###autoload
(defun cider-doctor ()
  "Diagnose the current CIDER setup and show a report.
Runs offline environment checks and, when a REPL is connected, a set of
connection-health checks.  The resulting buffer is meant to be pasted
into bug reports.  Press \\<cider-doctor-mode-map>\\[revert-buffer] to
refresh it."
  (interactive)
  (let ((buffer (cider-popup-buffer "*cider-doctor*" 'select #'cider-doctor-mode)))
    (with-current-buffer buffer
      (cider-doctor--render))
    buffer))

;;; Helpers

(declare-function cider-popup-buffer "cider-popup")
(declare-function package-desc-version "package")
(declare-function package-version-join "package")
(declare-function find-library-name "find-func")
(defvar package-alist)

(defun cider-doctor--library-dir (library)
  "Return the directory LIBRARY was loaded from, or nil."
  (when-let* ((file (locate-library library)))
    (file-name-directory file)))

(defun cider-doctor--package-version (feature)
  "Return a best-effort version string for FEATURE, or nil.
Tries, in order: package.el metadata (covers MELPA and similar
installs), a `FEATURE-version' variable (e.g. `transient-version'), and
finally the Version header of the feature's source file (covers
built-in libraries like `seq')."
  (or
   (when-let* ((desc (car (alist-get feature package-alist))))
     (package-version-join (package-desc-version desc)))
   (let ((var (intern-soft (format "%s-version" feature))))
     (and var (boundp var)
          (let ((val (symbol-value var)))
            (and (stringp val) val))))
   (ignore-errors
     (require 'lisp-mnt)
     (require 'find-func)
     (lm-with-file (find-library-name (symbol-name feature))
       (lm-header "version")))))

(provide 'cider-doctor)

;;; cider-doctor.el ends here
