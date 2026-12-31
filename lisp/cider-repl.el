;;; cider-repl.el --- CIDER REPL mode interactions -*- lexical-binding: t -*-

;; Copyright © 2012-2026 Tim King, Phil Hagelberg, Bozhidar Batsov
;; Copyright © 2013-2026 Bozhidar Batsov, Artur Malabarba and CIDER contributors
;;
;; Author: Tim King <kingtim@gmail.com>
;;         Phil Hagelberg <technomancy@gmail.com>
;;         Bozhidar Batsov <bozhidar@batsov.dev>
;;         Artur Malabarba <bruce.connor.am@gmail.com>
;;         Hugo Duncan <hugo@hugoduncan.org>
;;         Steve Purcell <steve@sanityinc.com>
;;         Reid McKenzie <me@arrdem.com>

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This functionality concerns `cider-repl-mode' and REPL interaction.  For
;; REPL/connection life-cycle management see cider-connection.el.

;;; Code:

(require 'cl-lib)
(require 'easymenu)
(require 'image)
(require 'map)
(require 'seq)
(require 'subr-x)

(require 'clojure-mode)
(require 'sesman)

(require 'cider-client)
(require 'cider-doc)
(require 'cider-inspiration)
(require 'cider-test)
(require 'cider-eldoc) ; for cider-eldoc-setup
(require 'cider-common)
(require 'cider-util)
(require 'cider-resolve)

(declare-function cider-inspect "cider-inspector")
(declare-function cider-inspect-last-result "cider-inspector")
(declare-function cider-make-eval-handler "cider-eval")
(declare-function cider--auto-inspect-after-eval-p "cider-eval")
(declare-function cider-quit "cider-connection")
(declare-function cider-restart "cider-connection")
(declare-function cider-describe-connection "cider-connection")


(defgroup cider-repl nil
  "Interaction with the REPL."
  :prefix "cider-repl-"
  :group 'cider)

(defface cider-repl-prompt-face
  '((t (:inherit font-lock-keyword-face)))
  "Face for the prompt in the REPL buffer.")

(defface cider-repl-stdout-face
  '((t (:inherit font-lock-string-face)))
  "Face for STDOUT output in the REPL buffer.")

(defface cider-repl-stderr-face
  '((t (:inherit font-lock-warning-face)))
  "Face for STDERR output in the REPL buffer."
  :package-version '(cider . "0.6.0"))

(defface cider-repl-input-face
  '((t (:bold t)))
  "Face for previous input in the REPL buffer.")

(defface cider-repl-result-face
  '((t ()))
  "Face for the result of an evaluation in the REPL buffer.")

(defcustom cider-repl-pop-to-buffer-on-connect t
  "Controls whether to pop to the REPL buffer on connect.

When set to nil the buffer will only be created, and not displayed.  When
set to `display-only' the buffer will be displayed, but it will not become
focused.  Otherwise the buffer is displayed and focused."
  :type '(choice (const :tag "Create the buffer, but don't display it" nil)
                 (const :tag "Create and display the buffer, but don't focus it"
                        display-only)
                 (const :tag "Create, display, and focus the buffer" t))
  :package-version '(cider . "0.3.0"))

(defcustom cider-repl-display-in-current-window nil
  "Controls whether the REPL buffer is displayed in the current window."
  :type 'boolean
  :package-version '(cider . "0.3.0"))

(defcustom cider-repl-use-pretty-printing t
  "Control whether results in the REPL are pretty-printed or not.
The REPL will use the printer specified in `cider-print-fn'.
The `cider-toggle-pretty-printing' command can be used to interactively
change the setting's value."
  :type 'boolean
  :package-version '(cider . "0.3.0"))

(defcustom cider-repl-use-content-types t
  "Control whether REPL results are presented using content-type information.
When enabled, evaluation results that are images render inline in the REPL,
and results naming external content (files, URLs) offer a button that
fetches and renders it on demand.
The `cider-repl-toggle-content-types' command can be used to interactively
change the setting's value."
  :type 'boolean
  :package-version '(cider . "2.0.0"))

(defcustom cider-repl-auto-detect-type t
  "Control whether to auto-detect the REPL type using track-state information.
If you disable this you'll have to manually change the REPL type between
Clojure and ClojureScript when invoking REPL type changing forms.
Use `cider-set-repl-type' to manually change the REPL type."
  :type 'boolean
  :safe #'booleanp
  :package-version '(cider . "0.18.0"))

(defcustom cider-repl-use-clojure-font-lock t
  "Non-nil means to use Clojure mode font-locking for input and result.
Nil means that `cider-repl-input-face' and `cider-repl-result-face'
will be used."
  :type 'boolean
  :package-version '(cider . "0.10.0"))

(defcustom cider-repl-require-ns-on-set nil
  "Controls whether to require the ns before setting it in the REPL."
  :type 'boolean
  :package-version '(cider . "0.22.0"))

(defcustom cider-repl-result-prefix ""
  "The prefix displayed in the REPL before a result value.
By default there's no prefix, but you can specify something
like \"=>\" if want results to stand out more."
  :type 'string
  :group 'cider
  :package-version '(cider . "0.5.0"))

(defcustom cider-repl-tab-command 'cider-repl-indent-and-complete-symbol
  "Select the command to be invoked by the TAB key.
The default option is `cider-repl-indent-and-complete-symbol'.  If
you'd like to use the default Emacs behavior use
`indent-for-tab-command'."
  :type 'function
  :package-version '(cider . "0.3.0"))

(defvar cider-repl-require-repl-utils-code
  '((clj . "(when-let [requires (resolve 'clojure.main/repl-requires)]
  (clojure.core/apply clojure.core/require @requires))")
    (cljs . "(require '[cljs.repl :refer [apropos dir doc find-doc print-doc pst source]])")))

(defcustom cider-repl-init-code (list (cdr (assoc 'clj cider-repl-require-repl-utils-code)))
  "Clojure code to evaluate when starting a REPL.
Will be evaluated with bindings for set!-able vars in place.

See also `cider-repl-eval-init-code'."
  :type '(repeat string)
  :package-version '(cider . "0.21.0"))

(defcustom cider-repl-display-help-banner t
  "When non-nil a bit of help text will be displayed on REPL start."
  :type 'boolean
  :package-version '(cider . "0.11.0"))

;; See https://github.com/clojure-emacs/cider/issues/3219 for more details
(defcustom cider-repl-display-output-before-window-boundaries nil
  "Controls whether to display output emitted before the REPL window boundaries.

If the prompt is on the first line of the window, then scroll the window
down by a single line to make the emitted output visible.

That behavior is desirable, but rarely needed and it slows down printing
output a lot (e.g. 10x) that's why it's disable by default starting with
CIDER 1.7."
  :type 'boolean
  :package-version '(cider . "1.7.0"))


;;;; REPL buffer local variables
(defvar-local cider-repl-input-start-mark nil)

(defvar-local cider-repl-prompt-start-mark nil)

(defvar-local cider-repl-old-input-counter 0
  "Counter used to generate unique `cider-old-input' properties.
This property value must be unique to avoid having adjacent inputs be
joined together.")

(defvar-local cider-repl-output-start nil
  "Marker for the start of output.
Currently its only purpose is to facilitate `cider-repl-clear-buffer'.")

(defvar-local cider-repl-output-end nil
  "Marker for the end of output.
Currently its only purpose is to facilitate `cider-repl-clear-buffer'.")

(defvar-local cider-repl--result-start nil
  "Marker at the start of the current, possibly chunked, result value.
It is set when the first chunk of a result is emitted and cleared by
`cider-repl--finalize-result', which uses it together with
`cider-repl--result-end' to Clojure-font-lock the assembled value once it is
complete.  See `cider-repl-emit-result'.")

(defvar-local cider-repl--result-end nil
  "Marker just after the last emitted chunk of the current result value.")

(defun cider-repl-tab ()
  "Invoked on TAB keystrokes in `cider-repl-mode' buffers."
  (interactive)
  (funcall cider-repl-tab-command))

(defun cider-repl-reset-markers ()
  "Reset all REPL markers."
  (dolist (markname '(cider-repl-output-start
                      cider-repl-output-end
                      cider-repl-prompt-start-mark
                      cider-repl-input-start-mark))
    (set markname (make-marker))
    (set-marker (symbol-value markname) (point))))


;;; REPL init

(defvar-local cider-repl-ns-cache nil
  "A dict holding information about all currently loaded namespaces.
This cache is stored in the connection buffer.")

(defvar cider-mode)
(declare-function cider-refresh-dynamic-font-lock "cider-mode")

(defun cider-repl--linked-buffer-p (repl)
  "Return non-nil if the current buffer is a CIDER buffer linked to REPL.
That's a source or a REPL buffer whose session holds REPL.  Only the
sessions the buffer is directly linked to count, not the friendly ones: a
buffer may be friendly to several REPLs, and it shouldn't mix up the
font-locking rules of different REPLs."
  (and (or cider-mode (derived-mode-p 'cider-repl-mode))
       (member repl (car (sesman-sessions 'CIDER nil 'linked)))))

(defun cider-repl--update-ns-cache (changed-namespaces)
  "Merge CHANGED-NAMESPACES into the namespace cache of the current REPL.
CHANGED-NAMESPACES is a dict mapping a namespace to its new state.  The
buffers linked to the REPL that are affected by the change get their
font-locking refreshed."
  (unless (nrepl-dict-empty-p changed-namespaces)
    (setq cider-repl-ns-cache (nrepl-dict-merge cider-repl-ns-cache changed-namespaces))
    ;; Metadata changed, so signatures may have changed too.
    (cider-eldoc-clear-cache)
    (let ((this-repl (current-buffer)))
      (dolist (b (buffer-list))
        (with-current-buffer b
          (when (cider-repl--linked-buffer-p this-repl)
            (when-let* ((ns-dict (or (nrepl-dict-get changed-namespaces (cider-current-ns))
                                     (let ((ns-dict (cider-resolve--get-in (cider-current-ns))))
                                       (when (seq-find (lambda (ns) (nrepl-dict-get changed-namespaces ns))
                                                       (nrepl-dict-get ns-dict "aliases"))
                                         ns-dict)))))
              (cider-refresh-dynamic-font-lock ns-dict))))))))

(defun cider-repl--state-handler (response)
  "Handle server state contained in RESPONSE."
  (with-demoted-errors "Error in `cider-repl--state-handler': %s"
    (when (member "state" (nrepl-dict-get response "status"))
      (nrepl-dbind-response response (repl-type changed-namespaces session)
        (when (and repl-type
                   cider-repl-auto-detect-type
                   ;; tooling sessions always run on the JVM so they are not a valid criterion:
                   (not (equal session nrepl-tooling-session)))
          (cider-set-repl-type repl-type))
        (when (eq (cider-maybe-intern repl-type) 'cljs)
          (setq cider-repl-cljs-upgrade-pending nil))
        (cider-repl--update-ns-cache changed-namespaces)))))

;;; Server state without the track-state middleware
;;
;; cider-nrepl's track-state middleware pushes the state of the namespaces
;; after every evaluation.  Against an nREPL server without it, the functions
;; below compute the same data with a plain eval instead, and update the
;; namespace cache with it the way the middleware's reports do.  That keeps
;; dynamic font-locking, dynamic indentation and the namespace load state
;; working there.
;;
;; The eval is the fallback of the `cider/get-state' op (see
;; cider-eval-fallbacks.el, which has the code), so it's tried on any server
;; that lacks the middleware and given up on for good the first time it
;; fails.  It's known to work on Clojure, nbb, Basilisp and let-go.  Babashka
;; implements the middleware's op itself.
;;
;; Limitations:
;;
;; - Only the namespaces Emacs has buffers for are covered, with the ones
;;   they alias, where the middleware reports every project namespace.
;; - A change made behind CIDER's back (by another client, or in a thread)
;;   is only noticed after the next evaluation.
;; - Indentation is inferred from a macro's arglist alone.  The middleware
;;   also matches its name against the macros of clojure.core, which gets
;;   macros like potemkin's `defprotocol+' right.
;; - nbb reports multimethods as plain vars, as their type has no name to
;;   recognize them by.
;; - ClojureScript REPLs hosted by a Clojure server (shadow-cljs, figwheel)
;;   get nothing: their vars exist only in the compiler's analysis.
;; - jank can't run the code yet, as it has no `ns-aliases'.  Scittle is
;;   untested.
;;
;; Possible next steps:
;;
;; - Have `cider/get-state' take the namespaces to report, so the middleware
;;   and the eval follow the same contract, and report removed namespaces.
;; - Run the eval on the Clojure side of a hosted ClojureScript REPL against
;;   the analyzer's data.

(defconst cider-repl--state-fallback-delay 0.2
  "Seconds to wait after an evaluation before asking for the server state.
Coalesces the evaluations of a burst (e.g. loading several files) into a
single request.")

(defvar-local cider-repl--state-fallback-timer nil
  "The pending server state request of this REPL, if any.")

(defun cider-repl--state-fallback-p (repl)
  "Return non-nil if REPL has to compute the server state with an eval.
That's the case for servers without the track-state middleware that can
evaluate the code standing in for it."
  (cider-eval-fallback-p "cider/get-state" repl))

(defun cider-repl--state-fallback-namespaces (repl)
  "Return the namespaces of REPL and of the buffers linked to it."
  (let (namespaces)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (or (eq buffer repl) (cider-repl--linked-buffer-p repl))
          (when-let* ((ns (cider-current-ns 'no-default)))
            ;; The name ends up in the code sent to the server, where its text
            ;; properties would be printed along with it.
            (push (substring-no-properties ns) namespaces)))))
    (delete-dups namespaces)))

(defun cider-repl--state-fallback-handler (repl response)
  "Update the namespace cache of REPL from RESPONSE to a state request.
Once the request is over, stop watching the evaluations of REPL if the
server turned out to be unable to answer it."
  (when (buffer-live-p repl)
    (with-current-buffer repl
      (when-let* ((state (nrepl-dict-get response "changed-namespaces")))
        ;; Only what differs from the cache counts as a change, like in the
        ;; deltas the middleware sends.
        (cider-repl--update-ns-cache
         (nrepl-dict-filter (lambda (ns ns-state)
                              (not (equal ns-state (nrepl-dict-get cider-repl-ns-cache ns))))
                            state)))
      (when (member "done" (nrepl-dict-get response "status"))
        (nrepl--mark-id-completed (nrepl-dict-get response "id"))
        (unless (cider-repl--state-fallback-p repl)
          (remove-hook 'nrepl-response-handler-functions
                       #'cider-repl--state-fallback-watcher 'local))))))

(defun cider-repl--request-state-fallback (repl)
  "Ask REPL for the state of the namespaces Emacs has buffers for."
  (when (buffer-live-p repl)
    (with-current-buffer repl
      (setq cider-repl--state-fallback-timer nil)
      (when (and (process-live-p (get-buffer-process repl))
                 (cider-repl--state-fallback-p repl))
        (let ((core-ns (cider-resolve--core-ns-name repl)))
          (cider-nrepl-send-request
           `("op" "cider/get-state"
             "namespaces" ,(cider-repl--state-fallback-namespaces repl)
             "core-ns" ,core-ns
             ;; The core namespace never changes, so it's fetched only once.
             ,@(when (nrepl-dict-get cider-repl-ns-cache core-ns)
                 '("skip-core" t)))
           (apply-partially #'cider-repl--state-fallback-handler repl)
           repl))))))

(defun cider-repl--schedule-state-fallback (repl)
  "Schedule a request for the server state of REPL.
A request that's already pending is pushed back instead."
  (with-current-buffer repl
    (when (timerp cider-repl--state-fallback-timer)
      (cancel-timer cider-repl--state-fallback-timer))
    (setq cider-repl--state-fallback-timer
          (run-with-timer cider-repl--state-fallback-delay nil
                          #'cider-repl--request-state-fallback repl))))

(defun cider-repl--state-fallback-watcher (response)
  "Schedule a server state request if RESPONSE is the result of an evaluation.
Meant for `nrepl-response-handler-functions', so it runs in the REPL buffer.
Evaluations in the tooling session are ignored - they're CIDER's own, and
the state request is one of them."
  (when (and (not (equal (nrepl-dict-get response "session") nrepl-tooling-session))
             (or (nrepl-dict-contains response "value")
                 (member "eval-error" (nrepl-dict-get response "status"))))
    (cider-repl--schedule-state-fallback (current-buffer))))

(defun cider-repl--init-state-fallback ()
  "Set up the eval-based server state for the current REPL, if it needs it."
  (when (cider-repl--state-fallback-p (current-buffer))
    (add-hook 'nrepl-response-handler-functions #'cider-repl--state-fallback-watcher nil 'local)
    (cider-repl--schedule-state-fallback (current-buffer))))

(defun cider-repl--maybe-request-ns-state ()
  "Ask for the state of the current buffer's namespace if its REPL lacks it.
Only needed without the track-state middleware, which reports every project
namespace on its own."
  (ignore-errors
    (when-let* ((repl (cider-current-repl))
                (ns (cider-current-ns 'no-default)))
      (when (and (not (nrepl-dict-get (cider-ns-load-cache repl) ns))
                 (cider-repl--linked-buffer-p repl)
                 (cider-repl--state-fallback-p repl))
        (cider-repl--schedule-state-fallback repl)))))

(defun cider-repl-require-repl-utils ()
  "Require standard REPL util functions into the current REPL."
  (interactive)
  (let* ((current-repl (cider-current-repl 'infer 'ensure))
         (require-code (cdr (assoc (cider-repl-type current-repl) cider-repl-require-repl-utils-code))))
    (nrepl-sync-request
     (cider-plist-put
      (nrepl--eval-request require-code (cider-current-ns))
      "inhibit-cider-middleware" "true")
     current-repl)))

(defun cider-repl-init-eval-handler (&optional callback)
  "Make an nREPL evaluation handler for use during REPL init.
Run CALLBACK once the evaluation is complete."
  (let ((buffer (current-buffer)))
    (cider-make-eval-handler
     :buffer buffer
     :on-stdout (apply-partially #'cider-repl-emit-stdout buffer)
     :on-stderr (apply-partially #'cider-repl-emit-stderr buffer)
     :on-done (lambda ()
                (cider-repl-emit-prompt buffer)
                (when callback (funcall callback))))))

(defun cider-repl-eval-init-code (&optional callback)
  "Evaluate `cider-repl-init-code' in the current REPL.
Run CALLBACK once the evaluation is complete."
  (interactive)
  (let* ((request `(,@(cider--repl-request-plist)
                    "inhibit-cider-middleware" "true")))
    (cider-nrepl-send-eval-request
     ;; Ensure we evaluate _something_ so the initial namespace is correctly set
     (thread-first (or cider-repl-init-code '("nil"))
                   (string-join "\n"))
     (cider-repl-init-eval-handler callback)
     :line (line-number-at-pos (point))
     :column (cider-column-number-at-pos (point))
     :additional-params request)))

(defun cider-repl-init (buffer &optional callback)
  "Initialize the REPL in BUFFER.
BUFFER must be a REPL buffer with `cider-repl-mode' and a running
client process connection.  CALLBACK will be run once the REPL is
fully initialized."
  (when cider-repl-display-in-current-window
    (add-to-list 'same-window-buffer-names (buffer-name buffer)))
  (pcase cider-repl-pop-to-buffer-on-connect
    (`display-only
     (let ((orig-buffer (current-buffer)))
       (display-buffer buffer)
       ;; User popup-rules (specifically `:select nil') can cause the call to
       ;; `display-buffer' to reset the current Emacs buffer to the clj/cljs
       ;; buffer that the user ran `jack-in' from - we need the current-buffer
       ;; to be the repl to initialize, so reset it back here to be resilient
       ;; against user config
       (set-buffer orig-buffer)))
    ((pred identity) (pop-to-buffer buffer)))
  (with-current-buffer buffer
    (cider-repl--insert-banner)
    (cider-repl--insert-startup-commands)
    (when-let* ((window (get-buffer-window buffer t)))
      (with-selected-window window
        (recenter (- -1 scroll-margin))))
    (cider-repl-eval-init-code callback))
  buffer)

(defun cider-repl--insert-banner ()
  "Insert the banner in the current REPL buffer."
  (insert-before-markers
   (propertize (cider-repl--banner) 'font-lock-face 'font-lock-comment-face))
  (when cider-repl-display-help-banner
    (insert-before-markers
     (propertize (cider-repl--help-hint)
                 'font-lock-face 'font-lock-comment-face
                 'cider-repl-help-banner t))))

(defun cider-repl--insert-startup-commands ()
  "Insert a compact startup note for ClojureScript REPLs.
The full launch details - the jack-in command and the cljs init form - stay in
`cider-launch-params' and are shown on demand by `cider-repl-describe-startup',
rather than dumped into the REPL transcript."
  (when-let* ((cljs-repl-type (plist-get cider-launch-params :cljs-repl-type)))
    (insert-before-markers
     (propertize (format ";; ClojureScript REPL: %s\n" cljs-repl-type)
                 'font-lock-face 'font-lock-comment-face))))

(defun cider-repl--banner ()
  "Generate the welcome REPL buffer banner."
  (cond
   ;; Keep Babashka ahead of Clojure: since 1.13.221 Babashka reports a
   ;; Clojure version too, so checking Clojure first misdetects it (#4209).
   ((cider--babashka-version) (cider-repl--babashka-banner))
   ((cider--clojure-version) (cider-repl--clojure-banner))
   ((cider--clojure-clr-nrepl-version) (cider-repl--clojure-clr-banner))
   ((cider--jolt-version) (cider-repl--jolt-banner))
   (t (cider-repl--basic-banner))))

(defun cider-repl--clojure-banner ()
  "Generate the welcome REPL buffer banner for Clojure(Script)."
  (format ";; Connected to nREPL server - nrepl://%s:%s
;; CIDER %s, nREPL %s
;; Clojure %s, Java %s
"
          (plist-get nrepl-endpoint :host)
          (plist-get nrepl-endpoint :port)
          (cider--version)
          (cider--nrepl-version)
          (cider--clojure-version)
          (cider--java-version)))

(defun cider-repl--babashka-banner ()
  "Generate the welcome REPL buffer banner for Babashka."
  (format ";; Connected to nREPL server - nrepl://%s:%s
;; CIDER %s, %s
;; Babashka %s
"
          (plist-get nrepl-endpoint :host)
          (plist-get nrepl-endpoint :port)
          (cider--version)
          (cider--babashka-nrepl-description)
          (cider--babashka-version)))

(defun cider-repl--clojure-clr-banner ()
  "Generate the welcome REPL buffer banner for ClojureCLR.
Its nREPL server doesn't report the version of ClojureCLR."
  (format ";; Connected to nREPL server - nrepl://%s:%s
;; CIDER %s, clr.tools.nrepl %s
;; ClojureCLR
"
          (plist-get nrepl-endpoint :host)
          (plist-get nrepl-endpoint :port)
          (cider--version)
          (cider--clojure-clr-nrepl-version)))

(defun cider-repl--jolt-banner ()
  "Generate the welcome REPL buffer banner for Jolt."
  (format ";; Connected to nREPL server - nrepl://%s:%s
;; CIDER %s
;; Jolt %s
"
          (plist-get nrepl-endpoint :host)
          (plist-get nrepl-endpoint :port)
          (cider--version)
          (cider--jolt-version)))

(defun cider-repl--basic-banner ()
  "Generate a basic banner with minimal info."
  (format ";; Connected to nREPL server - nrepl://%s:%s
;; CIDER %s
"
          (plist-get nrepl-endpoint :host)
          (plist-get nrepl-endpoint :port)
          (cider--version)))

(defun cider-repl--help-hint ()
  "Generate the compact help hint shown below the REPL banner.
The full getting-started help now lives in `cider-repl-help'."
  (substitute-command-keys
   ";;
;; New to CIDER?  \\<cider-repl-mode-map>\\[cider-repl-help] for a REPL reference, \\[cider-view-manual] for the manual.
"))

(defconst cider-repl-help-buffer "*cider-repl-help*"
  "Name of the CIDER REPL reference buffer.")

(defface cider-repl-help-heading
  '((t :inherit bold :underline t))
  "Face for the section headings in the `cider-repl-help' buffer."
  :group 'cider
  :package-version '(cider . "2.0.0"))

(defvar cider-repl-help-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    map)
  "Keymap for `cider-repl-help-mode'.")

(define-derived-mode cider-repl-help-mode special-mode "CIDER REPL Help"
  "Major mode for the CIDER REPL quick-help buffer.

\\{cider-repl-help-mode-map}")

(defun cider-repl--help-key (command keymap)
  "Return a display key for COMMAND in KEYMAP, or an extended-command form.
KEYMAP is a symbol whose value is a keymap.  Only that keymap is searched (not
its parents), since the refcard sections list commands bound directly in it."
  (if-let* ((km (and (boundp keymap) (symbol-value keymap)))
            (key (where-is-internal command (list km) t)))
      (key-description key)
    (format "M-x %s" command)))

(defun cider-repl--help-section (title rows &optional keymap)
  "Format a refcard section: a faced TITLE over aligned ROWS.
Each row is a cons (KEY-OR-COMMAND . DESCRIPTION); a symbol is resolved to its
key in KEYMAP (default `cider-repl-mode-map'), a string is shown verbatim."
  (let* ((keymap (or keymap 'cider-repl-mode-map))
         (cells (mapcar (lambda (row)
                          (cons (if (symbolp (car row))
                                    (cider-repl--help-key (car row) keymap)
                                  (car row))
                                (cdr row)))
                        rows))
         (width (apply #'max 3 (mapcar (lambda (c) (string-width (car c))) cells))))
    (concat
     (propertize title 'face 'cider-repl-help-heading) "\n"
     (mapconcat (lambda (c)
                  (format "  %s%s  %s"
                          (car c)
                          (make-string (- width (string-width (car c))) ?\s)
                          (cdr c)))
                cells "\n")
     "\n")))

(defun cider-repl--help-button (label action &optional help)
  "Return LABEL as a text button that calls ACTION when activated.
HELP is the `help-echo' tooltip, defaulting to LABEL."
  (make-text-button (copy-sequence label) nil
                    'action (lambda (_) (funcall action))
                    'follow-link t
                    'help-echo (or help label)))

(defun cider-repl--help-contents ()
  "Return the text shown in the `cider-repl-help' buffer.
A compact reference for the REPL workflow: interacting at the prompt, loading
code, switching namespaces and moving between the REPL and source."
  (concat
   (propertize "CIDER REPL Reference\n\n" 'face 'cider-repl-help-heading)
   (cider-repl--help-section
    "At the prompt"
    '(("(doc name)"    . "documentation for a var")
      ("(find-doc re)" . "search documentation")
      ("(source name)" . "source of a var")
      ("(javadoc cls)" . "Javadoc for a class or object")
      ("*1  *2  *3"    . "the last three results")
      ("*e"            . "the last exception")))
   "\n"
   (cider-repl--help-section
    "In the REPL"
    '((cider-repl-handle-shortcut          . "run a REPL shortcut (,help lists them)")
      (cider-history                       . "browse input history")
      (cider-repl-previous-input           . "previous input")
      (cider-repl-next-input               . "next input")
      (cider-repl-clear-output             . "clear the last output")
      (cider-interrupt                     . "interrupt evaluation")
      (cider-repl-set-ns                   . "set the REPL ns to the current one")
      (cider-switch-to-last-clojure-buffer . "jump to the last Clojure buffer")
      (cider-quit                          . "quit the REPL")))
   "\n"
   (cider-repl--help-section
    "From a source buffer"
    '((cider-load-buffer                           . "load (eval) the buffer")
      (cider-load-file                             . "load (eval) a file")
      (cider-switch-to-repl-buffer                 . "jump to the REPL (C-u: also sync its ns)")
      (cider-load-buffer-and-switch-to-repl-buffer . "load the buffer, then jump to the REPL"))
    'cider-mode-map)
   "\n"
   "More:  "
   (cider-repl--help-button "REPL startup info" #'cider-repl-describe-startup
                            "Show how this REPL was started")
   "    "
   (cider-repl--help-button "User manual" #'cider-view-manual
                            "Open the CIDER user manual")
   "    "
   (cider-repl--help-button "Customize CIDER" (lambda () (customize-group 'cider))
                            "Customize the cider group")
   "    "
   (cider-repl--help-button "Report a bug" #'cider-report-bug
                            "Report a bug or a suggestion")
   "\n\n"
   "Press q to dismiss.\n"))

;;;###autoload
(defun cider-repl-help ()
  "Display a quick REPL reference for working in the CIDER REPL."
  (interactive)
  (with-current-buffer (get-buffer-create cider-repl-help-buffer)
    (cider-repl-help-mode)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (cider-repl--help-contents))
      (goto-char (point-min))))
  (cider-auto-select-pop-to-buffer cider-repl-help-buffer 'repl-help))

(defconst cider-repl-startup-buffer "*cider-repl-startup*"
  "Name of the buffer describing how a REPL was started.")

;;;###autoload
(defun cider-repl-describe-startup ()
  "Describe how the current REPL was started.
Shows the project, endpoint and REPL type, plus the jack-in command and (for
ClojureScript) the init form used to upgrade the REPL - the launch details kept
out of the transcript.  Offers buttons to copy a command or form to the kill
ring (to paste into a shell or the REPL) and to customize the related options."
  (interactive)
  (let* ((repl (cider-current-repl 'infer 'ensure))
         (params (buffer-local-value 'cider-launch-params repl))
         (project (or (plist-get params :project-dir)
                      (buffer-local-value 'nrepl-project-dir repl)))
         (endpoint (buffer-local-value 'nrepl-endpoint repl))
         (repl-type (buffer-local-value 'cider-repl-type repl))
         (jack-in (plist-get params :jack-in-cmd))
         (cljs-type (plist-get params :cljs-repl-type))
         (cljs-form (plist-get params :repl-init-form)))
    (unless (or project endpoint repl-type jack-in cljs-type cljs-form)
      (user-error "No startup details available for this REPL"))
    (with-current-buffer (get-buffer-create cider-repl-startup-buffer)
      (cider-repl-help-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "How this REPL started\n\n" 'face 'cider-repl-help-heading))
        (when project
          (insert (format "Project    %s\n" project)))
        (when endpoint
          (insert (format "Endpoint   %s:%s\n"
                          (plist-get endpoint :host) (plist-get endpoint :port))))
        (when repl-type
          (insert (format "REPL type  %s\n" repl-type)))
        (when jack-in
          (insert "\n"
                  (propertize "Jack-in command  " 'face 'cider-repl-help-heading)
                  (cider-repl--help-button
                   "[copy]"
                   (lambda () (kill-new jack-in)
                     (message "Jack-in command copied to the kill ring"))
                   "Copy the jack-in command to the kill ring (paste it in a shell)")
                  "\n  " jack-in "\n"))
        (when (or cljs-type cljs-form)
          (insert "\n"
                  (propertize "ClojureScript REPL  " 'face 'cider-repl-help-heading)
                  (cider-repl--help-button
                   "[customize]"
                   (lambda () (customize-variable 'cider-default-cljs-repl))
                   "Customize cider-default-cljs-repl")
                  "\n")
          (when cljs-type
            (insert (format "  type: %s\n" cljs-type)))
          (when cljs-form
            (insert "  init form  "
                    (cider-repl--help-button
                     "[copy]"
                     (lambda () (kill-new cljs-form)
                       (message "Init form copied to the kill ring"))
                     "Copy the init form to the kill ring (paste it at the REPL)")
                    "\n    " cljs-form "\n")))
        (goto-char (point-min))))
    (cider-auto-select-pop-to-buffer cider-repl-startup-buffer 'repl-help)))


;;; REPL interaction

(defun cider-repl--in-input-area-p ()
  "Return t if in input area."
  (<= cider-repl-input-start-mark (point)))

(defun cider-repl--current-input (&optional until-point-p)
  "Return the current input as string.
The input is the region from after the last prompt to the end of
buffer.  If UNTIL-POINT-P is non-nil, the input is until the current
point."
  (buffer-substring-no-properties cider-repl-input-start-mark
                                  (if until-point-p
                                      (point)
                                    (point-max))))

(defun cider-repl-previous-prompt ()
  "Move backward to the previous prompt."
  (interactive)
  (cider-repl--find-prompt t))

(defun cider-repl-next-prompt ()
  "Move forward to the next prompt."
  (interactive)
  (cider-repl--find-prompt))

(defun cider-repl--find-prompt (&optional backward)
  "Find the next prompt.
If BACKWARD is non-nil look backward."
  (let ((origin (point))
        (cider-repl-prompt-property 'field))
    (while (progn
             (cider-search-property-change cider-repl-prompt-property backward)
             (not (or (cider-end-of-proprange-p cider-repl-prompt-property) (bobp) (eobp)))))
    (unless (cider-end-of-proprange-p cider-repl-prompt-property)
      (goto-char origin))))

(defun cider-search-property-change (prop &optional backward)
  "Search forward for a property change to PROP.
If BACKWARD is non-nil search backward."
  (cond (backward
         (goto-char (previous-single-char-property-change (point) prop)))
        (t
         (goto-char (next-single-char-property-change (point) prop)))))

(defun cider-end-of-proprange-p (property)
  "Return t if at the the end of a property range for PROPERTY."
  (and (get-char-property (max (point-min) (1- (point))) property)
       (not (get-char-property (point) property))))

(defun cider-repl--mark-input-start ()
  "Mark the input start."
  (set-marker cider-repl-input-start-mark (point) (current-buffer)))

(defun cider-repl--mark-output-start ()
  "Mark the output start."
  (set-marker cider-repl-output-start (point))
  (set-marker cider-repl-output-end (point)))

(defun cider-repl-mode-beginning-of-defun (&optional arg)
  "Move to the beginning of defun.
If given a negative value of ARG, move to the end of defun."
  (if (and arg (< arg 0))
      (cider-repl-mode-end-of-defun (- arg))
    (dotimes (_ (or arg 1))
      (cider-repl-previous-prompt))))

(defun cider-repl-mode-end-of-defun (&optional arg)
  "Move to the end of defun.
If given a negative value of ARG, move to the beginning of defun."
  (if (and arg (< arg 0))
      (cider-repl-mode-beginning-of-defun (- arg))
    (dotimes (_ (or arg 1))
      (cider-repl-next-prompt))))

(defun cider-repl-beginning-of-defun ()
  "Move to beginning of defun."
  (interactive)
  ;; We call `beginning-of-defun' if we're at the start of a prompt
  ;; already, to trigger `cider-repl-mode-beginning-of-defun' by means
  ;; of the locally bound `beginning-of-defun-function', in order to
  ;; jump to the start of the previous prompt.
  (if (and (not (cider-repl--at-prompt-start-p))
           (cider-repl--in-input-area-p))
      (goto-char cider-repl-input-start-mark)
    (beginning-of-defun-raw)))

(defun cider-repl-end-of-defun ()
  "Move to end of defun."
  (interactive)
  ;; C.f. `cider-repl-beginning-of-defun'
  (if (and (not (= (point) (point-max)))
           (cider-repl--in-input-area-p))
      (goto-char (point-max))
    (end-of-defun)))

(defun cider-repl-bol-mark ()
  "Set the mark and go to the beginning of line or the prompt."
  (interactive)
  (unless mark-active
    (set-mark (point)))
  (move-beginning-of-line 1))

(defun cider-repl--at-prompt-start-p ()
  "Return t if point is at the start of prompt.
This will not work on non-current prompts."
  (= (point) cider-repl-input-start-mark))

(defmacro cider-save-marker (marker &rest body)
  "Save MARKER and execute BODY."
  (declare (debug t))
  (let ((pos (make-symbol "pos")))
    `(let ((,pos (marker-position ,marker)))
       (prog1 (progn . ,body)
         (set-marker ,marker ,pos)))))

(put 'cider-save-marker 'lisp-indent-function 1)

(defun cider-repl-prompt-default (namespace)
  "Return a prompt string that mentions NAMESPACE."
  (format "%s> " namespace))

(defun cider-repl-prompt-abbreviated (namespace)
  "Return a prompt string that abbreviates NAMESPACE."
  (format "%s> " (cider-abbreviate-ns namespace)))

(defun cider-repl-prompt-lastname (namespace)
  "Return a prompt string with the last name in NAMESPACE."
  (format "%s> " (cider-last-ns-segment namespace)))

(defcustom cider-repl-prompt-function #'cider-repl-prompt-default
  "A function that returns a prompt string.
Takes one argument, a namespace name.
For convenience, three functions are already provided for this purpose:
`cider-repl-prompt-lastname', `cider-repl-prompt-abbreviated', and
`cider-repl-prompt-default'."
  :type '(choice (const :tag "Full namespace" cider-repl-prompt-default)
                 (const :tag "Abbreviated namespace" cider-repl-prompt-abbreviated)
                 (const :tag "Last name in namespace" cider-repl-prompt-lastname)
                 (function :tag "Custom function"))
  :package-version '(cider . "0.9.0"))

(defun cider-repl--insert-prompt (namespace)
  "Insert the prompt (before markers!), taking into account NAMESPACE.
Set point after the prompt.
Return the position of the prompt beginning."
  (goto-char cider-repl-input-start-mark)
  (cider-save-marker cider-repl-output-start
    (cider-save-marker cider-repl-output-end
      (unless (bolp) (insert-before-markers "\n"))
      (let ((prompt-start (point))
            (prompt (funcall cider-repl-prompt-function namespace)))
        (cider-propertize-region
            '(font-lock-face cider-repl-prompt-face read-only t intangible t
                             field cider-repl-prompt
                             rear-nonsticky (field read-only font-lock-face intangible))
          (insert-before-markers prompt))
        (set-marker cider-repl-prompt-start-mark prompt-start)
        prompt-start))))

(defun cider-repl--ansi-color-apply (string)
  "Like `ansi-color-apply', but does not withhold non-SGR seqs found in STRING.

Workaround for Emacs bug#53808 whereby partial ANSI control seqs present in
the input stream may block the whole colorization process."
  (let* ((result (ansi-color-apply string))

         ;; The STRING may end with a possible incomplete ANSI control seq which
         ;; the call to `ansi-color-apply' stores in the `ansi-color-context'
         ;; fragment. If the fragment is not an incomplete ANSI color control
         ;; sequence (aka SGR seq) though then flush it out and appended it to
         ;; the result.
         (fragment-flush?
          (when-let* ((fragment (and ansi-color-context (cadr ansi-color-context))))
            (save-match-data
              ;; Check if fragment is indeed an SGR seq in the making. The SGR
              ;; seq is defined as starting with ESC followed by [ followed by
              ;; zero or more [:digit:]+; followed by one or more digits and
              ;; ending with m.
              (when (string-match
                     (rx (sequence ?\e
                                   (? (and (or ?\[ eol)
                                           (or (+ (any (?0 . ?9))) eol)
                                           (* (sequence ?\; (+ (any (?0 . ?9)))))
                                           (or ?\; eol)))))
                     fragment)
                (let* ((sgr-end-pos (match-end 0))
                       (fragment-matches-whole? (or (= sgr-end-pos 0)
                                                    (= sgr-end-pos (length fragment)))))
                  (unless fragment-matches-whole?
                    ;; Definitely not an partial SGR seq, flush it out of
                    ;; `ansi-color-context'.
                    t)))))))

    (if (not fragment-flush?)
        result

      (progn
        ;; Temporarily replace the ESC char in the fragment so that is flushed
        ;; out of `ansi-color-context' by `ansi-color-apply' and append it to
        ;; the result.
        (aset (cadr ansi-color-context) 0 ?\0)
        (let ((result-fragment (ansi-color-apply "")))
          (aset result-fragment 0 ?\e)
          (concat result result-fragment))))))

(defvar-local cider-repl--ns-forms-plist nil
  "Plist holding ns->ns-form mappings within each connection.")

(defun cider-repl--ns-form-changed-p (ns-form connection)
  "Return non-nil if NS-FORM for CONNECTION changed since last eval."
  (when-let* ((ns (cider-ns-from-form ns-form)))
    (not (string= ns-form
                  (cider-plist-get
                   (buffer-local-value 'cider-repl--ns-forms-plist connection)
                   ns)))))

(defvar cider-repl--root-ns-highlight-template "\\_<\\(%s\\)[^$/: \t\n()]+"
  "Regexp used to highlight root ns in REPL buffers.")

(defvar-local cider-repl--root-ns-regexp nil
  "Cache of root ns regexp in REPLs.")

(defvar-local cider-repl--ns-roots nil
  "List holding all past root namespaces seen during interactive eval.")

(defun cider-repl--cache-ns-form (ns-form connection)
  "Given NS-FORM cache root ns in CONNECTION."
  (with-current-buffer connection
    (when-let* ((ns (cider-ns-from-form ns-form)))
      ;; cache ns-form
      (setq cider-repl--ns-forms-plist
            (cider-plist-put cider-repl--ns-forms-plist ns ns-form))
      ;; cache ns roots regexp
      (when (string-match "\\([^.]+\\)" ns)
        (let ((root (match-string-no-properties 1 ns)))
          (unless (member root cider-repl--ns-roots)
            (push root cider-repl--ns-roots)
            (let ((roots (mapconcat
                          ;; Replace _ or - with regexp pattern to accommodate "raw" namespaces
                          (lambda (r) (replace-regexp-in-string "[_-]+" "[_-]+" r))
                          cider-repl--ns-roots "\\|")))
              (setq cider-repl--root-ns-regexp
                    (format cider-repl--root-ns-highlight-template roots)))))))))

(defvar cider-repl-spec-keywords-regexp
  (concat
   (regexp-opt '("In:" " val:"
                 " at:" "fails at:"
                 " spec:" "fails spec:"
                 " predicate:" "fails predicate:"))
   "\\|^"
   (regexp-opt '(":clojure.spec.alpha/spec"
                 ":clojure.spec.alpha/value")
               "\\("))
  "Regexp matching clojure.spec `explain` keywords.")

(defun cider-repl-highlight-spec-keywords (string)
  "Highlight clojure.spec `explain` keywords in STRING.
Foreground of `clojure-keyword-face' is used for highlight."
  (cider-add-face cider-repl-spec-keywords-regexp
                  'clojure-keyword-face t nil string)
  string)

(defun cider-repl-highlight-current-project (string)
  "Fontify project's root namespace to make stacktraces more readable.
Foreground of `cider-stacktrace-ns-face' is used to propertize matched
namespaces.  STRING is REPL's output."
  (cider-add-face cider-repl--root-ns-regexp 'cider-stacktrace-ns-face
                  t nil string)
  string)

(defun cider-repl-add-locref-help-echo (string)
  "Set help-echo property of STRING to `cider-locref-help-echo'."
  (put-text-property 0 (length string) 'help-echo 'cider-locref-help-echo string)
  string)

(defvar cider-repl-preoutput-hook `(,(if (< emacs-major-version 29)
                                         'cider-repl--ansi-color-apply
                                       'ansi-color-apply)
                                    cider-repl-highlight-current-project
                                    cider-repl-highlight-spec-keywords
                                    cider-repl-add-locref-help-echo)
  "Hook run on output string before it is inserted into the REPL buffer.
Each functions takes a string and must return a modified string.  Also see
`cider-run-chained-hook'.")

(defcustom cider-repl-buffer-size-limit nil
  "The max size of the REPL buffer.
Setting this to nil removes the limit."
  :group 'cider
  :type '(choice (const :tag "No limit" nil) integer)
  :package-version '(cider . "0.26.0"))

(defun cider-start-of-next-prompt (point)
  "Return the position of the first char of the next prompt from POINT."
  (let ((next-prompt-or-input (next-single-char-property-change point 'field)))
    (if (eq (get-char-property next-prompt-or-input 'field) 'cider-repl-prompt)
        next-prompt-or-input
      (next-single-char-property-change next-prompt-or-input 'field))))

(defun cider-repl-trim-top-of-buffer (buffer)
  "Trims REPL output from beginning of BUFFER.
Trims by one fifth of `cider-repl-buffer-size-limit'.
Also clears remaining partial input or results."
  (with-current-buffer buffer
    (let* ((to-trim (ceiling (* cider-repl-buffer-size-limit 0.2)))
           (start-of-next-prompt (cider-start-of-next-prompt to-trim))
           (inhibit-read-only t))
      (cider-repl--clear-region (point-min) start-of-next-prompt))))

(defun cider-repl-trim-buffer ()
  "Trim the currently visited REPL buffer partially from the top.
See also `cider-repl-clear-buffer'."
  (interactive)
  (if cider-repl-buffer-size-limit
      (cider-repl-trim-top-of-buffer (current-buffer))
    (user-error "The variable `cider-repl-buffer-size-limit' is not set")))

(defun cider-repl-maybe-trim-buffer (buffer)
  "Clear portion of printed output in BUFFER.
Clear the part where `cider-repl-buffer-size-limit' is exceeded."
  (when (> (buffer-size) cider-repl-buffer-size-limit)
    (cider-repl-trim-top-of-buffer buffer)))

(defvar cider-repl-mode-syntax-table
  (copy-syntax-table clojure-mode-syntax-table))

(defconst cider-repl--delimiter-syntax-classes
  ;; open and close parens, string quote, paired delimiter, escape, char
  ;; quote, comment start, generic comment and generic string delimiter
  (mapcar (lambda (descriptor) (syntax-class (string-to-syntax descriptor)))
          '("(" ")" "\"" "$" "\\" "/" "<" "!" "|"))
  "The syntax classes of the characters that delimit something.")

(defvar cider-repl--output-syntax-table
  (let ((table (make-syntax-table cider-repl-mode-syntax-table)))
    ;; Turn every delimiter - parens, string quotes, comment starters,
    ;; escapes and their generic variants - into punctuation, leaving words,
    ;; symbols and whitespace as they are.
    (map-char-table (lambda (range syntax)
                      (when (memq (syntax-class syntax) cider-repl--delimiter-syntax-classes)
                        (modify-syntax-entry range "." table)))
                    cider-repl-mode-syntax-table)
    table)
  "Syntax table for REPL output, with every delimiter demoted to punctuation.
Attached to output via the `syntax-table' text property (see #3102), so
unbalanced parens or quotes in it can't confuse the sexp scanner, while word
motion and isearch keep working on the rest (see #4154).")

(defun cider-repl--emit-output (buffer string face)
  "Using BUFFER, emit STRING as output font-locked using FACE.
Before inserting, run `cider-repl-preoutput-hook' on STRING."
  (with-current-buffer buffer
    (save-excursion
      (cider-save-marker cider-repl-output-start
        (goto-char cider-repl-output-end)
        (setq string (propertize string
                                 'font-lock-face face
                                 'rear-nonsticky '(font-lock-face)))
        (setq string (cider-run-chained-hook 'cider-repl-preoutput-hook string))
        ;; #3102: give output a syntax table where delimiters are punctuation,
        ;; so unbalanced parens, brackets or quotes in it don't break sexp
        ;; navigation or paredit in the REPL.  Applied after the preoutput hooks
        ;; (e.g. ANSI coloring) so it survives on the final string.  Relies on
        ;; `parse-sexp-lookup-properties', set in `cider-repl-mode'.
        (add-text-properties 0 (length string)
                             `(syntax-table ,cider-repl--output-syntax-table
                               rear-nonsticky (font-lock-face syntax-table))
                             string)
        (insert-before-markers string))
      (when (and (= (point) cider-repl-prompt-start-mark)
                 (not (bolp)))
        (insert-before-markers "\n")
        (set-marker cider-repl-output-end (1- (point))))))
  (when cider-repl-display-output-before-window-boundaries
    ;; FIXME: The code below is super slow, that's why it's disabled by default.
    (when-let* ((window (get-buffer-window buffer t)))
      ;; If the prompt is on the first line of the window, then scroll the window
      ;; down by a single line to make the emitted output visible.
      (when (and (pos-visible-in-window-p cider-repl-prompt-start-mark window)
                 (< 1 cider-repl-prompt-start-mark)
                 (not (pos-visible-in-window-p (1- cider-repl-prompt-start-mark) window)))
        (with-selected-window window
          (scroll-down 1))))))

(defun cider-repl--emit-interactive-output (string face)
  "Emit STRING as interactive output using FACE."
  (cider-repl--emit-output (cider-current-repl) string face))

(defun cider-repl-emit-interactive-stdout (string)
  "Emit STRING as interactive output."
  (cider-repl--emit-interactive-output string 'cider-repl-stdout-face))

(defun cider-repl-emit-interactive-stderr (string)
  "Emit STRING as interactive err output."
  (cider-repl--emit-interactive-output string 'cider-repl-stderr-face))

(defun cider-repl-emit-stdout (buffer string)
  "Using BUFFER, emit STRING as standard output."
  (cider-repl--emit-output buffer string 'cider-repl-stdout-face))

(defun cider-repl-emit-stderr (buffer string)
  "Using BUFFER, emit STRING as error output."
  (cider-repl--emit-output buffer string 'cider-repl-stderr-face))

(defun cider-repl-emit-prompt (buffer)
  "Emit the REPL prompt into BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (cider-repl--insert-prompt cider-buffer-ns))))

(defun cider-repl-emit-result (buffer string show-prefix &optional bol)
  "Emit into BUFFER the result STRING and mark it as an evaluation result.
If SHOW-PREFIX is non-nil insert `cider-repl-result-prefix' at the beginning
of the line.  If BOL is non-nil insert at the beginning of the line.

STRING is inserted raw, with only the base `cider-repl-result-face' applied.
When `cider-repl-use-clojure-font-lock' is enabled the assembled value is
Clojure-font-locked as a whole by `cider-repl--finalize-result' once it is
complete (i.e. on the `done' status).  This keeps highlighting correct even
when nREPL streams the value in several chunks, none of which is on its own a
balanced, font-lockable form.  Only the first chunk of a result is given the
prefix; `cider-repl--result-start'/`cider-repl--result-end' track the span."
  (with-current-buffer buffer
    (save-excursion
      (cider-save-marker cider-repl-output-start
        (goto-char cider-repl-output-end)
        (when (and bol (not (bolp)))
          (insert-before-markers "\n"))
        (when (and show-prefix (not cider-repl--result-start))
          (insert-before-markers
           (propertize cider-repl-result-prefix 'font-lock-face 'font-lock-comment-face)))
        (let ((value-start (point)))
          (cider-propertize-region
              '(font-lock-face cider-repl-result-face rear-nonsticky (font-lock-face))
            (insert-before-markers string))
          (unless cider-repl--result-start
            (setq cider-repl--result-start (copy-marker value-start)))
          (if cider-repl--result-end
              (set-marker cider-repl--result-end (point))
            (setq cider-repl--result-end (copy-marker (point)))))))))

(defun cider-repl--font-lock-result-region (beg end)
  "Overlay Clojure font-lock faces on the result text between BEG and END.
The text is already inserted; this fontifies the now-complete value in a
single pass and copies the resulting faces back in place, so a value that
nREPL split across several chunks is highlighted as one balanced form.
Unbalanced or over-long values (see `cider-font-lock-max-length') are left
untouched, matching `cider-font-lock-as-clojure'."
  (let* ((raw (buffer-substring-no-properties beg end))
         (fontified (cider-font-lock-as-clojure raw)))
    ;; `cider-font-lock-as-clojure' returns RAW unchanged (`eq') when it bails
    ;; out (unbalanced or too long); only rewrite faces when it actually ran,
    ;; and only when lengths line up so offsets map 1:1.
    (when (and (not (eq fontified raw))
               (= (length fontified) (length raw)))
      (with-silent-modifications
        ;; Drop the base result face, then transfer the Clojure faces.
        (remove-text-properties beg end '(font-lock-face nil))
        (let ((i 0) (n (length fontified)))
          (while (< i n)
            (let ((next (or (next-single-property-change i 'face fontified) n))
                  (face (get-text-property i 'face fontified)))
              (when face
                (put-text-property (+ beg i) (+ beg next) 'face face))
              (setq i next))))))))

(defun cider-repl--finalize-result (buffer)
  "Clojure-font-lock the assembled result in BUFFER and reset result markers.
Called once a result is complete (on the nREPL `done' status)."
  (with-current-buffer buffer
    (when (and cider-repl-use-clojure-font-lock
               (markerp cider-repl--result-start)
               (markerp cider-repl--result-end))
      (let ((beg (marker-position cider-repl--result-start))
            (end (marker-position cider-repl--result-end)))
        (when (and beg end (< beg end))
          (cider-repl--font-lock-result-region beg end))))
    (when (markerp cider-repl--result-start)
      (set-marker cider-repl--result-start nil))
    (when (markerp cider-repl--result-end)
      (set-marker cider-repl--result-end nil))
    (setq cider-repl--result-start nil
          cider-repl--result-end nil)))

(defun cider-repl-newline-and-indent ()
  "Insert a newline, then indent the next line.
Restrict the buffer from the prompt for indentation, to avoid being
confused by strange characters (like unmatched quotes) appearing
earlier in the buffer."
  (interactive)
  (save-restriction
    (narrow-to-region cider-repl-prompt-start-mark (point-max))
    (insert "\n")
    (lisp-indent-line)))

(defun cider-repl-indent-and-complete-symbol ()
  "Indent the current line and perform symbol completion.
First indent the line.  If indenting doesn't move point, complete
the symbol."
  (interactive)
  (let ((pos (point)))
    (lisp-indent-line)
    (when (= pos (point))
      (if (save-excursion (re-search-backward "[^() \n\t\r]+\\=" nil t))
          (completion-at-point)))))

(defun cider-repl-kill-input ()
  "Kill all text from the prompt to point."
  (interactive)
  (cond ((< (marker-position cider-repl-input-start-mark) (point))
         (kill-region cider-repl-input-start-mark (point)))
        ((= (point) (marker-position cider-repl-input-start-mark))
         (cider-repl-delete-current-input))))

(defconst cider-repl--opening-form-regexp
  (rx (* space)
      (? (or (any "@'`^")
             (seq "#" (? (or (seq "?" (? "@"))   ; #?( #?@(
                             (seq ":" (? ":") (* (not (any space "{")))) ; #:ns{ #::{
                             "_")))))            ; #_
      (any "([{\""))
  "Regexp matching input that opens a form, so RET waits for its end.")

(defun cider-repl--input-complete-p (start end)
  "Return t if the region from START to END is a complete sexp."
  (save-excursion
    (goto-char start)
    (cond ((looking-at-p cider-repl--opening-form-regexp)
           (ignore-errors
             (save-restriction
               (narrow-to-region start end)
               ;; Keep stepping over blanks and sexps until the end of
               ;; buffer is reached or an error occurs. Tolerate extra
               ;; closing delimiters.
               (cl-loop do (skip-chars-forward " \t\r\n)]}")
                        until (eobp)
                        do (forward-sexp))
               t)))
          (t t))))

(defun cider-repl--display-image (buffer image &optional show-prefix bol)
  "Insert IMAGE into BUFFER at the current point.

For compatibility with the rest of CIDER's REPL machinery, supports
SHOW-PREFIX and BOL."
  (with-current-buffer buffer
    (save-excursion
      (cider-save-marker cider-repl-output-start
        (goto-char cider-repl-output-end)
        (when (and bol (not (bolp)))
          (insert-before-markers "\n"))
        (when show-prefix
          (insert-before-markers
           (propertize cider-repl-result-prefix 'font-lock-face 'font-lock-comment-face)))
        ;; The below is inlined from `insert-image' and changed to use
        ;; `insert-before-markers' rather than `insert'
        (let ((start (point))
              (props (nconc `(display ,image rear-nonsticky (display))
                            (when (boundp 'image-map)
                              `(keymap ,image-map)))))
          (insert-before-markers " ")
          (add-text-properties start (point) props)))))
  t)

(defcustom cider-repl-image-margin 10
  "Specifies the margin to be applied to images displayed in the REPL.
Either a single number of pixels - interpreted as a symmetric margin, or
pair of numbers `(x . y)' encoding an arbitrary margin."
  :type '(choice integer (cons integer integer))
  :package-version '(cider . "0.17.0"))

(defun cider-repl--image (data type datap)
  "A helper for creating images with CIDER's image options.
DATA is either the path to an image or its base64 coded data.  TYPE is a
symbol indicating the image type.  DATAP indicates whether the image is the
raw image data or a filename.  Returns an image instance with a margin per
`cider-repl-image-margin'."
  (create-image data type datap
                :margin cider-repl-image-margin))

(defun cider-repl-handle-jpeg (_type buffer image &optional show-prefix bol)
  "A handler for inserting a jpeg IMAGE into a repl BUFFER.
Part of the default `cider-repl-content-type-handler-alist'."
  (cider-repl--display-image buffer
                             (cider-repl--image image 'jpeg t)
                             show-prefix bol))

(defun cider-repl-handle-png (_type buffer image &optional show-prefix bol)
  "A handler for inserting a png IMAGE into a repl BUFFER.
Part of the default `cider-repl-content-type-handler-alist'."
  (cider-repl--display-image buffer
                             (cider-repl--image image 'png t)
                             show-prefix bol))

(defun cider-repl-handle-svg (_type buffer image &optional show-prefix bol)
  "A handler for inserting an svg IMAGE into a repl BUFFER.
Part of the default `cider-repl-content-type-handler-alist'."
  (cider-repl--display-image buffer
                             (cider-repl--image image 'svg t)
                             show-prefix bol))

(defun cider-repl--fetch-external-body (buffer url)
  "Fetch URL's content from the nREPL server and render it in BUFFER."
  (cider-nrepl-send-request (list "op" "cider/slurp" "url" url)
                            (cider-repl-handler buffer)))

(defun cider-repl--emit-verbatim (buffer string &optional show-prefix bol)
  "Insert STRING into BUFFER's output area, preserving its text properties.
Unlike `cider-repl-emit-result', the inserted text is not registered as a
result span, so it's never re-font-locked as Clojure and any faces or
buttons it carries survive.  SHOW-PREFIX and BOL are as in
`cider-repl-emit-result'."
  (with-current-buffer buffer
    (save-excursion
      (cider-save-marker cider-repl-output-start
        (goto-char cider-repl-output-end)
        (when (and bol (not (bolp)))
          (insert-before-markers "\n"))
        (when show-prefix
          (insert-before-markers
           (propertize cider-repl-result-prefix 'font-lock-face 'font-lock-comment-face)))
        (insert-before-markers string)
        (unless (bolp)
          (insert-before-markers "\n"))))))

(defun cider-repl-handle-html (_type buffer html &optional show-prefix bol)
  "A handler for rendering text/html HTML into the repl BUFFER.
Part of the default `cider-repl-content-type-handler-alist'."
  (cider-repl--emit-verbatim buffer (cider--render-html-string html)
                             show-prefix bol)
  t)

(defun cider-repl--display-external-body (buffer url &optional show-prefix bol)
  "Insert URL and a button that fetches its content into BUFFER.
The URL itself is a link that opens in the browser.  For compatibility
with the rest of CIDER's REPL machinery, supports SHOW-PREFIX and BOL."
  (with-current-buffer buffer
    (save-excursion
      (cider-save-marker cider-repl-output-start
        (goto-char cider-repl-output-end)
        (when (and bol (not (bolp)))
          (insert-before-markers "\n"))
        (when show-prefix
          (insert-before-markers
           (propertize cider-repl-result-prefix 'font-lock-face 'font-lock-comment-face)))
        (let ((start (point)))
          (insert-before-markers url)
          (make-text-button start (point)
                            'follow-link t
                            'help-echo "Open in the browser"
                            'action (lambda (_button) (browse-url url))))
        (insert-before-markers " ")
        (let ((start (point)))
          (insert-before-markers "[show content]")
          (make-text-button start (point)
                            'follow-link t
                            'help-echo (format "Fetch %s and render it here" url)
                            'action (lambda (_button)
                                      (cider-repl--fetch-external-body buffer url)))))))
  t)

(defun cider-repl-handle-external-body (type buffer _ &optional show-prefix bol)
  "Handler for referencing external content in BUFFER.
Handles an external-body TYPE by rendering the reference URL followed by a
button that fetches and renders the content on demand, via a slurp
request.  Nothing is transferred (or connected to) until the button is
pressed, so merely evaluating a `File' or `URI' has no side effects."
  (when-let* ((args        (cadr type))
              (access-type (nrepl-dict-get args "access-type"))
              (url         (nrepl-dict-get args access-type)))
    (cider-repl--display-external-body buffer url show-prefix bol))
  t)

(defvar cider-repl-content-type-handler-alist
  `(("message/external-body" . ,#'cider-repl-handle-external-body)
    ("image/jpeg" . ,#'cider-repl-handle-jpeg)
    ("image/png" . ,#'cider-repl-handle-png)
    ("image/svg+xml" . ,#'cider-repl-handle-svg)
    ("text/html" . ,#'cider-repl-handle-html))
  "Association list from content-types to handlers.
Handlers must be functions of two required and two optional arguments - the
REPL buffer to insert into, the value of the given content type as a raw
string, the REPL's show prefix as any and an `end-of-line' flag.

The return value of the handler should be a flag, indicating whether or not
the REPL is ready for a prompt to be displayed.  Most handlers should return
t, as the content-type response is (currently) an alternative to the
value response.  However for handlers which themselves issue subsequent
nREPL ops, it may be convenient to prevent inserting a prompt.")

(defun cider--maybe-get-state-cljs ()
  "Invokes `cider/get-state' when it's possible to do so."
  (when-let* ((conn (cider-current-repl 'cljs)))
    (when (cider-nrepl-op-supported-p "cider/get-state" conn)
      ;; Per-response side effects happen via the global
      ;; `cider-repl--state-handler' on `nrepl-response-handler-functions',
      ;; so this request itself ignores its responses.  Using the
      ;; "unhandled" variant marks the id complete immediately and avoids
      ;; leaking it into `nrepl-pending-requests'.
      (cider-nrepl-send-unhandled-request '("op" "cider/get-state") conn))))

(defun cider--maybe-get-state-for-shadow-cljs (buffer &optional err)
  "Refresh the changed namespaces metadata given BUFFER and ERR (stderr string).

This is particularly necessary for shadow-cljs because:

* it has a particular nREPL implementation; and
* one may have saved files (which triggers recompilation,
  and therefore the need for recomputing changed namespaces)
  without sending a nREPL message (this can particularly happen
  if the file was edited outside Emacs)."
  (with-current-buffer buffer
    (when (and (eq cider-repl-type 'cljs)
               (eq cider-cljs-repl-type 'shadow)
               (not cider-repl-cljs-upgrade-pending)
               (if err
                   (string-match-p "Build completed\\." err)
                 t))
      (cider--maybe-get-state-cljs))))

(defun cider--maybe-get-state-for-figwheel-main (buffer out)
  "Refresh the changed namespaces metadata given BUFFER and OUT (stdout string)."
  (with-current-buffer buffer
    (when (and (eq cider-repl-type 'cljs)
               (eq cider-cljs-repl-type 'figwheel-main)
               (not cider-repl-cljs-upgrade-pending)
               (string-match-p "Successfully compiled build" out))
      (cider--maybe-get-state-cljs))))

(defun cider--shadow-cljs-handle-stderr (buffer err)
  "Refresh the changed namespaces metadata given BUFFER and ERR."
  (cider--maybe-get-state-for-shadow-cljs buffer err))

(defun cider--shadow-cljs-handle-done (buffer)
  "Refresh the changed namespaces metadata given BUFFER."
  (cider--maybe-get-state-for-shadow-cljs buffer))

(defvar cider--repl-stdout-functions (list #'cider--maybe-get-state-for-figwheel-main)
  "Functions to be invoked each time new stdout is received on a repl buffer.

Good for, for instance, monitoring specific strings that may be logged,
and responding to them.")

(defvar cider--repl-stderr-functions (list #'cider--shadow-cljs-handle-stderr)
  "Functions to be invoked each time new stderr is received on a repl buffer.

Good for, for instance, monitoring specific strings that may be logged,
and responding to them.")

(defvar cider--repl-done-functions (list #'cider--shadow-cljs-handle-done)
  "Functions to be invoked each time a given REPL interaction is complete.")

(defvar cider-inspector-buffer)

(defun cider-repl--auto-inspect-last-result (buffer)
  "Refresh the inspector with the last REPL value when configured.
Acts only when `cider-auto-inspect-after-eval' enables it for REPL evals
and the inspector buffer is currently visible, and keeps focus on the
REPL BUFFER rather than popping to the inspector (#3636)."
  (when (and (cider--auto-inspect-after-eval-p 'repl)
             (boundp 'cider-inspector-buffer)
             (windowp (get-buffer-window cider-inspector-buffer 'visible)))
    (cider-inspect-last-result)
    (when-let* ((win (get-buffer-window buffer)))
      (select-window win))))

(defun cider-repl-handler (buffer)
  "Make an nREPL evaluation handler for the REPL BUFFER."
  (let ((show-prompt t))
    (cider-make-eval-handler
     :buffer buffer
     :on-value (lambda (value)
                 (cider-repl-emit-result buffer value t))
     :on-stdout (lambda (out)
                  (dolist (f cider--repl-stdout-functions)
                    (funcall f buffer out))
                  (cider-repl-emit-stdout buffer out))
     :on-stderr (lambda (err)
                  (dolist (f cider--repl-stderr-functions)
                    (funcall f buffer err))
                  (cider-repl-emit-stderr buffer err))
     :on-done (lambda ()
                (cider-repl--finalize-result buffer)
                (when show-prompt
                  (cider-repl-emit-prompt buffer))
                (when cider-repl-buffer-size-limit
                  (cider-repl-maybe-trim-buffer buffer))
                (cider-repl--auto-inspect-last-result buffer)
                (dolist (f cider--repl-done-functions)
                  (funcall f buffer)))
     :on-content-type (lambda (value content-type)
                        (if-let* ((content-attrs (cadr content-type))
                                  (content-type* (car content-type))
                                  (handler (cdr (assoc content-type*
                                                       cider-repl-content-type-handler-alist))))
                            (setq show-prompt (funcall handler content-type buffer value nil t))
                          (cider-repl-emit-result buffer value t t)))
     :on-truncated (lambda ()
                     (cider-repl-emit-stderr buffer "\n... output truncated ...\n")))))

(defun cider--repl-request-plist ()
  "Plist to be merged into REPL eval requests."
  `(,@(cider--nrepl-print-request-plist fill-column)
    ,@(unless cider-repl-use-pretty-printing
        `("nrepl.middleware.print/print" "cider.nrepl.pprint/pr"))
    ,@(when cider-repl-use-content-types
        `("content-type" "true"))))

(defun cider-repl--send-input (&optional newline)
  "Go to the end of the input and send the current input.
If NEWLINE is true then add a newline at the end of the input."
  (unless (cider-repl--in-input-area-p)
    (error "No input at point"))
  (let ((input (cider-repl--current-input)))
    (if (string-blank-p input)
        ;; don't evaluate a blank string, but erase it and emit
        ;; a fresh prompt to acknowledge to the user.
        (progn
          (cider-repl--replace-input "")
          (cider-repl-emit-prompt (current-buffer)))
      ;; otherwise evaluate the input
      (goto-char (point-max))
      (let ((end (point)))              ; end of input, without the newline
        (cider-repl--add-to-input-history input)
        (when newline
          (insert "\n"))
        (let ((inhibit-modification-hooks t))
          (add-text-properties cider-repl-input-start-mark
                               (point)
                               `(cider-old-input
                                 ,(setq cider-repl-old-input-counter (1+ cider-repl-old-input-counter)))))
        (unless cider-repl-use-clojure-font-lock
          (let ((overlay (make-overlay cider-repl-input-start-mark end)))
            ;; These properties are on an overlay so that they won't be taken
            ;; by kill/yank.
            (overlay-put overlay 'read-only t)
            (overlay-put overlay 'font-lock-face 'cider-repl-input-face))))
      (let ((input-start (save-excursion (cider-repl-beginning-of-defun) (point))))
        (goto-char (point-max))
        (cider-repl--mark-input-start)
        (cider-repl--mark-output-start)
        (cider-nrepl-send-eval-request
         input
         (cider-repl-handler (current-buffer))
         :ns (cider-current-ns)
         :line (line-number-at-pos input-start)
         :column (cider-column-number-at-pos input-start)
         :additional-params (cider--repl-request-plist))))))

;;; Reading the standard input of an evaluation

(defvar-local cider-repl--stdin-request-id nil
  "The id of the evaluation that reads its input in this REPL buffer.")

(defvar cider-repl-stdin-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'cider-repl-stdin-send-line)
    (define-key map (kbd "C-<return>") #'cider-repl-stdin-send-line)
    (define-key map (kbd "C-c C-d") #'cider-repl-stdin-send-eof)
    (define-key map (kbd "C-c C-f") #'cider-repl-stdin-send-file)
    (define-key map (kbd "C-c C-e") #'cider-repl-stdin-edit)
    map)
  "Keymap of `cider-repl-stdin-mode'.")

(define-minor-mode cider-repl-stdin-mode
  "Minor mode for typing the standard input of an evaluation in the REPL.
CIDER turns it on in a REPL buffer when an evaluation asks for input there
\(see `cider-stdin-source') and off when that evaluation is done.  While
it's on, what is typed after the output goes to the evaluation and not to
the REPL:

\\{cider-repl-stdin-mode-map}
`cider-interrupt' stops the evaluation, as always."
  :lighter " Stdin"
  :group 'cider-repl
  (if cider-repl-stdin-mode
      ;; No response ends the evaluation of a connection that's lost.
      (add-hook 'nrepl-disconnected-hook #'cider-repl--stdin-stop nil t)
    (setq cider-repl--stdin-request-id nil)))

(defun cider-repl--stdin-stop ()
  "Turn `cider-repl-stdin-mode' off in the current buffer."
  (cider-repl-stdin-mode -1))

(defun cider-repl--stdin-finish (repl id)
  "Stop reading input in REPL if the evaluation ID is the one that reads it."
  (when (buffer-live-p repl)
    (with-current-buffer repl
      (when (equal id cider-repl--stdin-request-id)
        (cider-repl-stdin-mode -1)))))

(defun cider-repl--stdin-watch-request (id)
  "Have the response that ends request ID turn `cider-repl-stdin-mode' off.
The current buffer is the REPL that the request was sent on."
  (when-let* ((callback (gethash id nrepl-pending-requests)))
    (let ((repl (current-buffer)))
      (puthash id
               (lambda (response)
                 (unwind-protect
                     (funcall callback response)
                   (when (member "done" (nrepl-dict-get response "status"))
                     (cider-repl--stdin-finish repl id))))
               nrepl-pending-requests))))

(defun cider-repl-read-stdin (repl id &optional select)
  "Have the input that the evaluation ID asked for typed in REPL.
Pop to REPL when SELECT is non-nil, which is for an evaluation that was
sent from another buffer.  Otherwise show REPL if it's not visible."
  (let (started)
    (with-current-buffer repl
      (unless (and cider-repl-stdin-mode (equal id cider-repl--stdin-request-id))
        (setq started t)
        (cider-repl-stdin-mode 1)
        (setq cider-repl--stdin-request-id id)
        (cider-repl--stdin-watch-request id)))
    (when started
      (cond
       (select
        (pop-to-buffer repl)
        (goto-char (point-max)))
       ;; An evaluation that takes a while can ask when the REPL is no longer
       ;; in view, and the message alone is easy to miss.
       ((not (get-buffer-window repl 'visible))
        (display-buffer repl)))
      (message "%s"
               (substitute-command-keys
                (format "Reading input in %s: \\<cider-repl-stdin-mode-map>\\[cider-repl-stdin-send-line] sends a line, \\[cider-repl-stdin-send-eof] ends the input, \\[cider-repl-stdin-send-file] sends a file, \\[cider-repl-stdin-edit] opens a buffer, \\<cider-repl-mode-map>\\[cider-interrupt] interrupts"
                        (buffer-name repl)))))))

(defun cider-repl--stdin-reading-p ()
  "Whether the evaluation that reads its input in this REPL is still running.
Turn `cider-repl-stdin-mode' off if it isn't."
  (or (and cider-repl--stdin-request-id
           (gethash cider-repl--stdin-request-id nrepl-pending-requests))
      (progn (cider-repl-stdin-mode -1) nil)))

(defun cider-repl--stdin-commit-input ()
  "Turn the text typed in the input area into output and return it.
It's followed by a newline in the buffer, but not in the text returned.
While the REPL waits for its own evaluation that puts the text where it was
typed.  At the prompt, which is where the input of an evaluation sent from
another buffer is typed, the text moves above the prompt."
  (let ((input (cider-repl--current-input))
        ;; The output before a prompt ends ahead of the newline that the
        ;; prompt starts on, unless it ended in one itself.
        (ends-line (save-excursion
                     (goto-char cider-repl-output-end)
                     (and (eolp) (not (bolp)) (not (eobp))))))
    (delete-region cider-repl-input-start-mark (point-max))
    (cider-repl--emit-output (current-buffer)
                             (concat (if ends-line "\n" "") input "\n")
                             'cider-repl-input-face)
    (when ends-line
      ;; The prompt now starts on the newline of the input.
      (save-excursion
        (goto-char cider-repl-output-end)
        (let ((inhibit-read-only t))
          (delete-char 1))))
    (goto-char (point-max))
    input))

(defun cider-repl-stdin-send-line ()
  "Send the line typed after the output to the evaluation that reads input."
  (interactive)
  (if (cider-repl--stdin-reading-p)
      (nrepl-request:stdin (concat (cider-repl--stdin-commit-input) "\n")
                           (cider-stdin-handler)
                           (current-buffer))
    (cider-repl-return)))

(defun cider-repl-stdin-send-eof ()
  "End the input of the evaluation that reads it in this REPL.
Text typed after the output is sent first, without a newline.  This is what
makes `read-line' return nil and lets `(slurp *in*)' finish."
  (interactive)
  (if (cider-repl--stdin-reading-p)
      (progn
        (cider-stdin-send (current-buffer)
                          (if (string-empty-p (cider-repl--current-input))
                              ""
                            (cider-repl--stdin-commit-input))
                          t))
    (call-interactively #'cider-doc-menu)))

(defun cider-repl-stdin-send-file (&optional eof)
  "Send the contents of a file to the evaluation that reads input.
With the prefix argument EOF the end of the input follows them."
  (interactive "P")
  (unless (cider-repl--stdin-reading-p)
    (user-error "No evaluation is reading its input here"))
  (cider-stdin-send-file (current-buffer) eof cider-repl--stdin-request-id))

(defun cider-repl-stdin-edit ()
  "Write the input of the evaluation that reads it in a buffer of its own.
See `cider-stdin-edit'."
  (interactive)
  (unless (cider-repl--stdin-reading-p)
    (user-error "No evaluation is reading its input here"))
  (cider-stdin-edit (current-buffer) cider-repl--stdin-request-id))

(defun cider-repl-return (&optional end-of-input)
  "Evaluate the current input string, or insert a newline.
Send the current input only if a whole expression has been entered,
i.e. the parenthesis are matched.
When END-OF-INPUT is non-nil, send the input even if the parentheses
are not balanced."
  (interactive "P")
  (cond
   (end-of-input
    (cider-repl--send-input))
   ((and (get-text-property (point) 'cider-old-input)
         (< (point) cider-repl-input-start-mark))
    (cider-repl--grab-old-input end-of-input))
   ((cider-repl--input-complete-p cider-repl-input-start-mark (point-max))
    (cider-repl--send-input t))
   (t
    (cider-repl-newline-and-indent)
    (message "[input not complete]"))))

(defun cider-repl--grab-old-input (replace)
  "Resend the old REPL input at point.
If REPLACE is non-nil the current input is replaced with the old
input; otherwise the new input is appended.  The old input has the
text property `cider-old-input'."
  (pcase-let ((`(,beg ,end) (cider-property-bounds 'cider-old-input)))
    (let ((old-input (buffer-substring beg end)) ;;preserve
          ;;properties, they will be removed later
          (offset (- (point) beg)))
      ;; Append the old input or replace the current input
      (cond (replace (goto-char cider-repl-input-start-mark))
            (t (goto-char (point-max))
               (unless (eq (char-before) ?\ )
                 (insert " "))))
      (delete-region (point) (point-max))
      (save-excursion
        (insert old-input)
        (when (equal (char-before) ?\n)
          (delete-char -1)))
      (forward-char offset))))

(defun cider-repl-closing-return ()
  "Evaluate the current input string after closing input.
Closes all open parentheses or bracketed expressions."
  (interactive)
  (goto-char (point-max))
  (save-restriction
    (narrow-to-region cider-repl-input-start-mark (point))
    (let ((matching-delimiter nil))
      (while (ignore-errors
               (save-excursion
                 (backward-up-list 1)
                 (setq matching-delimiter (cdr (syntax-after (point)))))
               t)
        (insert-char matching-delimiter))))
  (cider-repl-return))

(defun cider-repl-toggle-pretty-printing ()
  "Toggle pretty-printing in the REPL."
  (interactive)
  (setq cider-repl-use-pretty-printing (not cider-repl-use-pretty-printing))
  (message "Pretty printing in REPL %s."
           (if cider-repl-use-pretty-printing "enabled" "disabled")))

(defun cider-repl-toggle-content-types ()
  "Toggle content-type rendering in the REPL."
  (interactive)
  (setq cider-repl-use-content-types (not cider-repl-use-content-types))
  (message "Content-type support in REPL %s."
           (if cider-repl-use-content-types "enabled" "disabled")))

(defun cider-repl-toggle-clojure-font-lock ()
  "Toggle Clojure font-locking in the REPL."
  (interactive)
  (setq cider-repl-use-clojure-font-lock (not cider-repl-use-clojure-font-lock))
  (message "Clojure font-locking in REPL %s."
           (if cider-repl-use-clojure-font-lock "enabled" "disabled")))

(defun cider-repl-switch-to-other ()
  "Switch between the Clojure and ClojureScript REPLs for the current project."
  (interactive)
  ;; FIXME: implement cycling as session can hold more than two REPLs
  (let* ((this-repl (cider-current-repl 'infer 'ensure))
         (other-repl (car (seq-remove (lambda (r) (eq r this-repl)) (cider-repls nil t)))))
    (if other-repl
        (switch-to-buffer other-repl)
      (user-error "No other REPL in current session (%s)"
                  (cider--current-session-name)))))

(defvar cider-repl-clear-buffer-hook)

(defun cider-repl--clear-region (start end)
  "Delete the output and its overlays between START and END."
  (mapc #'delete-overlay (overlays-in start end))
  (delete-region start end))

(defun cider-repl-clear-buffer ()
  "Clear the currently visited REPL buffer completely.
See also the related commands `cider-repl-clear-output' and
`cider-find-and-clear-repl-output'."
  (interactive)
  (let ((inhibit-read-only t))
    (cider-repl--clear-region (point-min) cider-repl-prompt-start-mark)
    (cider-repl--clear-region cider-repl-output-start cider-repl-output-end)
    (when (< (point) cider-repl-input-start-mark)
      (goto-char cider-repl-input-start-mark))
    (recenter t))
  (run-hooks 'cider-repl-clear-buffer-hook))

(defun cider-repl-clear-output (&optional clear-repl)
  "Delete the output inserted since the last input.
With a prefix argument CLEAR-REPL it will clear the entire REPL buffer instead."
  (interactive "P")
  (if clear-repl
      (cider-repl-clear-buffer)
    (let ((inhibit-read-only t))
      (cider-repl--clear-region cider-repl-output-start cider-repl-output-end)
      (save-excursion
        (goto-char cider-repl-output-end)
        (insert-before-markers
         (propertize ";; output cleared\n" 'font-lock-face 'font-lock-comment-face))))))

(defun cider-repl-clear-banners ()
  "Delete the REPL banners."
  (interactive)
  ;; TODO: Improve the boundaries detecting logic
  ;; probably it should be based on text properties
  ;; the current implementation will clear warnings as well
  (let ((start (point-min))
        (end (save-excursion
               (goto-char (point-min))
               (cider-repl-next-prompt)
               (forward-line -1)
               (end-of-line)
               (point))))
    (when (< start end)
      (let ((inhibit-read-only t))
        (cider-repl--clear-region start (1+ end))))))

(defun cider-repl-clear-help-banner ()
  "Delete the help hint shown below the REPL banner."
  (interactive)
  (when-let* ((start (text-property-any (point-min) (point-max)
                                        'cider-repl-help-banner t))
              (end (or (next-single-property-change start 'cider-repl-help-banner)
                       (point-max))))
    (let ((inhibit-read-only t))
      (cider-repl--clear-region start end))))

(defun cider-repl-switch-ns-handler (buffer)
  "Make an nREPL evaluation handler for the REPL BUFFER's ns switching."
  (cider-make-eval-handler
   :buffer buffer
   :on-stdout (apply-partially #'cider-repl-emit-stdout buffer)
   :on-stderr (apply-partially #'cider-repl-emit-stderr buffer)
   :on-done (apply-partially #'cider-repl-emit-prompt buffer)))

(defun cider-repl-set-ns (ns)
  "Switch the namespace of the REPL buffer to NS.
If called from a cljc buffer act on both the Clojure and ClojureScript REPL
if there are more than one REPL present.  If invoked in a REPL buffer the
command will prompt for the name of the namespace to switch to."
  (interactive (list (if (or (derived-mode-p 'cider-repl-mode)
                             (null (cider-ns-form)))
                         (cider--read-ns "Switch to namespace")
                       (cider-current-ns))))
  (when (or (not ns) (equal ns ""))
    (user-error "No namespace selected"))
  (cider-map-repls :auto
    (lambda (connection)
      ;; NOTE: `require' and `in-ns' are special forms in ClojureScript.
      ;; That's why we eval them separately instead of combining them with `do'.
      (when cider-repl-require-ns-on-set
        (cider-sync-tooling-eval (format "(require '%s)" ns) nil connection))
      (let ((f (if (equal 'cljs
                          (with-current-buffer connection
                            cider-repl-type))
                   ;; For cljs, don't use cider-tooling-eval, because Piggieback will later change the ns (issue #3503):
                   #'cider-nrepl-send-eval-request
                 ;; When possible, favor cider-tooling-eval because it preserves *1, etc (commit 5f705b):
                 #'cider-tooling-eval)))
        (funcall f (format "(in-ns '%s)" ns)
                 (cider-repl-switch-ns-handler connection))))))


;;; Location References

(defcustom cider-locref-regexp-alist
  '((stdout-stacktrace "[ \t]\\(at \\([^$(]+\\).*(\\([^:()]+\\):\\([0-9]+\\))\\)" 1 2 3 4)
    (aviso-stacktrace  "^[ \t]*\\(\\([^$/ \t]+\\).*? +\\([^:]+\\): +\\([0-9]+\\)\\)" 1 2 3 4)
    (print-stacktrace  "\\[\\([^][$ \t]+\\).* +\\([^ \t]+\\) +\\([0-9]+\\)\\]" 0 1 2 3)
    (timbre-log        "\\(TRACE\\|INFO\\|DEBUG\\|WARN\\|ERROR\\) +\\(\\[\\([^:]+\\):\\([0-9]+\\)\\]\\)" 2 3 nil 4)
    (cljs-message      "at line \\([0-9]+\\) +\\(.*\\)$" 0 nil 2 1)
    (warning           "warning,? +\\(\\([^\n:]+\\):\\([0-9]+\\):[0-9]+\\)" 1 nil 2 3)
    (compilation       ".*compiling:(\\([^\n:)]+\\):\\([0-9]+\\):[0-9]+)" 0 nil 1 2))
  "Alist holding regular expressions for inline location references.
Each element in the alist has the form (NAME REGEXP HIGHLIGHT VAR FILE
LINE), where NAME is the identifier of the regexp, REGEXP - regexp matching
a location, HIGHLIGHT - sub-expression matching region to highlight on
mouse-over, VAR - sub-expression giving Clojure VAR to look up.  FILE is
currently only used when VAR is nil and must be full resource path in that
case."
  :type '(alist :key-type sexp)
  :package-version '(cider . "0.16.0"))

(defun cider--locref-at-point-1 (reg-list)
  "Workhorse for getting locref at point.
REG-LIST is an entry in `cider-locref-regexp-alist'."
  (beginning-of-line)
  ;; `seq-let' (rather than a `pcase' pattern) so a user-customized entry with
  ;; missing trailing fields still binds them to nil, as the old `nth' reads did.
  (seq-let (type regexp highlight var file line) reg-list
    (when (re-search-forward regexp (line-end-position) t)
      (let ((highlight (or highlight 0)))
        (list
         :type type
         :highlight (cons (match-beginning highlight) (match-end highlight))
         :var  (and var
                    (replace-regexp-in-string "_" "-"
                                              (match-string-no-properties var)
                                              nil t))
         :file (and file (match-string-no-properties file))
         :line (and line (string-to-number (match-string-no-properties line))))))))

(defun cider-locref-at-point (&optional pos)
  "Return a plist of components of the location reference at POS.
Limit search to current line only and return nil if no location has been
found.  Returned keys are :type, :highlight, :var, :file, :line, where
:highlight is a cons of positions, :var and :file are strings or nil, :line
is a number.  See `cider-locref-regexp-alist' for how to specify regexes
for locref look up."
  (save-excursion
    (goto-char (or pos (point)))
    ;; Regexp lookup on long lines can result in significant hangs #2532. We
    ;; assume that lines longer than 300 don't contain source references.
    (when (< (- (line-end-position) (line-beginning-position)) 300)
      (seq-some (lambda (rl) (cider--locref-at-point-1 rl))
                cider-locref-regexp-alist))))

(defun cider-jump-to-locref-at-point (&optional pos)
  "Identify location reference at POS and navigate to it.
This function is used from help-echo property inside REPL buffers and uses
regexes from `cider-locref-regexp-alist' to infer locations at point."
  (interactive)
  (if-let* ((loc (cider-locref-at-point pos)))
      (let* ((var (plist-get loc :var))
             (line (plist-get loc :line))
             (file (or
                    ;; 1) retrieve from info middleware
                    (when var
                      (or (cider-sync-request:ns-path var)
                          (nrepl-dict-get (cider-info-request :sym var) "file")))
                    (when-let* ((file (plist-get loc :file)))
                      ;; 2) file detected by the regexp
                      (let ((file-from-regexp (if (file-name-absolute-p file)
                                                  file
                                                ;; when not absolute, expand within the current project
                                                (when-let* ((proj (cider-project-dir)))
                                                  (expand-file-name file proj)))))
                        (or (when (file-readable-p file-from-regexp)
                              file-from-regexp)
                            ;; 3) infer ns from the abbreviated path
                            ;;    (common in reflection warnings)
                            (let ((ns (cider-path-to-ns file)))
                              (cider-sync-request:ns-path ns))))))))
        (if file
            (cider--jump-to-loc-from-info (nrepl-dict "file" file "line" line) t)
          (error "No source location for %s - you may need to adjust `cider-locref-regexp-alist' to match your logging format" var)))
    (user-error "No location reference at point")))

(defvar cider-locref-hoover-overlay
  (let ((o (make-overlay 1 1)))
    (overlay-put o 'category 'cider-error-hoover)
    ;; (overlay-put o 'face 'highlight)
    (overlay-put o 'pointer 'hand)
    (overlay-put o 'mouse-face 'highlight)
    (overlay-put o 'follow-link 'mouse)
    (overlay-put o 'keymap
                 (let ((map (make-sparse-keymap)))
                   (define-key map [return]  #'cider-jump-to-locref-at-point)
                   (define-key map [mouse-2] #'cider-jump-to-locref-at-point)
                   map))
    o)
  "Overlay used during hoovering on location references in REPL buffers.
One for all REPLs.")

(defun cider-locref-help-echo (_win buffer pos)
  "Function for help-echo property in REPL buffers.
WIN, BUFFER and POS are the window, buffer and point under mouse position."
  (with-current-buffer buffer
    (if-let* ((hl (plist-get (cider-locref-at-point pos) :highlight)))
        (move-overlay cider-locref-hoover-overlay (car hl) (cdr hl) buffer)
      (delete-overlay cider-locref-hoover-overlay))
    nil))


;;; History

(defcustom cider-repl-wrap-history nil
  "T to wrap history around when the end is reached."
  :type 'boolean
  :package-version '(cider . "0.4.0"))

;; These two vars contain the state of the last history search.  We
;; only use them if `last-command' was `cider-repl--history-replace',
;; otherwise we reinitialize them.

(defvar cider-repl-input-history-position -1
  "Newer items have smaller indices.")

(defvar cider-repl-history-pattern nil
  "The regexp most recently used for finding input history.")

(defvar cider-repl-input-history '()
  "History list of strings read from the REPL buffer.")

(defun cider-repl--add-to-input-history (string)
  "Add STRING to the input history.
Empty strings and duplicates are ignored."
  (unless (or (equal string "")
              (equal string (car cider-repl-input-history)))
    (push string cider-repl-input-history)))

(defun cider-repl-delete-current-input ()
  "Delete all text after the prompt."
  (goto-char (point-max))
  (delete-region cider-repl-input-start-mark (point-max)))

(defun cider-repl--replace-input (string)
  "Replace the current REPL input with STRING."
  (cider-repl-delete-current-input)
  (insert-and-inherit string))

(defun cider-repl--position-in-history (start-pos direction regexp)
  "Return the position of the history item starting at START-POS.
Search in DIRECTION for REGEXP.
Return -1 resp the length of the history if no item matches."
  ;; Loop through the history list looking for a matching line
  (let* ((step (pcase direction
                 ('forward -1)
                 ('backward 1)
                 (_ (error "Invalid direction: %s" direction))))
         (history cider-repl-input-history)
         (len (length history)))
    (cl-loop for pos = (+ start-pos step) then (+ pos step)
             if (< pos 0) return -1
             if (<= len pos) return len
             if (string-match-p regexp (nth pos history)) return pos)))

(defun cider-repl--history-replace (direction &optional regexp)
  "Replace the current input with the next line in DIRECTION.
DIRECTION is `forward' or `backward' (in the history list).
If REGEXP is non-nil, only lines matching REGEXP are considered."
  (setq cider-repl-history-pattern regexp)
  (let* ((min-pos -1)
         (max-pos (length cider-repl-input-history))
         (pos0 (cond ((cider-history-search-in-progress-p)
                      cider-repl-input-history-position)
                     (t min-pos)))
         (pos (cider-repl--position-in-history pos0 direction (or regexp "")))
         (msg nil))
    (cond ((and (< min-pos pos) (< pos max-pos))
           (cider-repl--replace-input (nth pos cider-repl-input-history))
           (setq msg (format "History item: %d" pos)))
          ((not cider-repl-wrap-history)
           (setq msg (cond ((= pos min-pos) "End of history")
                           ((= pos max-pos) "Beginning of history"))))
          (cider-repl-wrap-history
           (setq pos (if (= pos min-pos) max-pos min-pos))
           (setq msg "Wrapped history")))
    (when (or (<= pos min-pos) (<= max-pos pos))
      (when regexp
        (setq msg (concat msg "; no matching item"))))
    (message "%s%s" msg (cond ((not regexp) "")
                              (t (format "; current regexp: %s" regexp))))
    (setq cider-repl-input-history-position pos)
    (setq this-command 'cider-repl--history-replace)))

(defun cider-history-search-in-progress-p ()
  "Return t if a current history search is in progress."
  (eq last-command 'cider-repl--history-replace))

(defun cider-terminate-history-search ()
  "Terminate the current history search."
  (setq last-command this-command))

(defun cider-repl-previous-input ()
  "Cycle backwards through input history.
If the `last-command' was a history navigation command use the
same search pattern for this command.
Otherwise use the current input as search pattern."
  (interactive)
  (cider-repl--history-replace 'backward (cider-repl-history-pattern t)))

(defun cider-repl-next-input ()
  "Cycle forwards through input history.
See `cider-previous-input'."
  (interactive)
  (cider-repl--history-replace 'forward (cider-repl-history-pattern t)))

(defun cider-repl-forward-input ()
  "Cycle forwards through input history."
  (interactive)
  (cider-repl--history-replace 'forward (cider-repl-history-pattern)))

(defun cider-repl-backward-input ()
  "Cycle backwards through input history."
  (interactive)
  (cider-repl--history-replace 'backward (cider-repl-history-pattern)))

(defun cider-repl-previous-matching-input (regexp)
  "Find the previous input matching REGEXP."
  (interactive "sPrevious element matching (regexp): ")
  (cider-terminate-history-search)
  (cider-repl--history-replace 'backward regexp))

(defun cider-repl-next-matching-input (regexp)
  "Find then next input matching REGEXP."
  (interactive "sNext element matching (regexp): ")
  (cider-terminate-history-search)
  (cider-repl--history-replace 'forward regexp))

(defun cider-repl-history-pattern (&optional use-current-input)
  "Return the regexp for the navigation commands.
If USE-CURRENT-INPUT is non-nil, use the current input."
  (cond ((cider-history-search-in-progress-p)
         cider-repl-history-pattern)
        (use-current-input
         (cl-assert (<= cider-repl-input-start-mark (point)))
         (let ((str (cider-repl--current-input t)))
           (cond ((string-match-p "^[ \n]*$" str) nil)
                 (t (concat "^" (regexp-quote str))))))
        (t nil)))

;;; persistent history
(defcustom cider-repl-history-size 5000
  "The maximum number of items to keep in the REPL history."
  :type 'integer
  :safe #'integerp
  :package-version '(cider . "0.4.0"))

(defcustom cider-repl-history-file nil
  "File to save the persistent REPL history to.
If this is set to a path the history will be global to all projects.  If this is
set to `per-project', the history will be stored in a file (.cider-history) at
the root of each project."
  :type '(choice (const :tag "Don't save the history" nil)
                 (const :tag "A file in each project" per-project)
                 (file :tag "A file for all projects"))
  :package-version '(cider . "0.4.0"))

(defun cider-repl--history-read-filename ()
  "Ask the user which file to use, defaulting `cider-repl-history-file'."
  (read-file-name "Use CIDER REPL history file: "
                  cider-repl-history-file))

(defun cider-repl--history-read (filename)
  "Read history from FILENAME and return it.
It does not yet set the input history."
  (if (file-readable-p filename)
      (with-temp-buffer
        (insert-file-contents filename)
        (when (> (buffer-size (current-buffer)) 0)
          (read (current-buffer))))
    '()))

(defun cider-repl--find-dir-for-history ()
  "Find the first suitable directory to store the project's history."
  (seq-find
   (lambda (dir) (and dir (not (tramp-tramp-file-p dir))))
   (list nrepl-project-dir (cider-project-dir) default-directory)))

(defun cider-repl-history-load (&optional filename)
  "Load history from FILENAME into current session.
FILENAME defaults to the value of `cider-repl-history-file' but user
defined filenames can be used to read special history files.

The value of `cider-repl-input-history' is set by this function."
  (interactive (list (cider-repl--history-read-filename)))
  (cond
   (filename (setq cider-repl-history-file filename))
   ((equal 'per-project cider-repl-history-file)
    (make-local-variable 'cider-repl-input-history)
    (when-let* ((dir (cider-repl--find-dir-for-history)))
      (setq-local
       cider-repl-history-file (expand-file-name ".cider-history" dir)))))
  (when cider-repl-history-file
    (condition-case nil
        ;; TODO: probably need to set cider-repl-input-history-position as
        ;; well. In a fresh connection the newest item in the list is
        ;; currently not available.  After sending one input, everything
        ;; seems to work.
        (setq
         cider-repl-input-history
         (cider-repl--history-read cider-repl-history-file))
      (error
       (message
        "Malformed cider-repl-history-file: %s" cider-repl-history-file)))
    (add-hook 'kill-buffer-hook #'cider-repl-history-just-save t t)
    (add-hook 'kill-emacs-hook #'cider-repl-history-save-all)))

(defun cider-repl--history-write (filename)
  "Write history to FILENAME.
Currently coding system for writing the contents is hardwired to
utf-8-unix."
  (let* ((end (min (length cider-repl-input-history) cider-repl-history-size))
         ;; newest items are at the beginning of the list, thus 0
         (hist (seq-subseq cider-repl-input-history 0 end)))
    (cond
     ((file-writable-p filename)
      (let ((print-length nil) (print-level nil))
        (with-temp-file filename
          ;; TODO: really set cs for output
          ;; TODO: does cs need to be customizable?
          (insert ";; -*- coding: utf-8-unix -*-\n")
          (insert ";; Automatically written history of CIDER REPL session\n")
          (insert ";; Edit at your own risk\n\n")
          (prin1 (mapcar #'substring-no-properties hist) (current-buffer)))))
     ((not (file-directory-p (file-name-directory filename)))
      (message "Warning: Cannot write history file, directory does not exist: %s"
               (file-name-directory filename)))
     (t
      (error "History file not writable: %s" filename)))))

(defun cider-repl-history-save (&optional filename)
  "Save the current REPL input history to FILENAME.
FILENAME defaults to the value of `cider-repl-history-file'."
  (interactive (list (cider-repl--history-read-filename)))
  (let* ((file (or filename cider-repl-history-file)))
    (cider-repl--history-write file)))

(defun cider-repl-history-just-save ()
  "Just save the history to `cider-repl-history-file'.
This function is meant to be used in hooks to avoid lambda
constructs."
  (cider-repl-history-save cider-repl-history-file))

(defun cider-repl-history-save-all ()
  "Save all histories."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (equal major-mode 'cider-repl-mode)
        (cider-repl-history-just-save)))))


;;; History doctor

(defun cider-repl--history-entry-balanced-p (entry)
  "Return non-nil if ENTRY's parens balance under Clojure syntax."
  (with-temp-buffer
    (delay-mode-hooks (clojure-mode))
    (insert entry)
    (condition-case nil
        (progn (scan-sexps (point-min) (point-max)) t)
      (scan-error nil))))

(defun cider-repl--history-malformed-entries (history)
  "Return a list of (INDEX . ENTRY) cells for malformed entries in HISTORY.
An entry is malformed when its parens don't balance under Clojure syntax."
  (let ((idx 0) (out nil))
    (dolist (entry history)
      (when (and (stringp entry)
                 (not (cider-repl--history-entry-balanced-p entry)))
        (push (cons idx entry) out))
      (cl-incf idx))
    (nreverse out)))

(defun cider-repl--history-doctor-buffer ()
  "Get-or-create the doctor inspection buffer."
  (let ((buf (get-buffer-create "*cider-repl-history-doctor*")))
    (with-current-buffer buf
      (delay-mode-hooks (clojure-mode))
      (setq buffer-read-only t))
    buf))

(defun cider-repl--history-doctor-show (buf idx entry i total)
  "Display ENTRY at history index IDX in BUF, with progress header (I/TOTAL)."
  (with-current-buffer buf
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format ";; Malformed entry %d/%d -- history index %d, %d chars\n"
                      i total idx (length entry)))
      (insert ";; y = delete, n = keep, q = stop reviewing\n\n")
      (insert entry))
    (goto-char (point-min))))

(defun cider-repl--history-doctor-walk (repl malformed)
  "Walk MALFORMED entries and prompt the user to delete each.
MALFORMED is a list of (INDEX . ENTRY) cells against REPL's history.
Returns the list of deleted indices."
  (let ((buf (cider-repl--history-doctor-buffer))
        (total (length malformed))
        (i 0)
        (deleted nil)
        (done nil))
    (save-window-excursion
      (display-buffer buf)
      (unwind-protect
          (dolist (pair malformed)
            (unless done
              (cl-incf i)
              (let ((idx (car pair))
                    (entry (cdr pair)))
                (cider-repl--history-doctor-show buf idx entry i total)
                (pcase (read-char-choice
                        (format "Entry %d/%d (index %d) -- delete? (y/n/q) "
                                i total idx)
                        '(?y ?n ?q))
                  (?y (push idx deleted))
                  (?n nil)
                  (?q (setq done t))))))
        (kill-buffer buf)))
    (when deleted
      (with-current-buffer repl
        (dolist (idx (sort deleted #'>))
          (setq cider-repl-input-history
                (append (seq-take cider-repl-input-history idx)
                        (seq-drop cider-repl-input-history (1+ idx)))))))
    deleted))

(declare-function cider-current-repl "cider-session")
(defun cider-repl-history-doctor ()
  "Interactively review and delete malformed entries in the REPL history.

Walks `cider-repl-input-history' looking for entries whose parens don't
balance under Clojure syntax -- the kind of corruption that causes
`cider-history' to fail with \"Unmatched bracket or quote\" (see
issue #3915).  Each problematic entry is shown in a side buffer; answer
`y' to delete it, `n' to keep it, `q' to stop reviewing.  When done,
the history file is rewritten if `cider-repl-history-file' is set."
  (interactive)
  (let ((repl (or (and (derived-mode-p 'cider-repl-mode) (current-buffer))
                  (bound-and-true-p cider-history-repl-buffer)
                  (and (fboundp 'cider-current-repl) (cider-current-repl))
                  (user-error "No CIDER REPL available"))))
    (let* ((history (buffer-local-value 'cider-repl-input-history repl))
           (malformed (cider-repl--history-malformed-entries history))
           (total (length malformed)))
      (cond
       ((zerop total)
        (message "REPL history is clean (%d entries, all parse)."
                 (length history)))
       (t
        (message "Found %d malformed %s out of %d.  Reviewing..."
                 total (if (= total 1) "entry" "entries") (length history))
        (let ((deleted (cider-repl--history-doctor-walk repl malformed)))
          (cond
           ((null deleted)
            (message "No entries deleted."))
           (t
            (when cider-repl-history-file
              (with-current-buffer repl
                (cider-repl--history-write cider-repl-history-file)))
            (message "Deleted %d %s%s."
                     (length deleted)
                     (if (= 1 (length deleted)) "entry" "entries")
                     (if cider-repl-history-file
                         (format ", saved %s" cider-repl-history-file)
                       ""))))))))))


;;; REPL shortcuts
(defcustom cider-repl-shortcut-dispatch-char ?\,
  "Character used to distinguish REPL commands from Lisp forms."
  :type '(character)
  :package-version '(cider . "0.4.0"))

(defvar cider-repl-shortcuts (make-hash-table :test 'equal))

(defun cider-repl-add-shortcut (name handler)
  "Add a REPL shortcut command, defined by NAME and HANDLER."
  (puthash name handler cider-repl-shortcuts))

(declare-function cider-undef "cider-eval")
(declare-function cider-browse-ns "cider-browse-ns")
(declare-function cider-classpath "cider-classpath")
(declare-function cider-history "cider-history")
(declare-function cider-run "cider-mode")
(declare-function cider-ns-refresh "cider-ns")
(declare-function cider-ns-reload "cider-ns")
(declare-function cider-version "cider")
(declare-function cider-test-run-loaded-tests "cider-test")
(declare-function cider-test-run-project-tests "cider-test")
(cider-repl-add-shortcut "clear-output" #'cider-repl-clear-output)
(cider-repl-add-shortcut "clear" #'cider-repl-clear-buffer)
(cider-repl-add-shortcut "clear-banners" #'cider-repl-clear-banners)
(cider-repl-add-shortcut "clear-help-banner" #'cider-repl-clear-help-banner)
(cider-repl-add-shortcut "trim" #'cider-repl-trim-buffer)
(cider-repl-add-shortcut "ns" #'cider-repl-set-ns)
(cider-repl-add-shortcut "toggle-pprint" #'cider-repl-toggle-pretty-printing)
(cider-repl-add-shortcut "toggle-font-lock" #'cider-repl-toggle-clojure-font-lock)
(cider-repl-add-shortcut "toggle-content-types" #'cider-repl-toggle-content-types)
(cider-repl-add-shortcut "browse-ns" (lambda () (interactive) (cider-browse-ns (cider-current-ns))))
(cider-repl-add-shortcut "classpath" #'cider-classpath)
(cider-repl-add-shortcut "history" #'cider-history)
(cider-repl-add-shortcut "trace-ns" #'cider-toggle-trace-ns)
(cider-repl-add-shortcut "undef" #'cider-undef)
(cider-repl-add-shortcut "refresh" #'cider-ns-refresh)
(cider-repl-add-shortcut "reload" #'cider-ns-reload)
(cider-repl-add-shortcut "find-var" #'cider-find-var)
(cider-repl-add-shortcut "doc" #'cider-doc)
(cider-repl-add-shortcut "help" #'cider-repl-shortcuts-help)
(cider-repl-add-shortcut "test-ns" #'cider-test-run-ns-tests)
(cider-repl-add-shortcut "test-all" #'cider-test-run-loaded-tests)
(cider-repl-add-shortcut "test-project" #'cider-test-run-project-tests)
(cider-repl-add-shortcut "test-ns-with-filters" #'cider-test-run-ns-tests-with-filters)
(cider-repl-add-shortcut "test-all-with-filters" (lambda () (interactive) (cider-test-run-loaded-tests 'prompt-for-filters)))
(cider-repl-add-shortcut "test-project-with-filters" (lambda () (interactive) (cider-test-run-project-tests 'prompt-for-filters)))
(cider-repl-add-shortcut "test-report" #'cider-test-show-report)
(cider-repl-add-shortcut "run" #'cider-run)
(cider-repl-add-shortcut "conn-info" #'cider-describe-connection)
(cider-repl-add-shortcut "refcard" #'cider-repl-help)
(cider-repl-add-shortcut "startup" #'cider-repl-describe-startup)
(cider-repl-add-shortcut "version" #'cider-version)
(cider-repl-add-shortcut "require-repl-utils" #'cider-repl-require-repl-utils)
;; So many ways to quit :-)
(cider-repl-add-shortcut "adios" #'cider-quit)
(cider-repl-add-shortcut "sayonara" #'cider-quit)
(cider-repl-add-shortcut "quit" #'cider-quit)
(cider-repl-add-shortcut "restart" #'cider-restart)

(defconst cider-repl-shortcuts-help-buffer "*CIDER REPL Shortcuts Help*")

(defun cider-repl-shortcuts-help ()
  "Display a help buffer."
  (interactive)
  (ignore-errors (kill-buffer cider-repl-shortcuts-help-buffer))
  (with-current-buffer (get-buffer-create cider-repl-shortcuts-help-buffer)
    (insert "CIDER REPL shortcuts:\n\n")
    (maphash (lambda (k v) (insert (format "%s:\n\t%s\n" k v))) cider-repl-shortcuts)
    (goto-char (point-min))
    (help-mode)
    (display-buffer (current-buffer) t))
  (cider-repl-handle-shortcut)
  (current-buffer))

(defun cider-repl--available-shortcuts ()
  "Return the available REPL shortcuts."
  (cider-util--hash-keys cider-repl-shortcuts))

(defun cider-repl-handle-shortcut ()
  "Execute a REPL shortcut."
  (interactive)
  (if (> (point) cider-repl-input-start-mark)
      (insert (string cider-repl-shortcut-dispatch-char))
    (let ((command (completing-read "Command: "
                                    (cider-repl--available-shortcuts))))
      (if (not (equal command ""))
          (let ((command-func (gethash command cider-repl-shortcuts)))
            (if command-func
                (call-interactively command-func)
              (error "Unknown command %S.  Available commands: %s"
                     command-func
                     (mapconcat #'identity (cider-repl--available-shortcuts) ", "))))
        (error "No command selected")))))


;;;;; CIDER REPL mode
(defvar cider-repl-mode-hook nil
  "Hook executed when entering `cider-repl-mode'.")

(defconst cider-repl--prettify-symbols-alist
  '(("fn" . ?λ))
  "Alist used to seed `prettify-symbols-alist' in the REPL buffer.")

(declare-function cider-toggle-trace-ns "cider-tracing")
(declare-function cider-toggle-trace-var "cider-tracing")
(declare-function cider-find-resource "cider-find")
(declare-function cider-find-ns "cider-find")
(declare-function cider-find-keyword "cider-find")
(declare-function cider-find-var "cider-find")
(declare-function cider-switch-to-last-clojure-buffer "cider-mode")
(declare-function cider-macroexpand-1 "cider-macroexpansion")
(declare-function cider-macroexpand-all "cider-macroexpansion")
(declare-function cider-macroexpand-menu "cider-macroexpansion")
(declare-function cider-selector "cider-selector")
(declare-function cider-jack-in-clj "cider")
(declare-function cider-jack-in-cljs "cider")
(declare-function cider-connect-clj "cider")
(declare-function cider-connect-cljs "cider")
(declare-function cider-start-menu "cider")
(declare-function cider-trace-menu "cider-tracing")

(defvar cider-repl-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-d") #'cider-doc-menu)
    (define-key map (kbd "C-c ,")   #'cider-test-menu)
    (define-key map (kbd "C-c C-t") #'cider-test-menu)
    (define-key map (kbd "M-.") #'cider-find-var)
    (define-key map (kbd "C-c C-.") #'cider-find-ns)
    (define-key map (kbd "C-c C-:") #'cider-find-keyword)
    (define-key map (kbd "M-,") #'cider-pop-back)
    (define-key map (kbd "C-c M-.") #'cider-find-resource)
    (define-key map (kbd "RET") #'cider-repl-return)
    (define-key map (kbd "TAB") #'cider-repl-tab)
    (define-key map (kbd "C-<return>") #'cider-repl-closing-return)
    (define-key map (kbd "C-j") #'cider-repl-newline-and-indent)
    (define-key map (kbd "C-c C-o") #'cider-repl-clear-output)
    (define-key map (kbd "C-c C-h") #'cider-repl-help)
    (define-key map (kbd "C-c M-n") #'cider-repl-set-ns)
    (define-key map (kbd "C-c C-u") #'cider-repl-kill-input)
    (define-key map (kbd "C-S-a") #'cider-repl-bol-mark)
    (define-key map [S-home] #'cider-repl-bol-mark)
    (define-key map (kbd "C-<up>") #'cider-repl-backward-input)
    (define-key map (kbd "C-<down>") #'cider-repl-forward-input)
    (define-key map (kbd "M-p") #'cider-repl-previous-input)
    (define-key map (kbd "M-n") #'cider-repl-next-input)
    (define-key map (kbd "M-r") #'cider-repl-previous-matching-input)
    (define-key map (kbd "M-s") #'cider-repl-next-matching-input)
    (define-key map (kbd "C-c C-n") #'cider-repl-next-prompt)
    (define-key map (kbd "C-c C-p") #'cider-repl-previous-prompt)
    (define-key map (kbd "C-c C-b") #'cider-interrupt)
    (define-key map (kbd "C-c C-c") #'cider-interrupt)
    (define-key map (kbd "C-c C-m") #'cider-macroexpand-1)
    (define-key map (kbd "C-c M-m") #'cider-macroexpand-menu)
    (define-key map (kbd "C-c C-s") #'sesman-map)
    (define-key map (kbd "C-c C-z") #'cider-switch-to-last-clojure-buffer)
    (define-key map (kbd "C-c M-o") #'cider-repl-switch-to-other)
    (define-key map (kbd "C-c M-s") #'cider-selector)
    (define-key map (kbd "C-c M-d") #'cider-describe-connection)
    (define-key map (kbd "C-c C-q") #'cider-quit)
    (define-key map (kbd "C-c M-r") #'cider-restart)
    (define-key map (kbd "C-c M-i") #'cider-inspect)
    (define-key map (kbd "C-c M-p") #'cider-history)
    (define-key map (kbd "C-c M-t") #'cider-trace-menu)
    (define-key map (kbd "C-c C-x") #'cider-start-menu)
    ;; Shadow the global `eval-last-sexp' (Emacs Lisp) so `C-x C-e' is an
    ;; explicit no-op in the REPL rather than evaluating the Clojure text as
    ;; Emacs Lisp.  Evaluate at the prompt instead.
    (define-key map (kbd "C-x C-e") #'undefined)
    ;; Deprecated REPL-only aliases; the canonical bindings live in the
    ;; `C-c C-x' start map, shared with `cider-mode'.
    ;; Soft-deprecated since the `C-c C-x' start map landed in 0.18.0; now
    ;; formally warned (the warning mechanism itself arrived in 2.0.0).
    (cider--define-deprecated-key map "C-c M-j" #'cider-jack-in-clj "C-c C-x j j" "0.18.0")
    (cider--define-deprecated-key map "C-c M-J" #'cider-jack-in-cljs "C-c C-x j s" "0.18.0")
    (cider--define-deprecated-key map "C-c M-c" #'cider-connect-clj "C-c C-x c j" "0.18.0")
    (cider--define-deprecated-key map "C-c M-C" #'cider-connect-cljs "C-c C-x c s" "0.18.0")

    (define-key map (string cider-repl-shortcut-dispatch-char) #'cider-repl-handle-shortcut)
    (easy-menu-define cider-repl-mode-menu map
      "Menu for CIDER's REPL mode"
      `("REPL"
        ["Complete symbol" complete-symbol]
        "--"
        ,cider-doc-easy-menu
        "--"
        ("Find"
         ["Find definition" cider-find-var]
         ["Find namespace" cider-find-ns]
         ["Find resource" cider-find-resource]
         ["Find keyword" cider-find-keyword]
         ["Go back" cider-pop-back])
        "--"
        ["Switch to Clojure buffer" cider-switch-to-last-clojure-buffer]
        ["Switch to other REPL" cider-repl-switch-to-other]
        "--"
        ("Macroexpand"
         ["Macroexpand-1" cider-macroexpand-1]
         ["Macroexpand-all" cider-macroexpand-all])
        "--"
        ,cider-test-easy-menu
        "--"
        ["Run project (-main function)" cider-run]
        ["Inspect" cider-inspect]
        ["Toggle var tracing" cider-toggle-trace-var]
        ["Toggle ns tracing" cider-toggle-trace-ns]
        ["Refresh loaded code" cider-ns-refresh]
        "--"
        ["Set REPL ns" cider-repl-set-ns]
        ["Toggle pretty printing" cider-repl-toggle-pretty-printing]
        ["Toggle Clojure font-lock" cider-repl-toggle-clojure-font-lock]
        ["Toggle rich content types" cider-repl-toggle-content-types]
        ["Require REPL utils" cider-repl-require-repl-utils]
        "--"
        ["Browse classpath" cider-classpath]
        ["Browse classpath entry" cider-open-classpath-entry]
        ["Browse namespace" cider-browse-ns]
        ["Browse all namespaces" cider-browse-ns-all]
        ["Browse spec" cider-browse-spec]
        ["Browse all specs" cider-browse-spec-all]
        ["Browse REPL input history" cider-history]
        "--"
        ["Next prompt" cider-repl-next-prompt]
        ["Previous prompt" cider-repl-previous-prompt]
        ["Clear output" cider-repl-clear-output]
        ["Clear buffer" cider-repl-clear-buffer]
        ["Trim buffer" cider-repl-trim-buffer]
        ["Clear banners" cider-repl-clear-banners]
        ["Clear help banner" cider-repl-clear-help-banner]
        ["Kill input" cider-repl-kill-input]
        "--"
        ["Interrupt evaluation" cider-interrupt]
        "--"
        ["Connection info" cider-describe-connection]
        ["Startup info" cider-repl-describe-startup]
        "--"
        ["Close ancillary buffers" cider-close-ancillary-buffers]
        ["Quit" cider-quit]
        ["Restart" cider-restart]
        "--"
        ["Clojure Cheatsheet" cider-cheatsheet]
        "--"
        ["A sip of CIDER" cider-drink-a-sip]
        ["View REPL reference" cider-repl-help]
        ["View user manual" cider-view-manual]
        ["View quick reference card" cider-view-refcard]
        ["Diagnose your setup" cider-doctor]
        ["Report a bug" cider-report-bug]
        ["Version info" cider-version]))
    map))

(sesman-install-menu cider-repl-mode-map)

(defun cider-repl-wrap-fontify-function (func)
  "Return a function that will call FUNC narrowed to input region."
  (lambda (beg end &rest rest)
    (when (and cider-repl-input-start-mark
               (> end cider-repl-input-start-mark))
      (save-restriction
        (narrow-to-region cider-repl-input-start-mark (point-max))
        (let ((font-lock-dont-widen t))
          (apply func (max beg cider-repl-input-start-mark) end rest))))))

(declare-function cider-complete-at-point "cider-completion")
(defvar cider--static-font-lock-keywords)

(defun cider-repl-setup-paredit ()
  "Override the paredit-RET binding in cider-repl-mode."
  (let ((oldmap (cdr (assoc 'paredit-mode minor-mode-map-alist)))
        (newmap (make-sparse-keymap)))
    (set-keymap-parent newmap oldmap)
    (define-key newmap (kbd "RET") nil)
    (setq-local minor-mode-overriding-map-alist
                (cons `(paredit-mode . ,newmap) minor-mode-overriding-map-alist))))

(define-derived-mode cider-repl-mode fundamental-mode "REPL"
  "Major mode for Clojure REPL interactions.

\\{cider-repl-mode-map}"
  (clojure-mode-variables)
  (clojure-font-lock-setup)
  (font-lock-add-keywords nil cider--static-font-lock-keywords)
  (setq-local sesman-system 'CIDER)
  (setq-local font-lock-fontify-region-function
              (cider-repl-wrap-fontify-function font-lock-fontify-region-function))
  (setq-local font-lock-unfontify-region-function
              (cider-repl-wrap-fontify-function font-lock-unfontify-region-function))
  (set-syntax-table cider-repl-mode-syntax-table)
  ;; #3102: honor the `syntax-table' text property that `cider-repl--emit-output'
  ;; puts on output, so unbalanced parens in output don't break sexp commands.
  (setq-local parse-sexp-lookup-properties t)
  ;; ...but don't let it travel with text yanked from output into the input,
  ;; where the parens have to count again for `cider-repl--input-complete-p'.
  (setq-local yank-excluded-properties (cons 'syntax-table yank-excluded-properties))
  (cider-eldoc-setup)
  ;; At the REPL, we define beginning-of-defun and end-of-defun to be
  ;; the start of the previous prompt or next prompt respectively.
  ;; Notice the interplay with `cider-repl-beginning-of-defun'.
  (setq-local beginning-of-defun-function #'cider-repl-mode-beginning-of-defun)
  (setq-local end-of-defun-function #'cider-repl-mode-end-of-defun)
  (setq-local prettify-symbols-alist cider-repl--prettify-symbols-alist)
  ;; apply dir-local variables to REPL buffers
  (hack-dir-local-variables-non-file-buffer)
  (cider-repl-history-load)
  (add-hook 'completion-at-point-functions #'cider-complete-at-point nil t)
  (add-hook 'paredit-mode-hook (lambda () (clojure-paredit-setup cider-repl-mode-map)))
  (cider-repl-setup-paredit))

(provide 'cider-repl)

;;; cider-repl.el ends here
