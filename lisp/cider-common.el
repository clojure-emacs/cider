;;; cider-common.el --- Common use functions         -*- lexical-binding: t; -*-

;; Copyright © 2015-2026  Artur Malabarba

;; Author: Artur Malabarba <bruce.connor.am@gmail.com>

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

;; Common functions that are useful in both Clojure buffers and REPL
;; buffers.

;;; Code:

(require 'subr-x)
(require 'nrepl-dict)
(require 'cider-util)
(require 'xref)
(require 'tramp)

(defcustom cider-prompt-for-symbol nil
  "Controls when to prompt for symbol when a command requires one.

When non-nil, always prompt, and use the symbol at point as the default
value at the prompt.

When nil, attempt to use the symbol at point for the command, and only
prompt if that throws an error."
  :type '(choice (const :tag "always" t)
                 (const :tag "dwim" nil))
  :group 'cider
  :package-version '(cider . "0.9.0"))

(defcustom cider-use-completing-read-for-symbol nil
  "Whether symbol prompts read the symbol via `completing-read'.

When non-nil, prompts that ask for a Clojure symbol (e.g. `cider-doc',
`cider-find-var') use `completing-read' over a dynamic, runtime-backed
collection, so they compose with `completing-read' UIs such as Vertico,
Ivy and Helm, and show type/namespace annotations for the candidates.

When nil (the default for now), those prompts use a plain minibuffer read
with the traditional \\<cider-minibuffer-map>\\[complete-symbol] completion."
  :type 'boolean
  :group 'cider
  :package-version '(cider . "2.1.0"))

(defcustom cider-special-mode-truncate-lines t
  "If non-nil, contents of CIDER's special buffers will be line-truncated.
Should be set before loading CIDER."
  :type 'boolean
  :group 'cider
  :package-version '(cider . "0.15.0"))

(defconst cider-auto-select-buffer-features
  '(error test-report doc inspector cheatsheet log-frameworks
          apropos xref browse-ns browse-spec classpath macroexpansion
          clojuredocs trace tap profile output nrepl-info repl-help)
  "The popup buffers that `cider-auto-select-buffer' can tell apart.")

(defcustom cider-auto-select-buffer t
  "Whether CIDER should select the auxiliary buffers it displays.
This is consulted whenever CIDER pops up a buffer to show you something
\(the error buffer, the test report, the doc buffer, the inspector, and so
on): if t, the new window is selected; if nil, the buffer is displayed
without stealing focus.

It can also be a list of feature symbols, selecting only those buffers, or
a list of feature symbols that starts with `not', selecting all the buffers
but those.  The recognized symbols are:

- `error', `test-report', `doc', `inspector', `cheatsheet' and
  `log-frameworks';
- `apropos', `classpath', `clojuredocs' and `macroexpansion';
- `xref' (the function references and dependencies, and the trees of the
  \"who\" commands);
- `browse-ns' and `browse-spec' (the namespace and the spec browsers);
- `trace' (the trace buffer and the list of traced vars) and `tap';
- `profile' (the list of what's profiled);
- `output' (the buffer evaluation output goes to when
  `cider-eval-output-destination' is `output-buffer');
- `nrepl-info' (the nREPL session and middleware listings);
- `repl-help' (the REPL's quick reference and startup report).

A few buffers aren't affected by this option.  The ones you have to be in
to use them (the scratch buffer, the REPL history, the log buffer, the
macrostep buffer, the buffer the debugger creates when it can't find the
code it's stepping through) and the `cider-doctor' report are always
selected.  The pretty-printed result buffer and the refresh log never are.

This option subsumes the older per-feature options (e.g.
`cider-auto-select-error-buffer'), which are obsolete, but still take
precedence when customized."
  :type (let ((features `(choice ,@(mapcar (lambda (feature) `(const ,feature))
                                          cider-auto-select-buffer-features))))
          `(choice (const :tag "Select all popup buffers" t)
                   (const :tag "Never select popup buffers" nil)
                   (repeat :tag "Select only these buffers" ,features)
                   (cons :tag "Select all but these buffers"
                         (const not) (repeat ,features))))
  :group 'cider
  :package-version '(cider . "2.1.0"))

(defun cider-auto-select-buffer-p (feature legacy-value)
  "Whether the FEATURE popup buffer should be selected when displayed.
Consults `cider-auto-select-buffer', unless LEGACY-VALUE (the value of
FEATURE's obsolete auto-select option) is something other than the symbol
`default', in which case LEGACY-VALUE takes precedence."
  (cond ((not (eq legacy-value 'default)) legacy-value)
        ((eq (car-safe cider-auto-select-buffer) 'not)
         (not (memq feature (cdr cider-auto-select-buffer))))
        ((listp cider-auto-select-buffer) (memq feature cider-auto-select-buffer))
        (t cider-auto-select-buffer)))

(defun cider-auto-select-pop-to-buffer (buffer feature)
  "Display BUFFER, the popup buffer of FEATURE, and return it.
Select its window if `cider-auto-select-buffer' says so."
  (if (cider-auto-select-buffer-p feature 'default)
      (pop-to-buffer buffer)
    (display-buffer buffer))
  buffer)

(defun cider--should-prompt-for-symbol (&optional invert)
  "Return the value of the variable `cider-prompt-for-symbol'.
Optionally invert the value, if INVERT is truthy."
  (if invert (not cider-prompt-for-symbol) cider-prompt-for-symbol))

(defun cider-prompt-for-symbol-function (&optional invert)
  "Prompt for symbol if funcall `cider--should-prompt-for-symbol' is truthy.
Otherwise attempt to use the symbol at point for the command, and only
prompt if that throws an error.

INVERT inverts the semantics of the function `cider--should-prompt-for-symbol'."
  (if (cider--should-prompt-for-symbol invert)
      #'cider-read-symbol-name
    #'cider-try-symbol-at-point))

(defun cider--kw-to-symbol (kw)
  "Convert the keyword KW to a symbol."
  (when kw
    (replace-regexp-in-string "\\`:+" "" kw)))

;;; Minibuffer
(defvar cider-minibuffer-history '()
  "History list of expressions read from the minibuffer.")

(defvar cider-symbol-history '()
  "History list of symbols read from the minibuffer.")

(defvar cider-minibuffer-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map minibuffer-local-map)
    (define-key map (kbd "TAB") #'complete-symbol)
    (define-key map (kbd "M-TAB") #'complete-symbol)
    map)
  "Minibuffer keymap used for reading Clojure expressions.")

(defconst cider--prompt-default-max-width 40
  "How much of a default value a prompt shows.")

(declare-function truncate-string-ellipsis "mule-util")

(defun cider--format-prompt (prompt &optional default)
  "Return PROMPT with DEFAULT shown the way `format-prompt' shows it.
PROMPT may end in a colon and a space, which are dropped first.  Only the
start of a DEFAULT that is long or spans several lines is shown."
  (format-prompt
   (replace-regexp-in-string ":?[ \t]*\\'" "" prompt)
   (when (and default (not (string-empty-p default)))
     (let* ((line (car (split-string default "\n")))
            (shown (truncate-string-to-width
                    line cider--prompt-default-max-width nil nil t)))
       (if (and (equal shown line) (not (equal line default)))
           (concat line (truncate-string-ellipsis))
         shown)))))

(declare-function cider-complete-at-point "cider-completion")
(declare-function cider-eldoc "cider-eldoc")
(declare-function cider-current-ns "cider-client")
(defvar cider-buffer-ns)

(defun cider--minibuffer-suggestions (suggestions)
  "Return a `minibuffer-default-add-function' that offers SUGGESTIONS.
SUGGESTIONS is a function returning a list of strings, nils among them
being skipped.  It is called in the window the minibuffer was entered from,
the first time \\[next-history-element] runs out of defaults, so a prompt
answered without it never pays for them.  The defaults come first and the
completion candidates, if the prompt has any, last."
  (lambda ()
    (let ((suggested (when-let* ((window (minibuffer-selected-window)))
                       (with-selected-window window
                         (funcall suggestions)))))
      (delete-dups (append (ensure-list minibuffer-default)
                           (mapcar #'substring-no-properties
                                   (delq nil suggested))
                           (minibuffer-default-add-completions))))))

(defun cider--symbol-suggestions ()
  "Return the symbols a symbol prompt called from here is likely after.
These are the symbol at point, the name of the definition around point and
that name qualified with the namespace of the buffer."
  (let ((defun-name (ignore-errors (add-log-current-defun)))
        (ns (cider-current-ns 'no-default)))
    (list (cider--kw-to-symbol (cider-symbol-at-point 'look-back))
          defun-name
          (when (and defun-name ns)
            (concat ns "/" defun-name)))))

(defun cider--expression-suggestions ()
  "Return the expressions an expression prompt called from here is likely after.
These are the form at point, the text of the active region and the result
of the last evaluation."
  (list (cider-sexp-at-point)
        (when (use-region-p)
          (buffer-substring-no-properties (region-beginning) (region-end)))
        "*1"))

(defun cider--minibuffer-setup-function (&optional capf suggestions)
  "Return a function that prepares the minibuffer for reading Clojure.
The minibuffer takes the namespace of the buffer this is called from, so
that completion and eldoc resolve what is typed as they would there.  If
CAPF is non-nil, the minibuffer also completes the symbol at point.
SUGGESTIONS, a function, is what `cider--minibuffer-suggestions' takes."
  (let ((ns (cider-current-ns 'no-default)))
    (lambda ()
      (set-syntax-table clojure-mode-syntax-table)
      (when ns
        (setq-local cider-buffer-ns ns))
      (when suggestions
        (setq-local minibuffer-default-add-function
                    (cider--minibuffer-suggestions suggestions)))
      (when capf
        (add-hook 'completion-at-point-functions
                  #'cider-complete-at-point nil t))
      (setq-local eldoc-documentation-function #'cider-eldoc)
      (run-hooks 'eval-expression-minibuffer-setup-hook))))

(defun cider-read-from-minibuffer (prompt &optional default skip-colon initial history
                                          suggestions)
  "Read a string of Clojure from the minibuffer, prompting with PROMPT.
DEFAULT, if non-nil, is shown in the prompt and returned when nothing is
typed.  PROMPT may end in \": \" or leave that out.  If SKIP-COLON is
non-nil, PROMPT is used as it is.

INITIAL is the text the minibuffer starts with, for the few commands that
hand over a form to complete; it is a string or a cons (STRING . POSITION),
as in `read-from-minibuffer'.  HISTORY is the history list to use, which
is `cider-minibuffer-history' if nil.  SUGGESTIONS is a function returning
what to offer after DEFAULT, `cider--expression-suggestions' if nil.

A DEFAULT that is a cons is taken as INITIAL, which is how the callers
written for older versions asked for a form to edit."
  (when (consp default)
    (setq initial default
          default nil))
  (minibuffer-with-setup-hook (cider--minibuffer-setup-function
                               'capf (or suggestions #'cider--expression-suggestions))
    (let ((input (read-from-minibuffer (if skip-colon
                                           prompt
                                         (cider--format-prompt prompt default))
                                       initial
                                       cider-minibuffer-map nil
                                       (or history 'cider-minibuffer-history)
                                       default)))
      (if (and default (string-empty-p input))
          default
        input))))

(declare-function cider--symbol-completion-table "cider-completion")
(defun cider-completing-read-symbol (prompt &optional default)
  "Read a Clojure symbol with PROMPT via `completing-read'.
DEFAULT, typically the symbol at point, is offered as the default value.
Candidates come from the runtime through a dynamic collection, so this works
with `completing-read'-based UIs (Vertico, Ivy, Helm, ...) without fetching
every symbol up front, and it honors the user's completion styles and
annotations."
  (minibuffer-with-setup-hook (cider--minibuffer-setup-function
                               nil #'cider--symbol-suggestions)
    (let ((input (completing-read
                  (cider--format-prompt prompt default)
                  (cider--symbol-completion-table)
                  nil nil nil 'cider-symbol-history default)))
      (if (string-empty-p input) (or default input) input))))

(defun cider--read-symbol (prompt &optional default)
  "Read a Clojure symbol with PROMPT, defaulting to DEFAULT.
Dispatches on `cider-use-completing-read-for-symbol' between the
`completing-read' collection and the traditional minibuffer read."
  (if cider-use-completing-read-for-symbol
      (cider-completing-read-symbol prompt default)
    (cider-read-from-minibuffer prompt default nil nil 'cider-symbol-history
                                #'cider--symbol-suggestions)))

(defvar cider-namespace-history '()
  "History list of namespaces read from the minibuffer.")

(declare-function cider-sync-request:ns-list "cider-client")

(defun cider--read-ns (prompt &optional default)
  "Read the name of a namespace with PROMPT, completing over the loaded ones.
DEFAULT, if non-nil, is shown in the prompt and returned when nothing is
typed, which returns an empty string otherwise.  The namespace of the
buffer and a namespace named at point are offered after it."
  (let* ((namespaces (cider-sync-request:ns-list))
         ;; the name of a namespace taken from a buffer is fontified
         (default (and default (substring-no-properties default)))
         (suggestions (lambda ()
                        (list (cider-current-ns 'no-default)
                              (car (member (cider-symbol-at-point 'look-back)
                                           namespaces))))))
    (minibuffer-with-setup-hook
        (lambda ()
          (setq-local minibuffer-default-add-function
                      (cider--minibuffer-suggestions suggestions)))
      (completing-read (cider--format-prompt prompt default)
                       (cider--completion-table-with-category
                        namespaces 'cider-namespace)
                       nil nil nil 'cider-namespace-history default))))

(defun cider-read-symbol-name (prompt callback)
  "Read a symbol name using PROMPT with a default of the one at point.
Use CALLBACK as the completing read var callback."
  (funcall callback (cider--read-symbol
                     prompt
                     ;; if the thing at point is a keyword we treat it as symbol
                     (cider--kw-to-symbol (cider-symbol-at-point 'look-back)))))

(defun cider-try-symbol-at-point (prompt callback)
  "Call CALLBACK with symbol at point.
On failure, read a symbol name using PROMPT and call CALLBACK with that."
  (condition-case nil
      (funcall callback (cider--kw-to-symbol (cider-symbol-at-point 'look-back)))
    (error (funcall callback (cider--read-symbol prompt)))))

(declare-function cider-mode "cider-mode")
(declare-function cider-current-repl "cider-session")
(defvar cider--pinned-repl-buffer)

(defun cider--pin-repl-if-out-of-project (repl)
  "Pin REPL onto the current buffer if its file is outside REPL's project.
When jumping to a definition or resource that lives outside the
originating session's project directory (typically a dependency's
source), associate the buffer with REPL via `cider--pinned-repl-buffer'
so that CIDER commands invoked there target the session the buffer was
navigated from.  Buffers inside the project directory are left untouched
so they keep tracking the current session."
  (when-let* ((repl (and (buffer-live-p repl) repl))
              (file (buffer-file-name)))
    (let ((proj-dir (buffer-local-value 'nrepl-project-dir repl)))
      (when (or (null proj-dir)
                (not (string-prefix-p (file-name-as-directory (file-truename proj-dir))
                                      (file-truename file))))
        (setq-local cider--pinned-repl-buffer repl)))))

(defcustom cider-jump-to-pop-to-buffer-actions
  '((display-buffer-reuse-window display-buffer-same-window))
  "Determine what window `cider-jump-to' uses.
The value is passed as the `action' argument to `pop-to-buffer'.

The default value means:

- If the target file is already visible in a window, reuse it (switch to it).
- Otherwise, open the target buffer in the current window.

For further details, see https://docs.cider.mx/cider/config/basic_config.html#control-what-window-to-use-when-jumping-to-a-definition"
  :type 'sexp
  :group 'cider
  :package-version '(cider . "0.24.0"))

(defun cider-jump-to (buffer &optional pos other-window)
  "Push current point onto marker ring, and jump to BUFFER and POS.
POS can be either a number, a cons, or a symbol.
If a number, it is the character position (the point).
If a cons, it specifies the position as (LINE . COLUMN).  COLUMN can be nil.
If a symbol, `cider-jump-to' searches for something that looks like the
symbol's definition in the file.
If OTHER-WINDOW is non-nil don't reuse current window."
  ;; Capture the originating session before `pop-to-buffer' moves us to the
  ;; target buffer, so out-of-project targets can be pinned to it below.
  (let ((origin-repl (ignore-errors (cider-current-repl))))
    (with-no-warnings
      (xref-push-marker-stack))
    (if other-window
        (pop-to-buffer buffer 'display-buffer-pop-up-window)
      (pop-to-buffer buffer cider-jump-to-pop-to-buffer-actions))
    (with-current-buffer buffer
      (widen)
      (goto-char (point-min))
      (cider-mode +1)
      (cider--pin-repl-if-out-of-project origin-repl)
      (let ((status
             (cond
              ;; Line-column specification.
              ((consp pos)
               (forward-line (1- (or (car pos) 1)))
               (if (cdr pos)
                   (move-to-column (cdr pos))
                 (back-to-indentation)))
              ;; Point specification.
              ((numberp pos)
               (goto-char pos))
              ;; Symbol or string.
              (pos
               ;; Try to find (def full-name ...).
               (if (or (save-excursion
                         (search-forward-regexp (format "(def.*\\s-\\(%s\\)" (regexp-quote pos))
                                                nil 'noerror))
                       (let ((name (replace-regexp-in-string ".*/" "" pos)))
                         ;; Try to find (def name ...).
                         (or (save-excursion
                               (search-forward-regexp (format "(def.*\\s-\\(%s\\)" (regexp-quote name))
                                                      nil 'noerror))
                             ;; Last resort, just find the first occurrence of `name'.
                             (save-excursion
                               (search-forward name nil 'noerror)))))
                   (goto-char (match-beginning 0))
                 (message "Can't find %s in %s" pos (buffer-file-name))
                 'not-found))
              (t 'not-found))))
        (unless (eq status 'not-found)
          ;; Make sure the location we jump to is centered within the target window
          (recenter))))))

(defun cider--find-buffer-for-file (file)
  "Return a buffer visiting FILE.
If FILE is a temp buffer name, return that buffer."
  (if (string-prefix-p "*" file)
      file
    (and file
         (not (cider--tooling-file-p file))
         (cider-find-file file))))

(defun cider--jump-to-loc-from-info (info &optional other-window)
  "Jump to location give by INFO.
INFO object is returned by `cider-var-info' or `cider-member-info'.
OTHER-WINDOW is passed to `cider-jump-to'."
  (let* ((line (nrepl-dict-get info "line"))
         (file (nrepl-dict-get info "file"))
         (name (nrepl-dict-get info "name"))
         ;; the filename might actually be a REPL buffer name
         (buffer (cider--find-buffer-for-file file)))
    (if buffer
        (cider-jump-to buffer (if line (cons line nil) name) other-window)
      (error "No source location"))))

(declare-function url-filename "url-parse" (cl-x) t)

(defun cider--url-to-file (url)
  "Return the filename from the resource URL.
Uses `url-generic-parse-url' to parse the url.  The filename is extracted and
then url decoded.  If the decoded filename has a Windows device letter followed
by a colon immediately after the leading '/' then the leading '/' is dropped to
create a valid path."
  (let ((filename (url-unhex-string (url-filename (url-generic-parse-url url)))))
    (if (string-match "^/\\([a-zA-Z]:/.*\\)" filename)
        (match-string 1 filename)
      filename)))

(defun cider-make-tramp-prefix (method user host &optional port)
  "Construct a Tramp file prefix from METHOD, USER, HOST, PORT.
It originated from Tramp's `tramp-make-tramp-file-name'.  The original was
forced to make a full file name with `with-parsed-tramp-file-name', with no
prefix-only option."
  (concat tramp-prefix-format
          (unless (zerop (length method))
            (concat method tramp-postfix-method-format))
          (unless (zerop (length user))
            (concat user tramp-postfix-user-format))
          (when host
            (if (string-match tramp-ipv6-regexp host)
                (concat tramp-prefix-ipv6-format host tramp-postfix-ipv6-format)
              host))
          (when port
            (concat "#" port))
          tramp-postfix-host-format))

(defun cider-tramp-prefix (&optional buffer)
  "Use the filename for BUFFER to determine a tramp prefix.
Defaults to the current buffer.  Return the tramp prefix, or nil
if BUFFER is local."
  (let* ((buffer (or buffer (current-buffer)))
         (name (or (buffer-file-name buffer)
                   (with-current-buffer buffer
                     default-directory))))
    (when (tramp-tramp-file-p name)
      (with-parsed-tramp-file-name name v
        (with-no-warnings
          (cider-make-tramp-prefix v-method v-user v-host v-port))))))

(defun cider--client-tramp-filename (name &optional buffer)
  "Return the tramp filename for path NAME relative to BUFFER.
If BUFFER has a tramp prefix, it will be added as a prefix to NAME.
If the resulting path is an existing tramp file, it returns the path,
otherwise, nil."
  (let* ((buffer (or buffer (current-buffer)))
         (name (replace-regexp-in-string "^file:" "" name))
         (name (concat (cider-tramp-prefix buffer) name)))
    (if (and (tramp-tramp-file-p name)
             (tramp-handle-file-exists-p name))
        name)))

(defun cider--server-filename (name)
  "Return the nREPL server-relative filename for NAME."
  (if (tramp-tramp-file-p name)
      (with-parsed-tramp-file-name name nil
        localname)
    name))

(defun cider--path-translations-p (value)
  "Return non-nil if VALUE is an alist of strings to strings."
  (and (listp value)
       (seq-every-p (lambda (entry)
                      (and (stringp (car-safe entry))
                           (stringp (cdr-safe entry))))
                    value)))

(defcustom cider-path-translations nil
  "Alist of path prefixes to path prefixes.
Useful to intercept the location of a path in a container (or virtual
machine) and translate to the original location.  If your project is located
at \"~/projects/foo\" and the src directory of foo is mounted at \"/src\"
in the container, the alist would be
\((\"/src\" . \"~/projects/foo/src\"))."
  :type '(alist :key-type string :value-type string)
  :safe #'cider--path-translations-p
  :group 'cider
  :package-version '(cider . "0.23.0"))

(defun cider--translate-path (path direction &optional return-all)
  "Attempt to translate the PATH in the given DIRECTION, optionally RETURN-ALL.
Looks at `cider-path-translations' for (container . host) alist of path
prefixes and translates PATH from container to host or vice-versa depending on
whether DIRECTION is `from-nrepl' or `to-nrepl'."
  (seq-let [from-fn to-fn path-fn] (cond ((eq direction 'from-nrepl) '(car cdr identity))
                                         ((eq direction 'to-nrepl) '(cdr car expand-file-name)))
    (let ((f (lambda (translation)
               (let ((path (funcall path-fn path))
                     (prefix (file-name-as-directory (expand-file-name (funcall from-fn translation)))))
                 (when (string-prefix-p prefix path)
                   (replace-regexp-in-string (format "^%s" (regexp-quote prefix))
                                             (file-name-as-directory
                                              (expand-file-name (funcall to-fn translation)))
                                             path))))))
      (if return-all
          (seq-filter #'identity (mapcar f cider-path-translations))
        (seq-some f cider-path-translations)))))

(defun cider--all-path-translations ()
  "Return `cider-path-translations' if non-empty, else seek a present value."
  (or cider-path-translations
      ;; cider-path-translations often is defined as a directory-local variable,
      ;; so after jumping to a .jar file, its value can be lost,
      ;; so we have to figure out a possible translation:
      (thread-last (buffer-list)
                   (seq-map (lambda (buffer)
                              (buffer-local-value 'cider-path-translations buffer)))
                   (seq-filter #'identity)
                   (seq-uniq)
                   (apply #'append)
                   (seq-uniq))))

(defun cider--translate-path-from-nrepl (path)
  "Attempt to translate the nREPL PATH to a local path."
  (cider--translate-path path 'from-nrepl))

(defun cider--translate-path-to-nrepl (path)
  "Attempt to translate the local PATH to an nREPL path."
  (cider--translate-path (expand-file-name path) 'to-nrepl))

(defvar cider-from-nrepl-filename-function
  (with-no-warnings
    (lambda (path)
      (let ((path* (if (eq system-type 'cygwin)
                       (cygwin-convert-file-name-from-windows path)
                     path)))
        (or (cider--translate-path-from-nrepl path*) path*))))
  "Function to translate nREPL namestrings to Emacs filenames.")

(defcustom cider-prefer-local-resources nil
  "Prefer local resources to remote (tramp) ones when both are available."
  :type 'boolean
  :package-version '(cider . "0.7.0")
  :group 'cider)

(defun cider--file-path (path)
  "Return PATH's local or tramp path using `cider-prefer-local-resources'.
If no local or remote file exists, return nil."
  (let* ((local-path (funcall cider-from-nrepl-filename-function path))
         (tramp-path (and local-path (cider--client-tramp-filename local-path))))
    (cond ((equal local-path "") "")
          ((and cider-prefer-local-resources (file-exists-p local-path))
           local-path)
          ((and tramp-path (file-exists-p tramp-path))
           tramp-path)
          ((and local-path (file-exists-p local-path))
           local-path)
          (t
           (when-let* ((cider-path-translations (cider--all-path-translations)))
             (thread-last (cider--translate-path local-path 'from-nrepl :return-all)
                          (seq-filter #'file-exists-p)
                          car))))))

(declare-function archive-extract "arc-mode")
(declare-function archive-zip-extract "arc-mode")

(defun cider-find-file (url)
  "Return a buffer visiting the file URL if it exists, or nil otherwise.
If URL has a scheme prefix, it must represent a fully-qualified file path
or an entry within a zip/jar archive.  If AVFS (archive virtual file
system; see online docs) is mounted the archive entry is opened inside the
AVFS directory, otherwise the entry is archived into a temporary read-only
buffer.  If URL doesn't contain a scheme prefix and is an absolute path, it
is treated as such.  Finally, if URL is relative, it is expanded within each
of the open Clojure buffers till an existing file ending with URL has been
found."
  (require 'arc-mode)
  (cond ((string-match "^file:\\(.+\\)" url)
         (when-let* ((file (cider--url-to-file (match-string 1 url)))
                     (path (cider--file-path file)))
           (find-file-noselect path)))
        ((string-match "^\\(jar\\|zip\\):\\(file:.+\\)!/\\(.+\\)" url)
         (when-let* ((entry (match-string 3 url))
                     (file (cider--url-to-file (match-string 2 url)))
                     (path (cider--file-path file))
                     (name (format "%s:%s" path entry))
                     (avfs (format "%s%s#uzip/%s"
                                   (expand-file-name (or (getenv "AVFSBASE")  "~/.avfs/"))
                                   path entry)))
           (cond
            ;; 1) use avfs
            ((file-exists-p avfs)
             (find-file-noselect avfs))
            ;; 2) already uncompressed
            ((find-buffer-visiting name))
            ;; 3) on remotes use Emacs built-in archiving
            ((tramp-tramp-file-p path)
             (find-file path)
             (goto-char (point-min))
             ;; anchor to eol to prevent eg. clj matching cljs.
             (re-search-forward (concat entry "$"))
             (let ((archive-buffer (current-buffer)))
               (archive-extract)
               (kill-buffer archive-buffer))
             (current-buffer))
            ;; 4) Use external zip program to extract a single file
            (t
             (with-current-buffer (generate-new-buffer
                                   (file-name-nondirectory entry))
               ;; Use appropriate coding system for bytes read from unzip cmd to
               ;; display Emacs native newlines regardless of whether the file
               ;; uses unix LF or dos CRLF line endings.
               ;; It's important to avoid spurious CR characters, which may
               ;; appear as `^M', because they can confuse clojure-mode's symbol
               ;; detection, e.g. `clojure-find-ns', and break `cider-find-var'.
               ;; `clojure-find-ns' uses Emacs' (thing-at-point 'symbol) as
               ;; part of identifying a file's namespace, and when a file
               ;; isn't decoded properly, namespaces can be reported as
               ;; `my.lib^M' which `cider-find-var' won't know what to do with.
               (let ((coding-system-for-read 'prefer-utf-8))
                 (archive-zip-extract path entry))
               (set-visited-file-name name)
               (setq-local default-directory (file-name-directory path))
               (setq-local buffer-read-only t)
               (set-buffer-modified-p nil)
               (set-auto-mode)
               (current-buffer))))))
        (t (if-let* ((path (cider--file-path url)))
               (find-file-noselect path)
             (unless (file-name-absolute-p url)
               (let ((cider-buffers (cider-util--clojure-buffers))
                     (url (file-name-nondirectory url)))
                 (or (cl-loop for bf in cider-buffers
                              for path = (with-current-buffer bf
                                           (expand-file-name url))
                              if (and path (file-exists-p path))
                              return (find-file-noselect path))
                     (cl-loop for bf in cider-buffers
                              if (string= (buffer-name bf) url)
                              return bf))))))))

(defun cider--open-other-window-p (arg)
  "Test prefix value ARG to see if it indicates displaying results in other window."
  (let ((narg (prefix-numeric-value arg)))
    (pcase narg
      (-1 t) ; -
      (16 t) ; empty empty
      (_ nil))))

(defun cider-abbreviate-ns (namespace)
  "Return a string that abbreviates NAMESPACE."
  (when namespace
    (let* ((names (reverse (split-string namespace "\\.")))
           (lastname (car names)))
      (concat (mapconcat (lambda (s) (concat (substring s 0 1) "."))
                         (reverse (cdr names))
                         "")
              lastname))))

(defun cider-last-ns-segment (namespace)
  "Return the last segment of NAMESPACE."
  (when namespace
    (car (reverse (split-string namespace "\\.")))))


(provide 'cider-common)
;;; cider-common.el ends here
