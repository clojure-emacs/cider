;;; cider-test.el --- Test result viewer -*- lexical-binding: t -*-

;; Copyright © 2014-2026 Jeff Valk, Bozhidar Batsov and CIDER contributors

;; Author: Jeff Valk <jv@jeffvalk.com>

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program. If not, see <http://www.gnu.org/licenses/>.

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This provides execution, reporting, and navigation support for Clojure tests,
;; specifically using the `clojure.test' machinery.  This functionality replaces
;; the venerable `clojure-test-mode' (deprecated in June 2014), and relies on
;; nREPL middleware for report running and session support.

;;; Code:

(require 'ansi-color)
(require 'button)
(require 'cl-lib)
(require 'easymenu)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'transient)

(require 'cider-common)
(require 'cider-client)
(require 'cider-compilation)
(require 'cider-ns-state)
(require 'cider-popup)
(require 'cider-stacktrace)
(require 'cider-overlays)
(require 'cider-resolve)
(require 'cider-util)

;;; Variables

(defgroup cider-test nil
  "Presentation and navigation for test results."
  :prefix "cider-test-"
  :group 'cider)

(defcustom cider-test-show-report-on-success nil
  "Whether to show the `*cider-test-report*` buffer on passing tests."
  :type 'boolean
  :package-version '(cider . "0.8.0"))

(defcustom cider-auto-select-test-report-buffer 'default
  "Whether the test-report buffer should be auto-selected.
The value `default' defers to `cider-auto-select-buffer'; t and nil
override it for this buffer."
  :type '(choice (const :tag "Inherit from cider-auto-select-buffer" default)
                 (const :tag "Always" t)
                 (const :tag "Never" nil))
  :package-version '(cider . "0.9.0"))
(make-obsolete-variable 'cider-auto-select-test-report-buffer 'cider-auto-select-buffer "2.0.0")

(defvar cider-test--spinner-buffers nil
  "List of buffers where test spinners are active.")

(defvar cider-test--current-repl nil
  "Contains the reference to the REPL where the tests were last invoked from.
This is needed for *cider-test-report* navigation
to work against the correct REPL session.")

(defvar cider-test-last-summary nil
  "The summary of the last run test.")

(defvar cider-test-last-results nil
  "The results of the last run test.")

(defvar cider-test-last-locations nil
  "Where the test vars of the last run are defined, as the server reported it.
A dict of namespace, var and a dict with \"file\" and \"line\".  Nil when the
server didn't say, as cider-nrepl older than 0.65 doesn't.")

(defconst cider-test-report-buffer "*cider-test-report*"
  "Buffer name in which to display test reports.")

;;; Faces

(defface cider-test-failure-face
  '((((class color) (background light))
     :background "orange red")
    (((class color) (background dark))
     :background "firebrick"))
  "Face for failed tests."
  :package-version '(cider . "0.7.0"))

(defface cider-test-error-face
  '((((class color) (background light))
     :background "orange1")
    (((class color) (background dark))
     :background "orange4"))
  "Face for erring tests."
  :package-version '(cider . "0.7.0"))

(defface cider-test-success-face
  '((((class color) (background light))
     :foreground "black"
     :background "green")
    (((class color) (background dark))
     :foreground "black"
     :background "green"))
  "Face for passing tests."
  :package-version '(cider . "0.7.0"))


;; Colors & Theme Support

(defvar cider-test-items-background-color
  (cider-scale-background-color)
  "Background color for test assertion items.")

(advice-add 'enable-theme  :after #'cider--test-adapt-to-theme)
(advice-add 'disable-theme :after #'cider--test-adapt-to-theme)
(defun cider--test-adapt-to-theme (&rest _)
  "When theme is changed, update `cider-test-items-background-color'."
  (setq cider-test-items-background-color (cider-scale-background-color)))

;;; Report mode & key bindings
;;
;; The primary mode of interacting with test results is the report buffer, which
;; allows navigation among tests, jumping to test definitions, expected/actual
;; diff-ing, and cause/stacktrace inspection for test errors.

(defvar cider-test-commands-map
  (let ((map (define-prefix-command 'cider-test-commands-map)))
    ;; Duplicates of keys below with C- for convenience
    (define-key map (kbd "C-r") #'cider-test-rerun-failed-tests)
    (define-key map (kbd "C-t") #'cider-test-run-test)
    (define-key map (kbd "C-a") #'cider-test-rerun-test)
    (define-key map (kbd "C-n") #'cider-test-run-ns-tests)
    (define-key map (kbd "C-s") #'cider-test-run-ns-tests-with-filters)
    (define-key map (kbd "C-l") #'cider-test-run-loaded-tests)
    (define-key map (kbd "C-p") #'cider-test-run-project-tests)
    (define-key map (kbd "C-b") #'cider-test-show-report)
    (define-key map (kbd "C-f") #'cider-test-toggle-fail-fast)
    ;; Single-key bindings defined last for display in menu
    (define-key map (kbd "r")   #'cider-test-rerun-failed-tests)
    (define-key map (kbd "t")   #'cider-test-run-test)
    (define-key map (kbd "a")   #'cider-test-rerun-test)
    (define-key map (kbd "n")   #'cider-test-run-ns-tests)
    (define-key map (kbd "s")   #'cider-test-run-ns-tests-with-filters)
    (define-key map (kbd "l")   #'cider-test-run-loaded-tests)
    (define-key map (kbd "p")   #'cider-test-run-project-tests)
    (define-key map (kbd "b")   #'cider-test-show-report)
    (define-key map (kbd "f")   #'cider-test-toggle-fail-fast)
    map))

(defconst cider-test-easy-menu
  '("Test"
    ["Run test" cider-test-run-test]
    ["Run namespace tests" cider-test-run-ns-tests]
    ["Run namespace tests with filters" cider-test-run-ns-tests-with-filters]
    ["Run all loaded tests" cider-test-run-loaded-tests]
    ["Run all loaded tests with filters" (apply-partially cider-test-run-loaded-tests 'prompt-for-filters)]
    ["Run all project tests" cider-test-run-project-tests]
    ["Run all project tests with filters" (apply-partially cider-test-run-project-tests 'prompt-for-filters)]
    ["Run tests after load-file" cider-auto-test-mode
     :style toggle :selected cider-auto-test-mode]
    ["Stop after first failure" cider-test-toggle-fail-fast
     :style toggle :selected cider-test-fail-fast]
    "--"
    ["Interrupt running tests" cider-interrupt]
    ["Rerun the last test" cider-test-rerun-test]
    ["Rerun failed/erring tests" cider-test-rerun-failed-tests]
    ["Show test report" cider-test-show-report]
    "--"
    ["Configure testing" (customize-group 'cider-test)])
  "CIDER test submenu (for the menu bar).")

(defun cider-test-menu--read-selectors (prompt initial-input history)
  "Read space-separated test selectors for the test transient.
PROMPT, INITIAL-INPUT and HISTORY are as for `read-string'."
  (read-string prompt
               initial-input history))

(defun cider-test-menu--selectors (value)
  "Split VALUE into a list of selector strings, stripping leading colons.
Return nil when VALUE is nil."
  (when value
    (mapcar (lambda (selector) (replace-regexp-in-string "\\`:+" "" selector))
            (split-string value))))

(defvar cider-test-default-include-selectors)
(defvar cider-test-default-exclude-selectors)

(defun cider-test-menu--apply-args (args thunk)
  "Call THUNK with the `cider-test-menu' selector ARGS applied.
The include/exclude selectors are `let'-bound around the call, so the run
commands filter by them for this invocation only."
  (let ((cider-test-default-include-selectors
         (or (cider-test-menu--selectors (transient-arg-value "--include=" args))
             cider-test-default-include-selectors))
        (cider-test-default-exclude-selectors
         (or (cider-test-menu--selectors (transient-arg-value "--exclude=" args))
             cider-test-default-exclude-selectors)))
    (funcall thunk)))

(transient-define-suffix cider-test-menu--run-ns (args)
  "Run the current namespace's tests, applying the menu's selector ARGS."
  (interactive (list (transient-args 'cider-test-menu)))
  (cider-test-menu--apply-args args (lambda () (cider-test-run-ns-tests current-prefix-arg))))

(transient-define-suffix cider-test-menu--run-loaded (args)
  "Run the loaded namespaces' tests, applying the menu's selector ARGS."
  (interactive (list (transient-args 'cider-test-menu)))
  (cider-test-menu--apply-args args (lambda () (cider-test-run-loaded-tests current-prefix-arg))))

(transient-define-suffix cider-test-menu--run-project (args)
  "Run the project's tests, applying the menu's selector ARGS."
  (interactive (list (transient-args 'cider-test-menu)))
  (cider-test-menu--apply-args args (lambda () (cider-test-run-project-tests current-prefix-arg))))

;;;###autoload (autoload 'cider-test-menu "cider-test" "Menu for CIDER's test commands." t)
(transient-define-prefix cider-test-menu ()
  "Transient menu for CIDER's test commands.
The selector arguments filter which tests the namespace, loaded and
project run commands execute, without prompting."
  ["Selectors"
   ("-i" "Include" "--include="
    :prompt "Selectors to include (space separated, e.g. :integration): "
    :reader cider-test-menu--read-selectors)
   ("-x" "Exclude" "--exclude="
    :prompt "Selectors to exclude (space separated, e.g. :integration): "
    :reader cider-test-menu--read-selectors)]
  [["Run"
    ("t" "Test at point" cider-test-run-test)
    ("n" "Namespace tests" cider-test-menu--run-ns)
    ("s" "Namespace tests (prompt for filters)" cider-test-run-ns-tests-with-filters)
    ("l" "Loaded tests" cider-test-menu--run-loaded)
    ("p" "Project tests" cider-test-menu--run-project)]
   ["Rerun / report"
    ("r" "Rerun failed" cider-test-rerun-failed-tests)
    ("a" "Rerun last test" cider-test-rerun-test)
    ("b" "Show report" cider-test-show-report)
    ("f" "Toggle fail-fast" cider-test-toggle-fail-fast)]]
  ;; Control-variant duplicates, hidden from the menu, preserving muscle memory.
  [:hide (lambda () t)
   ("C-t" "Test at point" cider-test-run-test)
   ("C-n" "Namespace tests" cider-test-menu--run-ns)
   ("C-s" "Namespace tests (prompt for filters)" cider-test-run-ns-tests-with-filters)
   ("C-l" "Loaded tests" cider-test-menu--run-loaded)
   ("C-p" "Project tests" cider-test-menu--run-project)
   ("C-r" "Rerun failed" cider-test-rerun-failed-tests)
   ("C-a" "Rerun last test" cider-test-rerun-test)
   ("C-b" "Show report" cider-test-show-report)
   ("C-f" "Toggle fail-fast" cider-test-toggle-fail-fast)]
  (interactive)
  (cider--setup-menu 'cider-test-menu))

(defvar cider-test-report-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c ,")   #'cider-test-menu)
    (define-key map (kbd "C-c C-t") #'cider-test-menu)
    (define-key map (kbd "M-p") #'cider-test-previous-result)
    (define-key map (kbd "M-n") #'cider-test-next-result)
    (define-key map (kbd "M-.") #'cider-test-jump)
    (define-key map (kbd "<backtab>") #'cider-test-previous-result)
    (define-key map (kbd "TAB") #'cider-test-next-result)
    (define-key map (kbd "RET") #'cider-test-jump)
    (define-key map (kbd "t") #'cider-test-jump)
    (define-key map (kbd "d") #'cider-test-ediff)
    (define-key map (kbd "e") #'cider-test-stacktrace)
    ;; `f' for "run failed".
    (define-key map "f" #'cider-test-rerun-failed-tests)
    (define-key map "n" #'cider-test-run-ns-tests)
    (define-key map "s" #'cider-test-run-ns-tests-with-filters)
    (define-key map "l" #'cider-test-run-loaded-tests)
    (define-key map "p" #'cider-test-run-project-tests)
    ;; `g' generally reloads the buffer.  The closest thing we have to that is
    ;; "run the test at point".  But it's not as nice as rerunning all tests in
    ;; this buffer.
    (define-key map "g" #'cider-test-run-test)
    (define-key map "q" #'cider-popup-buffer-quit-function)
    (easy-menu-define cider-test-report-mode-menu map
      "Menu for CIDER's test result mode"
      '("Test-Report"
        ["Previous result" cider-test-previous-result]
        ["Next result" cider-test-next-result]
        "--"
        ["Rerun current test" cider-test-run-test]
        ["Rerun failed/erring tests" cider-test-rerun-failed-tests]
        ["Run all ns tests" cider-test-run-ns-tests]
        ["Run all ns tests with filters" cider-test-run-ns-tests-with-filters]
        ["Run all loaded tests" cider-test-run-loaded-tests]
        ["Run all loaded tests with filters" (apply-partially cider-test-run-loaded-tests 'prompt-for-filters)]
        ["Run all project tests" cider-test-run-project-tests]
        ["Run all project tests with filters" (apply-partially cider-test-run-project-tests 'prompt-for-filters)]
        "--"
        ["Jump to test definition" cider-test-jump]
        ["Display test error" cider-test-stacktrace]
        ["Display expected/actual diff" cider-test-ediff]))
    map))

(define-derived-mode cider-test-report-mode fundamental-mode "Test Report"
  "Major mode for presenting Clojure test results.

\\{cider-test-report-mode-map}"
  (setq buffer-read-only t)
  (when cider-special-mode-truncate-lines
    (setq-local truncate-lines t))
  (setq-local sesman-system 'CIDER)
  (setq-local electric-indent-chars nil)
  (buffer-disable-undo))

;; Report navigation

(defun cider-test-show-report ()
  "Show the test report buffer, if one exists."
  (interactive)
  (if-let* ((report-buffer (get-buffer cider-test-report-buffer)))
      (switch-to-buffer report-buffer)
    (message "No test report buffer")))

(defun cider-test--move-to-result (search-fn)
  "Move point to the adjacent test result, if one exists.
SEARCH-FN is `previous-single-property-change' or
`next-single-property-change' and selects the direction."
  (with-current-buffer (get-buffer cider-test-report-buffer)
    (when-let* ((pos (funcall search-fn (point) 'type)))
      (if (get-text-property pos 'type)
          (goto-char pos)
        (when-let* ((pos (funcall search-fn pos 'type)))
          (goto-char pos))))))

(defun cider-test-previous-result ()
  "Move point to the previous test result, if one exists."
  (interactive)
  (cider-test--move-to-result #'previous-single-property-change))

(defun cider-test-next-result ()
  "Move point to the next test result, if one exists."
  (interactive)
  (cider-test--move-to-result #'next-single-property-change))

(declare-function cider-find-var "cider-find")

(defun cider-test-jump (&optional arg)
  "Find definition for test at point, if available.
The prefix ARG and `cider-prompt-for-symbol' decide whether to
prompt and whether to use a new window.  Similar to `cider-find-var'."
  (interactive "P")
  (let ((ns   (get-text-property (point) 'ns))
        (var  (get-text-property (point) 'var))
        (line (get-text-property (point) 'line)))
    (if (and ns var)
        (cider-find-var arg (concat ns "/" var) line)
      (cider-find-var arg))))

;;; Error stacktraces

(defun cider-test-stacktrace-for (ns var index)
  "Display stacktrace for the erring NS VAR test with the assertion INDEX."
  (let (causes)
    (cider-nrepl-send-request
     `("op" "cider/test-stacktrace"
       "ns" ,ns
       "var" ,var
       "index" ,index
       ,@(cider--nrepl-print-request-plist fill-column))
     (lambda (response)
       (nrepl-dbind-response response (class status id)
         (cond (class  (setq causes (cons response causes)))
               (status (when causes
                         (cider-stacktrace-render
                          (cider-popup-buffer cider-error-buffer
                                              (with-suppressed-warnings ((obsolete cider-auto-select-error-buffer))
                                                (cider-auto-select-buffer-p 'error cider-auto-select-error-buffer))
                                              #'cider-stacktrace-mode
                                              'ancillary)
                          (reverse causes)))
                       (when (member "done" status)
                         (nrepl--mark-id-completed id))))))
     cider-test--current-repl)))

(defun cider-test-stacktrace ()
  "Display stacktrace for the erring test at point."
  (interactive)
  (let ((ns    (get-text-property (point) 'ns))
        (var   (get-text-property (point) 'var))
        (index (get-text-property (point) 'index))
        (err   (get-text-property (point) 'error)))
    (if (and err ns var index)
        (cider-test-stacktrace-for ns var index)
      (message "No test error at point"))))


;;; Expected vs actual diffing

(defvar cider-test-ediff-buffers nil
  "The expected/actual buffers used to display diff.")

(defun cider-test--extract-from-actual (actual n)
  "Extract form N from ACTUAL, ignoring outermost not.

ACTUAL is a string like \"(not (= 3 4))\", of the sort returned by
clojure.test.

N = 1 => 3, N = 2 => 4, etc."
  (with-temp-buffer
    (insert actual)
    (clojure-mode)
    (goto-char (point-min))
    (re-search-forward "(" nil t 2)
    (clojure-forward-logical-sexp n)
    (forward-whitespace 1)
    (let ((beg (point)))
      (clojure-forward-logical-sexp)
      (buffer-substring beg (point)))))

(defun cider-test--ediff-values (expected actual diffs)
  "Return the expected and actual values to compare, as a list of two strings.
EXPECTED, ACTUAL and DIFFS are what the test report keeps for a failure.
The values come as they are, unless ACTUAL is the whole failed assertion,
as in \"(not (= 3 4))\", in which case both are read out of it."
  (cond (diffs (list expected (caar diffs)))
        ((and actual (string-match-p "\\`(not[ \n]+(=[ \n]" actual))
         (list (cider-test--extract-from-actual actual 1)
               (cider-test--extract-from-actual actual 2)))
        (t (list expected actual))))

(defun cider-test-ediff ()
  "Show diff of the expected vs actual value for the test at point.
With the actual value, the outermost `(not ...)' s-expression is removed."
  (interactive)
  (let* ((expected-buffer (generate-new-buffer " *expected*"))
         (actual-buffer   (generate-new-buffer " *actual*"))
         (values (cider-test--ediff-values
                  (get-text-property (point) 'expected)
                  (get-text-property (point) 'actual)
                  (get-text-property (point) 'diffs)))
         (expected (car values))
         (actual (cadr values)))
    (if (not (and expected actual))
        (message "No test failure at point")
      (with-current-buffer expected-buffer
        (insert expected)
        (clojure-mode))
      (with-current-buffer actual-buffer
        (insert actual)
        (clojure-mode))
      (apply #'ediff-buffers
             (setq cider-test-ediff-buffers
                   (list (buffer-name expected-buffer)
                         (buffer-name actual-buffer)))))))

(defun cider-test-ediff-cleanup ()
  "Cleanup expected/actual buffers used for diff."
  (interactive)
  (mapc (lambda (b) (when (get-buffer b) (kill-buffer b)))
        cider-test-ediff-buffers))

(add-hook 'ediff-cleanup-hook #'cider-test-ediff-cleanup)


;;; Report rendering

(defcustom cider-test-fail-fast nil
  "Controls whether to stop a test run on failure/error."
  :type 'boolean
  :package-version '(cider . "2.1.0"))

(defcustom cider-test-stream-results t
  "When non-nil, report test progress while the tests are running.
The echo area shows the running totals after each test var, and a var
that fails is added to the test report right away, instead of everything
arriving once the whole run is over.  This needs cider-nrepl 0.63.0 or
newer; with an older one the report arrives at the end, as usual.  So
does it for tests that run in more than one REPL at once, as in a cljc
buffer with both a Clojure and a ClojureScript REPL."
  :type 'boolean
  :package-version '(cider . "2.1.0"))

(defun cider-test-toggle-fail-fast ()
  "Toggle `cider-test-fail-fast' t <-> nil for the current buffer."
  (interactive)
  (setq-local cider-test-fail-fast (not cider-test-fail-fast)))

(defun cider-test-type-face (type)
  "Return the font lock face for the test result TYPE."
  (pcase type
    ("pass"  'cider-test-success-face)
    ("fail"  'cider-test-failure-face)
    ("error" 'cider-test-error-face)
    (_       'default)))

(defun cider-test-type-simple-face (type)
  "Return a face for the test result TYPE using the highlight color as foreground."
  (let ((face (cider-test-type-face type)))
    `(:foreground ,(face-attribute face :background))))

(defun cider-test-render-summary (buffer summary &optional elapsed-time)
  "Emit into BUFFER the report SUMMARY statistics.

If ELAPSED-TIME is provided it will be included in the summary."
  (with-current-buffer buffer
    (nrepl-dbind-response summary (ns var test pass fail error)
      (let ((ms (nrepl-dict-get elapsed-time "ms")))
        (insert (format "Tested %d namespaces%s\n" ns (if ms
                                                          (format " in %s ms" ms)
                                                        ""))))
      (insert (format "Ran %d assertions, in %d test functions\n" test var))
      (unless (zerop fail)
        (cider-insert (format "%d failures" fail) 'cider-test-failure-face t))
      (unless (zerop error)
        (cider-insert (format "%d errors" error) 'cider-test-error-face t))
      (when (zerop (+ fail error))
        (cider-insert (format "%d passed" pass) 'cider-test-success-face t))
      (when cider-test-fail-fast
        (cider-insert "cider-test-fail-fast: " 'font-lock-comment-face nil)
        (cider-insert "t" 'font-lock-constant-face t))
      (insert "\n\n"))))

(defun cider-test--string-contains-newline (input-string)
  "Return non-nil if INPUT-STRING has an escaped newline."
  (when (stringp input-string)
    (and (string-match-p "\\\\n" input-string)
         t)))

(defvar cider-test-var-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'cider-test-jump)
    map))

(defun cider-test-render-assertion (buffer test)
  "Emit into BUFFER report detail for the TEST assertion."
  (with-current-buffer buffer
    (nrepl-dbind-response test (var context type message expected actual diffs error gen-input)
      (cl-flet ((insert-label (s)
                  (cider-insert (format "%8s: " s) 'font-lock-comment-face))
                (insert-align-label (s)
                  (insert (format "%12s" s)))
                (insert-rect (s)
                  (let ((start (point))
                        ;; `insert-rectangle' pushes the mark and says so
                        (inhibit-message t)
                        (message-log-max nil))
                    (insert-rectangle (thread-first
                                        s
                                        cider-font-lock-as-clojure
                                        (split-string "\n")))
                    (ansi-color-apply-on-region start (point)))
                  (beginning-of-line)))
        (cider-propertize-region (cider-intern-keys (cdr test))
          (let ((beg (point))
                (type-face (cider-test-type-simple-face type))
                (bg `(:background ,cider-test-items-background-color :extend t)))
            (cider-insert (capitalize type) type-face nil " in ")
            (cider-propertize-region `(keymap ,cider-test-var-keymap)
              (cider-insert (propertize var 'mouse-face 'highlight)
                            'font-lock-function-name-face t))
            (when context  (cider-insert context 'font-lock-doc-face t))
            (when message  (cider-insert message 'font-lock-string-face t))
            (when expected
              (insert-label "expected")
              (insert-rect expected)
              ;; Only place a newline between expected and actual when the values are deemed 'dense',
              ;; otherwise favor compact output:
              (when (or (cider-test--string-contains-newline expected)
                        (cider-test--string-contains-newline actual))
                (insert "\n")))
            (if diffs
                (dolist (d diffs)
                  (pcase-let ((`(,actual (,removed ,added)) d))
                    (insert-label "actual")
                    (insert-rect actual)
                    (insert "\n")
                    (insert-label "diff")
                    (insert "- ")
                    (insert-rect removed)
                    (insert-align-label "+ ")
                    (insert-rect added)
                    (insert "\n")))
              (when actual
                (insert-label "actual")
                (insert-rect actual)))
            (when error
              (insert-label "error")
              (insert-text-button error
                                  'follow-link t
                                  'action '(lambda (_button) (cider-test-stacktrace))
                                  'help-echo "View causes and stacktrace")
              (insert "\n"))
            (when gen-input
              (insert-label "input")
              (insert (cider-font-lock-as-clojure gen-input)))
            (overlay-put (make-overlay beg (point)) 'font-lock-face bg))
          (insert "\n"))))))

(defun cider-test-non-passing (tests)
  "For a list of TESTS, each an `nrepl-dict`, return only those that did not pass."
  (seq-filter (lambda (test)
                (unless (equal (nrepl-dict-get test "type") "pass")
                  test))
              tests))

(defun cider-test--render-problems (buffer ns problems)
  "Emit into BUFFER the non-passing PROBLEMS of a test var in NS."
  (with-current-buffer buffer
    (insert (format "%s\n%d non-passing tests:\n\n"
                    (cider-propertize ns 'ns) (length problems)))
    (dolist (test problems)
      (cider-test-render-assertion buffer test))))

(defun cider-test--unescape-newlines (beg end)
  "Turn the escaped newlines between BEG and END into real ones.
This makes long error messages more readable."
  (save-excursion
    (goto-char beg)
    (let ((end (copy-marker end)))
      (while (search-forward "\\n" end t)
        (replace-match "\n" t t))
      (set-marker end nil))))

(defun cider-test-render-report (buffer summary results &optional elapsed-time ns-elapsed-time var-elapsed-time)
  "Emit into BUFFER the report for the SUMMARY, and test RESULTS.
Optional ELAPSED-TIME, NS-ELAPSED-TIME, and VAR-ELAPSED-TIME provide
timing data for the overall run, per-namespace, and per-var respectively."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (cider-test-report-mode)
      (cider-insert "Test Summary" 'bold t)
      (dolist (ns (nrepl-dict-keys results))
        (insert (cider-propertize ns 'ns)
                (or (let ((ms (nrepl-dict-get (nrepl-dict-get ns-elapsed-time ns)
                                              "ms")))
                      (propertize (format " %s ms" ms) 'face 'font-lock-comment-face))
                    "")
                "\n")
        (when var-elapsed-time
          (when-let* ((pairs (nrepl-dict-get var-elapsed-time ns)))
            (nrepl-dict-map (lambda (var meta)
                              (insert "  " ;; indentation - we're showing a var within a ns
                                      (cider-propertize var 'font-lock-function-name-face)
                                      (or (when-let* ((elapsed (nrepl-dict-get meta "elapsed-time"))
                                                      (ms (nrepl-dict-get elapsed "ms")))
                                            (propertize (format " %s ms" ms) 'face 'font-lock-comment-face))
                                          "")
                                      "\n"))
                            pairs))))
      (cider-insert "\n")
      (cider-test-render-summary buffer summary elapsed-time)
      (nrepl-dbind-response summary (fail error)
        (unless (zerop (+ fail error))
          (cider-insert "Results" 'bold t "\n")
          ;; Results are a nested dict, keyed first by ns, then var. Within each
          ;; var is a sequence of test assertion results.
          (nrepl-dict-map
           (lambda (ns vars)
             (nrepl-dict-map
              (lambda (_var tests)
                (when-let* ((problems (cider-test-non-passing tests)))
                  (cider-test--render-problems buffer ns problems)))
              vars))
           results)))
      (cider-test--unescape-newlines (point-min) (point-max))
      (goto-char (point-min))
      (current-buffer))))


;;; Test spinner

(defun cider-test-spinner-start (buffer)
  "Start a test spinner in BUFFER.
Uses `cider-show-spinner' to decide whether to show it.
Tracks BUFFER for later cleanup by `cider-test-spinner-stop'."
  (when (and cider-show-spinner
             (buffer-live-p buffer)
             (not (memq buffer cider-test--spinner-buffers)))
    (cider-spinner-start buffer)
    (push buffer cider-test--spinner-buffers)))

(defun cider-test-spinner-stop ()
  "Stop all active test spinners."
  (dolist (buffer cider-test--spinner-buffers)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when spinner-current (spinner-stop)))))
  (setq cider-test--spinner-buffers nil))

;;; Message echo

(defun cider-test-echo-running (ns &optional test)
  "Echo a running message for the test NS, which may be a keyword.
The optional arg TEST denotes an individual test name."
  (if test
      (message "Running test %s in %s..."
               (cider-propertize test 'bold)
               (cider-propertize ns 'ns))
    (message "Running tests in %s..."
             (concat (cider-propertize
                      (cond ((stringp ns) ns)
                            ((eq :non-passing ns) "failing")
                            ((eq :loaded ns)  "all loaded")
                            ((eq :project ns) "all project"))
                      'ns)
                     (unless (stringp ns) " namespaces")))))

(defun cider-test-echo-summary (summary results &optional elapsed-time)
  "Echo SUMMARY statistics for a test run returning RESULTS in ELAPSED-TIME."
  (nrepl-dbind-response summary (ns test var fail error)
    (if (nrepl-dict-empty-p results)
        (message (concat (propertize "No assertions (or no tests) were run." 'face 'cider-test-error-face)
                         "Did you forget to use `is' in your tests?"))
      (let* ((ms (nrepl-dict-get elapsed-time "ms"))
             (ms (if ms
                     (propertize (format " in %s ms" ms ) 'face 'font-lock-comment-face)
                   ".")))
        (message (propertize
                  "%sRan %d assertions, in %d test functions. %d failures, %d errors%s"
                  'face (cond ((not (zerop error)) 'cider-test-error-face)
                              ((not (zerop fail))  'cider-test-failure-face)
                              (t                   'cider-test-success-face)))
                 (concat (if (= 1 ns)     ; ns count from summary
                             (cider-propertize (car (nrepl-dict-keys results)) 'ns)
                           (propertize (format "%d namespaces" ns) 'face 'default))
                         (propertize ": " 'face 'default))
                 test var fail error ms)))))

;;; Streamed progress
;;
;; With `cider-test-stream-results', cider-nrepl sends a test-event for each
;; namespace it starts and each test var it finishes, ahead of the final
;; report.  Failures go into the report buffer as they arrive; the final
;; report then replaces that buffer's contents as usual.

(defvar cider-test--last-progress-echo 0
  "When the progress of a test run was last echoed.")

(defun cider-test--echo-progress (ns summary)
  "Echo the running SUMMARY of a test run that has reached NS.
Updates come at most every tenth of a second, as a run can go through
many test vars in that time."
  (let ((now (float-time)))
    (when (> (- now cider-test--last-progress-echo) 0.1)
      (setq cider-test--last-progress-echo now)
      (nrepl-dbind-response summary (test fail error)
        ;; one of these per test var would flood *Messages*
        (let ((message-log-max nil))
          (message "Running tests in %s... %d assertions, %d failures, %d errors"
                   (cider-propertize ns 'ns) test fail error))))))

(defun cider-test--popup-report (&optional no-select)
  "Pop up the test report buffer, emptied, and return it.
It's selected as `cider-auto-select-test-report-buffer' says, unless
NO-SELECT is non-nil."
  (cider-popup-buffer cider-test-report-buffer
                      (and (not no-select)
                           (cider-auto-select-buffer-p
                            'test-report cider-auto-select-test-report-buffer))))

(defun cider-test--start-streamed-report ()
  "Pop up an empty test report for the failures of a run in progress.
It's shown but not selected, as the run goes on while you work; the
final report gets selected as `cider-auto-select-test-report-buffer'
says."
  (with-current-buffer (cider-test--popup-report t)
    (let ((inhibit-read-only t))
      (cider-test-report-mode)
      (cider-insert "Running tests..." 'bold t "\n"))
    (current-buffer)))

(defun cider-test--append-to-report (buffer fn)
  "Call FN to insert at the end of the report BUFFER, if it's still live."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-max))
          (funcall fn))))))

(defun cider-test--render-streamed-problems (buffer ns problems)
  "Append the non-passing PROBLEMS of a test var in NS to the report BUFFER."
  (cider-test--append-to-report
   buffer
   (lambda ()
     (let ((beg (point)))
       (cider-test--render-problems buffer ns problems)
       (cider-test--unescape-newlines beg (point))))))

(defun cider-test--abandon-streamed-report (buffer)
  "Note in the streamed report BUFFER that the run ended without a report."
  (cider-test--append-to-report
   buffer
   (lambda ()
     (cider-insert "The test run ended before its report arrived."
                   'cider-test-error-face t))))

(defun cider-test--handle-event (event report silent &optional one-ns)
  "Show the progress carried by the test EVENT of a streamed run.
REPORT is the report buffer the run has put failures into so far, or nil.
If SILENT is non-nil, don't echo the progress.  ONE-NS non-nil means the
run is for a single namespace, which was announced as the run started,
so it isn't announced again.  Return the report buffer."
  (nrepl-dbind-response event (type ns results summary)
    (pcase type
      ("begin-ns"
       (unless (or silent one-ns)
         (cider-test-echo-running ns)))
      ("end-var"
       (unless silent
         (cider-test--echo-progress ns summary))
       (when results
         (unless (buffer-live-p report)
           (setq report (cider-test--start-streamed-report)))
         (cider-test--render-streamed-problems report ns results))))
    report))

;;; Test definition highlighting
;;
;; On receipt of test results, failing/erring test definitions are highlighted.
;; Highlights are cleared on the next report run, and may be cleared manually
;; by the user.

;; NOTE If keybindings specific to test sources are desired, it would be
;; straightforward to turn this into a `cider-test-mode' minor mode, which we
;; enable on test sources, much like the legacy `clojure-test-mode'. At present,
;; though, there doesn't seem to be much value in this, since the report buffer
;; provides the primary means of interacting with test results.

(defun cider-test-highlight-problem (buffer test)
  "Highlight the BUFFER test definition for the non-passing TEST."
  (with-current-buffer buffer
    ;; we don't need the file name here, as we always operate on the current
    ;; buffer and the line data is correct even for vars that were
    ;; defined interactively
    (nrepl-dbind-response test (type line message expected actual)
      (when line
        (save-excursion
          (goto-char (point-min))
          (forward-line (1- line))
          (search-forward "(" nil t)
          (let ((beg (point)))
            (forward-sexp)
            (cider--make-overlay beg (point) 'cider-test
                                 'font-lock-face (cider-test-type-face type)
                                 'type type
                                 'help-echo message
                                 'message message
                                 'expected expected
                                 'actual actual)))))))

(defun cider-find-var-file (ns var)
  "Return the buffer visiting the file in which the NS VAR is defined.
Or nil if not found."
  (when-let* ((info (cider-var-info (concat ns "/" var) nil cider-info-location-keys))
              (file (nrepl-dict-get info "file")))
    (cider-find-file file)))
(make-obsolete 'cider-find-var-file nil "2.1.0")

(defun cider-test--var-passed-p (tests)
  "Return non-nil when every assertion in TESTS has passed."
  (seq-every-p (lambda (test)
                 (equal "pass" (nrepl-dict-get test "type")))
               tests))

(defun cider-test--add-fringe-indicator (buffer line passed)
  "Put a pass/fail test fringe indicator on the form at LINE in BUFFER.
PASSED selects the green (success) or red (failure) marker.  Does nothing
when LINE is nil."
  (when line
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (forward-line (1- line))
        (cider--make-overlay (line-beginning-position) (line-end-position)
                             'cider-test-fringe-indicator
                             'before-string (if passed
                                                cider--fringe-overlay-good
                                              cider--fringe-overlay-bad))))))

(defun cider-test--var-location (ns var locations)
  "Return where the test VAR of NS is defined, as a cons of file and line.
LOCATIONS is what the test report said about it.  A report that doesn't name
the var, as one of an older cider-nrepl, has the server asked about it,
which is a request for every var."
  (when-let* ((info (or (nrepl-dict-get-in locations (list ns var))
                        (cider-var-info (concat ns "/" var) nil cider-info-location-keys)))
              (file (nrepl-dict-get info "file")))
    (cons file (nrepl-dict-get info "line"))))

(defun cider-test-highlight-problems (results &optional locations)
  "Highlight all non-passing tests in the test RESULTS.
When `cider-fringe-indicators' enables them for tests, also mark every
tested var with a green (all passed) or red (any failure) fringe indicator.
LOCATIONS says where the vars are defined, see `cider-test-last-locations'."
  (nrepl-dict-map
   (lambda (ns vars)
     (nrepl-dict-map
      (lambda (var tests)
        (pcase-let ((`(,file . ,line) (cider-test--var-location ns var locations)))
          (when-let* ((buffer (and file (cider-find-file file))))
            (dolist (test tests)
              (nrepl-dbind-response test (type)
                (unless (equal "pass" type)
                  (cider-test-highlight-problem buffer test))))
            (when (cider--use-fringe-indicators-p 'test)
              (cider-test--add-fringe-indicator
               buffer line (cider-test--var-passed-p tests))))))
      vars))
   results))

(defun cider-test-clear-highlights ()
  "Clear highlighting of non-passing tests from the last test run."
  (interactive)
  (when cider-test-last-results
    (nrepl-dict-map
     (lambda (ns vars)
       (dolist (var (nrepl-dict-keys vars))
         (when-let* ((file (car (cider-test--var-location
                                 ns var cider-test-last-locations)))
                     (buffer (cider-find-file file)))
           (with-current-buffer buffer
             (remove-overlays nil nil 'category 'cider-test)
             (remove-overlays nil nil 'category 'cider-test-fringe-indicator)))))
     cider-test-last-results)))


;;; Test namespaces
;;
;; Test namespace inference exists to enable DWIM test running functions: the
;; same "run-tests" function should be able to be used in a source file, and in
;; its corresponding test namespace. To provide this, we need to map the
;; relationship between those namespaces.

(defcustom cider-test-infer-test-ns 'cider-test-default-test-ns-fn
  "Function to infer the test namespace for NS.
The default implementation uses the simple Leiningen convention of appending
'-test' to the namespace name."
  :type 'function
  :package-version '(cider . "0.7.0"))

(defun cider-test-default-test-ns-fn (ns)
  "For a NS, return the test namespace, which may be the argument itself.
This uses the Leiningen convention of appending '-test' to the namespace name."
  (when ns
    (let ((suffix "-test"))
      (if (string-suffix-p suffix ns)
          ns
        (concat ns suffix)))))


;;; Test execution

(defcustom cider-test-default-include-selectors '()
  "List of include selector strings to use when executing tests if none provided."
  :type '(repeat string)
  :package-version '(cider . "1.1.0"))

(defcustom cider-test-default-exclude-selectors '()
  "List of exclude selector strings to use when executing tests if none provided."
  :type '(repeat string)
  :package-version '(cider . "1.1.0"))

(declare-function cider-emit-interactive-eval-output "cider-eval")
(declare-function cider-emit-interactive-eval-err-output "cider-eval")

(defvar cider-test-selector-history '()
  "History list of the test selectors read from the minibuffer.")

(defun cider-test--prompt-for-selectors (message)
  "Prompt for test selectors with MESSAGE.
The selectors can be either keywords or strings."
  (mapcar
   (lambda (string) (replace-regexp-in-string "^:+" "" string))
   (split-string
    (cider-read-from-minibuffer message nil nil nil
                                'cider-test-selector-history))))

(defun cider-test--run-op (ns repl)
  "The op that runs the tests of NS on REPL, with NS as `cider-test-execute' takes it.
The \"cider/test\" op of a cider-nrepl older than 0.66 runs the tests of one
namespace only, and \"cider/test-all\" the ones of the project."
  (cond ((eq ns :non-passing) "cider/retest")
        ((stringp ns) "cider/test")
        ((cider--middleware-at-least-p "0.66.0-alpha1" repl) "cider/test")
        (t "cider/test-all")))

(defun cider-test-execute (ns &optional tests silent prompt-for-filters)
  "Run tests for NS, which may be a keyword, optionally specifying TESTS.
This tests a single NS, or multiple namespaces when using keywords `:project',
`:loaded' or `:non-passing'.  Optional TESTS are only honored when a single
namespace is specified.  Upon test completion, results are echoed and a test
report is optionally displayed.  When test failures/errors occur, their sources
are highlighted.
If SILENT is non-nil, suppress all messages other then test results.
If PROMPT-FOR-FILTERS is non-nil, prompt the user for a test selector filters.
The include/exclude selectors will be used to filter the tests before
running them."
  ;; `cider-map-repls' with `:auto' does not ensure a connection (it maps over
  ;; zero REPLs when disconnected), so guard here to fail fast with a clear
  ;; error instead of silently doing nothing.
  (cider-ensure-session)
  ;; A silent run is the one of `cider-auto-test-mode', after a load.
  (unless silent
    (cider-ns-state-load-stale-buffers 'test))
  (cider-test-clear-highlights)
  (let ((include-selectors
         (if prompt-for-filters
             (cider-test--prompt-for-selectors
              "Test selectors to include (space separated): ")
           cider-test-default-include-selectors))
        (exclude-selectors
         (if prompt-for-filters
             (cider-test--prompt-for-selectors
              "Test selectors to exclude (space separated): ")
           cider-test-default-exclude-selectors))
        (single-run (null (cdr (cider-map-repls :auto #'identity)))))
    ;; ClojureScript tests run too, via cider-nrepl's cljs.test support
    ;; (clojure-emacs/cider#555); cljc files dispatch to both REPLs.
    ;; Those runs share the report buffer, so their streamed failures would
    ;; land in each other's reports; only a run of its own streams.
    (cider-map-repls :auto
      (lambda (conn)
        (unless silent
          (if (and tests (= (length tests) 1))
              ;; we generate a different message when running individual tests
              (cider-test-echo-running ns (car tests))
            (cider-test-echo-running ns)))
        (cider-test-spinner-start (current-buffer))
        (setq cider-test--current-repl conn)
        (let* ((retest? (eq :non-passing ns))
               ;; the report buffer a streamed run has put failures into
               (streamed-report nil)
               (request `("op" ,(cider-test--run-op ns conn))))
          ;; we add optional parts of the request only when relevant
          (when (and (listp include-selectors) include-selectors)
            (setq request (append request `("include" ,include-selectors))))
          (when (and (listp exclude-selectors) exclude-selectors)
            (setq request (append request `("exclude" ,exclude-selectors))))
          (when (stringp ns)
            (setq request (append request `("ns" ,ns))))
          (when (stringp ns)
            (setq request (append request `("tests" ,tests))))
          (when (or (stringp ns) (eq :project ns))
            (setq request (append request `("load?" ,"true"))))
          (when (and cider-test-fail-fast
                     (not retest?))
            (setq request (append request `("fail-fast" ,"true"))))
          (when (and cider-test-stream-results single-run)
            (setq request (append request `("stream" "true"))))
          (cider-nrepl-send-request
           request
           (lambda (response)
             (nrepl-dbind-response response (summary results locations status out err elapsed-time ns-elapsed-time var-elapsed-time id test-event)
               (when (or (member "done" status)
                         (member "error" status)
                         (member "namespace-not-found" status))
                 (cider-test-spinner-stop)
                 (nrepl--mark-id-completed id)
                 ;; the final report clears this; still set means none came
                 (unless results
                   (cider-test--abandon-streamed-report streamed-report)))
               (cond ((member "namespace-not-found" status)
                      (unless silent
                        (message "No test namespace: %s" (cider-propertize ns 'ns))))
                     (out (cider-emit-interactive-eval-output out))
                     (err (cider-emit-interactive-eval-err-output err))
                     (test-event
                      (setq streamed-report
                            (cider-test--handle-event test-event streamed-report silent
                                                      (stringp ns))))
                     (results
                      (nrepl-dbind-response summary (error fail)
                        (setq cider-test-last-summary summary)
                        (setq cider-test-last-results results)
                        (setq cider-test-last-locations locations)
                        (cider-test-highlight-problems results locations)
                        (cider-test-echo-summary summary results elapsed-time)
                        (if (or (not (zerop (+ error fail)))
                                cider-test-show-report-on-success)
                            (let ((b (cider-test--popup-report)))
                              ;; `cider-make-popup-buffer' now pins the report to
                              ;; its originating REPL and adopts that session's
                              ;; project dir, so no `default-directory' override
                              ;; is needed here anymore.
                              (setq streamed-report nil)
                              (cider-test-render-report
                               b
                               summary
                               results
                               elapsed-time
                               ns-elapsed-time
                               var-elapsed-time))
                          (when (get-buffer cider-test-report-buffer)
                            (with-current-buffer cider-test-report-buffer
                              (let ((inhibit-read-only t))
                                (erase-buffer)))
                            (cider-test-render-report
                             cider-test-report-buffer
                             summary
                             results
                             elapsed-time
                             ns-elapsed-time))))))))
           conn))))))

(defun cider-test-rerun-failed-tests ()
  "Rerun failed and erring tests from the last test run."
  (interactive)
  (if cider-test-last-summary
      (nrepl-dbind-response cider-test-last-summary (fail error)
        (if (not (zerop (+ error fail)))
            (cider-test-execute :non-passing)
          (message "No prior failures to retest")))
    (message "No prior results to retest")))

(defun cider-test-run-loaded-tests (prompt-for-filters)
  "Run all tests defined in currently loaded namespaces.

If PROMPT-FOR-FILTERS is non-nil, prompt the user for a test selectors to
filter the tests with."
  (interactive "P")
  (cider-test-execute :loaded nil nil prompt-for-filters))

(defun cider-test-run-project-tests (prompt-for-filters)
  "Run all tests defined in all project namespaces, loading these as needed.

If PROMPT-FOR-FILTERS is non-nil, prompt the user for a test selectors to
filter the tests with."
  (interactive "P")
  (cider-test-execute :project nil nil prompt-for-filters))

(defun cider-test-run-ns-tests-with-filters (suppress-inference)
  "Run tests filtered by selectors for the current Clojure namespace context.

With a prefix arg SUPPRESS-INFERENCE it will try to run the tests in the
current ns."
  (interactive "P")
  (cider-test-run-ns-tests suppress-inference nil 't))

(defun cider-test-run-ns-tests (suppress-inference &optional silent prompt-for-filters)
  "Run all tests for the current Clojure namespace context.

If SILENT is non-nil, suppress all messages other then test results.
With a prefix arg SUPPRESS-INFERENCE it will try to run the tests in the
current ns.  If PROMPT-FOR-FILTERS is non-nil, prompt the user for
test selectors to filter the tests with."
  (interactive "P")
  (if-let* ((ns (if suppress-inference
                    (cider-current-ns t)
                  (funcall cider-test-infer-test-ns (cider-current-ns t)))))
      (cider-test-execute ns nil silent prompt-for-filters)
    (if (eq major-mode 'cider-test-report-mode)
        (when (y-or-n-p "Test report does not define a namespace.  Rerun failed/erring tests? ")
          (cider-test-rerun-failed-tests))
      (unless silent
        (message "No namespace to test in current context")))))

(defvar cider-test-last-test-ns nil
  "The ns of the last test ran with `cider-test-run-test'.")
(defvar cider-test-last-test-var nil
  "The var of the last test ran with `cider-test-run-test'.")

(defun cider-test-update-last-test (ns var)
  "Update the last test by setting NS and VAR.

See `cider-test-rerun-test'."
  (setq cider-test-last-test-ns ns
        cider-test-last-test-var var))

(defun cider--test-var-p (ns var)
  "Return non-nil if the VAR in NS is a test."
  (if (cider-nrepl-op-supported-p "cider/get-state")
      (cider-resolve--get-in ns "interns" var "test")
    (equal "true"
           (nrepl-dict-get (cider-sync-tooling-eval
                            (format "(clojure.core/-> %s var clojure.core/meta (clojure.core/contains? :test))"
                                    var)
                            ns)
                           "value"))))

(defun cider--extract-test-var-at-point ()
  "Find ns and var for the test at point.
The test ns/var exist as text properties on report items and on highlighted
failed/erred test definitions.

When not found, a test definition at point
or in a corresponding test namespace is searched."
  (let* ((ns-from-text-property (get-text-property (point) 'ns))
         (var-from-text-property (when ns-from-text-property
                                   ;; we're in a `cider-test-report-mode' buffer
                                   ;; or on a highlighted failed/erred test definition
                                   (get-text-property (point) 'var))))
    (or (when (and var-from-text-property
                   ;; Slightly redundant check. However querying `cider-resolve--get-in` is cheap:
                   (cider--test-var-p ns-from-text-property var-from-text-property))
          (list ns-from-text-property var-from-text-property))
        (when-let* ((n (cider-get-ns-name))
                    (v (cadr (clojure-find-def))))
          (or (when (cider--test-var-p n v)
                (list n v))
              (let ((derived-ns (funcall cider-test-infer-test-ns n))
                    (derived-var (concat v "-test")))
                ;; deftest foo-test:
                (or (when (cider--test-var-p derived-ns derived-var)
                      (list derived-ns derived-var))
                    ;; deftest foo (less usual, but quite frequent):
                    (when (cider--test-var-p derived-ns v)
                      (list derived-ns v)))))))))

(defun cider-test-run-test ()
  "Run the test at point.
The test ns/var exist as text properties on report items and on highlighted
failed/erred test definitions.

When not found, a test definition at point
or in a corresponding test namespace is searched."
  (interactive)
  (let* ((found (cider--extract-test-var-at-point))
         (found-ns (car found))
         (found-var (cadr found)))
    (if (not found-var)
        (message "No test found at point")
      (cider-test-update-last-test found-ns (list found-var))
      (cider-test-execute found-ns (list found-var)))))

(defun cider-test-rerun-test ()
  "Re-run the test that was previously ran."
  (interactive)
  (if (and cider-test-last-test-ns cider-test-last-test-var)
      (cider-test-execute cider-test-last-test-ns cider-test-last-test-var)
    (user-error "No test to re-run")))

;;; Auto-test mode
(defun cider--test-silently ()
  "Like `cider-test-run-tests', but with less feedback.
Only notify the user if there actually were any tests to run and only after
the results are received."
  (when (and (cider-connected-p)
             ;; the command that's loading them is about to run something itself
             (not cider-ns-state-loading-stale-buffers))
    (let ((cider-auto-select-test-report-buffer nil)
          (cider-test-show-report-on-success nil))
      (cider-test-run-ns-tests nil 'soft))))

;;;###autoload
(define-minor-mode cider-auto-test-mode
  "Toggle automatic testing of Clojure files.

When enabled this reruns tests every time a Clojure file is loaded.
Only runs tests corresponding to the loaded file's namespace and does
nothing if no tests are defined or if the file failed to load."
  :init-value nil :lighter (cider-mode " Test") :keymap nil
  :global t
  (if cider-auto-test-mode
      (add-hook 'cider-file-loaded-hook #'cider--test-silently)
    (remove-hook 'cider-file-loaded-hook #'cider--test-silently)))

(provide 'cider-test)

;;; cider-test.el ends here
