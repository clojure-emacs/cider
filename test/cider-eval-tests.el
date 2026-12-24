;;; cider-eval-tests.el  -*- lexical-binding: t; -*-

;; Copyright © 2012-2026 Arne Brasseur

;; Author: Arne Brasseur

;; This file is NOT part of GNU Emacs.

;; This program is free software: you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see `http://www.gnu.org/licenses/'.

;;; Commentary:

;; This file is part of CIDER

;;; Code:

(require 'buttercup)
(require 'cider-eval)
(require 'cider-test-utils "test/utils/cider-test-utils")
(require 'cider-connection-test-utils "test/utils/cider-connection-test-utils")

;; Defined by clojure-ts-mode, which isn't loaded in the main test suite.
;; Declare it special here so the `cider-eval-dwim' binding test observes a
;; dynamic (not lexical) binding.
(defvar clojure-ts-toplevel-inside-comment-form nil)

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider-eval-pprint-with-multiline-comment-handler"
  (it "forwards stdout to the interactive eval output sink (#3732)"
    (spy-on 'cider-emit-interactive-eval-output)
    (with-temp-buffer
      (let ((handler (cider-eval-pprint-with-multiline-comment-handler
                      (current-buffer) (point-marker) ";; => " ";;    " "")))
        (funcall handler (nrepl-dict "out" "Elapsed time: 0.042 msecs\n"))
        (expect 'cider-emit-interactive-eval-output
                :to-have-been-called-with "Elapsed time: 0.042 msecs\n"))))

  (it "tracks async buffer edits using markers (#2607)"
    (with-temp-buffer
      (setq-local nrepl-pending-requests (make-hash-table :test 'equal))
      (insert "(+ 1 2)")
      (let* ((indent-line-function #'ignore)
             (insertion-point (point-max))
             (handler (cider-eval-pprint-with-multiline-comment-handler
                       (current-buffer) insertion-point ";; => " ";;    " "")))
        ;; simulate user editing BEFORE the eval result arrives:
        (goto-char 1)
        (insert "(ns repro)\n\n")
        (funcall handler (nrepl-dict "value" "3"))
        (funcall handler (nrepl-dict "status" '("done")))
        (expect (string-trim (buffer-string)) :to-equal
                (concat "(ns repro)\n\n"
                        "(+ 1 2)\n"
                        ";; => 3")))))

  ;; When eval produces both a value and stderr output (e.g. a reflection warning),
  ;; the two must not be interleaved in the inserted comment.
  (it "keeps value and stderr separate when both are present"
    (with-temp-buffer
      (setq-local nrepl-pending-requests (make-hash-table :test 'equal))
      (let* ((indent-line-function #'ignore)
             (handler (cider-eval-pprint-with-multiline-comment-handler
                       (current-buffer) (point-marker) ";; => " ";;    " "")))
        ;; Simulate nREPL responses: stderr chunk interleaved with value chunks
        (funcall handler (nrepl-dict "value" "{:a 1, "))
        (funcall handler (nrepl-dict "err" "Reflection warning, user.clj:5:1 - reference to field foo can't be resolved.\n"))
        (funcall handler (nrepl-dict "value" ":b 2}"))
        (funcall handler (nrepl-dict "status" '("done")))
        ;; Value and stderr should be separated by a newline, not mashed together
        (expect (string-trim (buffer-string))
                :to-equal
                (concat ";; => {:a 1, :b 2}\n"
                        ";;    Reflection warning, user.clj:5:1 - reference to field foo can't be resolved.")))))

  (it "inserts only the value when no stderr is produced"
    (with-temp-buffer
      (setq-local nrepl-pending-requests (make-hash-table :test 'equal))
      (let* ((indent-line-function #'ignore)
             (handler (cider-eval-pprint-with-multiline-comment-handler
                       (current-buffer) (point-marker) ";; => " ";;    " "")))
        (funcall handler (nrepl-dict "value" "42"))
        (funcall handler (nrepl-dict "status" '("done")))
        (expect (string-trim (buffer-string)) :to-equal ";; => 42"))))

  (it "inserts only stderr when no value is produced"
    (with-temp-buffer
      (setq-local nrepl-pending-requests (make-hash-table :test 'equal))
      (let* ((indent-line-function #'ignore)
             (handler (cider-eval-pprint-with-multiline-comment-handler
                       (current-buffer) (point-marker) ";; => " ";;    " "")))
        (funcall handler (nrepl-dict "err" "Syntax error compiling at (user.clj:5:1)\nUnable to resolve symbol: oops in this context\n"))
        (funcall handler (nrepl-dict "status" '("done")))
        (expect (string-trim (buffer-string)) :to-equal
                (concat ";; => Syntax error compiling at (user.clj:5:1)\n"
                        ";;    Unable to resolve symbol: oops in this context")))))

  (it "replaces an existing multiline comment on re-eval"
    (with-temp-buffer
      (setq-local nrepl-pending-requests (make-hash-table :test 'equal))
      (let ((indent-line-function #'ignore))
        (insert "(inc 0)\n")
        (let ((h (cider-eval-pprint-with-multiline-comment-handler
                  (current-buffer) (point) ";; => " ";;    " "")))
          (funcall h (nrepl-dict "value" "1"))
          (funcall h (nrepl-dict "status" '("done")))
          (expect (buffer-string) :to-equal "(inc 0)\n;; => 1"))
        ;; Simulate an edit and re-eval
        (goto-char (point-min))
        (kill-line 1)
        (insert "(dec 3)\n")
        (let ((h (cider-eval-pprint-with-multiline-comment-handler
                  (current-buffer) (point) ";; => " ";;    " "")))
          (funcall h (nrepl-dict "value" "2"))
          (funcall h (nrepl-dict "status" '("done")))
          (expect (buffer-string) :to-equal "(dec 3)\n;; => 2")))))

  (it "replaces a single-line comment with a multiline result"
    (with-temp-buffer
      (setq-local nrepl-pending-requests (make-hash-table :test 'equal))
      (let ((indent-line-function #'ignore)
            loc)
        (insert "(range 3)\n")
        (setq loc (point))
        (let ((h1 (cider-eval-pprint-with-multiline-comment-handler
                   (current-buffer) loc ";; => " ";;    " "")))
          (funcall h1 (nrepl-dict "value" "(0 1 2)"))
          (funcall h1 (nrepl-dict "status" '("done")))
          (expect (buffer-string) :to-equal "(range 3)\n;; => (0 1 2)"))
        (let ((h2 (cider-eval-pprint-with-multiline-comment-handler
                   (current-buffer) loc ";; => " ";;    " "")))
          (funcall h2 (nrepl-dict "value" "(0\n 1\n 2)"))
          (funcall h2 (nrepl-dict "status" '("done")))
          (expect (buffer-string) :to-equal
                  (concat "(range 3)\n"
                          ";; => (0\n"
                          ";;     1\n"
                          ";;     2)")))))))

(describe "cider--auto-inspect-after-eval-p"
  (it "treats t and `interactive' as interactive-only (back-compat)"
    (dolist (val '(t interactive))
      (let ((cider-auto-inspect-after-eval val))
        (expect (cider--auto-inspect-after-eval-p 'interactive) :to-be-truthy)
        (expect (cider--auto-inspect-after-eval-p 'repl) :not :to-be-truthy))))
  (it "treats `repl' as repl-only"
    (let ((cider-auto-inspect-after-eval 'repl))
      (expect (cider--auto-inspect-after-eval-p 'repl) :to-be-truthy)
      (expect (cider--auto-inspect-after-eval-p 'interactive) :not :to-be-truthy)))
  (it "treats `all' as both contexts"
    (let ((cider-auto-inspect-after-eval 'all))
      (expect (cider--auto-inspect-after-eval-p 'interactive) :to-be-truthy)
      (expect (cider--auto-inspect-after-eval-p 'repl) :to-be-truthy)))
  (it "treats nil as never"
    (let ((cider-auto-inspect-after-eval nil))
      (expect (cider--auto-inspect-after-eval-p 'interactive) :not :to-be-truthy)
      (expect (cider--auto-inspect-after-eval-p 'repl) :not :to-be-truthy))))
(describe "cider-interactive-eval"
  (it "ensures a connection before dispatching to REPLs (#3028)"
    (spy-on 'cider-ensure-session)
    (spy-on 'cider--ensure-repl-to-eval-in)
    (spy-on 'cider-map-repls)
    (cider-interactive-eval "42")
    (expect 'cider-ensure-session :to-have-been-called))

  (it "doesn't start waiting for a result when no REPL can take the form"
    (spy-on 'cider-ensure-session)
    (spy-on 'cider--ensure-repl-to-eval-in :and-call-fake
            (lambda () (user-error "No cljs REPLs in current session")))
    (spy-on 'cider--eval-pending-overlay-start)
    (expect (cider-interactive-eval "42") :to-throw 'user-error)
    (expect 'cider--eval-pending-overlay-start :not :to-have-been-called))

  (it "doesn't dispatch when there's no connection (#3028)"
    ;; Before this guard, `cider-eval-*' commands failed silently with no REPL.
    (spy-on 'cider-ensure-session :and-call-fake
            (lambda () (user-error "No linked CIDER sessions")))
    (spy-on 'cider-map-repls)
    (expect (cider-interactive-eval "42") :to-throw 'user-error)
    (expect 'cider-map-repls :not :to-have-been-called))

  (it "works as expected in empty Clojure buffers"
    (spy-on 'cider-nrepl-send-eval-request :and-return-value nil)
    ;; Exercise the eval dispatch with a connection present.  Stub the
    ;; connection check so the test doesn't depend on resolving the session
    ;; from an unlinked temp buffer (which is platform-dependent).
    (spy-on 'cider-ensure-session)
    (let ((default-directory "/tmp/a-dir"))
      (with-repl-buffer "interaction-session" 'clj _b
        (with-temp-buffer
          (clojure-mode)
          (expect (cider-interactive-eval "(+ 1)") :not :to-throw))))))

(describe "cider--ensure-repl-to-eval-in"
  (it "does nothing when there's a REPL for the buffer"
    (spy-on 'cider-map-repls :and-return-value '(repl))
    (expect (cider--ensure-repl-to-eval-in) :not :to-throw))

  (it "says what kind of REPL the session lacks"
    (spy-on 'cider-map-repls :and-return-value nil)
    (spy-on 'sesman-current-session :and-return-value nil)
    (spy-on 'cider-repl-type-for-buffer :and-return-value 'cljs)
    (spy-on 'cider--current-session-name :and-return-value "demo")
    (let ((err (should-error (cider--ensure-repl-to-eval-in) :type 'user-error)))
      (expect (error-message-string err) :to-match "No cljs REPLs")))

  (it "says that a ClojureScript REPL isn't ready, and asks it for its state again"
    (with-temp-buffer
      (setq-local cider-repl-cljs-upgrade-pending t)
      (let ((repl (current-buffer)))
        (spy-on 'cider-map-repls :and-return-value nil)
        (spy-on 'sesman-current-session :and-return-value (list "demo" repl))
        (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
        (spy-on 'cider-nrepl-send-unhandled-request)
        (let ((err (should-error (cider--ensure-repl-to-eval-in) :type 'user-error)))
          (expect (error-message-string err) :to-match "ready yet"))
        (expect 'cider-nrepl-send-unhandled-request
                :to-have-been-called-with '("op" "cider/get-state") repl)))))

(describe "cider--prep-interactive-eval"
  :var (reported)
  (before-each
    (setq reported nil)
    (spy-on 'cider--clear-compilation-highlights)
    (spy-on 'cider--quit-error-window)
    (spy-on 'cider-repl--ns-form-changed-p :and-return-value t)
    (spy-on 'cider-repl--cache-ns-form))

  (it "caches the ns form once it has been evaluated"
    (spy-on 'cider-nrepl-sync-request:eval
            :and-return-value (nrepl-dict "value" "nil" "status" '("done")))
    (with-clojure-buffer "(ns my.ns)\n\n(foo)|"
      (cider--prep-interactive-eval "(foo)" 'conn)
      (expect 'cider-repl--cache-ns-form :to-have-been-called)))

  (it "reports a failing ns form and doesn't cache it"
    (spy-on 'cider-nrepl-sync-request:eval
            :and-return-value (nrepl-dict "ex" "class java.io.FileNotFoundException"
                                          "status" '("eval-error" "done")))
    (let ((nrepl-err-handler-function (lambda (buffer) (setq reported buffer))))
      (with-clojure-buffer "(ns my.ns (:require [no.such.lib]))\n\n(foo)|"
        (cider--prep-interactive-eval "(foo)" 'conn)
        (expect 'cider-repl--cache-ns-form :not :to-have-been-called)
        (expect reported :to-be (current-buffer)))))

  (it "caches the ns form without evaluating it when tracking is off"
    (spy-on 'cider-nrepl-sync-request:eval)
    (let ((cider-auto-track-ns-form-changes nil))
      (with-clojure-buffer "(ns my.ns)\n\n(foo)|"
        (cider--prep-interactive-eval "(foo)" 'conn)
        (expect 'cider-nrepl-sync-request:eval :not :to-have-been-called)
        (expect 'cider-repl--cache-ns-form :to-have-been-called)))))

(describe "cider-eval-last-sexp-and-replace"
  :var (handler)
  (before-each
    (setq handler nil)
    (spy-on 'cider--nrepl-pr-request-plist :and-return-value nil)
    (spy-on 'cider-interactive-eval :and-call-fake
            (lambda (_form callback &rest _) (setq handler callback))))

  (it "evaluates the form once and replaces it with the value"
    (with-clojure-buffer "(def x (+ 1 2)|)"
      (cider-eval-last-sexp-and-replace)
      (expect 'cider-interactive-eval :to-have-been-called-times 1)
      (expect (car (spy-calls-args-for 'cider-interactive-eval 0))
              :to-equal "(+ 1 2)")
      (funcall handler (nrepl-dict "value" "3"))
      (expect (buffer-string) :to-equal "(def x 3)")
      (expect (looking-at-p ")") :to-be-truthy)
      (expect (current-kill 0) :to-equal "(+ 1 2)")))

  (it "leaves the form alone when the evaluation fails"
    (spy-on 'cider-default-err-handler)
    (with-clojure-buffer "(def x (/ 1 0)|)"
      (cider-eval-last-sexp-and-replace)
      (funcall handler (nrepl-dict "ex" "class java.lang.ArithmeticException"
                                   "status" '("eval-error")))
      (expect 'cider-default-err-handler :to-have-been-called)
      (expect (buffer-string) :to-equal "(def x (/ 1 0))"))))

(describe "the point-based eval commands with no form at point"
  ;; These used to crash with (wrong-type-argument integer-or-marker-p nil)
  ;; when the respective primitive found nothing (e.g. an empty buffer, or
  ;; right after a top-level form for `cider-eval-list-at-point').
  (it "cider-eval-sexp-at-point signals a user-error"
    (with-clojure-buffer ""
      (expect (cider-eval-sexp-at-point) :to-throw 'user-error)))

  (it "cider-tap-sexp-at-point signals a user-error"
    (with-clojure-buffer ""
      (expect (cider-tap-sexp-at-point) :to-throw 'user-error)))

  (it "cider-eval-sexp-at-point-in-context signals a user-error"
    (with-clojure-buffer ""
      (expect (cider-eval-sexp-at-point-in-context nil) :to-throw 'user-error)))

  (it "cider-eval-list-at-point signals a user-error right after a top-level form"
    (with-clojure-buffer "(foo 1)|"
      (expect (cider-eval-list-at-point) :to-throw 'user-error))))

(describe "cider--comment-format"
  (it "returns the configured prefixes for the `line' style"
    (let ((cider-comment-style 'line)
          (cider-comment-prefix ";; => ")
          (cider-comment-continued-prefix ";;    ")
          (cider-comment-postfix ""))
      (expect (cider--comment-format) :to-equal '(";; => " ";;    " ""))))
  (it "wraps results in a reader discard form for the `discard' style"
    (let ((cider-comment-style 'discard))
      (expect (cider--comment-format) :to-equal '("#_" "" ""))))
  (it "wraps results in a comment form for the `comment' style"
    (let ((cider-comment-style 'comment))
      (expect (cider--comment-format) :to-equal '("(comment " "" ")")))))

(describe "cider-maybe-insert-multiline-comment"
  ;; neutralize mode-specific indentation so the assertions are deterministic
  (it "produces a line comment for the `line' style"
    (with-temp-buffer
      (let ((indent-line-function #'ignore))
        (cider-maybe-insert-multiline-comment "42" ";; => " ";;    " ""))
      (expect (buffer-string) :to-equal ";; => 42")))
  (it "produces a reader discard form for the `discard' style"
    (with-temp-buffer
      (let ((indent-line-function #'ignore))
        (cider-maybe-insert-multiline-comment "42" "#_" "" ""))
      (expect (buffer-string) :to-equal "#_42")))
  (it "produces a comment form for the `comment' style"
    (with-temp-buffer
      (let ((indent-line-function #'ignore))
        (cider-maybe-insert-multiline-comment "42" "(comment " "" ")"))
      (expect (buffer-string) :to-equal "(comment 42)")))
  (it "keeps a multiline result as a single navigable datum for the `ignore' style"
    (with-temp-buffer
      (let ((indent-line-function #'ignore))
        (cider-maybe-insert-multiline-comment "{:a 1\n :b 2}" "#_" "" ""))
      (expect (buffer-string) :to-equal "#_{:a 1\n :b 2}")))
  (it "balances the closing paren for a multiline `comment' style result"
    (with-temp-buffer
      (let ((indent-line-function #'ignore))
        (cider-maybe-insert-multiline-comment "{:a 1\n :b 2}" "(comment " "" ")"))
      (expect (buffer-string) :to-equal "(comment {:a 1\n :b 2})"))))

(describe "cider--last-comment-form-bounds"
  (it "returns nil when there is no top-level comment form"
    (with-temp-buffer
      (clojure-mode)
      (insert "(ns foo)\n\n(defn x [] 1)\n")
      (expect (cider--last-comment-form-bounds) :to-be nil)))
  (it "finds the last top-level comment form"
    (with-temp-buffer
      (clojure-mode)
      (insert "(comment (a))\n\n(defn x [] 1)\n\n(comment (b))\n")
      (pcase-let ((`(,beg . ,end) (cider--last-comment-form-bounds)))
        (expect (buffer-substring-no-properties beg end) :to-equal "(comment (b))"))))
  (it "ignores a comment form that sits inside a string"
    (with-temp-buffer
      (clojure-mode)
      (insert "(def s \"x\n(comment y)\")\n")
      (expect (cider--last-comment-form-bounds) :to-be nil))))

(describe "cider--insert-in-comment"
  ;; assert via `read' so the tests don't depend on clojure-mode indentation
  (it "creates a comment block containing the form when none exists"
    (with-temp-buffer
      (clojure-mode)
      (insert "(ns foo)\n\n(defn x [] 1)\n")
      (cider--insert-in-comment "(x)")
      (pcase-let ((`(,beg . ,end) (cider--last-comment-form-bounds)))
        (expect (car (read-from-string (buffer-substring-no-properties beg end)))
                :to-equal '(comment (x))))
      ;; the original code is left intact
      (expect (string-search "(defn x [] 1)" (buffer-string)) :not :to-be nil)))
  (it "appends the form as the last element of an existing comment block"
    (with-temp-buffer
      (clojure-mode)
      (insert "(ns foo)\n\n(comment\n  (a))\n")
      (cider--insert-in-comment "(b)")
      (pcase-let ((`(,beg . ,end) (cider--last-comment-form-bounds)))
        (let ((forms (car (read-from-string (buffer-substring-no-properties beg end)))))
          (expect (car forms) :to-equal 'comment)
          (expect (car (last forms)) :to-equal '(b))))))
  (it "separates appended entries with a blank line"
    (with-temp-buffer
      (clojure-mode)
      (insert "(comment\n  (a))\n")
      (cider--insert-in-comment "(b)")
      (goto-char (point-min))
      (search-forward "(a)")
      (forward-line 1)
      ;; the line between the two entries is blank
      (expect (looking-at-p "[ \t]*$") :to-be-truthy)))
  (it "returns an end marker sitting just before the block's closing paren"
    ;; this is where the eval result is inserted (inside the block, after the form)
    (with-temp-buffer
      (clojure-mode)
      (insert "(ns foo)\n\n(comment\n  (a))\n")
      (pcase-let ((`(,_beg . ,end) (cider--insert-in-comment "(b)")))
        (goto-char end)
        (skip-chars-forward " \t\n")
        (expect (char-after) :to-equal ?\)))))
  (it "appends to the last comment form when several are present"
    (with-temp-buffer
      (clojure-mode)
      (insert "(comment (a))\n\n(comment (b))\n")
      (cider--insert-in-comment "(c)")
      ;; the first block is untouched...
      (expect (string-search "(comment (a))" (buffer-string)) :not :to-be nil)
      ;; ...and the form lands in the last one
      (pcase-let ((`(,beg . ,end) (cider--last-comment-form-bounds)))
        (let ((forms (car (read-from-string (buffer-substring-no-properties beg end)))))
          (expect (car (last forms)) :to-equal '(c)))))))

(describe "cider-jump-to-comment"
  (it "moves point into the last comment form when one exists"
    (with-temp-buffer
      (clojure-mode)
      (insert "(comment (a))\n\n(defn x [] 1)\n\n(comment (b))\n")
      (goto-char (point-min))
      (cider-jump-to-comment)
      (pcase-let ((`(,beg . ,end) (cider--last-comment-form-bounds)))
        (expect (<= beg (point) end) :to-be-truthy)
        ;; it's the last block
        (expect (buffer-substring-no-properties beg end) :to-equal "(comment (b))"))))
  (it "creates a comment block and moves into it when none exists"
    (with-temp-buffer
      (clojure-mode)
      (insert "(ns foo)\n\n(defn x [] 1)\n")
      (goto-char (point-min))
      (cider-jump-to-comment)
      (pcase-let ((bounds (cider--last-comment-form-bounds)))
        (expect bounds :not :to-be nil)
        (expect (<= (car bounds) (point) (cdr bounds)) :to-be-truthy))))
  (it "pushes the original location onto the mark ring"
    (with-temp-buffer
      (clojure-mode)
      (insert "(ns foo)\n\n(defn x [] 1)\n\n(comment (a))\n")
      (goto-char (point-min))
      (forward-char 4)
      (let ((start (point)))
        (cider-jump-to-comment)
        (expect (marker-position (mark-marker)) :to-equal start)))))

(describe "cider-extract-error-info"
  (it "Matches Clojure compilation exceptions"
    (expect (cider-extract-error-info cider-compilation-regexp "Syntax error compiling clojure.core/let at (src/haystack/analyzer.clj:18:1).\n[1] - failed: even-number-of-forms? at: [:bindings] spec: :clojure.core.specs.alpha/bindings\n")
            :to-equal '("src/haystack/analyzer.clj" 18 1 cider-error-highlight-face "Syntax error compiling clojure.core/let at (src/haystack/analyzer.clj:18:1).\n[1] - failed: even-number-of-forms? at: [:bindings] spec: :clojure.core.specs.alpha/bindings\n"))
    (expect (cider-extract-error-info cider-compilation-regexp "Syntax error macroexpanding clojure.core/let at (src/haystack/analyzer.clj:18:1).\n[1] - failed: even-number-of-forms? at: [:bindings] spec: :clojure.core.specs.alpha/bindings\n")
            :to-equal '("src/haystack/analyzer.clj" 18 1 cider-error-highlight-face "Syntax error macroexpanding clojure.core/let at (src/haystack/analyzer.clj:18:1).\n[1] - failed: even-number-of-forms? at: [:bindings] spec: :clojure.core.specs.alpha/bindings\n"))
    (expect (cider-extract-error-info cider-compilation-regexp "Syntax error reading source at (/Users/vemv/haystack/src/haystack/parser.cljc:13:0).")
            :to-equal '("/Users/vemv/haystack/src/haystack/parser.cljc" 13 0 cider-error-highlight-face "Syntax error reading source at (/Users/vemv/haystack/src/haystack/parser.cljc:13:0)."))
    (expect (cider-extract-error-info cider-compilation-regexp "Syntax error FOOING clojure.core/let at (src/haystack/analyzer.clj:18:1).\n[1] - failed: even-number-of-forms? at: [:bindings] spec: :clojure.core.specs.alpha/bindings\n")
            :to-be nil)))

(describe "cider--shorten-error-message"
  (it "strips compilation error prefixes"
    (expect (cider--shorten-error-message
             "Syntax error compiling clojure.core/let at (src/foo.clj:18:1).\nbad stuff")
            :to-equal "bad stuff"))

  (it "strips reflection warning prefixes"
    (expect (cider--shorten-error-message
             "Reflection warning, /tmp/foo/src/core.clj:14:1 - call to method foo")
            :to-equal "call to method foo"))

  (it "strips module info suffixes"
    (expect (cider--shorten-error-message
             "No matching method found (Long is in module java.base of loader 'bootstrap'; String is in module java.base of loader 'bootstrap')")
            :to-equal "No matching method found"))

  (it "returns simple messages unchanged"
    (expect (cider--shorten-error-message "something went wrong")
            :to-equal "something went wrong")))

(describe "cider--matching-delimiter"
  (it "returns closing delimiters for opening ones"
    (expect (cider--matching-delimiter ?\() :to-equal ?\))
    (expect (cider--matching-delimiter ?\[) :to-equal ?\])
    (expect (cider--matching-delimiter ?\{) :to-equal ?\}))

  (it "returns opening delimiters for closing ones"
    (expect (cider--matching-delimiter ?\)) :to-equal ?\()
    (expect (cider--matching-delimiter ?\]) :to-equal ?\[)
    (expect (cider--matching-delimiter ?\}) :to-equal ?\{)))

(describe "cider--insert-closing-delimiters"
  (it "closes open parentheses"
    (expect (cider--insert-closing-delimiters "(defn foo [x]")
            :to-equal "(defn foo [x])"))

  (it "closes nested open forms"
    (expect (cider--insert-closing-delimiters "(let [x (+ 1 2")
            :to-equal "(let [x (+ 1 2)])"))

  (it "handles already balanced code"
    (expect (cider--insert-closing-delimiters "(+ 1 2)")
            :to-equal "(+ 1 2)"))

  (it "closes open maps and vectors"
    (expect (cider--insert-closing-delimiters "{:a [1 2")
            :to-equal "{:a [1 2]}"))

  (it "closes deeply nested mixed delimiters"
    (expect (cider--insert-closing-delimiters "(let [a 1] (prn 1 [2 {3 4")
            :to-equal "(let [a 1] (prn 1 [2 {3 4}]))"))

  (it "puts the delimiters on a new line after a trailing comment"
    (expect (cider--insert-closing-delimiters "(-> b\n keyword ;;=> :str")
            :to-equal "(-> b\n keyword ;;=> :str\n)"))

  (it "ignores the delimiters in comments, strings and character literals"
    (expect (cider--insert-closing-delimiters "(str ; tricky (\n 1")
            :to-equal "(str ; tricky (\n 1)")
    (expect (cider--insert-closing-delimiters "(str \"a (b\" 1")
            :to-equal "(str \"a (b\" 1)")
    (expect (cider--insert-closing-delimiters "(str \\( 1")
            :to-equal "(str \\( 1)"))

  (it "closes the string the code ends in"
    (expect (cider--insert-closing-delimiters "(str \"a (b")
            :to-equal "(str \"a (b\")")))

(describe "cider-clojure-compilation-error-phases"
  (it "returns the default value when set to t"
    (let ((cider-clojure-compilation-error-phases t))
      (expect (cider-clojure-compilation-error-phases)
              :to-equal cider-clojure-compilation-error-phases-default-value)))

  (it "returns the custom value when not t"
    (let ((cider-clojure-compilation-error-phases '(:compile-error)))
      (expect (cider-clojure-compilation-error-phases)
              :to-equal '(:compile-error)))))

(describe "cider--guess-eval-context"
  (it "extracts let bindings from parent forms"
    (with-clojure-buffer "(let [x 1\n      y 2]\n  |)"
      (let ((ctx (cider--guess-eval-context)))
        (expect ctx :to-match "x 1")
        (expect ctx :to-match "y 2"))))

  (it "returns empty string when not inside a let"
    (with-clojure-buffer "(defn foo [] |)"
      (expect (cider--guess-eval-context) :to-equal ""))))

(describe "cider-make-eval-handler"
  :var (nrepl-pending-requests nrepl-completed-requests)
  (before-each
    (setq nrepl-pending-requests (make-hash-table :test 'equal)
          nrepl-completed-requests (make-hash-table :test 'equal))
    ;; ns tracking calls into cider--update-buffer-ns; stub it so we don't
    ;; depend on the real connection-side behavior here.
    (spy-on 'cider--update-buffer-ns))

  (it "tracks ns by delegating to cider--update-buffer-ns"
    (let ((handler (cider-make-eval-handler :buffer 'sentinel-buf)))
      (funcall handler '(dict "id" "1" "value" "42" "ns" "user")))
    (expect 'cider--update-buffer-ns :to-have-been-called-with 'sentinel-buf "user"))

  (it "defaults :on-eval-error to cider-default-err-handler"
    (spy-on 'cider-default-err-handler)
    (let ((handler (cider-make-eval-handler :buffer 'sentinel-buf)))
      (funcall handler '(dict "id" "1" "status" ("eval-error"))))
    (expect 'cider-default-err-handler :to-have-been-called-with 'sentinel-buf))

  (it "honors a user-supplied :on-eval-error over the default"
    (spy-on 'cider-default-err-handler)
    (let ((custom-called nil))
      (let ((handler (cider-make-eval-handler
                      :buffer 'sentinel-buf
                      :on-eval-error (lambda () (setq custom-called t)))))
        (funcall handler '(dict "id" "1" "status" ("eval-error"))))
      (expect custom-called :to-be t)
      (expect 'cider-default-err-handler :not :to-have-been-called)))

  (it "prompts via cider-need-input on need-input status, passing the response"
    (spy-on 'cider-need-input)
    (let ((handler (cider-make-eval-handler :buffer 'sentinel-buf)))
      (funcall handler '(dict "id" "1" "status" ("need-input"))))
    (expect 'cider-need-input :to-have-been-called-with
            'sentinel-buf '(dict "id" "1" "status" ("need-input"))))

  (it "prints a message on namespace-not-found status, with the ns name"
    (spy-on 'message)
    (let ((handler (cider-make-eval-handler :buffer 'sentinel-buf)))
      (funcall handler '(dict "id" "1"
                              "status" ("namespace-not-found")
                              "ns" "missing.ns")))
    (expect 'message :to-have-been-called-with "Namespace `%s' not found." "missing.ns")))

(describe "cider--eval-pending-overlay-p"
  (it "is non-nil for an overlay-bound result with the default handler"
    (let ((cider-show-spinner t)
          (cider-eval-result-display 'both))
      (expect (cider--eval-pending-overlay-p nil 10) :to-be-truthy))
    (let ((cider-show-spinner t)
          (cider-eval-result-display 'overlay))
      (expect (cider--eval-pending-overlay-p nil 10) :to-be-truthy)))

  (it "is nil when the spinner is disabled"
    (let ((cider-show-spinner nil)
          (cider-eval-result-display 'both))
      (expect (cider--eval-pending-overlay-p nil 10) :to-be nil)))

  (it "is nil when the result only goes to the echo area"
    (let ((cider-show-spinner t)
          (cider-eval-result-display 'echo))
      (expect (cider--eval-pending-overlay-p nil 10) :to-be nil)))

  (it "is nil with a custom callback or an unknown position"
    (let ((cider-show-spinner t)
          (cider-eval-result-display 'both))
      (expect (cider--eval-pending-overlay-p #'ignore 10) :to-be nil)
      (expect (cider--eval-pending-overlay-p nil nil) :to-be nil))))

(describe "cider--eval-pending-overlay-start / -remove"
  (it "registers a spinner overlay and clears it on removal"
    (with-temp-buffer
      (insert "(+ 1 1)")
      (let* ((cider-spinner-delay 1)
             (ov (cider--eval-pending-overlay-start (point-max))))
        (expect (overlayp ov) :to-be-truthy)
        (expect (memq ov cider--eval-pending-overlays) :to-be-truthy)
        (expect (timerp (overlay-get ov 'cider-pending-timer)) :to-be-truthy)
        (cider--eval-pending-overlay-remove)
        (expect cider--eval-pending-overlays :to-be nil)
        (expect (overlay-buffer ov) :to-be nil)
        ;; the animation timer is cancelled (no longer scheduled)
        (expect (memq (overlay-get ov 'cider-pending-timer) timer-list)
                :to-be nil)))))

(describe "cider-eval-pprint-menu--print-fn"
  (it "interns a known printer to a symbol"
    (expect (cider-eval-pprint-menu--print-fn "pprint") :to-equal 'pprint)
    (expect (cider-eval-pprint-menu--print-fn "orchard") :to-equal 'orchard)
    (expect (cider-eval-pprint-menu--print-fn "fipp") :to-equal 'fipp))
  (it "keeps a custom var name as a string"
    (expect (cider-eval-pprint-menu--print-fn "my.ns/printer") :to-equal "my.ns/printer")))

(describe "cider-eval-pprint-menu--apply-args"
  (it "binds the printer from the --print-fn= argument"
    (let (captured)
      (cider-eval-pprint-menu--apply-args
       '("--print-fn=fipp")
       (lambda () (interactive) (setq captured cider-print-fn)))
      (expect captured :to-equal 'fipp)))

  (it "keeps the configured printer when no argument is set"
    (let ((cider-print-fn 'pprint) captured)
      (cider-eval-pprint-menu--apply-args
       nil
       (lambda () (interactive) (setq captured cider-print-fn)))
      (expect captured :to-equal 'pprint))))

(describe "cider--external-body-url"
  (it "extracts the URL from an external-body content-type"
    (expect (cider--external-body-url
             (list "message/external-body"
                   (nrepl-dict "access-type" "URL" "URL" "file:/tmp/x.png")))
            :to-equal "file:/tmp/x.png"))
  (it "returns nil for other content types"
    (expect (cider--external-body-url (list "image/png" (nrepl-dict)))
            :to-be nil)))

(describe "cider--rich-content-fallback-string"
  (it "falls back to the URL for external bodies"
    (expect (cider--rich-content-fallback-string
             ""
             (list "message/external-body"
                   (nrepl-dict "access-type" "URL" "URL" "https://foo.bar/x.png")))
            :to-equal "https://foo.bar/x.png"))
  (it "falls back to a short tag for images"
    (expect (cider--rich-content-fallback-string "<binary>" (list "image/png" (nrepl-dict)))
            :to-equal "#content[image/png]"))
  (it "falls back to the raw body for anything else"
    (expect (cider--rich-content-fallback-string "graph foo {}" (list "text/vnd.graphviz" (nrepl-dict)))
            :to-equal "graph foo {}")))

(describe "cider--display-rich-content"
  (it "does nothing when the destination is nil"
    (let ((cider-eval-rich-content-destination nil))
      (expect (cider--display-rich-content "body" (list "image/png" (nrepl-dict)) nil)
              :to-be nil)))

  (it "dispatches to the REPL's content-type handlers for the repl destination"
    (let ((cider-eval-rich-content-destination 'repl)
          (handled nil))
      (cl-letf (((symbol-function 'cider-current-repl)
                 (lambda (&rest _) (current-buffer)))
                (cider-repl-content-type-handler-alist
                 (list (cons "image/png"
                             (lambda (_type _buffer body &rest _)
                               (setq handled body))))))
        (expect (cider--display-rich-content "IMG" (list "image/png" (nrepl-dict)) nil)
                :to-be-truthy)
        (expect handled :to-equal "IMG"))))

  (it "reports failure for the repl destination when no REPL is around"
    (let ((cider-eval-rich-content-destination 'repl))
      (cl-letf (((symbol-function 'cider-current-repl) (lambda (&rest _) nil)))
        (expect (cider--display-rich-content "IMG" (list "image/png" (nrepl-dict)) nil)
                :to-be nil))))

  (it "renders images inline via a result overlay"
    (let ((cider-eval-rich-content-destination 'inline)
          (overlaid nil))
      (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                ((symbol-function 'cider--eval-result-display) (lambda () 'both))
                ((symbol-function 'cider--make-result-overlay)
                 (lambda (string &rest _) (setq overlaid string)))
                ((symbol-function 'create-image)
                 (lambda (&rest _) '(image :type png)))
                ((symbol-function 'message) #'ignore))
        (expect (cider--display-rich-content "IMG" (list "image/png" (nrepl-dict)) 42)
                :to-be-truthy)
        (expect (get-text-property 0 'display overlaid) :to-equal '(image :type png)))))

  (it "declines inline rendering for external bodies"
    (let ((cider-eval-rich-content-destination 'inline))
      (expect (cider--display-rich-content
               ""
               (list "message/external-body"
                     (nrepl-dict "access-type" "URL" "URL" "file:/x"))
               42)
              :to-be nil))))

(describe "cider--rich-content-fallback-string for html"
  (it "renders text/html via shr"
    (cl-letf (((symbol-function 'cider--render-html-string)
               (lambda (html) (concat "rendered:" html))))
      (expect (cider--rich-content-fallback-string "<b>x</b>" (list "text/html" (nrepl-dict)))
              :to-equal "rendered:<b>x</b>"))))

(describe "cider-to-nrepl-filename-function"
  (it "translates file paths when running on cygwin systems"
    (assume (eq system-type 'cygwin) "not running on cygwin")
    (let ((windows-file-name "C:/foo/bar")
          (unix-file-name "/cygdrive/c/foo/bar"))
      (expect (funcall cider-from-nrepl-filename-function windows-file-name)
              :to-equal unix-file-name)
      (expect (funcall cider-to-nrepl-filename-function unix-file-name)
              :to-equal windows-file-name)))

  (it "leaves file paths alone on other systems"
    (assume (not (eq system-type 'cygwin)) "running on cygwin")
    (let ((unix-file-name "/cygdrive/c/foo/bar"))
      (expect (funcall cider-from-nrepl-filename-function unix-file-name)
              :to-equal unix-file-name)
      (expect (funcall cider-to-nrepl-filename-function unix-file-name)
              :to-equal unix-file-name)))
  (it "translates file paths from container/vm location to host location"
    (let* ((/docker/src (expand-file-name "/docker/src"))
           (/cygdrive/c/project/src (expand-file-name "/cygdrive/c/project/src"))
           (/docker/src/ns.clj (expand-file-name "/docker/src/ns.clj"))
           (/cygdrive/c/project/src/ns.clj (expand-file-name "/cygdrive/c/project/src/ns.clj"))
           (cider-path-translations `((,/docker/src . ,/cygdrive/c/project/src))))
      (expect (funcall cider-from-nrepl-filename-function /docker/src/ns.clj)
              :to-equal /cygdrive/c/project/src/ns.clj)
      (expect (funcall cider-to-nrepl-filename-function /cygdrive/c/project/src/ns.clj)
              :to-equal /docker/src/ns.clj))))

(describe "cider-load-all-project-ns"
  (it "raises a user error if cider is not connected"
    (spy-on 'cider-connected-p :and-return-value nil)
    (expect (cider-load-all-project-ns) :to-throw 'user-error))
  (it "raises a user error if the op is not supported"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (expect (cider-load-all-project-ns) :to-throw 'user-error))
  (it "names the project it is about to load"
    (spy-on 'cider-ensure-session)
    (spy-on 'y-or-n-p :and-return-value nil)
    (with-temp-buffer
      (setq-local nrepl-project-dir "/some/project/")
      (spy-on 'cider-current-repl :and-return-value (current-buffer))
      (cider-load-all-project-ns))
    (expect 'y-or-n-p :to-have-been-called-with
            "Load all the namespaces of the project in /some/project/? "))
  (it "still asks when there is no REPL to name the project of"
    (spy-on 'cider-ensure-session)
    (spy-on 'cider-current-repl :and-return-value nil)
    (spy-on 'y-or-n-p :and-return-value nil)
    (cider-load-all-project-ns)
    (expect 'y-or-n-p :to-have-been-called-with
            "Load all the namespaces of the project? ")))

(describe "cider-load-file"
  (it "works as expected in empty Clojure buffers"
    (spy-on 'cider-load-file-request :and-return-value nil)
    (let ((default-directory "/tmp/a-dir"))
      (with-repl-buffer "load-file-session" 'clj _b
        (with-temp-buffer
          (clojure-mode)
          (setq buffer-file-name (make-temp-name "tmp.clj"))
          (expect (let ((inhibit-message t)) (cider-load-buffer)) :not :to-throw))))))

(describe "cider--emit-orphaned-output"
  (it "emits stray stdout/stderr and reports that it handled the response"
    (spy-on 'cider-emit-interactive-eval-output)
    (spy-on 'cider-emit-interactive-eval-err-output)
    (expect (cider--emit-orphaned-output (nrepl-dict "id" "9" "out" "hi" "err" "oops"))
            :to-be-truthy)
    (expect 'cider-emit-interactive-eval-output :to-have-been-called-with "hi")
    (expect 'cider-emit-interactive-eval-err-output :to-have-been-called-with "oops"))
  (it "returns nil when the response carries no output"
    (expect (cider--emit-orphaned-output (nrepl-dict "id" "9")) :to-be nil)))

(describe "cider-eval-dwim"
  (before-each
    (spy-on 'cider-interactive-eval)
    (spy-on 'use-region-p :and-return-value nil))

  (cl-flet ((evaluated ()
              (let ((args (spy-calls-args-for 'cider-interactive-eval 0)))
                (string-trim-right
                 (apply #'buffer-substring-no-properties (nth 2 args))))))
    (it "evaluates the toplevel form point is in"
      (with-clojure-buffer "(defn a [] 1)\n\n(defn b []\n  (inc| 2))\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(defn b []\n  (inc 2))")))

    (it "evaluates the toplevel form that ends at point"
      (with-clojure-buffer "(defn a [] 1)|\n\n(defn b [] 2)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(defn a [] 1)")))

    (it "evaluates the toplevel form that starts at point"
      (with-clojure-buffer "(defn a [] 1)\n\n|(defn b [] 2)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(defn b [] 2)")))

    (it "evaluates the preceding form on an empty line between toplevel forms"
      (with-clojure-buffer "(defn a [] 1)\n|\n(defn b [] 2)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(defn a [] 1)")))

    (it "evaluates the preceding form between toplevel forms on a line"
      (with-clojure-buffer "(def x 1) | (def y 2)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(def x 1)")))

    (it "evaluates a toplevel symbol point is in"
      (with-clojure-buffer "(defn a [] 1)\n\nsome-|var\n\n(defn b [] 2)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "some-var")))

    (it "evaluates a toplevel symbol point is after"
      (with-clojure-buffer "(defn a [] 1)\n\nsome-var|\n\n(defn b [] 2)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "some-var")))

    (it "evaluates the preceding form in a comment line between toplevel forms"
      (with-clojure-buffer "(defn a [] 1)\n;; a |note\n(defn b [] 2)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(defn a [] 1)")))

    (it "evaluates the toplevel form in a comment line inside of it"
      (with-clojure-buffer "(defn a []\n  ;; a |note\n  1)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(defn a []\n  ;; a note\n  1)")))

    (it "evaluates the preceding form on an empty line of a comment form"
      (with-clojure-buffer "(comment\n  (foo 1)\n  |\n  (bar 2))\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(foo 1)")))

    (it "evaluates the last form of a comment form before its closing paren"
      (with-clojure-buffer "(comment\n  (foo 1)\n  (bar 2)\n  |)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(bar 2)")))

    (it "evaluates the last form of a comment form right after it"
      (with-clojure-buffer "(comment\n  (foo 1)\n  (bar 2))|\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(bar 2)")))

    (it "evaluates a toplevel map right after it"
      (with-clojure-buffer "(def a 1)\n\n{:a 1}|\n\n(def b 2)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "{:a 1}")))

    (it "evaluates a discarded form point is before"
      (with-clojure-buffer "(def a 1)\n\n|#_(def b 2)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(def b 2)")))

    (it "evaluates a toplevel string point is in"
      (with-clojure-buffer "(def a 1)\n\n\"some | string\"\n\n(def b 2)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "\"some  string\"")))

    (it "evaluates the next form in a comment ahead of every form"
      (with-clojure-buffer ";; a |note\n(def a 1)\n"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(def a 1)")))

    (it "evaluates the preceding form in a comment that ends the buffer"
      (with-clojure-buffer "(def a 1)\n;; a note|"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(def a 1)")))

    (it "evaluates the preceding form at the end of the buffer"
      (with-clojure-buffer "(def a 1)\n\n(def b 2)\n\n|"
        (cider-eval-dwim)
        (expect (evaluated) :to-equal "(def b 2)"))))

  (it "evaluates the region when there is one"
    (spy-on 'use-region-p :and-return-value t)
    (spy-on 'cider-eval-region)
    (with-clojure-buffer "(def a |1)"
      (set-mark (point-min))
      (cider-eval-dwim)
      (expect 'cider-eval-region :to-have-been-called-with (point-min) (point))))

  (it "debugs the toplevel form point is in"
    (spy-on 'cider-eval-defun-at-point)
    (with-clojure-buffer "(defn a [] |1)\n"
      (cider-eval-dwim '(4))
      (expect 'cider-eval-defun-at-point :to-have-been-called-with '(4))))

  (it "ignores the prefix argument outside of a toplevel form"
    (spy-on 'cider-eval-sexp-at-point)
    (with-clojure-buffer "(defn a [] 1)\n\nsome-var|\n\n(defn b [] 2)\n"
      (cider-eval-dwim '(4))
      (expect 'cider-eval-sexp-at-point :to-have-been-called-with))))

(describe "comment-form awareness across the defun family"
  ;; All defun-operating commands go through `cider-defun-at-point', which
  ;; treats the enclosed form as top level inside a `comment' block.
  (it "cider-eval-dwim evaluates the enclosed form"
    (spy-on 'cider-interactive-eval)
    (spy-on 'use-region-p :and-return-value nil)
    (with-clojure-buffer "(comment (+ 1| 2))"
      (cider-eval-dwim)
      (let ((bounds (nth 2 (spy-calls-args-for 'cider-interactive-eval 0))))
        (expect (apply #'buffer-substring-no-properties bounds)
                :to-equal "(+ 1 2)"))))

  (it "cider-pprint-eval-defun-at-point pretty-prints the enclosed form"
    (spy-on 'cider--pprint-eval-form)
    (with-clojure-buffer "(comment (+ 1| 2))"
      (cider-pprint-eval-defun-at-point)
      (let ((bounds (car (spy-calls-args-for 'cider--pprint-eval-form 0))))
        (expect (apply #'buffer-substring-no-properties bounds)
                :to-equal "(+ 1 2)"))))

  (it "cider-eval-defun-to-comment targets the enclosed form"
    (spy-on 'cider-interactive-eval)
    (with-clojure-buffer "(comment (+ 1| 2))"
      (cider-eval-defun-to-comment)
      (let ((bounds (nth 2 (spy-calls-args-for 'cider-interactive-eval 0))))
        (expect (apply #'buffer-substring-no-properties bounds)
                :to-equal "(+ 1 2)"))))

  (it "cider-eval-defun-up-to-point starts from the enclosed form"
    (spy-on 'cider-interactive-eval)
    (with-clojure-buffer "(comment\n  (+ 1 2)\n  (let [b \"str\"]\n    (-> b keyword|)))"
      (cider-eval-defun-up-to-point)
      (expect (car (spy-calls-args-for 'cider-interactive-eval 0))
              :to-equal "(let [b \"str\"]\n    (-> b keyword))"))
    (with-clojure-buffer "(defn xyz [b]\n  (-> b keyword|))"
      (cider-eval-defun-up-to-point)
      (expect (car (spy-calls-args-for 'cider-interactive-eval 1))
              :to-equal "(defn xyz [b]\n  (-> b keyword))")))

  (it "cider-eval-defun-up-to-point takes the enclosed form before point when point is in none"
    (spy-on 'cider-interactive-eval)
    (with-clojure-buffer "(comment\n  (+ 1 2) |\n  (* 3 4))"
      (cider-eval-defun-up-to-point)
      (expect (car (spy-calls-args-for 'cider-interactive-eval 0))
              :to-equal "(+ 1 2) "))
    (with-clojure-buffer "(comment\n  (+ 1 2)\n  |(* 3 4))"
      (cider-eval-defun-up-to-point)
      (expect (car (spy-calls-args-for 'cider-interactive-eval 1))
              :to-equal "(+ 1 2)\n  "))
    (with-clojure-buffer "(comment\n  ^:xyz (with-meta [1 |2] {}))"
      (cider-eval-defun-up-to-point)
      (expect (car (spy-calls-args-for 'cider-interactive-eval 2))
              :to-equal "^:xyz (with-meta [1 ])")))

  (it "cider-eval-defun-up-to-point takes the comment form when there is no enclosed form to take"
    (spy-on 'cider-interactive-eval)
    (with-clojure-buffer "(comment\n  (+ 1 2)\n  (* 3 4))|\n(def xyz 2)"
      (cider-eval-defun-up-to-point)
      (expect (car (spy-calls-args-for 'cider-interactive-eval 0))
              :to-equal "(comment\n  (+ 1 2)\n  (* 3 4))"))
    (with-clojure-buffer "(comment\n  |(+ 1 2)\n  (* 3 4))"
      (cider-eval-defun-up-to-point)
      (expect (car (spy-calls-args-for 'cider-interactive-eval 1))
              :to-equal "(comment\n  )"))
    (with-clojure-buffer "(comment|\n  (+ 1 2))"
      (cider-eval-defun-up-to-point)
      (expect (car (spy-calls-args-for 'cider-interactive-eval 2))
              :to-equal "(comment)"))))

(describe "cider-eval-defun-at-point"
  (it "targets the enclosed form inside a comment form, like cider-eval-dwim"
    (spy-on 'cider-interactive-eval)
    (with-clojure-buffer "(comment (+ 1| 2))"
      (cider-eval-defun-at-point)
      (let ((bounds (nth 2 (spy-calls-args-for 'cider-interactive-eval 0))))
        (expect (apply #'buffer-substring-no-properties bounds)
                :to-equal "(+ 1 2)")))))

(describe "cider-read-and-eval-defun-at-point"
  (it "starts the minibuffer with a call of the defun at point"
    (spy-on 'cider-read-from-minibuffer :and-return-value "(foo 1)")
    (spy-on 'cider-current-ns :and-return-value "user")
    (spy-on 'cider-interactive-eval)
    (spy-on 'cider--nrepl-pr-request-plist)
    (with-clojure-buffer "(defn foo [x]\n  |x)"
      (cider-read-and-eval-defun-at-point))
    (expect 'cider-read-from-minibuffer :to-have-been-called-with
            "Clojure Eval: " nil nil '("(foo)" . 5))))

(describe "cider--flash-region"
  (it "does nothing when the option is off"
    (let ((cider-flash-evaluated-region nil)
          (pulsed nil))
      (cl-letf (((symbol-function 'pulse-momentary-highlight-region)
                 (lambda (&rest args) (setq pulsed args))))
        (cider--flash-region 1 5))
      (expect pulsed :to-be nil)))

  (it "flashes with `cider-flash-face' when simply enabled"
    (let ((cider-flash-evaluated-region t)
          (pulsed nil))
      (cl-letf (((symbol-function 'pulse-momentary-highlight-region)
                 (lambda (&rest args) (setq pulsed args))))
        (cider--flash-region 1 5))
      (expect pulsed :to-equal '(1 5 cider-flash-face))))

  (it "honors a face given as the option's value"
    (let ((cider-flash-evaluated-region 'cider-error-overlay-face)
          (pulsed nil))
      (cl-letf (((symbol-function 'pulse-momentary-highlight-region)
                 (lambda (&rest args) (setq pulsed args))))
        (cider--flash-region 1 5))
      (expect pulsed :to-equal '(1 5 cider-error-overlay-face)))))

(describe "flashing the evaluated region"
  (it "happens for any command that evaluates a region of the buffer"
    (let ((cider-flash-evaluated-region t)
          (pulsed nil))
      (cl-letf (((symbol-function 'pulse-momentary-highlight-region)
                 (lambda (&rest args) (setq pulsed args)))
                ((symbol-function 'cider-ensure-session) #'ignore)
                ((symbol-function 'cider--ensure-repl-to-eval-in) #'ignore)
                ((symbol-function 'cider-map-repls) (lambda (&rest _) nil)))
        (with-clojure-buffer "(+ 1 2)|"
          (cider-interactive-eval nil nil (list 1 8))))
      (expect pulsed :to-equal '(1 8 cider-flash-face)))))

