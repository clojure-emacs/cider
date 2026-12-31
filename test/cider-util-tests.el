;;; cider-util-tests.el  -*- lexical-binding: t; -*-

;; Copyright © 2012-2026 Tim King, Bozhidar Batsov

;; Author: Tim King <kingtim@gmail.com>
;;         Bozhidar Batsov <bozhidar@batsov.dev>
;;         Artur Malabarba <bruce.connor.am@gmail.com>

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
(require 'cider-util)
(require 'cider-test-utils "test/utils/cider-test-utils")
(require 'package)

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

;;; cider-util tests

(describe "cider--version"
  :var (cider-version cider-codename)

  (it "returns correct version number when available"
    (setq cider-version "0.11.0"
          cider-codename "Victory")
    (expect (cider--version) :to-equal "0.11.0 (Victory)"))

  (it "handles snapshot versions"
    (setq cider-version "0.11.0-snapshot"
          cider-codename "Victory")
    ;; `package-get-version' is declared pure, so byte-compiled (packaged)
    ;; runs have the real package version baked in and the spy only takes
    ;; effect when running from source.  Assert the shape, not the value.
    (spy-on 'package-get-version :and-return-value "20160301.2217")
    (expect (cider--version) :to-match "\\`0\\.11\\.0-snapshot (package: .+)\\'")))

(defvar some-cider-hook)

(describe "cider--completion-table-with-category"
  (it "completes over the candidates and names their category"
    (let ((table (cider--completion-table-with-category '("alpha" "beta") 'buffer)))
      (expect (all-completions "a" table) :to-equal '("alpha"))
      (expect (try-completion "be" table) :to-equal "beta")
      (expect (test-completion "beta" table) :to-be-truthy)
      (expect (completion-metadata-get (completion-metadata "" table nil) 'category)
              :to-be 'buffer)))

  (it "takes symbols for candidates"
    (let ((table (cider--completion-table-with-category '(cider-connect-clj) 'command)))
      (expect (all-completions "cider-c" table) :to-equal '("cider-connect-clj")))))

(describe "cider-run-chained-hook"
  :var (some-cider-hook)

  (it "chains correctly"
    (setq some-cider-hook (list #'upcase (lambda (x) (substring x 2 5))))
    (expect (cider-run-chained-hook 'some-cider-hook "abcdefg")
            :to-equal "CDE"))

  (it "exits on first nil"
    (let (here)
      (setq some-cider-hook (list #'upcase (lambda (_x) nil) (lambda (_x) (setq here t))))
      (cider-run-chained-hook 'some-cider-hook "A")
      (expect here :to-be nil))))

(describe "cider-symbol-at-point"
  (it "doesn't move the cursor"
    (with-clojure-buffer "something else\n"
      (expect (cider-symbol-at-point) :not :to-be-truthy)
      (expect (cider-symbol-at-point 'lookback) :to-equal "else")
      (expect (point) :to-equal (point-max))))

  (describe "when there is a symbol at point"
    (it "returns the symbol"
      (with-clojure-buffer "some-symbol    "
        (expect (cider-symbol-at-point) :not :to-be-truthy)
        (expect (cider-symbol-at-point 'look-back) :to-equal "some-symbol"))))

  (describe "when the symbol at point is ."
    (it "returns the symbol"
      (with-clojure-buffer "."
        (expect (cider-symbol-at-point) :to-equal "."))))

  (describe "when the symbol at point is .."
    (it "returns the symbol"
      (with-clojure-buffer ".."
        (expect (cider-symbol-at-point) :to-equal ".."))))

  (describe "when the symbol at point has a trailing ."
    (it "returns the symbol without the ."
      (with-clojure-buffer "SomeRecord."
        (expect (cider-symbol-at-point) :to-equal "SomeRecord"))))

  (describe "when the symbol at point is quoted"
    (it "returns the symbol without the preceding '"
      (with-clojure-buffer "'foo'bar"
        (expect (cider-symbol-at-point) :to-equal "foo'bar"))))

  (describe "when the symbol at point is var-quoted"
    (it "returns the symbol without the preceding #'"
      (with-clojure-buffer "#'inc"
        (expect (cider-symbol-at-point) :to-equal "inc"))))

  (describe "when point is on a keyword"
    (it "returns the keyword along with beginning : character"
      (with-clojure-buffer ":abc"
        (expect (cider-symbol-at-point) :to-equal ":abc"))
      (with-clojure-buffer ":abc/foo"
        (expect (cider-symbol-at-point) :to-equal ":abc/foo")))

    (it "does not attempt to resolve auto-resolved keywords"
      (with-clojure-buffer "(ns foo.bar) ::abc"
        (expect (cider-symbol-at-point) :to-equal "::abc"))
      (with-clojure-buffer "(ns foo.bar (:require [clojure.string :as str])) ::str/abc"
        (expect (cider-symbol-at-point) :to-equal "::str/abc"))))

  (describe "when there's nothing at point"
    (it "returns nil"
      (spy-on 'thing-at-point :and-return-value nil)
      (expect (cider-symbol-at-point) :not :to-be-truthy)))

  (describe "when on an opening paren"
    (it "returns the following symbol"
      (with-clojure-buffer "(some function call)"
        (goto-char (point-min))
        (expect (cider-symbol-at-point 'look-back) :to-equal "some"))))

  (it "can identify symbols in a repl, ignoring the repl prompt"
    ;; ignores repl prompts
    (spy-on 'thing-at-point :and-return-value (propertize "user>" 'field 'cider-repl-prompt))
    (expect (cider-symbol-at-point) :not :to-be-truthy)
    (spy-on 'thing-at-point :and-return-value (propertize "boogie>" 'field 'cider-repl-prompt))
    (expect (cider-symbol-at-point) :not :to-be-truthy)

    ;; works for normal text in a repl buffer
    (spy-on 'thing-at-point :and-return-value "boogie>")
    (expect (cider-symbol-at-point) :to-equal "boogie>")))

(describe "cider-list-at-point"
  (describe "when the param 'bounds is not given"
    (it "returns the list at point"
      (with-clojure-buffer "(1 2 3|)"
        (expect (cider-list-at-point) :to-equal "(1 2 3)")))

    (it "handles leading @ reader macro properly"
      (with-clojure-buffer "@(1 2 3|)"
        (expect (cider-list-at-point) :to-equal "@(1 2 3)")))

    (it "handles leading ' reader macro properly"
      (with-clojure-buffer "'(1 2 3|)"
        (expect (cider-list-at-point) :to-equal "'(1 2 3)")))

    (it "handles vectors"
      (with-clojure-buffer "[1 2 3|]"
        (expect (cider-list-at-point) :to-equal "[1 2 3]")))

    (it "handles sets"
      (with-clojure-buffer "#{1 2 3|}"
        (expect (cider-list-at-point) :to-equal "#{1 2 3}")))

    (it "handles maps"
      (with-clojure-buffer "{1 2 3 4|}"
        (expect (cider-list-at-point) :to-equal "{1 2 3 4}"))))

  (describe "when the param 'bounds is given"
    (it "returns the bounds of starting and ending positions of the sexp"
      (with-clojure-buffer "(1 2 3|)"
        (delete-char -1)
        (insert "'")
        (expect (cider-list-at-point 'bounds) :to-equal '(1 8)))))

  (describe "across cursor positions"
    (it "returns the enclosing list from inside an atom"
      (with-clojure-buffer "(foo (b|ar 1) baz)"
        (expect (cider-list-at-point) :to-equal "(bar 1)")))

    (it "returns the enclosing list right after a nested closing paren"
      (with-clojure-buffer "(foo (bar 1)| baz)"
        (expect (cider-list-at-point) :to-equal "(foo (bar 1) baz)")))

    (it "returns nil right after a top-level form"
      (with-clojure-buffer "(foo 1)|"
        (expect (cider-list-at-point) :to-equal nil)))))

(describe "cider-sexp-at-point"
  (describe "when the param 'bounds is not given"
    (it "returns the sexp at point"
      (with-clojure-buffer "a\n\n,|(defn ...)\n\nb"
        (expect (cider-sexp-at-point) :to-equal "(defn ...)")
        (insert "@")
        (expect (cider-sexp-at-point) :to-equal "(defn ...)")
        (delete-char -1)
        (insert "'")
        (expect (cider-sexp-at-point) :to-equal "(defn ...)"))))

  (describe "when the param 'bounds is given"
    (it "returns the bounds of starting and ending positions of the sexp"
      (with-clojure-buffer "a\n\n,|(defn ...)\n\nb"
        (delete-char -1)
        (insert "'")
        (expect (cider-sexp-at-point 'bounds) :to-equal '(5 15)))))

  (describe "across cursor positions"
    (it "returns the form ahead when on its opening paren"
      (with-clojure-buffer "(foo |(bar 1) baz)"
        (expect (cider-sexp-at-point) :to-equal "(bar 1)")))

    (it "returns the atom at point when inside one"
      (with-clojure-buffer "(foo (b|ar 1) baz)"
        (expect (cider-sexp-at-point) :to-equal "bar")))

    (it "returns the preceding form right after its closing paren"
      (with-clojure-buffer "(foo (bar 1)| baz)"
        (expect (cider-sexp-at-point) :to-equal "(bar 1)")))

    (it "returns nil in an empty buffer"
      (with-clojure-buffer ""
        (expect (cider-sexp-at-point) :to-equal nil)))

    (it "returns the closed form when on a closing paren"
      (with-clojure-buffer "(foo (bar 1|) baz)"
        (expect (cider-sexp-at-point) :to-equal "(bar 1)")))

    (it "returns the closed form when on the closing delimiter of a map"
      (with-clojure-buffer "{:a 1|}"
        (expect (cider-sexp-at-point) :to-equal "{:a 1}")))

    (it "keeps leading metadata"
      (with-clojure-buffer "^:foo (bar)|"
        (expect (cider-sexp-at-point) :to-equal "^:foo (bar)")))

    (it "keeps leading metadata when on the closing paren"
      (with-clojure-buffer "^:foo (bar|)"
        (expect (cider-sexp-at-point) :to-equal "^:foo (bar)")))))

(describe "cider-last-sexp with comments"
  (it "skips a trailing comment on the same line"
    (with-clojure-buffer "(+ 1 2) ; hey|"
      (expect (cider-last-sexp) :to-equal "(+ 1 2)")))

  (it "skips a whole comment line"
    (with-clojure-buffer "(defn foo [])\n;; a comment|"
      (expect (cider-last-sexp) :to-equal "(defn foo [])")))

  (it "skips several comments in a row"
    (with-clojure-buffer "(+ 1 2) ;; c1\n;; c2|"
      (expect (cider-last-sexp) :to-equal "(+ 1 2)")))

  (it "is not fooled by a semicolon inside a string"
    (with-clojure-buffer "(str \";\")|"
      (expect (cider-last-sexp) :to-equal "(str \";\")")))

  (it "finds nothing when only comments precede point"
    (with-clojure-buffer ";; only a comment|"
      (expect (cider-last-sexp) :to-equal "")
      (expect (cider--last-sexp-bounds) :to-be nil)))

  (it "returns a form that was commented out when point is right after it"
    (with-clojure-buffer ":hello\n\n;; (+ 10 20)|"
      (expect (cider-last-sexp) :to-equal "(+ 10 20)")
      (expect (cider-last-sexp 'bounds) :to-equal '(12 21))))

  (it "returns a commented-out form after code on the same line"
    (with-clojure-buffer "(+ 1 2) ; (inc 41)|"
      (expect (cider-last-sexp) :to-equal "(inc 41)")))

  (it "returns the last of the forms in a comment"
    (with-clojure-buffer ";; (foo) [1 2] |"
      (expect (cider-last-sexp) :to-equal "[1 2]")))

  (it "returns a commented-out string, set and quoted list"
    (with-clojure-buffer ";; \"a b\"|"
      (expect (cider-last-sexp) :to-equal "\"a b\""))
    (with-clojure-buffer ";; #{1 2}|"
      (expect (cider-last-sexp) :to-equal "#{1 2}"))
    (with-clojure-buffer ";; '(1 2)|"
      (expect (cider-last-sexp) :to-equal "'(1 2)")))

  (it "skips a comment that ends in a delimiter nothing in it opens"
    (with-clojure-buffer "(+ 1 2)\n;; see above)|"
      (expect (cider-last-sexp) :to-equal "(+ 1 2)"))
    (with-clojure-buffer "(+ 1 2)\n;; a smiley :)|"
      (expect (cider-last-sexp) :to-equal "(+ 1 2)")))

  (it "doesn't take the prose of a comment for a form"
    (with-clojure-buffer "(+ 1 2)\n;; (inc 1) gives two|"
      (expect (cider-last-sexp) :to-equal "(+ 1 2)")))

  (it "still reads a comment form as the code it is"
    ;; (comment ...) is a list, not a line comment
    (with-clojure-buffer "(comment (+ 1 2))|"
      (expect (cider-last-sexp) :to-equal "(comment (+ 1 2))"))))

(describe "cider--goto-end-of-thing-at-point"
  (it "moves to the end of the sexp around point"
    (with-clojure-buffer "(when x (fo|o bar))"
      (cider--goto-end-of-thing-at-point 'sexp)
      (expect (buffer-substring-no-properties (point-min) (point)) :to-equal "(when x (foo")))

  (it "moves to the end of the list around point"
    (with-clojure-buffer "(when x (fo|o bar))"
      (cider--goto-end-of-thing-at-point 'list)
      (expect (buffer-substring-no-properties (point-min) (point)) :to-equal "(when x (foo bar)")))

  (it "falls back to the preceding form in the whitespace between forms"
    (with-clojure-buffer "(+ 1 2) |"
      (cider--goto-end-of-thing-at-point 'sexp)
      (expect (buffer-substring-no-properties (point-min) (point)) :to-equal "(+ 1 2)"))
    (with-clojure-buffer "(foo bar)\n\n|"
      (cider--goto-end-of-thing-at-point 'sexp)
      (expect (buffer-substring-no-properties (point-min) (point)) :to-equal "(foo bar)")))

  (it "signals a user-error when there is nothing to fall back to either"
    (with-clojure-buffer "|"
      (expect (cider--goto-end-of-thing-at-point 'sexp) :to-throw 'user-error))))

(describe "cider--goto-end-of-call-at-point"
  (it "widens a bare symbol to the call that encloses it"
    (with-clojure-buffer "(when x (fo|o bar))"
      (cider--goto-end-of-call-at-point)
      (expect (buffer-substring-no-properties (point-min) (point)) :to-equal "(when x (foo bar)")))

  (it "takes the form point opens, not its parent"
    (with-clojure-buffer "(when x |(foo bar))"
      (cider--goto-end-of-call-at-point)
      (expect (buffer-substring-no-properties (point-min) (point)) :to-equal "(when x (foo bar)")))

  (it "takes the form point closes"
    (with-clojure-buffer "(when x (foo bar)|)"
      (cider--goto-end-of-call-at-point)
      (expect (buffer-substring-no-properties (point-min) (point)) :to-equal "(when x (foo bar))")))

  (it "falls back to the preceding form in the whitespace between forms"
    (with-clojure-buffer "(foo bar) |"
      (cider--goto-end-of-call-at-point)
      (expect (buffer-substring-no-properties (point-min) (point)) :to-equal "(foo bar)")))

  (it "signals a user-error when there is nothing to fall back to either"
    (with-clojure-buffer "|"
      (expect (cider--goto-end-of-call-at-point) :to-throw 'user-error))))

(describe "cider--last-sexp-bounds"
  (it "returns the bounds of the sexp before point"
    (with-clojure-buffer "a\n\n(defn ...)|\n\nb"
      (expect (cider--last-sexp-bounds) :to-equal '(4 . 14))))

  (it "targets the nested form when point is right after it"
    (with-clojure-buffer "(when x (foo)|)"
      (pcase-let ((`(,beg . ,end) (cider--last-sexp-bounds)))
        (expect (buffer-substring-no-properties beg end) :to-equal "(foo)"))))

  (it "targets the whole form from the end of it"
    (with-clojure-buffer "(when x (foo))|"
      (pcase-let ((`(,beg . ,end) (cider--last-sexp-bounds)))
        (expect (buffer-substring-no-properties beg end) :to-equal "(when x (foo))"))))

  (it "agrees with `cider-last-sexp' where both have an answer"
    (with-clojure-buffer "(foo (bar 1) baz)|"
      (expect (cider--last-sexp-bounds)
              :to-equal (apply #'cons (cider-last-sexp 'bounds)))))

  (it "returns the following form at the start of a buffer"
    ;; backward sexp motion no-ops at point-min, so the forward motion
    ;; lands on the next form instead.  Long-standing `cider-last-sexp'
    ;; behavior; pinned here because callers rely on it
    (with-clojure-buffer "|(foo)"
      (expect (cider--last-sexp-bounds) :to-equal '(1 . 6))))

  (it "answers nil rather than signalling when there is no sexp at all"
    (with-clojure-buffer "|"
      (expect (cider--last-sexp-bounds) :to-be nil))
    ;; unbalanced code with nothing complete before point
    (with-clojure-buffer "(foo (bar"
      (goto-char (point-min))
      (expect (cider--last-sexp-bounds) :to-be nil))))

(describe "cider-last-sexp"
  (describe "when the param 'bounds is not given"
    (it "returns the last sexp"
      (with-clojure-buffer "a\n\n(defn ...)|\n\nb"
        (expect (cider-last-sexp) :to-equal "(defn ...)")))
    (it "returns the last sexp event when there are whitespaces"
      (with-clojure-buffer "a\n\n(defn ...) ,\n|\nb"
        (expect (cider-last-sexp) :to-equal "(defn ...)"))))

  (describe "when the param 'bounds is given"
    (it "returns the bounds of last sexp"
      (with-clojure-buffer "a\n\n(defn ...)|\n\nb"
        (expect (cider-last-sexp 'bounds) :to-equal '(4 14))))
    (it "returns the bounds of last sexp event when there are whitespaces"
      (with-clojure-buffer "a\n\n(defn ...) ,\n|\nb"
        (expect (cider-last-sexp 'bounds) :to-equal '(4 14)))))

  (describe "across cursor positions"
    (it "keeps leading metadata, unlike `cider-sexp-at-point'"
      (with-clojure-buffer "^:foo (bar)|"
        (expect (cider-last-sexp) :to-equal "^:foo (bar)")))

    (it "keeps a leading quote"
      (with-clojure-buffer "'(1 2 3)|"
        (expect (cider-last-sexp) :to-equal "'(1 2 3)")))

    (it "returns the following form at the beginning of the buffer"
      ;; backward motion no-ops at (point-min), so the \"preceding\" sexp
      ;; is the one ahead -- forgiving, and relied upon by callers
      (with-clojure-buffer "|(foo 1)"
        (expect (cider-last-sexp) :to-equal "(foo 1)")))))

(describe "cider-defun-at-point"
  (describe "when the param 'bounds is not given"
    (it "returns the defun at point"
      (with-clojure-buffer "a\n\n(defn ...)|\n\nb"
        (expect (cider-defun-at-point) :to-equal "(defn ...)\n")
        (forward-sexp -1)
        (expect (cider-defun-at-point) :to-equal "(defn ...)\n"))))

  (describe "when the param 'bounds is given"
    (it "returns the bounds of starting and ending positions of the defun"
      (with-clojure-buffer "a\n\n(defn ...)|\n\nb"
        (expect (cider-defun-at-point 'bounds) :to-equal '(4 15)))))

  (describe "within a repl"
    (it "also works"
      (with-temp-buffer
        (insert "user> (.| \"\")")
        (goto-char (point-min))
        (with-clojure-buffer--go-to-point)
        (delay-mode-hooks ;; we just want to mark the mode as cider-nrepl, without running other code.
          (cider-repl-mode))
        (expect (cider-defun-at-point) :to-equal "(. \"\")"))))

  (describe "inside a comment form"
    (it "treats the enclosed form as the top level one"
      (with-clojure-buffer "(comment (+ 1| 2))"
        (expect (cider-defun-at-point) :to-equal "(+ 1 2)")))
    (it "does so regardless of the user's clojure-toplevel-inside-comment-form"
      ;; the primitive binds the variable itself, so the whole command
      ;; family behaves the same in rich-comment blocks
      (with-clojure-buffer "(comment (+ 1| 2))"
        (let ((clojure-toplevel-inside-comment-form nil))
          (expect (cider-defun-at-point) :to-equal "(+ 1 2)"))))))

(describe "cider-repl-prompt-function"
  (it "returns repl prompts"
    (expect (cider-repl-prompt-default "some.pretty.long.namespace.name")
            :to-equal "some.pretty.long.namespace.name> ")
    (expect (cider-repl-prompt-lastname "some.pretty.long.namespace.name")
            :to-equal "name> ")
    (expect (cider-repl-prompt-abbreviated "some.pretty.long.namespace.name")
            :to-equal "s.p.l.n.name> ")))

(describe "cider--url-to-file"
  (it "returns a url for a given file name"
    (expect (cider--url-to-file "file:/space%20test")
            :to-equal "/space test")
    (expect (cider--url-to-file "file:/C:/space%20test")
            :to-equal "C:/space test")))

(describe "cider-namespace-qualified-p"
  (it "returns true if given sym is namespace-qualified"
    (expect (cider-namespace-qualified-p "a/a") :to-be-truthy)
    (expect (cider-namespace-qualified-p "a.a/a") :to-be-truthy)
    (expect (cider-namespace-qualified-p "a-a/a") :to-be-truthy)
    (expect (cider-namespace-qualified-p "a.a-a/a-a") :to-be-truthy)
    (expect (cider-namespace-qualified-p "/") :not :to-be-truthy)
    (expect (cider-namespace-qualified-p "/a") :not :to-be-truthy)))

(describe "cider--deep-vector-to-list"
  (it "converts nested vectors to lists"
    (expect (cider--deep-vector-to-list '[1 2 3]) :to-equal '(1 2 3))
    (expect (cider--deep-vector-to-list '(1 2 3)) :to-equal '(1 2 3))
    (expect (cider--deep-vector-to-list '[[1] [2] [[3]]]) :to-equal '((1) (2) ((3))))
    (expect (cider--deep-vector-to-list '(1 [2] [([3])])) :to-equal '(1 (2) (((3)))))
    (expect (cider--deep-vector-to-list 'bug) :to-equal 'bug)
    (expect (cider--deep-vector-to-list '[bug]) :to-equal '(bug))
    (expect (cider--deep-vector-to-list '(bug)) :to-equal '(bug))))

(describe "cider--modern-indent-spec-p"
  (it "recognizes modern specs"
    (expect (cider--modern-indent-spec-p '((:block 1))) :to-be-truthy)
    (expect (cider--modern-indent-spec-p '((:inner 0))) :to-be-truthy)
    (expect (cider--modern-indent-spec-p '((:block 1) (:inner 2 0))) :to-be-truthy))

  (it "rejects legacy and non-spec values"
    (expect (cider--modern-indent-spec-p 1) :not :to-be-truthy)
    (expect (cider--modern-indent-spec-p :defn) :not :to-be-truthy)
    (expect (cider--modern-indent-spec-p '(1 (:defn))) :not :to-be-truthy)))

(describe "cider--indent-spec-to-legacy"
  (it "converts simple modern specs"
    (expect (cider--indent-spec-to-legacy '((:block 0))) :to-equal 0)
    (expect (cider--indent-spec-to-legacy '((:block 1))) :to-equal 1)
    (expect (cider--indent-spec-to-legacy '((:inner 0))) :to-equal :defn))

  (it "converts complex multi-rule specs"
    (expect (cider--indent-spec-to-legacy '((:block 1) (:inner 2 0)))
            :to-equal '(1 ((:defn)) nil))
    (expect (cider--indent-spec-to-legacy '((:block 2) (:inner 1)))
            :to-equal '(2 (:defn)))
    (expect (cider--indent-spec-to-legacy '((:block 1) (:inner 1)))
            :to-equal '(1 (:defn)))
    (expect (cider--indent-spec-to-legacy '((:inner 0) (:inner 1)))
            :to-equal '(:defn (:defn))))

  (it "leaves the spec of the form itself empty without a :block or (:inner 0) rule"
    (expect (cider--indent-spec-to-legacy '((:inner 1 0)))
            :to-equal '(nil (:defn) nil))
    (expect (cider--indent-spec-to-legacy '((:inner 2)))
            :to-equal '(nil ((:defn)))))

  (it "ignores rules with negative numbers"
    (expect (cider--indent-spec-to-legacy '((:block 1) (:inner 1 -1)))
            :to-equal 1)
    (expect (cider--indent-spec-to-legacy '((:block 1) (:inner -1)))
            :to-equal 1)
    (expect (cider--indent-spec-to-legacy '((:block -1)))
            :to-equal nil))

  (it "drops an (:inner 0) rule next to a :block rule, as it does nothing there"
    (expect (cider--indent-spec-to-legacy '((:block 1) (:inner 0)))
            :to-equal 1))

  (it "returns legacy specs unchanged"
    (expect (cider--indent-spec-to-legacy 1) :to-equal 1)
    (expect (cider--indent-spec-to-legacy :defn) :to-equal :defn)
    (expect (cider--indent-spec-to-legacy '(1 (:defn))) :to-equal '(1 (:defn)))))

(describe "cider-in-string-p"
  (it "returns non-nil when point is inside a string"
    (with-clojure-buffer "(def x \"hell|o\")"
      (expect (cider-in-string-p) :to-be-truthy)))

  (it "returns nil when point is outside a string"
    (with-clojure-buffer "(def| x \"hello\")"
      (expect (cider-in-string-p) :not :to-be-truthy))))

(describe "cider-in-comment-p"
  (it "returns non-nil when point is inside a comment"
    (with-clojure-buffer ";; hell|o\n(def x 1)"
      (expect (cider-in-comment-p) :to-be-truthy)))

  (it "returns nil when point is outside a comment"
    (with-clojure-buffer ";; hello\n(def| x 1)"
      (expect (cider-in-comment-p) :not :to-be-truthy))))

(describe "cider--tooling-file-p"
  (it "returns non-nil for form-init files"
    (expect (cider--tooling-file-p "form-init12345.clj") :to-be-truthy)
    (expect (cider--tooling-file-p "/tmp/form-init67890.clj") :to-be-truthy))

  (it "returns nil for normal source files"
    (expect (cider--tooling-file-p "core.clj") :not :to-be-truthy)
    (expect (cider--tooling-file-p "/src/myapp/core.clj") :not :to-be-truthy)))

(describe "cider--project-name"
  (it "extracts the project name from a directory path"
    (expect (cider--project-name "/home/user/projects/my-app/") :to-equal "my-app")
    (expect (cider--project-name "/home/user/projects/my-app") :to-equal "my-app"))

  (it "returns nil for nil input"
    (expect (cider--project-name nil) :to-be nil)))

(describe "cider-propertize"
  (it "applies the correct face for each kind"
    (expect (get-text-property 0 'face (cider-propertize "x" 'fn))
            :to-equal 'font-lock-function-name-face)
    (expect (get-text-property 0 'face (cider-propertize "x" 'var))
            :to-equal 'font-lock-variable-name-face)
    (expect (get-text-property 0 'face (cider-propertize "x" 'ns))
            :to-equal 'font-lock-type-face)
    (expect (get-text-property 0 'face (cider-propertize "x" 'macro))
            :to-equal 'font-lock-keyword-face)
    (expect (get-text-property 0 'face (cider-propertize "x" 'special-form))
            :to-equal 'font-lock-keyword-face))

  (it "uses a literal face name as-is"
    (expect (get-text-property 0 'face (cider-propertize "x" 'font-lock-warning-face))
            :to-equal 'font-lock-warning-face)))

(describe "cider-version-sans-patch"
  :var (cider-version)
  (it "returns the version sans the patch"
    (setq cider-version "0.11.0")
    (expect (cider-version-sans-patch) :to-equal "0.11"))

  (it "handles snapshot versions"
    (setq cider-version "0.11.0-snapshot")
    (expect (cider-version-sans-patch) :to-equal "0.11")))

(describe "cider-manual-url"
  :var (cider-version)
  (it "returns the manual correct url for stable cider versions"
    (setq cider-version "0.11.0")
    (expect (cider-manual-url) :to-equal "https://docs.cider.mx/cider/0.11/"))

  (it "returns the manual correct url for snapshot cider versions"
    (setq cider-version "0.11.0-snapshot")
    (expect (cider-manual-url) :to-equal "https://docs.cider.mx/cider/")))

(describe "cider-refcard-url"
  :var (cider-version)
  (it "returns the refcard correct url for stable cider versions"
    (setq cider-version "0.24.0")
    (expect (cider-refcard-url) :to-equal "https://github.com/clojure-emacs/cider/raw/v0.24.0/refcard/cider-refcard.pdf"))

  (it "returns the refcard correct url for snapshot cider versions"
    (setq cider-version "0.24.0-snapshot")
    (expect (cider-refcard-url) :to-equal "https://github.com/clojure-emacs/cider/raw/master/refcard/cider-refcard.pdf")))

(describe "cider-second-sexp-in-list"
  (it "returns the second sexp in the list"
    (with-clojure-buffer "(test-function arg1 arg2 arg|3)"
      (expect (with-no-warnings (cider-second-sexp-in-list)) :to-equal "arg1"))))

(describe "cider-ansi-color-string-detect"
  (it "detect ansi color successfully"
    (expect (cider-ansi-color-string-p "[31man-ansi-str[0m")
            :to-be-truthy)
    (expect (cider-ansi-color-string-p "[34m[[0m[31man-ansi-str[0m[34m][0m")
            :to-be-truthy)
    (expect (cider-ansi-color-string-p "[an-ansi-str]")
            :not :to-be-truthy)
    (expect (cider-ansi-color-string-p "'an-ansi-str")
            :not :to-be-truthy)))

(describe "cider-add-face"
  :var (str)

  (before-each
    (setq str "aaa bbb\n cccc\n dddd"))

  (describe "works in strings"
    (it "fontifies with correct face"
      (cider-add-face "c+" 'font-lock-comment-face nil nil str)
      (expect (get-pos-property 1 'face str)
              :to-be nil)
      (expect (get-pos-property 10 'face str)
              :to-be 'font-lock-comment-face))
    (it "fontifies foreground with correct face"
      (cider-add-face "b+" 'font-lock-comment-face t nil str)
      (expect (get-pos-property 5 'face str)
              :to-equal `((foreground-color . ,(face-attribute 'font-lock-comment-face
                                                               :foreground nil t)))))
    (it "fontifies sub-expression correctly"
      (cider-add-face "\\(a\\)aa" 'font-lock-comment-face nil 1 str)
      (expect (get-pos-property 0 'face str)
              :to-be 'font-lock-comment-face)
      (expect (get-pos-property 1 'face str)
              :to-be nil)))

  (describe "works in buffers"
    (it "fontifies with correct face"
      (with-clojure-buffer "|aaa bbb\n cccc\n ddddd"
                           (cider-add-face "c+" 'font-lock-comment-face)
                           (expect (get-pos-property 11 'face)
                                   :to-be 'font-lock-comment-face)))))

(describe "cider--find-symbol-xref"
  (it "identifies all types of xref syntax"
    (with-temp-buffer
      (insert "(defn temp-fn []
  \"This is a docstring with `cross` [[references]] to clojure.core/map,
and some other vars (like clojure.core/filter).
  [])")
      (goto-char (point-min))
      (expect (cider--find-symbol-xref) :to-equal "cross")
      (expect (cider--find-symbol-xref) :to-equal "references")
      (expect (cider--find-symbol-xref) :to-equal "clojure.core/map")
      (expect (cider--find-symbol-xref) :to-equal "clojure.core/filter")
      (expect (cider--find-symbol-xref) :to-be nil))))

(describe "major-mode-predicates"
  (it "matches clojure-mode"
    (with-temp-buffer
      (clojure-mode)
      (expect (cider-clojure-major-mode-p) :to-be-truthy)
      (expect (cider-clojurescript-major-mode-p) :not :to-be-truthy)
      (expect (cider-clojurec-major-mode-p) :not :to-be-truthy)))
  (it "matches clojurescript-mode"
    (with-temp-buffer
      (clojurescript-mode)
      (expect (cider-clojure-major-mode-p) :to-be-truthy)
      (expect (cider-clojurescript-major-mode-p) :to-be-truthy)
      (expect (cider-clojurec-major-mode-p) :not :to-be-truthy)))
  (it "matches clojurec-mode"
    (with-temp-buffer
      (clojurec-mode)
      (expect (cider-clojure-major-mode-p) :to-be-truthy)
      (expect (cider-clojurescript-major-mode-p) :not :to-be-truthy)
      (expect (cider-clojurec-major-mode-p) :to-be-truthy))))

(describe "cider-plist-get"
  (it "retrieves values using equal comparison"
    (let ((plist '("name" "foo" "ns" "bar")))
      (expect (cider-plist-get plist "name") :to-equal "foo")
      (expect (cider-plist-get plist "ns") :to-equal "bar")))

  (it "returns nil for missing keys"
    (let ((plist '("name" "foo")))
      (expect (cider-plist-get plist "missing") :to-be nil)))

  (it "works with an empty plist"
    (expect (cider-plist-get nil "key") :to-be nil)))

(describe "cider-plist-put"
  (it "sets a value using equal comparison"
    (let ((plist '("name" "foo" "ns" "bar")))
      (expect (cider-plist-get (cider-plist-put plist "name" "baz") "name")
              :to-equal "baz")))

  (it "adds a new key-value pair"
    (let ((plist '("name" "foo")))
      (expect (cider-plist-get (cider-plist-put plist "ns" "bar") "ns")
              :to-equal "bar"))))

(describe "cider-intern-keys"
  (it "converts string keys to symbols"
    (expect (cider-intern-keys '("foo" 1 "bar" 2))
            :to-equal '(foo 1 bar 2)))

  (it "leaves symbol keys unchanged"
    (expect (cider-intern-keys '(foo 1 bar 2))
            :to-equal '(foo 1 bar 2)))

  (it "returns nil for nil input"
    (expect (cider-intern-keys nil) :to-be nil)))

(describe "cider-maybe-intern"
  (it "interns a string"
    (expect (cider-maybe-intern "foo") :to-equal 'foo))

  (it "returns a symbol as-is"
    (expect (cider-maybe-intern 'foo) :to-equal 'foo)))

(describe "cider-project-dir"
  (let (root)
    (before-each
      (setq root (file-name-as-directory (make-temp-file "cider-proj-" t))))
    (after-each
      (delete-directory root t))

    (it "returns the deepest cider-build-tool-files match"
      ;; root/.git, root/clj/deps.edn, point in root/clj/src/
      (make-directory (expand-file-name ".git" root))
      (let ((clj (expand-file-name "clj/" root)))
        (make-directory (expand-file-name "src" clj) t)
        (write-region "" nil (expand-file-name "deps.edn" clj))
        ;; Even if project-current would return the outer .git root (as
        ;; projectile or a custom project-find-function might), the
        ;; build-tool file walk must take priority.
        (spy-on 'project-current :and-return-value `(vc Git ,root))
        (expect (cider-project-dir (expand-file-name "src/" clj))
                :to-equal clj)))

    (it "picks the deepest match when multiple build-tool files exist up the tree"
      ;; root/deps.edn AND root/sub/deps.edn -- the deeper one wins.
      (write-region "" nil (expand-file-name "deps.edn" root))
      (let ((sub (expand-file-name "sub/" root)))
        (make-directory sub)
        (write-region "" nil (expand-file-name "deps.edn" sub))
        (expect (cider-project-dir sub) :to-equal sub)))

    (it "falls back to project-current when no build-tool file is found"
      ;; Mock at the public API boundary.  The internal shape of a project
      ;; object, and how `project-root' extracts the root from it, differs
      ;; across Emacs versions (on Emacs 28 a vc project is `(vc . root)',
      ;; on 29+ it is `(vc Backend root)'), so hard-coding one shape breaks
      ;; the other.
      (spy-on 'project-current :and-return-value 'fake-project)
      (spy-on 'project-root :and-return-value root)
      (expect (cider-project-dir root) :to-equal root))

    (it "returns nil when there is neither a build-tool file nor a project"
      (spy-on 'project-current :and-return-value nil)
      (expect (cider-project-dir root) :to-be nil))))

(describe "cider--define-deprecated-key"
  (it "binds the key to a command and registers the deprecation"
    (let ((map (make-sparse-keymap))
          (cider--deprecated-keybindings nil))
      (cider--define-deprecated-key map "C-c X" #'ignore "C-c C-x y" "2.0")
      (expect (commandp (lookup-key map (kbd "C-c X"))) :to-be-truthy)
      (let ((entry (car cider--deprecated-keybindings)))
        (expect (plist-get entry :replacement) :to-equal "C-c C-x y")
        (expect (plist-get entry :since) :to-equal "2.0"))))

  (it "runs the underlying command when invoked"
    (let ((map (make-sparse-keymap))
          (cider--deprecated-keybindings nil)
          (cider-warn-on-deprecated-keybindings nil))
      (spy-on 'cider-jack-in-clj)
      (cider--define-deprecated-key map "C-c X" #'cider-jack-in-clj "C-c C-x j j")
      (call-interactively (lookup-key map (kbd "C-c X")))
      (expect 'cider-jack-in-clj :to-have-been-called)))

  (it "warns at most once per session, and not when disabled"
    (let ((map (make-sparse-keymap))
          (cider--deprecated-keybindings nil)
          (cider--deprecated-keys-warned (make-hash-table :test #'equal)))
      (cider--define-deprecated-key map "C-c X" #'ignore "C-c C-x y")
      (let ((cmd (lookup-key map (kbd "C-c X"))))
        (spy-on 'message)
        (let ((cider-warn-on-deprecated-keybindings t))
          (call-interactively cmd)
          (call-interactively cmd))
        (expect 'message :to-have-been-called-times 1)
        (let ((cider-warn-on-deprecated-keybindings nil)
              (cider--deprecated-keys-warned (make-hash-table :test #'equal)))
          (call-interactively cmd))
        (expect 'message :to-have-been-called-times 1)))) ; still 1, the disabled call was silent

  (it "passes the prefix argument through to the underlying command"
    (let* ((map (make-sparse-keymap))
           (cider--deprecated-keybindings nil)
           (cider-warn-on-deprecated-keybindings nil)
           (seen 'unset)
           (cmd (lambda () (interactive) (setq seen current-prefix-arg))))
      (cider--define-deprecated-key map "C-c X" cmd "C-c C-x y")
      (let ((current-prefix-arg '(4)))
        (call-interactively (lookup-key map (kbd "C-c X"))))
      (expect seen :to-equal '(4))))

  (it "deduplicates the registry on re-definition of the same key"
    (let ((map (make-sparse-keymap))
          (cider--deprecated-keybindings nil))
      (cider--define-deprecated-key map "C-c X" #'ignore "old")
      (cider--define-deprecated-key map "C-c X" #'ignore "new")
      (expect (length cider--deprecated-keybindings) :to-equal 1)
      (expect (plist-get (car cider--deprecated-keybindings) :replacement) :to-equal "new"))))

(describe "cider--render-html-string"
  (it "renders html to plain text when libxml is available"
    (assume (and (fboundp 'libxml-available-p) (libxml-available-p))
            "libxml support not available")
    (expect (substring-no-properties (cider--render-html-string "<p><b>hello</b></p>"))
            :to-equal "hello"))

  (it "returns the raw html without libxml support"
    (assume (not (and (fboundp 'libxml-available-p) (libxml-available-p)))
            "libxml support is available")
    (expect (cider--render-html-string "<b>x</b>") :to-equal "<b>x</b>"))

  (it "blocks remote images (no network) but still renders inline data: images"
    (assume (and (fboundp 'libxml-available-p) (libxml-available-p))
            "libxml support not available")
    (require 'shr)
    (let (blocked)
      ;; Capture the `shr-blocked-images' binding in effect during rendering.
      (spy-on 'shr-insert-document :and-call-fake
              (lambda (_dom) (setq blocked shr-blocked-images)))
      (cider--render-html-string "<p>hi</p>")
      (expect blocked :to-be-truthy)
      ;; remote images match (blocked); a `data:' URI does not (still renders).
      (expect (string-match-p blocked "http://example.com/pixel.png") :to-be-truthy)
      (expect (string-match-p blocked "https://example.com/x.png") :to-be-truthy)
      (expect (string-match-p blocked "data:image/png;base64,AAAA") :to-be nil))))

(describe "cider--preferred-clojure-mode"
  (it "always uses clojure-mode when configured to"
    (let ((cider-preferred-clojure-mode 'clojure-mode))
      (spy-on 'cider--clojure-ts-mode-available-p :and-return-value t)
      (spy-on 'cider--clojure-ts-mode-preferred-p :and-return-value t)
      (expect (cider--preferred-clojure-mode) :to-equal 'clojure-mode)))
  (it "uses clojure-ts-mode when configured to and it is available"
    (let ((cider-preferred-clojure-mode 'clojure-ts-mode))
      (spy-on 'cider--clojure-ts-mode-available-p :and-return-value t)
      (expect (cider--preferred-clojure-mode) :to-equal 'clojure-ts-mode)))
  (it "falls back to clojure-mode when clojure-ts-mode is unavailable"
    (let ((cider-preferred-clojure-mode 'clojure-ts-mode))
      (spy-on 'cider--clojure-ts-mode-available-p :and-return-value nil)
      (expect (cider--preferred-clojure-mode) :to-equal 'clojure-mode)))
  (describe "auto"
    (it "uses clojure-ts-mode when available and preferred"
      (let ((cider-preferred-clojure-mode 'auto))
        (spy-on 'cider--clojure-ts-mode-available-p :and-return-value t)
        (spy-on 'cider--clojure-ts-mode-preferred-p :and-return-value t)
        (expect (cider--preferred-clojure-mode) :to-equal 'clojure-ts-mode)))
    (it "uses clojure-mode when clojure-ts-mode is not the preferred mode"
      (let ((cider-preferred-clojure-mode 'auto))
        (spy-on 'cider--clojure-ts-mode-available-p :and-return-value t)
        (spy-on 'cider--clojure-ts-mode-preferred-p :and-return-value nil)
        (expect (cider--preferred-clojure-mode) :to-equal 'clojure-mode)))))
