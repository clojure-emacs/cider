;;; cider-source-lint-tests.el --- Lint: idioms the sources stay away from  -*- lexical-binding: t; -*-

;; Copyright © 2026 Bozhidar Batsov and CIDER contributors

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

;;; Commentary:

;; A source lint, not a behavior test.  It looks through lisp/ for code
;; that's correct but harder to read than it has to be, where Emacs has a
;; named alternative.

;;; Code:

(require 'buttercup)

(defconst cider-source-lint-tests--lisp-dir
  (expand-file-name "../lisp" (file-name-directory
                               (or load-file-name buffer-file-name default-directory)))
  "The project's `lisp' directory, located relative to this file.")

(defconst cider-source-lint-tests--positional-ppss-regexp
  (rx "(" (or (seq "nth" (+ space) (+ digit)) "car" "cadr" "elt") (+ space)
      (or
       ;; the state taken straight from the call that computes it
       (seq "(" (? "save-excursion" (+ space) "(")
            (or "syntax-ppss" "parse-partial-sexp") symbol-end)
       ;; or from a variable named the way such a state usually is
       (seq (or "ppss" "state") (any " )\n"))))
  "Matches a field of a parse state fetched by its position.")

(defun cider-source-lint-tests--matches (regexp)
  "Return a \"FILE:LINE: TEXT\" string for each match of REGEXP in lisp/."
  (let (found)
    (dolist (file (directory-files cider-source-lint-tests--lisp-dir t "\\.el\\'"))
      (with-temp-buffer
        (insert-file-contents file)
        (while (re-search-forward regexp nil t)
          (push (format "%s:%d: %s"
                        (file-name-nondirectory file)
                        (line-number-at-pos (match-beginning 0))
                        (string-trim (buffer-substring (line-beginning-position)
                                                       (line-end-position))))
                found))))
    (nreverse found)))

(describe "the state of `syntax-ppss' and `parse-partial-sexp'"
  (it "is read through its named accessors"
    ;; (nth 4 ppss) says nothing about what it fetches.  Emacs names every
    ;; field of the state: `ppss-depth' (0), `ppss-innermost-start' (1),
    ;; `ppss-string-terminator' (3), `ppss-comment-depth' (4),
    ;; `ppss-comment-or-string-start' (8), `ppss-open-parens' (9) and so
    ;; on, and `syntax-ppss-context' answers string, comment or nil.
    (expect (file-directory-p cider-source-lint-tests--lisp-dir) :to-be-truthy)
    (expect (cider-source-lint-tests--matches
             cider-source-lint-tests--positional-ppss-regexp)
            :to-equal nil))

  (it "is told apart from the accessors by the lint"
    (dolist (code '("(nth 4 ppss)"
                    "(nth 8 (syntax-ppss))"
                    "(nth 3 (syntax-ppss (point)))"
                    "(car (syntax-ppss))"
                    "(nth 9 (save-excursion (syntax-ppss pos)))"
                    "(nth 3 (parse-partial-sexp beg (point)))"
                    "(zerop (car state))"))
      (expect (string-match-p cider-source-lint-tests--positional-ppss-regexp code)
              :to-be-truthy))
    (dolist (code '("(ppss-comment-depth ppss)"
                    "(ppss-depth (syntax-ppss))"
                    "(nth 2 capf)"
                    "(car statement)"
                    "(syntax-ppss-context state)"))
      (expect (string-match-p cider-source-lint-tests--positional-ppss-regexp code)
              :to-be nil))))

(provide 'cider-source-lint-tests)

;;; cider-source-lint-tests.el ends here
