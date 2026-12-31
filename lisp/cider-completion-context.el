;;; cider-completion-context.el --- Context parsing -*- lexical-binding: t -*-

;; Copyright © 2013-2026 Bozhidar Batsov, Artur Malabarba and CIDER contributors
;;
;; Author: Bozhidar Batsov <bozhidar@batsov.dev>
;;         Artur Malabarba <bruce.connor.am@gmail.com>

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

;; Context-parsing utilities.  Extracted from cider-completion.el.

;;; Code:

(require 'cider-util)

(defcustom cider-completion-use-context t
  "When true, uses context at point to improve completion suggestions."
  :type 'boolean
  :group 'cider
  :package-version '(cider . "0.7.0"))

(defun cider-completion--bounds-of-non-string-symbol-at-point ()
  "Return the bounds of the symbol at point, unless it's inside a string."
  (let ((sap (symbol-at-point)))
    (when (and sap (not (ppss-string-terminator (syntax-ppss))))
      (bounds-of-thing-at-point 'symbol))))

(defun cider-completion-symbol-start-pos ()
  "Find the starting position of the symbol at point, unless inside a string."
  (car (cider-completion--bounds-of-non-string-symbol-at-point)))

(defun cider-completion-symbol-end-pos ()
  "Find the end position of the symbol at point, unless inside a string."
  (cdr (cider-completion--bounds-of-non-string-symbol-at-point)))

(defun cider-completion--string-bounds ()
  "Return the bounds of the contents of the string around point, or nil.
A string that isn't closed ends at point."
  (let* ((beg (save-excursion (beginning-of-defun-raw) (point)))
         (ppss (parse-partial-sexp beg (point))))
    (when (ppss-string-terminator ppss)
      (let* ((start (ppss-comment-or-string-start ppss))
             (end (ignore-errors (1- (scan-sexps start 1)))))
        (cons (1+ start) (if (and end (>= end (point))) end (point)))))))

(defun cider-completion--point-in-balanced-list-p ()
  "Return non-nil if point is inside a balanced list.
Point is left unchanged."
  (save-mark-and-excursion
    (condition-case _
        (progn
          (up-list nil t)
          (check-parens)
          t)
      (scan-error nil)
      (user-error nil))))

(defun cider-completion-get-info-context-at-point ()
  "Extract a context at point that is suitable for eldoc and info ops.
Note that this context is slightly different than that of
`cider-completion-get-context-at-point': this one does not include
the current symbol at point."
  (when (cider-completion--point-in-balanced-list-p)
    (save-excursion
      (let* ((pref-start (cider-completion-symbol-start-pos))
             (context (cider-defun-at-point))
             (end (cider-completion-symbol-end-pos))
             (bounds (cider-defun-at-point 'bounds))
             (expr-start (car bounds))
             (expr-end (cadr bounds)))
        ;; The form has to start before the symbol to say anything about it.
        (when (or (null pref-start) (< expr-start pref-start))
          (string-remove-suffix "\n"
                                (concat (when pref-start (substring context 0 (- pref-start expr-start)))
                                        "__prefix__"
                                        (substring context (- (- expr-end end))))))))))

(defun cider-completion-get-context-at-point ()
  "Extract the context at point.
If point is not inside the list, return nil; otherwise return \"top-level\"
form, with symbol at point replaced by __prefix__."
  (when (cider-completion--point-in-balanced-list-p)
    (save-excursion
      (let* ((pref-end (point))
             ;; A prefix inside a string counts here, unlike for the info
             ;; context: the server completes resource names in strings,
             ;; and those can hold any character, so the prefix is all of
             ;; the string before point.
             (pref-start (or (car (cider-completion--string-bounds))
                             (cider-completion-symbol-start-pos)
                             pref-end))
             (context (cider-defun-at-point))
             ;; The start of that very text, which is not where
             ;; `beginning-of-defun-raw' lands inside a `comment' form or
             ;; after a reader conditional or metadata.
             (expr-start (car (cider-defun-at-point 'bounds))))
        ;; The form picked can be one that starts at the prefix or after
        ;; it, such as the next one on the line.  That is no context.
        (when (and (< expr-start pref-start)
                   (<= (- pref-end expr-start) (length context)))
          (concat (substring context 0 (- pref-start expr-start))
                  "__prefix__"
                  (substring context (- pref-end expr-start))))))))

(defun cider-completion-get-context (&optional info)
  "Extract context depending (maybe of INFO type).

Output depends on `cider-completion-use-context' and the current major mode."
  (if cider-completion-use-context
      ;; We use ignore-errors here since grabbing the context
      ;; might fail because of unbalanced parens, or other
      ;; technical reasons, yet we don't want to lose all
      ;; completions and throw error to user because of that.
      (or (ignore-errors
            (if info
                (cider-completion-get-info-context-at-point)
              (cider-completion-get-context-at-point)))
          "nil")
    "nil"))

(provide 'cider-completion-context)
;;; cider-completion-context.el ends here
