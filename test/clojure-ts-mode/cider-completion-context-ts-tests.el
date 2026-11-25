;;; cider-completion-context-ts-tests.el  -*- lexical-binding: t; -*-

;; Copyright © 2026 Bozhidar Batsov

;; Author: Bozhidar Batsov <bozhidar@batsov.dev>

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
(require 'clojure-ts-mode)
(require 'cider-completion-context)

;; `with-clojure-ts-buffer' comes from cider-util-ts-tests.el.

(describe "cider-completion-get-context (TreeSitter)"
  (it "Keeps the form when there is no symbol at point"
    (with-clojure-ts-buffer "(.foo bar |)"
      (expect (cider-completion-get-context) :to-equal "(.foo bar __prefix__)")))

  (it "Marks the prefix in the right place when the form is wrapped"
    (with-clojure-ts-buffer "(comment\n  (.foo bar |))"
      (expect (cider-completion-get-context) :to-equal "(.foo bar __prefix__)"))
    (with-clojure-ts-buffer "#?(:clj (foo ba|r))"
      (expect (cider-completion-get-context) :to-equal "#?(:clj (foo __prefix__r))")
      (expect (cider-completion-get-context :info) :to-equal "#?(:clj (foo __prefix__))"))
    (with-clojure-ts-buffer "^:dev (def x (foo ba|r))"
      (expect (cider-completion-get-context) :to-equal "^:dev (def x (foo __prefix__r))")))

  (it "Takes all of a string before point as the prefix"
    (with-clojure-ts-buffer "(io/resource \"templates/in|\")"
      (expect (cider-completion-get-context) :to-equal "(io/resource \"__prefix__\")"))
    (with-clojure-ts-buffer "(io/resource \"my| dir/fi\")"
      (expect (cider-completion-get-context)
              :to-equal "(io/resource \"__prefix__ dir/fi\")")))

  (it "Has no context when the form picked doesn't start before the prefix"
    (with-clojure-ts-buffer "(comment\n  (aaaa) | (bbbb))"
      (expect (cider-completion-get-context) :to-equal "nil"))
    (with-clojure-ts-buffer "(comment xy|z)"
      (expect (cider-completion-get-context) :to-equal "nil")
      (expect (cider-completion-get-context :info) :to-equal "nil"))))

;;; cider-completion-context-ts-tests.el ends here
