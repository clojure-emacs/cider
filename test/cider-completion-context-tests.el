;;; cider-completion-context-tests.el  -*- lexical-binding: t; -*-

;; Copyright © 2012-2026 Bozhidar Batsov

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
(require 'cider-completion-context)
(require 'cider-test-utils "test/utils/cider-test-utils")

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider-completion-get-context"

  (describe "when POINT is not at the end of the symbol"
    (describe "within a vanilla clojure buffer"
      (it "Returns different things depending on the :info param"
        (with-clojure-buffer "(ns foo)

(|.foo \"\")"
          (expect (cider-completion-get-context) :to-equal "(__prefix__.foo \"\")")
          (expect (cider-completion-get-context :info) :to-equal "(__prefix__ \"\")"))))

    (describe "within a repl"
      (it "Returns different things depending on the :info param"
        (with-clojure-buffer "user> (.foo|bar \"\")"
          (expect (cider-completion-get-context) :to-equal "(__prefix__bar \"\")")
          (expect (cider-completion-get-info-context-at-point) :to-equal "(__prefix__ \"\")")))))

  (it "Returns the same context when invoked twice at the same place"
    (with-clojure-buffer "(ns foo)

(.foo| \"\")"
      (expect (cider-completion-get-context) :to-equal "(__prefix__ \"\")")
      (expect (cider-completion-get-context) :to-equal "(__prefix__ \"\")")))

  (it "Keeps the form when there is no symbol at point"
    (with-clojure-buffer "(.foo bar |)"
      (expect (cider-completion-get-context) :to-equal "(.foo bar __prefix__)")))

  (it "Marks the prefix in the right place when the form is wrapped"
    (with-clojure-buffer "(comment\n  (.foo bar |))"
      (expect (cider-completion-get-context) :to-equal "(.foo bar __prefix__)"))
    (with-clojure-buffer "#?(:clj (foo ba|r))"
      (expect (cider-completion-get-context) :to-equal "#?(:clj (foo __prefix__r))")
      (expect (cider-completion-get-context :info) :to-equal "#?(:clj (foo __prefix__))"))
    (with-clojure-buffer "^:dev (def x (foo ba|r))"
      (expect (cider-completion-get-context) :to-equal "^:dev (def x (foo __prefix__r))")))

  (it "Marks a prefix inside a string"
    (with-clojure-buffer "(io/resource \"templates/in|\")"
      (expect (cider-completion-get-context) :to-equal "(io/resource \"__prefix__\")"))
    (with-clojure-buffer "(io/resource \"|\")"
      (expect (cider-completion-get-context) :to-equal "(io/resource \"__prefix__\")")))

  (it "Takes all of a string before point as the prefix"
    (with-clojure-buffer "(io/resource \"my dir/fi|\")"
      (expect (cider-completion-get-context) :to-equal "(io/resource \"__prefix__\")"))
    (with-clojure-buffer "(io/resource \"my| dir/fi\")"
      (expect (cider-completion-get-context)
              :to-equal "(io/resource \"__prefix__ dir/fi\")")))

  (it "Has no context when the form picked doesn't start before the prefix"
    (with-clojure-buffer "(comment\n  (aaaa) | (bbbb))"
      (expect (cider-completion-get-context) :to-equal "nil"))
    (with-clojure-buffer "(a)\n\n(foo ba|r) (baz)"
      (expect (cider-completion-get-context) :to-equal "nil"))
    (with-clojure-buffer "(comment xy|z)"
      (expect (cider-completion-get-context) :to-equal "nil")
      (expect (cider-completion-get-context :info) :to-equal "nil"))))
