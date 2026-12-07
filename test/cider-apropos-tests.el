;;; cider-apropos-tests.el  -*- lexical-binding: t; -*-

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
(require 'cider-apropos)

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider-apropos"
  (it "raises user-error when cider is not connected."
    (spy-on 'cider-connected-p :and-return-value nil)
    (expect (cider-apropos "test") :to-throw 'user-error)))

(describe "cider-apropos-documentation"
  (it "raises user-error when cider is not connected."
    (spy-on 'cider-connected-p :and-return-value nil)
    (expect (cider-apropos-documentation) :to-throw 'user-error)))

(describe "cider-apropos-request"
  (it "raises a user-error in a ClojureScript context"
    (with-temp-buffer
      (setq-local cider-connection-capabilities '(cljs))
      (spy-on 'cider-current-repl :and-return-value (current-buffer))
      (spy-on 'cider-nrepl-sync-request)
      (expect (cider-apropos-request "test") :to-throw 'user-error)
      (expect 'cider-nrepl-sync-request :not :to-have-been-called)))

  (it "raises a user-error for a REPL that became a ClojureScript one later"
    (with-temp-buffer
      (setq-local cider-connection-capabilities '(clojure jvm-compilation-errors))
      (setq-local cider-repl-type 'cljs)
      (spy-on 'cider-current-repl :and-return-value (current-buffer))
      (spy-on 'cider-nrepl-sync-request)
      (expect (cider-apropos-request "test") :to-throw 'user-error)
      (expect 'cider-nrepl-sync-request :not :to-have-been-called)))

  (it "sends the request to a runtime that isn't Clojure, like Babashka"
    (with-temp-buffer
      (setq-local cider-connection-capabilities '(babashka jvm-compilation-errors))
      (spy-on 'cider-current-repl :and-return-value (current-buffer))
      (spy-on 'cider-current-ns :and-return-value "user")
      (spy-on 'cider-nrepl-sync-request :and-return-value
              (nrepl-dict "apropos-matches" '("match")))
      (expect (cider-apropos-request "test") :to-equal '("match"))))

  (describe "the request"
    :var (request)
    (before-each
      (setq request nil)
      (spy-on 'cider-current-repl :and-return-value nil)
      (spy-on 'cider-current-ns :and-return-value "user")
      (spy-on 'cider-nrepl-sync-request :and-call-fake
              (lambda (req &rest _) (setq request req) (nrepl-dict))))

    (it "limits the search to SEARCH-NS with the op's ns-query"
      (cider-apropos-request "test" :search-ns "my.ns")
      (expect (lax-plist-get request "exactly") :to-equal '("my.ns")))

    (it "searches every namespace without SEARCH-NS"
      (cider-apropos-request "test")
      (expect (plist-member request "exactly") :to-be nil))))
