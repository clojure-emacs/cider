;;; cider-client-tests.el  -*- lexical-binding: t; -*-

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
(require 'cider-client)
(require 'cider-connection)
(require 'cider-connection-test-utils "test/utils/cider-connection-test-utils")

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

;;; cider-client tests

(describe "cider-var-info"
  (it "handles gracefully empty input"
    (expect (cider-var-info nil) :to-be nil)
    (expect (cider-var-info "") :to-be nil))

  (it "returns vars info as an nREPL dict"
    (spy-on 'cider-info-request :and-return-value
            '(dict
              "arglists" "([] [x] [x & ys])"
              "ns" "clojure.core"
              "name" "str"
              "column" 1
              "added" "1.0"
              "static" "true"
              "doc" "stub"
              "line" 504
              "file" "jar:file:/clojure-1.5.1.jar!/clojure/core.clj"
              "tag" "class java.lang.String"
              "status" ("done")))
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-nrepl-eval-session :and-return-value nil)
    (spy-on 'cider-current-ns :and-return-value "user")
    (expect (nrepl-dict-get (cider-var-info "str") "doc")
            :to-equal "stub"))

  (it "falls back to lookup when info op is not available"
    (spy-on 'cider-sync-request:lookup :and-return-value
            '(dict
              "arglists" "([] [x] [x & ys])"
              "ns" "clojure.core"
              "name" "str"
              "doc" "stub"))
    (spy-on 'cider-nrepl-op-supported-p :and-call-fake
            (lambda (op &rest _)
              (string= op "lookup")))
    (expect (nrepl-dict-get (cider-var-info "str") "doc")
            :to-equal "stub"))

  (it "looks the var up with an evaluation on a server without either op"
    (with-temp-buffer
      (spy-on 'cider-sync-request:lookup :and-return-value
              '(dict "ns" "clojure.core" "name" "str" "doc" "stub"))
      (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
      (spy-on 'cider-current-repl :and-return-value (current-buffer))
      (spy-on 'cider-eval-fallback-p :and-call-fake
              (lambda (op &rest _) (string= op "lookup")))
      (expect (nrepl-dict-get (cider-var-info "str") "doc")
              :to-equal "stub")))

  (it "returns nil in the absence of the info and lookup middleware"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (expect (cider-var-info "str") :to-be nil)))

(describe "cider-member-info"
  (it "returns member info for a given class and member"
    (spy-on 'cider-info-request :and-return-value
            '(dict
              "class" "java.lang.String"
              "member" "length"
              "arglists" "()"
              "returns" "int"
              "status" ("done")))
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-nrepl-eval-session :and-return-value nil)
    (spy-on 'cider-current-ns :and-return-value "user")
    (let ((info (cider-member-info "java.lang.String" "length")))
      (expect (nrepl-dict-get info "member") :to-equal "length")
      (expect (nrepl-dict-get info "class") :to-equal "java.lang.String")))

  (it "returns nil when class is nil"
    (expect (cider-member-info nil "length") :to-be nil))

  (it "returns nil when member is nil"
    (expect (cider-member-info "java.lang.String" nil) :to-be nil)))

(describe "cider--symbol-operator-p"
  (it "accepts plain symbols and rejects keywords/literals"
    (expect (cider--symbol-operator-p "when") :to-be-truthy)
    (expect (cider--symbol-operator-p "->") :to-be-truthy)
    (expect (cider--symbol-operator-p "%") :to-be-truthy)
    (expect (cider--symbol-operator-p "my.ns/foo") :to-be-truthy)
    (expect (cider--symbol-operator-p ":kw") :to-be nil)
    (expect (cider--symbol-operator-p "1x") :to-be nil)
    (expect (cider--symbol-operator-p "") :to-be nil)
    (expect (cider--symbol-operator-p nil) :to-be nil)))

(describe "cider-ns-load-cache"
  (it "returns the REPL buffer's track-state cache"
    (with-temp-buffer
      (setq-local cider-repl-ns-cache (nrepl-dict "foo.bar" (nrepl-dict)))
      (let ((repl (current-buffer)))
        (expect (cider-ns-load-cache repl) :to-equal
                (nrepl-dict "foo.bar" (nrepl-dict))))))
  (it "defaults to the current connection when no REPL is given"
    (with-temp-buffer
      (setq-local cider-repl-ns-cache (nrepl-dict "foo.bar" (nrepl-dict)))
      (spy-on 'cider-current-repl :and-return-value (current-buffer))
      (expect (cider-ns-load-cache) :to-equal
              (nrepl-dict "foo.bar" (nrepl-dict)))))
  (it "returns nil when there's no connection"
    (spy-on 'cider-current-repl :and-return-value nil)
    (expect (cider-ns-load-cache) :to-be nil)))

(describe "cider-ns-loaded-p"
  (it "uses the track-state cache as a free fast path"
    (with-temp-buffer
      (setq-local cider-repl-ns-cache (nrepl-dict "foo.bar" (nrepl-dict)))
      (let ((repl (current-buffer)))
        (spy-on 'cider-current-repl :and-return-value repl)
        ;; The eval fallback must not be consulted when the cache hits.
        (spy-on 'cider-sync-tooling-eval)
        (expect (cider-ns-loaded-p "foo.bar") :to-be-truthy)
        (expect 'cider-sync-tooling-eval :not :to-have-been-called))))
  (it "falls back to a find-ns eval when the cache doesn't know (e.g. no cider-nrepl)"
    (with-temp-buffer
      (setq-local cider-repl-ns-cache nil)
      (spy-on 'cider-current-repl :and-return-value (current-buffer))
      (spy-on 'cider-sync-tooling-eval :and-return-value (nrepl-dict "value" "true"))
      (expect (cider-ns-loaded-p "foo.bar") :to-be-truthy)
      (spy-on 'cider-sync-tooling-eval :and-return-value (nrepl-dict "value" "false"))
      (expect (cider-ns-loaded-p "missing.ns") :to-be nil)))
  (it "returns nil when there's no connection"
    (spy-on 'cider-current-repl :and-return-value nil)
    (expect (cider-ns-loaded-p "foo.bar") :to-be nil))
  (it "returns nil when the namespace can't be determined"
    (spy-on 'cider-current-ns :and-return-value nil)
    (expect (cider-ns-loaded-p) :to-be nil)))

(describe "cider-resolution-failure-message"
  (it "points at loading the buffer when the namespace isn't loaded"
    (spy-on 'cider-current-ns :and-return-value "foo.bar")
    (spy-on 'cider-ns-loaded-p :and-return-value nil)
    (expect (cider-resolution-failure-message "x") :to-match "loaded yet"))
  (it "covers typo, missing require and out-of-sync when the namespace is loaded"
    (spy-on 'cider-current-ns :and-return-value "foo.bar")
    (spy-on 'cider-ns-loaded-p :and-return-value t)
    (expect (cider-resolution-failure-message "x") :to-match "haven't evaluated yet")))

(describe "cider-ensure-macro"
  (it "passes for a macro the namespace cache knows, whatever the lookup says"
    (spy-on 'cider-current-ns :and-return-value "user")
    (spy-on 'cider-resolve-var :and-return-value (nrepl-dict "macro" "true"))
    (spy-on 'cider-var-info :and-return-value (nrepl-dict "name" "my-when"))
    (expect (cider-ensure-macro "my-when") :not :to-throw)
    (expect 'cider-resolve-var :to-have-been-called-with "user" "my-when"))
  (it "passes for a resolvable macro"
    (spy-on 'cider-var-info :and-return-value (nrepl-dict "macro" "true"))
    (expect (cider-ensure-macro "when") :not :to-throw))
  (it "hints about resolution for an unresolved symbol"
    (spy-on 'cider-var-info :and-return-value nil)
    (spy-on 'cider-resolution-failure-message :and-return-value "nope")
    (expect (cider-ensure-macro "my.ns/foo") :to-throw 'user-error))
  (it "passes for macros that double as special forms (let, fn, loop, letfn)"
    ;; #4111: these carry both `:macro' and `:special-form' metadata.
    (spy-on 'cider-var-info :and-return-value (nrepl-dict "macro" "true"
                                                          "special-form" "true"))
    (expect (cider-ensure-macro "let") :not :to-throw))
  (it "rejects special forms"
    (spy-on 'cider-var-info :and-return-value (nrepl-dict "special-form" "true"))
    (expect (cider-ensure-macro "if") :to-throw 'user-error))
  (it "rejects ordinary (non-macro) vars"
    (spy-on 'cider-var-info :and-return-value (nrepl-dict "arglists" "([coll])"))
    (expect (cider-ensure-macro "map") :to-throw 'user-error))
  (it "passes non-symbol operators through without consulting the runtime"
    ;; #4111: reader syntax (::kw, #(...), literals) is expanded as a no-op
    ;; server-side, but the reader still normalizes it usefully.
    (spy-on 'cider-var-info)
    (expect (cider-ensure-macro ":kw") :not :to-throw)
    (expect (cider-ensure-macro nil) :not :to-throw)
    (expect 'cider-var-info :not :to-have-been-called)))

(describe "cider-classpath-entries"
  (it "uses the classpath op when available"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-sync-request:classpath :and-return-value
            '("/project/src" "/project/test" "/home/.m2/repository/clojure.jar"))
    (let ((entries (cider-classpath-entries)))
      (expect 'cider-sync-request:classpath :to-have-been-called)
      (expect entries :to-have-same-items-as
              (mapcar #'expand-file-name
                      '("/project/src" "/project/test" "/home/.m2/repository/clojure.jar")))))

  (it "falls back to eval when the classpath op is not available"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (spy-on 'cider-fallback-eval:classpath :and-return-value
            '("/project/src" "/project/test"))
    (let ((entries (cider-classpath-entries)))
      (expect 'cider-fallback-eval:classpath :to-have-been-called)
      (expect entries :to-have-same-items-as
              (mapcar #'expand-file-name
                      '("/project/src" "/project/test"))))))


(describe "cider-repl-type-for-buffer"
  :var (cider-repl-type)
  (it "returns the matching connection type based on the mode of current buffer"
    ;; clojure mode
    (with-temp-buffer
      (clojure-mode)
      (expect (cider-repl-type-for-buffer) :to-equal 'clj))
    ;; clojurescript mode
    (with-temp-buffer
      (clojurescript-mode)
      (expect (cider-repl-type-for-buffer) :to-equal 'cljs)))

  (it "returns the connection type based on `cider-repl-type'"
    ;; clj
    (setq cider-repl-type 'clj)
    (expect (cider-repl-type-for-buffer) :to-equal 'clj)

    ;; cljs
    (setq cider-repl-type 'cljs)
    (expect (cider-repl-type-for-buffer) :to-equal 'cljs))

  (it "returns nil as its default value"
    (setq cider-repl-type nil)
    (expect (cider-repl-type-for-buffer) :to-be nil)))

(describe "cider--print-fn"
  (it "maps the pprint symbol to the clojure.pprint-backed printer"
    (let ((cider-print-fn 'pprint))
      (expect (cider--print-fn) :to-equal "cider.nrepl.pprint/clojure-pprint")))

  (it "maps the orchard symbol to the orchard.pp-backed printer"
    (let ((cider-print-fn 'orchard))
      (expect (cider--print-fn) :to-equal "cider.nrepl.pprint/orchard-pprint")))

  (it "passes a custom var name through unchanged"
    (let ((cider-print-fn "my.ns/printer"))
      (expect (cider--print-fn) :to-equal "my.ns/printer"))))

(describe "cider-nrepl-send-unhandled-request"
  (it "returns the id of the request sent to nREPL server and ignores the response"
    (spy-on 'process-send-string :and-return-value nil)
    (with-repl-buffer "cider-nrepl-send-request" 'clj _b
      (setq-local nrepl-pending-requests (make-hash-table :test 'equal))
      (setq-local nrepl-completed-requests (make-hash-table :test 'equal))
      (let ((id (cider-nrepl-send-unhandled-request '("op" "t" "extra" "me"))))

        ;; the request should never be marked as pending
        (expect (gethash id nrepl-pending-requests) :not :to-be-truthy)

        ;; the request should be marked completed immediately
        (expect (gethash id nrepl-completed-requests) :to-be-truthy)
        (expect (gethash id nrepl-completed-requests) :to-equal #'ignore)))
    (ignore-errors
      (kill-buffer "*nrepl-messages*"))))

(describe "cider-nrepl-send-eval-request"
  (it "delegates to nrepl-send-eval-request with the keyword args mapped through"
    (let (captured)
      (spy-on 'cider-spinner-start)
      (spy-on 'nrepl-send-eval-request :and-call-fake
              (lambda (input _callback connection &rest kwargs)
                (setq captured (list input connection kwargs))))
      (cider-nrepl-send-eval-request "(+ 1 1)" #'ignore
                                     :ns "user" :line 1 :column 2
                                     :additional-params '("a" "b")
                                     :connection :fake-conn)
      (cl-destructuring-bind (input connection kwargs) captured
        (expect input :to-equal "(+ 1 1)")
        (expect connection :to-be :fake-conn)
        (expect (plist-get kwargs :ns) :to-equal "user")
        (expect (plist-get kwargs :line) :to-equal 1)
        (expect (plist-get kwargs :column) :to-equal 2)
        (expect (plist-get kwargs :additional-params) :to-equal '("a" "b")))))

  (it "the positional cider-nrepl-request:eval shim delegates identically"
    (let (calls)
      (spy-on 'cider-spinner-start)
      (spy-on 'nrepl-send-eval-request :and-call-fake
              (lambda (&rest args) (push args calls)))
      (cider-nrepl-send-eval-request "(+ 1 1)" #'ignore
                                     :ns "user" :line 1 :column 2
                                     :additional-params '("a" "b")
                                     :connection :fake-conn)
      (with-suppressed-warnings ((obsolete cider-nrepl-request:eval))
        (cider-nrepl-request:eval "(+ 1 1)" #'ignore
                                  "user" 1 2 '("a" "b") :fake-conn))
      (expect (length calls) :to-equal 2)
      ;; the wrapped callback is a fresh closure each call, so compare
      ;; everything except it: the input and the connection + keyword args
      (expect (nth 0 (nth 0 calls)) :to-equal (nth 0 (nth 1 calls)))
      (expect (nthcdr 2 (nth 0 calls)) :to-equal (nthcdr 2 (nth 1 calls))))))

(describe "cider-nrepl-sync-request"
  (it "the positional cider-nrepl-send-sync-request shim delegates with keywords"
    (let (captured)
      (spy-on 'cider-nrepl-sync-request :and-call-fake
              (lambda (request &rest kwargs) (setq captured (list request kwargs))))
      (with-suppressed-warnings ((obsolete cider-nrepl-send-sync-request))
        (cider-nrepl-send-sync-request '("op" "x") :fake-conn 'abort #'ignore))
      (cl-destructuring-bind (request kwargs) captured
        (expect request :to-equal '("op" "x"))
        (expect (plist-get kwargs :connection) :to-be :fake-conn)
        (expect (plist-get kwargs :abort-on-input) :to-be 'abort)
        (expect (plist-get kwargs :callback) :to-be #'ignore)))))

(describe "cider-info-request"
  :var (request)
  (before-each
    (spy-on 'cider-current-repl :and-return-value 'repl)
    (spy-on 'cider-current-ns :and-return-value "user")
    (spy-on 'cider-nrepl-sync-request :and-call-fake
            (lambda (req &rest _) (setq request req) (nrepl-dict "status" '("done")))))

  (it "asks for the keys it's given"
    (cider-info-request :sym "str" :keys '("file" "line"))
    (expect (cider-plist-get request "keys") :to-equal '("file" "line")))

  (it "asks for everything without any"
    (cider-info-request :sym "str")
    (expect (member "keys" request) :to-be nil)))

(describe "the keys cider-var-info and cider-member-info ask for"
  (before-each
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-completion-get-context :and-return-value nil)
    (spy-on 'cider-info-request :and-return-value (nrepl-dict "name" "str")))

  (it "are the ones of the caller"
    (cider-var-info "str" nil cider-info-name-keys)
    (expect (plist-get (spy-calls-args-for 'cider-info-request 0) :keys)
            :to-equal cider-info-name-keys)
    (cider-member-info "java.lang.String" "length" cider-info-location-keys)
    (expect (plist-get (spy-calls-args-for 'cider-info-request 1) :keys)
            :to-equal cider-info-location-keys))

  (it "are all of them by default"
    (cider-var-info "str")
    (expect (plist-get (spy-calls-args-for 'cider-info-request 0) :keys) :to-be nil)))

(describe "cider-sync-request:info"
  (it "delegates to cider-info-request with positional args mapped to keywords"
    (let (captured)
      (spy-on 'cider-info-request :and-call-fake
              (lambda (&rest kwargs) (setq captured kwargs)))
      (cider-sync-request:info "sym" "cls" "mbr" "ctx")
      (expect (plist-get captured :sym) :to-equal "sym")
      (expect (plist-get captured :class) :to-equal "cls")
      (expect (plist-get captured :member) :to-equal "mbr")
      (expect (plist-get captured :context) :to-equal "ctx"))))

(describe "cider-sync-request:eldoc"
  (it "delegates to cider-eldoc-request with positional args mapped to keywords"
    (let (captured)
      (spy-on 'cider-eldoc-request :and-call-fake
              (lambda (&rest kwargs) (setq captured kwargs)))
      (cider-sync-request:eldoc "sym" "cls" "mbr" "ctx")
      (expect (plist-get captured :sym) :to-equal "sym")
      (expect (plist-get captured :class) :to-equal "cls")
      (expect (plist-get captured :member) :to-equal "mbr")
      (expect (plist-get captured :context) :to-equal "ctx"))))

(describe "cider-sync-request:apropos"
  (it "delegates to cider-apropos-request with positional args mapped to keywords"
    (let (captured)
      (spy-on 'cider-apropos-request :and-call-fake
              (lambda (query &rest kwargs) (setq captured (list query kwargs))))
      (cider-sync-request:apropos "qry" "ns" t t t)
      (cl-destructuring-bind (query kwargs) captured
        (expect query :to-equal "qry")
        (expect (plist-get kwargs :search-ns) :to-equal "ns")
        (expect (plist-get kwargs :docs-p) :to-be t)
        (expect (plist-get kwargs :privates-p) :to-be t)
        (expect (plist-get kwargs :case-sensitive-p) :to-be t)))))

(describe "cider-sync-request:classpath"
  ;; Regression: the connection must be passed as the :connection keyword, not
  ;; positionally (the keyword-form `cider-nrepl-sync-request' takes it as a key).
  (it "passes the connection as a keyword argument"
    (spy-on 'cider-nrepl-sync-request :and-return-value (nrepl-dict "classpath" '("a")))
    (cider-sync-request:classpath 'fake-conn)
    (expect 'cider-nrepl-sync-request :to-have-been-called-with
            '("op" "cider/classpath") :connection 'fake-conn)))

(describe "cider-sync-request:lookup"
  (it "passes the connection as a keyword argument"
    (spy-on 'cider-current-repl :and-return-value 'fake-conn)
    (spy-on 'cider-current-ns :and-return-value "user")
    (spy-on 'cider-nrepl-sync-request :and-return-value (nrepl-dict "info" (nrepl-dict)))
    (cider-sync-request:lookup "foo")
    (expect 'cider-nrepl-sync-request :to-have-been-called-with
            '("op" "lookup" "ns" "user" "sym" "foo")
            :connection 'fake-conn :abort-on-input nil))

  (it "gives up on user input when asked to, and returns nil then"
    (spy-on 'cider-current-repl :and-return-value 'fake-conn)
    (spy-on 'cider-current-ns :and-return-value "user")
    (spy-on 'cider-nrepl-sync-request :and-return-value nil)
    (expect (cider-sync-request:lookup "foo" nil 'abort-on-input) :to-be nil)
    (expect 'cider-nrepl-sync-request :to-have-been-called-with
            '("op" "lookup" "ns" "user" "sym" "foo")
            :connection 'fake-conn :abort-on-input 'abort-on-input)))

(describe "cider-load-file-request"
  (it "includes the print settings so cider-print-quota is enforced"
    (let (captured)
      (spy-on 'cider-nrepl-send-request :and-call-fake
              (lambda (request &rest _) (setq captured request)))
      (spy-on 'cider-load-file-handler :and-return-value #'ignore)
      (let ((cider-print-quota 12345))
        (cider-load-file-request "contents" "/path" "name" :connection :fake-conn))
      ;; string-keyed plist, so look up with `member' (`plist-get' compares with `eq')
      (expect (cadr (member "op" captured)) :to-equal "load-file")
      ;; the print middleware params (from `cider--nrepl-pr-request-plist') must
      ;; ride along, otherwise a huge last-form result floods the echo area (#3052)
      (expect (cadr (member "nrepl.middleware.print/print" captured))
              :to-equal "cider.nrepl.pprint/pr")
      (expect (cadr (member "nrepl.middleware.print/quota" captured))
              :to-equal 12345))))

(describe "cider-request:load-file"
  (it "delegates to cider-load-file-request with positional args mapped to keywords"
    (let (captured)
      (spy-on 'cider-load-file-request :and-call-fake
              (lambda (fc fp fn &rest kwargs) (setq captured (list fc fp fn kwargs))))
      (cider-request:load-file "contents" "/path" "name" :fake-conn #'ignore)
      (cl-destructuring-bind (fc fp fn kwargs) captured
        (expect fc :to-equal "contents")
        (expect fp :to-equal "/path")
        (expect fn :to-equal "name")
        (expect (plist-get kwargs :connection) :to-be :fake-conn)
        (expect (plist-get kwargs :callback) :to-be #'ignore)))))

;; `cider-ensure-op-supported' is deprecated - op support is enforced centrally
;; by the senders, covered by the `cider--ensure-request-op-supported' specs.

(describe "cider--fallback-op"
  (it "returns the namespaced op when it is supported"
    (spy-on 'nrepl-op-supported-p :and-call-fake
            (lambda (op _conn) (equal op "cider/info")))
    (expect (cider--fallback-op "cider/info" :fake-conn) :to-equal "cider/info"))

  (it "falls back to the unprefixed name when namespaced op is not supported"
    (spy-on 'nrepl-op-supported-p :and-call-fake
            (lambda (op _conn) (equal op "info")))
    (expect (cider--fallback-op "cider/info" :fake-conn) :to-equal "info"))

  (it "returns the op as-is when neither version is supported"
    (spy-on 'nrepl-op-supported-p :and-return-value nil)
    (expect (cider--fallback-op "cider/info" :fake-conn) :to-equal "cider/info"))

  (it "does not strip prefix from non-cider ops"
    (spy-on 'nrepl-op-supported-p :and-return-value nil)
    (expect (cider--fallback-op "completions" :fake-conn) :to-equal "completions")))

(describe "cider--resolve-op-in-request"
  (before-each
    ;; the op-support check now runs first; treat ops as supported here
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t))

  (it "rewrites the op in the request when falling back"
    (spy-on 'cider--fallback-op :and-return-value "info")
    (let ((result (cider--resolve-op-in-request '("op" "cider/info" "ns" "user") :fake-conn)))
      (expect (cider-plist-get result "op") :to-equal "info")
      (expect (cider-plist-get result "ns") :to-equal "user")))

  (it "returns the request unchanged when no fallback is needed"
    (spy-on 'cider--fallback-op :and-return-value "cider/info")
    (let* ((request '("op" "cider/info" "ns" "user"))
           (result (cider--resolve-op-in-request request :fake-conn)))
      (expect result :to-equal request))))

(describe "cider--ensure-request-op-supported"
  (it "signals a user-error when a namespaced op isn't supported"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (expect (cider--ensure-request-op-supported '("op" "cider/apropos") :conn)
            :to-throw 'user-error))

  (it "passes when the op is supported"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (expect (cider--ensure-request-op-supported '("op" "cider/apropos") :conn)
            :not :to-throw))

  (it "ignores core (non-namespaced) ops"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (expect (cider--ensure-request-op-supported '("op" "eval") :conn)
            :not :to-throw))

  (it "is bypassed by `cider--skip-op-ensure'"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (let ((cider--skip-op-ensure t))
      (expect (cider--ensure-request-op-supported '("op" "cider/apropos") :conn)
              :not :to-throw))))

(describe "cider-ns-form-p"
  (it "doesn't match ns in a string"
      (let ((ns-in-string "\"\n(ns bar)\n\""))
        (expect (cider-ns-form-p ns-in-string) :to-be nil)))
  (it "matches ns"
      (let ((ns "(ns bar)\n"))
        (expect (cider-ns-form-p ns) :to-equal 0)))
  (it "matches ns with leading spaces"
      (let ((ns "  (ns bar)\n"))
        (expect (cider-ns-form-p ns) :to-equal 0))))

(describe "cider--nrepl-format-code-request-options"
  (it "preserves non-map formatter options"
    (let ((opts (cider--nrepl-format-code-request-options
                 '(("remove-consecutive-blank-lines?" t)
                   ("remove-multiple-non-indenting-spaces?" t)))))
      (expect (nrepl-dict-get opts "remove-consecutive-blank-lines?") :to-be-truthy)
      (expect (nrepl-dict-get opts "remove-multiple-non-indenting-spaces?") :to-be-truthy)))

  (it "encodes nested map formatter options as nREPL dicts"
    (let* ((opts (cider--nrepl-format-code-request-options
                  '(("indents" (("org.me/foo" (("inner" 0)))))
                    ("alias-map" (("me" "org.me"))))))
           (indents (nrepl-dict-get opts "indents"))
           (alias-map (nrepl-dict-get opts "alias-map")))
      (expect (nrepl-dict-get indents "org.me/foo") :to-equal '(("inner" 0)))
      (expect (nrepl-dict-get alias-map "me") :to-equal "org.me"))))

(describe "cider-expected-ns"
  (before-each
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-classpath-entries :and-return-value
            '("/cider--a" "/cider--b" "/cider--c" "/cider--c/inner" "/cider--base/clj" "/cider--base/clj-dev"))
    (spy-on 'file-directory-p :and-return-value t)
    (spy-on 'file-in-directory-p :and-call-fake (lambda (file dir)
                                                  (string-prefix-p dir file)))
    (spy-on 'file-relative-name :and-call-fake (lambda (file dir)
                                                 (substring file (+ 1 (length dir)))))
    ;; The path-based fallback uses `cider-project-dir' to compute a
    ;; relative path; stub it so we don't accidentally pick up the
    ;; surrounding cider repo as a "project".
    (spy-on 'cider-project-dir :and-return-value "/cider--proj/"))

  (it "returns the namespace matching the given string path"
    (expect (cider-expected-ns "/cider--a/foo/bar/baz_utils.clj") :to-equal
            "foo.bar.baz-utils")
    (expect (cider-expected-ns "/cider--b/foo.clj") :to-equal
            "foo")
    (expect (cider-expected-ns "/cider--c/inner/foo/bar.clj") :to-equal
            ;; NOT inner.foo.bar
            "foo.bar")
    (expect (cider-expected-ns "/cider--c/foo/bar/baz") :to-equal
            "foo.bar.baz")
    (expect (cider-expected-ns "/cider--base/clj-dev/foo/bar.clj") :to-equal
            "foo.bar"))

  (it "falls back on project-relative path heuristics when the file is not on the classpath"
    ;; With our `cider-project-dir' stub returning "/cider--proj/", the
    ;; mocked `file-relative-name' makes "/cider--proj/src/foo/bar.clj"
    ;; relative to "/cider--proj/" -> "src/foo/bar.clj".  The path-based
    ;; helper drops the first directory ("src") and produces "foo.bar".
    (expect (cider-expected-ns "/cider--proj/src/foo/bar.clj") :to-equal
            "foo.bar"))

  (it "strips known directory prefixes after deriving the ns"
    ;; Files under e.g. src/clj/... should not produce a "clj." prefix.
    (expect (cider-expected-ns "/cider--proj/src/clj/foo/bar.clj") :to-equal
            "foo.bar"))

  (it "uses the path-based fallback in the absence of an active nREPL connection"
    (spy-on 'cider-connected-p :and-return-value nil)
    (expect (cider-expected-ns "/cider--proj/src/foo/bar.clj") :to-equal
            "foo.bar")))

(describe "cider--middleware-at-least-p"
  (it "compares the version of the cider-nrepl a REPL runs"
    (spy-on 'nrepl-aux-info :and-return-value (nrepl-dict "version-string" "0.66.0-alpha3"))
    (expect (cider--middleware-at-least-p "0.66.0-alpha3" 'repl) :to-be-truthy)
    (expect (cider--middleware-at-least-p "0.65.0" 'repl) :to-be-truthy)
    (expect (cider--middleware-at-least-p "0.66.0" 'repl) :not :to-be-truthy)
    (expect 'nrepl-aux-info :to-have-been-called-with "cider-version" 'repl))

  (it "uses the current REPL when given none"
    (spy-on 'cider-current-repl :and-return-value 'current)
    (spy-on 'nrepl-aux-info :and-return-value (nrepl-dict "version-string" "1.0.0"))
    (expect (cider--middleware-at-least-p "0.66.0") :to-be-truthy)
    (expect 'nrepl-aux-info :to-have-been-called-with "cider-version" 'current))

  (it "counts a server without cider-nrepl, or without a REPL, as older"
    (spy-on 'nrepl-aux-info :and-return-value nil)
    (expect (cider--middleware-at-least-p "0.1.0" 'repl) :not :to-be-truthy)
    (spy-on 'cider-current-repl :and-return-value nil)
    (expect (cider--middleware-at-least-p "0.1.0") :not :to-be-truthy))

  (it "counts a version it can't read as older"
    (spy-on 'nrepl-aux-info :and-return-value (nrepl-dict "version-string" "what"))
    (expect (cider--middleware-at-least-p "0.1.0" 'repl) :not :to-be-truthy)))

(describe "cider-sync-request:ns-path"
  (it "treats the empty strings Babashka sends as no path"
    (spy-on 'cider-nrepl-sync-request :and-return-value
            (nrepl-dict "path" "" "url" "" "status" '("done")))
    (expect (cider-sync-request:ns-path "demo.core") :to-be nil)
    (expect (cider-sync-request:ns-path "demo.core" 'favor-url) :to-be nil))

  (it "favors the url only when asked to"
    (spy-on 'cider-nrepl-sync-request :and-return-value
            (nrepl-dict "path" "demo/core.clj" "url" "file:/src/demo/core.clj"))
    (expect (cider-sync-request:ns-path "demo.core") :to-equal "demo/core.clj")
    (expect (cider-sync-request:ns-path "demo.core" 'favor-url)
            :to-equal "file:/src/demo/core.clj")))

(describe "cider-interrupt-repl"
  (it "interrupts every pending request, dispatched on the given REPL"
    (spy-on 'nrepl-request:interrupt)
    (with-temp-buffer
      (setq-local nrepl-pending-requests (make-hash-table :test 'equal))
      (puthash "id-1" t nrepl-pending-requests)
      (puthash "id-2" t nrepl-pending-requests)
      (let* ((repl (current-buffer)))
        (cider-interrupt-repl repl)
        (expect 'nrepl-request:interrupt :to-have-been-called-times 2)
        (let ((calls (spy-calls-all-args 'nrepl-request:interrupt)))
          (expect (mapcar #'car calls) :to-have-same-items-as '("id-1" "id-2"))
          ;; every interrupt is dispatched on REPL
          (expect (mapcar (lambda (c) (nth 2 c)) calls) :to-equal (list repl repl)))))))

(describe "cider--op-unsupported-error"
  (it "points at cider-nrepl on a Clojure server"
    (with-temp-buffer
      (spy-on 'cider-runtime :and-return-value 'clojure)
      (expect (condition-case err
                  (cider--op-unsupported-error "cider/apropos" (current-buffer))
                (user-error (cadr err)))
              :to-match "provided by cider-nrepl")))

  (it "points at cider-nrepl on a server it doesn't recognize"
    (with-temp-buffer
      (spy-on 'cider-runtime :and-return-value 'generic)
      (expect (condition-case err
                  (cider--op-unsupported-error "cider/apropos" (current-buffer))
                (user-error (cadr err)))
              :to-match "provided by cider-nrepl")))

  (it "doesn't on a runtime that cider-nrepl doesn't run on"
    (with-temp-buffer
      (spy-on 'cider-runtime :and-return-value 'babashka)
      (expect (condition-case err
                  (cider--op-unsupported-error "cider/apropos" (current-buffer))
                (user-error (cadr err)))
              :to-match "\"cider/apropos\", which the nREPL server of Babashka"))))

(describe "cider-interrupt-handler"
  (it "says so when the server has no interrupt op"
    (spy-on 'message)
    (spy-on 'nrepl--mark-id-completed)
    (with-temp-buffer
      (funcall (cider-interrupt-handler (current-buffer))
               (nrepl-dict "id" "7" "status" '("error" "unknown-op" "done"))))
    (expect 'message :to-have-been-called-with
            "This nREPL server can't interrupt evaluations")
    ;; the request still has to be retired, or the next interrupt targets it
    (expect 'nrepl--mark-id-completed :to-have-been-called-with "7")))

(describe "cider-interrupt"
  (it "interrupts every REPL evaluations are dispatched to (both in a cljc buffer)"
    (let ((clj-repl (generate-new-buffer " *clj-repl*"))
          (cljs-repl (generate-new-buffer " *cljs-repl*")))
      (unwind-protect
          (progn
            (dolist (buffer (list clj-repl cljs-repl))
              (with-current-buffer buffer
                (setq-local nrepl-pending-requests (make-hash-table :test 'equal))
                (puthash "id" t nrepl-pending-requests)))
            ;; Stand in for a cljc buffer whose `:auto' dispatch hits both REPLs.
            (spy-on 'cider-map-repls :and-call-fake
                    (lambda (_which function) (mapcar function (list clj-repl cljs-repl))))
            (spy-on 'nrepl-request:interrupt)
            (cider-interrupt)
            (expect 'cider-map-repls :to-have-been-called-with :auto #'cider-interrupt-repl)
            (expect 'nrepl-request:interrupt :to-have-been-called-times 2)
            (let ((conns (mapcar (lambda (c) (nth 2 c))
                                 (spy-calls-all-args 'nrepl-request:interrupt))))
              (expect conns :to-have-same-items-as (list clj-repl cljs-repl))))
        (kill-buffer clj-repl)
        (kill-buffer cljs-repl)))))
(describe "cider-nrepl-send-eval-request spinner placement"
  (before-each
    (spy-on 'nrepl-send-eval-request)
    (spy-on 'cider-spinner-start))

  (it "starts the spinner in the buffer the evaluation was initiated from"
    (let ((repl (generate-new-buffer " *repl*")))
      (unwind-protect
          (with-temp-buffer
            (let ((source (current-buffer)))
              ;; Even with an explicit REPL connection, the spinner belongs in
              ;; the originating (source) buffer, not the connection.
              (cider-nrepl-send-eval-request "(+ 1 1)" #'ignore :connection repl)
              (expect 'cider-spinner-start :to-have-been-called-with source)))
        (kill-buffer repl))))

  (it "skips the mode-line spinner when it is inhibited"
    (let ((repl (generate-new-buffer " *repl*"))
          (cider--eval-spinner-inhibit-mode-line t))
      (unwind-protect
          (with-temp-buffer
            (cider-nrepl-send-eval-request "(+ 1 1)" #'ignore :connection repl)
            (expect 'cider-spinner-start :not :to-have-been-called))
        (kill-buffer repl)))))

(describe "cider-need-input--prompt"
  (it "uses a plain prompt with a single connection"
    (spy-on 'cider-repls :and-return-value (list 'repl-a))
    (expect (cider-need-input--prompt (generate-new-buffer " *repl*"))
            :to-equal "Stdin (C-c C-d EOF, C-c C-f file, C-c C-e buffer, C-g cancel): "))

  (it "names the REPL when the session has several connections"
    (let ((repl (generate-new-buffer " *cider-repl foo*")))
      (unwind-protect
          (progn
            (spy-on 'cider-repls :and-return-value (list repl 'repl-b))
            (expect (cider-need-input--prompt repl)
                    :to-equal (format "Stdin for %s (C-c C-d EOF, C-c C-f file, C-c C-e buffer, C-g cancel): "
                                      (buffer-name repl))))
        (kill-buffer repl)))))

(describe "cider-need-input"
  :var (repl)
  (before-each
    (setq repl (generate-new-buffer " *repl*"))
    (spy-on 'cider-current-repl :and-return-value repl)
    (spy-on 'cider-repls :and-return-value (list repl))
    (spy-on 'nrepl-request:stdin)
    (spy-on 'cider-interrupt-repl))
  (after-each
    (when (buffer-live-p repl) (kill-buffer repl)))

  (it "sends the entered line, newline-terminated, to the blocked REPL"
    (spy-on 'read-from-minibuffer :and-return-value "hello")
    (with-temp-buffer
      (cider-need-input (current-buffer)))
    (expect 'nrepl-request:stdin :to-have-been-called)
    (expect (car (spy-calls-args-for 'nrepl-request:stdin 0)) :to-equal "hello\n")
    (expect 'cider-interrupt-repl :not :to-have-been-called))

  (it "sends EOF (an empty string) when end-of-input is requested"
    ;; simulate C-c C-d: `cider-need-input-send-eof' sets the action mid-read
    (spy-on 'read-from-minibuffer :and-call-fake
            (lambda (&rest _) (setq cider-need-input--action 'eof) ""))
    (with-temp-buffer
      (cider-need-input (current-buffer)))
    ;; an empty string, not "\n" - that is what nREPL turns into EOF
    (expect (car (spy-calls-args-for 'nrepl-request:stdin 0)) :to-equal "")
    (expect 'cider-interrupt-repl :not :to-have-been-called))

  (it "interrupts the evaluation when the prompt is cancelled"
    (spy-on 'read-from-minibuffer :and-call-fake (lambda (&rest _) (signal 'quit nil)))
    (with-temp-buffer
      (cider-need-input (current-buffer)))
    (expect 'cider-interrupt-repl :to-have-been-called-with repl)
    (expect 'nrepl-request:stdin :not :to-have-been-called))

  (it "keeps a history of its own"
    (spy-on 'read-from-minibuffer :and-return-value "hello")
    (with-temp-buffer
      (cider-need-input (current-buffer)))
    (expect (nth 4 (spy-calls-args-for 'read-from-minibuffer 0))
            :to-be 'cider-stdin-history))

  (it "sends a file when one is asked for, and the end of the input with it"
    (let ((file (make-temp-file "cider-stdin")))
      (unwind-protect
          (progn
            (with-temp-file file (insert "one\ntwo"))
            (spy-on 'read-file-name :and-return-value file)
            (spy-on 'message)
            (spy-on 'read-from-minibuffer :and-call-fake
                    (lambda (&rest _) (setq cider-need-input--action '(file . nil)) ""))
            (with-temp-buffer
              (cider-need-input (current-buffer)))
            (expect (mapcar #'car (spy-calls-all-args 'nrepl-request:stdin))
                    :to-equal '("one\ntwo\n"))
            (spy-on 'read-from-minibuffer :and-call-fake
                    (lambda (&rest _) (setq cider-need-input--action '(file . t)) ""))
            (with-temp-buffer
              (cider-need-input (current-buffer)))
            (expect (mapcar #'car (spy-calls-all-args 'nrepl-request:stdin))
                    :to-equal '("one\ntwo\n" "one\ntwo\n" "")))
        (delete-file file))))

  (it "opens the buffer to write the input in when asked to"
    (spy-on 'cider-stdin-edit)
    (spy-on 'read-from-minibuffer :and-call-fake
            (lambda (&rest _) (setq cider-need-input--action 'edit) ""))
    (with-temp-buffer
      (cider-need-input (current-buffer) '(dict "id" "42")))
    (expect 'cider-stdin-edit :to-have-been-called-with repl "42" t)
    (expect 'nrepl-request:stdin :not :to-have-been-called))

  (it "comes back to the prompt when the file prompt is quit"
    (let ((actions (list '(file . nil) nil)))
      (spy-on 'read-file-name :and-call-fake (lambda (&rest _) (signal 'quit nil)))
      (spy-on 'read-from-minibuffer :and-call-fake
              (lambda (&rest _) (setq cider-need-input--action (pop actions)) "line"))
      (with-temp-buffer
        (cider-need-input (current-buffer)))
      (expect 'read-from-minibuffer :to-have-been-called-times 2)
      (expect (mapcar #'car (spy-calls-all-args 'nrepl-request:stdin))
              :to-equal '("line\n"))
      (expect 'cider-interrupt-repl :not :to-have-been-called)))

  (it "comes back to the prompt when a directory is picked for a file"
    (let ((actions (list '(file . nil) nil)))
      (spy-on 'read-file-name :and-return-value temporary-file-directory)
      (spy-on 'message)
      (spy-on 'sit-for)
      (spy-on 'read-from-minibuffer :and-call-fake
              (lambda (&rest _) (setq cider-need-input--action (pop actions)) "line"))
      (with-temp-buffer
        (cider-need-input (current-buffer)))
      (expect 'read-from-minibuffer :to-have-been-called-times 2)
      (expect (mapcar #'car (spy-calls-all-args 'nrepl-request:stdin))
              :to-equal '("line\n"))))

  (it "has the keys for a file and for the buffer in its prompt"
    (let (map)
      (spy-on 'read-from-minibuffer :and-call-fake
              (lambda (_prompt _initial keymap &rest _) (setq map keymap) ""))
      (with-temp-buffer
        (cider-need-input (current-buffer)))
      (expect (lookup-key map (kbd "C-c C-f")) :to-be 'cider-need-input-send-file)
      (expect (lookup-key map (kbd "C-c C-e")) :to-be 'cider-need-input-edit)
      (expect (lookup-key map (kbd "C-c C-d")) :to-be 'cider-need-input-send-eof))))

(describe "cider-need-input-edit"
  (it "refuses for an evaluation that a command waits on"
    (spy-on 'exit-minibuffer)
    (let ((nrepl-sync-request-needs-input t))
      (expect (cider-need-input-edit) :to-throw 'user-error))
    (expect 'exit-minibuffer :not :to-have-been-called)))

(describe "cider-stdin-send-file"
  :var (repl file)
  (before-each
    (setq repl (generate-new-buffer " *repl-file*")
          file (make-temp-file "cider-stdin"))
    (with-current-buffer repl
      (setq nrepl-pending-requests (make-hash-table :test 'equal))
      (puthash "42" #'ignore nrepl-pending-requests))
    (spy-on 'read-file-name :and-return-value file)
    (spy-on 'message)
    (spy-on 'nrepl-request:stdin)
    (spy-on 'cider-stdin-handler :and-return-value #'ignore))
  (after-each
    (kill-buffer repl)
    (delete-file file))

  (it "doesn't send to an evaluation that's done by the time the file is picked"
    (with-temp-file file (insert "one\n"))
    (expect (cider-stdin-send-file repl nil "41") :to-throw 'user-error)
    (expect 'nrepl-request:stdin :not :to-have-been-called)
    (cider-stdin-send-file repl nil "42")
    (expect 'nrepl-request:stdin :to-have-been-called-times 1))

  (it "doesn't take an empty file for input, unless it's the whole input"
    (expect (cider-stdin-send-file repl nil "42") :to-throw 'user-error)
    (expect 'nrepl-request:stdin :not :to-have-been-called)
    (cider-stdin-send-file repl t "42")
    (expect (mapcar #'car (spy-calls-all-args 'nrepl-request:stdin))
            :to-equal '(""))))

(describe "the commands of the stdin prompt"
  (before-each
    (spy-on 'exit-minibuffer))

  (it "leave it to send a file, with the end of the input or without"
    (let ((cider-need-input--action nil))
      (cider-need-input-send-file)
      (expect cider-need-input--action :to-equal '(file . nil))
      (cider-need-input-send-file '(4))
      (expect cider-need-input--action :to-equal '(file . (4)))
      (expect 'exit-minibuffer :to-have-been-called-times 2)))

  (it "leave it to write the input in a buffer"
    (let ((cider-need-input--action nil))
      (cider-need-input-edit)
      (expect cider-need-input--action :to-be 'edit)
      (expect 'exit-minibuffer :to-have-been-called))))

(describe "cider-stdin-send"
  (before-each
    (spy-on 'nrepl-request:stdin)
    (spy-on 'cider-stdin-handler :and-return-value #'ignore))

  (it "doesn't send an empty text, which would end the input"
    (cider-stdin-send 'repl "")
    (expect 'nrepl-request:stdin :not :to-have-been-called))

  (it "ends the input after the text when asked to"
    (cider-stdin-send 'repl "abc" t)
    (expect (mapcar #'car (spy-calls-all-args 'nrepl-request:stdin))
            :to-equal '("abc" ""))))

(describe "the buffer to write the input of an evaluation in"
  :var (repl)
  (before-each
    (setq repl (generate-new-buffer " *repl-edit*"))
    (with-current-buffer repl
      (setq nrepl-pending-requests (make-hash-table :test 'equal))
      (puthash "42" #'ignore nrepl-pending-requests))
    (spy-on 'nrepl-request:stdin)
    (spy-on 'nrepl-request:interrupt)
    (spy-on 'cider-stdin-handler :and-return-value #'ignore)
    (spy-on 'cider-interrupt-handler :and-return-value #'ignore))
  (after-each
    (kill-buffer repl)
    (when (get-buffer "*cider-stdin*")
      (kill-buffer "*cider-stdin*")))

  (it "sends its text with a final newline"
    (save-window-excursion
      (cider-stdin-edit repl)
      (insert "one\ntwo")
      (cider-stdin-edit-send))
    (expect (spy-calls-all-args 'nrepl-request:stdin)
            :to-equal `(("one\ntwo\n" ignore ,repl))))

  (it "ends the input after its text when asked to"
    (save-window-excursion
      (cider-stdin-edit repl)
      (insert "one\ntwo")
      (cider-stdin-edit-send t))
    (expect (mapcar #'car (spy-calls-all-args 'nrepl-request:stdin))
            :to-equal '("one\ntwo\n" "")))

  (it "keeps the text for the next time"
    (save-window-excursion
      (cider-stdin-edit repl)
      (insert "one")
      (cider-stdin-edit-send)
      (cider-stdin-edit repl)
      (expect (buffer-string) :to-equal "one")))

  (it "doesn't send to an evaluation that's done"
    (save-window-excursion
      (cider-stdin-edit repl "41")
      (insert "one")
      (expect (cider-stdin-edit-send) :to-throw 'user-error))
    (expect 'nrepl-request:stdin :not :to-have-been-called))

  (it "doesn't take an empty text for sent"
    (save-window-excursion
      (cider-stdin-edit repl "42" t)
      (expect (cider-stdin-edit-send) :to-throw 'user-error)
      (expect cider-stdin-edit--interrupt-on-cancel :to-be t))
    (expect 'nrepl-request:stdin :not :to-have-been-called))

  (it "interrupts the evaluation it was for when taken over for another"
    (with-current-buffer repl
      (puthash "43" #'ignore nrepl-pending-requests))
    (save-window-excursion
      (cider-stdin-edit repl "42" t)
      (cider-stdin-edit repl "43" t)
      (expect 'nrepl-request:interrupt :to-have-been-called-with "42" #'ignore repl)
      (expect 'nrepl-request:interrupt :to-have-been-called-times 1)
      ;; asking again for the same evaluation changes nothing
      (cider-stdin-edit repl "43" t)
      (expect 'nrepl-request:interrupt :to-have-been-called-times 1)))

  (it "keeps what it's for when the major mode changes"
    (save-window-excursion
      (cider-stdin-edit repl "42" t)
      (fundamental-mode)
      (expect cider-stdin-edit--repl :to-be repl)
      (expect cider-stdin-edit--request-id :to-equal "42")))

  (it "interrupts an evaluation with nowhere else to read from when killed"
    (save-window-excursion
      (cider-stdin-edit repl "42" t)
      (kill-buffer))
    (expect 'nrepl-request:interrupt :to-have-been-called-with "42" #'ignore repl))

  (it "interrupts an evaluation with nowhere else to read from on cancel"
    (save-window-excursion
      (cider-stdin-edit repl "42" t)
      (cider-stdin-edit-cancel))
    (expect 'nrepl-request:interrupt :to-have-been-called-with "42" #'ignore repl)
    (expect 'nrepl-request:stdin :not :to-have-been-called))

  (it "leaves the evaluation of a REPL alone on cancel"
    (save-window-excursion
      (cider-stdin-edit repl "42")
      (cider-stdin-edit-cancel))
    (expect 'nrepl-request:interrupt :not :to-have-been-called)))

(describe "cider--connection-for-session"
  (it "finds the connection buffer whose session matches"
    (let ((a (generate-new-buffer " *repl-a*"))
          (b (generate-new-buffer " *repl-b*")))
      (unwind-protect
          (progn
            (with-current-buffer a (setq-local nrepl-session "sess-a"))
            (with-current-buffer b (setq-local nrepl-tooling-session "tool-b"))
            (expect (cider--connection-for-session "sess-a") :to-be a)
            (expect (cider--connection-for-session "tool-b") :to-be b)
            (expect (cider--connection-for-session "nope") :to-be nil)
            (expect (cider--connection-for-session nil) :to-be nil))
        (kill-buffer a)
        (kill-buffer b)))))

(describe "cider-need-input session routing"
  :var (conn)
  (before-each
    (setq conn (generate-new-buffer " *repl-s1*"))
    (with-current-buffer conn (setq-local nrepl-session "s1"))
    (spy-on 'cider-repls :and-return-value (list conn))
    (spy-on 'nrepl-request:stdin)
    (spy-on 'nrepl-request:interrupt)
    (spy-on 'cider-interrupt-repl)
    (spy-on 'cider-interrupt-handler :and-return-value #'ignore))
  (after-each
    (when (buffer-live-p conn) (kill-buffer conn)))

  (it "doesn't prompt again for an evaluation that ended at the file prompt"
    (with-current-buffer conn
      (setq nrepl-pending-requests (make-hash-table :test 'equal))
      (puthash "42" #'ignore nrepl-pending-requests))
    (spy-on 'message)
    (spy-on 'sit-for)
    (spy-on 'read-file-name :and-call-fake
            (lambda (&rest _)
              (remhash "42" (buffer-local-value 'nrepl-pending-requests conn))
              temporary-file-directory))
    (spy-on 'read-from-minibuffer :and-call-fake
            (lambda (&rest _) (setq cider-need-input--action '(file . nil)) ""))
    (with-temp-buffer
      (cider-need-input (current-buffer) '(dict "session" "s1" "id" "42")))
    (expect 'read-from-minibuffer :to-have-been-called-times 1)
    (expect 'nrepl-request:stdin :not :to-have-been-called))

  (it "sends stdin to the connection named by the response session"
    (spy-on 'read-from-minibuffer :and-return-value "hi")
    (with-temp-buffer
      (cider-need-input (current-buffer) '(dict "session" "s1" "id" "42")))
    (expect 'nrepl-request:stdin :to-have-been-called)
    ;; third arg is the connection - the one matching the session, not
    ;; whatever `cider-current-repl' would resolve to
    (expect (nth 2 (spy-calls-args-for 'nrepl-request:stdin 0)) :to-be conn))

  (it "interrupts only the blocked evaluation, by id, on cancel"
    (spy-on 'read-from-minibuffer :and-call-fake (lambda (&rest _) (signal 'quit nil)))
    (with-temp-buffer
      (cider-need-input (current-buffer) '(dict "session" "s1" "id" "42")))
    (expect 'nrepl-request:interrupt :to-have-been-called-with "42" #'ignore conn)
    (expect 'cider-interrupt-repl :not :to-have-been-called)))

(describe "cider--asking-for-input"
  :var (seen)
  (before-each
    (setq seen nil)
    (spy-on 'cider-need-input))

  (it "passes on a response that doesn't ask for input"
    (funcall (cider--asking-for-input (lambda (r) (push r seen)) (current-buffer))
             '(dict "id" "1" "out" "x"))
    (expect seen :to-equal '((dict "id" "1" "out" "x")))
    (expect 'cider-need-input :not :to-have-been-called))

  (it "asks for the input, on behalf of the buffer the request came from"
    (with-temp-buffer
      (let ((origin (current-buffer)))
        (funcall (cider--asking-for-input (lambda (r) (push r seen)) origin)
                 (nrepl-dict "id" "1" "session" "s" "status" '("need-input")))
        (expect 'cider-need-input :to-have-been-called-times 1)
        (expect (car (spy-calls-args-for 'cider-need-input 0)) :to-be origin)
        (expect (nrepl-dict-get (cadr (spy-calls-args-for 'cider-need-input 0)) "id")
                :to-equal "1"))))

  (it "asks even when the callback fails"
    (expect (funcall (cider--asking-for-input (lambda (_) (error "Boom")) (current-buffer))
                     (nrepl-dict "id" "1" "status" '("need-input")))
            :to-throw 'error)
    (expect 'cider-need-input :to-have-been-called-times 1))

  (it "keeps the status from a callback that would ask a second time"
    (funcall (cider--asking-for-input
              (cider-make-eval-handler :buffer (current-buffer))
              (current-buffer))
             (nrepl-dict "id" "1" "status" '("need-input")))
    (expect 'cider-need-input :to-have-been-called-times 1))

  (it "wraps the callback of a request, but not on the tooling session"
    (let (callbacks)
      (spy-on 'nrepl-send-request :and-call-fake
              (lambda (_request callback &rest _) (push callback callbacks) "1"))
      (spy-on 'cider--eval-fallback-code :and-return-value nil)
      (spy-on 'cider--resolve-op-in-request :and-call-fake (lambda (request _) request))
      (cider-nrepl-send-request '("op" "cider/test") #'ignore 'conn)
      (cider-nrepl-send-request '("op" "eval") #'ignore 'conn t)
      (expect (cadr callbacks) :not :to-be #'ignore)
      (expect (car callbacks) :to-be #'ignore))))

(describe "cider-stdin-source"
  :var (repl source)
  (before-each
    (setq repl (generate-new-buffer " *repl-s2*")
          source (generate-new-buffer " *source*"))
    (with-current-buffer repl (setq-local nrepl-session "s2"))
    (spy-on 'cider-repls :and-return-value (list repl))
    (spy-on 'nrepl-request:stdin)
    (spy-on 'read-from-minibuffer :and-return-value "hi")
    (spy-on 'cider-repl-read-stdin))
  (after-each
    (kill-buffer repl)
    (kill-buffer source))

  (it "reads in the REPL for an evaluation sent from it"
    (cider-need-input repl '(dict "session" "s2" "id" "42"))
    (expect 'cider-repl-read-stdin :to-have-been-called-with repl "42" nil)
    (expect 'read-from-minibuffer :not :to-have-been-called))

  (it "reads at the minibuffer for an evaluation sent from another buffer"
    (cider-need-input source '(dict "session" "s2" "id" "42"))
    (expect 'cider-repl-read-stdin :not :to-have-been-called)
    (expect 'read-from-minibuffer :to-have-been-called))

  (it "reads in the REPL for any evaluation when set to `repl'"
    (let ((cider-stdin-source 'repl))
      (cider-need-input source '(dict "session" "s2" "id" "42")))
    (expect 'cider-repl-read-stdin :to-have-been-called-with repl "42" t))

  (it "reads at the minibuffer for any evaluation when set to `minibuffer'"
    (let ((cider-stdin-source 'minibuffer))
      (cider-need-input repl '(dict "session" "s2" "id" "42")))
    (expect 'cider-repl-read-stdin :not :to-have-been-called)
    (expect 'read-from-minibuffer :to-have-been-called))

  (it "reads in the REPL while an unrelated request is waited on"
    (let ((nrepl-ongoing-sync-request t))
      (cider-need-input repl '(dict "session" "s2" "id" "42")))
    (expect 'cider-repl-read-stdin :to-have-been-called))

  (it "reads at the minibuffer when the response names no request"
    (cider-need-input repl '(dict "session" "s2"))
    (expect 'cider-repl-read-stdin :not :to-have-been-called)
    (expect 'read-from-minibuffer :to-have-been-called))

  (it "reads at the minibuffer for an evaluation that a command waits on"
    (let ((cider-stdin-source 'repl)
          (nrepl-sync-request-needs-input t))
      (cider-need-input repl '(dict "session" "s2" "id" "42")))
    (expect 'cider-repl-read-stdin :not :to-have-been-called)
    (expect 'read-from-minibuffer :to-have-been-called)))

(describe "cider-need-input-send-eof"
  (it "leaves the prompt to end the input"
    (spy-on 'exit-minibuffer)
    (let ((cider-need-input--action nil))
      (cider-need-input-send-eof)
      (expect cider-need-input--action :to-be 'eof))
    (expect 'exit-minibuffer :to-have-been-called)))

(describe "eval fallbacks"
  :var (repl)
  (before-each
    (setq repl (generate-new-buffer " *fallback repl*"))
    (cider-register-eval-fallback
     "test/op" (lambda (request)
                 (format "(dict [(q \"echo\") (q %S)])" (cider-plist-get request "x"))))
    (cider-register-eval-fallback "test/input-op" (lambda (_request) "(dict [])")
                                  :in-ns t :fails-on-input t)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil))
  (after-each
    (remhash "test/op" cider--eval-fallbacks)
    (remhash "test/input-op" cider--eval-fallbacks)
    (kill-buffer repl))

  (describe "cider--eval-fallback-code"
    (it "wraps the code of the op's fallback in the prelude"
      (let ((code (cider--eval-fallback-code '("op" "test/op" "x" "1") repl)))
        (expect code :to-match (regexp-quote "(dict [(q \"echo\") (q \"1\")])"))
        (expect code :to-match "\\`(let \\[q ")))

    (it "is nil when the server supports the op"
      (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
      (expect (cider--eval-fallback-code '("op" "test/op") repl) :to-be nil))

    (it "is nil for an op without a fallback"
      (expect (cider--eval-fallback-code '("op" "test/other") repl) :to-be nil))

    (it "is nil once the fallback has failed on the connection"
      (with-current-buffer repl
        (setq-local cider--failed-eval-fallbacks '("test/op")))
      (expect (cider--eval-fallback-code '("op" "test/op") repl) :to-be nil))

    (it "is nil for a connection that's gone"
      (let ((dead (generate-new-buffer " *dead repl*")))
        (kill-buffer dead)
        (expect (cider--eval-fallback-code '("op" "test/op") dead) :to-be nil)))

    (it "is nil for a ClojureScript REPL hosted by a Clojure server"
      (with-current-buffer repl
        (setq-local cider-repl-type 'cljs))
      (spy-on 'cider-runtime :and-return-value 'clojure)
      (expect (cider--eval-fallback-code '("op" "test/op") repl) :to-be nil)
      (spy-on 'cider-runtime :and-return-value 'nbb)
      (expect (cider--eval-fallback-code '("op" "test/op") repl) :to-be-truthy)))

  (describe "cider-nrepl-op-available-p"
    (it "is non-nil for an op the server has, or that has a fallback"
      (expect (cider-nrepl-op-available-p "test/op" repl) :to-be-truthy)
      (expect (cider-nrepl-op-available-p "test/other" repl) :to-be nil)
      (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
      (expect (cider-nrepl-op-available-p "test/other" repl) :to-be-truthy)))

  (describe "cider--eval-fallback-response"
    (it "gives up on the fallback when the evaluation fails or returns junk"
      (dolist (response (list (nrepl-dict "status" '("eval-error"))
                              (nrepl-dict "status" '("error" "done"))
                              (nrepl-dict "ex" "class java.lang.Exception")
                              (nrepl-dict "value" "42")
                              (nrepl-dict "value" "(unbalanced")))
        (with-current-buffer repl
          (setq-local cider--failed-eval-fallbacks nil))
        (expect (cider--eval-fallback-response "test/op" repl response) :to-be nil)
        (expect (buffer-local-value 'cider--failed-eval-fallbacks repl)
                :to-equal '("test/op"))))

    (it "leaves the fallback alone on the responses that say nothing about it"
      (expect (cider--eval-fallback-response "test/op" repl (nrepl-dict "status" '("done")))
              :to-be nil)
      (expect (cider--eval-fallback-response "test/op" repl (nrepl-dict "out" "noise"))
              :to-be nil)
      (expect (buffer-local-value 'cider--failed-eval-fallbacks repl) :to-be nil))

    (it "doesn't give up on a fallback that fails on its input"
      (expect (cider--eval-fallback-response "test/input-op" repl
                                             (nrepl-dict "status" '("eval-error")))
              :to-be nil)
      (expect (buffer-local-value 'cider--failed-eval-fallbacks repl) :to-be nil)))

  (describe "cider-nrepl-sync-request"
    (it "answers with the dict the fallback's code evaluates to"
      (spy-on 'nrepl-sync-request:eval :and-return-value
              (nrepl-dict "value" (prin1-to-string "(dict \"echo\" \"1\")")
                          "status" '("done")))
      (let ((response (cider-nrepl-sync-request '("op" "test/op" "x" "1" "ns" "user")
                                                :connection repl)))
        (expect (nrepl-dict-get response "echo") :to-equal "1")
        (expect (nrepl-dict-get response "status") :to-equal '("done"))
        ;; evaluated in the tooling session, in its default namespace
        (expect (cddr (spy-calls-args-for 'nrepl-sync-request:eval 0))
                :to-equal '(nil tooling))))

    (it "evaluates in the request's namespace for a fallback that asks for it"
      (spy-on 'nrepl-sync-request:eval :and-return-value
              (nrepl-dict "value" (prin1-to-string "(dict)")))
      (cider-nrepl-sync-request '("op" "test/input-op" "ns" "demo.core") :connection repl)
      (expect (cddr (spy-calls-args-for 'nrepl-sync-request:eval 0))
              :to-equal '("demo.core" tooling)))

    (it "reports the error of a fallback that fails on its input"
      (spy-on 'nrepl-sync-request:eval :and-return-value
              (nrepl-dict "err" "Syntax error macroexpanding let\n"
                          "status" '("eval-error" "done")))
      (expect (cider-nrepl-sync-request '("op" "test/input-op") :connection repl)
              :to-throw 'user-error '("Syntax error macroexpanding let"))
      (expect (buffer-local-value 'cider--failed-eval-fallbacks repl) :to-be nil))

    (it "keeps the status the fallback reports"
      (spy-on 'nrepl-sync-request:eval :and-return-value
              (nrepl-dict "value" (prin1-to-string "(dict \"status\" (\"some-error\"))")))
      (expect (nrepl-dict-get (cider-nrepl-sync-request '("op" "test/op") :connection repl)
                              "status")
              :to-equal '("some-error" "done")))

    (it "gives up on a fallback that fails, and reports the op as unsupported"
      (spy-on 'nrepl-sync-request:eval :and-return-value
              (nrepl-dict "err" "boom" "status" '("eval-error" "done")))
      (expect (cider-nrepl-sync-request '("op" "test/op") :connection repl)
              :to-throw 'user-error)
      (expect (buffer-local-value 'cider--failed-eval-fallbacks repl)
              :to-equal '("test/op")))

    (it "doesn't blame the fallback for a namespace that isn't loaded"
      (spy-on 'nrepl-sync-request:eval :and-return-value
              (nrepl-dict "status" '("namespace-not-found" "error" "done")))
      (expect (cider-nrepl-sync-request '("op" "test/op" "ns" "nope") :connection repl)
              :to-throw 'user-error)
      (expect (buffer-local-value 'cider--failed-eval-fallbacks repl) :to-be nil))

    (it "doesn't give up on a fallback that fails on its input"
      (expect (cider--eval-fallback-response "test/input-op" repl
                                             (nrepl-dict "status" '("eval-error")))
              :to-be nil)
      (expect (buffer-local-value 'cider--failed-eval-fallbacks repl) :to-be nil)))

  (describe "cider-nrepl-send-request"
    (it "passes the callback the fallback's dict, then the final status"
      (let (handler responses)
        (spy-on 'nrepl-send-eval-request :and-call-fake
                (lambda (_code callback &rest _) (setq handler callback) "7"))
        (cider-nrepl-send-request '("op" "test/op" "x" "1")
                                  (lambda (response) (push response responses))
                                  repl)
        (funcall handler (nrepl-dict "id" "7" "value" (prin1-to-string "(dict \"echo\" \"1\")")))
        (funcall handler (nrepl-dict "id" "7" "status" '("done")))
        (expect (nrepl-dict-get (cadr responses) "echo") :to-equal "1")
        (expect (nrepl-dict-get (cadr responses) "id") :to-equal "7")
        (expect (nrepl-dict-get (car responses) "status") :to-equal '("done"))))

    (it "keeps the final status that comes along with the value"
      (let (handler responses)
        (spy-on 'nrepl-send-eval-request :and-call-fake
                (lambda (_code callback &rest _) (setq handler callback) "7"))
        (cider-nrepl-send-request '("op" "test/op" "x" "1")
                                  (lambda (response) (push response responses))
                                  repl)
        (funcall handler (nrepl-dict "id" "7" "status" '("done")
                                     "value" (prin1-to-string "(dict \"echo\" \"1\")")))
        (expect (length responses) :to-equal 1)
        (expect (nrepl-dict-get (car responses) "echo") :to-equal "1")
        (expect (nrepl-dict-get (car responses) "status") :to-equal '("done"))))))

(describe "the eval fallbacks' code"
  (it "looks a symbol up in the namespace of the request"
    (let ((code (cider--eval-fallback:lookup '("op" "lookup" "sym" "str/join" "ns" "my.ns"))))
      (expect code :to-match (regexp-quote "sym (symbol \"str/join\")"))
      (expect code :to-match (regexp-quote "(find-ns (symbol \"my.ns\"))"))))

  (it "passes what's at point as a string, as it needn't be readable"
    (let* ((sym "a\"b)")
           (code (cider--eval-fallback:lookup (list "op" "lookup" "sym" sym "ns" "user"))))
      (expect code :to-match (regexp-quote (format "sym (symbol %S)" sym)))))

  (it "leaves a line and a column numbers, for the commands that jump to them"
    (expect (cider--eval-fallback:lookup '("op" "lookup" "sym" "str" "ns" "user"))
            :to-match (regexp-quote "(if (integer? x) (str x) (q x))"))
    ;; which is how they come out of the response
    (let ((response (nrepl-dict "value" (prin1-to-string "(dict \"info\" (dict \"line\" 3 \"name\" \"str\"))"))))
      (expect (nrepl-dict-get (nrepl-dict-get (cider--eval-fallback-response "lookup" nil response)
                                              "info")
                              "line")
              :to-equal 3)))

  (it "has code for a lookup that names no symbol or namespace"
    (expect (cider--eval-fallback:lookup '("op" "lookup"))
            :to-match (regexp-quote "sym (symbol \"\")")))

  (it "expands with the expander the request asks for"
    (expect (cider--eval-fallback:macroexpand '("expander" "macroexpand" "code" "(a)"))
            :to-match (regexp-quote "expand macroexpand]"))
    (expect (cider--eval-fallback:macroexpand '("expander" "macroexpand-all" "code" "(a)"))
            :to-match (regexp-quote "expand (resolve 'clojure.walk/macroexpand-all)]")))

  (it "asks for the state of the namespaces the request names"
    (let ((code (cider--eval-fallback:get-state
                 '("namespaces" ("user" "demo.core") "core-ns" "cljs.core"))))
      (expect code :to-match (regexp-quote "(keep (comp find-ns symbol) [\"user\" \"demo.core\"])"))
      (expect code :to-match (regexp-quote "(if true (assoc nss core-name core)"))
      (expect code :to-match
              (regexp-quote "(if (core? n) \"cljs.core\" (ns-name n))")))
    (expect (cider--eval-fallback:get-state '("namespaces" ("user") "core-ns" "clojure.core"
                                              "skip-core" t))
            :to-match (regexp-quote "(if false (assoc nss core-name core)")))

  (it "undefines a qualified symbol in the namespace it names"
    (let ((code (cider--eval-fallback:undef '("ns" "demo.core" "sym" "str/join"))))
      (expect code :to-match
              (regexp-quote "target (when n (or (get (ns-aliases n) 'str) (find-ns 'str)))"))
      (expect code :to-match (regexp-quote "(ns-unmap target 'join)"))
      (expect code :to-match (regexp-quote "(q \"str/join\")")))
    (let ((code (cider--eval-fallback:undef '("ns" "demo.core" "sym" "/"))))
      (expect code :to-match (regexp-quote "target n"))
      (expect code :to-match (regexp-quote "(ns-unmap target '/)"))))

  (it "locates a namespace by the file of its vars, skipping REPL placeholders"
    (let ((code (cider--eval-fallback:ns-path '("ns" "demo.core"))))
      (expect code :to-match (regexp-quote "n (find-ns 'demo.core)"))
      (expect code :to-match (regexp-quote "(not= f \"NO_SOURCE_PATH\")"))
      (expect code :to-match (regexp-quote "(re-find #\"^[^<*]\" f)"))
      ;; the classpath lookup is optional, as only some runtimes have it
      (expect code :to-match (regexp-quote "(resolve 'clojure.java.io/resource)"))))

  (it "lists the private vars when the request has a var query"
    (expect (cider--eval-fallback:ns-vars-with-meta '("ns" "demo.core"))
            :to-match "vars (if false")
    (expect (cider--eval-fallback:ns-vars-with-meta
             (list "ns" "demo.core" "var-query" (nrepl-dict "private?" "t")))
            :to-match "vars (if true"))

  (it "passes the namespaces to leave out of the list as regexps"
    (expect (cider--eval-fallback:ns-list '("exclude-regexps" ("^cider\\." "^nrepl")))
            :to-match (regexp-quote "excluded [\"^cider\\\\.\" \"^nrepl\"]"))))
