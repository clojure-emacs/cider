;;; cider-ns-tests.el  -*- lexical-binding: t; -*-

;; Copyright © 2019-2026 Bozhidar Batsov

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
(require 'cider-ns)
(require 'cider-mode) ; for `cider-ns-menu--refresh'
(require 'cider-test-utils "test/utils/cider-test-utils")

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider-ns-refresh"
  (it "raises a user error if cider is not connected"
    (spy-on 'cider-connected-p :and-return-value nil)
    (expect (cider-ns-refresh) :to-throw 'user-error)))

(describe "cider-ns-refresh's request"
  :var (request)
  (before-each
    (spy-on 'cider-map-repls :and-call-fake (lambda (_which f) (funcall f 'conn)))
    (spy-on 'cider-ns-refresh--save-modified-buffers)
    (spy-on 'cider-nrepl-sync-request)
    (spy-on 'cider-nrepl-send-request
            :and-call-fake (lambda (req &rest _) (setq request req))))
  (after-each
    (when-let* ((b (get-buffer cider-ns-refresh-log-buffer))) (kill-buffer b)))

  (it "asks for a plain reload"
    (cider-ns-refresh)
    (expect request :to-equal '("op" "cider.clj-reload/reload")))

  (it "sends clear with the reload, not as an op before it"
    (let ((cider-ns-refresh-before-fn "user/stop"))
      (cider-ns-refresh 'clear)
      (expect request :to-equal '("op" "cider.clj-reload/reload"
                                  "clear" "true"
                                  "before" "user/stop"))
      (expect 'cider-nrepl-sync-request :not :to-have-been-called)))

  (it "combines all with clear"
    (cider-ns-refresh '(refresh-all clear))
    (expect request :to-equal '("op" "cider.clj-reload/reload-all" "clear" "true"))))

(defvar cider-ns-tests--sample-file-url
  "file:test/cider_ns_tests.clj")

(defvar cider-ns-tests--sample-causes
  `((dict "class" "clojure.lang.Compiler$CompilerException" "column" 0 "compile-like" "false" "data" "{:clojure.error/phase :read-source,
 :clojure.error/line 23,
 :clojure.error/column 0,
 :clojure.error/source \"gpml/handler/chat.clj\"}" "file" "gpml/handler/chat.clj" "file-url" ,cider-ns-tests--sample-file-url "line" 23 "location"
 (dict "clojure.error/column" 0 "clojure.error/line" 23 "clojure.error/phase" "read-source" "clojure.error/source" "gpml/handler/chat.clj")
 "message" "Syntax error reading source at (gpml/handler/chat.clj:23:0)." "path" "gpml/handler/chat.clj" "phase" "read-source" "stacktrace"
 ((dict "class" "clojure.lang.Compiler" "file" "Compiler.java" "file-url" nil "flags"
        ("tooling" "java")
        "line" 7643 "method" "load" "name" "clojure.lang.Compiler/load" "type" "java")
  (dict "class" "clojure.lang.RT" "file" "RT.java" "file-url" nil "flags"
        ("tooling" "java")
        "line" 381 "method" "loadResourceScript" "name" "clojure.lang.RT/loadResourceScript" "type" "java")
  (dict "class" "clojure.lang.RT" "file" "RT.java" "file-url" nil "flags"
        ("dup" "tooling" "java")
        "line" 372 "method" "loadResourceScript" "name" "clojure.lang.RT/loadResourceScript" "type" "java")
  (dict "class" "clojure.lang.RT" "file" "RT.java" "file-url" nil "flags"
        ("tooling" "java")
        "line" 459 "method" "load" "name" "clojure.lang.RT/load" "type" "java")
  (dict "class" "clojure.lang.RT" "file" "RT.java" "file-url" nil "flags"
        ("dup" "tooling" "java")
        "line" 424 "method" "load" "name" "clojure.lang.RT/load" "type" "java")
  (dict "class" "clojure.core$load$fn__6924" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("clj")
        "fn" "load/fn" "line" 6167 "method" "invoke" "name" "clojure.core$load$fn__6924/invoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load")
  (dict "class" "clojure.core$load" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("clj")
        "fn" "load" "line" 6166 "method" "invokeStatic" "name" "clojure.core$load/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load")
  (dict "class" "clojure.core$load" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("clj")
        "fn" "load" "line" 6150 "method" "doInvoke" "name" "clojure.core$load/doInvoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load")
  (dict "class" "clojure.lang.RestFn" "file" "RestFn.java" "file-url" nil "flags"
        ("tooling" "java")
        "line" 411 "method" "invoke" "name" "clojure.lang.RestFn/invoke" "type" "java")
  (dict "class" "clojure.core$load_one" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("clj")
        "fn" "load-one" "line" 5939 "method" "invokeStatic" "name" "clojure.core$load_one/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-one")
  (dict "class" "clojure.core$load_one" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("clj")
        "fn" "load-one" "line" 5934 "method" "invoke" "name" "clojure.core$load_one/invoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-one")
  (dict "class" "clojure.core$load_lib$fn__6866" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("clj")
        "fn" "load-lib/fn" "line" 5981 "method" "invoke" "name" "clojure.core$load_lib$fn__6866/invoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-lib")
  (dict "class" "clojure.core$load_lib" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("clj")
        "fn" "load-lib" "line" 5980 "method" "invokeStatic" "name" "clojure.core$load_lib/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-lib")
  (dict "class" "clojure.core$load_lib" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("clj")
        "fn" "load-lib" "line" 5959 "method" "doInvoke" "name" "clojure.core$load_lib/doInvoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-lib")
  (dict "class" "clojure.lang.RestFn" "file" "RestFn.java" "file-url" nil "flags"
        ("tooling" "java")
        "line" 145 "method" "applyTo" "name" "clojure.lang.RestFn/applyTo" "type" "java")
  (dict "class" "clojure.core$apply" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("tooling" "clj")
        "fn" "apply" "line" 669 "method" "invokeStatic" "name" "clojure.core$apply/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/apply")
  (dict "class" "clojure.core$load_libs" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("clj")
        "fn" "load-libs" "line" 6022 "method" "invokeStatic" "name" "clojure.core$load_libs/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-libs")
  (dict "class" "clojure.core$load_libs" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("clj")
        "fn" "load-libs" "line" 6006 "method" "doInvoke" "name" "clojure.core$load_libs/doInvoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-libs")
  (dict "class" "clojure.lang.RestFn" "file" "RestFn.java" "file-url" nil "flags"
        ("tooling" "java")
        "line" 140 "method" "applyTo" "name" "clojure.lang.RestFn/applyTo" "type" "java")
  (dict "class" "clojure.core$apply" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("tooling" "clj")
        "fn" "apply" "line" 669 "method" "invokeStatic" "name" "clojure.core$apply/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/apply")
  (dict "class" "clojure.core$require" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("clj")
        "fn" "require" "line" 6044 "method" "invokeStatic" "name" "clojure.core$require/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/require")
  (dict "class" "clojure.core$require" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
        ("dup" "clj")
        "fn" "require" "line" 6044 "method" "doInvoke" "name" "clojure.core$require/doInvoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/require")
  (dict "class" "clojure.lang.RestFn" "file" "RestFn.java" "file-url" nil "flags"
        ("tooling" "java")
        "line" 424 "method" "invoke" "name" "clojure.lang.RestFn/invoke" "type" "java")))
    (dict "class" "java.lang.RuntimeException" "compile-like" "false" "message" "Invalid token: :::a" "phase" nil "stacktrace"
          ((dict "class" "clojure.lang.Util" "file" "Util.java" "file-url" nil "flags"
                 ("java")
                 "line" 221 "method" "runtimeException" "name" "clojure.lang.Util/runtimeException" "type" "java")
           (dict "class" "clojure.lang.LispReader" "file" "LispReader.java" "file-url" nil "flags"
                 ("java")
                 "line" 412 "method" "interpretToken" "name" "clojure.lang.LispReader/interpretToken" "type" "java")
           (dict "class" "clojure.lang.LispReader" "file" "LispReader.java" "file-url" nil "flags"
                 ("java")
                 "line" 305 "method" "read" "name" "clojure.lang.LispReader/read" "type" "java")
           (dict "class" "clojure.lang.LispReader" "file" "LispReader.java" "file-url" nil "flags"
                 ("dup" "java")
                 "line" 216 "method" "read" "name" "clojure.lang.LispReader/read" "type" "java")
           (dict "class" "clojure.lang.Compiler" "file" "Compiler.java" "file-url" nil "flags"
                 ("tooling" "java")
                 "line" 7631 "method" "load" "name" "clojure.lang.Compiler/load" "type" "java")
           (dict "class" "clojure.lang.RT" "file" "RT.java" "file-url" nil "flags"
                 ("tooling" "java")
                 "line" 381 "method" "loadResourceScript" "name" "clojure.lang.RT/loadResourceScript" "type" "java")
           (dict "class" "clojure.lang.RT" "file" "RT.java" "file-url" nil "flags"
                 ("dup" "tooling" "java")
                 "line" 372 "method" "loadResourceScript" "name" "clojure.lang.RT/loadResourceScript" "type" "java")
           (dict "class" "clojure.lang.RT" "file" "RT.java" "file-url" nil "flags"
                 ("tooling" "java")
                 "line" 459 "method" "load" "name" "clojure.lang.RT/load" "type" "java")
           (dict "class" "clojure.lang.RT" "file" "RT.java" "file-url" nil "flags"
                 ("dup" "tooling" "java")
                 "line" 424 "method" "load" "name" "clojure.lang.RT/load" "type" "java")
           (dict "class" "clojure.core$load$fn__6924" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("clj")
                 "fn" "load/fn" "line" 6167 "method" "invoke" "name" "clojure.core$load$fn__6924/invoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load")
           (dict "class" "clojure.core$load" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("clj")
                 "fn" "load" "line" 6166 "method" "invokeStatic" "name" "clojure.core$load/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load")
           (dict "class" "clojure.core$load" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("clj")
                 "fn" "load" "line" 6150 "method" "doInvoke" "name" "clojure.core$load/doInvoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load")
           (dict "class" "clojure.lang.RestFn" "file" "RestFn.java" "file-url" nil "flags"
                 ("tooling" "java")
                 "line" 411 "method" "invoke" "name" "clojure.lang.RestFn/invoke" "type" "java")
           (dict "class" "clojure.core$load_one" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("clj")
                 "fn" "load-one" "line" 5939 "method" "invokeStatic" "name" "clojure.core$load_one/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-one")
           (dict "class" "clojure.core$load_one" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("clj")
                 "fn" "load-one" "line" 5934 "method" "invoke" "name" "clojure.core$load_one/invoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-one")
           (dict "class" "clojure.core$load_lib$fn__6866" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("clj")
                 "fn" "load-lib/fn" "line" 5981 "method" "invoke" "name" "clojure.core$load_lib$fn__6866/invoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-lib")
           (dict "class" "clojure.core$load_lib" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("clj")
                 "fn" "load-lib" "line" 5980 "method" "invokeStatic" "name" "clojure.core$load_lib/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-lib")
           (dict "class" "clojure.core$load_lib" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("clj")
                 "fn" "load-lib" "line" 5959 "method" "doInvoke" "name" "clojure.core$load_lib/doInvoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-lib")
           (dict "class" "clojure.lang.RestFn" "file" "RestFn.java" "file-url" nil "flags"
                 ("tooling" "java")
                 "line" 145 "method" "applyTo" "name" "clojure.lang.RestFn/applyTo" "type" "java")
           (dict "class" "clojure.core$apply" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("tooling" "clj")
                 "fn" "apply" "line" 669 "method" "invokeStatic" "name" "clojure.core$apply/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/apply")
           (dict "class" "clojure.core$load_libs" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("clj")
                 "fn" "load-libs" "line" 6022 "method" "invokeStatic" "name" "clojure.core$load_libs/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-libs")
           (dict "class" "clojure.core$load_libs" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("clj")
                 "fn" "load-libs" "line" 6006 "method" "doInvoke" "name" "clojure.core$load_libs/doInvoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/load-libs")
           (dict "class" "clojure.lang.RestFn" "file" "RestFn.java" "file-url" nil "flags"
                 ("tooling" "java")
                 "line" 140 "method" "applyTo" "name" "clojure.lang.RestFn/applyTo" "type" "java")
           (dict "class" "clojure.core$apply" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("tooling" "clj")
                 "fn" "apply" "line" 669 "method" "invokeStatic" "name" "clojure.core$apply/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/apply")
           (dict "class" "clojure.core$require" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("clj")
                 "fn" "require" "line" 6044 "method" "invokeStatic" "name" "clojure.core$require/invokeStatic" "ns" "clojure.core" "type" "clj" "var" "clojure.core/require")
           (dict "class" "clojure.core$require" "file" "core.clj" "file-url" "jar:file:/Users/vemv/.m2/repository/org/clojure/clojure/1.12.900/clojure-1.12.900.jar!/clojure/core.clj" "flags"
                 ("dup" "clj")
                 "fn" "require" "line" 6044 "method" "doInvoke" "name" "clojure.core$require/doInvoke" "ns" "clojure.core" "type" "clj" "var" "clojure.core/require")
           (dict "class" "clojure.lang.RestFn" "file" "RestFn.java" "file-url" nil "flags"
                 ("tooling" "java")
                 "line" 424 "method" "invoke" "name" "clojure.lang.RestFn/invoke" "type" "java") ))))

(describe "cider-ns--present-error"
  (it "Works without throwing errors"
    (with-clojure-buffer ""
      (cider-ns--present-error cider-ns-tests--sample-causes)
      (when-let ((b (get-buffer "*cider-error*"))) ;; Clean it up for other tests
        (kill-buffer b)))))

(describe "cider-ns--mark-reloaded"
  (it "resyncs an unmodified buffer whose namespace was reloaded"
    (spy-on 'cider--mark-loaded)
    (with-clojure-buffer "(ns foo)"
      (set-buffer-modified-p nil)
      (cider-ns--mark-reloaded '("foo"))
      (expect 'cider--mark-loaded :to-have-been-called)))
  (it "skips a buffer whose namespace was not reloaded"
    (spy-on 'cider--mark-loaded)
    (with-clojure-buffer "(ns bar)"
      (set-buffer-modified-p nil)
      (cider-ns--mark-reloaded '("foo"))
      (expect 'cider--mark-loaded :not :to-have-been-called)))
  (it "skips a buffer with unsaved edits (out of sync with what was reloaded)"
    (spy-on 'cider--mark-loaded)
    (with-clojure-buffer "(ns foo)"
      (set-buffer-modified-p t)
      (cider-ns--mark-reloaded '("foo"))
      (expect 'cider--mark-loaded :not :to-have-been-called))))

;; Bound dynamically, as `:var' would make it lexical and hide the default.
(defvar cider-ns-code-reload-tool)

(describe "cider-ns--reload-op"
  (it "reloads with clj-reload by default"
    (expect (default-value 'cider-ns-code-reload-tool) :to-be 'clj-reload)
    (expect (cider-ns--reload-op "reload") :to-equal "cider.clj-reload/reload")
    (expect (cider-ns--reload-op "reload-all") :to-equal "cider.clj-reload/reload-all"))
  (it "uses the refresh ops for tools.namespace"
    (let ((cider-ns-code-reload-tool 'tools.namespace))
      (expect (cider-ns--reload-op "reload-all") :to-equal "cider/refresh-all"))))

(describe "cider-ns-refresh--handle-response"
  :var (log)
  (before-each
    (spy-on 'cider-ns--mark-reloaded)
    (spy-on 'message)
    (setq log (cider-make-popup-buffer cider-ns-refresh-log-buffer
                                       #'cider-ns-refresh-log-mode)))
  (after-each (kill-buffer log))

  (it "marks what clj-reload says it loaded, which comes once it's done"
    (let ((cell (list nil)))
      (cider-ns-refresh--handle-response (nrepl-dict "loaded" '("foo") "unloaded" '("foo")) log cell)
      (cider-ns-refresh--handle-response (nrepl-dict "status" '("ok")) log cell)
      (expect 'cider-ns--mark-reloaded :to-have-been-called-with '("foo"))
      (expect (with-current-buffer log (buffer-string)) :to-match "Reloaded (foo)\n")))

  (it "marks what tools.namespace loaded, not all it set out to"
    (let ((cell (list nil)))
      (cider-ns-refresh--handle-response (nrepl-dict "reloading" '("foo" "bar")) log cell)
      (cider-ns-refresh--handle-response (nrepl-dict "loaded" '("foo") "unloaded" '("bar" "foo")) log cell)
      (expect (car cell) :to-equal '("foo"))
      (expect (with-current-buffer log (buffer-string)) :not :to-match "Reloaded (foo)")))

  (it "keeps to what `reloading' said with a middleware that doesn't send `loaded'"
    (let ((cell (list nil)))
      (cider-ns-refresh--handle-response (nrepl-dict "reloading" '("foo")) log cell)
      (cider-ns-refresh--handle-response (nrepl-dict "status" '("ok")) log cell)
      (expect 'cider-ns--mark-reloaded :to-have-been-called-with '("foo"))))

  (it "puts each of clj-reload's progress lines on a line of its own"
    (cider-ns-refresh--handle-response (nrepl-dict "progress" "Reloading 1 namespaces...") log)
    (cider-ns-refresh--handle-response (nrepl-dict "progress" "Reloaded 1 namespaces in 5 ms") log)
    (expect (with-current-buffer log (buffer-string))
            :to-equal "Reloading 1 namespaces...\nReloaded 1 namespaces in 5 ms\n")))

(describe "cider-ns--reload-callback"
  (it "resyncs the namespace once evaluation finishes without error"
    (spy-on 'cider-interactive-eval-handler :and-return-value #'ignore)
    (spy-on 'cider-ns--mark-reloaded)
    (let ((cb (cider-ns--reload-callback "foo")))
      (funcall cb (nrepl-dict "status" '("done")))
      (expect 'cider-ns--mark-reloaded :to-have-been-called-with '("foo"))))
  (it "does not resync when evaluation errored"
    (spy-on 'cider-interactive-eval-handler :and-return-value #'ignore)
    (spy-on 'cider-ns--mark-reloaded)
    (let ((cb (cider-ns--reload-callback "foo")))
      (funcall cb (nrepl-dict "status" '("eval-error")))
      (funcall cb (nrepl-dict "status" '("done")))
      (expect 'cider-ns--mark-reloaded :not :to-have-been-called))))

(describe "cider-ns-refresh-log-mode"
  (it "binds the refresh keys to cider-ns-refresh (#2798)"
    (expect (lookup-key cider-ns-refresh-log-mode-map (kbd "r"))
            :to-equal 'cider-ns-refresh)
    (expect (lookup-key cider-ns-refresh-log-mode-map (kbd "g"))
            :to-equal 'cider-ns-refresh)
    (expect (lookup-key cider-ns-refresh-log-mode-map (kbd "C-c M-n r"))
            :to-equal 'cider-ns-refresh))
  (it "provides a menu (#2798)"
    (expect (lookup-key cider-ns-refresh-log-mode-map [menu-bar]) :to-be-truthy)))

(describe "cider-ns-menu--refresh"
  (before-each (spy-on 'cider-ns-refresh))

  (it "translates the menu switches into a list of refresh modes"
    (cider-ns-menu--refresh '("--all" "--inhibit-fns"))
    (expect 'cider-ns-refresh :to-have-been-called-with '(refresh-all inhibit-fns)))

  (it "passes clear on its own"
    (cider-ns-menu--refresh '("--clear"))
    (expect 'cider-ns-refresh :to-have-been-called-with '(clear)))

  (it "passes nil for a plain smart reload when no switches are set"
    (cider-ns-menu--refresh nil)
    (expect 'cider-ns-refresh :to-have-been-called-with nil))

  (it "passes a prefix argument on as cider-ns-refresh reads it"
    (let ((current-prefix-arg '(4)))
      (cider-ns-menu--refresh nil))
    (expect 'cider-ns-refresh :to-have-been-called-with '(4))
    (let ((current-prefix-arg '(16)))
      (cider-ns-menu--refresh '("--inhibit-fns")))
    (expect 'cider-ns-refresh :to-have-been-called-with '(inhibit-fns 16))))

(describe "cider-ns-add-require"
  :var (cider-ns-edit-actions)

  (before-each
    (setq cider-ns-edit-actions '(sort))
    (spy-on 'cider-connected-p :and-return-value nil))

  (it "adds a :require clause when there's none"
    (with-clojure-buffer "(ns foo.bar)\n\n(defn x [] |1)"
      (cider-ns-add-require "clojure.string" "str")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :as str]))\n\n(defn x [] 1)")))

  (it "puts a new :require clause before the :import clause"
    (with-clojure-buffer "(ns foo.bar\n  \"Docs.\"\n  (:import java.util.Date))\n|"
      (cider-ns-add-require "clojure.string" "str")
      (expect (buffer-string) :to-equal
              (concat "(ns foo.bar\n  \"Docs.\"\n"
                      "  (:require [clojure.string :as str])\n"
                      "  (:import java.util.Date))\n"))))

  (it "adds to the :require clause and keeps it sorted"
    (with-clojure-buffer "(ns foo.bar\n  (:require [clojure.set :as set]\n            [zebra.core :as z]))\n|"
      (cider-ns-add-require "clojure.string" "str")
      (expect (buffer-string) :to-equal
              (concat "(ns foo.bar\n"
                      "  (:require [clojure.set :as set]\n"
                      "            [clojure.string :as str]\n"
                      "            [zebra.core :as z]))\n"))))

  (it "leaves a comment trailing the last libspec on its line"
    (with-clojure-buffer "(ns foo.bar\n  (:require\n   [clojure.set :as set] ; sets\n   ))\n|"
      (cider-ns-add-require "clojure.string" "str")
      (expect (buffer-string) :to-equal
              (concat "(ns foo.bar\n  (:require\n"
                      "   [clojure.set :as set] ; sets\n"
                      "   [clojure.string :as str]\n"
                      "   ))\n"))))

  (it "fills an empty :require clause"
    (with-clojure-buffer "(ns foo.bar\n  (:require))\n|"
      (cider-ns-add-require "clojure.string" "str")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :as str]))\n")))

  (it "requires the namespace without an alias when there's none"
    (with-clojure-buffer "(ns foo.bar\n  (:require [clojure.set :as set]))\n|"
      (cider-ns-add-require "clojure.string")
      (expect (buffer-string) :to-equal
              (concat "(ns foo.bar\n"
                      "  (:require [clojure.set :as set]\n"
                      "            clojure.string))\n"))))

  (it "leaves the ns form alone when the namespace is already required"
    (dolist (case '(("[clojure.string :as str]" "str")
                    ("clojure.string" nil)
                    ("(clojure.string :refer [join])" nil)))
      (let ((contents (format "(ns foo.bar\n  (:require %s))\n" (car case))))
        (with-clojure-buffer contents
          (spy-on 'cider-ns-edit--sort)
          (spy-on 'message)
          (cider-ns-add-require "clojure.string" (cadr case))
          (expect 'message :to-have-been-called-with
                  "%s is already required: %s" "clojure.string" (car case))
          (expect (buffer-string) :to-equal contents)
          (expect 'cider-ns-edit--sort :not :to-have-been-called)))))

  (it "signals an error for a second alias"
    (let ((contents "(ns foo.bar\n  (:require [clojure.string :as string]))\n"))
      (with-clojure-buffer contents
        (expect (cider-ns-add-require "clojure.string" "str")
                :to-throw 'user-error '("clojure.string is already required as string"))
        (expect (buffer-string) :to-equal contents))))

  (it "adds the alias to a libspec that has none"
    (dolist (case '(("clojure.string" . "[clojure.string :as str]")
                    ("(clojure.string)" . "(clojure.string :as str)")
                    ("[clojure.string :refer [join]]" . "[clojure.string :as str :refer [join]]")))
      (with-clojure-buffer (format "(ns foo.bar\n  (:require %s))\n" (car case))
        (spy-on 'message)
        (cider-ns-add-require "clojure.string" "str")
        (expect 'message :to-have-been-called-with
                "Updated the ns form: %s" (cdr case))
        (expect (buffer-string) :to-equal
                (format "(ns foo.bar\n  (:require %s))\n" (cdr case))))))

  (it "ignores what's discarded with #_"
    (with-clojure-buffer (concat "#_(ns old.one)\n"
                                 "(ns foo.bar\n"
                                 "  #_(:require [old.dep :as od])\n"
                                 "  (:require [a.b :as b]\n"
                                 "            #_[clojure.string :as str]))\n|")
      (setq cider-ns-edit-actions nil)
      (cider-ns-add-require "clojure.string" "str")
      (expect (buffer-string) :to-equal
              (concat "#_(ns old.one)\n"
                      "(ns foo.bar\n"
                      "  #_(:require [old.dep :as od])\n"
                      "  (:require [a.b :as b]\n"
                      "            [clojure.string :as str]\n"
                      "            #_[clojure.string :as str]))\n"))))

  (it "keeps the new libspec inside the clause after a trailing comma"
    (with-clojure-buffer "(ns foo.bar\n  (:require [a.b :as b],))\n|"
      (cider-ns-add-require "c.d" "d")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [a.b :as b],\n            [c.d :as d]))\n")))

  (it "finds ns forms written in other ways"
    (dolist (ns-form '("(clojure.core/ns foo.bar)" "(ns ^:no-doc foo.bar)"
                       "(ns foo.bar\n  \"Not (:require [x.y]) really.\")"))
      (with-clojure-buffer (concat ns-form "\n|")
        (cider-ns-add-require "clojure.string" "str")
        (expect (buffer-string) :to-equal
                (concat (substring ns-form 0 -1)
                        "\n  (:require [clojure.string :as str]))\n")))))

  (it "doesn't look into reader conditionals"
    (with-clojure-buffer "(ns foo.bar\n  (:require #?(:clj [a.b :as b])))\n|"
      (setq cider-ns-edit-actions nil)
      (cider-ns-add-require "a.b" "b")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require #?(:clj [a.b :as b])\n            [a.b :as b]))\n")))

  (it "doesn't sort when told not to"
    (with-clojure-buffer "(ns foo.bar\n  (:require [zebra.core :as z]))\n|"
      (setq cider-ns-edit-actions nil)
      (cider-ns-add-require "clojure.string" "str")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [zebra.core :as z]\n            [clojure.string :as str]))\n")))

  (it "signals an error in a read-only buffer"
    (with-clojure-buffer "(ns foo.bar)\n"
      (setq buffer-read-only t)
      (expect (cider-ns-add-require "clojure.string" "str") :to-throw 'buffer-read-only)))

  (it "doesn't mistake :require-macros for :require"
    (with-clojure-buffer "(ns foo.bar\n  (:require-macros [clojure.string :as string]))\n|"
      (cider-ns-add-require "clojure.string" "str")
      (expect (buffer-string) :to-equal
              (concat "(ns foo.bar\n"
                      "  (:require-macros [clojure.string :as string])\n"
                      "  (:require [clojure.string :as str]))\n"))))

  (it "edits the ns form above point"
    (with-clojure-buffer "(ns a.one)\n\n(ns a.two)\n|"
      (cider-ns-add-require "clojure.string" "str")
      (expect (buffer-string) :to-equal
              "(ns a.one)\n\n(ns a.two\n  (:require [clojure.string :as str]))\n")))

  (it "edits the first ns form when there's none above point"
    (with-clojure-buffer "|\n(ns a.one)\n"
      (cider-ns-add-require "clojure.string" "str")
      (expect (buffer-string) :to-equal
              "\n(ns a.one\n  (:require [clojure.string :as str]))\n")))

  (it "keeps point on the code it was on"
    (with-clojure-buffer "(ns foo.bar)\n\n(defn x [] |1)"
      (cider-ns-add-require "clojure.string" "str")
      (expect (buffer-substring (point) (point-max)) :to-equal "1)")))

  (it "undoes the edit and the sort in one step"
    (with-clojure-buffer "(ns foo.bar\n  (:require [zebra.core :as z]))\n|"
      (buffer-enable-undo)
      (undo-boundary)
      ;; a boundary between the edit and the sort, which the command loop
      ;; could put there
      (let ((boundary (lambda (&rest _) (undo-boundary))))
        (advice-add 'cider-ns-edit--sort :before boundary)
        (unwind-protect
            (cider-ns-add-require "clojure.string" "str")
          (advice-remove 'cider-ns-edit--sort boundary)))
      (undo-boundary)
      (let ((last-command nil))
        (undo))
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [zebra.core :as z]))\n")))

  (it "signals an error when the buffer has no ns form"
    (with-clojure-buffer "(defn x [])"
      (expect (cider-ns-add-require "clojure.string" "str") :to-throw 'user-error)))

  (it "signals an error for an alias another namespace has"
    (dolist (ns-form '("(ns foo.bar\n  (:require [clojure.set :as str]))"
                       "(ns foo.bar\n  (:require [clojure.set :as-alias str]))"))
      (with-clojure-buffer (concat ns-form "\n|")
        (expect (cider-ns-add-require "clojure.string" "str")
                :to-throw 'user-error '("str is already the alias of clojure.set"))
        (expect (buffer-string) :to-equal (concat ns-form "\n")))))

  (it "signals an error for an alias a libspec in a reader conditional has"
    (dolist (ns-form '("(ns foo.bar\n  (:require #?(:clj [clojure.set :as str])))"
                       "(ns foo.bar\n  (:require #?@(:clj [[clojure.set :as str]])))"
                       "(ns foo.bar\n  #?(:clj (:require [clojure.set :as str])))"
                       "(ns foo.bar\n  (:require #?(:cljs [goog.string :as gs] :clj [clojure.set :as str])))"
                       "(ns foo.bar\n  (:require #?@(:clj [clojure.data [clojure.set :as str]])))"
                       "(ns foo.bar\n  (:require [a.b])\n  (:require [clojure.set :as str]))"))
      (with-clojure-buffer (concat ns-form "\n|")
        (expect (cider-ns-add-require "clojure.string" "str")
                :to-throw 'user-error '("str is already the alias of clojure.set"))
        (expect (buffer-string) :to-equal (concat ns-form "\n")))))

  (it "takes an alias a reader conditional gives the same namespace"
    (with-clojure-buffer "(ns foo.bar\n  (:require #?(:clj [clojure.string :as str])))\n|"
      (setq cider-ns-edit-actions nil)
      (cider-ns-add-require "clojure.string" "str")
      (expect (buffer-string) :to-equal
              (concat "(ns foo.bar\n  (:require #?(:clj [clojure.string :as str])\n"
                      "            [clojure.string :as str]))\n"))))

  (it "evaluates the edited ns form when connected"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-interactive-eval)
    (with-clojure-buffer "(ns a.one)\n\n(ns a.two)\n|"
      (setq cider-ns-edit-actions '(eval))
      (cider-ns-add-require "clojure.string" "str")
      (expect 'cider-interactive-eval :to-have-been-called-times 1)
      (expect (apply #'buffer-substring (nth 2 (spy-calls-args-for 'cider-interactive-eval 0)))
              :to-equal "(ns a.two\n  (:require [clojure.string :as str]))")))

  (it "keeps the value of the ns form out of the echo area"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-interactive-eval)
    (spy-on 'cider--display-interactive-eval-result)
    (with-clojure-buffer "(ns foo.bar)\n|"
      (setq cider-ns-edit-actions '(eval))
      (cider-ns-add-require "clojure.string" "str")
      (funcall (nth 1 (spy-calls-args-for 'cider-interactive-eval 0))
               (nrepl-dict "id" "1" "value" "nil"))
      (expect 'cider--display-interactive-eval-result :not :to-have-been-called)))

  (it "marks the ns form as evaluated once the evaluation is done"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'nrepl--mark-id-completed)
    (spy-on 'cider-interactive-eval)
    (spy-on 'cider--make-fringe-overlays-for-region)
    (with-clojure-buffer "(ns a.one)\n\n(ns a.two)\n|"
      (setq cider-ns-edit-actions '(eval))
      (cider-ns-add-require "clojure.string" "str")
      (funcall (nth 1 (spy-calls-args-for 'cider-interactive-eval 0))
               (nrepl-dict "id" "1" "status" '("done")))
      (expect (apply #'buffer-substring
                     (spy-calls-args-for 'cider--make-fringe-overlays-for-region 0))
              :to-equal "(ns a.two\n  (:require [clojure.string :as str]))")))

  (it "reports the errors of the evaluation"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'nrepl--mark-id-completed)
    (spy-on 'cider-interactive-eval)
    (spy-on 'cider-emit-interactive-eval-err-output)
    (spy-on 'cider-handle-compilation-errors)
    (spy-on 'cider-default-err-handler)
    (with-clojure-buffer "(ns foo.bar)\n|"
      (setq cider-ns-edit-actions '(eval))
      (cider-ns-add-require "clojure.string" "str")
      (let ((handler (nth 1 (spy-calls-args-for 'cider-interactive-eval 0))))
        (funcall handler (nrepl-dict "id" "1" "err" "Syntax error compiling"))
        (funcall handler (nrepl-dict "id" "1" "status" '("eval-error")))
        (funcall handler (nrepl-dict "id" "1" "status" '("done"))))
      (expect 'cider-handle-compilation-errors :to-have-been-called)
      (expect 'cider-default-err-handler :to-have-been-called)))

  (it "doesn't evaluate the ns form when not connected"
    (spy-on 'cider-interactive-eval)
    (with-clojure-buffer "(ns foo.bar)\n|"
      (setq cider-ns-edit-actions '(eval))
      (cider-ns-add-require "clojure.string" "str")
      (expect 'cider-interactive-eval :not :to-have-been-called)))

  (it "offers the REPL's namespaces and the last segment as the alias"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-sync-request:ns-list :and-return-value '("clojure.set" "clojure.string"))
    (spy-on 'completing-read :and-return-value "clojure.string")
    (spy-on 'read-string :and-return-value "string")
    (with-clojure-buffer "(ns foo.bar)\n|"
      (call-interactively #'cider-ns-add-require)
      (expect (cadr (spy-calls-args-for 'completing-read 0))
              :to-equal '("clojure.set" "clojure.string"))
      (expect (cadr (spy-calls-args-for 'read-string 0)) :to-equal "string")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :as string]))\n")))

  (it "reads the namespace without candidates when cider-nrepl is missing"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (spy-on 'cider-sync-request:ns-list)
    (spy-on 'completing-read :and-return-value "clojure.string")
    (spy-on 'read-string :and-return-value "str")
    (with-clojure-buffer "(ns foo.bar)\n|"
      (call-interactively #'cider-ns-add-require)
      (expect 'cider-sync-request:ns-list :not :to-have-been-called)
      (expect (cadr (spy-calls-args-for 'completing-read 0)) :to-be nil)))

  (it "doesn't prompt for an alias without a namespace"
    (spy-on 'completing-read :and-return-value " ")
    (spy-on 'read-string)
    (with-clojure-buffer "(ns foo.bar)\n|"
      (expect (call-interactively #'cider-ns-add-require) :to-throw 'user-error)
      (expect 'read-string :not :to-have-been-called)))

  (it "requires without an alias when the alias prompt is cleared"
    (spy-on 'completing-read :and-return-value "clojure.string")
    (spy-on 'read-string :and-return-value "  ")
    (with-clojure-buffer "(ns foo.bar)\n|"
      (call-interactively #'cider-ns-add-require)
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require clojure.string))\n"))))

(describe "cider-ns-add-import"
  :var (cider-ns-edit-actions)

  (before-each
    (setq cider-ns-edit-actions '(sort))
    (spy-on 'cider-connected-p :and-return-value nil))

  (it "adds an :import clause when there's none"
    (with-clojure-buffer "(ns foo.bar\n  (:require [a.b :as b]))\n|"
      (cider-ns-add-import "java.io.File")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [a.b :as b])\n  (:import java.io.File))\n")))

  (it "adds to the :import clause and keeps it sorted"
    (with-clojure-buffer "(ns foo.bar\n  (:import java.util.Date))\n|"
      (cider-ns-add-import "java.io.File")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:import java.io.File\n           java.util.Date))\n")))

  (it "adds the class to an import list for its package"
    (dolist (group '("(java.util Date List)" "[java.util Date List]"))
      (with-clojure-buffer (format "(ns foo.bar\n  (:import %s))\n" group)
        (cider-ns-add-import "java.util.Map")
        (expect (buffer-string) :to-equal
                (format "(ns foo.bar\n  (:import %s))\n"
                        (replace-regexp-in-string "List" "List Map" group))))))

  (it "leaves the ns form alone when the class is already imported"
    (dolist (import '("java.util.List" "(java.util Date List)" "[java.util List]"))
      (let ((contents (format "(ns foo.bar\n  (:import %s))\n" import)))
        (with-clojure-buffer contents
          (spy-on 'cider-ns-edit--sort)
          (cider-ns-add-import "java.util.List")
          (expect (buffer-string) :to-equal contents)
          (expect 'cider-ns-edit--sort :not :to-have-been-called)))))

  (it "doesn't join an import list that's discarded with #_"
    (with-clojure-buffer "(ns foo.bar\n  (:import #_(java.util Date) java.io.File))\n|"
      (setq cider-ns-edit-actions nil)
      (cider-ns-add-import "java.util.List")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:import #_(java.util Date) java.io.File\n           java.util.List))\n")))

  (it "signals an error for a class name that isn't fully qualified"
    (with-clojure-buffer "(ns foo.bar)\n"
      (expect (cider-ns-add-import "Date") :to-throw 'user-error)))

  (it "completes over the REPL's classes when connected"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'completing-read :and-return-value "java.io.File")
    (with-clojure-buffer "(ns foo.bar)\n|"
      (call-interactively #'cider-ns-add-import)
      (let ((pred (nth 2 (spy-calls-args-for 'completing-read 0))))
        (expect (funcall pred (propertize "java.io.File" 'type "class")) :to-be-truthy)
        (expect (funcall pred (propertize "java.io" 'type "namespace")) :not :to-be-truthy))
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:import java.io.File))\n")))

  (it "reads the class without completion when not connected"
    (spy-on 'read-string :and-return-value "java.io.File")
    (spy-on 'completing-read)
    (with-clojure-buffer "(ns foo.bar)\n|"
      (call-interactively #'cider-ns-add-import)
      (expect 'completing-read :not :to-have-been-called)
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:import java.io.File))\n"))))

(describe "cider-ns-add-missing"
  :var (cider-ns-edit-actions)

  (before-each
    (setq cider-ns-edit-actions '(sort))
    (spy-on 'cider-connected-p :and-return-value nil)
    (spy-on 'cider-current-repl :and-return-value 'a-repl)
    (spy-on 'nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-current-ns :and-return-value "foo.bar"))

  (it "refers an unqualified symbol"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "clojure.string" "type" "ns")))
    (spy-on 'message)
    (with-clojure-buffer "(ns foo.bar)\n|"
      (cider-ns-add-missing "join")
      (expect 'cider-sync-request:resolve-missing :to-have-been-called-with "join" "foo.bar")
      (expect 'message :to-have-been-called-with
              "Resolved %s with %s" "join" "[clojure.string :refer [join]]")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :refer [join]]))\n")))

  (it "adds the refer to the namespace's libspec"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "clojure.string" "type" "ns")))
    (dolist (case '(("[clojure.string :as str]" . "[clojure.string :as str :refer [join]]")
                    ("[clojure.string :refer [split]]" . "[clojure.string :refer [split join]]")
                    ("(clojure.string :refer ())" . "(clojure.string :refer (join))")
                    ("[clojure.string :refer [ ]]" . "[clojure.string :refer [join]]")
                    ("[clojure.string :refer [split] ; strings\n            ]"
                     . "[clojure.string :refer [split join] ; strings\n            ]")
                    ("clojure.string" . "[clojure.string :refer [join]]")))
      (with-clojure-buffer (format "(ns foo.bar\n  (:require %s))\n" (car case))
        (cider-ns-add-missing "join")
        (expect (buffer-string) :to-equal
                (format "(ns foo.bar\n  (:require %s))\n" (cdr case))))))

  (it "requires the namespace as the alias the symbol uses"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "clojure.string" "type" "ns")))
    (with-clojure-buffer "(ns foo.bar)\n|"
      (cider-ns-add-missing "str/join")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :as str]))\n")))

  (it "requires the namespace a fully qualified symbol names"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "clojure.string" "type" "ns")))
    (with-clojure-buffer "(ns foo.bar)\n|"
      (cider-ns-add-missing "clojure.string/join")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require clojure.string))\n")))

  (it "signals an error when the lookup fails"
    (spy-on 'cider-nrepl-sync-request
            :and-return-value (nrepl-dict "status" '("done" "cider/resolve-missing-error")
                                          "ex" "class java.lang.NullPointerException"))
    (with-clojure-buffer "(ns foo.bar)\n|"
      (expect (cider-ns-add-missing "join")
              :to-throw 'error
              '("Looking up join failed: class java.lang.NullPointerException"))))

  (it "signals an error when the namespace has another alias"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "clojure.string" "type" "ns")))
    (let ((contents "(ns foo.bar\n  (:require [clojure.string :as string]))\n"))
      (with-clojure-buffer contents
        (expect (cider-ns-add-missing "str/join")
                :to-throw 'user-error '("clojure.string is already required as string"))
        (expect (buffer-string) :to-equal contents))))

  (it "goes by the names :rename leaves referred"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "clojure.string" "type" "ns")))
    (with-clojure-buffer "(ns foo.bar\n  (:require [clojure.set :refer [join] :rename {join set-join}]))\n|"
      (setq cider-ns-edit-actions nil)
      (cider-ns-add-missing "join")
      (expect (buffer-string) :to-equal
              (concat "(ns foo.bar\n"
                      "  (:require [clojure.set :refer [join] :rename {join set-join}]\n"
                      "            [clojure.string :refer [join]]))\n")))
    (let ((contents "(ns foo.bar\n  (:require [clojure.set :refer [union] :rename {union join}]))\n"))
      (with-clojure-buffer contents
        (expect (cider-ns-add-missing "join")
                :to-throw 'user-error '("join is already referred from clojure.set"))
        (expect (buffer-string) :to-equal contents))))

  (it "signals an error when another namespace refers the name"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "clojure.string" "type" "ns")))
    (let ((contents "(ns foo.bar\n  (:require [clojure.set :refer [join]]))\n"))
      (with-clojure-buffer contents
        (expect (cider-ns-add-missing "join")
                :to-throw 'user-error '("join is already referred from clojure.set"))
        (expect (buffer-string) :to-equal contents))))

  (it "imports a class"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "java.util.Date" "type" "class")))
    (with-clojure-buffer "(ns foo.bar)\n|"
      (cider-ns-add-missing "Date")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:import java.util.Date))\n")))

  (it "requires the namespace that defines a type and imports the type"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "my_app.core.Thing"
                                                "type" "type"
                                                "ns" "my-app.core")))
    (spy-on 'message)
    (with-clojure-buffer "(ns foo.bar)\n|"
      (cider-ns-add-missing "Thing")
      (expect 'message :to-have-been-called-with
              "Resolved %s with %s" "Thing" "my-app.core and my_app.core.Thing")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require my-app.core)\n  (:import my_app.core.Thing))\n")))

  (it "asks which candidate to add, showing their types"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "java.sql.Date" "type" "class")
                                    (nrepl-dict "name" "java.util.Date" "type" "class")))
    (spy-on 'completing-read :and-return-value "java.sql.Date")
    (with-clojure-buffer "(ns foo.bar)\n|"
      (cider-ns-add-missing "Date")
      (let* ((collection (nth 1 (spy-calls-args-for 'completing-read 0)))
             (annotate (alist-get 'annotation-function
                                  (cdr (funcall collection "" nil 'metadata)))))
        (expect (all-completions "" collection) :to-equal '("java.sql.Date" "java.util.Date"))
        (expect (funcall annotate "java.util.Date") :to-equal " class"))
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:import java.sql.Date))\n")))

  (it "shows the namespace that defines a type"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "a.Thing" "type" "class")
                                    (nrepl-dict "name" "b_c.Thing" "type" "type" "ns" "b-c")))
    (spy-on 'completing-read :and-return-value "a.Thing")
    (with-clojure-buffer "(ns foo.bar)\n|"
      (cider-ns-add-missing "Thing")
      (let* ((collection (nth 1 (spy-calls-args-for 'completing-read 0)))
             (annotate (alist-get 'annotation-function
                                  (cdr (funcall collection "" nil 'metadata)))))
        (expect (funcall annotate "b_c.Thing") :to-equal " type (b-c)"))))

  (it "signals an error when nothing gets chosen"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "java.sql.Date" "type" "class")
                                    (nrepl-dict "name" "java.util.Date" "type" "class")))
    (spy-on 'completing-read :and-return-value "")
    (with-clojure-buffer "(ns foo.bar)\n|"
      (expect (cider-ns-add-missing "Date") :to-throw 'user-error)
      (expect (buffer-string) :to-equal "(ns foo.bar)\n")))

  (it "doesn't ask when there's one candidate"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "java.util.Date" "type" "class")))
    (spy-on 'completing-read)
    (with-clojure-buffer "(ns foo.bar)\n|"
      (cider-ns-add-missing "Date")
      (expect 'completing-read :not :to-have-been-called)))

  (it "signals an error when nothing provides the symbol"
    (spy-on 'cider-sync-request:resolve-missing :and-return-value nil)
    (with-clojure-buffer "(ns foo.bar)\n|"
      (expect (cider-ns-add-missing "nope") :to-throw 'user-error)
      (expect (buffer-string) :to-equal "(ns foo.bar)\n")))

  (it "signals an error when cider-nrepl doesn't have cider/resolve-missing"
    ;; refactor-nrepl's resolve-missing would answer in another format
    (spy-on 'nrepl-op-supported-p :and-return-value nil)
    (spy-on 'cider-nrepl-sync-request)
    (with-clojure-buffer "(ns foo.bar)\n|"
      (expect (cider-ns-add-missing "join") :to-throw 'user-error)
      (expect 'cider-nrepl-sync-request :not :to-have-been-called)))

  (it "signals an error for a keyword that needs no require"
    (spy-on 'cider-sync-request:resolve-missing)
    (dolist (keyword '(":clojure.string/join" ":join" "::join"))
      (with-clojure-buffer "(ns foo.bar)\n|"
        (expect (cider-ns-add-missing keyword) :to-throw 'user-error)
        (expect (buffer-string) :to-equal "(ns foo.bar)\n")))
    (expect 'cider-sync-request:resolve-missing :not :to-have-been-called))

  (it "requires the namespace the alias of an auto-resolved keyword stands for (#4222)"
    (spy-on 'cider-sync-request:resolve-missing)
    (spy-on 'message)
    (with-clojure-buffer "(ns foo.bar)\n|"
      (cider-ns-add-missing "::str/join")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :as str]))\n")
      (expect 'message :to-have-been-called-with
              "Added %s to the ns form" "[clojure.string :as str]"))
    (expect 'cider-sync-request:resolve-missing :not :to-have-been-called))

  (it "requires the alias of an auto-resolved keyword typed up to the slash"
    (with-clojure-buffer "(ns foo.bar)\n|"
      (cider-ns-add-missing "::str/")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :as str]))\n")))

  (it "requires an auto-resolved keyword's alias in a narrowed buffer"
    (with-clojure-buffer "(ns foo.bar)\n\n(defn f [] |::str/x)\n"
      (narrow-to-defun)
      (cider-ns-add-missing "::str/x")
      (widen)
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :as str]))\n\n(defn f [] ::str/x)\n")))

  (it "asks which namespace an auto-resolved keyword's alias stands for"
    (spy-on 'cider-ns-edit--alias-candidates
            :and-return-value (list (nrepl-dict "ns" "myapp.config" "source" "project" "count" 3)
                                    (nrepl-dict "ns" "other.config" "source" "project" "count" 1)))
    (spy-on 'completing-read :and-return-value "myapp.config")
    (with-clojure-buffer "(ns foo.bar)\n|"
      (cider-ns-add-missing "::config/aero")
      (expect 'completing-read :to-have-been-called)
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [myapp.config :as config]))\n")))

  (it "adds nothing for an auto-resolved keyword whose alias the ns form has"
    (spy-on 'cider-ns-edit--alias-candidates)
    (spy-on 'message)
    (let ((contents "(ns foo.bar\n  (:require #?(:clj [myapp.config :as config])))\n"))
      (with-clojure-buffer contents
        (cider-ns-add-missing "::config/aero")
        (expect (buffer-string) :to-equal contents)))
    (expect 'cider-ns-edit--alias-candidates :not :to-have-been-called)
    (expect 'message :to-have-been-called-with
            "Nothing to add for %s, the ns form has the alias %s" "::config/aero" "config"))

  (it "signals an error when nothing stands for an auto-resolved keyword's alias"
    (spy-on 'cider-ns-edit--alias-candidates :and-return-value nil)
    (with-clojure-buffer "(ns foo.bar)\n|"
      (expect (cider-ns-add-missing "::nope/x")
              :to-throw 'user-error '("Found no namespace for the alias nope"))))

  (it "signals an error for a refer a libspec in a reader conditional has"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "clojure.string" "type" "ns")))
    (let ((contents "(ns foo.bar\n  (:require #?(:clj [clojure.set :refer [join]])))\n"))
      (with-clojure-buffer contents
        (expect (cider-ns-add-missing "join")
                :to-throw 'user-error '("join is already referred from clojure.set"))
        (expect (buffer-string) :to-equal contents))))

  (it "adds a libspec next to one that only has :as-alias"
    ;; :as-alias doesn't load the namespace, so a refer there would fail
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "a.b" "type" "ns")))
    (with-clojure-buffer "(ns foo.bar\n  (:require [a.b :as-alias b]))\n|"
      (setq cider-ns-edit-actions nil)
      (cider-ns-add-missing "thing")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [a.b :as-alias b]\n            [a.b :refer [thing]]))\n")))

  (it "resolves the symbol at point"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "java.util.Date" "type" "class")))
    (with-clojure-buffer "(ns foo.bar)\n\n(defn now [] (|Date.))"
      (call-interactively #'cider-ns-add-missing)
      (expect 'cider-sync-request:resolve-missing :to-have-been-called-with "Date" "foo.bar")))

  (it "reads the symbol when there's none at point"
    (spy-on 'cider-sync-request:resolve-missing
            :and-return-value (list (nrepl-dict "name" "clojure.string" "type" "ns")))
    (spy-on 'read-string :and-return-value "join")
    (with-clojure-buffer "(ns foo.bar)\n\n|\n"
      (call-interactively #'cider-ns-add-missing)
      (expect 'cider-sync-request:resolve-missing :to-have-been-called-with "join" "foo.bar"))))

(describe "cider-ns-edit--delete-elements"
  (it "keeps the layout of what stays"
    (dolist (case '(;; a line of its own goes, a comment trailing it with it
                    ("(:require\n [a]\n [b]\n [c])" (1) "(:require\n [b]\n [c])")
                    ("(:require\n [a] ; for a\n [b])" (1) "(:require\n [b])")
                    ;; a comment above the next element stays with it
                    ("(:require\n [a]\n ;; for b\n [b])" (1) "(:require\n ;; for b\n [b])")
                    ;; the next element takes the place of the first
                    ("(:require [a :as a]\n          [b :as b])" (1) "(:require [b :as b])")
                    ;; the last element takes the blanks before it
                    ("(:require [a :as a]\n          [b :as b])" (2) "(:require [a :as a])")
                    ("[a b c d]" (1 2) "[a d]")
                    ("[a b c]" (2 1) "[a]")
                    ("[a b c d]" (0 2) "[b d]")
                    ("[a, b, c]" (1) "[a, c]")
                    ("[a\n b]" (0) "[b]")
                    ;; one that ends a line other elements start stays apart
                    ("(:require\n [a] [b]\n [c])" (2) "(:require\n [a]\n [c])")
                    ;; what's before the last element stays
                    ("(:require [a] ; for a\n          [b])" (2) "(:require [a] ; for a\n          )")
                    ("(:require [a]\n #_[x]\n [b])" (2) "(:require [a]\n #_[x])")
                    ("(java.util Date #_Foo List)" (2) "(java.util Date #_Foo)")
                    ("(:require [a]\n ;; for b\n [b])" (1) "(:require\n ;; for b\n [b])")
                    ;; the last element's comment goes with it
                    ("(:require [a]\n [b] ; for b\n )" (2) "(:require [a]\n )")))
      (with-clojure-buffer (car case)
        (cider-ns-edit--delete-elements (point-min) (cadr case))
        (expect (buffer-string) :to-equal (caddr case))))))

(describe "cider-ns-clean"
  :var (cider-ns-edit-actions)

  (before-each
    (setq cider-ns-edit-actions nil)
    (spy-on 'message))

  (it "removes what the REPL says goes unused, and leaves the rest as it's written"
    (spy-on 'cider-sync-request:clean-ns
            :and-return-value
            (nrepl-dict "libspecs" (list (nrepl-dict "ns" "clojure.set" "clause" "require" "remove" "true")
                                         (nrepl-dict "ns" "clojure.string" "clause" "require"
                                                     "as" "str" "refer" '("split")))
                        "imports" '("java.util.List" "java.io.File")))
    (with-clojure-buffer (concat "(ns foo.bar\n"
                                 "  (:require [clojure.set :as set]\n"
                                 "            [clojure.string :as str :refer [join split]]\n"
                                 "            [clojure.walk :as walk]) ; walking\n"
                                 "  (:import (java.util Date List)\n"
                                 "           java.io.File))\n"
                                 "|")
      (cider-ns-clean t)
      (expect (buffer-string) :to-equal
              (concat "(ns foo.bar\n"
                      "  (:require [clojure.string :refer [join]]\n"
                      "            [clojure.walk :as walk]) ; walking\n"
                      "  (:import (java.util Date)))\n"))
      (expect 'message :to-have-been-called-with
              "Removed %s from the ns form"
              "clojure.set, :as str, split, java.util.List and java.io.File")))

  (it "removes a clause with nothing left in it"
    (spy-on 'cider-sync-request:clean-ns
            :and-return-value
            (nrepl-dict "libspecs" (list (nrepl-dict "ns" "clojure.set" "clause" "require" "remove" "true"))
                        "imports" '("java.io.File")))
    (with-clojure-buffer "(ns foo.bar\n  \"Docs.\"\n  (:require [clojure.set :as set])\n  (:import java.io.File))\n|"
      (cider-ns-clean t)
      (expect (buffer-string) :to-equal "(ns foo.bar\n  \"Docs.\")\n")))

  (it "removes the parts of a libspec"
    (dolist (case '(("[clojure.string :as str :refer [join]]" ("refer" ("join")) "[clojure.string :as str]")
                    ("[clojure.string :refer [join split] :as str]" ("as" "str") "[clojure.string :refer [join split]]")
                    ("[foo.spec :as foo :as-alias spec]" ("as-alias" "spec") "[foo.spec :as foo]")
                    ("[foo.core :refer-macros [a b] :include-macros true]" ("refer-macros" ("a"))
                     "[foo.core :refer-macros [b] :include-macros true]")
                    ("[clojure.string :as str\n             :refer [join\n                     split]]"
                     ("refer" ("join")) "[clojure.string :as str\n             :refer [split]]")))
      (spy-on 'cider-sync-request:clean-ns
              :and-return-value
              (nrepl-dict "libspecs" (list (apply #'nrepl-dict "ns" (car (split-string (substring (car case) 1)))
                                                  "clause" "require" (cadr case)))))
      (with-clojure-buffer (format "(ns foo.bar\n  (:require %s))\n|" (car case))
        (cider-ns-clean t)
        (expect (buffer-string) :to-equal (format "(ns foo.bar\n  (:require %s))\n" (caddr case))))))

  (it "keeps a clause with a comment left in it, and one it didn't touch"
    (spy-on 'cider-sync-request:clean-ns
            :and-return-value
            (nrepl-dict "libspecs" (list (nrepl-dict "ns" "clojure.set" "clause" "require" "remove" "true"))))
    (with-clojure-buffer "(ns foo.bar\n  (:require\n   ;; [old.thing :as old]\n   [clojure.set :as set])\n  (:require-macros))\n|"
      (cider-ns-clean t)
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require\n   ;; [old.thing :as old]\n   )\n  (:require-macros))\n")))

  (it "says only what it removed"
    (spy-on 'cider-sync-request:clean-ns
            :and-return-value
            (nrepl-dict "libspecs" (list (nrepl-dict "ns" "foo.spec" "clause" "require" "as" "f"
                                                     "refer" '("x")))))
    (with-clojure-buffer "(ns foo.bar\n  (:require [foo.spec :as-alias fs]))\n|"
      (cider-ns-clean t)
      (expect (buffer-string) :to-equal "(ns foo.bar\n  (:require [foo.spec :as-alias fs]))\n")
      (expect 'message :to-have-been-called-with "Nothing to clean in the ns form")))

  (it "finds a JavaScript module and a require-macros clause"
    (spy-on 'cider-sync-request:clean-ns
            :and-return-value
            (nrepl-dict "libspecs" (list (nrepl-dict "ns" "\"react\"" "clause" "require" "remove" "true")
                                         (nrepl-dict "ns" "foo.macros" "clause" "require-macros" "remove" "true"))))
    (with-clojure-buffer "(ns foo.bar\n  (:require [\"react\" :as react]\n            [foo.core :as core])\n  (:require-macros [foo.macros :as m]))\n|"
      (cider-ns-clean t)
      (expect (buffer-string) :to-equal "(ns foo.bar\n  (:require [foo.core :as core]))\n")))

  (it "leaves alone what it can't find"
    (spy-on 'cider-sync-request:clean-ns
            :and-return-value
            (nrepl-dict "libspecs" (list (nrepl-dict "ns" "clojure.set" "clause" "require" "remove" "true"))
                        "imports" '("java.io.File")))
    (with-clojure-buffer "(ns foo.bar\n  (:require [clojure [set :as set]]\n            #?(:clj [clojure.set :as set])))\n|"
      (cider-ns-clean t)
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure [set :as set]]\n            #?(:clj [clojure.set :as set])))\n")
      (expect 'message :to-have-been-called-with "Nothing to clean in the ns form")))

  (it "sends the code from the ns form on, with the line it starts on"
    (spy-on 'cider-sync-request:clean-ns :and-return-value (nrepl-dict))
    (with-clojure-buffer ";; header\n\n(ns foo.bar)\n(defn x [] |1)"
      (narrow-to-region (point) (point-max))
      (cider-ns-clean t)
      (expect 'cider-sync-request:clean-ns :to-have-been-called-with
              "(ns foo.bar)\n(defn x [] 1)" 3 "clj")))

  (it "follows up as `cider-ns-edit-actions' asks, and undoes in one step"
    (setq cider-ns-edit-actions '(sort))
    (spy-on 'cider-sync-request:clean-ns
            :and-return-value
            (nrepl-dict "libspecs" (list (nrepl-dict "ns" "clojure.set" "clause" "require" "remove" "true"))))
    (with-clojure-buffer "(ns foo.bar\n  (:require [zebra.core :as z]\n            [clojure.set :as set]\n            [apple.core :as a]))\n|"
      (buffer-enable-undo)
      (undo-boundary)
      (cider-ns-clean t)
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [apple.core :as a]\n            [zebra.core :as z]))\n")
      (undo-boundary)
      (let ((last-command nil))
        (undo))
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [zebra.core :as z]\n            [clojure.set :as set]\n            [apple.core :as a]))\n")))

  (it "stays out of the way of saving when called from Lisp"
    (spy-on 'cider-sync-request:clean-ns :and-call-fake (lambda (&rest _) (user-error "Unreadable code")))
    (spy-on 'cider-current-repl :and-return-value nil)
    (spy-on 'nrepl-op-supported-p :and-return-value nil)
    (with-clojure-buffer "(ns foo.bar)\n|"
      ;; no REPL
      (expect (cider-ns-clean) :not :to-throw)
      ;; one without the op
      (spy-on 'cider-current-repl :and-return-value 'a-repl)
      (expect (cider-ns-clean) :not :to-throw)
      (expect 'cider-sync-request:clean-ns :not :to-have-been-called)
      (expect 'message :not :to-have-been-called)
      (spy-on 'nrepl-op-supported-p :and-return-value t)
      (expect (cider-ns-clean) :not :to-throw)
      (expect 'message :to-have-been-called-with
              "Didn't clean the ns form: %s" "Unreadable code")
      (expect (cider-ns-clean t) :to-throw 'user-error)))

  (it "asks the REPL only when it has the op, and reports code that doesn't read"
    (spy-on 'cider-current-repl :and-return-value 'a-repl)
    (spy-on 'nrepl-op-supported-p :and-return-value nil)
    (expect (cider-sync-request:clean-ns "(ns foo)") :to-throw 'user-error)
    (spy-on 'nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-nrepl-sync-request
            :and-return-value (nrepl-dict "status" '("done") "libspecs" nil "imports" nil))
    (cider-sync-request:clean-ns "(ns foo)" 3 "cljs")
    (expect 'cider-nrepl-sync-request :to-have-been-called-with
            '("op" "cider/clean-ns" "code" "(ns foo)" "line" 3 "platform" "cljs")
            :connection 'a-repl)
    (spy-on 'cider-nrepl-sync-request
            :and-return-value (nrepl-dict "status" '("done" "cider/clean-ns-error")
                                          "error" "Unmatched delimiter: )" "line" 12))
    (expect (cider-sync-request:clean-ns "(ns foo)")
            :to-throw 'user-error '("Unreadable code at line 12: Unmatched delimiter: )"))))

(describe "cider-ns-edit--default-alias"
  (it "picks the last segment of the namespace"
    (expect (cider-ns-edit--default-alias "clojure.string") :to-equal "string")
    (expect (cider-ns-edit--default-alias "medley") :to-equal "medley"))

  (it "handles npm package names"
    (expect (cider-ns-edit--default-alias "\"react\"") :to-equal "react")
    (expect (cider-ns-edit--default-alias "\"@mui/material\"") :to-equal "material")))

(defun cider-ns-tests--type (string)
  "Type STRING a key at a time, the way the command loop would."
  (add-hook 'post-self-insert-hook #'cider--magic-require-after-slash nil t)
  (dolist (char (string-to-list string))
    (setq this-command 'self-insert-command)
    (let ((last-command-event char))
      (self-insert-command 1))
    (undo-auto--add-boundary)
    (setq last-command this-command)))

(defun cider-ns-tests--undo ()
  "Undo the way the command loop would, continuing an undo before."
  (setq this-command 'undo)
  (undo 1)
  (setq last-command 'undo))

(defun cider-ns-tests--type-slash ()
  "Type a slash at point the way the user would, magic requires and all."
  (add-hook 'post-self-insert-hook #'cider--magic-require-after-slash nil t)
  (let ((last-command-event ?/))
    (self-insert-command 1)))

(describe "magic requires"
  :var (cider-ns-edit-actions cider-ns-magic-requires)

  (before-each
    (setq cider-ns-edit-actions '(sort)
          cider-ns-magic-requires t)
    (spy-on 'cider-connected-p :and-return-value nil)
    (spy-on 'message))

  (it "requires the namespace a known alias stands for"
    (with-clojure-buffer "(ns foo.bar)\n\n(str|"
      (cider-ns-tests--type-slash)
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :as str]))\n\n(str/")
      (expect (point) :to-equal (point-max))
      (expect 'message :to-have-been-called-with
              "Added %s to the ns form" "[clojure.string :as str]")))

  (it "goes by the alias of an auto-resolved keyword"
    (with-clojure-buffer "(ns foo.bar)\n\n(::str|"
      (cider-ns-tests--type-slash)
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :as str]))\n\n(::str/")))

  (it "takes an alias with dots"
    (let ((cider-ns-magic-require-aliases '(("utils.strings" . "acme.utils.strings"))))
      (with-clojure-buffer "(ns foo.bar)\n\n(utils.strings|"
        (cider-ns-tests--type-slash)
        (expect (buffer-string) :to-equal
                "(ns foo.bar\n  (:require [acme.utils.strings :as utils.strings]))\n\n(utils.strings/"))))

  (it "asks the REPL when connected"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-current-ns :and-return-value "foo.bar")
    (spy-on 'cider-sync-request:resolve-alias
            :and-return-value (list (nrepl-dict "ns" "acme.strings" "source" "project" "count" 3)))
    (with-clojure-buffer "(ns foo.bar)\n\n(str|"
      (cider-ns-tests--type-slash)
      (expect 'cider-sync-request:resolve-alias :to-have-been-called-with
              "str" "foo.bar" "clj" '("clojure.string"))
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [acme.strings :as str]))\n\n(str/")))

  (it "falls back on the table when the REPL lacks the op"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (spy-on 'cider-sync-request:resolve-alias)
    (with-clojure-buffer "(ns foo.bar)\n\n(str|"
      (cider-ns-tests--type-slash)
      (expect 'cider-sync-request:resolve-alias :not :to-have-been-called)
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :as str]))\n\n(str/")))

  (it "asks which namespace when there are several"
    (spy-on 'cider-ns-edit--alias-candidates
            :and-return-value (list (nrepl-dict "ns" "a.strings" "source" "project" "count" 2)
                                    (nrepl-dict "ns" "b.strings" "source" "project" "count" 1)))
    (spy-on 'completing-read :and-return-value "b.strings")
    (with-clojure-buffer "(ns foo.bar)\n\n(str|"
      (cider-ns-tests--type-slash)
      (expect 'completing-read :to-have-been-called)
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [b.strings :as str]))\n\n(str/")))

  (it "asks even about one namespace when told to"
    (setq cider-ns-magic-requires 'prompt)
    (spy-on 'completing-read :and-return-value "clojure.string")
    (with-clojure-buffer "(ns foo.bar)\n\n(str|"
      (cider-ns-tests--type-slash)
      (expect 'completing-read :to-have-been-called)
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :as str]))\n\n(str/")))

  (it "leaves the ns form alone when nothing gets picked"
    (setq cider-ns-magic-requires 'prompt)
    (spy-on 'completing-read :and-return-value "")
    (with-clojure-buffer "(ns foo.bar)\n\n(str|"
      (cider-ns-tests--type-slash)
      (expect (buffer-string) :to-equal "(ns foo.bar)\n\n(str/")))

  (it "does nothing when off"
    (setq cider-ns-magic-requires nil)
    (spy-on 'cider-ns-edit--alias-candidates)
    (with-clojure-buffer "(ns foo.bar)\n\n(str|"
      (cider-ns-tests--type-slash)
      (expect 'cider-ns-edit--alias-candidates :not :to-have-been-called)
      (expect (buffer-string) :to-equal "(ns foo.bar)\n\n(str/")))

  (it "does nothing for an alias nothing stands for"
    (with-clojure-buffer "(ns foo.bar)\n\n(nope|"
      (cider-ns-tests--type-slash)
      (expect (buffer-string) :to-equal "(ns foo.bar)\n\n(nope/")))

  (it "ignores what isn't an alias"
    (spy-on 'cider-ns-edit--alias-candidates)
    (dolist (text '("(ns foo.bar)\n\n\"str|\""
                    "(ns foo.bar)\n\n; str|"
                    "(ns foo.bar)\n\n(:str|"
                    "(ns foo.bar)\n\n(1|"
                    "(ns foo.bar)\n\n#str|"
                    "(ns foo.bar)\n\n(Math|"
                    "(ns foo.bar)\n\n(let [{:keys [str|]} m])"
                    "(ns foo.bar)\n\n(|"
                    "(ns foo.bar\n  (:require [acme :refer [str|]]))"))
      (with-clojure-buffer text
        (cider-ns-tests--type-slash)
        (expect (buffer-string) :to-equal (replace-regexp-in-string "|" "/" text))))
    (expect 'cider-ns-edit--alias-candidates :not :to-have-been-called))

  (it "finds nothing for a namespace name, which reads like an alias with dots"
    (with-clojure-buffer "(ns foo.bar)\n\n(clojure.string|"
      (cider-ns-tests--type-slash)
      (expect (buffer-string) :to-equal "(ns foo.bar)\n\n(clojure.string/")))

  (it "ignores an alias the ns form has, in a reader conditional too"
    (spy-on 'cider-ns-edit--alias-candidates)
    (dolist (text '("(ns foo.bar\n  (:require [clojure.string :as str]))\n\n(str|"
                    "(ns foo.bar\n  (:require #?(:clj [clojure.string :as str])))\n\n(str|"
                    "(ns foo.bar\n  (:require [acme.strings :as-alias str]))\n\n(str|"
                    "(ns foo.bar\n  (:require [acme.utils.strings :as utils.strings]))\n\n(utils.strings|"))
      (with-clojure-buffer text
        (cider-ns-tests--type-slash)
        (expect (buffer-string) :to-equal (replace-regexp-in-string "|" "/" text))))
    (expect 'cider-ns-edit--alias-candidates :not :to-have-been-called))

  (it "skips js in ClojureScript"
    (with-clojure-buffer "(ns foo.bar)\n\n(js/|"
      (clojurescript-mode)
      (expect (cider-ns-edit--alias-before-slash) :to-be nil))
    (with-clojure-buffer "(ns foo.bar)\n\n(str/|"
      (clojurescript-mode)
      (expect (cider-ns-edit--alias-before-slash) :to-equal "str")))

  (it "asks the REPL without holding up typing, and tells a failure from finding nothing"
    (spy-on 'cider-nrepl-sync-request
            :and-return-value (nrepl-dict "status" '("done")
                                          "candidates" (list (nrepl-dict "ns" "clojure.string"))))
    (expect (cider-sync-request:resolve-alias "str" "foo.bar" "clj" '("clojure.string"))
            :to-equal (list (nrepl-dict "ns" "clojure.string")))
    (expect 'cider-nrepl-sync-request :to-have-been-called-with
            '("op" "cider/resolve-alias" "alias" "str" "ns" "foo.bar"
              "platform" "clj" "preferred" ("clojure.string"))
            :abort-on-input 'abort-on-input)
    (spy-on 'cider-nrepl-sync-request
            :and-return-value (nrepl-dict "status" '("done" "cider/resolve-alias-error")
                                          "ex" "class java.lang.NullPointerException"))
    (expect (cider-sync-request:resolve-alias "str")
            :to-throw 'error '("Looking up str failed: class java.lang.NullPointerException")))

  (it "takes what's around the slash into account"
    (dolist (case '(("(ns foo.bar)\n\n{:keys [::str/|" . "str")
                    ("(ns foo.bar)\n\n(::db.schema/|" . "db.schema")
                    ("(ns foo.bar)\n\n(utils.strings/|" . "utils.strings")
                    ("(ns foo.bar)\n\n(java.util.UUID/|" . nil)
                    ("(ns foo.bar)\n\n(String/|" . nil)
                    ("(ns foo.bar)\n\n(#'str/|" . "str")
                    ("(ns foo.bar)\n\n'str/|" . nil)
                    ("(ns foo.bar)\n\n(long/|" . nil)
                    ("(ns foo.bar)\n\n(%1/|" . nil)
                    ("(ns foo.bar)\n\n#_(str/|" . nil)))
      (with-clojure-buffer (car case)
        (expect (cider-ns-edit--alias-before-slash) :to-equal (cdr case)))))

  (it "goes by the ns form's aliases, but not in comments or discarded forms"
    (dolist (case '(("[clojure.string :as str]" . t)
                    ("#?(:cljs [clojure.string :as str])" . t)
                    ("[acme.S :as S]" . nil)
                    ("#_[clojure.string :as str]" . nil)
                    (";; [clojure.string :as str]\n" . nil)
                    ("\"[clojure.string :as str]\"" . nil)))
      (with-clojure-buffer (format "(ns foo.bar\n  (:require %s))\n\n(str/|" (car case))
        (expect (cider-ns-edit--has-alias-p 1 (scan-sexps 1 1) "str")
                :to-equal (cdr case)))))

  (it "takes from the fallback table only what works on the platform"
    (expect (cider-ns-edit--magic-require-namespaces "io" "clj") :to-equal '("clojure.java.io"))
    (expect (cider-ns-edit--magic-require-namespaces "io" "cljs") :to-be nil)
    (expect (cider-ns-edit--magic-require-namespaces "io" "cljc") :to-be nil)
    (expect (cider-ns-edit--magic-require-namespaces "str" "cljc") :to-equal '("clojure.string"))
    (let ((cider-ns-magic-require-aliases '(("x" "acme.x" "clj" "cljs"))))
      (expect (cider-ns-edit--magic-require-namespaces "x" "cljc") :to-equal '("acme.x"))))

  (it "goes by the buffer's platform"
    (with-temp-buffer
      (clojure-mode)
      (expect (cider-ns-edit--platform) :to-equal "clj")
      (clojurescript-mode)
      (expect (cider-ns-edit--platform) :to-equal "cljs")
      (clojurec-mode)
      (expect (cider-ns-edit--platform) :to-equal "cljc")))

  (it "says what went wrong instead of signaling an error"
    (with-clojure-buffer "(ns foo.bar\n  (:require [clojure.string :as string]))\n\n(str|"
      (cider-ns-tests--type-slash)
      (expect 'message :to-have-been-called-with
              "%s" "clojure.string is already required as string")
      (expect (buffer-string) :to-equal
              "(ns foo.bar\n  (:require [clojure.string :as string]))\n\n(str/"))
    (spy-on 'cider-ns-edit--alias-candidates :and-throw-error 'error)
    (with-clojure-buffer "(ns foo.bar)\n\n(str|"
      ;; which lets errors through for debugging
      (let ((debug-on-error nil))
        (expect (cider-ns-tests--type-slash) :not :to-throw))
      (expect (buffer-string) :to-equal "(ns foo.bar)\n\n(str/")))

  (it "leaves an unbalanced ns form alone"
    (with-clojure-buffer "(ns foo.bar\n  (:require\n\n(str|"
      (expect (cider-ns-tests--type-slash) :not :to-throw)
      (expect (buffer-string) :to-equal "(ns foo.bar\n  (:require\n\n(str/")))

  (it "undoes the require apart from the typing around it"
    (let (this-command last-command)
      (with-clojure-buffer "(ns foo.bar)\n\n|"
        (buffer-enable-undo)
        (undo-boundary)
        (setq last-command 'ignore)
        (cider-ns-tests--type "(str/join")
        (expect (buffer-string) :to-equal
                "(ns foo.bar\n  (:require [clojure.string :as str]))\n\n(str/join")
        (cider-ns-tests--undo)
        (expect (buffer-string) :to-equal
                "(ns foo.bar\n  (:require [clojure.string :as str]))\n\n(str/")
        (cider-ns-tests--undo)
        (expect (buffer-string) :to-equal "(ns foo.bar)\n\n(str/"))))

  (it "leaves an alias alone in the buffer once nothing got picked for it"
    (setq cider-ns-magic-requires 'prompt)
    (spy-on 'completing-read :and-return-value "")
    (with-clojure-buffer "(ns foo.bar)\n\n(str|"
      (cider-ns-tests--type-slash)
      (insert " (str")
      (cider-ns-tests--type-slash)
      (expect 'completing-read :to-have-been-called-times 1)
      (expect (buffer-string) :to-equal "(ns foo.bar)\n\n(str/ (str/")))

  (it "leaves a narrowed buffer alone when the ns form is out of reach"
    (spy-on 'cider-ns-edit--alias-candidates)
    (with-clojure-buffer "(ns foo.bar)\n\n(str|"
      (narrow-to-region (- (point) 4) (point))
      (expect (cider-ns-tests--type-slash) :not :to-throw)
      (widen)
      (expect (buffer-string) :to-equal "(ns foo.bar)\n\n(str/")
      (expect 'cider-ns-edit--alias-candidates :not :to-have-been-called)))

  (it "doesn't let an error from the evaluation take the keystrokes that follow"
    (setq cider-ns-edit-actions '(eval))
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (spy-on 'cider-interactive-eval)
    (let (selects)
      (spy-on 'cider-default-err-handler
              :and-call-fake (lambda (&rest _)
                               (setq selects (with-suppressed-warnings
                                                 ((obsolete cider-auto-select-error-buffer))
                                               (cider-auto-select-buffer-p
                                                'error cider-auto-select-error-buffer)))))
      (with-clojure-buffer "(ns foo.bar)\n\n(str|"
        (cider-ns-tests--type-slash)
        (let ((handler (nth 1 (spy-calls-args-for 'cider-interactive-eval 0))))
          (funcall handler (nrepl-dict "status" '("eval-error"))))
        (expect 'cider-default-err-handler :to-have-been-called)
        (expect selects :to-be nil))))

  (it "gets hooked up by cider-mode"
    (with-clojure-buffer ""
      (cider-mode 1)
      (expect (memq #'cider--magic-require-after-slash post-self-insert-hook) :to-be-truthy)
      (cider-mode -1)
      (expect (memq #'cider--magic-require-after-slash post-self-insert-hook) :not :to-be-truthy))))
