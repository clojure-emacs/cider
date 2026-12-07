;;; cider-xref-tree-tests.el  -*- lexical-binding: t; -*-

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
(require 'nrepl-dict)
(require 'cider-tree-view)
(require 'cider-xref-tree)

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider-xref-tree--node"
  (before-each
    ;; A tiny caller graph: foo is called by bar; bar is called by foo (a cycle)
    ;; and by baz.
    (spy-on 'cider-sync-request:fn-refs :and-call-fake
            (lambda (_ns var)
              (pcase var
                ("my.ns/foo" (list (nrepl-dict "name" "my.ns/bar")))
                ("my.ns/bar" (list (nrepl-dict "name" "my.ns/foo")
                                   (nrepl-dict "name" "my.ns/baz")))
                (_ nil)))))

  (it "expands lazily, one round trip per level"
    (let ((root (cider-xref-tree--node "my.ns/foo" #'cider-sync-request:fn-refs
                                       "my.ns" nil)))
      (expect (cider-tree-view-node-expandable-p root) :to-be-truthy)
      ;; building the node alone must not hit the op
      (expect 'cider-sync-request:fn-refs :not :to-have-been-called)
      (let ((children (funcall (cider-tree-view-node-children-fn root))))
        (expect 'cider-sync-request:fn-refs :to-have-been-called-times 1)
        (expect (length children) :to-equal 1))))

  (it "stops a cycle by making the recurring node a leaf"
    (let* ((root (cider-xref-tree--node "my.ns/foo" #'cider-sync-request:fn-refs
                                        "my.ns" nil))
           (bar (car (funcall (cider-tree-view-node-children-fn root))))
           (grandkids (funcall (cider-tree-view-node-children-fn bar))))
      ;; bar is called by foo (already on the path -> leaf) and baz (expandable)
      (expect (length grandkids) :to-equal 2)
      (expect (length (seq-remove #'cider-tree-view-node-expandable-p grandkids))
              :to-equal 1)
      (expect (length (seq-filter #'cider-tree-view-node-expandable-p grandkids))
              :to-equal 1))))

(describe "cider-xref-tree--implements"
  (before-each
    (spy-on 'cider-current-ns :and-return-value "my.ns"))

  (it "parses a protocol's extenders"
    (spy-on 'cider-sync-tooling-eval :and-return-value
            (nrepl-dict "value" "[\"protocol\" \"my.ns.Foo\" \"my.ns.Bar\"]"))
    (expect (cider-xref-tree--implements "my.ns/Greet")
            :to-equal '("protocol" "my.ns.Foo" "my.ns.Bar")))

  (it "parses a multimethod's dispatch values"
    (spy-on 'cider-sync-tooling-eval :and-return-value
            (nrepl-dict "value" "[\"multimethod\" \":circle\" \":square\"]"))
    (expect (cider-xref-tree--implements "my.ns/area")
            :to-equal '("multimethod" ":circle" ":square")))

  (it "returns nil when the eval yields no value"
    (spy-on 'cider-sync-tooling-eval :and-return-value (nrepl-dict))
    (expect (cider-xref-tree--implements "my.ns/whatever") :to-be nil)))

(describe "cider-who-implements (eval fallback)"
  (before-each
    (spy-on 'cider-ensure-session)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (spy-on 'cider-current-ns :and-return-value "my.ns")
    (spy-on 'cider-var-info :and-return-value
            (nrepl-dict "ns" "my.ns" "name" "Greet")))

  (it "rejects a symbol that is neither protocol nor multimethod"
    (spy-on 'cider-xref-tree--implements :and-return-value '("other"))
    (expect (cider-who-implements "my.ns/Greet") :to-throw 'user-error))

  (it "reports when a protocol has no visible extenders"
    (spy-on 'cider-xref-tree--implements :and-return-value '("protocol"))
    (expect (cider-who-implements "my.ns/Greet") :to-throw 'user-error))

  (it "reports a distinct error when introspection yields nothing"
    (spy-on 'cider-xref-tree--implements :and-return-value nil)
    (expect (cider-who-implements "my.ns/Greet") :to-throw 'user-error)))

(describe "cider-xref-tree--implements-op-plan"
  (before-each
    (spy-on 'cider-current-ns :and-return-value "my.ns"))

  (it "builds an impl node per protocol implementation"
    (spy-on 'cider-sync-request:who-implements :and-return-value
            (nrepl-dict "kind" "protocol"
                        "impls" (list (nrepl-dict "name" "my.ns.Foo"
                                                  "file-url" "file:///x.clj"
                                                  "line" 5)
                                      (nrepl-dict "name" "java.lang.String"))))
    (let ((plan (cider-xref-tree--implements-op-plan "my.ns/Greet")))
      (expect (plist-get plan :kind) :to-equal "protocol")
      (expect (length (plist-get plan :nodes)) :to-equal 2)))

  (it "builds a node per multimethod dispatch value"
    (spy-on 'cider-sync-request:who-implements :and-return-value
            (nrepl-dict "kind" "multimethod"
                        "dispatch-values" (list ":circle" ":square")))
    (let ((plan (cider-xref-tree--implements-op-plan "my.ns/area")))
      (expect (plist-get plan :kind) :to-equal "multimethod")
      (expect (length (plist-get plan :nodes)) :to-equal 2)))

  (it "classifies a plain function as other"
    (spy-on 'cider-sync-request:who-implements :and-return-value
            (nrepl-dict "kind" "other"))
    (expect (plist-get (cider-xref-tree--implements-op-plan "my.ns/x") :kind)
            :to-equal "other")))

(describe "cider-xref-tree--impl-node"
  (it "produces a jumpable node when the op resolved a real location"
    (let ((node (cider-xref-tree--impl-node
                 (nrepl-dict "name" "my.ns.Foo" "file-url" "file:///x.clj" "line" 5))))
      (expect (cider-tree-view-node-on-visit node) :to-be-truthy)))

  (it "falls back to a name lookup when the impl has no file"
    (let ((node (cider-xref-tree--impl-node (nrepl-dict "name" "java.lang.String"))))
      (expect (cider-tree-view-node-on-visit node) :to-be-truthy))))

(describe "cider-xref-tree--multimethod-nodes"
  (it "builds jumpable nodes from defmethod sites when found"
    (spy-on 'cider-xref--defmethod-sites :and-return-value
            (list (list :dispatch ":circle" :file "/x.clj" :line 5)
                  (list :dispatch ":square" :file "/x.clj" :line 6)))
    (let ((nodes (cider-xref-tree--multimethod-nodes "my.ns/area" '(":other"))))
      (expect (length nodes) :to-equal 2)
      (expect (cider-tree-view-node-on-visit (car nodes)) :to-be-truthy)))

  (it "prefers the methods the op located over the defmethod sites"
    (spy-on 'cider-xref--defmethod-sites :and-return-value
            (list (list :dispatch ":circle" :file "/x.clj" :line 5)))
    (let ((nodes (cider-xref-tree--multimethod-nodes
                  "my.ns/area" '(":circle" ":generated" ":square")
                  (list (nrepl-dict "dispatch-value" ":circle"
                                    "file-url" "file:///x.clj" "line" 5)
                        (nrepl-dict "dispatch-value" ":generated")
                        (nrepl-dict "dispatch-value" ":square"
                                    "file-url" "jar:file:///lib.jar!/lib.clj"
                                    "line" 9)))))
      (expect 'cider-xref--defmethod-sites :not :to-have-been-called)
      (expect (length nodes) :to-equal 3)
      (expect (cider-tree-view-node-on-visit (nth 0 nodes)) :to-be-truthy)
      (expect (cider-tree-view-node-on-visit (nth 1 nodes)) :not :to-be-truthy)
      (expect (cider-tree-view-node-on-visit (nth 2 nodes)) :to-be-truthy)))

  (it "uses the defmethod sites when the op located no method"
    (spy-on 'cider-xref--defmethod-sites :and-return-value
            (list (list :dispatch ":circle" :file "/x.clj" :line 5)))
    (let ((nodes (cider-xref-tree--multimethod-nodes
                  "my.ns/area" '(":circle")
                  (list (nrepl-dict "dispatch-value" ":circle")))))
      (expect (length nodes) :to-equal 1)
      (expect (cider-tree-view-node-on-visit (car nodes)) :to-be-truthy)))

  (it "falls back to display-only dispatch values when no sites are found"
    (spy-on 'cider-xref--defmethod-sites :and-return-value nil)
    (let ((nodes (cider-xref-tree--multimethod-nodes
                  "my.ns/area" '(":circle" ":square"))))
      (expect (length nodes) :to-equal 2)
      (expect (cider-tree-view-node-on-visit (car nodes)) :not :to-be-truthy))))

(describe "cider-xref-tree--protocol-names"
  (before-each
    (spy-on 'cider-current-ns :and-return-value "user"))

  (it "parses the eval result into a list of names"
    (spy-on 'cider-sync-tooling-eval :and-return-value
            (nrepl-dict "value" "[\"user/Shape\" \"user/Drawable\"]"))
    (expect (cider-xref-tree--protocol-names "%s" "Square")
            :to-equal '("user/Shape" "user/Drawable")))

  (it "returns nil when the eval yields no value"
    (spy-on 'cider-sync-tooling-eval :and-return-value (nrepl-dict))
    (expect (cider-xref-tree--protocol-names "%s" "x") :to-be nil)))

(describe "cider-xref-tree--type-protocol-nodes"
  (before-each
    (spy-on 'cider-current-ns :and-return-value "user"))

  (it "builds jumpable nodes from the op when it is supported"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-sync-request:type-protocols :and-return-value
            (list (nrepl-dict "name" "my.ns/P" "file-url" "file:///x.clj" "line" 3)))
    (let ((nodes (cider-xref-tree--type-protocol-nodes "Square")))
      (expect (length nodes) :to-equal 1)
      (expect (cider-tree-view-node-on-visit (car nodes)) :to-be-truthy)))

  (it "falls back to the client eval when the op is unsupported"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (spy-on 'cider-xref-tree--protocol-names :and-return-value '("my.ns/P"))
    (expect (length (cider-xref-tree--type-protocol-nodes "Square")) :to-equal 1)))

(describe "cider-type-protocols"
  (before-each
    (spy-on 'cider-ensure-session)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (spy-on 'cider-current-ns :and-return-value "user"))

  (it "errors when the type implements no protocols"
    (spy-on 'cider-xref-tree--protocol-names :and-return-value nil)
    (expect (cider-type-protocols "Plain") :to-throw 'user-error))

  (it "renders the protocols the type implements"
    (spy-on 'cider-xref-tree--protocol-names :and-return-value '("user/Shape"))
    (spy-on 'cider-popup-buffer :and-call-fake
            (lambda (name &rest _) (get-buffer-create name)))
    (cider-type-protocols "Square")
    (with-current-buffer "*cider-protocols*"
      (expect (buffer-string) :to-match "Shape"))))

(describe "cider-protocols-with-method"
  (before-each
    (spy-on 'cider-ensure-session)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (spy-on 'cider-current-ns :and-return-value "user"))

  (it "strips a namespace qualifier before searching by method name"
    (let (captured)
      (spy-on 'cider-xref-tree--protocol-names :and-call-fake
              (lambda (_code arg) (setq captured arg) '("user/Shape")))
      (spy-on 'cider-popup-buffer :and-call-fake
              (lambda (name &rest _) (get-buffer-create name)))
      (cider-protocols-with-method "m/area")
      (expect captured :to-equal "area")))

  (it "keeps a bare slash method name intact"
    (let (captured)
      (spy-on 'cider-xref-tree--protocol-names :and-call-fake
              (lambda (_code arg) (setq captured arg) '("user/Arith")))
      (spy-on 'cider-popup-buffer :and-call-fake
              (lambda (name &rest _) (get-buffer-create name)))
      (cider-protocols-with-method "/")
      (expect captured :to-equal "/"))))

(provide 'cider-xref-tree-tests)

;;; cider-xref-tree-tests.el ends here
