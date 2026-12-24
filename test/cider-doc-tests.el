;;; cider-doc-tests.el  -*- lexical-binding: t; -*-

;; Copyright © 2023-2026 Bozhidar Batsov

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
(require 'cider-doc)
(require 'nrepl-dict)

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider-docview--format-modifiers"
  (it "writes the modifiers in Java's order, whatever order the set printed in"
    (expect (cider-docview--format-modifiers "#{:static :public}")
            :to-equal "public static")
    (expect (cider-docview--format-modifiers "#{:final :static :private}")
            :to-equal "private static final"))

  (it "doesn't call an interface abstract"
    (expect (cider-docview--format-modifiers "#{:interface :public :abstract}")
            :to-equal "public interface"))

  (it "doesn't call an enum final, and writes an annotation the way Java does"
    (expect (cider-docview--format-modifiers "#{:enum :public :final}")
            :to-equal "public enum")
    (expect (cider-docview--format-modifiers "#{:annotation :interface :public :abstract}")
            :to-equal "public @interface"))

  (it "shows the modifiers when the overloads agree on being static"
    (expect (cider-docview--format-modifiers
             "#{:public :static}" '("^String [^Object obj]" "^String [^int i]"))
            :to-equal "public static")
    (expect (cider-docview--format-modifiers
             "#{:public}" '("^int [this]" "^int [this, ^int from]"))
            :to-equal "public"))

  (it "shows nothing when only some of the overloads are static"
    (expect (cider-docview--format-modifiers
             "#{:public :static}"
             '("^String [^int i, ^int radix]" "^String [^int i]" "^String [this]"))
            :to-be nil)
    (expect (cider-docview--format-modifiers
             "#{:public}" '("^int [this]" "^int [^int value]"))
            :to-be nil))

  (it "leaves out what isn't a Java modifier"
    (expect (cider-docview--format-modifiers "#{:public :varargs :bridge}")
            :to-equal "public"))

  (it "returns nil when there is nothing to show"
    (expect (cider-docview--format-modifiers nil) :to-be nil)
    (expect (cider-docview--format-modifiers "#{}") :to-be nil)))

(describe "cider-docview-render-info"
  (it "shows the modifiers of a Java member under its name"
    (with-temp-buffer
      (cider-docview-render-info
       (current-buffer)
       (nrepl-dict "class" "java.lang.String" "member" "valueOf"
                   "arglists-str" "[obj]" "modifiers" "#{:public :static}")
       :compact)
      (goto-char (point-min))
      (expect (buffer-substring-no-properties (point) (line-end-position))
              :to-equal "java.lang.String/valueOf")
      (forward-line 1)
      (expect (buffer-substring-no-properties (point) (line-end-position))
              :to-equal "public static")))

  (it "leaves the modifiers out when the overloads of a member differ in them"
    (with-temp-buffer
      (cider-docview-render-info
       (current-buffer)
       (nrepl-dict "class" "java.lang.Integer" "member" "toString"
                   "arglists-str" "[i radix]\n[i]\n[]"
                   "annotated-arglists" '("^String [^int i, ^int radix]"
                                          "^String [^int i]"
                                          "^String [this]")
                   "modifiers" "#{:public :static}")
       :compact)
      (expect (buffer-string) :not :to-match "static")))

  (it "names the protocol of a protocol method, as a link to its docs"
    (with-temp-buffer
      (cider-docview-render-info
       (current-buffer)
       (nrepl-dict "ns" "clojure.core.protocols" "name" "coll-reduce"
                   "arglists-str" "[coll f]\n[coll f val]"
                   "protocol" "#'clojure.core.protocols/CollReduce")
       :compact)
      (goto-char (point-min))
      (expect (search-forward "Method of the protocol clojure.core.protocols/CollReduce\n" nil t)
              :to-be-truthy)
      (expect (button-at (- (point) 2)) :to-be-truthy)))

  (it "ignores the empty protocol nREPL's lookup op sends for a plain function"
    (with-temp-buffer
      (cider-docview-render-info
       (current-buffer)
       (nrepl-dict "ns" "demo.core" "name" "pub"
                   "arglists-str" "([x y])" "protocol" "")
       :compact)
      (expect (buffer-string) :not :to-match "protocol")))

  (it "says nothing about either for a plain var"
    (with-temp-buffer
      (cider-docview-render-info
       (current-buffer)
       (nrepl-dict "ns" "clojure.core" "name" "inc" "arglists-str" "[x]")
       :compact)
      (expect (buffer-string) :not :to-match "protocol\\|public"))))

(describe "cider-docview-render"
  (it "asks ClojureDocs for the var's qualified name, not for the alias the user wrote"
    (with-temp-buffer
      (cider-docview-render
       (current-buffer) "str/split"
       (nrepl-dict "ns" "clojure.string" "name" "split" "arglists-str" "[s re]"))
      (expect cider-docview-symbol :to-equal "str/split")
      (expect cider-docview--clojuredocs-symbol :to-equal "clojure.string/split")))

  (it "asks ClojureDocs for the symbol as written when it has no namespace"
    (with-temp-buffer
      (cider-docview-render
       (current-buffer) "if"
       (nrepl-dict "name" "if" "special-form" "true" "forms-str" "(if test then else?)"))
      (expect cider-docview--clojuredocs-symbol :to-equal "if"))))

(describe "cider-docview--insert-clojuredocs-examples"
  (it "inserts the examples capped at `cider-doc-clojuredocs-max-examples'"
    (with-temp-buffer
      (let ((cider-doc-clojuredocs-max-examples 2))
        (cider-docview--insert-clojuredocs-examples
         (nrepl-dict "examples" '("(ex-a)" "(ex-b)" "(ex-c)"))))
      (let ((contents (buffer-string)))
        (expect (string-search "ClojureDocs Examples" contents) :not :to-be nil)
        (expect (string-search "(ex-a)" contents) :not :to-be nil)
        (expect (string-search "(ex-b)" contents) :not :to-be nil)
        ;; the third example is over the cap, so only the link to the rest shows
        (expect (string-search "(ex-c)" contents) :to-be nil)
        (expect (string-search "1 more example" contents) :not :to-be nil))))
  (it "inserts nothing when the symbol has no examples"
    (with-temp-buffer
      (cider-docview--insert-clojuredocs-examples (nrepl-dict "examples" nil))
      (expect (buffer-string) :to-equal ""))))

(describe "cider-docview--refresh-clojuredocs-footer"
  (it "expands examples with a Hide toggle, and collapses to a Show toggle"
    (with-temp-buffer
      (setq-local cider-docview--clojuredocs-beg (point-marker))
      (setq-local cider-docview--clojuredocs-data (nrepl-dict "examples" '("(ex)")))
      ;; expanded
      (setq-local cider-docview--clojuredocs-shown t)
      (cider-docview--refresh-clojuredocs-footer)
      (let ((contents (buffer-string)))
        (expect (string-search "Hide ClojureDocs examples" contents) :not :to-be nil)
        (expect (string-search "(ex)" contents) :not :to-be nil))
      ;; collapsed
      (setq-local cider-docview--clojuredocs-shown nil)
      (cider-docview--refresh-clojuredocs-footer)
      (let ((contents (buffer-string)))
        (expect (string-search "Show ClojureDocs examples" contents) :not :to-be nil)
        (expect (string-search "(ex)" contents) :to-be nil)))))

(describe "cider--abbreviate-file-protocol"
  (it "Removes the file or jar part"
    (expect (cider--abbreviate-file-protocol "file:foo.clj")
            :to-equal
            "foo.clj")
    (expect (cider--abbreviate-file-protocol "jar:file:/root/.m2/org/clojure/clojure/1.10.3/clojure-1.10.3.jar!/clojure/core.clj")
            :to-equal
            "clojure/core.clj")
    (expect (cider--abbreviate-file-protocol "zip:file:/root/.m2/org/clojure/clojure/1.10.3/clojure-1.10.3.jar!/clojure/core.clj")
            :to-equal
            "clojure/core.clj")
    (expect (format-spec "*cider-repl %s(%r:%S)*"
                         (list '(115 . "ClojureProjects/PPL:localhost:36453")
                               '(104 . "localhost")
                               '(72 . "")
                               '(112 . 36453)
                               '(106 . "PPL")
                               '(74 . "ClojureProjects/PPL")
                               '(114 . clj)
                               '(83 . "")))
            :to-equal
            "*cider-repl ClojureProjects/PPL:localhost:36453(clj:)*")))

(describe "cider-javadoc-handler"
  (it "browses an absolute Javadoc URL"
    (spy-on 'browse-url)
    (spy-on 'cider-var-info :and-return-value
            (nrepl-dict "javadoc" "https://example.com/Foo.html"))
    (cider-javadoc-handler "Foo")
    (expect 'browse-url :to-have-been-called-with "https://example.com/Foo.html"))

  (it "errors helpfully on a non-absolute (unresolvable) Javadoc path"
    (spy-on 'browse-url)
    (spy-on 'cider-var-info :and-return-value
            (nrepl-dict "javadoc" "ezvcard/VCard.html"))
    (expect (cider-javadoc-handler "VCard") :to-throw 'user-error)
    (expect 'browse-url :not :to-have-been-called))

  (it "errors when no Javadoc is available at all"
    (spy-on 'browse-url)
    (spy-on 'cider-var-info :and-return-value (nrepl-dict))
    (expect (cider-javadoc-handler "Foo") :to-throw 'user-error)
    (expect 'browse-url :not :to-have-been-called)))
