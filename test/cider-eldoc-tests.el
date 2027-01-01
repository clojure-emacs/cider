;;; cider-eldoc-tests.el  -*- lexical-binding: t; -*-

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
(require 'cider-eldoc)

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider--find-rest-args-position"
  (it "returns the position of & in the arglist vector"
    (expect (cider--find-rest-args-position ["fmt" "&" "arg"])
            :to-equal 1)
    (expect (cider--find-rest-args-position ["fmt" "arg"])
            :to-be nil)))

(describe "cider--eldoc-format-class-names"
  :var (class-names)
  (before-each
    (setq class-names '("java.lang.String" "java.lang.StringBuffer" "java.lang.CharSequence" "java.lang.StringBuilder")))

  (it "returns a formatted class names prefix string"
    (expect (cider--eldoc-format-class-names '("java.lang.String"))
            :to-equal "java.lang.String")
    (expect (cider--eldoc-format-class-names '("A" "B"))
            :to-equal "(A B)"))

  (it "respects the value of `cider-eldoc-max-class-names-to-display'"
    (let ((cider-eldoc-max-class-names-to-display 1))
      (expect (cider--eldoc-format-class-names '("A" "B"))
              :to-equal "(A & 1 more)")))

  (describe "when cider-eldoc-ns-function is set to cider-abbreviate-ns"
    (it "abbreviates the class names"
      (let ((cider-eldoc-ns-function #'cider-abbreviate-ns))
        (expect (cider--eldoc-format-class-names '("java.lang.String"))
                :to-equal "j.l.String")
        (expect (cider--eldoc-format-class-names class-names)
                :to-equal "(j.l.String j.l.StringBuffer j.l.CharSequence & 1 more)"))))

  (describe "when cider-eldoc-ns-function is set to cider-last-ns-segment"
    (it "keeps only the last ns segment"
      (let ((cider-eldoc-ns-function #'cider-last-ns-segment))
        (expect (cider--eldoc-format-class-names '("java.lang.String"))
                :to-equal "String")
        (expect (cider--eldoc-format-class-names class-names)
                :to-equal "(String StringBuffer CharSequence & 1 more)")))))

;; NOTE: more cases could be added. Correct behavior is TBD, see https://github.com/clojure-emacs/orchard/issues/99
(describe "cider-eldoc-thing-type"
  (it "Identifies special forms correctly"
    (let ((eldoc-info '("type" "special-form")))
      (expect (cider-eldoc-thing-type eldoc-info) :to-equal 'special-form)))
  (it "Identifies functions correctly"
    (let ((eldoc-info '("type" "function")))
      (expect (cider-eldoc-thing-type eldoc-info) :to-equal 'fn)))
  (it "Defaults to 'fn"
    (let ((eldoc-info '("type" "made-up-123")))
      (expect (cider-eldoc-thing-type eldoc-info) :to-equal 'fn))))

(describe "cider-eldoc-format-special-form"
  (before-each
    (spy-on 'cider-eldoc-format-thing :and-return-value "formatted thing!")
    (spy-on 'cider-eldoc-format-arglist :and-return-value "formatted arglist!"))
  (it "Should remove duplicates from special-form arglists that have duplicates"
    (let ((eldoc-info '("ns" nil
                        "symbol" "if"
                        "arglists" (("if" "test" "then" "else?"))
                        "type" "special-form")))
      (cider-eldoc-format-special-form 'if 0 eldoc-info)
      (expect 'cider-eldoc-format-arglist :to-have-been-called-with '(("test" "then" "else?")) 0)))
  (it "Should not remove duplicates from special-form arglists that do not have duplicates"
    (let* ((arglists '((".instanceMember" "instance" "args*") (".instanceMember" "Classname" "args*") ("Classname/staticMethod" "args*") ("Classname/staticField")))
           (eldoc-info `("ns" nil
                         "symbol" "."
                         "arglists" ,arglists
                         "type" "special-form")))
      (cider-eldoc-format-special-form 'if 0 eldoc-info)
      (expect 'cider-eldoc-format-arglist :to-have-been-called-with arglists 0))))

(describe "cider-eldoc-format-thing"
  :var (class-names)
  (before-each
    (setq class-names '("java.lang.String" "java.lang.StringBuffer" "java.lang.CharSequence" "java.lang.StringBuilder")))

  (describe "when ns is given and it exists"
    (it "returns formatted eldoc strings of form ns/symbol"
      (expect (cider-eldoc-format-thing "clojure.core" "map" "map" 'function)
              :to-equal "clojure.core/map"))

    (describe "when the given ns doesn't exist"
      (it "returns eldoc formatted symbol"
        (let ((cider-eldoc-ns-function (lambda (_ns) nil)))
          (expect (cider-eldoc-format-thing "non-existent-ns" "" "my-map" 'function)
                  :to-equal "my-map")
          (expect (cider-eldoc-format-thing "" "" "my-map" 'function)
                  :to-equal "my-map")
          (expect (cider-eldoc-format-thing class-names "" ".length" 'function)
                  :to-equal ".length")))))

  (describe "when the given Java interop form belongs to a single class"
    (it "returns eldoc formatted thing"
      (expect (cider-eldoc-format-thing "java.lang.String" "" ".startsWith" 'function)
              :to-equal "java.lang.String/.startsWith")))

  (describe "when the given Java interop form belongs to multiple classes"
    (it "joins the class list into a string"
      (expect (cider-eldoc-format-thing class-names "" ".length" 'function)
              :to-equal "(java.lang.String java.lang.StringBuffer java.lang.CharSequence & 1 more)/.length")))

  (describe "when cider-eldoc-ns-function is set to cider-abbreviate-ns"
    (it "abbreviates the class names"
      (let ((cider-eldoc-ns-function #'cider-abbreviate-ns))
        (expect (cider-eldoc-format-thing "clojure.core" "map" "map" 'function)
                :to-equal "c.core/map")
        (expect (cider-eldoc-format-thing '("java.lang.String") "" ".startsWith" 'function)
                :to-equal "j.l.String/.startsWith")
        (expect (cider-eldoc-format-thing class-names  "" ".length" 'function)
                :to-equal "(j.l.String j.l.StringBuffer j.l.CharSequence & 1 more)/.length"))))

  (describe "when cider-eldoc-ns-function is set to cider-last-ns-segment"
    (it "keeps only the last ns segment"
      (let ((cider-eldoc-ns-function #'cider-last-ns-segment))
        (expect (cider-eldoc-format-thing "clojure.core" "map" "map" 'function)
                :to-equal "core/map")
        (expect (cider-eldoc-format-thing '("java.lang.String") "" ".startsWith" 'function)
                :to-equal "String/.startsWith")
        (expect (cider-eldoc-format-thing class-names  "" ".length" 'function)
                :to-equal "(String StringBuffer CharSequence & 1 more)/.length")))))

(describe "cider-eldoc-beginning-of-sexp"
  (it "moves to the beginning of the sexp"
    (with-temp-buffer
      (clojure-mode)
      (save-excursion
        (insert "(a (b b) (c c) d)"))
      (search-forward "d")
      (cider-eldoc-beginning-of-sexp)
      (expect (point) :to-equal 2)
      (expect (char-after) :to-equal ?a)))

  (it "returns the number sexp the point was over or after"
    (with-temp-buffer
      (clojure-mode)
      (save-excursion
        (insert "(a (b b) (c c) d)"))
      (search-forward "d")
      (expect (cider-eldoc-beginning-of-sexp) :to-equal 4)
      (search-forward "a")
      (expect (cider-eldoc-beginning-of-sexp) :to-equal 1)))

  (it "returns nil if the maximum number of sexps to skip is exceeded"
    (with-temp-buffer
      (clojure-mode)
      (save-excursion
        (insert "(a (b b) (c c) d)"))
      (search-forward "d")
      (let ((cider-eldoc-max-num-sexps-to-skip 2))
        (expect (cider-eldoc-beginning-of-sexp) :to-be nil)
        (expect (point) :to-equal 4)))))

(describe "cider--eldoc-remove-dot"
  (it "removes the \".\" from the namespace qualified symbols"
    (expect (cider--eldoc-remove-dot "java.lang.String/.length")
            :to-equal "java.lang.String/length")
    (expect (cider--eldoc-remove-dot "clojure.string/blank?")
            :to-equal "clojure.string/blank?")
    (expect (cider--eldoc-remove-dot ".length")
            :to-equal ".length")
    (expect (cider--eldoc-remove-dot "map")
            :to-equal "map")))

(defun cider-eldoc-tests--current-sexp ()
  "Synchronously resolve `cider-eldoc-info-in-current-sexp' for tests.
Relies on the spied `cider-eldoc-info-async' invoking its callback synchronously."
  (let (captured)
    (cider-eldoc-info-in-current-sexp (lambda (result) (setq captured result)))
    captured))

(describe "cider-eldoc-info-in-current-sexp"
  (before-each
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-eldoc-info-async :and-call-fake
            (lambda (thing k)
              (funcall k (pcase thing
                           ("map" '("clojure.core" "map" (("f") ("f" "coll"))))
                           ("inc" '("clojure.core" "inc" (("x")))))))))

  (it "considers sym-at-point before the sym-at-sexp-beginning"
    (with-temp-buffer
      (clojure-mode)
      (save-excursion (insert "(map inc [1 2 3])"))
      ;; when cursor is on map, display its eldoc
      (search-forward "map")
      (expect (cider-eldoc-tests--current-sexp) :to-equal
              '("eldoc-info" ("clojure.core" "map" (("f") ("f" "coll"))) "thing" "map" "pos" 0))
      ;; when cursor is on inc, display its eldoc
      (search-forward "inc")
      (expect (cider-eldoc-tests--current-sexp) :to-equal
              '("eldoc-info" ("clojure.core" "inc" (("x"))) "thing" "inc" "pos" 0))
      ;; eldoc can be nil
      (search-forward "1")
      (expect (cider-eldoc-tests--current-sexp) :to-be nil)
      ;; when cursor is at the end of sexp, display eldoc of first symbol
      (search-forward "]")
      (expect (cider-eldoc-tests--current-sexp) :to-equal
              '("eldoc-info" ("clojure.core" "map" (("f") ("f" "coll"))) "thing" "map" "pos" 2))))

  (it "respects the value of `cider-eldoc-display-for-symbol-at-point'"
    (let ((cider-eldoc-display-for-symbol-at-point nil))
      (with-temp-buffer
        (clojure-mode)
        (save-excursion (insert "(map inc [1 2 3])"))
        ;; when cursor is on map, display its eldoc
        (search-forward "map")
        (expect (cider-eldoc-tests--current-sexp) :to-equal
                '("eldoc-info" ("clojure.core" "map" (("f") ("f" "coll"))) "thing" "map" "pos" 0))
        ;; when cursor is on inc, still display eldoc of map
        (search-forward "inc")
        (expect (cider-eldoc-tests--current-sexp) :to-equal
                '("eldoc-info" ("clojure.core" "map" (("f") ("f" "coll"))) "thing" "map" "pos" 1))
        ;; eldoc can be nil
        (search-forward "1")
        (expect (cider-eldoc-tests--current-sexp) :to-be nil)
        ;; when cursor is at the end of sexp, display eldoc of first symbol
        (search-forward "]")
        (expect (cider-eldoc-tests--current-sexp) :to-equal
                '("eldoc-info" ("clojure.core" "map" (("f") ("f" "coll"))) "thing" "map" "pos" 2)))))

  (describe "interop forms"
    (before-each
      (spy-on 'cider-connected-p :and-return-value t)
      (spy-on 'cider-eldoc-info-async :and-call-fake
              (lambda (thing k)
                (funcall k (pcase thing
                             (".length" '(("java.lang.String" "java.lang.StringBuffer" "java.lang.CharSequence" "java.lang.StringBuilder") ".length" (("this"))))
                             ("java.lang.String/length" '(("java.lang.String") ".length" (("this")))))))))

    (describe "when class name is not given before interop forms"
      (it "includes all possible class names in eldoc"
        (with-temp-buffer
          (clojure-mode)
          (save-excursion (insert "(.length \"abc\")"))
          (search-forward ".length")
          (expect (cider-eldoc-tests--current-sexp) :to-equal
                  '("eldoc-info" (("java.lang.String" "java.lang.StringBuffer" "java.lang.CharSequence" "java.lang.StringBuilder") ".length" (("this"))) "thing" ".length" "pos" 0)))))

    (describe "when class name is given before interop forms"
      (it "includes just the given class name in eldoc"
        (with-temp-buffer
          (clojure-mode)
          (save-excursion (insert "(java.lang.String/.length \"abc\")"))
          (search-forward ".length")
          (expect (cider-eldoc-tests--current-sexp) :to-equal
                  '("eldoc-info" (("java.lang.String") ".length" (("this"))) "thing" "java.lang.String/.length" "pos" 0)))))))

(describe "cider-eldoc"
  (before-each
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider--eldoc-edn-file-p :and-return-value nil))
  (it "Should call cider-eldoc-format-variable for vars"
    (let* ((info '("ns" "clojure.core" "symbol" "foo" "type" "variable" "docstring" "test docstring")))
      (spy-on 'cider-eldoc-info-in-current-sexp :and-call-fake
              (lambda (k) (funcall k `("thing" "foo" "pos" 0 "eldoc-info" ,info))))
      (spy-on 'cider-eldoc-format-variable)
      (cider-eldoc #'ignore)
      (expect 'cider-eldoc-format-variable :to-have-been-called-with "foo" info)))

  (it "Should call cider-eldoc-format-special-form for special forms"
    (let* ((info '("ns" "clojure.core" "symbol" "if" "type" "special-form" "arglists" ("special form arglist"))))
      (spy-on 'cider-eldoc-info-in-current-sexp :and-call-fake
              (lambda (k) (funcall k `("thing" "if" "pos" 0 "eldoc-info" ,info))))
      (spy-on 'cider-eldoc-format-special-form)
      (cider-eldoc #'ignore)
      (expect 'cider-eldoc-format-special-form :to-have-been-called-with "if" 0 info)))

  (it "Should call cider-eldoc-format-function for functions"
    (let* ((info '("ns" "foo.bar" "symbol" "a-fn" "type" "function" "arglists" ("function arglist"))))
      (spy-on 'cider-eldoc-info-in-current-sexp :and-call-fake
              (lambda (k) (funcall k `("thing" "a-fn" "pos" 0 "eldoc-info" ,info))))
      (spy-on 'cider-eldoc-format-function)
      (cider-eldoc #'ignore)
      (expect 'cider-eldoc-format-function :to-have-been-called-with "a-fn" 0 info)))

  (it "Should call cider-eldoc-format-function for macros"
    (let* ((info '("ns" "clojure.core" "symbol" "a-macro" "type" "macro" "arglists" ("macro arglist"))))
      (spy-on 'cider-eldoc-info-in-current-sexp :and-call-fake
              (lambda (k) (funcall k `("thing" "a-macro" "pos" 0 "eldoc-info" ,info))))
      (spy-on 'cider-eldoc-format-function)
      (cider-eldoc #'ignore)
      (expect 'cider-eldoc-format-function :to-have-been-called-with "a-macro" 0 info))))

(describe "cider-eldoc-format-sym-doc"
  :var (eldoc-echo-area-use-multiline-p)
  (before-each
    (spy-on 'window-width :and-return-value 177))

  (it "returns the formatted eldoc string"
    (expect (cider-eldoc-format-sym-doc "kubaru.core/plane" "kubaru.core" "Simple docstring.")
            :to-equal "kubaru.core/plane: Simple docstring."))


  (describe "specifications for eldoc-echo-area-use-multiline-p"
    (describe "when its value is t"
      (before-each
        (setq eldoc-echo-area-use-multiline-p t))
      (it "does not truncate anything"
        (expect (cider-eldoc-format-sym-doc "kubaru.core/plane" "kubaru.core" "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
                :to-equal "kubaru.core/plane: aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
        (expect (cider-eldoc-format-sym-doc "kubaru.core/plane" "kubaru.core" "Line 1.\nLine 2.\nLine 3.")
                :to-equal "kubaru.core/plane: Line 1.\nLine 2.\nLine 3.")))


    (describe "when its value is truncate-sym-name-if-fit"
      (before-each
        (setq eldoc-echo-area-use-multiline-p 'truncate-sym-name-if-fit))
      (it "doesn't truncate anything if docstring doesn't fit"
        (expect (cider-eldoc-format-sym-doc "kubaru.core/plane" "kubaru.core" "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
                :to-equal "kubaru.core/plane: aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"))

      (it "truncates the symbol name with cider-abbreviate-ns"
        (expect (cider-eldoc-format-sym-doc "kubaru.core/plane" "kubaru.core" "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
                :to-equal "k.core/plane: aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"))

      (it "truncates the symbol name with cider-last-ns-segment"
        (expect (cider-eldoc-format-sym-doc "kubaru.core/plane" "kubaru.core" "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
                :to-equal "core/plane: aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"))

      (it "leaves out the namespace if the var is in current namespace"
        (spy-on 'cider-current-ns :and-return-value "kubaru.core")
        (expect (cider-eldoc-format-sym-doc "kubaru.core/plane" "kubaru.core" "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
                :to-equal "plane: aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"))

      ;; this case would be different when it is nil
      (it "returns as is if truncating the symbol doesn't make it fit"
        ;; notice that the T is not deleted
        (expect (cider-eldoc-format-sym-doc "kubaru.core/plane" "kubaru.core" "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaT")
                :to-equal "kubaru.core/plane: aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaT"))

      (describe "when the docstring spans multiple lines"
        (it "returns it as is"
          (expect (cider-eldoc-format-sym-doc "kubaru.core/plane" "kubaru.core" "Line 1.\nLine 2.\nLine 3.")
                  :to-equal "kubaru.core/plane: Line 1.\nLine 2.\nLine 3."))))


    (describe "when its value is nil"
      (before-each
        (setq eldoc-echo-area-use-multiline-p nil))
      (it "leaves out the symbol name and truncates the docstring"
        ;; notice the missing T from the result
        (expect (cider-eldoc-format-sym-doc "kubaru.core/plane" "kubaru.core" "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaT")
                :to-equal "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"))

      (describe "when the docstring spans multiple lines"
        (it "returns tries to display the var with the first line"
          (expect (cider-eldoc-format-sym-doc "kubaru.core/plane" "kubaru.core" "Line 1.\nLine 2.\nLine 3.")
                  :to-equal "kubaru.core/plane: Line 1."))))))

(describe "cider-eldoc--parse-arglists"
  (it "splits the arglists the lookup op prints"
    (expect (cider-eldoc--parse-arglists "([x] [x y & more])")
            :to-equal '(("x") ("x" "y" "&" "more"))))

  (it "keeps a destructuring form as one argument"
    (expect (cider-eldoc--parse-arglists "([f {:keys [a b], :as opts} [c & ds]])")
            :to-equal '(("f" "{:keys [a b], :as opts}" "[c & ds]"))))

  (it "reads arglists that come without the surrounding list"
    (expect (cider-eldoc--parse-arglists "[test & body]\n[]")
            :to-equal '(("test" "&" "body") nil)))

  (it "gives up on what doesn't read"
    (expect (cider-eldoc--parse-arglists "([x") :to-be nil)
    (expect (cider-eldoc--parse-arglists "") :to-be nil)))

(describe "cider-eldoc--use-lookup-p"
  (before-each
    (spy-on 'cider-eldoc--use-info-view-p :and-return-value nil))

  (it "is non-nil for a server with a lookup op and no eldoc op"
    (spy-on 'cider-nrepl-op-supported-p :and-call-fake
            (lambda (op &rest _) (equal op "lookup")))
    (expect (cider-eldoc--use-lookup-p) :to-be-truthy))

  (it "is non-nil when the lookup is done with an evaluation"
    (with-temp-buffer
      (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
      (spy-on 'cider-current-repl :and-return-value (current-buffer))
      (spy-on 'cider-eval-fallback-p :and-call-fake
              (lambda (op &rest _) (equal op "lookup")))
      (expect (cider-eldoc--use-lookup-p) :to-be-truthy)))

  (it "is nil for a server with an eldoc op"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (expect (cider-eldoc--use-lookup-p) :to-be nil)))

(describe "cider-eldoc--lookup-response"
  (it "makes an eldoc response out of a function"
    (let ((response (cider-eldoc--lookup-response
                     (nrepl-dict "ns" "clojure.string" "name" "join"
                                 "arglists-str" "([coll] [separator coll])"
                                 "doc" "Joins." "protocol" ""))))
      (expect (nrepl-dict-get response "arglists") :to-equal '(("coll") ("separator" "coll")))
      (expect (nrepl-dict-get response "kind") :to-equal "function")
      (expect (nrepl-dict-get response "ns") :to-equal "clojure.string")
      (expect (nrepl-dict-get response "doc") :to-equal "Joins.")))

  (it "tells macros and special forms apart"
    (expect (nrepl-dict-get (cider-eldoc--lookup-response
                             (nrepl-dict "ns" "clojure.core" "name" "when" "macro" "true"
                                         "arglists-str" "([test & body])"))
                            "kind")
            :to-equal "macro")
    (let ((response (cider-eldoc--lookup-response
                     (nrepl-dict "ns" "clojure.core" "name" "if" "special-form" "true"
                                 "arglists-str" ""
                                 "forms" '(("if" "test" "then" "else?"))))))
      (expect (nrepl-dict-get response "kind") :to-equal "special-form")
      (expect (nrepl-dict-get response "arglists") :to-equal '(("if" "test" "then" "else?")))))

  (it "prints the nested parts of a special form's signature"
    (expect (nrepl-dict-get (cider-eldoc--lookup-response
                             (nrepl-dict "ns" "clojure.core" "name" "let" "special-form" "true"
                                         "forms" '(("let" ("bindings*") "exprs*"))))
                            "arglists")
            :to-equal '(("let" "[bindings*]" "exprs*"))))

  (it "shows a var without arguments by its docstring"
    (expect (nrepl-dict-get (cider-eldoc--lookup-response
                             (nrepl-dict "ns" "demo" "name" "answer" "doc" "The answer."))
                            "kind")
            :to-equal "variable"))

  (it "has nothing to show for an unknown symbol or a bare var"
    (expect (cider-eldoc--lookup-response nil) :to-be nil)
    (expect (cider-eldoc--lookup-response (nrepl-dict "ns" "demo" "name" "x")) :to-be nil)))

(describe "cider-eldoc--legacy-signature"
  (it "keeps a var as it is"
    (let ((signature (cider-eldoc--legacy-signature
                      (nrepl-dict "ns" "clojure.core" "name" "map" "type" "function"
                                  "eldoc" '(("f") ("f" "coll")) "docstring" "Maps."))))
      (expect (nrepl-dict-get signature "kind") :to-equal "function")
      (expect (nrepl-dict-get signature "ns") :to-equal "clojure.core")
      (expect (nrepl-dict-get signature "arglists") :to-equal '(("f") ("f" "coll")))
      (expect (nrepl-dict-get signature "doc") :to-equal "Maps.")))

  (it "makes a method out of a member with arglists"
    (let ((one (cider-eldoc--legacy-signature
                (nrepl-dict "class" '("java.lang.String") "member" "length"
                            "type" "function" "eldoc" '(("this")))))
          (many (cider-eldoc--legacy-signature
                 (nrepl-dict "class" '("java.lang.String" "java.lang.StringBuilder")
                             "member" "length" "type" "function" "eldoc" '(("this"))))))
      (expect (nrepl-dict-get one "kind") :to-equal "method")
      (expect (nrepl-dict-get one "class") :to-equal "java.lang.String")
      (expect (nrepl-dict-get many "classes")
              :to-equal '("java.lang.String" "java.lang.StringBuilder"))
      (expect (cider-plist-get (cider-eldoc--signature-plist one) "symbol") :to-equal ".length")))

  (it "keeps the name of a field"
    (let ((signature (cider-eldoc--legacy-signature
                      (nrepl-dict "class" '("java.lang.Integer") "member" "MAX_VALUE"
                                  "type" "variable" "docstring" "The largest int."))))
      (expect (cider-plist-get (cider-eldoc--signature-plist signature) "symbol")
              :to-equal "MAX_VALUE")
      (expect (cider-plist-get (cider-eldoc--signature-plist signature) "ns")
              :to-equal "java.lang.Integer")))

  (it "shows a class by its name"
    (let ((signature (cider-eldoc--legacy-signature
                      (nrepl-dict "class" '("java.lang.String") "name" "String" "type" "variable"
                                  "docstring" "Strings."))))
      (expect (nrepl-dict-get signature "kind") :to-equal "class")
      (expect (cider-plist-get (cider-eldoc--signature-plist signature) "symbol")
              :to-equal "java.lang.String")))

  (it "has nothing for no response"
    (expect (cider-eldoc--legacy-signature nil) :to-be nil)))

(describe "cider-eldoc--use-lookup-p"
  (it "is for servers with the lookup op and no eldoc op"
    (spy-on 'cider-nrepl-op-supported-p :and-call-fake (lambda (op &rest _) (equal op "lookup")))
    (expect (cider-eldoc--use-lookup-p) :to-be-truthy))

  (it "leaves a server with the eldoc op alone"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (expect (cider-eldoc--use-lookup-p) :not :to-be-truthy)))

(describe "cider-eldoc--use-info-view-p"
  (before-each
    (spy-on 'cider-current-repl :and-return-value 'repl))

  (it "is for a cider-nrepl whose info op takes a view"
    (dolist (version '("0.66.0-alpha2" "0.66.0" "1.0.0"))
      (spy-on 'nrepl-aux-info :and-return-value (nrepl-dict "version-string" version))
      (expect (cider-eldoc--use-info-view-p) :to-be-truthy)))

  (it "leaves an older cider-nrepl and other servers alone"
    (dolist (version '("0.66.0-alpha1" "0.65.1" nil "TODO"))
      (spy-on 'nrepl-aux-info :and-return-value (when version (nrepl-dict "version-string" version)))
      (expect (cider-eldoc--use-info-view-p) :not :to-be-truthy))))

(describe "cider-eldoc-info"
  (before-each
    (spy-on 'cider-current-repl :and-return-value 'repl)
    (spy-on 'cider-current-ns :and-return-value "user")
    (spy-on 'cider-completion-get-context :and-return-value "nil")
    (spy-on 'cider-eldoc--use-info-view-p :and-return-value t))

  (it "asks the info op for its eldoc view where the server has it"
    (spy-on 'cider-nrepl-sync-request :and-return-value
            (nrepl-dict "status" '("done") "name" "String" "kind" "constructor"
                        "class" "java.lang.String" "arglists" '(() ("original"))))
    (with-temp-buffer
      (let ((info (cider-eldoc-info "String.")))
        (expect (lax-plist-get (car (spy-calls-args-for 'cider-nrepl-sync-request 0)) "view")
                :to-equal "eldoc")
        (expect (cider-plist-get info "symbol") :to-equal "new")
        (expect (cider-plist-get info "arglists") :to-equal '(() ("original"))))))

  (it "still shows something for the constructor of a class the server doesn't know"
    (spy-on 'cider-nrepl-sync-request :and-return-value
            (nrepl-dict "status" '("done" "no-info")))
    (with-temp-buffer
      (expect (cider-plist-get (cider-eldoc-info "Unknown.") "arglists") :to-equal '(("args*")))
      (expect (cider-eldoc-info "unknown") :to-be nil)
      ;; the request may have been given up, so the miss isn't remembered
      (expect (cider-eldoc--cached (cider-eldoc--cache-key "unknown")) :to-be nil))))

(describe "cider-eldoc-info-async"
  (before-each
    (spy-on 'cider-eldoc--lookup-applicable-p :and-return-value t)
    (spy-on 'cider-eldoc--use-info-view-p :and-return-value nil))

  (it "asks the server once for a symbol it knows"
    (spy-on 'cider-eldoc--request-async :and-call-fake
            (lambda (_thing k)
              (funcall k (nrepl-dict "name" "inc" "kind" "function" "ns" "clojure.core"
                                     "arglists" '(("x"))))))
    (with-temp-buffer
      (let (first second)
        (cider-eldoc-info-async "inc" (lambda (info) (setq first info)))
        (cider-eldoc-info-async "inc" (lambda (info) (setq second info)))
        (expect (cider-plist-get first "arglists") :to-equal '(("x")))
        (expect second :to-equal first)
        (expect 'cider-eldoc--request-async :to-have-been-called-times 1))))

  (it "asks the server once for a symbol it knows nothing of"
    (spy-on 'cider-eldoc--request-async :and-call-fake
            (lambda (_thing k) (funcall k nil)))
    (with-temp-buffer
      (let ((first 'unset) (second 'unset))
        (cider-eldoc-info-async "local" (lambda (info) (setq first info)))
        (cider-eldoc-info-async "local" (lambda (info) (setq second info)))
        (expect first :to-be nil)
        (expect second :to-be nil)
        (expect 'cider-eldoc--request-async :to-have-been-called-times 1))))

  (it "asks every time for a member that comes without its class"
    (spy-on 'cider-eldoc--request-async :and-call-fake
            (lambda (_thing k)
              (funcall k (nrepl-dict "name" "close" "kind" "method" "class" "java.io.Reader"))))
    (with-temp-buffer
      (cider-eldoc-info-async ".close" #'ignore)
      (cider-eldoc-info-async ".close" #'ignore)
      (expect 'cider-eldoc--request-async :to-have-been-called-times 2)))

  (it "asks again in another namespace"
    (spy-on 'cider-eldoc--request-async :and-call-fake
            (lambda (_thing k) (funcall k nil)))
    (with-temp-buffer
      (spy-on 'cider-current-ns :and-return-value "one")
      (cider-eldoc-info-async "local" #'ignore)
      (spy-on 'cider-current-ns :and-return-value "two")
      (cider-eldoc-info-async "local" #'ignore)
      (expect 'cider-eldoc--request-async :to-have-been-called-times 2)))

  (it "asks again once signatures may have changed"
    (spy-on 'cider-eldoc--request-async :and-call-fake
            (lambda (_thing k) (funcall k nil)))
    (with-temp-buffer
      (cider-eldoc-info-async "local" #'ignore)
      (cider-eldoc-clear-cache)
      (cider-eldoc-info-async "local" #'ignore)
      (expect 'cider-eldoc--request-async :to-have-been-called-times 2)))

  (it "remembers the answer in the buffer that asked"
    (let (answer)
      (spy-on 'cider-eldoc--request-async :and-call-fake
              (lambda (_thing k) (setq answer k)))
      (with-temp-buffer
        (cider-eldoc-info-async "inc" #'ignore)
        (let ((asking (current-buffer)))
          ;; the answer arrives while another buffer is current
          (with-temp-buffer
            (funcall answer (nrepl-dict "name" "inc" "kind" "function" "ns" "clojure.core"))
            (expect (cider-eldoc--cached (cider-eldoc--cache-key "inc")) :to-be nil))
          (with-current-buffer asking
            (expect (cider-plist-get (cider-eldoc--cached (cider-eldoc--cache-key "inc")) "symbol") :to-equal "inc")))))))

(describe "cider-eldoc--signature-plist"
  (it "keeps a var with its namespace"
    (let ((info (cider-eldoc--signature-plist
                 (nrepl-dict "name" "map" "kind" "function" "ns" "clojure.core"
                             "arglists" '(("f") ("f" "coll")) "doc" "Maps."))))
      (expect (cider-plist-get info "ns") :to-equal "clojure.core")
      (expect (cider-plist-get info "symbol") :to-equal "map")
      (expect (cider-plist-get info "arglists") :to-equal '(("f") ("f" "coll")))
      (expect (cider-plist-get info "docstring") :to-equal "Maps.")
      (expect (cider-eldoc-thing-type info) :to-be 'fn)))

  (it "names the members of a class the way they're called"
    (dolist (case '(("method" "length" ".length")
                    ("static-method" "parseInt" "parseInt")
                    ("field" "x" ".-x")
                    ("static-field" "MAX_VALUE" "MAX_VALUE")
                    ("constructor" "String" "new")))
      (let ((info (cider-eldoc--signature-plist
                   (nrepl-dict "name" (nth 1 case) "kind" (nth 0 case) "class" "java.lang.String"))))
        (expect (cider-plist-get info "ns") :to-equal "java.lang.String")
        (expect (cider-plist-get info "symbol") :to-equal (nth 2 case)))))

  (it "keeps all the classes of a member that more than one has"
    (let ((info (cider-eldoc--signature-plist
                 (nrepl-dict "name" "length" "kind" "method"
                             "classes" '("java.lang.String" "java.lang.StringBuilder")))))
      (expect (cider-plist-get info "ns") :to-equal '("java.lang.String" "java.lang.StringBuilder"))))

  (it "shows a class and a namespace by their names alone"
    (let ((class (cider-eldoc--signature-plist
                  (nrepl-dict "name" "String" "kind" "class" "class" "java.lang.String")))
          (ns (cider-eldoc--signature-plist
               (nrepl-dict "name" "clojure.string" "kind" "namespace" "ns" "clojure.string"))))
      (expect (cider-plist-get class "ns") :to-be nil)
      (expect (cider-plist-get class "symbol") :to-equal "java.lang.String")
      (expect (cider-eldoc-thing-type class) :to-be 'var)
      (expect (cider-plist-get ns "ns") :to-be nil)
      (expect (cider-plist-get ns "symbol") :to-equal "clojure.string"))))

(describe "cider-eldoc--render with a signature"
  (before-each
    (spy-on 'cider-current-ns :and-return-value "user"))

  (it "shows a static method under its class, with the types of its arguments"
    (let ((info (cider-eldoc--signature-plist
                 (nrepl-dict "name" "parseInt" "kind" "static-method" "class" "java.lang.Integer"
                             "arglists" '(("s") ("s" "radix"))
                             "argtypes" '(("String") ("String" "int"))))))
      (expect (substring-no-properties
               (cider-eldoc--render (list "eldoc-info" info "thing" "Integer/parseInt" "pos" 0)))
              :to-equal "java.lang.Integer/parseInt: ([^String s] [^String s ^int radix])")))

  (it "leaves an argument without a type alone"
    (let ((info (cider-eldoc--signature-plist
                 (nrepl-dict "name" "length" "kind" "method" "class" "java.lang.String"
                             "arglists" '(("this")) "argtypes" '((""))))))
      (expect (substring-no-properties
               (cider-eldoc--render (list "eldoc-info" info "thing" ".length" "pos" 1)))
              :to-equal "java.lang.String/.length: ([this])")))

  (it "shows the constructors of a class"
    (let ((info (cider-eldoc--signature-plist
                 (nrepl-dict "name" "String" "kind" "constructor" "class" "java.lang.String"
                             "arglists" '(() ("original")) "argtypes" '(() ("String"))))))
      (expect (substring-no-properties
               (cider-eldoc--render (list "eldoc-info" info "thing" "String." "pos" 0)))
              :to-equal "java.lang.String/new: ([] [^String original])")))

  (it "shows a static field by its docstring"
    (let ((eldoc-echo-area-use-multiline-p t)
          (info (cider-eldoc--signature-plist
                 (nrepl-dict "name" "MAX_VALUE" "kind" "static-field" "class" "java.lang.Integer"
                             "doc" "The largest int."))))
      (expect (substring-no-properties
               (cider-eldoc--render (list "eldoc-info" info "thing" "Integer/MAX_VALUE" "pos" 0)))
              :to-equal "java.lang.Integer/MAX_VALUE: The largest int."))))

(describe "cider-eldoc--request-async"
  (before-each
    (spy-on 'nrepl-aux-info))

  (it "asks the info op for its eldoc view where the server has it"
    (let (request result)
      (spy-on 'cider-current-repl :and-return-value 'repl)
      (spy-on 'cider-current-ns :and-return-value "user")
      (spy-on 'cider-completion-get-context :and-return-value "nil")
      (spy-on 'cider-eldoc--use-info-view-p :and-return-value t)
      (spy-on 'nrepl--mark-id-completed)
      (spy-on 'cider-nrepl-send-request :and-call-fake
              (lambda (req callback &rest _)
                (setq request req)
                (funcall callback
                         (nrepl-dict "id" "1" "status" '("done")
                                     "name" "inc" "kind" "function" "ns" "clojure.core"
                                     "arglists" '(("x"))))))
      (cider-eldoc--request-async "inc" (lambda (r) (setq result r)))
      (expect (lax-plist-get request "op") :to-equal "cider/info")
      (expect (lax-plist-get request "view") :to-equal "eldoc")
      (expect (nrepl-dict-get result "arglists") :to-equal '(("x")))))

  (it "calls back with nil when the info op knows nothing of the symbol"
    (let ((result 'unset))
      (spy-on 'cider-current-repl :and-return-value 'repl)
      (spy-on 'cider-current-ns :and-return-value "user")
      (spy-on 'cider-completion-get-context :and-return-value "nil")
      (spy-on 'cider-eldoc--use-info-view-p :and-return-value t)
      (spy-on 'nrepl--mark-id-completed)
      (spy-on 'cider-nrepl-send-request :and-call-fake
              (lambda (_req callback &rest _)
                (funcall callback (nrepl-dict "id" "1" "status" '("done" "no-info")))))
      (cider-eldoc--request-async "nope" (lambda (r) (setq result r)))
      (expect result :to-be nil)))

  (it "retires the request id and calls back once done"
    (spy-on 'cider-current-repl :and-return-value 'conn)
    (spy-on 'cider-current-ns :and-return-value "user")
    (spy-on 'cider-completion-get-context :and-return-value "nil")
    (spy-on 'nrepl--mark-id-completed)
    (spy-on 'cider-nrepl-send-request :and-call-fake
            (lambda (_request callback &rest _)
              (funcall callback '(dict "status" ("done") "id" "7" "eldoc" (("x"))))))
    (let (result)
      (cider-eldoc--request-async "foo" (lambda (r) (setq result r)))
      ;; the pending request is retired so the table doesn't grow every lookup
      (expect 'nrepl--mark-id-completed :to-have-been-called-with "7")
      ;; and the accumulated dict is handed to the continuation
      (expect (nrepl-dict-get result "arglists") :to-equal '(("x")))))

  (it "calls back with nil when the server has no eldoc for the symbol"
    (spy-on 'cider-current-repl :and-return-value 'conn)
    (spy-on 'cider-current-ns :and-return-value "user")
    (spy-on 'cider-completion-get-context :and-return-value "nil")
    (spy-on 'nrepl--mark-id-completed)
    (spy-on 'cider-nrepl-send-request :and-call-fake
            (lambda (_request callback &rest _)
              (funcall callback '(dict "status" ("done" "no-eldoc") "id" "8"))))
    (let ((called 'unset))
      (cider-eldoc--request-async "xs" (lambda (r) (setq called r)))
      (expect 'nrepl--mark-id-completed :to-have-been-called-with "8")
      (expect called :to-be nil)))

  (it "looks the symbol up on a server without the eldoc op"
    (let (request result)
      (spy-on 'cider-current-repl :and-return-value 'repl)
      (spy-on 'cider-current-ns :and-return-value "user")
      (spy-on 'cider-eldoc--use-lookup-p :and-return-value t)
      (spy-on 'nrepl--mark-id-completed)
      (spy-on 'cider-nrepl-send-request :and-call-fake
              (lambda (req callback &rest _)
                (setq request req)
                (funcall callback
                         (nrepl-dict "id" "1" "status" '("done")
                                     "info" (nrepl-dict "ns" "clojure.core" "name" "inc"
                                                        "arglists-str" "([x])")))))
      (cider-eldoc--request-async "inc" (lambda (r) (setq result r)))
      (expect (lax-plist-get request "op") :to-equal "lookup")
      (expect (lax-plist-get request "sym") :to-equal "inc")
      (expect (nrepl-dict-get result "arglists") :to-equal '(("x")))))

  (it "calls back with nil when there is no connection"
    (spy-on 'cider-current-repl :and-return-value nil)
    (let ((called 'unset))
      (cider-eldoc--request-async "foo" (lambda (r) (setq called r)))
      (expect called :to-be nil))))
