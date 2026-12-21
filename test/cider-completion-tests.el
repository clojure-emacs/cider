;;; cider-completion-tests.el  -*- lexical-binding: t; -*-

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
(require 'cider-completion)
(require 'cider-test-utils "test/utils/cider-test-utils")

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider-completion--enable-default-style"
  (it "enables the cider style once, however many buffers ask for it"
    (let ((completion-category-overrides nil)
          (cider-completion--style-configured nil))
      (cider-completion--enable-default-style)
      (cider-completion--enable-default-style)
      (expect completion-category-overrides :to-equal '((cider (styles cider basic))))))

  (it "leaves the style off once it was turned off"
    (let ((completion-category-overrides nil)
          (cider-completion--style-configured nil))
      (cider-enable-cider-completion-style -1)
      (cider-completion--enable-default-style)
      (expect completion-category-overrides :to-equal nil)))

  (it "leaves the styles chosen for the cider category alone"
    (let ((completion-category-overrides '((cider (styles orderless))))
          (cider-completion--style-configured nil))
      (cider-completion--enable-default-style)
      (expect completion-category-overrides :to-equal '((cider (styles orderless)))))
    (let ((completion-category-overrides nil)
          (cider-completion--style-configured nil))
      (cider-enable-flex-completion)
      (cider-completion--enable-default-style)
      (expect completion-category-overrides :to-equal '((cider (styles flex basic))))))

  (it "enables the style again when the overrides were reset, or have no styles"
    (let ((completion-category-overrides nil)
          (cider-completion--style-configured nil))
      (cider-completion--enable-default-style)
      (setq completion-category-overrides '((file (styles basic))))
      (cider-completion--enable-default-style)
      (expect (alist-get 'cider completion-category-overrides)
              :to-equal '((styles cider basic))))
    (let ((completion-category-overrides '((cider (cycle . 3))))
          (cider-completion--style-configured nil))
      (cider-completion--enable-default-style)
      (expect (alist-get 'cider completion-category-overrides)
              :to-equal '((styles cider basic) (cycle . 3))))))

(describe "cider-enable-cider-completion-style"
  (it "doesn't list the cider style twice"
    (let ((completion-category-overrides nil)
          (cider-completion--style-configured nil))
      (cider-enable-cider-completion-style)
      (cider-enable-cider-completion-style)
      (expect completion-category-overrides :to-equal '((cider (styles cider basic)))))))

(describe "cider-enable-flex-completion"
  (when (>= emacs-major-version 27)
    (it "adds `flex' and `basic' as a fallback"
      (let ((completion-category-overrides nil))
        (cider-enable-flex-completion)
        (expect (member 'flex (assq 'styles (assq 'cider completion-category-overrides)))
                :to-be-truthy)
        (expect (member 'basic (assq 'styles (assq 'cider completion-category-overrides)))
                :to-be-truthy)
        (expect completion-category-overrides
                :to-equal '((cider (styles flex basic))))))

    (it "doesn't add `cycle'"
      (let ((completion-category-overrides nil))
        (cider-enable-flex-completion)
        (expect (assq 'cycle (assq 'cider completion-category-overrides))
                :to-be nil)))

    (it "adds just `flex' if there is another style present"
      (let ((completion-category-overrides '((cider (styles partial-completion)))))
        (cider-enable-flex-completion)
        (expect (member 'flex (assq 'styles (assq 'cider completion-category-overrides)))
                :to-be-truthy)
        (expect (member 'partial-completion (assq 'styles (assq 'cider completion-category-overrides)))
                :to-be-truthy)
        (expect (member 'basic (assq 'styles (assq 'cider completion-category-overrides)))
                :to-be nil)))

    (it "doesn't re-add `flex' if already present, preserving `cycle' as well"
      (let ((completion-category-overrides '((cider (styles basic flex)
                                                    (cycle t)))))
        (cider-enable-flex-completion)
        (expect completion-category-overrides
                :to-equal '((cider (styles basic flex)
                                   (cycle t))))))))

(describe "cider-completion--parse-candidate-map"
  (it "keeps what the server said about the candidate as text properties"
    (let ((candidate (cider-completion--parse-candidate-map
                      (nrepl-dict "candidate" "map" "type" "function" "ns" "clojure.core"
                                  "arglists" '("[f]" "[f coll]")))))
      (expect candidate :to-equal "map")
      (expect (get-text-property 0 'type candidate) :to-equal "function")
      (expect (get-text-property 0 'ns candidate) :to-equal "clojure.core")
      (expect (get-text-property 0 'arglists candidate) :to-equal '("[f]" "[f coll]"))))

  (it "leaves out the properties the server didn't send"
    (let ((candidate (cider-completion--parse-candidate-map
                      (nrepl-dict "candidate" ":foo" "type" "keyword"))))
      (expect (get-text-property 0 'arglists candidate) :to-be nil))))

(describe "cider-sync-request:complete"
  (it "asks for the arglists of the candidates"
    (spy-on 'cider-current-ns :and-return-value "user")
    (spy-on 'cider-current-repl :and-return-value 'repl)
    (spy-on 'cider-nrepl-sync-request :and-return-value (nrepl-dict "completions" nil))
    (spy-on 'nrepl-aux-info :and-return-value (nrepl-dict "version-string" "0.64.1"))
    (cider-sync-request:complete "ma" "nil")
    (let ((request (car (spy-calls-args-for 'cider-nrepl-sync-request 0))))
      (expect (lax-plist-get request "extra-metadata")
              :to-equal '("arglists"))))

  (it "asks for the deprecated flag as well when cider-nrepl can send it"
    (spy-on 'cider-current-ns :and-return-value "user")
    (spy-on 'cider-current-repl :and-return-value 'repl)
    (spy-on 'cider-nrepl-sync-request :and-return-value (nrepl-dict "completions" nil))
    (dolist (version '("0.65.0-alpha1" "0.65.0" "0.65.1-SNAPSHOT" "1.0.0"))
      (spy-on 'nrepl-aux-info :and-return-value (nrepl-dict "version-string" version))
      (cider-sync-request:complete "ma" "nil")
      (let ((request (car (spy-calls-args-for 'cider-nrepl-sync-request
                                              (1- (spy-calls-count 'cider-nrepl-sync-request))))))
        (expect (lax-plist-get request "extra-metadata")
                :to-equal '("arglists" "deprecated")))))

  (it "leaves the deprecated flag out when the version is unknown"
    (spy-on 'cider-current-ns :and-return-value "user")
    (spy-on 'cider-current-repl :and-return-value 'repl)
    (spy-on 'cider-nrepl-sync-request :and-return-value (nrepl-dict "completions" nil))
    (dolist (version '(nil "what"))
      (spy-on 'nrepl-aux-info :and-return-value (nrepl-dict "version-string" version))
      (cider-sync-request:complete "ma" "nil")
      (let ((request (car (spy-calls-args-for 'cider-nrepl-sync-request
                                              (1- (spy-calls-count 'cider-nrepl-sync-request))))))
        (expect (lax-plist-get request "extra-metadata")
                :to-equal '("arglists"))))))

(describe "cider-company-deprecated"
  (it "tells a deprecated candidate by the flag the server sent"
    (let ((candidate (cider-completion--parse-candidate-map
                      (nrepl-dict "candidate" "replace-first-char" "type" "function"
                                  "deprecated" "true"))))
      (expect (cider-company-deprecated candidate) :to-be-truthy)))

  (it "is nil for a candidate without the flag"
    (expect (cider-company-deprecated
             (cider-completion--parse-candidate-map
              (nrepl-dict "candidate" "map" "type" "function")))
            :to-be nil)))

(describe "cider-company-docsig"
  (it "uses the arglists that came with the candidate, without a request"
    (spy-on 'cider-nrepl-sync-request)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (let ((candidate (cider-completion--parse-candidate-map
                      (nrepl-dict "candidate" "str/join" "type" "function"
                                  "ns" "clojure.string"
                                  "arglists" '("[coll]" "[separator coll]")))))
      (expect (substring-no-properties (cider-company-docsig candidate))
              :to-equal "clojure.string/join: ([coll] [separator coll])")
      (expect 'cider-nrepl-sync-request :not :to-have-been-called)))

  (it "gives a macro the face eldoc gives it"
    (let ((face (lambda (type)
                  (let ((docsig (cider-company-docsig
                                 (propertize "thing" 'type type 'ns "user"
                                             'arglists '("[x]")))))
                    (get-text-property (string-match "thing" docsig) 'face docsig)))))
      (expect (funcall face "macro") :to-be 'font-lock-keyword-face)
      (expect (funcall face "function") :to-be 'font-lock-function-name-face)))

  (it "keeps the properties of the candidate out of the signature"
    (let ((docsig (cider-company-docsig
                   (propertize "thing" 'type "function" 'arglists '("[x]")))))
      (expect docsig :to-equal "thing: ([x])")
      (expect (get-text-property 0 'arglists docsig) :to-be nil)))

  (it "asks eldoc about the macros documented as special forms"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-eldoc-info :and-return-value
            '("ns" "clojure.core" "symbol" "let"
              "arglists" (("let" "[bindings*]" "exprs*")) "type" "special-form"))
    (expect (substring-no-properties
             (cider-company-docsig
              (propertize "let" 'type "macro" 'ns "clojure.core"
                          'arglists '("[bindings & body]"))))
            :to-equal "clojure.core/let: ([let [bindings*] exprs*])")
    ;; A `let' from anywhere else is an ordinary macro.
    (expect (substring-no-properties
             (cider-company-docsig
              (propertize "let" 'type "macro" 'ns "my.core"
                          'arglists '("[bindings & body]"))))
            :to-equal "my.core/let: ([bindings & body])"))

  (it "asks cider-nrepl's eldoc when the candidate has no arglists"
    (spy-on 'cider-nrepl-op-supported-p :and-call-fake
            (lambda (op &rest _) (equal op "cider/eldoc")))
    (spy-on 'cider-eldoc-info :and-return-value
            '("ns" "clojure.core" "symbol" "inc" "arglists" (("x")) "type" "function"))
    (expect (substring-no-properties (cider-company-docsig "inc"))
            :to-equal "clojure.core/inc: ([x])"))

  (it "falls back to nREPL's lookup op when cider-nrepl isn't there"
    (spy-on 'cider-nrepl-op-supported-p :and-call-fake
            (lambda (op &rest _) (equal op "lookup")))
    (spy-on 'cider-sync-request:lookup :and-return-value
            (nrepl-dict "ns" "clojure.core" "name" "inc" "arglists-str" "([x])"))
    (expect (substring-no-properties (cider-company-docsig "inc"))
            :to-equal "clojure.core/inc: ([x])")
    ;; A frontend asks whenever the selection moves, so it can't block.
    (expect 'cider-sync-request:lookup
            :to-have-been-called-with "inc" nil 'abort-on-input))

  (it "has no signature for something lookup knows no arglists for"
    (spy-on 'cider-nrepl-op-supported-p :and-call-fake
            (lambda (op &rest _) (equal op "lookup")))
    (spy-on 'cider-sync-request:lookup :and-return-value
            (nrepl-dict "ns" "clojure.core" "name" "*out*" "arglists-str" ""))
    (expect (cider-company-docsig "*out*") :to-be nil)))

(describe "cider-complete-at-point"
  (before-each
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-complete :and-return-value
            (list (propertize "app.edn" 'type "resource")
                  (propertize "apply" 'type "function"))))

  (it "offers only resources inside the string of a resource call"
    (with-clojure-buffer "(io/resource \"ap|\")"
      (let ((capf (cider-complete-at-point)))
        (expect (buffer-substring (nth 0 capf) (nth 1 capf)) :to-equal "ap")
        (expect (all-completions "ap" (nth 2 capf)) :to-equal '("app.edn")))))

  (it "completes all of the string, whatever characters it holds"
    (with-clojure-buffer "(io/resource \"my| dir/fi\")"
      (let ((capf (cider-complete-at-point)))
        (expect (buffer-substring (nth 0 capf) (nth 1 capf)) :to-equal "my dir/fi")
        (all-completions "" (nth 2 capf))
        (expect 'cider-complete :to-have-been-called-with "my dir/fi"))))

  (it "leaves a string that names no resource to other completion functions"
    (with-clojure-buffer "(io/resource \"ap|\")"
      (expect (plist-get (nthcdr 3 (cider-complete-at-point)) :exclusive) :to-be 'no))
    (with-clojure-buffer "(ap|)"
      (expect (plist-member (nthcdr 3 (cider-complete-at-point)) :exclusive) :to-be nil)))

  (it "has an annotation and a kind for resources"
    (let ((candidate (propertize "app.edn" 'type "resource")))
      (expect (cider-completion--get-candidate-type candidate) :to-equal "rs")
      (expect (cider-company-symbol-kind candidate) :to-be 'file)))

  (it "stays out of any other string"
    (with-clojure-buffer "(println \"ap|\")"
      (expect (cider-complete-at-point) :to-be nil))
    (with-clojure-buffer "(io/resource [\"ap|\"])"
      (expect (cider-complete-at-point) :to-be nil)))

  (it "stays out of strings when the server has only nREPL's completions op"
    (spy-on 'cider-nrepl-op-supported-p :and-call-fake
            (lambda (op &rest _) (equal op "completions")))
    (with-clojure-buffer "(io/resource \"ap|\")"
      (expect (cider-complete-at-point) :to-be nil)))

  (it "offers everything outside strings"
    (with-clojure-buffer "(ap|)"
      (expect (all-completions "ap" (nth 2 (cider-complete-at-point)))
              :to-equal '("app.edn" "apply")))))

(describe "cider-affixate-symbol"
  (it "returns (candidate prefix suffix) triples carrying type/ns"
    (let* ((cand (propertize "map" 'type "function" 'ns "clojure.core"))
           (triple (car (cider-affixate-symbol (list cand)))))
      (expect (nth 0 triple) :to-equal "map")
      (expect (nth 1 triple) :to-equal "")
      (expect (nth 2 triple) :to-match "clojure.core")
      (expect (nth 2 triple) :to-match "<f>")))

  (it "left-pads suffixes so annotations align across candidates"
    (let* ((short (propertize "map" 'type "function" 'ns "clojure.core"))
           (long (propertize "reductions" 'type "function" 'ns "clojure.core"))
           (result (cider-affixate-symbol (list short long)))
           (col (lambda (triple)
                  (let ((cand (nth 0 triple))
                        (suffix (nth 2 triple)))
                    (+ (length cand)
                       (- (length suffix) (length (string-trim-left suffix))))))))
      (expect (funcall col (nth 0 result)) :to-equal (funcall col (nth 1 result)))))

  (it "produces empty affixes when annotations are disabled"
    (let ((cider-annotate-completion-candidates nil)
          (cand (propertize "map" 'type "function" 'ns "clojure.core")))
      (expect (cider-affixate-symbol (list cand)) :to-equal '(("map" "" ""))))))

(describe "cider--symbol-completion-table"
  (it "reports the `cider' category with annotation and affixation functions"
    (let* ((table (cider--symbol-completion-table))
           (md (cdr (funcall table "" nil 'metadata))))
      (expect (cdr (assq 'category md)) :to-equal 'cider)
      (expect (assq 'annotation-function md) :to-be-truthy)
      (expect (assq 'affixation-function md) :to-be-truthy)))

  (it "does not query the runtime until the input reaches the min length"
    (spy-on 'cider-complete :and-return-value '("reduce" "reductions"))
    (let ((cider-completion-symbol-prompt-min-length 2)
          (table (cider--symbol-completion-table)))
      (expect (all-completions "r" table) :to-equal nil)
      (expect 'cider-complete :not :to-have-been-called)
      (expect (all-completions "re" table) :to-have-same-items-as '("reduce" "reductions"))
      (expect 'cider-complete :to-have-been-called-with "re")))

  (it "caches per input, so repeated table calls make one query"
    (spy-on 'cider-complete :and-return-value '("map" "mapv" "mapcat"))
    (let ((table (cider--symbol-completion-table)))
      (all-completions "map" table)
      (try-completion "map" table)
      (test-completion "map" table)
      (expect (spy-calls-count 'cider-complete) :to-equal 1))))
