;;; cider-mode-tests.el  -*- lexical-binding: t; -*-

;; Copyright © 2026 Bozhidar Batsov and CIDER contributors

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
(require 'cider-mode)

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider--var-namespace"
  (it "returns the namespace of a var"
    (expect (cider--var-namespace "#'a/var-two") :to-equal "a")
    (expect (cider--var-namespace "#'a-two/var") :to-equal "a-two")
    (expect (cider--var-namespace "#'a.two-three.b/var-c") :to-equal "a.two-three.b")
    (expect (cider--var-namespace "a/var-two") :to-equal "a")
    (expect (cider--var-namespace "a-two/var") :to-equal "a-two")
    (expect (cider--var-namespace "a.two-three.b/var-c")
            :to-equal "a.two-three.b")))

(describe "cider-run"
  (it "has the buffers edited since they were loaded loaded first"
    (spy-on 'cider-ns-state-load-stale-buffers)
    (spy-on 'cider-nrepl-sync-request
            :and-return-value (nrepl-dict "vars" '("some.ns/-main")))
    (spy-on 'cider-interactive-eval)
    (cider-run)
    (expect 'cider-ns-state-load-stale-buffers :to-have-been-called-with 'run))

  (it "completes the function to run, with -main as the default"
    (spy-on 'cider--read-symbol :and-return-value "start")
    (spy-on 'cider-nrepl-sync-request
            :and-return-value (nrepl-dict "var-list" "(#'some.ns/start)"))
    (spy-on 'cider-interactive-eval)
    (let ((current-prefix-arg '(4)))
      (call-interactively #'cider-run))
    (expect 'cider--read-symbol :to-have-been-called-with "Function name" "-main")
    (expect 'cider-interactive-eval :to-have-been-called-with "(#'some.ns/start)"))

  (it "runs the only var by that name, as a list of names has it"
    (spy-on 'cider-nrepl-sync-request
            :and-return-value (nrepl-dict "vars" '("some.ns/-main")
                                          "var-list" "(#'some.ns/-main)"))
    (spy-on 'cider-interactive-eval)
    (cider-run)
    (expect 'cider-interactive-eval :to-have-been-called-with "(#'some.ns/-main)"))

  (it "asks for the namespace when several have a var by that name"
    (spy-on 'cider-nrepl-sync-request
            :and-return-value (nrepl-dict "vars" '("a.core/-main" "b.core/-main")))
    (spy-on 'completing-read :and-return-value "b.core")
    (spy-on 'cider-interactive-eval)
    (let ((cider--namespace-history nil))
      (cider-run))
    (expect (nth 1 (spy-calls-args-for 'completing-read 0))
            :to-equal '("a.core" "b.core"))
    (expect 'cider-interactive-eval :to-have-been-called-with "(#'b.core/-main)"))

  (it "reads the printed list of vars an older cider-nrepl has"
    (spy-on 'cider-nrepl-sync-request
            :and-return-value (nrepl-dict "var-list" "(#'a.core/-main #'b.core/-main)"))
    (expect (cider--vars-named "-main") :to-equal '("a.core/-main" "b.core/-main")))

  (it "complains when no namespace has a var by that name"
    (spy-on 'cider-nrepl-sync-request
            :and-return-value (nrepl-dict "var-list" "()"))
    (expect (cider-run) :to-throw 'user-error)))

(describe "cider--dynamic-font-lock-symbols"
  (it "categorizes symbols by their nREPL metadata"
    (let* ((cider-font-lock-dynamically t)
           (cats (cider--dynamic-font-lock-symbols
                  (list "a-macro" (nrepl-dict "macro" "true")
                        "a-fn" (nrepl-dict "fn" "true")
                        "a-var" (nrepl-dict))
                  nil)))
      (expect (plist-get cats :macros) :to-equal '("a-macro"))
      (expect (plist-get cats :functions) :to-equal '("a-fn"))
      (expect (plist-get cats :vars) :to-equal '("a-var"))))
  (it "respects `cider-font-lock-dynamically'"
    (let* ((cider-font-lock-dynamically '(macro))
           (cats (cider--dynamic-font-lock-symbols
                  (list "a-macro" (nrepl-dict "macro" "true")
                        "a-fn" (nrepl-dict "fn" "true"))
                  nil)))
      (expect (plist-get cats :macros) :to-equal '("a-macro"))
      (expect (plist-get cats :functions) :to-be nil))))

(describe "cider-mode"
  (it "leaves the styles chosen for the cider completion category alone"
    (let ((completion-category-overrides '((cider (styles orderless))))
          (cider-completion--style-configured nil))
      (with-clojure-buffer ""
        (cider-mode 1)
        (cider-mode -1))
      (expect completion-category-overrides :to-equal '((cider (styles orderless))))))

  (it "enables the cider completion style when nothing was chosen"
    (let ((completion-category-overrides nil)
          (cider-completion--style-configured nil))
      (with-clojure-buffer ""
        (cider-mode 1)
        (cider-mode -1))
      (expect completion-category-overrides :to-equal '((cider (styles cider basic)))))))

(provide 'cider-mode-tests)

;;; cider-mode-tests.el ends here
