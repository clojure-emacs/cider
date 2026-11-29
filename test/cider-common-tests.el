;;; cider-common-tests.el ---                        -*- lexical-binding: t; -*-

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
(require 'cus-edit)
(require 'mule-util)
(require 'wid-edit)
(require 'cider-common)
(require 'cider-session)
(require 'cider-test-utils "test/utils/cider-test-utils")

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

;;; cider-common tests
(describe "cider-abbreviate-ns"
  (it "handles nil input"
    (expect (cider-abbreviate-ns nil) :to-be nil))

  (it "handles empty string input"
    (expect (cider-abbreviate-ns "") :to-equal ""))

  (it "shortens all ns segments but the last"
    (expect (cider-abbreviate-ns "some.test.ns") :to-equal "s.t.ns"))

  (it "handles single-segment namespaces"
    (expect (cider-abbreviate-ns "ns") :to-equal "ns")))

(describe "cider-last-ns-segment"
  (it "handles nil input"
    (expect (cider-last-ns-segment nil) :to-be nil))

  (it "handles empty string input"
    (expect (cider-last-ns-segment "") :to-equal ""))

  (it "drops all ns segments but the last"
    (expect (cider-last-ns-segment "some.test.ns") :to-equal "ns"))

  (it "handles single-segment namespaces"
    (expect (cider-last-ns-segment "ns") :to-equal "ns")))

(describe "cider--kw-to-symbol"
  (it "returns symbol form of the given keyword"
    (expect (cider--kw-to-symbol "symbol") :to-equal "symbol")
    (expect (cider--kw-to-symbol ":clj.core/str") :to-equal "clj.core/str")
    (expect (cider--kw-to-symbol "::keyword") :to-equal "keyword")
    (expect (cider--kw-to-symbol nil) :to-be nil)))

(describe "cider-make-tramp-prefix"
  (it "returns tramp-prefix only"
      ;;; The third parameter is a host.
      (expect (cider-make-tramp-prefix "ssh" "cider-devs" "192.168.50.9#22")
              :to-equal "/ssh:cider-devs@192.168.50.9#22:")
      (expect (cider-make-tramp-prefix "ssh" "cider-devs" "192.168.50.9")
              :to-equal "/ssh:cider-devs@192.168.50.9:")
      (expect (cider-make-tramp-prefix "ssh" "cider-devs" "192.168.50.9" "12345")
              :to-equal "/ssh:cider-devs@192.168.50.9#12345:")
      (expect (cider-make-tramp-prefix "ssh" "cider-devs" "192.168.50.9#12345")
              :to-equal "/ssh:cider-devs@192.168.50.9#12345:")
      ;;; These two cases are for using ssh config alias.
      (expect (cider-make-tramp-prefix "ssh" nil "test.cider.com")
              :to-equal "/ssh:test.cider.com:")
      (expect (cider-make-tramp-prefix "ssh" nil "test.local")
              :to-equal "/ssh:test.local:")))

(defun cider--translate-path-test (translations file direction)
  (let ((cider-path-translations translations))
    (cider--translate-path file direction)))

(defun cider--translate-path-from-nrepl-test (translations file)
  (let ((cider-path-translations translations))
    (cider--translate-path-from-nrepl file)))

(defun cider--translate-path-to-nrepl-test (translations file)
  (let ((cider-path-translations translations))
    (cider--translate-path-to-nrepl file)))

(describe "cider--translate-container-vm"
  ;; Unix absolute paths are not valid absolute paths on MS-Windows (they are
  ;; missing the driver letter). We use `expand-file-name' so as to add the
  ;; drive letter on windows.
  :var ((/docker/src (expand-file-name "/docker/src"))
        (/home/host/project/src (expand-file-name "/home/host/project/src"))
        (/home/host/random/file.clj (expand-file-name "/home/host/random/file.clj"))
        (/src (expand-file-name "/src"))
        (/host (expand-file-name "/host"))
        (/src/project/src/ns.clj (expand-file-name "/src/project/src/ns.clj"))
        (/host/project/src/ns.clj (expand-file-name "/host/project/src/ns.clj"))
        (/host/ (expand-file-name "/host/"))
        (/src/ (expand-file-name "/src/"))
        (/docker (expand-file-name "/docker"))
        (/docker/ns.clj (expand-file-name "/docker/ns.clj"))
        (/host/ns.clj (expand-file-name "/host/ns.clj"))
        (/home/host/project/src/namespace.clj (expand-file-name "/home/host/project/src/namespace.clj"))
        (/docker/src/namespace.clj (expand-file-name "/docker/src/namespace.clj"))
        (/host/project/host/ns.clj (expand-file-name "/host/project/host/ns.clj"))
        (/src/project/host/ns.clj (expand-file-name "/src/project/host/ns.clj")))
  (it "translates file paths from container/vm location to host location"
      (expect (cider--translate-path-test `((,/docker/src . ,/home/host/project/src)) /docker/src/namespace.clj 'from-nrepl)
              :to-equal /home/host/project/src/namespace.clj)
      (expect (cider--translate-path-from-nrepl-test `((,/docker/src . ,/home/host/project/src)) /docker/src/namespace.clj)
              :to-equal /home/host/project/src/namespace.clj))
  (it "returns nil if no prefixes match ('from-nrepl)"
      (expect (cider--translate-path-test `((,/docker/src . ,/home/host/project/src)) /home/host/random/file.clj 'from-nrepl)
              :to-be nil)
      (expect (cider--translate-path-from-nrepl-test `((,/docker/src . ,/home/host/project/src)) /home/host/random/file.clj)
              :to-be nil))
  (it "won't replace a prefix in the middle of the path ('from-nrepl)"
      (expect (cider--translate-path-test `((,/src . ,/host)) /src/project/src/ns.clj 'from-nrepl)
              :to-equal /host/project/src/ns.clj)
      (expect (cider--translate-path-from-nrepl-test `((,/src . ,/host)) /src/project/src/ns.clj)
              :to-equal /host/project/src/ns.clj))
  (it "handles slashes or no slashes in translations ('from-nrepl)"
      (expect (cider--translate-path-test `((,/src . ,/host/)) /src/project/src/ns.clj 'from-nrepl)
              :to-equal /host/project/src/ns.clj)
      (expect (cider--translate-path-test `((,/src/ . ,/host)) /src/project/src/ns.clj 'from-nrepl)
              :to-equal /host/project/src/ns.clj)
      (expect (cider--translate-path-from-nrepl-test `((,/src . ,/host/)) /src/project/src/ns.clj)
              :to-equal /host/project/src/ns.clj)
      (expect (cider--translate-path-from-nrepl-test `((,/src/ . ,/host)) /src/project/src/ns.clj)
              :to-equal /host/project/src/ns.clj))
  (it "expands the destination file paths"
      (expect (cider--translate-path-test `((,/src/ . "~/host")) /src/project/src/ns.clj 'from-nrepl)
              :to-equal (expand-file-name "~/host/project/src/ns.clj"))
      (expect (cider--translate-path-from-nrepl-test `((,/src/ . "~/host")) /src/project/src/ns.clj)
              :to-equal (expand-file-name "~/host/project/src/ns.clj")))
  (it "ensures the prefix has a slash ('from-nrepl)"
      (expect (cider--translate-path-test `((,/docker . ,/host)) /docker/ns.clj 'from-nrepl)
              :to-equal /host/ns.clj)
      (expect (cider--translate-path-from-nrepl-test `((,/docker . ,/host)) /docker/ns.clj)
              :to-equal /host/ns.clj))
  (it "translates file paths from host location to container/vm location"
      (expect (cider--translate-path-test `((,/docker/src . ,/home/host/project/src)) /home/host/project/src/namespace.clj 'to-nrepl)
              :to-equal /docker/src/namespace.clj)
      (expect (cider--translate-path-to-nrepl-test `((,/docker/src . ,/home/host/project/src)) /home/host/project/src/namespace.clj)
              :to-equal /docker/src/namespace.clj))
  (it "returns nil if no prefixes match ('to-nrepl)"
      (expect (cider--translate-path-test `((,/docker/src . ,/home/host/project/src)) /home/host/random/file.clj 'to-nrepl)
              :to-be nil)
      (expect (cider--translate-path-to-nrepl-test `((,/docker/src . ,/home/host/project/src)) /home/host/random/file.clj)
              :to-be nil))
  (it "won't replace a prefix in the middle of the path ('to-nrepl)"
      (expect (cider--translate-path-test `((,/src . ,/host)) /host/project/host/ns.clj 'to-nrepl)
              :to-equal /src/project/host/ns.clj)
      (expect (cider--translate-path-to-nrepl-test `((,/src . ,/host)) /host/project/host/ns.clj)
              :to-equal /src/project/host/ns.clj))
  (it "handles slashes or no slashes in translations ('to-nrepl)"
      (expect (cider--translate-path-test `((,/src . ,/host/)) /host/project/src/ns.clj 'to-nrepl)
              :to-equal  /src/project/src/ns.clj)
      (expect (cider--translate-path-test `((,/src/ . ,/host)) /host/project/src/ns.clj 'to-nrepl)
              :to-equal /src/project/src/ns.clj)
      (expect (cider--translate-path-to-nrepl-test `((,/src . ,/host/)) /host/project/src/ns.clj)
              :to-equal  /src/project/src/ns.clj)
      (expect (cider--translate-path-to-nrepl-test `((,/src/ . ,/host)) /host/project/src/ns.clj)
              :to-equal /src/project/src/ns.clj))
  (it "expands the source file paths"
      (expect (cider--translate-path-test `((,/src/ . "~/host")) "~/host/project/src/ns.clj" 'to-nrepl)
              :to-equal /src/project/src/ns.clj)
      (expect (cider--translate-path-to-nrepl-test `((,/src/ . "~/host")) "~/host/project/src/ns.clj")
              :to-equal /src/project/src/ns.clj))
  (it "ensures the prefix has a slash ('to-nrepl)"
      (expect (cider--translate-path-test `((,/docker . ,/host)) /host/ns.clj 'to-nrepl)
              :to-equal /docker/ns.clj)
      (expect (cider--translate-path-to-nrepl-test `((,/docker . ,/host)) /host/ns.clj)
              :to-equal /docker/ns.clj)))

(describe "cider--pin-repl-if-out-of-project"
  :var (proj-root repl-buf)

  (before-each
    (setq proj-root (file-name-as-directory
                     (file-truename (make-temp-file "cider-pin-test-" t)))
          repl-buf (get-buffer-create "*cider-pin-test-repl*"))
    (with-current-buffer repl-buf
      (setq-local nrepl-project-dir proj-root)))

  (after-each
    (when (buffer-live-p repl-buf)
      (kill-buffer repl-buf))
    (when (and proj-root (file-directory-p proj-root))
      (delete-directory proj-root t)))

  (it "pins the REPL when the buffer's file is outside its project dir"
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name "/some/dep/src/ns.clj"))
        (cider--pin-repl-if-out-of-project repl-buf)
        (expect cider--pinned-repl-buffer :to-be repl-buf)))

  (it "leaves the buffer untouched when its file is inside the project dir"
      (with-temp-buffer
        (setq buffer-file-name (concat proj-root "src/ns.clj"))
        (cider--pin-repl-if-out-of-project repl-buf)
        (expect cider--pinned-repl-buffer :to-be nil)))

  (it "does nothing for a dead REPL buffer"
      (kill-buffer repl-buf)
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name "/some/dep/src/ns.clj"))
        (cider--pin-repl-if-out-of-project repl-buf)
        (expect cider--pinned-repl-buffer :to-be nil)))

  (it "does nothing for a non-file buffer"
      (with-temp-buffer
        (cider--pin-repl-if-out-of-project repl-buf)
        (expect cider--pinned-repl-buffer :to-be nil))))

(describe "cider-auto-select-buffer-p"
  (it "follows cider-auto-select-buffer when the legacy option is `default'"
    (let ((cider-auto-select-buffer t))
      (expect (cider-auto-select-buffer-p 'error 'default) :to-be-truthy))
    (let ((cider-auto-select-buffer nil))
      (expect (cider-auto-select-buffer-p 'error 'default) :to-be nil)))

  (it "supports selecting only the features listed in cider-auto-select-buffer"
    (let ((cider-auto-select-buffer '(error inspector)))
      (expect (cider-auto-select-buffer-p 'error 'default) :to-be-truthy)
      (expect (cider-auto-select-buffer-p 'inspector 'default) :to-be-truthy)
      (expect (cider-auto-select-buffer-p 'test-report 'default) :to-be nil)))

  (it "supports selecting all but the features listed after `not'"
    (let ((cider-auto-select-buffer '(not error inspector)))
      (expect (cider-auto-select-buffer-p 'error 'default) :to-be nil)
      (expect (cider-auto-select-buffer-p 'inspector 'default) :to-be nil)
      (expect (cider-auto-select-buffer-p 'test-report 'default) :to-be-truthy)
      (expect (cider-auto-select-buffer-p 'apropos 'default) :to-be-truthy)))

  (it "gives precedence to a customized legacy option"
    (let ((cider-auto-select-buffer t))
      (expect (cider-auto-select-buffer-p 'error nil) :to-be nil))
    (let ((cider-auto-select-buffer nil))
      (expect (cider-auto-select-buffer-p 'error t) :to-be-truthy))))

(describe "cider-auto-select-buffer"
  (it "takes t, nil, a list of features and a list of features to leave out"
    (let ((widget (widget-convert (custom-variable-type 'cider-auto-select-buffer))))
      (dolist (value (list t nil '(error apropos) '(not error) cider-auto-select-buffer-features))
        (expect (widget-apply widget :match value) :to-be-truthy))
      (dolist (value '(maybe (no-such-buffer) (not no-such-buffer)))
        (expect (widget-apply widget :match value) :to-be nil)))))

(describe "cider-auto-select-pop-to-buffer"
  (before-each
    (spy-on 'pop-to-buffer)
    (spy-on 'display-buffer))

  (it "selects the buffer of a feature that is to be selected"
    (let ((cider-auto-select-buffer '(tap)))
      (expect (cider-auto-select-pop-to-buffer 'a-buffer 'tap) :to-be 'a-buffer)
      (expect 'pop-to-buffer :to-have-been-called-with 'a-buffer)
      (expect 'display-buffer :not :to-have-been-called)))

  (it "only displays the buffer of any other feature"
    (let ((cider-auto-select-buffer '(tap)))
      (expect (cider-auto-select-pop-to-buffer 'a-buffer 'trace) :to-be 'a-buffer)
      (expect 'display-buffer :to-have-been-called-with 'a-buffer)
      (expect 'pop-to-buffer :not :to-have-been-called))))

(describe "cider--read-symbol"
  (before-each
    (spy-on 'cider-completing-read-symbol :and-return-value "via-completing-read")
    (spy-on 'cider-read-from-minibuffer :and-return-value "via-minibuffer"))

  (it "uses completing-read when the option is enabled"
    (let ((cider-use-completing-read-for-symbol t))
      (expect (cider--read-symbol "Sym" "map") :to-equal "via-completing-read")
      (expect 'cider-completing-read-symbol :to-have-been-called-with "Sym" "map")
      (expect 'cider-read-from-minibuffer :not :to-have-been-called)))

  (it "uses the plain minibuffer read by default"
    (let ((cider-use-completing-read-for-symbol nil))
      (expect (cider--read-symbol "Sym" "map") :to-equal "via-minibuffer")
      (expect 'cider-read-from-minibuffer :to-have-been-called-with
              "Sym" "map" nil nil 'cider-symbol-history #'cider--symbol-suggestions)
      (expect 'cider-completing-read-symbol :not :to-have-been-called))))

(describe "cider--format-prompt"
  (it "drops the colon the prompt came with"
    (expect (cider--format-prompt "Doc for: ") :to-equal "Doc for: ")
    (expect (cider--format-prompt "Doc for") :to-equal "Doc for: "))

  (it "shows the default the way `format-prompt' does"
    (let ((minibuffer-default-prompt-format " [%s]"))
      (expect (cider--format-prompt "Doc for: " "map") :to-equal "Doc for [map]: ")))

  (it "leaves out an empty default"
    (expect (cider--format-prompt "Doc for" "") :to-equal "Doc for: "))

  (it "shows only the start of a long default"
    (let ((minibuffer-default-prompt-format " [%s]")
          (truncate-string-ellipsis "..."))
      (expect (cider--format-prompt "Inspect" (make-string 60 ?x))
              :to-equal (format "Inspect [%s...]: " (make-string 37 ?x)))))

  (it "shows only the first line of a default spanning several"
    (let ((minibuffer-default-prompt-format " [%s]")
          (truncate-string-ellipsis "..."))
      (expect (cider--format-prompt "Inspect" "(let [a 1]\n  a)")
              :to-equal "Inspect [(let [a 1]...]: "))))

(describe "cider-read-from-minibuffer"
  (before-each
    (spy-on 'cider-current-ns :and-return-value "some.ns"))

  (it "offers the value as a default, whether or not the prompt has a colon"
    (spy-on 'read-from-minibuffer :and-return-value "")
    (let ((minibuffer-default-prompt-format " [%s]"))
      (expect (cider-read-from-minibuffer "Inspect expression: " "(foo)")
              :to-equal "(foo)")
      (expect 'read-from-minibuffer :to-have-been-called-with
              "Inspect expression [(foo)]: " nil cider-minibuffer-map nil
              'cider-minibuffer-history "(foo)")))

  (it "returns what was typed over the default"
    (spy-on 'read-from-minibuffer :and-return-value "(bar)")
    (expect (cider-read-from-minibuffer "Inspect expression" "(foo)")
            :to-equal "(bar)"))

  (it "returns an empty string when there is no default"
    (spy-on 'read-from-minibuffer :and-return-value "")
    (expect (cider-read-from-minibuffer "Inspect expression") :to-equal ""))

  (it "uses the prompt as it is with SKIP-COLON"
    (spy-on 'read-from-minibuffer :and-return-value "")
    (cider-read-from-minibuffer "user> " nil 'skip-colon)
    (expect (car (spy-calls-args-for 'read-from-minibuffer 0)) :to-equal "user> "))

  (it "passes the initial input and the history on"
    (spy-on 'read-from-minibuffer :and-return-value "(foo 1)")
    (cider-read-from-minibuffer "Clojure Eval" nil nil '("(foo)" . 5) 'some-history)
    (expect 'read-from-minibuffer :to-have-been-called-with
            "Clojure Eval: " '("(foo)" . 5) cider-minibuffer-map nil
            'some-history nil)))

(describe "cider-read-from-minibuffer with a cons for a default"
  (it "starts the minibuffer with it, as it used to"
    (spy-on 'cider-current-ns :and-return-value "some.ns")
    (spy-on 'read-from-minibuffer :and-return-value "(foo 1)")
    (cider-read-from-minibuffer "Clojure Eval: " '("(foo)" . 5))
    (expect 'read-from-minibuffer :to-have-been-called-with
            "Clojure Eval: " '("(foo)" . 5) cider-minibuffer-map nil
            'cider-minibuffer-history nil)))

(describe "cider--minibuffer-setup-function"
  (it "gives the minibuffer the namespace of the buffer it was called from"
    (spy-on 'cider-current-ns :and-return-value "some.ns")
    (let ((setup (cider--minibuffer-setup-function)))
      (with-temp-buffer
        (funcall setup)
        (expect cider-buffer-ns :to-equal "some.ns")
        (expect (memq #'cider-complete-at-point completion-at-point-functions)
                :to-be nil))))

  (it "leaves the namespace alone when the calling buffer has none"
    (spy-on 'cider-current-ns :and-return-value nil)
    (let ((setup (cider--minibuffer-setup-function)))
      (with-temp-buffer
        (funcall setup)
        (expect cider-buffer-ns :to-be nil))))

  (it "completes the symbol at point when asked to"
    (spy-on 'cider-current-ns :and-return-value "some.ns")
    (let ((setup (cider--minibuffer-setup-function 'capf)))
      (with-temp-buffer
        (funcall setup)
        (expect (memq #'cider-complete-at-point completion-at-point-functions)
                :to-be-truthy)))))

(describe "cider-completing-read-symbol"
  (it "keeps symbols in a history of their own and cleans the prompt up"
    (spy-on 'cider-current-ns :and-return-value "some.ns")
    (spy-on 'cider--symbol-completion-table :and-return-value 'the-table)
    (spy-on 'completing-read :and-return-value "")
    (let ((minibuffer-default-prompt-format " [%s]"))
      (expect (cider-completing-read-symbol "Undefine symbol: " "map")
              :to-equal "map")
      (expect 'completing-read :to-have-been-called-with
              "Undefine symbol [map]: " 'the-table nil nil nil
              'cider-symbol-history "map"))))

(describe "cider--minibuffer-suggestions"
  (it "offers the defaults, then the suggestions, without nils or repeats"
    (spy-on 'minibuffer-selected-window :and-return-value (selected-window))
    (spy-on 'minibuffer-default-add-completions :and-return-value nil)
    (let ((minibuffer-default "map"))
      (expect (funcall (cider--minibuffer-suggestions
                        (lambda () (list "map" nil "run" "some.ns/run"))))
              :to-equal '("map" "run" "some.ns/run"))))

  (it "ends with the completion candidates of the prompt"
    (spy-on 'minibuffer-selected-window :and-return-value (selected-window))
    (spy-on 'minibuffer-default-add-completions :and-return-value '("a.ns" "b.ns"))
    (let ((minibuffer-default nil))
      (expect (funcall (cider--minibuffer-suggestions (lambda () (list "b.ns"))))
              :to-equal '("b.ns" "a.ns"))))

  (it "takes the text properties off the suggestions"
    (spy-on 'minibuffer-selected-window :and-return-value (selected-window))
    (spy-on 'minibuffer-default-add-completions :and-return-value nil)
    (let ((minibuffer-default nil))
      (expect (text-properties-at
               0 (car (funcall (cider--minibuffer-suggestions
                                (lambda () (list (propertize "a.ns" 'face 'bold)))))))
              :to-be nil)))

  (it "computes nothing until it is called"
    (let ((called nil))
      (cider--minibuffer-suggestions (lambda () (setq called t) nil))
      (expect called :to-be nil))))

(describe "cider--symbol-suggestions"
  (it "offers the symbol at point, the definition around it and its qualified name"
    (spy-on 'cider-current-ns :and-return-value "some.ns")
    (with-clojure-buffer "(ns some.ns)\n\n(defn run []\n  (ma|p inc [1 2]))"
      (expect (cider--symbol-suggestions)
              :to-equal '("map" "run" "some.ns/run"))))

  (it "offers what it can outside of a definition"
    (spy-on 'cider-current-ns :and-return-value nil)
    (with-clojure-buffer "ma|p"
      (expect (car (cider--symbol-suggestions)) :to-equal "map"))))

(describe "cider--expression-suggestions"
  (it "offers the form at point and the last result"
    (with-clojure-buffer "(defn run []\n  (ma|p inc [1 2]))"
      (expect (cider--expression-suggestions) :to-equal '("map" nil "*1"))))

  (it "offers the text of an active region"
    (with-clojure-buffer "(inc 1) |(dec 2)"
      (set-mark (point-min))
      (let ((transient-mark-mode t)
            (mark-active t))
        (expect (nth 1 (cider--expression-suggestions)) :to-equal "(inc 1) ")))))

(describe "cider--read-ns"
  (before-each
    (spy-on 'cider-sync-request:ns-list :and-return-value '("a.ns" "b.ns")))

  (it "completes over the loaded namespaces with a history of their own"
    (spy-on 'completing-read :and-return-value "b.ns")
    (let ((minibuffer-default-prompt-format " [%s]"))
      (expect (cider--read-ns "Browse namespace" "a.ns") :to-equal "b.ns")
      (let ((args (spy-calls-args-for 'completing-read 0)))
        (expect (car args) :to-equal "Browse namespace [a.ns]: ")
        (expect (all-completions "" (nth 1 args)) :to-equal '("a.ns" "b.ns"))
        (expect (completion-metadata-get (completion-metadata "" (nth 1 args) nil)
                                         'category)
                :to-be 'cider-namespace)
        (expect (nthcdr 2 args)
                :to-equal '(nil nil nil cider-namespace-history "a.ns")))))

  (it "takes the text properties off the default"
    (spy-on 'completing-read :and-return-value "a.ns")
    (cider--read-ns "Browse namespace" (propertize "a.ns" 'face 'bold))
    (expect (text-properties-at 0 (car (last (spy-calls-args-for 'completing-read 0))))
            :to-be nil))

  (it "names no default when there is none"
    (spy-on 'completing-read :and-return-value "")
    (expect (cider--read-ns "Find namespace") :to-equal "")
    (expect (car (spy-calls-args-for 'completing-read 0))
            :to-equal "Find namespace: ")))

(describe "cider--path-translations-p"
  (it "accepts an alist of strings, which is what a project may set"
    (expect (cider--path-translations-p nil) :to-be-truthy)
    (expect (cider--path-translations-p '(("/app" . "/home/me/app")
                                          ("/root/.m2" . "~/.m2")))
            :to-be-truthy))

  (it "rejects anything else"
    (expect (cider--path-translations-p "/app") :to-be nil)
    (expect (cider--path-translations-p '(("/app" "/home/me/app"))) :to-be nil)
    (expect (cider--path-translations-p '(("/app" . (shell-command "x")))) :to-be nil)
    (expect (cider--path-translations-p '("/app")) :to-be nil)))
