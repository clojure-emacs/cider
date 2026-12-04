;;; cider-debug-tests.el  -*- lexical-binding: t; -*-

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
(require 'clojure-mode)
(require 'cider-debug)

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider--debug-prompt"
  (it "changes the font face to `cider-debug-prompt-face' for the first char"
    (let ((cider-debug-prompt-commands '((?a "abc" "abc") (?x "xyz" "xyz"))))
      (cider--debug-propertize-prompt-commands)
      (expect (equal-including-properties
               (cider--debug-prompt '("abc" "xyz"))
               #(" abc xyz\n"
                 0 1 (face default)
                 1 2 (face cider-debug-prompt-face)
                 2 5 (face default)
                 5 6 (face cider-debug-prompt-face)
                 6 9 (face default))))))

  (it "Uses the display name and handles multiple chars not separated by spaces"
    (let ((cider-debug-prompt-commands '((?a "abc" "cba") (?x "xyz" "yxz"))))
      (cider--debug-propertize-prompt-commands)
      (expect (equal-including-properties
               (cider--debug-prompt '("abc" "xyz"))
               #(" cba yxz\n"
                 0 3 (face default)
                 3 4 (face cider-debug-prompt-face)
                 4 6 (face default)
                 6 7 (face cider-debug-prompt-face)
                 7 9 (face default))))
      (expect (equal-including-properties
               (cider--debug-prompt '("abc"))
               #(" cba\n"
                 0 3 (face default)
                 3 4 (face cider-debug-prompt-face)
                 4 5 (face default))))))

  (it "filters and displays commands in the order specified by cider-debug-prompt-commands"
    (let ((cider-debug-prompt-commands '((?a "abc" "abc")
                                         (?z "xyz" "xyz")
                                         (?d "def" nil)
                                         (?g "ghi" "ghi"))))
      (cider--debug-propertize-prompt-commands)
      (expect (equal-including-properties
               (cider--debug-prompt '("ghi" "def" "abc" "pqr" "xyz" ))
               #(" abc xyz ghi\n"
                 0 1 (face default)
                 1 2 (face cider-debug-prompt-face)
                 2 7 (face default)
                 7 8 (face cider-debug-prompt-face)
                 8 9 (face default)
                 9 10 (face cider-debug-prompt-face)
                 10 13 (face default)))))))

(describe "cider--debug-move-point"
  (it "navigates the clojure sexp's guided by the given coordinates"
    (with-temp-buffer
      (clojure-mode)
      (save-excursion (insert "(defn a [] (let [x 1] (inc x)) {:a 1, :b 2})"))
      (cider--debug-move-point '(3 2 1))
      (expect (thing-at-point 'symbol) :to-equal "x")
      (goto-char (point-min))
      (cider--debug-move-point '(3 1 1))
      (expect (thing-at-point 'symbol) :to-equal "1")
      (goto-char (point-min))
      (cider--debug-move-point '(2))
      (expect (looking-back (rx "[]") (line-beginning-position)) :to-be-truthy)
      (goto-char (point-min))
      (cider--debug-move-point '(4 ":b"))
      ;(message "%S" (point))
      (expect (thing-at-point 'symbol) :to-equal "2")))

  (it "handles the syntax quote"
    (with-temp-buffer
      (clojure-mode)
      (save-excursion (insert "(let [b 1] `((~b)))"))
      (cider--debug-move-point '(2 1 1 1 1 1 1))
      (expect (buffer-substring (point-min) (point))
              :to-equal "(let [b 1] `((~b")
      (goto-char (point-min))
      (cider--debug-move-point '(2 1 1 1 1))
      (expect (buffer-substring (point-min) (point))
              :to-equal "(let [b 1] `((~b)"))

    (with-temp-buffer
      (clojure-mode)
      (save-excursion (insert "`((~a))"))
      (cider--debug-move-point '(1 1 1 1 1 1))
      (expect (buffer-substring (point-min) (point)) :to-equal "`((~a")
      (goto-char (point-min))
      (cider--debug-move-point '(1 1 1 1))
      (expect (buffer-substring (point-min) (point)) :to-equal "`((~a)"))

    (with-temp-buffer
      (clojure-mode)
      (save-excursion (insert "`#{(~c)}"))
      (cider--debug-move-point '(2 1 1 1 1 1))
      (expect (buffer-substring (point-min) (point)) :to-equal "`#{(~c")
      (goto-char (point-min))
      (cider--debug-move-point '(2 1 1 1))
      (expect (buffer-substring (point-min) (point)) :to-equal "`#{(~c)"))

    (with-temp-buffer
      (clojure-mode)
      (save-excursion (insert "`[(~d)]"))
      (cider--debug-move-point '(2 1 1 1 1 1))
      (expect (buffer-substring (point-min) (point)) :to-equal "`[(~d")
      (goto-char (point-min))
      (cider--debug-move-point '(2 1 1 1))
      (expect (buffer-substring (point-min) (point)) :to-equal "`[(~d)")))

  (it "handles the deref reader macro"
    (with-temp-buffer
      (clojure-mode)
      (save-excursion (insert "(let [x (atom 1)] @x)"))
      (cider--debug-move-point '(2 1))
      (expect (looking-back "@x" (line-beginning-position))
              :to-be-truthy))
    (with-temp-buffer
      (clojure-mode)
      (save-excursion (insert "(do @(do (atom {})))"))
      (cider--debug-move-point '(1 1 1))
      (expect (looking-back "(atom {})" (line-beginning-position))
              :to-be-truthy))
    (with-temp-buffer
      (clojure-mode)
      (save-excursion (insert "(do @@(do (atom {})))"))
      (cider--debug-move-point '(1 1 1 1))
      (expect (looking-back "(atom {})" (line-beginning-position))
              :to-be-truthy)))

  (it "handles metadata maps"
    (with-temp-buffer
      (clojure-mode)
      (save-excursion (insert "(defn a [] (let [x 1] ^{:y z} (inc x))"))
      (cider--debug-move-point '(3 2 1))
      (expect (thing-at-point 'symbol) :to-equal "x")))

  (it "handles data-reader vars"
    (with-temp-buffer
      (clojure-mode)
      (save-excursion (insert "(defn a [] (let [x 1] #bar (inc #foo x))"))
      (cider--debug-move-point '(3 2 1))
      (expect (thing-at-point 'symbol) :to-equal "x")))

  (it "handles data-reader vars and metadata maps given simultaneously"
    (with-temp-buffer
      (clojure-mode)
      (save-excursion (insert "(defn a [] (let [x 1] #break ^{foo (foo x)} (inc x))"))
      (cider--debug-move-point '(3 2 1))
      (expect (thing-at-point 'symbol) :to-equal "x"))))

(describe "cider--debug-find-coordinates-for-point"
  ;; `cider--debug-find-coordinates-for-point' is the inverse of
  ;; `cider--debug-move-point', so feeding its result back into the latter
  ;; must land on the same spot.
  (it "round-trips with cider--debug-move-point"
    ;; Each form is paired with coordinates known to be valid for it.
    (dolist (case '(("(defn a [] (let [x 1] (inc x)) {:a 1, :b 2})" (3 2 1) (3 1 1) (2))
                    ("(defn f [y] (+ (* y 2) (- y 3)))" (3 2 1) (3 1 1))
                    ("(let [x (atom 1)] @x)" (2 1))
                    ("(do @(do (atom {})))" (1 1 1))))
      (let ((form (car case)))
        (dolist (coord (cdr case))
          (with-temp-buffer
            (clojure-mode)
            (save-excursion (insert form))
            (cider--debug-move-point coord)
            (let ((target (point)))
              (goto-char (point-min))
              (let ((found (cider--debug-find-coordinates-for-point target)))
                (goto-char (point-min))
                (cider--debug-move-point found)
                (expect (point) :to-equal target)))))))))

(describe "cider--debug-remember-origin"
  (before-each
    (setq cider--debug-origin-marker nil
          cider--debug-origin-id nil))

  (it "remembers point on the first step of a session"
    (with-temp-buffer
      (insert "hello world")
      (goto-char 3)
      (cider--debug-remember-origin "id-1")
      (expect (marker-position cider--debug-origin-marker) :to-equal 3)
      (expect cider--debug-origin-id :to-equal "id-1")))

  (it "does not overwrite the origin on later steps of the same session"
    (with-temp-buffer
      (insert "hello world")
      (goto-char 3)
      (cider--debug-remember-origin "id-1")
      (goto-char 8)
      (cider--debug-remember-origin "id-1")
      (expect (marker-position cider--debug-origin-marker) :to-equal 3)))

  (it "updates the origin when a new session starts"
    (with-temp-buffer
      (insert "hello world")
      (goto-char 3)
      (cider--debug-remember-origin "id-1")
      (goto-char 8)
      (cider--debug-remember-origin "id-2")
      (expect (marker-position cider--debug-origin-marker) :to-equal 8)
      (expect cider--debug-origin-id :to-equal "id-2"))))

(describe "cider--debug-restore-origin"
  (before-each
    (setq cider--debug-origin-marker nil
          cider--debug-origin-id nil))

  (it "returns nil when there is no remembered origin"
    (expect (cider--debug-restore-origin) :to-be nil))

  (it "moves point back to the remembered location and clears the state"
    (let ((buffer (get-buffer-create "*cider-debug-origin-test*")))
      (unwind-protect
          (with-current-buffer buffer
            (insert "hello world")
            (goto-char 3)
            (cider--debug-remember-origin "id-1")
            (goto-char 8)
            (expect (cider--debug-restore-origin) :to-be-truthy)
            (expect (point) :to-equal 3)
            (expect cider--debug-origin-marker :to-be nil)
            (expect cider--debug-origin-id :to-be nil))
        (kill-buffer buffer))))

  (it "returns nil and clears the state when the origin buffer is dead"
    (let ((buffer (get-buffer-create "*cider-debug-origin-test*")))
      (with-current-buffer buffer
        (insert "hello world")
        (goto-char 3)
        (cider--debug-remember-origin "id-1"))
      (kill-buffer buffer)
      (expect (cider--debug-restore-origin) :to-be nil)
      (expect cider--debug-origin-marker :to-be nil)
      (expect cider--debug-origin-id :to-be nil))))

(describe "the named debugger commands"
  (before-each
    (spy-on 'cider-debug-mode-send-reply))

  (it "send the matching debug-input reply"
    (cider-debug-next)
    (expect 'cider-debug-mode-send-reply :to-have-been-called-with ":next")
    (cider-debug-continue)
    (expect 'cider-debug-mode-send-reply :to-have-been-called-with ":continue")
    (cider-debug-inject)
    (expect 'cider-debug-mode-send-reply :to-have-been-called-with ":inject")
    (cider-debug-quit)
    (expect 'cider-debug-mode-send-reply :to-have-been-called-with ":quit"))

  (it "send a forced :out for `cider-debug-force-out'"
    (cider-debug-force-out)
    (expect 'cider-debug-mode-send-reply :to-have-been-called-with ":out" nil t)))

(describe "cider-debug-mode-send-reply"
  (it "sends a forced :out for the uppercase O key, not an invalid :force-out"
    ;; The middleware has no `:force-out' command; force-out is `:out' with a
    ;; `force?' flag, keyed off the uppercase letter.
    (spy-on 'cider-nrepl-send-unhandled-request)
    (let ((last-command-event ?O)
          (cider--debug-mode-response (nrepl-dict "key" "the-key")))
      (call-interactively 'cider-debug-mode-send-reply)
      (let ((request (car (spy-calls-args-for 'cider-nrepl-send-unhandled-request 0))))
        (expect (cadr (member "input" request)) :to-equal "{:response :out :force? true}")
        (expect (cadr (member "key" request)) :to-equal "the-key"))))

  (it "expose every catalog command as a callable command"
    ;; Every entry in `cider--debug-commands' feeds the menus, so its
    ;; function must be an actual command.
    (pcase-dolist (`(,_key ,fn ,_desc ,_group) cider--debug-commands)
      (expect (commandp fn) :to-be-truthy))))

(describe "cider--debug-commands"
  (it "covers every command in `cider-debug-prompt-commands'"
    ;; The catalog drives the menus; the prompt commands drive the overlay
    ;; and the session keymap.  Every prompt command must therefore have a
    ;; catalog entry, so a command can never appear in one surface but not
    ;; the others.
    (let ((catalog-keys (mapcar #'car cider--debug-commands)))
      (dolist (spec cider-debug-prompt-commands)
        (expect (memq (car spec) catalog-keys) :to-be-truthy))))

  (it "groups every entry under a known group"
    (pcase-dolist (`(,_key ,_fn ,_desc ,group) cider--debug-commands)
      (expect (memq group '(stepping values session)) :to-be-truthy)))

  (it "binds each key to a distinct command"
    (let ((keys (mapcar #'car cider--debug-commands)))
      (expect (length keys) :to-equal (length (seq-uniq keys))))))

;; An expression typed at a breakpoint is evaluated with the locals in scope
;; there, which the server doesn't know to complete.
(describe "cider--debug-complete-at-point"
  (it "adds the locals of the breakpoint to what CIDER completes"
    (spy-on 'cider-complete-at-point :and-call-fake
            (lambda () (list 2 4 '("count" "conj") :exclusive 'no)))
    (with-temp-buffer
      (insert "(co")
      (setq-local cider--debug-prompt-locals '("coll" "xs"))
      (let ((capf (cider--debug-complete-at-point)))
        (expect (seq-take capf 2) :to-equal '(2 4))
        (expect (sort (all-completions "co" (nth 2 capf)) #'string<)
                :to-equal '("coll" "conj" "count"))
        (expect (nthcdr 3 capf) :to-equal '(:exclusive no)))))

  (it "lists a var that a local shadows once"
    (spy-on 'cider-complete-at-point :and-call-fake
            (lambda () (list 2 4 '("count" "conj"))))
    (with-temp-buffer
      (insert "(co")
      (setq-local cider--debug-prompt-locals '("count"))
      (expect (all-completions "co" (nth 2 (cider--debug-complete-at-point)))
              :to-equal '("count" "conj"))))

  ;; The `cider' completion style asks the server without looking at the
  ;; table, and is what the `cider' category gets by default.
  (it "keeps the locals when the cider completion style is on"
    (spy-on 'cider-complete :and-return-value '("count" "conj"))
    (spy-on 'cider-complete-at-point :and-call-fake
            (lambda ()
              (list 2 4 (cider--completion-table
                         (lambda (_) '("count" "conj"))))))
    (with-temp-buffer
      (insert "(co")
      (setq-local cider--debug-prompt-locals '("coll" "xs"))
      (let ((completion-category-overrides '((cider (styles cider basic))))
            (table (nth 2 (cider--debug-complete-at-point))))
        (expect (completion-all-completions "co" table nil 2)
                :to-contain "coll")
        (expect (completion-all-completions "co" table nil 2)
                :to-contain "count"))))

  (it "completes the locals alone when CIDER has nothing to offer"
    (spy-on 'cider-complete-at-point :and-return-value nil)
    (with-temp-buffer
      (insert "(co")
      (setq-local cider--debug-prompt-locals '("coll" "xs"))
      (let ((capf (cider--debug-complete-at-point)))
        (expect (all-completions "co" (nth 2 capf)) :to-equal '("coll")))))

  (it "leaves a string to CIDER"
    (spy-on 'cider-complete-at-point :and-return-value '(3 5 ("config.edn")))
    (with-temp-buffer
      (set-syntax-table clojure-mode-syntax-table)
      (insert "(\"co")
      (setq-local cider--debug-prompt-locals '("coll"))
      (expect (cider--debug-complete-at-point) :to-equal '(3 5 ("config.edn"))))))

;; `cider-read-from-minibuffer' sets the minibuffer up as well, with the
;; namespace of the current buffer and its own completion function, so what
;; the debugger adds has to come out on top of that.
(describe "cider--debug-read-expression"
  (it "gives the minibuffer the locals and the namespace of the breakpoint"
    (spy-on 'read-from-minibuffer :and-call-fake
            (lambda (&rest _)
              (with-temp-buffer
                (run-hooks 'minibuffer-setup-hook)
                (list cider-buffer-ns
                      cider--debug-prompt-locals
                      (seq-take completion-at-point-functions 2)
                      (get-text-property 0 'type (car cider--debug-prompt-locals))))))
    (with-temp-buffer
      (setq-local cider-buffer-ns "some.other-ns")
      (expect (cider--debug-read-expression
               "Expression to evaluate: "
               (nrepl-dict "locals" '(("coll" "[1 2]") ("n" "3"))
                           "original-ns" "demo.core"))
              :to-equal '("demo.core" ("coll" "n")
                          (cider--debug-complete-at-point cider-complete-at-point)
                          "local")))))
