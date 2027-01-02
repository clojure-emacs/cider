;;; runtime-features-tests.el  -*- lexical-binding: t; -*-

;; Copyright © 2027 Bozhidar Batsov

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

;; What CIDER offers on the runtimes other than Clojure, checked against
;; their real nREPL servers: each spec jacks in to a small project and goes
;; through the features that the manual says work there.
;;
;; A spec is skipped when the runtime's executable isn't installed, so the
;; suite runs whatever the machine has.  CI has Babashka, nbb and Basilisp.
;; To cover ClojureCLR and Jolt too, install `cljr' and `jolt' and run
;;
;;   eldev -p -dtTC test --test-type integration runtime-features-tests.el

;; This file is part of CIDER

;;; Code:

(require 'buttercup)
(require 'cider)
(require 'cider-doctor)
(require 'cider-eldoc)
(require 'cider-macroexpansion)
(require 'nrepl-dict)
(require 'integration-test-utils "test/integration/integration-test-utils")

(defconst cider-itu-runtime-source
  "(ns demo)

(defn greet
  \"Says hi.\"
  [x]
  (str \"hi \" x))

(defmacro twice [x] `(do ~x ~x))
"
  "The code of the project that the specs jack in to.")

(defconst cider-itu-runtimes
  '((babashka
     :executable "bb" :project-file "bb.edn" :source-file "demo.clj"
     :asks-for-input t)
    (nbb
     :executable "nbb" :project-file "nbb.edn" :source-file "demo.cljs"
     :jack-in (lambda () (cider-jack-in-cljs '(:cljs-repl-type nbb))))
    (basilisp
     :executable "basilisp" :project-file "basilisp.edn" :project-file-content ""
     :source-file "demo.lpy")
    (clojure-clr
     :executable "cljr" :project-file "deps-clr.edn" :source-file "demo.clj")
    (jolt
     :executable "jolt" :project-file "deps.edn" :source-file "demo.clj"
     :jack-in (lambda () (cider-jack-in-clj '(:project-type jolt)))))
  "The runtimes to check, as an alist of (RUNTIME . PROPERTIES).
RUNTIME is what `cider-runtime' is to say about the server.  PROPERTIES
has the executable that jack-in runs, the file that marks a directory as
a project of the runtime and the name of its one source file.  :jack-in
is how to start the REPL, when `cider-jack-in-clj' can't tell by itself,
and :asks-for-input says that the server has a stdin op.")

(defun cider-itu-check-runtime-features (runtime properties file)
  "Check what CIDER offers on RUNTIME in the buffer of the project's FILE.
PROPERTIES are those of RUNTIME in `cider-itu-runtimes'.  The REPL is up
and the buffer is current."
  (let ((repl (cider-current-repl)))
    (expect repl :not :to-be nil)
    (expect (with-current-buffer repl (cider-runtime)) :to-be runtime)

    (expect (nrepl-dict-get (cider-nrepl-sync-request:eval "(+ 1 2)") "value")
            :to-equal "3")

    ;; Loading is asynchronous; it's done once the var can be looked up.
    (cider-load-buffer)
    (cider-itu-poll-until (cider-var-info "demo/greet") 30)

    (let* ((info (cider-var-info "demo/greet"))
           ;; A number from one server and a string from another.
           (line (string-to-number (format "%s" (nrepl-dict-get info "line")))))
      (expect (nrepl-dict-get info "name") :to-equal "greet")
      (expect (nrepl-dict-get info "doc") :to-equal "Says hi.")
      (expect (nrepl-dict-get info "arglists-str") :to-equal "[x]")
      (expect (nrepl-dict-get info "file") :to-match (regexp-quote (file-name-nondirectory file)))
      (expect line :to-equal 3))

    (expect (lax-plist-get (cider-eldoc-info "greet") "arglists")
            :to-equal '(("x")))

    (expect (seq-map (lambda (candidate) (nrepl-dict-get candidate "candidate"))
                     (cider-sync-request:complete "gre" nil))
            :to-contain "greet")

    (expect (cider-sync-request:macroexpand "macroexpand-1" "(twice 1)")
            :to-equal "(do 1 1)")

    (expect (cider-sync-request:ns-list) :to-contain "demo")

    ;; Where the server can't ask for input a read must end by itself, as
    ;; nothing could interrupt it.  A request that got no answer signals.
    (unless (plist-get properties :asks-for-input)
      (expect (cider-nrepl-sync-request:eval "(read-line)") :not :to-throw))

    (let ((results (cider-doctor--online-checks)))
      (expect results :not :to-be nil)
      (expect (seq-filter (lambda (result) (eq (plist-get result :status) 'error))
                          results)
              :to-be nil))))

(describe "the features on a runtime other than Clojure"
  (dolist (entry cider-itu-runtimes)
    (let ((runtime (car entry))
          (properties (cdr entry)))
      (it (format "work on %s" runtime)
        (assume (executable-find (plist-get properties :executable))
                (format "%s is not installed" (plist-get properties :executable)))
        (with-cider-test-sandbox
          (with-temp-dir temp-dir
            (let* ((nrepl-sync-request-timeout 30)
                   (project-dir (file-name-as-directory (file-truename temp-dir)))
                   (file (expand-file-name (plist-get properties :source-file) project-dir))
                   (jack-in (or (plist-get properties :jack-in)
                                (lambda () (cider-jack-in-clj '())))))
              (write-region (or (plist-get properties :project-file-content) "{}") nil
                            (expand-file-name (plist-get properties :project-file) project-dir))
              (write-region cider-itu-runtime-source nil file)
              (with-current-buffer (find-file-noselect file)
                (unwind-protect
                    (let* ((client-is-connected* (cider-itu-nrepl-client-connected-ref-make!))
                           (nrepl-proc (funcall jack-in)))
                      ;; A first run may have dependencies to fetch.
                      (cider-itu-poll-until (eq (gv-deref client-is-connected*) 'connected) 180)
                      (cider-itu-poll-until (cider-current-repl) 30)
                      (cider-itu-check-runtime-features runtime properties file)
                      (cider-quit (cider-current-repl))
                      (cider-itu-poll-until (not (eq (process-status nrepl-proc) 'run)) 15)
                      (expect (member (process-status nrepl-proc) '(exit signal))))
                  (set-buffer-modified-p nil)
                  (kill-buffer))))))))))

(provide 'runtime-features-tests)

;;; runtime-features-tests.el ends here
