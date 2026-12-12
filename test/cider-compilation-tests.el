;;; cider-compilation-tests.el  -*- lexical-binding: t; -*-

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
(require 'cider-compilation)
(require 'cider-test-utils "test/utils/cider-test-utils")

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(defun cider-compilation-tests--parse (s)
  "Match S against `cider-clojure-compilation-regexp', returning a plist.
The plist has :warning, :file, :line and :column from the match groups, or nil
when S doesn't match."
  (when (string-match cider-clojure-compilation-regexp s)
    (list :warning (match-string 1 s)
          :file (match-string 2 s)
          :line (match-string 3 s)
          :column (match-string 4 s))))

(describe "cider-clojure-compilation-regexp"
  (it "parses a reflection warning, capturing the warning marker"
    (expect (cider-compilation-tests--parse
             "Reflection warning, /tmp/foo/src/foo/core.clj:14:1 - ")
            :to-equal '(:warning "warning" :file "/tmp/foo/src/foo/core.clj"
                                 :line "14" :column "1")))

  (it "parses a compilation syntax error"
    (expect (cider-compilation-tests--parse
             "Syntax error compiling at (src/workspace_service.clj:227:3).")
            :to-equal '(:warning nil :file "src/workspace_service.clj"
                                 :line "227" :column "3")))

  (it "parses a macroexpansion error in a .cljc file"
    (expect (cider-compilation-tests--parse
             "Unexpected error (ClassCastException) macroexpanding defmulti at (src/haystack/parser.cljc:21:1).")
            :to-equal '(:warning nil :file "src/haystack/parser.cljc"
                                 :line "21" :column "1")))

  (it "parses a read-source error"
    (expect (cider-compilation-tests--parse
             "Syntax error reading source at (src/foo.clj:1:2).")
            :to-equal '(:warning nil :file "src/foo.clj" :line "1" :column "2")))

  (it "treats the column as optional"
    (expect (cider-compilation-tests--parse
             "Syntax error compiling at (src/foo.clj:42).")
            :to-equal '(:warning nil :file "src/foo.clj" :line "42" :column nil)))

  (it "accepts a negative line number (#3687)"
    (expect (cider-compilation-tests--parse
             "Syntax error compiling at (src/foo.clj:-1).")
            :to-equal '(:warning nil :file "src/foo.clj" :line "-1" :column nil)))

  (it "does not match an ordinary message"
    (expect (cider-compilation-tests--parse "Unable to resolve symbol: x") :to-be nil)))

(describe "cider--shorten-error-message"
  (it "strips the compilation location prefix"
    (expect (cider--shorten-error-message
             "Syntax error compiling at (src/foo.clj:1:2). Unable to resolve symbol: x")
            :to-equal "Unable to resolve symbol: x"))

  (it "leaves a message with no location prefix untouched"
    (expect (cider--shorten-error-message "Just a plain message")
            :to-equal "Just a plain message"))

  (it "strips a trailing module-info clause"
    (expect (cider--shorten-error-message
             "class A cannot be cast to class B (A is in unnamed module of loader 'app'; B is in unnamed module of loader 'app')")
            :to-equal "class A cannot be cast to class B")))

(describe "cider-clojure-compilation-error-phases"
  (it "returns the configured phases when they are a list"
    (let ((cider-clojure-compilation-error-phases '(:read-source :macroexpansion)))
      (expect (cider-clojure-compilation-error-phases) :to-equal '(:read-source :macroexpansion))))

  (it "expands t to the default set of phases"
    (let ((cider-clojure-compilation-error-phases t))
      (expect (cider-clojure-compilation-error-phases)
              :to-equal cider-clojure-compilation-error-phases-default-value))))

;; Accessors for `cider-extract-error-info' results.
(defun cider-error-test--file-name (info) (nth 0 info))
(defun cider-error-test--line-num (info) (nth 1 info))
(defun cider-error-test--col-num (info) (nth 2 info))
(defun cider-error-test--face (info) (nth 3 info))

(describe "cider-extract-error-info"
  (it "extracts correct information from the error message"

    ;; test-cider-extract-error-info-14
    (let* ((message "Syntax error compiling at (/some/test/file/core.clj:31). Unable to resolve symbol: dummy in this context.")
           (info (cider-extract-error-info cider-compilation-regexp message)))
      (expect (cider-error-test--file-name info) :to-equal "/some/test/file/core.clj")
      (expect (cider-error-test--line-num info) :to-equal 31)
      (expect (cider-error-test--col-num info) :to-be nil)
      (expect (cider-error-test--face info) :to-equal 'cider-error-highlight-face))

    ;; test-cider-extract-error-info-14-windows
    (let* ((message "Syntax error compiling at (c:\\some\\test\\file\\core.clj:31). Unable to resolve symbol: dummy in this context.")
           (info (cider-extract-error-info cider-compilation-regexp message)))
      (expect (cider-error-test--file-name info) :to-equal "c:\\some\\test\\file\\core.clj")
      (expect (cider-error-test--line-num info) :to-equal 31)
      (expect (cider-error-test--col-num info) :to-be nil)
      (expect (cider-error-test--face info) :to-equal 'cider-error-highlight-face))

    ;; test-cider-extract-error-info-14-no-file
    (let* ((message "Syntax error compiling at (REPL:31). Unable to resolve symbol: dummy in this context.")
           (info (cider-extract-error-info cider-compilation-regexp message)))
      (expect (cider-error-test--file-name info) :to-be nil)
      (expect (cider-error-test--line-num info) :to-equal 31)
      (expect (cider-error-test--col-num info) :to-be nil)
      (expect (cider-error-test--face info) :to-equal 'cider-error-highlight-face))


    ;; test-cider-extract-warning-info-14
    (let* ((message "Reflection warning, /some/othertest/file/core.clj:24 - reference to field getCanonicalPath can't be resolved.")
           (info (cider-extract-error-info cider-compilation-regexp message)))
      (expect (cider-error-test--file-name info) :to-equal "/some/othertest/file/core.clj")
      (expect (cider-error-test--line-num info) :to-equal 24)
      (expect (cider-error-test--col-num info) :to-be nil)
      (expect (cider-error-test--face info) :to-equal 'cider-warning-highlight-face))

    ;; test-cider-extract-warning-info-14-no-file
    (let* ((message "Reflection warning, NO_SOURCE_PATH:24 - reference to field getCanonicalPath can't be resolved.")
           (info (cider-extract-error-info cider-compilation-regexp message)))
      (expect (cider-error-test--file-name info) :to-be nil)
      (expect (cider-error-test--line-num info) :to-equal 24)
      (expect (cider-error-test--col-num info) :to-be nil)
      (expect (cider-error-test--face info) :to-equal 'cider-warning-highlight-face))

    ;; test-cider-extract-error-info-15
    (let* ((message "Syntax error compiling at (/some/test/file/core.clj:31:3). Unable to resolve symbol: dummy in this context.")
           (info (cider-extract-error-info cider-compilation-regexp message)))
      (expect (cider-error-test--file-name info) :to-equal "/some/test/file/core.clj")
      (expect (cider-error-test--line-num info) :to-equal 31)
      (expect (cider-error-test--col-num info) :to-equal 3)
      (expect (cider-error-test--face info) :to-equal 'cider-error-highlight-face))

    ;; test-cider-extract-error-info-15-no-file
    (let* ((message "Syntax error compiling at (REPL:31:3). Unable to resolve symbol: dummy in this context")
           (info (cider-extract-error-info cider-compilation-regexp message)))
      (expect (cider-error-test--file-name info) :to-be nil)
      (expect (cider-error-test--line-num info) :to-equal 31)
      (expect (cider-error-test--col-num info) :to-equal 3)
      (expect (cider-error-test--face info) :to-equal 'cider-error-highlight-face))

    ;; test-cider-extract-warning-info-15
    (let* ((message "Reflection warning, /some/othertest/file/core.clj:24:43 - reference to field getCanonicalPath can't be resolved.")
           (info (cider-extract-error-info cider-compilation-regexp message)))
      (expect (cider-error-test--file-name info) :to-equal "/some/othertest/file/core.clj")
      (expect (cider-error-test--line-num info) :to-equal 24)
      (expect (cider-error-test--col-num info) :to-equal 43)
      (expect (cider-error-test--face info) :to-equal 'cider-warning-highlight-face))

    ;; test-cider-extract-warning-info-15-no-file
    (let* ((message "Reflection warning, NO_SOURCE_PATH:24:43 - reference to field getCanonicalPath can't be resolved.")
           (info (cider-extract-error-info cider-compilation-regexp message)))
      (expect (cider-error-test--file-name info) :to-be nil)
      (expect (cider-error-test--line-num info) :to-equal 24)
      (expect (cider-error-test--col-num info) :to-equal 43)
      (expect (cider-error-test--face info) :to-equal 'cider-warning-highlight-face))))

(defun cider-compilation-tests--causes (file phase)
  "Return the causes of an error of PHASE located at line 4, column 3 of FILE."
  (list (nrepl-dict "message" "Syntax error compiling."
                    "file-url" (concat "file:" file)
                    "line" 4
                    "column" 3
                    "phase" phase)
        (nrepl-dict "message" "Unable to resolve symbol: nope")))

(defun cider-compilation-tests--notes (file)
  "Return the error notes in the buffer visiting FILE."
  (when-let* ((buffer (get-file-buffer file)))
    (with-current-buffer buffer
      (seq-filter (lambda (o) (overlay-get o 'cider-note-p))
                  (overlays-in (point-min) (point-max))))))

(describe "cider--causes-error-info"
  (it "takes the location of a compiler error from its cause and the reason from the next"
    (expect (cider--causes-error-info
             (cider-compilation-tests--causes "/p/src/a.clj" "compile-syntax-check"))
            :to-equal '("file:/p/src/a.clj" 4 3 cider-error-highlight-face
                        "Syntax error compiling.\nUnable to resolve symbol: nope")))

  (it "has nothing for an error thrown while a file loads"
    (expect (cider--causes-error-info
             (cider-compilation-tests--causes "/p/src/a.clj" "execution"))
            :to-be nil))

  (it "has nothing for causes without a location"
    (expect (cider--causes-error-info
             (list (nrepl-dict "class" "java.lang.RuntimeException"
                               "message" "Boom"
                               "phase" nil)))
            :to-be nil)))

(describe "cider--handle-stacktrace-response"
  :var (file)
  (before-each
    (setq file (make-temp-file "cider-compilation" nil ".clj"
                               "(ns a)\n\n(defn broken []\n  (nope 1))\n"))
    (spy-on 'cider--render-stacktrace-causes)
    (spy-on 'cider--display-error-unobtrusively)
    (spy-on 'cider-current-repl :and-return-value nil)
    (spy-on 'cider-connection-has-capability-p :and-return-value t))
  (after-each
    (when-let* ((buffer (get-file-buffer file)))
      (kill-buffer buffer))
    (delete-file file))

  (it "notes a compiler error on the code its cause locates"
    (with-clojure-buffer "(require 'a)"
      (cider--handle-stacktrace-response
       (cider-compilation-tests--causes file "compile-syntax-check")
       "compile-syntax-check" (current-buffer))
      (let* ((notes (cider-compilation-tests--notes file))
             (note (car notes)))
        (expect (length notes) :to-be 1)
        (expect (overlay-get note 'cider-note) :to-match "Unable to resolve symbol")
        (expect (with-current-buffer (overlay-buffer note)
                  (buffer-substring (overlay-start note) (overlay-end note)))
                :to-equal "(nope 1)"))))

  (it "leaves the code alone where the error is noted already"
    (with-clojure-buffer "(require 'a)"
      (cider-handle-compilation-errors
       (format "Syntax error compiling at (%s:4:3)." file) (current-buffer) t)
      (cider--handle-stacktrace-response
       (cider-compilation-tests--causes file "compile-syntax-check")
       "compile-syntax-check" (current-buffer))
      (expect (length (cider-compilation-tests--notes file)) :to-be 1)))

  (it "notes nothing for an error thrown while a file loads"
    (with-clojure-buffer "(require 'a)"
      (cider--handle-stacktrace-response
       (cider-compilation-tests--causes file "execution")
       "execution" (current-buffer))
      (expect (cider-compilation-tests--notes file) :to-be nil))))

(describe "cider-handle-compilation-errors"
  :var (file)
  (before-each
    (setq file (make-temp-file "cider-compilation" nil ".clj"
                               "(ns a)\n\n(defn broken []\n  (nope 1))\n")))
  (after-each
    (when-let* ((buffer (get-file-buffer file)))
      (kill-buffer buffer))
    (delete-file file))

  (it "jumps to an error that is noted already"
    (spy-on 'cider-jump-to)
    (with-clojure-buffer "(require 'a)"
      (set-window-buffer (selected-window) (current-buffer))
      (let ((cider-auto-jump-to-error t)
            (message (format "Syntax error compiling at (%s:4:3)." file)))
        (cider-handle-compilation-errors message (current-buffer) t)
        (expect 'cider-jump-to :not :to-have-been-called)
        (cider-handle-compilation-errors message (current-buffer))
        (expect 'cider-jump-to :to-have-been-called)
        (expect (length (cider-compilation-tests--notes file)) :to-be 1)))))

(describe "The cider compilation regexes"
  (it "Recognizes a clojure warning message"
    (let ((clojure-compiler-warning "Reflection warning, /tmp/foo/src/foo/core.clj:14:1 - call to java.lang.Integer ctor can't be resolved."))
      (expect clojure-compiler-warning :to-match cider-clojure-compilation-regexp)
      (expect (progn (string-match cider-clojure-compilation-regexp clojure-compiler-warning)
                     (match-string 1 clojure-compiler-warning))
              :to-equal "warning")))
  ;; FIXME: duplicate spec names
  (let ((regexp cider-clojure-compilation-regexp))
    (it "Recognizes a clojure-1.10 error message"
      (let ((clojure-1.10-compiler-error "Syntax error compiling at (src/ardoq/service/workspace_service.clj:227:3)."))
        (expect clojure-1.10-compiler-error :to-match regexp)
        (expect (progn (string-match regexp clojure-1.10-compiler-error)
                       (match-string 2 clojure-1.10-compiler-error))
                :to-equal "src/ardoq/service/workspace_service.clj")))
    (it "Recognizes a clojure 'Unexpected error' message"
      (let ((clojure-1.10-compiler-error "Unexpected error (ClassCastException) macroexpanding defmulti at (src/haystack/parser.cljc:21:1)."))
        (expect clojure-1.10-compiler-error :to-match regexp)
        (expect (progn (string-match regexp clojure-1.10-compiler-error)
                       (match-string 2 clojure-1.10-compiler-error))
                :to-equal "src/haystack/parser.cljc")))))

(describe "cider-module-info-regexp"
  (it "Matches module info provided by Java"
    (expect " (java.lang.Long is in module java.base of loader 'bootstrap'; clojure.lang.IObj is in unnamed module of loader 'app')"
            :to-match cider-module-info-regexp)
    (expect " (java.lang.Long is in module java.base of loader 'bootstrap'; clojure.lang.IObj is in module java.base of loader 'bootstrap')"
            :to-match cider-module-info-regexp)
    (expect " (java.lang.Long is in unnamed module of loader 'app'; clojure.lang.IObj is in module java.base of loader 'bootstrap')"
            :to-match cider-module-info-regexp)
    (expect " (java.lang.Long is in unnamed module of loader 'app'; clojure.lang.IObj is in unnamed module of loader 'app')"
            :to-match cider-module-info-regexp)))

(provide 'cider-compilation-tests)

;;; cider-compilation-tests.el ends here
