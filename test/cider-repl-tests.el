;;; cider-repl-tests.el  -*- lexical-binding: t; -*-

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
(require 'cider-repl)
(require 'cider-connection-test-utils "test/utils/cider-connection-test-utils")

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider-repl--insert-param-values"
  (it "doesn't output anything when the params aren't present"
    (let ((output "")
          (cider-launch-params '()))
      (spy-on 'insert-before-markers
              :and-call-fake (lambda (arg)
                               (setq output (format "%s%s" output (substring-no-properties arg)))))
      (cider-repl--insert-startup-commands)
      (expect output :to-be "")))
  (it "no longer dumps the jack-in command into the transcript"
    (let ((output "")
          (cider-launch-params '(:jack-in-cmd "lein command")))
      (spy-on 'insert-before-markers
              :and-call-fake (lambda (arg)
                               (setq output (format "%s%s" output (substring-no-properties arg)))))
      (cider-repl--insert-startup-commands)
      (expect output :to-equal "")))
  (it "prints a single compact line for a ClojureScript REPL"
    (let ((output "")
          (cider-launch-params '(:cljs-repl-type shadow :repl-init-form "(do)")))
      (spy-on 'insert-before-markers
              :and-call-fake (lambda (arg)
                               (setq output (format "%s%s" output (substring-no-properties arg)))))
      (cider-repl--insert-startup-commands)
      (expect output :to-equal ";; ClojureScript REPL: shadow\n"))))

(describe "cider-repl-describe-startup"
  (it "errors when no startup details are available"
    (let ((repl (generate-new-buffer " *repl*")))
      (unwind-protect
          (progn
            (with-current-buffer repl
              (setq-local cider-launch-params nil
                          nrepl-endpoint nil
                          nrepl-project-dir nil
                          cider-repl-type nil))
            (spy-on 'cider-current-repl :and-return-value repl)
            (expect (cider-repl-describe-startup) :to-throw 'user-error))
        (kill-buffer repl))))
  (it "shows the project, jack-in command and cljs details, with a copy button"
    (let ((repl (generate-new-buffer " *repl*")))
      (unwind-protect
          (progn
            (with-current-buffer repl
              (setq-local cider-launch-params
                          '(:project-dir "/tmp/proj" :jack-in-cmd "lein repl"
                            :cljs-repl-type shadow :repl-init-form "(do)")
                          nrepl-endpoint nil
                          nrepl-project-dir nil
                          cider-repl-type 'cljs))
            (spy-on 'cider-current-repl :and-return-value repl)
            (spy-on 'pop-to-buffer)
            (cider-repl-describe-startup)
            (with-current-buffer cider-repl-startup-buffer
              (let ((s (buffer-string)))
                (expect (substring-no-properties s) :to-match "/tmp/proj")
                (expect (substring-no-properties s) :to-match "lein repl")
                (expect (substring-no-properties s) :to-match "shadow")
                (expect (substring-no-properties s) :to-match "(do)")
                ;; the jack-in [copy] is a real button
                (expect (get-text-property (string-search "[copy]" s) 'action s)
                        :to-be-truthy)))
            (kill-buffer cider-repl-startup-buffer))
        (kill-buffer repl)))))

(describe "cider-repl--clojure-banner"
  :var (cider-version cider-codename)
  (before-each
    (spy-on 'cider--java-version :and-return-value "1.8.0_31")
    (spy-on 'cider--clojure-version :and-return-value "1.8.0")
    (spy-on 'cider--nrepl-version :and-return-value "0.5.3")
    (setq nrepl-endpoint (list :host "localhost" :port "54018"))
    (setq cider-version "0.12.0")
    (setq cider-codename "Seattle"))

  (describe "when the cider package version information is available"
    (it "returns the repl banner string"
      (expect (cider-repl--clojure-banner) :to-equal
              ";; Connected to nREPL server - nrepl://localhost:54018
;; CIDER 0.12.0 (Seattle), nREPL 0.5.3
;; Clojure 1.8.0, Java 1.8.0_31
"))))

(describe "cider-repl--banner"
  (before-each
    (setq nrepl-endpoint (list :host "localhost" :port "12345"))
    (spy-on 'cider--version :and-return-value "2.0.0"))

  (it "uses the Babashka banner when only a Babashka version is available"
    (spy-on 'cider--clojure-version :and-return-value nil)
    (spy-on 'cider--babashka-version :and-return-value "1.3.190")
    (spy-on 'cider--babashka-nrepl-version :and-return-value "0.0.6")
    (expect (cider-repl--banner) :to-equal
            ";; Connected to nREPL server - nrepl://localhost:12345
;; CIDER 2.0.0, babashka.nrepl 0.0.6
;; Babashka 1.3.190
"))

  (it "uses the Babashka banner when Babashka reports a Clojure version too"
    (spy-on 'cider--clojure-version :and-return-value "1.12.6-SCI")
    (spy-on 'cider--babashka-version :and-return-value "1.13.221")
    (spy-on 'cider--babashka-nrepl-version :and-return-value "0.0.6")
    (expect (cider-repl--banner) :to-equal
            ";; Connected to nREPL server - nrepl://localhost:12345
;; CIDER 2.0.0, babashka.nrepl 0.0.6
;; Babashka 1.13.221
"))

  (it "names nREPL itself for a Babashka that no longer ships babashka.nrepl"
    (spy-on 'cider--clojure-version :and-return-value "1.12.7-SCI")
    (spy-on 'cider--babashka-version :and-return-value "1.13.230")
    (spy-on 'cider--babashka-nrepl-version :and-return-value nil)
    (spy-on 'cider--nrepl-version :and-return-value "1.8.0")
    (expect (cider-repl--banner) :to-equal
            ";; Connected to nREPL server - nrepl://localhost:12345
;; CIDER 2.0.0, nREPL 1.8.0
;; Babashka 1.13.230
"))

  (it "falls back to the basic banner without any version info"
    (spy-on 'cider--clojure-version :and-return-value nil)
    (spy-on 'cider--babashka-version :and-return-value nil)
    (expect (cider-repl--banner) :to-equal
            ";; Connected to nREPL server - nrepl://localhost:12345
;; CIDER 2.0.0
")))

(defvar cider-testing-ansi-colors-vector
  ["black" "red3" "green3" "yellow3" "blue2"
   "magenta3" "cyan3" "gray90"]
  "Vector of translations for ansi color codes.")

(defmacro with-testing-ansi-table (colors &rest body)
  (declare (indent 1))
  `(let* ((ansi-color-names-vector ,colors)
          (ansi-color-map (ansi-color-make-color-map)))
     ,@body))

(defmacro text-property-make (foreground-color &optional style)
  "Return FOREGROUND-COLOR and STYLE as a text property list."
  (if (< emacs-major-version 28)
      (if style
          `(quote ((foreground-color . ,foreground-color) ,style))
        `(quote (foreground-color . ,foreground-color)))
    (if style
        `(quote  (,(intern (concat  "ansi-color-" (symbol-name style)))
                  (:foreground ,foreground-color)))
      `(quote  (:foreground ,foreground-color)))))

(describe "multiple calls to cider-repl--emit-output"
  (it "Multiple emit output calls set properties and emit text"
    (with-temp-buffer
      (with-testing-ansi-table cider-testing-ansi-colors-vector
        (cider-repl-reset-markers)

        (cider-repl--emit-output (current-buffer) "[30ma[0m\n" 'cider-repl-stdout-face)
        (cider-repl--emit-output (current-buffer) "b\n" 'cider-repl-stdout-face)
        (cider-repl--emit-output (current-buffer) "[31mc\n" 'cider-repl-stdout-face)
        ;; split at ESC
        (cider-repl--emit-output (current-buffer) "" 'cider-repl-stdout-face)
        (cider-repl--emit-output (current-buffer) "[32md\n" 'cider-repl-stdout-face)
        ;; split at ESC [
        (cider-repl--emit-output (current-buffer) "[" 'cider-repl-stdout-face)
        (cider-repl--emit-output (current-buffer) "33me\n" 'cider-repl-stdout-face)

        ;; split at ESC [n
        (cider-repl--emit-output (current-buffer) "[3" 'cider-repl-stdout-face)
        (cider-repl--emit-output (current-buffer) "1mf\n" 'cider-repl-stdout-face)

        ;; split at ESC [nm
        (cider-repl--emit-output (current-buffer) "[32m" 'cider-repl-stdout-face)
        (cider-repl--emit-output (current-buffer) "g\n" 'cider-repl-stdout-face)

        ;; split at ESC [n;
        (cider-repl--emit-output (current-buffer) "[1;" 'cider-repl-stdout-face)
        (cider-repl--emit-output (current-buffer) "33mh\n" 'cider-repl-stdout-face)

        ;; split at ESC [n;n
        (cider-repl--emit-output (current-buffer) "[0;31" 'cider-repl-stdout-face)
        (cider-repl--emit-output (current-buffer) "mi\n" 'cider-repl-stdout-face)

        ;; split at ESC [n;nm
        (cider-repl--emit-output (current-buffer) "[3;32m" 'cider-repl-stdout-face)
        (cider-repl--emit-output (current-buffer) "j[0m\n" 'cider-repl-stdout-face)

        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "a\nb\nc\nd\ne\nf\ng\nh\ni\nj\n")
        (expect (get-text-property 1 'font-lock-face)
                :to-equal (text-property-make "black"))
        (expect (get-text-property 3 'font-lock-face)
                :to-equal 'cider-repl-stdout-face)
        (expect (get-text-property 5 'font-lock-face)
                :to-equal (text-property-make "red3"))
        (expect (get-text-property 7 'font-lock-face)
                :to-equal (text-property-make "green3"))
        (expect (get-text-property 9 'font-lock-face)
                :to-equal (text-property-make "yellow3"))
        (expect (get-text-property 11 'font-lock-face)
                :to-equal (text-property-make "red3"))
        (expect (get-text-property 13 'font-lock-face)
                :to-equal (text-property-make "green3"))
        (expect (get-text-property 15 'font-lock-face)
                :to-equal (text-property-make "yellow3" bold))
        (expect (get-text-property 17 'font-lock-face)
                :to-equal (text-property-make "red3"))
        (expect (get-text-property 19 'font-lock-face)
                :to-equal (text-property-make "green3" italic))
        ))))

(describe "cider-repl--auto-inspect-last-result (#3636)"
  (it "refreshes the inspector after a repl eval when enabled and visible"
    (spy-on 'cider-inspect-last-result)
    (spy-on 'get-buffer-window :and-return-value (selected-window))
    (spy-on 'select-window)
    (let ((cider-auto-inspect-after-eval 'repl)
          (cider-inspector-buffer (current-buffer)))
      (cider-repl--auto-inspect-last-result (current-buffer))
      (expect 'cider-inspect-last-result :to-have-been-called)))
  (it "does nothing when repl auto-inspect isn't enabled"
    (spy-on 'cider-inspect-last-result)
    (spy-on 'get-buffer-window :and-return-value (selected-window))
    (let ((cider-auto-inspect-after-eval t) ; interactive only
          (cider-inspector-buffer (current-buffer)))
      (cider-repl--auto-inspect-last-result (current-buffer))
      (expect 'cider-inspect-last-result :not :to-have-been-called))))
(describe "cider-repl--emit-output syntax (#3102)"
  (it "neutralizes output syntax so unbalanced parens don't break sexp scanning"
    (with-temp-buffer
      (clojure-mode)                    ; clojure syntax table: parens are parens
      (setq-local parse-sexp-lookup-properties t)
      (cider-repl-reset-markers)
      (cider-repl--emit-output (current-buffer) ")))))" 'cider-repl-stdout-face)
      ;; the output parens carry punctuation syntax, not close-paren syntax
      (expect (syntax-after (point-min)) :to-equal (string-to-syntax "."))
      ;; so scanning backwards across them no longer raises a scan-error
      (expect (ignore-errors (scan-sexps (point-max) -1) t) :to-be-truthy)))

  (it "neutralizes non-ASCII delimiters too"
    (with-temp-buffer
      (clojure-mode)
      (setq-local parse-sexp-lookup-properties t)
      (cider-repl-reset-markers)
      (cider-repl--emit-output (current-buffer) "oops）「x" 'cider-repl-stdout-face)
      (expect (syntax-after 5) :to-equal (string-to-syntax "."))
      (expect (syntax-after 6) :to-equal (string-to-syntax "."))))

  (it "neutralizes only the delimiters, so word motion still works in output (#4154)"
    (with-temp-buffer
      (clojure-mode)
      (setq-local parse-sexp-lookup-properties t)
      (cider-repl-reset-markers)
      (cider-repl--emit-output (current-buffer) "FAIL in (foo-test) (core_test.clj:1)"
                               'cider-repl-stdout-face)
      ;; the parens are punctuation, the words keep their word syntax
      (expect (syntax-after 9) :to-equal (string-to-syntax "."))
      (expect (syntax-after (point-min)) :to-equal (string-to-syntax "w"))
      (goto-char (point-min))
      (forward-word)
      (expect (point) :to-equal 5)      ; after "FAIL"
      (forward-word)
      (expect (point) :to-equal 8)))    ; after "in", not the end of the output

  (it "doesn't carry the neutralized syntax over to text yanked from output"
    (with-temp-buffer
      (cider-repl-mode)
      (cider-repl-reset-markers)
      (cider-repl--emit-output (current-buffer) "(foo bar" 'cider-repl-stdout-face)
      (kill-new (buffer-substring (point-min) (point-max)))
      (goto-char (point-max))
      (let ((yank-start (point)))
        (yank)
        ;; the yanked paren counts again
        (expect (get-text-property yank-start 'syntax-table) :to-be nil)
        (expect (syntax-class (syntax-after yank-start)) :to-equal 4)))))

(describe "cider-repl-emit-result with streamed (chunked) values"
  (it "font-locks a value streamed in several chunks as one whole form"
    (with-temp-buffer
      (let ((cider-repl-use-clojure-font-lock t)
            (cider-repl-result-prefix ""))
        (cider-repl-reset-markers)
        ;; A string literal split mid-value; no single chunk is itself a
        ;; complete, balanced form, so per-chunk font-locking would fail.
        (cider-repl-emit-result (current-buffer) "\"ab a" t)
        (cider-repl-emit-result (current-buffer) "b ab " t)
        (cider-repl-emit-result (current-buffer) "ab\"" t)
        (cider-repl--finalize-result (current-buffer))
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "\"ab ab ab ab\"")
        ;; the entire assembled string carries the Clojure string face
        (expect (get-text-property (point-min) 'face)
                :to-equal 'font-lock-string-face)
        (expect (get-text-property (/ (point-max) 2) 'face)
                :to-equal 'font-lock-string-face)
        (expect (get-text-property (1- (point-max)) 'face)
                :to-equal 'font-lock-string-face))))

  (it "inserts the result prefix only once for a chunked result"
    (with-temp-buffer
      (let ((cider-repl-use-clojure-font-lock t)
            (cider-repl-result-prefix "=> "))
        (cider-repl-reset-markers)
        (cider-repl-emit-result (current-buffer) "\"ab a" t)
        (cider-repl-emit-result (current-buffer) "b\"" t)
        (cider-repl--finalize-result (current-buffer))
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "=> \"ab ab\"")
        (expect (count-matches "=> " (point-min) (point-max)) :to-equal 1))))

  (it "leaves a value that is unbalanced as a whole untouched, without error"
    (with-temp-buffer
      ;; This exercises clojure-mode's bail-on-unbalanced path; clojure-ts-mode
      ;; fontifies partial code instead (tree-sitter is error-tolerant), so pin
      ;; the mode for a deterministic assertion.
      (let ((cider-repl-use-clojure-font-lock t)
            (cider-preferred-clojure-mode 'clojure-mode)
            (cider-repl-result-prefix ""))
        (cider-repl-reset-markers)
        (cider-repl-emit-result (current-buffer) "((" t)
        (cider-repl-emit-result (current-buffer) "(" t)
        ;; finalize must not raise even though the value can't be parsed
        (cider-repl--finalize-result (current-buffer))
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "(((")
        ;; it keeps the base result face rather than Clojure faces
        (expect (get-text-property (point-min) 'font-lock-face)
                :to-equal 'cider-repl-result-face))))

  (it "font-locks a multi-line value split at a newline boundary"
    ;; This is exactly how nREPL 1.5.0's newline-flushing chunks a value.
    (with-temp-buffer
      (let ((cider-repl-use-clojure-font-lock t)
            (cider-repl-result-prefix ""))
        (cider-repl-reset-markers)
        (cider-repl-emit-result (current-buffer) "{:a 1\n" t)
        (cider-repl-emit-result (current-buffer) " :b 2}" t)
        (cider-repl--finalize-result (current-buffer))
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "{:a 1\n :b 2}")
        ;; the keyword in the post-newline chunk is fontified as part of the
        ;; whole, balanced map (per-chunk font-locking would leave it plain)
        (goto-char (point-min))
        (expect (search-forward ":b" nil t) :to-be-truthy)
        (expect (get-text-property (- (point) 2) 'face) :not :to-be nil))))

  (it "clears the result markers after finalizing"
    (with-temp-buffer
      (let ((cider-repl-use-clojure-font-lock t))
        (cider-repl-reset-markers)
        (cider-repl-emit-result (current-buffer) "42" t)
        (expect (markerp cider-repl--result-start) :to-be-truthy)
        (cider-repl--finalize-result (current-buffer))
        (expect cider-repl--result-start :to-be nil)
        (expect cider-repl--result-end :to-be nil)))))

(defun simulate-cider-output (s property)
  "Return S's properties from `cider-repl--emit-output'.
PROPERTY should be a symbol of either 'text, 'ansi-context or
'properties."
  (let ((strings (if (listp s) s (list s))))
    (with-temp-buffer
      (with-testing-ansi-table cider-testing-ansi-colors-vector
                               (cider-repl-reset-markers)
                               (dolist (s strings)
                                 (cider-repl--emit-output (current-buffer) s nil)))
      (pcase property
        (`text (substring-no-properties (buffer-string)))
        (`ansi-context ansi-color-context)
        (`properties (substring (buffer-string)))))))

(describe "cider-repl--emit-output"
  (it "prints simple strings"
    (expect (simulate-cider-output "hi" 'text)
            :to-equal "hi\n"))

  ;; https://github.com/clojure-emacs/cider/issues/1794
  (describe "when the escape code is invalid"
    (it "doesn't hold the string looking for a close tag"
      (expect (simulate-cider-output "\033hi" 'text)
              :to-equal "\033hi\n"))))

(describe "cider-locref-at-point"
  (it "works with stdout-stacktrace refs"
    (with-temp-buffer
      (insert "\n\tat clojure.lang.AFn.applyToHelper(AFn.java:160)")
      (expect (cider-locref-at-point)
              :to-equal
              '(:type stdout-stacktrace :highlight (3 . 50) :var "clojure.lang.AFn.applyToHelper" :file "AFn.java" :line 160))
      (insert "\n\tat cljs.analyzer$macroexpand_1_STAR_$fn__4642.invoke(analyzer.cljc:3286)")
      (expect (cider-locref-at-point)
              :to-equal
              '(:type stdout-stacktrace :highlight (52 . 124) :var "cljs.analyzer" :file "analyzer.cljc" :line 3286))
      (insert "\n\tat cljs.closure$compile_file.invoke(closure.clj:531)")
	  (expect (cider-locref-at-point)
              :to-equal
              '(:type stdout-stacktrace :highlight (126 . 178) :var "cljs.closure" :file "closure.clj" :line 531))))
  (it "works with print-stacktrace"
    (with-temp-buffer
      (insert "\n[clojure.core$eval invoke core.clj 3202]")
      (expect (cider-locref-at-point)
              :to-equal
              '(:type print-stacktrace :highlight (2 . 42) :var "clojure.core" :file "core.clj" :line 3202))))
  (it "works with avis exceptions"
    (with-temp-buffer
      (insert "\n                        java.util.concurrent.ThreadPoolExecutor$Worker.run  ThreadPoolExecutor.java:  624
             nrepl.middleware.interruptible-eval/run-next/fn   interruptible_eval.clj:  190")
      (expect (cider-locref-at-point)
              :to-equal
              '(:type aviso-stacktrace :highlight (121 . 199) :var "nrepl.middleware.interruptible-eval" :file "interruptible_eval.clj" :line 190))
      (line-move -1)
      (expect (cider-locref-at-point)
              :to-equal
              '(:type aviso-stacktrace :highlight (26 . 107) :var "java.util.concurrent.ThreadPoolExecutor" :file "ThreadPoolExecutor.java" :line 624))))
  (it "works with timbre logs"
    (with-temp-buffer
      (insert "\n18-05-12 10:17:52 galago ERROR [errors:8] - An error
18-05-12 10:17:52 galago WARN [errors:8] - A warning
18-05-12 10:17:52 galago INFO [errors:8] - An info")
      (expect (cider-locref-at-point)
              :to-equal
              '(:type timbre-log :highlight (138 . 148) :var "errors" :file nil :line 8))
      (line-move -1)
      (expect (cider-locref-at-point)
              :to-equal
              '(:type timbre-log :highlight (85 . 95) :var "errors" :file nil :line 8))))
  (it "works with cljs warnings"
    (with-temp-buffer
      (insert "\nWARNING: Wrong number of args (1) passed to aaa/bbb at line 42 /path/to/aaa/bbb.cljc")
      (expect (cider-locref-at-point)
              :to-equal
              '(:type cljs-message :highlight (54 . 86) :var nil :file "/path/to/aaa/bbb.cljc" :line 42))))
  (it "works with warnings"
    (with-temp-buffer
      (insert "\nReflection warning, cider/nrepl/middleware/slurp.clj:103:16 - reference to field getInputStream can't be resolved.")
      (move-to-column 20)
      (expect (cider-locref-at-point)
              :to-equal
              '(:type warning :highlight (22 . 61) :var nil :file "cider/nrepl/middleware/slurp.clj" :line 103)))
    (with-temp-buffer
      (insert "\nBoxed math warning, cider/inlined_deps/toolsreader/v1v2v2/clojure/tools/reader/impl/utils.clj:18:9 - call: public static boolean clojure.lang.Numbers.lt(java.lang.Object,long).")
      (move-to-column 20)
      (expect (cider-locref-at-point)
              :to-equal
              '(:type warning :highlight (22 . 100) :var nil :file "cider/inlined_deps/toolsreader/v1v2v2/clojure/tools/reader/impl/utils.clj" :line 18))))
  (it "works with compilation exceptions"
    (with-temp-buffer
      (insert "\nCompilerException java.lang.RuntimeException: Unable to resolve symbol: pp in this context, compiling:(/path/to/a/file.clj:575:16)")
      (move-to-column 20)
      (expect (cider-locref-at-point)
              :to-equal
              '(:type compilation :highlight (2 . 132) :var nil :file "/path/to/a/file.clj" :line 575)))))

(describe "cider-repl-require-repl-utils"
  (before-each
    (spy-on 'cider-current-repl :and-return-value nil)
    (spy-on 'nrepl--eval-request)
    (spy-on 'nrepl-sync-request :and-return-value nil))
  (it "requires clj utils in a clj buffer"
    (spy-on 'cider-repl-type :and-return-value 'clj)
    (cider-repl-require-repl-utils)
    (expect 'nrepl--eval-request :to-have-been-called-with
            (cdr (assoc 'clj cider-repl-require-repl-utils-code)) "user"))
  (it "requires cljs utils in a cljs buffer"
    (spy-on 'cider-repl-type :and-return-value 'cljs)
    (cider-repl-require-repl-utils)
    (expect 'nrepl--eval-request :to-have-been-called-with
            (cdr (assoc 'cljs cider-repl-require-repl-utils-code)) "user")))

(describe "cider-repl-history-file per-project-and-type"
  (before-each
    (spy-on 'cider--gather-connect-params)
    (spy-on 'nrepl-repl-buffer-name :and-return-value " *cider-test-history*"))

  (it "waits for the connection type and restores each history when it changes"
    (let ((dir (make-temp-file "cider-history" t))
          (kill-emacs-hook nil))
      (unwind-protect
          (with-temp-buffer
            (setq-local nrepl-project-dir dir
                        cider-repl-history-file 'per-project-and-type)
            (cider-repl-history-load)
            (expect cider-repl-history-file :to-be nil)
            (cider-set-repl-type 'clj)
            (expect cider-repl-history-file :to-equal (expand-file-name ".cider-history-clj" dir))
            (cider-repl--add-to-input-history "(+ 1 2)")
            (cider-set-repl-type 'cljs)
            (expect cider-repl-input-history :to-be nil)
            (cider-repl--add-to-input-history "js/window")
            (cider-set-repl-type 'clj)
            (expect cider-repl-input-history :to-equal '("(+ 1 2)"))
            (expect (cider-repl--history-read (expand-file-name ".cider-history-cljs" dir))
                    :to-equal '("js/window")))
        (delete-directory dir t))))

  (it "does not replace malformed or non-string histories on automatic save"
    (dolist (contents '("(" "(1)" "(\"entry\" . \"tail\")"))
      (let* ((dir (make-temp-file "cider-history" t))
             (file (expand-file-name ".cider-history-cljs" dir))
             (kill-emacs-hook nil))
        (unwind-protect
            (progn
              (with-temp-file file (insert contents))
              (with-temp-buffer
                (setq-local nrepl-project-dir dir
                            cider-repl-history-file 'per-project-and-type)
                (cider-repl-history-load)
                (cider-set-repl-type 'clj)
                (cider-set-repl-type 'cljs)
                (expect cider-repl-history-file :to-be nil)
                (cider-repl-history-just-save))
              (with-temp-buffer
                (insert-file-contents file)
                (expect (buffer-string) :to-equal contents)))
          (delete-directory dir t)))))

  (describe "saving input in an active REPL"
    :var (dir file repl)
    (before-each
      (setq dir (make-temp-file "cider-history" t)
            file (expand-file-name ".cider-history-clj" dir)
            repl (generate-new-buffer " *active-history*"))
      (with-current-buffer repl
        (setq-local default-directory (file-name-as-directory dir)
                    nrepl-project-dir dir
                    cider-repl-history-file 'per-project-and-type)
        (let ((kill-emacs-hook nil))
          (cider-repl-history-load)
          (cider-set-repl-type 'clj))))
    (after-each
      (when (buffer-live-p repl)
        (with-current-buffer repl
          (remove-hook 'kill-buffer-hook #'cider-repl--save-history-on-kill t)
          (kill-buffer)))
      (delete-directory dir t))

    (it "preserves new input across repeated failures to read a type's history"
      (with-current-buffer repl
        (let ((cljs (expand-file-name ".cider-history-cljs" dir)))
          (with-temp-file cljs (insert "(1)"))
          (cider-set-repl-type 'cljs)
          (cider-repl--add-to-input-history "js/window")
          (cider-set-repl-type 'clj)
          (expect cider-repl-input-history :to-be nil)
          (cider-set-repl-type 'cljs)
          (cider-repl--add-to-input-history "js/document")
          (expect (kill-buffer repl) :to-throw)
          (expect (cider-repl--history-read cljs) :to-equal '(1))
          (with-temp-file cljs (insert "(\"old\")"))
          (cider-set-repl-type 'clj)
          (cider-set-repl-type 'cljs)
          (expect cider-repl-input-history :to-equal '("js/document" "js/window" "old"))
          (expect (cider-repl-history-just-save) :to-be-truthy)
          (expect (cider-repl--history-read cljs) :to-equal cider-repl-input-history))))

    (it "recognizes an explicit save through a relative name on retry"
      (with-current-buffer repl
        (cider-repl--add-to-input-history "p")
        (cider-repl-history-save "./.cider-history-clj")
        (cider-repl--add-to-input-history "q")
        (cl-letf (((symbol-function 'cider-repl--history-write) #'ignore))
          (cider-set-repl-type 'cljs))
        (cider-repl-history-just-save)
        (expect (cider-repl--history-read file) :to-equal '("q" "p"))))

    (it "keeps the buffer alive when only the active save fails"
      (with-current-buffer repl
        (cider-repl--add-to-input-history "active")
        (cl-letf (((symbol-function 'cider-repl--history-write) #'ignore))
          (expect (kill-buffer repl) :to-throw))
        (expect (buffer-live-p repl) :to-be-truthy)
        (expect (kill-buffer repl) :to-be-truthy))
      (expect (cider-repl--history-read file) :to-equal '("active"))))

  (describe "when a type switch leaves a history pending"
    :var (dir file repl)
    (before-each
      (setq dir (make-temp-file "cider-history" t)
            file (expand-file-name ".cider-history-clj" dir)
            repl (generate-new-buffer " *pending-history*"))
      (with-temp-file file (prin1 '("shared") (current-buffer)))
      (with-current-buffer repl
        (setq-local default-directory (file-name-as-directory dir)
                    nrepl-project-dir dir
                    cider-repl-history-file 'per-project-and-type)
        (let ((kill-emacs-hook nil))
          (cider-repl-history-load)
          (cider-set-repl-type 'clj)
          (cider-repl--add-to-input-history "pending")
          (cl-letf (((symbol-function 'cider-repl--history-write) #'ignore))
            (cider-set-repl-type 'cljs)))))
    (after-each
      (when (buffer-live-p repl)
        (with-current-buffer repl
          (remove-hook 'kill-buffer-hook #'cider-repl--save-history-on-kill t)
          (kill-buffer)))
      (delete-directory dir t))

    (it "restores pending input when loading the same file by a relative path"
      (with-current-buffer repl
        (let ((kill-emacs-hook nil))
          (cider-repl-history-load "./.cider-history-clj"))
        (cider-repl--add-to-input-history "new")
        (cider-repl-history-just-save)
        (expect (cider-repl--history-read file) :to-equal '("new" "pending" "shared"))))

    (it "retries pending history even if the active path names a directory"
      (with-current-buffer repl
        (setq-local cider-repl-history-file (file-name-as-directory dir))
        (cider-repl-history-just-save)
        (expect (cider-repl--history-read file) :to-equal '("pending" "shared"))))

    (it "saves later REPLs and retries pending input after an active save fails"
      (with-current-buffer repl
        (setq-local major-mode 'cider-repl-mode))
      (with-temp-buffer
        (let ((first (current-buffer))
              (write (symbol-function 'cider-repl--history-write)))
          (setq-local major-mode 'cider-repl-mode
                      cider-repl-history-file (expand-file-name "read-only" dir))
          (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) (list first repl)))
                    ((symbol-function 'cider-repl--history-write)
                     (lambda (filename)
                       (if (eq first (current-buffer))
                           (error "Read-only file")
                         (funcall write filename)))))
            (cider-repl-history-save-all))))
      (expect (file-exists-p (expand-file-name ".cider-history-cljs" dir)) :to-be-truthy)
      (expect (cider-repl--history-read file) :to-equal '("pending" "shared")))

    (it "keeps independent identical commands when the original history rolled out"
      (let ((cider-repl-history-size 3)
            (kill-emacs-hook nil))
        (with-current-buffer repl
          (cider-set-repl-type 'clj)
          (cider-repl--add-to-input-history "b")
          (cider-repl--add-to-input-history "p")
          (cl-letf (((symbol-function 'cider-repl--history-write) #'ignore))
            (cider-set-repl-type 'cljs))
          (with-temp-file file (prin1 '("z" "n" "b") (current-buffer)))
          (cider-repl-history-just-save)
          (expect (cider-repl--history-read file) :to-equal '("z" "n" "b")))))

    (it "keeps the buffer alive if a save fails during a kill"
      (with-current-buffer repl
        (cider-repl--add-to-input-history "active")
        (cl-letf (((symbol-function 'cider-repl--history-write) #'ignore))
          (expect (kill-buffer repl) :to-throw))
        (expect (buffer-live-p repl) :to-be-truthy)
        (cider-repl-history-just-save)
        (expect (cider-repl--history-read cider-repl-history-file) :to-equal '("active"))
        (expect (cider-repl--history-read file) :to-equal '("pending" "shared"))))

    (it "keeps pending input when a later save truncated the shared history"
      (with-current-buffer repl
        (let ((cider-repl-history-size 2))
          (setq cider-repl--unsaved-histories (list (list file '("p" "b" "a") '("b" "a"))))
          (with-temp-file file (prin1 '("n" "b") (current-buffer)))
          (cider-repl-history-just-save)
          (expect (cider-repl--history-read file) :to-equal '("n" "p"))
          (expect cider-repl--unsaved-histories :to-be nil))))

    (it "preserves repeated inputs before and after the overlap"
      (let ((cider-repl-history-size 3))
        (expect (cider-repl--recover-history '("again" "n" "b") '("again" "b" "a") '("b" "a"))
                :to-equal '("again" "n" "again" "b" "a"))))

    (it "keeps entries saved by another REPL before a retry"
      (with-current-buffer repl
        (with-temp-file file (prin1 '("new" "shared") (current-buffer)))
        (cider-repl-history-just-save)
        (expect (cider-repl--history-read file) :to-equal '("new" "pending" "shared"))))

    (it "leaves invalid contents intact and retries after repair"
      (with-current-buffer repl
        (with-temp-file file (insert "(1)"))
        (cider-repl-history-just-save)
        (expect (cider-repl--history-read file) :to-equal '(1))
        (with-temp-file file (insert "nil"))
        (cider-repl-history-just-save)
        (expect (cider-repl--history-read file) :to-equal '("pending" "shared")))))

  (it "keeps unsaved input separate if writing the old history signals"
    (let ((dir (make-temp-file "cider-history" t))
          (kill-emacs-hook nil))
      (unwind-protect
          (with-temp-buffer
            (setq-local nrepl-project-dir dir
                        cider-repl-history-file 'per-project-and-type)
            (cider-repl-history-load)
            (cider-set-repl-type 'clj)
            (cider-repl--add-to-input-history "clj-only")
            (cl-letf (((symbol-function 'cider-repl--history-write)
                       (lambda (_) (error "Read-only file"))))
              (cider-set-repl-type 'cljs))
            (expect cider-repl-history-file :to-equal (expand-file-name ".cider-history-cljs" dir))
            (expect cider-repl-input-history :to-be nil)
            (cider-repl--add-to-input-history "cljs-only")
            (cider-set-repl-type 'clj)
            (expect cider-repl-input-history :to-equal '("clj-only"))
            (expect (cider-repl--history-read (expand-file-name ".cider-history-cljs" dir))
                    :to-equal '("cljs-only")))
        (delete-directory dir t))))

  (it "retains history if the directory disappears while switching types"
    (let ((dir (make-temp-file "cider-history" t))
          (kill-emacs-hook nil))
      (unwind-protect
          (with-temp-buffer
            (setq-local nrepl-project-dir dir
                        cider-repl-history-file 'per-project-and-type)
            (cider-repl-history-load)
            (cider-set-repl-type 'clj)
            (cider-repl--add-to-input-history "(inc 1)")
            (delete-directory dir)
            (cider-set-repl-type 'cljs)
            (expect cider-repl-input-history :to-be nil)
            (make-directory dir)
            (cider-repl-history-just-save)
            (expect (cider-repl--history-read (expand-file-name ".cider-history-clj" dir))
                    :to-equal '("(inc 1)"))
            (cider-set-repl-type 'clj)
            (expect cider-repl-input-history :to-equal '("(inc 1)")))
        (delete-directory dir t))))

  (it "saves a typed REPL while another is still waiting for its type"
    (let ((dir (make-temp-file "cider-history" t))
          (kill-emacs-hook nil)
          (cider-repl-history-file 'per-project-and-type))
      (unwind-protect
          (with-temp-buffer
            (cider-repl-mode)
            (expect cider-repl-history-file :to-be nil)
            (with-temp-buffer
              (cider-repl-mode)
              (setq-local nrepl-project-dir dir)
              (cider-set-repl-type 'clj)
              (cider-repl--add-to-input-history "typed")
              (cider-repl-history-save-all)
              (expect (cider-repl--history-read cider-repl-history-file)
                      :to-equal '("typed"))))
        (delete-directory dir t))))

  (it "leaves the shared per-project file alone when the type changes"
    (let ((dir (make-temp-file "cider-history" t))
          (kill-emacs-hook nil))
      (unwind-protect
          (with-temp-buffer
            (setq-local nrepl-project-dir dir cider-repl-history-file 'per-project)
            (cider-repl-history-load)
            (cider-repl--add-to-input-history "(+ 1 2)")
            (cider-set-repl-type 'cljs)
            (expect cider-repl-history-file :to-equal (expand-file-name ".cider-history" dir))
            (expect cider-repl-input-history :to-equal '("(+ 1 2)")))
        (delete-directory dir t)))))

;;; cider-repl--history-write tests
;; Tests for graceful degradation when history file cannot be written.
;; Contracts: file-writable-p check, parent directory existence check,
;; warning emission for missing directories, error for other write failures.

(describe "cider-repl--history-write"
  (describe "when file is writable"
    (it "writes history successfully"
      (let* ((temp-dir (make-temp-file "cider-test" t))
             (history-file (expand-file-name "history" temp-dir))
             (cider-repl-input-history '("(+ 1 2)" "(def x 1)"))
             (cider-repl-history-size 100))
        (unwind-protect
            (progn
              (cider-repl--history-write history-file)
              (expect (file-exists-p history-file) :to-be-truthy)
              (with-temp-buffer
                (insert-file-contents history-file)
                (expect (buffer-string) :to-match "CIDER REPL session")))
          (delete-directory temp-dir t)))))

  (describe "when parent directory does not exist"
    (it "emits a warning and returns without error"
      (let* ((temp-dir (make-temp-file "cider-test" t))
             (history-file (expand-file-name "nonexistent/history" temp-dir))
             (cider-repl-input-history '("(+ 1 2)"))
             (cider-repl-history-size 100)
             (warning-emitted nil))
        (unwind-protect
            (progn
              (spy-on 'message :and-call-fake
                      (lambda (&rest args)
                        (when (string-match-p "directory does not exist"
                                              (apply #'format args))
                          (setq warning-emitted t))))
              (expect (cider-repl--history-write history-file) :not :to-throw)
              (expect warning-emitted :to-be-truthy))
          (delete-directory temp-dir t)))))

  (describe "when file is not writable but parent directory exists"
    (it "raises an error"
      (let* ((temp-dir (make-temp-file "cider-test" t))
             (history-file (expand-file-name "history" temp-dir))
             (cider-repl-input-history '("(+ 1 2)"))
             (cider-repl-history-size 100))
        (unwind-protect
            (progn
              (write-region "" nil history-file)
              (set-file-modes history-file #o444)
              ;; Root bypasses file permissions, so mock file-writable-p
              (when (zerop (user-uid))
                (spy-on 'file-writable-p :and-call-fake
                        (lambda (f) (not (string= f history-file)))))
              (expect (cider-repl--history-write history-file)
                      :to-throw 'error))
          (unless (zerop (user-uid))
            (set-file-modes history-file #o644))
          (delete-directory temp-dir t))))))

(describe "cider-repl--help-key"
  (it "resolves a bound command to its key"
    (expect (cider-repl--help-key 'cider-quit 'cider-repl-mode-map)
            :not :to-match "\\`M-x"))
  (it "falls back to an M-x form for an unbound command"
    (expect (cider-repl--help-key 'cider-repl-tests--nope 'cider-repl-mode-map)
            :to-equal "M-x cider-repl-tests--nope")))

(describe "cider-repl--help-section"
  (it "renders the heading over its rows, with literal and resolved keys"
    (let ((s (substring-no-properties
              (cider-repl--help-section
               "Stuff" '(("(doc x)" . "docs") (cider-quit . "quit"))))))
      (expect s :to-match "Stuff")
      (expect s :to-match "(doc x)")
      (expect s :to-match "docs")
      (expect s :to-match "quit"))))

(describe "cider-repl--help-contents"
  (it "covers the REPL workflow sections and a clickable footer"
    (let ((s (cider-repl--help-contents)))
      (expect (substring-no-properties s) :to-match "At the prompt")
      (expect (substring-no-properties s) :to-match "In the REPL")
      (expect (substring-no-properties s) :to-match "From a source buffer")
      (let ((i (string-search "User manual" s)))
        (expect (get-text-property i 'action s) :to-be-truthy))))

  (it "offers a clickable way to the launch details"
    (let* ((s (cider-repl--help-contents))
           (i (string-search "REPL startup info" s)))
      (expect (get-text-property i 'action s) :to-be-truthy))))

(describe "cider-repl-help"
  (it "pops up a read-only help buffer in `cider-repl-help-mode'"
    (spy-on 'pop-to-buffer)
    (cider-repl-help)
    (with-current-buffer cider-repl-help-buffer
      (expect major-mode :to-be 'cider-repl-help-mode)
      (expect buffer-read-only :to-be-truthy))
    (kill-buffer cider-repl-help-buffer)))

(describe "cider-repl-clear-help-banner"
  (it "removes the help hint region tagged with `cider-repl-help-banner'"
    (with-temp-buffer
      (insert "keep before\n")
      (insert (propertize ";; hint line\n" 'cider-repl-help-banner t))
      (insert "keep after\n")
      (cider-repl-clear-help-banner)
      (expect (buffer-string) :to-equal "keep before\nkeep after\n"))))

(describe "cider-repl-handle-external-body"
  (it "renders a fetch button for the URL instead of fetching automatically"
    (let (rendered requested)
      (cl-letf (((symbol-function 'cider-repl--display-external-body)
                 (lambda (_buffer url &rest _) (setq rendered url) t))
                ((symbol-function 'cider-nrepl-send-request)
                 (lambda (&rest _) (setq requested t))))
        (expect (cider-repl-handle-external-body
                 (list "message/external-body"
                       (nrepl-dict "access-type" "URL" "URL" "file:/tmp/x.png"))
                 (current-buffer) "")
                :to-be-truthy)
        (expect rendered :to-equal "file:/tmp/x.png")
        (expect requested :to-be nil))))

  (it "does nothing (but still allows the prompt) without an access type"
    (let (rendered)
      (cl-letf (((symbol-function 'cider-repl--display-external-body)
                 (lambda (_buffer url &rest _) (setq rendered url) t)))
        (expect (cider-repl-handle-external-body
                 (list "message/external-body" (nrepl-dict))
                 (current-buffer) "")
                :to-be-truthy)
        (expect rendered :to-be nil)))))

(describe "cider-repl--emit-verbatim"
  (it "inserts the text into the output area with a trailing newline"
    (with-temp-buffer
      (cider-repl-reset-markers)
      (cider-repl--emit-verbatim (current-buffer) "hello")
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "hello\n")
      ;; the output-end marker has advanced past the inserted text
      (expect (marker-position cider-repl-output-end) :to-equal (point-max))))

  (it "doesn't add a second newline when the text already ends in one"
    (with-temp-buffer
      (cider-repl-reset-markers)
      (cider-repl--emit-verbatim (current-buffer) "hello\n")
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "hello\n")))

  (it "preserves the text properties of the inserted string"
    (with-temp-buffer
      (cider-repl-reset-markers)
      (cider-repl--emit-verbatim (current-buffer) (propertize "styled" 'face 'bold))
      (expect (get-text-property (point-min) 'face) :to-equal 'bold)))

  (it "starts on a fresh line when BOL is requested mid-line"
    (with-temp-buffer
      (insert "mid")
      (cider-repl-reset-markers)
      (cider-repl--emit-verbatim (current-buffer) "text" nil t)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "mid\ntext\n")))

  (it "inserts the result prefix when SHOW-PREFIX is non-nil"
    (with-temp-buffer
      (cider-repl-reset-markers)
      (let ((cider-repl-result-prefix "=> "))
        (cider-repl--emit-verbatim (current-buffer) "res" t))
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "=> res\n"))))

(describe "cider-repl-handle-html"
  (it "emits the rendered HTML verbatim and allows the prompt"
    (spy-on 'cider--render-html-string
            :and-return-value (propertize "rendered" 'face 'bold))
    (with-temp-buffer
      (cider-repl-reset-markers)
      (expect (cider-repl-handle-html "text/html" (current-buffer) "<b>raw</b>")
              :to-be t)
      (expect 'cider--render-html-string :to-have-been-called-with "<b>raw</b>")
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "rendered\n")
      ;; the faces produced by the HTML renderer survive
      (expect (get-text-property (point-min) 'face) :to-equal 'bold))))

(describe "cider-repl--display-external-body"
  (it "inserts the URL as a browse-url button plus a fetch button"
    (with-temp-buffer
      (cider-repl-reset-markers)
      (expect (cider-repl--display-external-body (current-buffer) "file:/tmp/x.html")
              :to-be t)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "file:/tmp/x.html [show content]")
      ;; activating the URL button opens it in the browser
      (spy-on 'browse-url)
      (funcall (get-text-property (point-min) 'action) nil)
      (expect 'browse-url :to-have-been-called-with "file:/tmp/x.html")
      ;; activating [show content] triggers the slurp fetch
      (spy-on 'cider-repl--fetch-external-body)
      (goto-char (point-min))
      (search-forward "[show content]")
      (funcall (get-text-property (match-beginning 0) 'action) nil)
      (expect 'cider-repl--fetch-external-body
              :to-have-been-called-with (current-buffer) "file:/tmp/x.html"))))

(describe "cider-repl--fetch-external-body"
  (it "requests the URL's content via the cider/slurp op"
    (spy-on 'cider-nrepl-send-request)
    (spy-on 'cider-repl-handler :and-return-value #'ignore)
    (cider-repl--fetch-external-body (current-buffer) "file:/tmp/x.html")
    (expect 'cider-repl-handler :to-have-been-called-with (current-buffer))
    (expect 'cider-nrepl-send-request :to-have-been-called-with
            '("op" "cider/slurp" "url" "file:/tmp/x.html") #'ignore)))

(describe "cider-repl-content-type-handler-alist"
  (it "maps the supported content types to defined handler functions"
    (expect (mapcar #'car cider-repl-content-type-handler-alist)
            :to-have-same-items-as
            '("message/external-body" "image/jpeg" "image/png"
              "image/svg+xml" "text/html"))
    (dolist (entry cider-repl-content-type-handler-alist)
      (expect (functionp (cdr entry)) :to-be-truthy))))

(describe "cider-repl--input-complete-p"
  :var (input-complete-p)
  (before-all
    (setq input-complete-p
          (lambda (input)
            (with-temp-buffer
              (clojure-mode)
              (insert input)
              (cider-repl--input-complete-p (point-min) (point-max))))))

  (it "treats unbalanced lists and strings as incomplete"
    (expect (funcall input-complete-p "(+ 1") :not :to-be-truthy)
    (expect (funcall input-complete-p "'(1 2") :not :to-be-truthy)
    (expect (funcall input-complete-p "\"foo") :not :to-be-truthy))

  (it "treats unbalanced maps, vectors and sets as incomplete (#4203)"
    (expect (funcall input-complete-p "{:a \"foo\"") :not :to-be-truthy)
    (expect (funcall input-complete-p "[1 2") :not :to-be-truthy)
    (expect (funcall input-complete-p "#{1 2") :not :to-be-truthy)
    (expect (funcall input-complete-p "^{:x 1} [a") :not :to-be-truthy))

  (it "treats unbalanced reader conditionals, namespaced maps and discards as incomplete"
    (dolist (input '("#?(:clj 1" "#?@(:clj [1 2]" "#:a{:b 1" "#::{:b 1" "#::s{:b 1"
                     "#_(foo" "#(inc %" "#\"a+"))
      (expect (funcall input-complete-p input) :not :to-be-truthy))
    (dolist (input '("#?(:clj 1 :cljs 2)" "#?@(:clj [1 2])" "#:a{:b 1}" "#::{:b 1}"
                     "#_(foo) 1" "#(inc %)" "#\"a+\""))
      (expect (funcall input-complete-p input) :to-be-truthy)))

  (it "treats balanced input as complete"
    (expect (funcall input-complete-p "(+ 1 2)") :to-be-truthy)
    (expect (funcall input-complete-p "{:a \"foo\" :b 2}") :to-be-truthy)
    (expect (funcall input-complete-p "[1 2] [3 4]") :to-be-truthy)
    (expect (funcall input-complete-p "#{1 2}") :to-be-truthy)
    (expect (funcall input-complete-p "^{:x 1} [a]") :to-be-truthy))

  (it "tolerates extra closing delimiters"
    (expect (funcall input-complete-p "(+ 1 2))") :to-be-truthy)
    (expect (funcall input-complete-p "[1 2]]") :to-be-truthy)
    (expect (funcall input-complete-p "{:a 1}}") :to-be-truthy))

  (it "treats input not starting with a delimiter as complete"
    (expect (funcall input-complete-p "foo") :to-be-truthy)
    (expect (funcall input-complete-p "42") :to-be-truthy)))

(describe "cider-repl-mode-map"
  ;; The plain-eval commands were removed from the REPL keymap: they ran
  ;; source-buffer eval machinery (fringe indicators and the like) in the REPL
  ;; for a use case that was niche to begin with.
  (it "does not bind the source-buffer eval commands"
    ;; `C-x C-e' is shadowed with `undefined' so it doesn't fall through to the
    ;; global Emacs Lisp `eval-last-sexp'; `C-c C-v' is simply left unbound.
    (expect (lookup-key cider-repl-mode-map (kbd "C-x C-e")) :to-be 'undefined)
    (expect (lookup-key cider-repl-mode-map (kbd "C-c C-v")) :to-be nil))

  (it "does not inject clojure-mode's source-editing refactor map"
    (expect (lookup-key cider-repl-mode-map (kbd "C-c C-r")) :to-be nil))

  (it "keeps the macroexpand and inspect commands"
    (expect (lookup-key cider-repl-mode-map (kbd "C-c C-m")) :to-be 'cider-macroexpand-1)
    (expect (lookup-key cider-repl-mode-map (kbd "C-c M-i")) :to-be 'cider-inspect))

  (it "binds C-c M-m to the macroexpand menu, matching cider-mode"
    (expect (lookup-key cider-repl-mode-map (kbd "C-c M-m")) :to-be 'cider-macroexpand-menu)))

(describe "cider-repl--state-fallback-p"
  (before-each
    (spy-on 'cider-runtime :and-return-value 'clojure)
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil))

  (it "is non-nil for a REPL without the track-state middleware"
    (with-temp-buffer
      (setq-local cider-repl-type 'clj)
      (expect (cider-repl--state-fallback-p (current-buffer)) :to-be-truthy)))

  (it "is nil when the middleware is there"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (with-temp-buffer
      (setq-local cider-repl-type 'clj)
      (expect (cider-repl--state-fallback-p (current-buffer)) :to-be nil)))

  (it "is nil for a ClojureScript REPL hosted by a Clojure server"
    (with-temp-buffer
      (setq-local cider-repl-type 'cljs)
      (expect (cider-repl--state-fallback-p (current-buffer)) :to-be nil)))

  (it "is non-nil for a ClojureScript runtime with an nREPL server of its own"
    (spy-on 'cider-runtime :and-return-value 'nbb)
    (with-temp-buffer
      (setq-local cider-repl-type 'cljs)
      (expect (cider-repl--state-fallback-p (current-buffer)) :to-be-truthy)))

  (it "is non-nil for a runtime CIDER knows nothing about"
    (spy-on 'cider-runtime :and-return-value 'generic)
    (with-temp-buffer
      (setq-local cider-repl-type 'clj)
      (expect (cider-repl--state-fallback-p (current-buffer)) :to-be-truthy)))

  (it "is nil once the server has failed to evaluate the state request"
    (with-temp-buffer
      (setq-local cider-repl-type 'clj)
      (setq-local cider--failed-eval-fallbacks '("cider/get-state"))
      (expect (cider-repl--state-fallback-p (current-buffer)) :to-be nil))))

(describe "cider-repl--state-fallback-handler"
  (before-each
    (spy-on 'nrepl--mark-id-completed)
    (spy-on 'cider-repl--update-ns-cache))

  (it "updates the cache with the namespaces that differ from the cached ones"
    (with-temp-buffer
      (setq-local cider-repl-ns-cache (nrepl-dict "a" (nrepl-dict "interns" (nrepl-dict))))
      (cider-repl--state-fallback-handler
       (current-buffer)
       (nrepl-dict "changed-namespaces"
                   (nrepl-dict "a" (nrepl-dict "interns" (nrepl-dict))
                               "b" (nrepl-dict "interns"
                                               (nrepl-dict "f" (nrepl-dict "fn" "true"))))))
      (expect 'cider-repl--update-ns-cache :to-have-been-called-with
              (nrepl-dict "b" (nrepl-dict "interns"
                                          (nrepl-dict "f" (nrepl-dict "fn" "true")))))))

  (it "treats everything as changed when nothing is cached yet"
    (with-temp-buffer
      (cider-repl--state-fallback-handler
       (current-buffer) (nrepl-dict "changed-namespaces" (nrepl-dict "a" (nrepl-dict))))
      (expect 'cider-repl--update-ns-cache :to-have-been-called-with
              (nrepl-dict "a" (nrepl-dict)))))

  (it "ignores the responses that carry no state"
    (spy-on 'cider-repl--state-fallback-p :and-return-value t)
    (with-temp-buffer
      (add-hook 'nrepl-response-handler-functions #'cider-repl--state-fallback-watcher nil 'local)
      (cider-repl--state-fallback-handler (current-buffer)
                                          (nrepl-dict "id" "7" "status" '("done")))
      (cider-repl--state-fallback-handler (current-buffer) (nrepl-dict "out" "noise"))
      (expect 'cider-repl--update-ns-cache :not :to-have-been-called)
      ;; the request is over, though
      (expect 'nrepl--mark-id-completed :to-have-been-called-with "7")
      (expect nrepl-response-handler-functions
              :to-contain #'cider-repl--state-fallback-watcher)))

  (it "stops watching the evaluations once the server has failed to answer"
    (spy-on 'cider-repl--state-fallback-p :and-return-value nil)
    (with-temp-buffer
      (add-hook 'nrepl-response-handler-functions #'cider-repl--state-fallback-watcher nil 'local)
      (cider-repl--state-fallback-handler (current-buffer)
                                          (nrepl-dict "status" '("eval-error" "done")))
      (expect nrepl-response-handler-functions
              :not :to-contain #'cider-repl--state-fallback-watcher)))

  (it "does nothing once the REPL buffer is gone"
    (let ((repl (generate-new-buffer " *dead repl*")))
      (kill-buffer repl)
      (cider-repl--state-fallback-handler
       repl (nrepl-dict "changed-namespaces" (nrepl-dict "a" (nrepl-dict))))
      (expect 'cider-repl--update-ns-cache :not :to-have-been-called))))

(describe "cider-repl--update-ns-cache"
  (it "merges the changed namespaces into the cache of the REPL"
    (with-temp-buffer
      (setq-local cider-repl-ns-cache (nrepl-dict "a" (nrepl-dict "aliases" (nrepl-dict))))
      (cider-repl--update-ns-cache (nrepl-dict "b" (nrepl-dict "aliases" (nrepl-dict))))
      (expect (nrepl-dict-keys cider-repl-ns-cache) :to-equal '("a" "b"))))

  (it "refreshes the font-locking of the linked buffers the change affects"
    (spy-on 'cider-refresh-dynamic-font-lock)
    (with-temp-buffer
      (let ((repl (current-buffer)))
        (spy-on 'cider-repl--linked-buffer-p :and-call-fake (lambda (_) (eq (current-buffer) repl)))
        (spy-on 'cider-current-ns :and-return-value "a")
        (cider-repl--update-ns-cache (nrepl-dict "a" (nrepl-dict "aliases" (nrepl-dict))))
        (expect 'cider-refresh-dynamic-font-lock :to-have-been-called-with
                (nrepl-dict "aliases" (nrepl-dict)))))))

(describe "cider-repl--request-state-fallback"
  (before-each
    (spy-on 'process-live-p :and-return-value t)
    (spy-on 'cider-nrepl-send-request)
    (spy-on 'cider-repl--state-fallback-p :and-return-value t)
    (spy-on 'cider-repl--state-fallback-namespaces
            :and-return-value '("user" "demo.core"))
    (spy-on 'cider-resolve--core-ns-name :and-return-value "clojure.core"))

  (it "asks for the namespaces Emacs has buffers for"
    (with-temp-buffer
      (cider-repl--request-state-fallback (current-buffer))
      (expect (car (spy-calls-args-for 'cider-nrepl-send-request 0))
              :to-equal '("op" "cider/get-state"
                          "namespaces" ("user" "demo.core")
                          "core-ns" "clojure.core"))))

  (it "fetches the core namespace only until it's cached"
    (spy-on 'cider-resolve--core-ns-name :and-return-value "cljs.core")
    (with-temp-buffer
      (setq-local cider-repl-ns-cache (nrepl-dict "cljs.core" (nrepl-dict)))
      (cider-repl--request-state-fallback (current-buffer))
      (expect (car (spy-calls-args-for 'cider-nrepl-send-request 0))
              :to-equal '("op" "cider/get-state"
                          "namespaces" ("user" "demo.core")
                          "core-ns" "cljs.core"
                          "skip-core" t))))

  (it "sends nothing once the server has failed to answer"
    (spy-on 'cider-repl--state-fallback-p :and-return-value nil)
    (with-temp-buffer
      (cider-repl--request-state-fallback (current-buffer))
      (expect 'cider-nrepl-send-request :not :to-have-been-called)))

  (it "sends nothing over a dead connection"
    (spy-on 'process-live-p :and-return-value nil)
    (with-temp-buffer
      (cider-repl--request-state-fallback (current-buffer))
      (expect 'cider-nrepl-send-request :not :to-have-been-called))))

(describe "cider-repl--state-fallback-namespaces"
  (it "returns the REPL's namespace as a plain string"
    (with-temp-buffer
      (setq-local cider-buffer-ns (propertize "demo.core" 'face 'font-lock-type-face))
      (let ((namespaces (cider-repl--state-fallback-namespaces (current-buffer))))
        (expect namespaces :to-equal '("demo.core"))
        (expect (text-properties-at 0 (car namespaces)) :to-be nil)))))

(describe "cider-repl--state-fallback-watcher"
  (before-each
    (spy-on 'cider-repl--schedule-state-fallback))

  (it "schedules a state request when an evaluation returns or fails"
    (with-temp-buffer
      (setq-local nrepl-tooling-session "tooling")
      (cider-repl--state-fallback-watcher (nrepl-dict "session" "main" "value" "1"))
      (cider-repl--state-fallback-watcher (nrepl-dict "session" "main" "status" '("eval-error")))
      (expect 'cider-repl--schedule-state-fallback :to-have-been-called-times 2)))

  (it "ignores the tooling session and the responses of other ops"
    (with-temp-buffer
      (setq-local nrepl-tooling-session "tooling")
      (cider-repl--state-fallback-watcher (nrepl-dict "session" "tooling" "value" "1"))
      (cider-repl--state-fallback-watcher (nrepl-dict "session" "main" "status" '("done")))
      (cider-repl--state-fallback-watcher (nrepl-dict "session" "main" "completions" '()))
      (expect 'cider-repl--schedule-state-fallback :not :to-have-been-called))))

(describe "cider-repl--maybe-request-ns-state"
  (before-each
    (spy-on 'cider-current-repl :and-return-value 'repl)
    (spy-on 'cider-current-ns :and-return-value "demo.core")
    (spy-on 'cider-ns-load-cache :and-return-value (nrepl-dict "user" (nrepl-dict)))
    (spy-on 'cider-repl--linked-buffer-p :and-return-value t)
    (spy-on 'cider-repl--state-fallback-p :and-return-value t)
    (spy-on 'cider-repl--schedule-state-fallback))

  (it "asks for the state of a namespace the connection knows nothing about"
    (cider-repl--maybe-request-ns-state)
    (expect 'cider-repl--schedule-state-fallback :to-have-been-called-with 'repl))

  (it "does nothing when the namespace is cached already"
    (spy-on 'cider-ns-load-cache :and-return-value (nrepl-dict "demo.core" (nrepl-dict)))
    (cider-repl--maybe-request-ns-state)
    (expect 'cider-repl--schedule-state-fallback :not :to-have-been-called))

  (it "does nothing for a server that reports its state on its own"
    (spy-on 'cider-repl--state-fallback-p :and-return-value nil)
    (cider-repl--maybe-request-ns-state)
    (expect 'cider-repl--schedule-state-fallback :not :to-have-been-called))

  (it "does nothing for a buffer that isn't linked to the REPL"
    (spy-on 'cider-repl--linked-buffer-p :and-return-value nil)
    (cider-repl--maybe-request-ns-state)
    (expect 'cider-repl--schedule-state-fallback :not :to-have-been-called))

  (it "does nothing without a connection"
    (spy-on 'cider-current-repl :and-return-value nil)
    (cider-repl--maybe-request-ns-state)
    (expect 'cider-repl--schedule-state-fallback :not :to-have-been-called)))

(describe "cider-repl--init-state-fallback"
  (it "watches the evaluations of a REPL that needs it, and asks for its state"
    (spy-on 'cider-repl--state-fallback-p :and-return-value t)
    (spy-on 'cider-repl--schedule-state-fallback)
    (with-temp-buffer
      (cider-repl--init-state-fallback)
      (expect nrepl-response-handler-functions
              :to-contain #'cider-repl--state-fallback-watcher)
      (expect 'cider-repl--schedule-state-fallback :to-have-been-called))))
