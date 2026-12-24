;;; cider-test-tests.el  -*- lexical-binding: t; -*-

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
(require 'cider-test)
(require 'cider-client)
(require 'spinner)

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider--test-var-p"
  (it "uses cider/get-state op when available"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-resolve--get-in :and-return-value t)
    (expect (cider--test-var-p "myapp.core-test" "my-test") :to-be-truthy)
    (expect 'cider-resolve--get-in :to-have-been-called-with
            "myapp.core-test" "interns" "my-test" "test"))

  (it "returns nil via cider/get-state when var is not a test"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value t)
    (spy-on 'cider-resolve--get-in :and-return-value nil)
    (expect (cider--test-var-p "myapp.core" "my-fn") :not :to-be-truthy))

  (it "falls back to eval when cider/get-state is not available"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (spy-on 'cider-sync-tooling-eval :and-return-value
            '(dict "value" "true"))
    (expect (cider--test-var-p "myapp.core-test" "my-test") :to-be-truthy)
    (expect 'cider-sync-tooling-eval :to-have-been-called))

  (it "returns nil via eval fallback when var is not a test"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (spy-on 'cider-sync-tooling-eval :and-return-value
            '(dict "value" "false"))
    (expect (cider--test-var-p "myapp.core" "my-fn") :not :to-be-truthy)))

(describe "cider-test--prompt-for-selectors"
  (it "keeps the selectors in a history of their own and drops their colons"
    (spy-on 'cider-read-from-minibuffer :and-return-value ":smoke slow")
    (expect (cider-test--prompt-for-selectors "Selectors: ")
            :to-equal '("smoke" "slow"))
    (expect 'cider-read-from-minibuffer :to-have-been-called-with
            "Selectors: " nil nil nil 'cider-test-selector-history)))

(describe "cider-test--string-contains-newline"
  (it "Returns `t' only for escaped newlines"
    (expect (cider-test--string-contains-newline "n")
            :to-equal
            nil)
    (expect (cider-test--string-contains-newline "Hello\nWorld")
            :to-equal
            nil)
    (expect (cider-test--string-contains-newline "Hello\\nWorld")
            :to-equal
            t)))

(describe "cider-test-spinner-start"
  (it "starts a spinner in the given buffer when enabled"
    (let ((cider-show-spinner t)
          (buf (generate-new-buffer " *test-spinner*")))
      (unwind-protect
          (progn
            (cider-test-spinner-start buf)
            (expect (buffer-local-value 'spinner-current buf) :to-be-truthy)
            (expect cider-test--spinner-buffers :to-contain buf))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (when spinner-current (spinner-stop)))
          (kill-buffer buf))
        (setq cider-test--spinner-buffers nil))))

  (it "does nothing when cider-show-spinner is nil"
    (let ((cider-show-spinner nil)
          (buf (generate-new-buffer " *test-spinner*")))
      (unwind-protect
          (progn
            (cider-test-spinner-start buf)
            (expect (buffer-local-value 'spinner-current buf) :not :to-be-truthy)
            (expect cider-test--spinner-buffers :not :to-contain buf))
        (kill-buffer buf)))))

(describe "cider-test-spinner-stop"
  (it "stops spinners in all tracked buffers"
    (let ((cider-show-spinner t)
          (buf1 (generate-new-buffer " *test-spinner-1*"))
          (buf2 (generate-new-buffer " *test-spinner-2*")))
      (unwind-protect
          (progn
            (cider-test-spinner-start buf1)
            (cider-test-spinner-start buf2)
            (expect (spinner--active-p (buffer-local-value 'spinner-current buf1))
                    :to-be-truthy)
            (expect (spinner--active-p (buffer-local-value 'spinner-current buf2))
                    :to-be-truthy)
            (cider-test-spinner-stop)
            (expect (spinner--active-p (buffer-local-value 'spinner-current buf1))
                    :not :to-be-truthy)
            (expect (spinner--active-p (buffer-local-value 'spinner-current buf2))
                    :not :to-be-truthy)
            (expect cider-test--spinner-buffers :to-be nil))
        (when (buffer-live-p buf1) (kill-buffer buf1))
        (when (buffer-live-p buf2) (kill-buffer buf2))
        (setq cider-test--spinner-buffers nil)))))

(describe "cider-test--extract-from-actual"
  (it "extracts the first form from an actual result"
    (expect (cider-test--extract-from-actual "(not (= 3 4))" 1)
            :to-equal "3"))

  (it "extracts the second form from an actual result"
    (expect (cider-test--extract-from-actual "(not (= 3 4))" 2)
            :to-equal "4"))

  (it "handles nested forms"
    (expect (cider-test--extract-from-actual "(not (= {:a 1} {:a 2}))" 1)
            :to-equal "{:a 1}")
    (expect (cider-test--extract-from-actual "(not (= {:a 1} {:a 2}))" 2)
            :to-equal "{:a 2}")))

(describe "cider-test--ediff-values"
  (it "takes the values as reported when the actual one isn't an assertion"
    (expect (cider-test--ediff-values "\"hello world\"\n" "\"hello there\"\n" nil)
            :to-equal '("\"hello world\"\n" "\"hello there\"\n"))
    (expect (cider-test--ediff-values "{:a 1}\n" "[1 2]\n" nil)
            :to-equal '("{:a 1}\n" "[1 2]\n")))

  (it "reads the values out of a failed assertion"
    (expect (cider-test--ediff-values "(= 3 4)\n" "(not (= 3 4))\n" nil)
            :to-equal '("3" "4")))

  (it "prefers the actual value that comes with the diffs"
    (expect (cider-test--ediff-values "{:a 1}\n" "{:a 2}\n"
                                      '(("{:a 2}\n" ("{:a 1}\n" "{:a 2}\n"))))
            :to-equal '("{:a 1}\n" "{:a 2}\n"))))

(describe "cider-test--var-passed-p"
  (it "is true only when every assertion passed"
    (expect (cider-test--var-passed-p (list (nrepl-dict "type" "pass")
                                            (nrepl-dict "type" "pass")))
            :to-be-truthy)
    (expect (cider-test--var-passed-p (list (nrepl-dict "type" "pass")
                                            (nrepl-dict "type" "fail")))
            :not :to-be-truthy)
    (expect (cider-test--var-passed-p (list (nrepl-dict "type" "error")))
            :not :to-be-truthy)))

(describe "cider-test--add-fringe-indicator (#3721)"
  (it "uses the success fringe for a passing var and the failure fringe for a failing one"
    (with-temp-buffer
      (clojure-mode)
      (insert "(deftest foo (is true))\n(deftest bar (is false))\n")
      (cider-test--add-fringe-indicator (current-buffer) 1 t)
      (cider-test--add-fringe-indicator (current-buffer) 2 nil)
      (goto-char (point-min))
      (expect (overlay-get (car (overlays-at (line-beginning-position))) 'before-string)
              :to-equal cider--fringe-overlay-good)
      (forward-line 1)
      (expect (overlay-get (car (overlays-at (line-beginning-position))) 'before-string)
              :to-equal cider--fringe-overlay-bad)))
  (it "does nothing when the line is nil"
    (with-temp-buffer
      (insert "x")
      (cider-test--add-fringe-indicator (current-buffer) nil t)
      (expect (overlays-in (point-min) (point-max)) :to-be nil))))

(describe "cider-test-menu--selectors"
  (it "splits on whitespace and strips leading colons"
    (expect (cider-test-menu--selectors ":integration :slow")
            :to-equal '("integration" "slow")))
  (it "returns nil when given nil"
    (expect (cider-test-menu--selectors nil) :to-be nil)))

(describe "cider-test-menu--apply-args"
  (it "binds the include and exclude selectors from the args"
    (let (include exclude)
      (cider-test-menu--apply-args
       '("--include=:integration" "--exclude=:slow :flaky")
       (lambda () (setq include cider-test-default-include-selectors
                        exclude cider-test-default-exclude-selectors)))
      (expect include :to-equal '("integration"))
      (expect exclude :to-equal '("slow" "flaky"))))

  (it "keeps the configured defaults when no selector args are set"
    (let ((cider-test-default-include-selectors '("keep"))
          (cider-test-default-exclude-selectors '("skip"))
          captured)
      (cider-test-menu--apply-args
       nil
       (lambda () (setq captured (list cider-test-default-include-selectors
                                       cider-test-default-exclude-selectors))))
      (expect captured :to-equal '(("keep") ("skip"))))))

(describe "cider-test-execute"
  (it "fails fast without a session, before dispatching to any REPL"
    (spy-on 'cider-ensure-session :and-call-fake
            (lambda () (user-error "No linked CIDER sessions")))
    (spy-on 'cider-map-repls)
    (expect (cider-test-execute :loaded) :to-throw 'user-error)
    ;; the guard must fire before any REPL dispatch / side effect
    (expect 'cider-map-repls :not :to-have-been-called))

  (describe "and the buffers edited since they were loaded"
    (before-each
      (spy-on 'cider-ensure-session)
      (spy-on 'cider-test-clear-highlights)
      (spy-on 'cider-map-repls)
      (spy-on 'cider-ns-state-load-stale-buffers))

    (it "has them loaded before the tests run"
      (cider-test-execute "demo.core-test")
      (expect 'cider-ns-state-load-stale-buffers :to-have-been-called-with 'test))

    (it "leaves them alone in the silent run that follows a load"
      (cider-test-execute "demo.core-test" nil 'silent)
      (expect 'cider-ns-state-load-stale-buffers :not :to-have-been-called))

    (it "doesn't run the tests when one of them fails to load"
      (spy-on 'cider-ns-state-load-stale-buffers :and-call-fake
              (lambda (_) (user-error "Loading failed")))
      (expect (cider-test-execute "demo.core-test") :to-throw 'user-error)
      (expect 'cider-map-repls :not :to-have-been-called))))

(defun cider-test-tests--event (&rest plist)
  "Build a test-event dict out of PLIST."
  (apply #'nrepl-dict plist))

(defun cider-test-tests--failure (ns var)
  "A non-passing assertion of VAR in NS, as cider-nrepl sends it."
  (nrepl-dict "type" "fail" "ns" ns "var" var "index" 0
              "expected" "1\n" "actual" "2\n"))

(describe "cider-test-render-assertion"
  (it "doesn't echo \"Mark set\" for the values it inserts"
    (let (echoed)
      (spy-on 'message :and-call-fake
              (lambda (&rest args)
                (unless inhibit-message
                  (push (car args) echoed))))
      (with-temp-buffer
        (cider-test-render-assertion
         (current-buffer)
         (nrepl-dict "type" "fail" "var" "a" "expected" "1\n" "actual" "2\n")))
      (expect echoed :to-be nil))))

(describe "cider-test--handle-event"
  :var (report)
  (before-each
    (spy-on 'message)
    (spy-on 'cider-popup-buffer-display :and-call-fake
            (lambda (buffer-name &optional _select) (get-buffer buffer-name))))

  (after-each
    (when (buffer-live-p report)
      (kill-buffer report))
    (setq report nil))

  (it "echoes the namespace being tested"
    (cider-test--handle-event (cider-test-tests--event "type" "begin-ns" "ns" "foo-test")
                              nil nil)
    (expect 'message :to-have-been-called))

  (it "echoes nothing when silent"
    (cider-test--handle-event (cider-test-tests--event "type" "begin-ns" "ns" "foo-test")
                              nil t)
    (expect 'message :not :to-have-been-called))

  (it "doesn't announce the namespace again in a single-namespace run"
    (cider-test--handle-event (cider-test-tests--event "type" "begin-ns" "ns" "foo-test")
                              nil nil t)
    (expect 'message :not :to-have-been-called))

  (it "leaves the report alone for a var without failures"
    (expect (cider-test--handle-event
             (cider-test-tests--event "type" "end-var" "ns" "foo-test" "var" "a"
                                      "results" nil
                                      "summary" (nrepl-dict "test" 1 "fail" 0 "error" 0))
             nil nil)
            :to-be nil))

  (it "puts failures into the report as they arrive"
    (let ((summary (nrepl-dict "test" 2 "fail" 1 "error" 0)))
      (setq report (cider-test--handle-event
                    (cider-test-tests--event "type" "end-var" "ns" "foo-test" "var" "a"
                                             "results" (list (cider-test-tests--failure "foo-test" "a"))
                                             "summary" summary)
                    nil nil))
      (expect (buffer-live-p report) :to-be-truthy)
      (expect (cider-test--handle-event
               (cider-test-tests--event "type" "end-var" "ns" "foo-test" "var" "b"
                                        "results" (list (cider-test-tests--failure "foo-test" "b"))
                                        "summary" summary)
               report nil)
              :to-be report)
      (with-current-buffer report
        (expect (buffer-string) :to-match "Running tests")
        (expect (buffer-string) :to-match "Fail in a")
        (expect (buffer-string) :to-match "Fail in b")
        (expect buffer-read-only :to-be-truthy)))))

(describe "cider-test-highlight-problems"
  :var (results)
  (before-each
    (setq results (nrepl-dict "a.b-test"
                              (nrepl-dict "passes" (list (nrepl-dict "type" "pass"))
                                          "fails" (list (nrepl-dict "type" "fail")))))
    (spy-on 'cider-var-info :and-return-value
            (nrepl-dict "file" "/tmp/asked.clj" "line" 7))
    (spy-on 'cider-find-file :and-call-fake (lambda (_) (current-buffer)))
    (spy-on 'cider-test-highlight-problem)
    (spy-on 'cider-test--add-fringe-indicator)
    (spy-on 'cider--use-fringe-indicators-p :and-return-value t))

  (it "finds the vars where the report says they are, without asking"
    (with-temp-buffer
      (cider-test-highlight-problems
       results
       (nrepl-dict "a.b-test"
                   (nrepl-dict "passes" (nrepl-dict "file" "/tmp/told.clj" "line" 3)
                               "fails" (nrepl-dict "file" "/tmp/told.clj" "line" 9))))
      (expect 'cider-var-info :not :to-have-been-called)
      (expect 'cider-find-file :to-have-been-called-with "/tmp/told.clj")
      (expect 'cider-test-highlight-problem :to-have-been-called-times 1)
      (expect 'cider-test--add-fringe-indicator
              :to-have-been-called-with (current-buffer) 3 t)
      (expect 'cider-test--add-fringe-indicator
              :to-have-been-called-with (current-buffer) 9 nil)))

  (it "asks the server about a var the report doesn't locate"
    (with-temp-buffer
      (cider-test-highlight-problems results nil)
      (expect 'cider-var-info :to-have-been-called-with
              "a.b-test/fails" nil cider-info-location-keys)
      (expect 'cider-find-file :to-have-been-called-with "/tmp/asked.clj")
      (expect 'cider-test--add-fringe-indicator
              :to-have-been-called-with (current-buffer) 7 nil))))

(describe "cider-test--run-op"
  (it "runs a namespace with cider/test, whatever the server"
    (spy-on 'nrepl-aux-info :and-return-value (nrepl-dict "version-string" "0.65.1"))
    (expect (cider-test--run-op "some.ns" 'repl) :to-equal "cider/test"))

  (it "reruns what didn't pass with cider/retest"
    (spy-on 'nrepl-aux-info :and-return-value (nrepl-dict "version-string" "0.66.0"))
    (expect (cider-test--run-op :non-passing 'repl) :to-equal "cider/retest"))

  (it "runs the project with cider/test where that op can"
    (dolist (version '("0.66.0-alpha1" "0.66.0" "1.0.0"))
      (spy-on 'nrepl-aux-info :and-return-value (nrepl-dict "version-string" version))
      (expect (cider-test--run-op :project 'repl) :to-equal "cider/test")
      (expect (cider-test--run-op :loaded 'repl) :to-equal "cider/test")))

  (it "runs the project with cider/test-all on an older or unknown server"
    (dolist (version '("0.65.1" nil "what"))
      (spy-on 'nrepl-aux-info :and-return-value (nrepl-dict "version-string" version))
      (expect (cider-test--run-op :project 'repl) :to-equal "cider/test-all")
      (expect (cider-test--run-op :loaded 'repl) :to-equal "cider/test-all"))))

(describe "cider-test-execute with streaming"
  :var (sent callback)
  (before-each
    (setq sent nil callback nil)
    (spy-on 'cider-ensure-session)
    (spy-on 'cider-test-clear-highlights)
    (spy-on 'cider-test-spinner-start)
    (spy-on 'cider-test-spinner-stop)
    (spy-on 'cider-test-highlight-problems)
    (spy-on 'nrepl--mark-id-completed)
    (spy-on 'nrepl-aux-info)
    (spy-on 'message)
    (spy-on 'cider-map-repls :and-call-fake
            (lambda (_type function) (mapcar function '(conn))))
    (spy-on 'cider-nrepl-send-request :and-call-fake
            (lambda (request cb &rest _)
              (setq sent request callback cb)))
    (spy-on 'cider-popup-buffer :and-call-through)
    (spy-on 'cider-popup-buffer-display :and-call-fake
            (lambda (buffer-name &optional _select)
              (let ((buffer (get-buffer buffer-name)))
                (set-window-buffer (selected-window) buffer)
                buffer))))

  (after-each
    (when (get-buffer cider-test-report-buffer)
      (kill-buffer cider-test-report-buffer)))

  (it "asks for streamed results"
    (let ((cider-test-stream-results t))
      (cider-test-execute "foo-test")
      (expect (lax-plist-get sent "stream") :to-equal "true")))

  (it "doesn't ask for them when the tests run in more than one REPL"
    (spy-on 'cider-map-repls :and-call-fake
            (lambda (_type function) (mapcar function '(clj-conn cljs-conn))))
    (let ((cider-test-stream-results t)
          (requests nil))
      (spy-on 'cider-nrepl-send-request :and-call-fake
              (lambda (request &rest _) (push request requests)))
      (cider-test-execute "foo-test")
      (expect (length requests) :to-equal 2)
      (dolist (request requests)
        (expect (member "stream" request) :to-be nil))))

  (it "doesn't ask for them when turned off"
    (let ((cider-test-stream-results nil))
      (cider-test-execute "foo-test")
      (expect (member "stream" sent) :to-be nil)))

  (it "runs all the tests by default instead of stopping at the first failure"
    (let ((cider-test-fail-fast (default-toplevel-value 'cider-test-fail-fast)))
      (cider-test-execute "foo-test")
      (expect (member "fail-fast" sent) :to-be nil)))

  (it "shows the streamed report without selecting it, and selects the final one"
    (let ((cider-test-stream-results t)
          (cider-auto-select-test-report-buffer t)
          (failure (cider-test-tests--failure "foo-test" "a")))
      (cider-test-execute "foo-test")
      (funcall callback
               (nrepl-dict "test-event"
                           (nrepl-dict "type" "end-var" "ns" "foo-test" "var" "a"
                                       "results" (list failure)
                                       "summary" (nrepl-dict "test" 1 "fail" 1 "error" 0))))
      (expect (spy-calls-args-for 'cider-popup-buffer 0)
              :to-equal (list cider-test-report-buffer nil))
      (funcall callback
               (nrepl-dict "summary" (nrepl-dict "ns" 1 "var" 1 "test" 1 "pass" 0 "fail" 1 "error" 0)
                           "results" (nrepl-dict "foo-test" (nrepl-dict "a" (list failure)))
                           "status" '("done")))
      (expect (spy-calls-args-for 'cider-popup-buffer 1)
              :to-equal (list cider-test-report-buffer t))
      (with-current-buffer cider-test-report-buffer
        (expect (buffer-string) :to-match "Test Summary")
        (expect (buffer-string) :not :to-match "Running tests"))))

  (it "selects the final report again when the streamed one was dismissed"
    (let ((cider-test-stream-results t)
          (cider-auto-select-test-report-buffer t)
          (failure (cider-test-tests--failure "foo-test" "a")))
      (cider-test-execute "foo-test")
      (funcall callback
               (nrepl-dict "test-event"
                           (nrepl-dict "type" "end-var" "ns" "foo-test" "var" "a"
                                       "results" (list failure)
                                       "summary" (nrepl-dict "test" 1 "fail" 1 "error" 0))))
      (set-window-buffer (selected-window) (get-buffer-create "*scratch*"))
      (funcall callback
               (nrepl-dict "summary" (nrepl-dict "ns" 1 "var" 1 "test" 1 "pass" 0 "fail" 1 "error" 0)
                           "results" (nrepl-dict "foo-test" (nrepl-dict "a" (list failure)))))
      (expect (spy-calls-args-for 'cider-popup-buffer 1)
              :to-equal (list cider-test-report-buffer t))))

  (it "starts a new streamed report when the first was killed mid-run"
    (let ((cider-test-stream-results t)
          (summary (nrepl-dict "test" 1 "fail" 1 "error" 0)))
      (cider-test-execute "foo-test")
      (funcall callback
               (nrepl-dict "test-event"
                           (nrepl-dict "type" "end-var" "ns" "foo-test" "var" "a"
                                       "results" (list (cider-test-tests--failure "foo-test" "a"))
                                       "summary" summary)))
      (kill-buffer cider-test-report-buffer)
      (funcall callback
               (nrepl-dict "test-event"
                           (nrepl-dict "type" "end-var" "ns" "foo-test" "var" "b"
                                       "results" (list (cider-test-tests--failure "foo-test" "b"))
                                       "summary" summary)))
      (with-current-buffer cider-test-report-buffer
        (expect (buffer-string) :to-match "Fail in b"))))

  (it "notes in the streamed report when the run ends without a report"
    (let ((cider-test-stream-results t))
      (cider-test-execute "foo-test")
      (funcall callback
               (nrepl-dict "test-event"
                           (nrepl-dict "type" "end-var" "ns" "foo-test" "var" "a"
                                       "results" (list (cider-test-tests--failure "foo-test" "a"))
                                       "summary" (nrepl-dict "test" 1 "fail" 1 "error" 0))))
      (funcall callback (nrepl-dict "status" '("done" "interrupted")))
      (with-current-buffer cider-test-report-buffer
        (expect (buffer-string) :to-match "ended before its report arrived"))))

  (it "announces a namespace only once in a single-namespace run"
    (let ((cider-test-stream-results t))
      (spy-on 'cider-test-echo-running)
      (cider-test-execute "foo-test")
      (funcall callback (nrepl-dict "test-event"
                                    (nrepl-dict "type" "begin-ns" "ns" "foo-test")))
      (expect 'cider-test-echo-running :to-have-been-called-times 1)))

  (it "announces each namespace of a multi-namespace run"
    (let ((cider-test-stream-results t))
      (spy-on 'cider-test-echo-running)
      (cider-test-execute :loaded)
      (funcall callback (nrepl-dict "test-event"
                                    (nrepl-dict "type" "begin-ns" "ns" "foo-test")))
      (expect 'cider-test-echo-running :to-have-been-called-times 2))))
