;;; cider-find-tests.el  -*- lexical-binding: t; -*-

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
(require 'cider-find)
(require 'cider-test-utils "test/utils/cider-test-utils")

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider--find-dwim-thing-at-point"
  (it "captures Clojure symbols ending in ! or ? (#2876)"
    (with-clojure-buffer "(teardown!|)"
      (expect (cider--find-dwim-thing-at-point) :to-equal "teardown!"))
    (with-clojure-buffer "(empty?| coll)"
      (expect (cider--find-dwim-thing-at-point) :to-equal "empty?")))

  (it "uses the filename inside a string, for resource paths"
    (with-clojure-buffer "(io/resource \"foo/bar.e|dn\")"
      (expect (cider--find-dwim-thing-at-point) :to-equal "foo/bar.edn"))))

(describe "cider-find-ns"
  (it "raises a user error if cider is not connected"
    (spy-on 'cider-connected-p :and-return-value nil)
    (expect (cider-find-ns) :to-throw 'user-error))
  (it "raises a user error if the op is not supported"
    (spy-on 'cider-nrepl-op-supported-p :and-return-value nil)
    (expect (cider-find-ns) :to-throw 'user-error)))

(describe "cider--find-ns"
  (it "jumps to the file of the namespace"
    (spy-on 'cider-sync-request:ns-path :and-return-value "file:/src/demo/core.clj")
    (spy-on 'cider-find-file :and-return-value 'buffer)
    (spy-on 'cider-jump-to)
    (cider--find-ns "demo.core")
    (expect 'cider-jump-to :to-have-been-called-with 'buffer nil nil))

  (it "says the namespace can't be found when its file can't be opened"
    (spy-on 'cider-sync-request:ns-path :and-return-value "clojure/string.cljs")
    (spy-on 'cider-find-file :and-return-value nil)
    (spy-on 'cider-jump-to)
    (expect (cider--find-ns "clojure.string") :to-throw 'user-error)
    (expect 'cider-jump-to :not :to-have-been-called)))

(describe "cider-find-keyword"
  ;; Regression test: a single `C-u' must NOT open another window; only `-'
  ;; or a double prefix should, matching the sibling find commands and the
  ;; docstring.  Previously the raw prefix arg was passed straight to
  ;; `cider-jump-to', so any prefix opened another window.
  (it "dispatches to another window only for `-' or a double prefix"
    (spy-on 'cider-ensure-session :and-return-value t)
    (spy-on 'cider-read-from-minibuffer :and-return-value "::foo")
    (spy-on 'cider-symbol-at-point :and-return-value "::foo")
    (spy-on 'cider--find-keyword-loc :and-return-value
            (nrepl-dict "dest" (current-buffer) "dest-point" 1))
    (spy-on 'cider-jump-to)
    (cider-find-keyword '(4))           ; single C-u -> same window
    (expect (nth 2 (spy-context-args (spy-calls-most-recent 'cider-jump-to))) :to-be nil)
    (spy-calls-reset 'cider-jump-to)
    (cider-find-keyword '(16))          ; double C-u -> other window
    (expect (nth 2 (spy-context-args (spy-calls-most-recent 'cider-jump-to))) :to-be-truthy)
    (spy-calls-reset 'cider-jump-to)
    (cider-find-keyword '-)             ; negative -> other window
    (expect (nth 2 (spy-context-args (spy-calls-most-recent 'cider-jump-to))) :to-be-truthy))

  ;; Regression test: with the default config and no keyword at point, `kw' is
  ;; nil and used to reach `string-match', crashing with a raw type error.
  (it "signals a user-error when there is no keyword at point"
    (spy-on 'cider-ensure-session :and-return-value t)
    (spy-on 'cider-symbol-at-point :and-return-value nil)
    (let ((cider-prompt-for-symbol nil))
      (expect (cider-find-keyword nil) :to-throw 'user-error)))

  ;; Regression: a prefix arg must invert `cider-prompt-for-symbol', not be
  ;; OR-ed with it (which made the prompt unconditional when the option was t).
  (it "inverts cider-prompt-for-symbol with a prefix arg"
    (spy-on 'cider-ensure-session :and-return-value t)
    (spy-on 'cider-symbol-at-point :and-return-value ":foo")
    (spy-on 'cider-read-from-minibuffer :and-return-value ":foo")
    (spy-on 'cider--find-keyword-loc :and-return-value
            (nrepl-dict "dest" (current-buffer) "dest-point" 1))
    (spy-on 'cider-jump-to)
    (let ((cider-prompt-for-symbol t))
      (cider-find-keyword '(4))         ; prefix inverts t -> no prompt
      (expect 'cider-read-from-minibuffer :not :to-have-been-called)
      (cider-find-keyword nil)          ; no prefix -> prompt
      (expect 'cider-read-from-minibuffer :to-have-been-called)))

  (it "names no default in the prompt when there is no keyword at point"
    (spy-on 'cider-ensure-session :and-return-value t)
    (spy-on 'cider-symbol-at-point :and-return-value nil)
    (spy-on 'cider-read-from-minibuffer :and-return-value ":foo")
    (spy-on 'cider--find-keyword-loc :and-return-value
            (nrepl-dict "dest" (current-buffer) "dest-point" 1))
    (spy-on 'cider-jump-to)
    (let ((cider-prompt-for-symbol t))
      (cider-find-keyword nil)
      (expect 'cider-read-from-minibuffer :to-have-been-called-with
              "Keyword" nil nil nil 'cider-symbol-history #'ignore))))

(describe "cider--find-dwim-interactive"
  (before-each
    (spy-on 'cider--find-dwim-thing-at-point :and-return-value "some-var")
    (spy-on 'cider-read-from-minibuffer :and-return-value "other-var"))

  (it "offers the thing at point as the default"
    (let ((cider-prompt-for-symbol t)
          (current-prefix-arg nil))
      (expect (cider--find-dwim-interactive "Jump to: ") :to-equal '("other-var"))
      (expect 'cider-read-from-minibuffer :to-have-been-called-with
              "Jump to: " "some-var" nil nil
              'cider-symbol-history #'cider--symbol-suggestions)))

  (it "hands over a name that did not resolve for correcting"
    (let ((cider-prompt-for-symbol t)
          (current-prefix-arg nil)
          (cider--find-dwim-unresolved t))
      (cider--find-dwim-interactive "Jump to: ")
      (expect 'cider-read-from-minibuffer :to-have-been-called-with
              "Jump to: " nil nil "some-var"
              'cider-symbol-history #'cider--symbol-suggestions)))

  (it "does not prompt when told not to"
    (let ((cider-prompt-for-symbol nil)
          (current-prefix-arg nil))
      (expect (cider--find-dwim-interactive "Jump to: ") :to-equal '("some-var"))
      (expect 'cider-read-from-minibuffer :not :to-have-been-called))))

(describe "cider--find-dwim"
  (it "asks again for a name that resolves to nothing, marking it as such"
    (spy-on 'cider-var-info :and-return-value nil)
    (spy-on 'cider-sync-request:resource :and-return-value nil)
    (let* ((seen 'not-called)
           (cider-prompt-for-symbol nil)
           (current-prefix-arg nil)
           (callback (lambda ()
                       (interactive)
                       (setq seen cider--find-dwim-unresolved))))
      (cider--find-dwim "no-such-var" callback)
      (expect seen :to-be t))))

(describe "cider--find-keyword-loc"
  (it "finds the given keyword, discarding false positives"
    (with-clojure-buffer "(ns some.ns)
;; ::foo
\"::foo\"
#_::foo
::foobar
\"
::foo
\"
::foo
more
stuff"
      (let* ((sample-buffer (current-buffer)))
        (spy-on 'cider-ensure-session :and-return-value t)
        (spy-on 'cider-sync-request:ns-path :and-call-fake (lambda (kw-ns _)
                                                             kw-ns))
        (spy-on 'cider-resolve-alias :and-call-fake (lambda (_ns ns-qualifier)
                                                      ns-qualifier))
        (spy-on 'cider-find-file :and-call-fake (lambda (kw-ns)
                                                  (when (equal kw-ns "some.ns")
                                                    sample-buffer)))

        (nrepl-dbind-response (cider--find-keyword-loc "::some.ns/foo") (dest dest-point)
          (expect dest-point :to-equal 63)
          (with-current-buffer dest
            (goto-char dest-point)
            ;; important - ensure that we're looking at ::foo and not ::foobar:
            (expect (cider-symbol-at-point 'look-back) :to-equal "::foo")))

        (nrepl-dbind-response (cider--find-keyword-loc "::foo") (dest dest-point)
          (expect dest-point :to-equal 63)
          (with-current-buffer dest
            (goto-char dest-point)
            ;; important - ensure that we're looking at ::foo and not ::foobar:
            (expect (cider-symbol-at-point 'look-back) :to-equal "::foo")))

        (nrepl-dbind-response (cider--find-keyword-loc ":some.ns/foo") (dest dest-point)
          (expect dest-point :to-equal 63)
          (with-current-buffer dest
            (goto-char dest-point)
            ;; important - ensure that we're looking at ::foo and not ::foobar:
            (expect (cider-symbol-at-point 'look-back) :to-equal "::foo")))

        (nrepl-dbind-response (cider--find-keyword-loc "::some.ns/bar") (dest dest-point)
          (expect dest-point :to-be nil))

        (nrepl-dbind-response (cider--find-keyword-loc ":some.ns/bar") (dest dest-point)
          (expect dest-point :to-be nil))

        (expect (cider--find-keyword-loc ":foo") :to-throw 'user-error)

        (nrepl-dbind-response (cider--find-keyword-loc ":unrelated/foo") (dest dest-point)
          (expect dest-point :to-be nil))

        (nrepl-dbind-response (cider--find-keyword-loc "::unrelated/foo") (dest dest-point)
          (expect dest-point :to-be nil))))))
