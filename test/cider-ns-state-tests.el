;;; cider-ns-state-tests.el  -*- lexical-binding: t; -*-

;; Copyright © 2026 Bozhidar Batsov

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

;; Tests for the namespace load-state tracking.

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'clojure-mode)
(require 'nrepl-dict)
(require 'cider-ns-state)

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(describe "cider-ns-load-state"
  ;; stub the connection check so the logic runs offline
  (before-each (spy-on 'cider-connected-p :and-return-value t))

  (it "is nil when the load state hasn't been determined"
    (with-temp-buffer
      (clojure-mode)
      (insert "(ns foo)")
      (expect (cider-ns-load-state) :to-be nil)))
  (it "is not-loaded when the namespace is absent from the REPL"
    (with-temp-buffer
      (clojure-mode)
      (insert "(ns foo)")
      (setq-local cider-ns-state--loaded 'not-loaded)
      (expect (cider-ns-load-state) :to-equal 'not-loaded)))
  (it "is loaded when loaded and unchanged since"
    (with-temp-buffer
      (clojure-mode)
      (insert "(ns foo)")
      (setq-local cider-ns-state--loaded t
                  cider-ns-state--loaded-tick (buffer-chars-modified-tick))
      (expect (cider-ns-load-state) :to-equal 'loaded)))
  (it "is out-of-sync when the buffer was edited since loading"
    (with-temp-buffer
      (clojure-mode)
      (insert "(ns foo)")
      (setq-local cider-ns-state--loaded t
                  cider-ns-state--loaded-tick (buffer-chars-modified-tick))
      (insert " ;; edit")
      (expect (cider-ns-load-state) :to-equal 'out-of-sync)))
  (it "is nil in non-Clojure buffers"
    (with-temp-buffer
      (fundamental-mode)
      (setq-local cider-ns-state--loaded 'not-loaded)
      (expect (cider-ns-load-state) :to-be nil))))

(describe "cider-ns-state--lighter"
  (before-each (spy-on 'cider-connected-p :and-return-value t))

  (it "marks not-loaded and stale, and is empty when loaded/unknown"
    (with-temp-buffer
      (clojure-mode)
      (insert "(ns foo)")
      (expect (cider-ns-state--lighter) :to-equal "")            ; unknown
      (setq-local cider-ns-state--loaded 'not-loaded)
      (expect (string-trim (cider-ns-state--lighter)) :to-equal "not-loaded")
      (setq-local cider-ns-state--loaded t
                  cider-ns-state--loaded-tick (buffer-chars-modified-tick))
      (expect (cider-ns-state--lighter) :to-equal "")            ; loaded
      (insert " x")
      (expect (string-trim (cider-ns-state--lighter)) :to-equal "stale")))
  (it "is empty when `mode-line' isn't in `cider-ns-load-state-display'"
    (let ((cider-ns-load-state-display '(fringe)))
      (with-temp-buffer
        (clojure-mode)
        (setq-local cider-ns-state--loaded 'not-loaded)
        (expect (cider-ns-state--lighter) :to-equal "")))))

(describe "cider-ns-state--refresh"
  (before-each (spy-on 'cider-connected-p :and-return-value t))

  ;; Run BODY with a stub REPL whose `cider-repl-ns-cache' is CACHE.
  (cl-macrolet ((with-repl-cache (cache &rest body)
                  `(let ((repl (generate-new-buffer " *ns-state-repl*")))
                     (unwind-protect
                         (progn
                           (with-current-buffer repl (setq-local cider-repl-ns-cache ,cache))
                           (spy-on 'cider-current-repl :and-return-value repl)
                           ,@body)
                       (kill-buffer repl)))))

    (it "marks loaded when the ns is in the track-state cache"
      (with-repl-cache (nrepl-dict "foo" (nrepl-dict))
        (with-temp-buffer
          (clojure-mode)
          (insert "(ns foo)")
          (cider-ns-state--refresh)
          (expect cider-ns-state--loaded :to-be t))))

    (it "marks not-loaded when the ns is absent from a populated cache"
      (with-repl-cache (nrepl-dict "other" (nrepl-dict))
        (with-temp-buffer
          (clojure-mode)
          (insert "(ns foo)")
          (cider-ns-state--refresh)
          (expect cider-ns-state--loaded :to-equal 'not-loaded))))

    (it "leaves the state unknown when track-state hasn't reported yet"
      ;; An empty cache means \"not reported\", not \"nothing loaded\".
      (with-repl-cache nil
        (with-temp-buffer
          (clojure-mode)
          (insert "(ns foo)")
          (cider-ns-state--refresh)
          (expect cider-ns-state--loaded :to-be nil))))))

(defmacro cider-ns-state-tests--with-buffers (specs &rest body)
  "Run BODY with a file-visiting Clojure buffer for each of SPECS.
A spec is (VAR NS STATE): VAR is bound to the buffer of the namespace NS,
which is in the load STATE, `out-of-sync', `loaded' or `not-loaded'."
  (declare (indent 1))
  `(let ,(mapcar (lambda (spec)
                   `(,(car spec) (generate-new-buffer ,(nth 1 spec))))
                 specs)
     (unwind-protect
         (progn
           ,@(mapcar
              (lambda (spec)
                `(with-current-buffer ,(car spec)
                   (clojure-mode)
                   (insert "(ns " ,(nth 1 spec) ")")
                   (setq buffer-file-name (concat "/tmp/" ,(nth 1 spec) ".clj"))
                   (pcase ,(nth 2 spec)
                     ('not-loaded (setq-local cider-ns-state--loaded 'not-loaded))
                     ('loaded (setq-local cider-ns-state--loaded t
                                          cider-ns-state--loaded-tick (buffer-chars-modified-tick)))
                     ('out-of-sync (setq-local cider-ns-state--loaded t
                                               cider-ns-state--loaded-tick (1- (buffer-chars-modified-tick)))))))
              specs)
           ,@body)
       ,@(mapcar (lambda (spec)
                   `(with-current-buffer ,(car spec)
                      (set-buffer-modified-p nil)
                      (kill-buffer)))
                 specs))))

(describe "cider-ns-state-stale-buffers"
  (before-each
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-repls :and-return-value '(repl))
    (spy-on 'cider-current-repl :and-return-value 'repl))

  (it "lists the buffers edited since they were loaded, and no others"
    (cider-ns-state-tests--with-buffers ((stale "demo.stale" 'out-of-sync)
                                         (fresh "demo.fresh" 'loaded)
                                         (unloaded "demo.unloaded" 'not-loaded))
      (expect (cider-ns-state-stale-buffers) :to-equal (list stale))))

  (it "puts the buffers of test namespaces last"
    (cider-ns-state-tests--with-buffers ((a-test "demo.core-test" 'out-of-sync)
                                         (core "demo.core" 'out-of-sync)
                                         (b-test "demo.util-test" 'out-of-sync)
                                         (util "demo.util" 'out-of-sync))
      (let ((stale (cider-ns-state-stale-buffers)))
        (expect (seq-sort-by #'buffer-name #'string< (seq-take stale 2))
                :to-equal (list core util))
        (expect (seq-sort-by #'buffer-name #'string< (seq-drop stale 2))
                :to-equal (list a-test b-test)))))

  (it "leaves out the buffers of another session"
    (cider-ns-state-tests--with-buffers ((stale "demo.stale" 'out-of-sync))
      (spy-on 'cider-current-repl :and-return-value 'another-repl)
      (expect (cider-ns-state-stale-buffers) :to-be nil)))

  (it "is nil without a connection"
    (cider-ns-state-tests--with-buffers ((stale "demo.stale" 'out-of-sync))
      (spy-on 'cider-repls :and-return-value nil)
      (expect (cider-ns-state-stale-buffers) :to-be nil))))

(describe "cider-ns-state-load-stale-buffers"
  :var (loaded)
  (before-each
    (setq loaded nil)
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-repls :and-return-value '(repl))
    (spy-on 'cider-current-repl :and-return-value 'repl)
    (spy-on 'cider-ns-state--load-buffer
            :and-call-fake (lambda (buffer) (push buffer loaded) t))
    (spy-on 'y-or-n-p :and-return-value t))

  (it "loads nothing when the option is off"
    (cider-ns-state-tests--with-buffers ((stale "demo.stale" 'out-of-sync))
      (let ((cider-load-stale-buffers nil))
        (cider-ns-state-load-stale-buffers 'test)
        (expect loaded :to-be nil))))

  (it "loads the stale buffers without asking when the option is t"
    (cider-ns-state-tests--with-buffers ((stale "demo.stale" 'out-of-sync)
                                         (fresh "demo.fresh" 'loaded))
      (let ((cider-load-stale-buffers t))
        (cider-ns-state-load-stale-buffers 'test)
        (expect loaded :to-equal (list stale))
        (expect 'y-or-n-p :not :to-have-been-called))))

  (it "asks first when the option is `prompt', and takes no for an answer"
    (cider-ns-state-tests--with-buffers ((stale "demo.stale" 'out-of-sync))
      (let ((cider-load-stale-buffers 'prompt))
        (cider-ns-state-load-stale-buffers 'run)
        (expect 'y-or-n-p :to-have-been-called)
        (expect loaded :to-equal (list stale))
        (setq loaded nil)
        (spy-on 'y-or-n-p :and-return-value nil)
        (cider-ns-state-load-stale-buffers 'run)
        (expect loaded :to-be nil))))

  (it "loads only for the families of commands a list names"
    (cider-ns-state-tests--with-buffers ((stale "demo.stale" 'out-of-sync))
      (let ((cider-load-stale-buffers '(test)))
        (cider-ns-state-load-stale-buffers 'run)
        (expect loaded :to-be nil)
        (cider-ns-state-load-stale-buffers 'test)
        (expect loaded :to-equal (list stale))
        (expect 'y-or-n-p :not :to-have-been-called))))

  (it "doesn't ask when nothing is stale"
    (cider-ns-state-tests--with-buffers ((fresh "demo.fresh" 'loaded))
      (let ((cider-load-stale-buffers 'prompt))
        (cider-ns-state-load-stale-buffers 'test)
        (expect 'y-or-n-p :not :to-have-been-called))))

  (it "stops the command when a buffer fails to load"
    (cider-ns-state-tests--with-buffers ((core "demo.core" 'out-of-sync)
                                         (core-test "demo.core-test" 'out-of-sync))
      (spy-on 'cider-ns-state--load-buffer
              :and-call-fake (lambda (buffer)
                               (push buffer loaded)
                               (user-error "Loading failed")))
      (let ((cider-load-stale-buffers t))
        (expect (cider-ns-state-load-stale-buffers 'test) :to-throw 'user-error)
        ;; and it doesn't go on to the next one
        (expect loaded :to-equal (list core))))))

(describe "cider-ns-state--load-buffer"
  :var (callback)
  (before-each
    (spy-on 'cider-map-repls :and-return-value '(repl))
    (spy-on 'cider-load-file-handler
            :and-call-fake (lambda (_buffer done-handler)
                             (lambda (response)
                               (when (member "done" (nrepl-dict-get response "status"))
                                 (funcall done-handler nil))))))

  (it "waits for the load to finish"
    (let (finished)
      (spy-on 'cider-load-buffer
              :and-call-fake (lambda (_buffer cb)
                               (run-at-time 0.02 nil
                                            (lambda ()
                                              (setq finished t)
                                              (funcall cb (nrepl-dict "status" '("done")))))))
      (with-temp-buffer
        (expect (cider-ns-state--load-buffer (current-buffer)) :not :to-throw)
        (expect finished :to-be-truthy))))

  (it "fails when the load ends in an error"
    (spy-on 'cider-load-buffer
            :and-call-fake (lambda (_buffer cb)
                             (funcall cb (nrepl-dict "status" '("eval-error")))
                             (funcall cb (nrepl-dict "status" '("done")))))
    (with-temp-buffer
      (expect (cider-ns-state--load-buffer (current-buffer)) :to-throw 'user-error)))

  (it "fails when the buffer is as stale after the load as before it"
    (spy-on 'cider-load-buffer
            :and-call-fake (lambda (_buffer cb)
                             (funcall cb (nrepl-dict "status" '("done" "error")))))
    (spy-on 'cider-ns-load-state :and-return-value 'out-of-sync)
    (with-temp-buffer
      (expect (cider-ns-state--load-buffer (current-buffer)) :to-throw 'user-error)))

  (it "names the buffer when it can't be loaded at all"
    (spy-on 'cider-load-buffer
            :and-call-fake (lambda (&rest _) (user-error "Unmatched bracket or quote")))
    (with-temp-buffer
      (rename-buffer "core.clj" t)
      (let ((err (should-error (cider-ns-state--load-buffer (current-buffer))
                               :type 'user-error)))
        (expect (error-message-string err) :to-match "core\\.clj")
        (expect (error-message-string err) :to-match "Unmatched bracket"))))

  (it "fails when there's no REPL to load the buffer in"
    (spy-on 'cider-map-repls :and-return-value nil)
    (spy-on 'cider-load-buffer)
    (with-temp-buffer
      (expect (cider-ns-state--load-buffer (current-buffer)) :to-throw 'user-error)
      (expect 'cider-load-buffer :not :to-have-been-called)))

  (it "gives up on a load that never finishes"
    (spy-on 'cider-load-buffer)
    (let ((cider-ns-state--load-timeout 0.05))
      (with-temp-buffer
        (expect (cider-ns-state--load-buffer (current-buffer)) :to-throw 'user-error)))))

(describe "cider-ns-state setup/teardown"
  (it "adds a buffer-local focus hook and tears it down with the cached state"
    (with-temp-buffer
      (clojure-mode)
      (cider-ns-state-setup)
      (expect (memq #'cider-ns-state--refresh-on-focus
                    window-selection-change-functions)
              :to-be-truthy)
      (setq-local cider-ns-state--loaded t)
      (cider-ns-state-teardown)
      (expect (memq #'cider-ns-state--refresh-on-focus
                    window-selection-change-functions)
              :to-be nil)
      (expect (local-variable-p 'cider-ns-state--loaded) :to-be nil))))

(provide 'cider-ns-state-tests)

;;; cider-ns-state-tests.el ends here
