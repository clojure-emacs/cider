;;; cider-overlays-tests.el                       -*- lexical-binding: t; -*-

;; Copyright © 2015-2026 Bozhidar Batsov, Artur Malabarba and CIDER contributors

;; Author: Artur Malabarba <bruce.connor.am@gmail.com>

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Code:
(require 'buttercup)
(require 'cl-lib)

(require 'cider-overlays)

;; Please, for each `describe', ensure there's an `it' block, so that its execution is visible in CI.

(defmacro cider--overlay-temp-buffer (&rest body)
  "Run `body' in a temp buffer with some text. Also set `this-command' to
true by default, as some parts of `cider--make-result-overlay rely on it
being set that way"
  (declare (indent 0)
           (debug (&rest form)))
  `(with-temp-buffer
     ;; Will block some tests if this is not set
     (setq comment-start ";;")
     (insert "(+ 1 2)")
     (save-excursion
       (insert "\n(+ 3 4)")
       (insert "\n(+ 5 6)")
       (insert "\n(+ 7 8)")
       (insert "\n(+ 9 0)"))
     (let ((this-command t))
       ,@body)))

(defmacro cider--with-overlay (overlay-args &rest body)
  "Use temp buffer created by `cider--overlay-temp-buffer', and create an overlay"
  (declare (indent 1)
           (debug (sexp sexp &rest form)))
  `(cider--overlay-temp-buffer
     (let ((this-command t))
       (cider--make-result-overlay ,@overlay-args)
       ,@body)))

;; The overlays that go away after a while are deleted from a timer.  The
;; specs keep those timers to themselves and fire them by hand, since waiting
;; for the clock failed whenever the machine was slow for a moment.
(defvar cider-overlay--timers nil
  "What the code under test scheduled, as (SECS FUNCTION . ARGS) entries.")

(defun cider-overlay--pass-time (secs)
  "Call what was scheduled for the next SECS seconds."
  (let (due)
    (setq cider-overlay--timers
          (delq nil
                (mapcar (lambda (timer)
                          (if (<= (car timer) secs)
                              (progn (push timer due) nil)
                            (cons (- (car timer) secs) (cdr timer))))
                        cider-overlay--timers)))
    (dolist (timer (sort due (lambda (x y) (< (car x) (car y)))))
      (apply (cadr timer) (cddr timer)))))

(describe "cider--make-result-overlay"
  :var (overlay-count this-command)

  (before-all
    (fset 'overlay-count (lambda ()
                           (save-excursion
                             (goto-char (point-min))
                             (let ((the-count 0))
                               (while (not (eobp))
                                 (setq the-count (+ the-count
                                                    (length (overlays-at (point)))))
                                 (forward-line 1))
                               the-count))))
    (fset 'end-of-next-line (lambda ()
                              (forward-line)
                              (end-of-line))))

  (before-each
    (setq cider-overlay--timers nil)
    (spy-on 'run-at-time :and-call-fake
            (lambda (secs _repeat function &rest args)
              (push (cons secs (cons function args)) cider-overlay--timers)
              nil)))

  (it "can create overlays"
    (cider--overlay-temp-buffer
      ;; When there are no overlays, there are no overlays
      (expect (not (overlays-at (point-min))) :to-be-truthy))

    (cider--with-overlay ("ok")
      ;; When there are overlays, there are overlays.
      (expect (overlays-at (point-min)) :to-be-truthy)))

  (describe "for all types of overlays"
    (it "creating multiple in the same spot will result in the old one being deleted"
      (cider--overlay-temp-buffer
        (dotimes (i 2)
          (dolist (type '(4 command change))
            (dotimes (i 3)
              (cider--make-result-overlay "ok" :duration type)
              (expect (overlay-count) :to-equal 1)))))))

  (describe "when overlay duration is `command`"
    (it "will stay stay for one command"
      (cider--with-overlay ("ok" :duration 'command)
        ;; post-command-hook runs right after overlay is created, so this isn't
        ;; simulating the next command
        (run-hooks 'post-command-hook)
        (expect (overlay-count) :to-equal 1)))

    (it "erases overlays after the next command is executed"
      (cider--with-overlay ("ok" :duration 'command)
        ;; Running post-command-hook twice indicates that not only was the
        ;; overlay created, but that another command was run after that.
        (dotimes (i 2)
          (expect (overlay-count) :to-equal 1)
          (run-hooks 'post-command-hook))
        (expect (overlay-count) :to-equal 0))

      (cider--overlay-temp-buffer
        ;; Instead of the previous test, we can also set this-command to nil,
        ;; indicating to cider--make-result-overlay that the overlay was created
        ;; non-interactively, and thus should be deleted after one
        ;; post-command-hook.
        (setq this-command nil)
        (cider--make-result-overlay "ok" :duration 'command)
        (run-hooks 'post-command-hook)
        (expect (overlay-count) :to-equal 0)))

    (it "will not erase overlays if they're created consecutively"
      (cider--overlay-temp-buffer
        (dotimes (i 2)
          (cider--make-result-overlay "ok" :duration 'command)
          (run-hooks 'post-command-hook)
          (expect (overlay-count) :to-equal 1)))))

  (describe "when overlay duration is given in secs"
    (it "erases overlays after that duration"
      (cider--with-overlay ("ok" :duration 1.5)
        (cider-overlay--pass-time 1)
        (expect (overlay-count) :to-equal 1)
        (cider-overlay--pass-time 1)
        (expect (overlay-count) :to-equal 0)))

    (it "overlays will be erased independently of each other"
      (cider--overlay-temp-buffer
        (cider--make-result-overlay "ok" :duration 1.5)
        (end-of-next-line)
        (cider--make-result-overlay "ok" :duration 0.5)
        (expect (overlay-count) :to-equal 2)
        (cider-overlay--pass-time 1)
        (expect (overlay-count) :to-equal 1)
        (cider-overlay--pass-time 1)
        (expect (overlay-count) :to-equal 0)))

    (it "overlays don't respond to commands being run or insertions"
      (cider--overlay-temp-buffer
        (cider--make-result-overlay "ok" :duration 1)
        (run-hooks 'post-command-hook)
        (run-hooks 'post-command-hook)
        (insert "Hello")
        (expect (overlay-count) :to-equal 1)))

    (it "duration overlays are currently the only overlays that can be deleted independently from the other types"
      (cider--overlay-temp-buffer
        ;; Create overlays
        (dolist (type '(0.5 1.5 command change))
          (cider--make-result-overlay "ok" :duration type)
          (end-of-next-line))
        (expect (overlay-count) :to-equal 4)
        ;; With nothing but time passing, one overlay should be removed
        ;; just because of that.
        (cider-overlay--pass-time 1)
        (expect (overlay-count) :to-equal 3)
        (cider-overlay--pass-time 1)
        (expect (overlay-count) :to-equal 2))))

  (describe "when overlay duration is `change'"
    (it "will not erase from running commands"
      (cider--with-overlay ("ok" :duration 'change)
        (dotimes (i 3)
          (run-hooks 'post-command-hook)
          (expect (overlay-count) :to-equal 1))))

    (it "will change after making modifications to the buffer"
      (cider--with-overlay ("ok" :duration 'change)
        (insert "Hello")
        (expect (overlay-count) :to-equal 0)))

    (it "multiple overlays can be created before they are all destroyed"
      (cider--overlay-temp-buffer
        (cider--make-result-overlay "ok" :duration 'change)
        (expect (overlay-count) :to-be 1)

        (end-of-next-line)
        (run-hooks 'post-command-hook)
        (run-hooks 'post-command-hook)
        (cider--make-result-overlay "ok" :duration 'change)
        (expect (overlay-count) :to-be 2)

        (insert "Hello")
        (expect (overlay-count) :to-be 0)))))

(describe "cider--use-fringe-indicators-p"
  (it "treats t as all kinds enabled"
    (let ((cider-fringe-indicators t))
      (expect (cider--use-fringe-indicators-p 'eval) :to-be-truthy)
      (expect (cider--use-fringe-indicators-p 'test) :to-be-truthy)))
  (it "treats nil as nothing enabled"
    (let ((cider-fringe-indicators nil))
      (expect (cider--use-fringe-indicators-p 'eval) :not :to-be-truthy)
      (expect (cider--use-fringe-indicators-p 'test) :not :to-be-truthy)))
  (it "treats a list as only the listed kinds"
    (let ((cider-fringe-indicators '(eval)))
      (expect (cider--use-fringe-indicators-p 'eval) :to-be-truthy)
      (expect (cider--use-fringe-indicators-p 'test) :not :to-be-truthy))
    (let ((cider-fringe-indicators '(eval test)))
      (expect (cider--use-fringe-indicators-p 'eval) :to-be-truthy)
      (expect (cider--use-fringe-indicators-p 'test) :to-be-truthy))))

(describe "cider--eval-result-display"
  (it "passes the canonical values through unchanged"
    (dolist (mode '(overlay echo both errors-only none))
      (let ((cider-eval-result-display mode))
        (expect (cider--eval-result-display) :to-be mode))))
  (it "maps the legacy t/nil values to overlay/echo"
    (let ((cider-eval-result-display t))
      (expect (cider--eval-result-display) :to-be 'overlay))
    (let ((cider-eval-result-display nil))
      (expect (cider--eval-result-display) :to-be 'echo))))

(describe "cider--display-interactive-eval-result"
  (describe "when results are to be shown nowhere"
    (before-each
      (spy-on 'message)
      (spy-on 'cider--make-result-overlay))

    (it "shows a value neither in an overlay nor in the echo area"
      (with-temp-buffer
        (let ((cider-eval-result-display 'none))
          (cider--display-interactive-eval-result "42" 'value (point))
          (expect 'message :not :to-have-been-called)
          (expect 'cider--make-result-overlay :not :to-have-been-called))))

    (it "still reports an error in the echo area"
      (with-temp-buffer
        (let ((cider-eval-result-display 'none))
          (cider--display-interactive-eval-result "boom" 'error (point))
          (expect 'message :to-have-been-called)
          (expect 'cider--make-result-overlay :not :to-have-been-called))))))

(describe "renamed eval-result options (back-compat aliases)"
  (it "routes the obsolete display/font-lock/fringe vars to their replacements"
    (let ((cider-eval-result-display 'both))
      (with-no-warnings (setq cider-use-overlays 'errors-only))
      (expect cider-eval-result-display :to-be 'errors-only))
    (let ((cider-eval-result-font-lock 'clojure))
      (with-no-warnings (setq cider-result-use-clojure-font-lock nil))
      (expect cider-eval-result-font-lock :to-be nil))
    (let ((cider-fringe-indicators t))
      (with-no-warnings (setq cider-use-fringe-indicators '(eval)))
      (expect cider-fringe-indicators :to-equal '(eval)))))

(describe "cider--make-fringe-overlay"
  (it "doesn't place an eval indicator when eval indicators are disabled"
    (let ((cider-fringe-indicators '(test)))
      (with-temp-buffer
        (clojure-mode)
        (insert "(def x 1)")
        (cider--make-fringe-overlay (point))
        (expect (overlays-in (point-min) (point-max)) :to-be nil))))

  (it "flips the indicator to stale when the evaluated form is edited"
    (let ((cider-fringe-indicators t)
          (cider-mark-stale-after-edit t))
      (with-temp-buffer
        (clojure-mode)
        (insert "(def x 1)")
        (cider--make-fringe-overlay (point))
        (let ((ov (car (overlays-in (point-min) (point-max)))))
          (expect (overlay-get ov 'before-string) :to-equal cider--fringe-overlay-good)
          (goto-char (1- (point-max)))
          (insert "0")                  ; edit inside the form
          (expect (overlay-get ov 'before-string) :to-equal cider--fringe-overlay-stale)
          (expect (overlay-buffer ov) :not :to-be nil)))))   ; kept, not deleted

  (it "keeps the old delete-on-edit behavior when `cider-mark-stale-after-edit' is nil"
    (let ((cider-fringe-indicators t)
          (cider-mark-stale-after-edit nil))
      (with-temp-buffer
        (clojure-mode)
        (insert "(def x 1)")
        (cider--make-fringe-overlay (point))
        (let ((ov (car (overlays-in (point-min) (point-max)))))
          (goto-char (1- (point-max)))
          (insert "0")
          (expect (overlay-buffer ov) :to-be nil)))))       ; deleted

  (it "replaces a prior (stale) indicator when the form is re-evaluated"
    (let ((cider-fringe-indicators t)
          (cider-mark-stale-after-edit t))
      (with-temp-buffer
        (clojure-mode)
        (insert "(def x 1)")
        (cider--make-fringe-overlay (point))
        (goto-char (1- (point-max)))
        (insert "0")                    ; now stale
        (goto-char (point-max))
        (cider--make-fringe-overlay (point))   ; re-eval
        (let ((ovs (overlays-in (point-min) (point-max))))
          (expect (length ovs) :to-equal 1)
          (expect (overlay-get (car ovs) 'before-string)
                  :to-equal cider--fringe-overlay-good))))))

(describe "cider--delete-overlay"
  :var (overlay-position)
  (it "deletes overlays"
    (cider--with-overlay ("ok")
      (mapc #'cider--delete-overlay (overlays-at (point-min)))
      (setq overlay-position (mapcar #'overlay-start (overlays-at (point-min))))
      (expect overlay-position :to-be nil))))

;;; cider-overlays-tests.el ends here
