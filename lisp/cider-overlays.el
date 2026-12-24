;;; cider-overlays.el --- Managing CIDER overlays  -*- lexical-binding: t; -*-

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

;;; Commentary:

;; Use `cider--make-overlay' to place a generic overlay at point.  Or use
;; `cider--make-result-overlay' to place an interactive eval result overlay at
;; the end of a specified line.

;;; Code:

(require 'cider-common)
(require 'subr-x)
(require 'cl-lib)


;;; Customization
(defface cider-result-overlay-face
  '((((class color) (background light))
     :background "grey90" :box (:line-width -1 :color "yellow"))
    (((class color) (background dark))
     :background "grey10" :box (:line-width -1 :color "black")))
  "Face used to display evaluation results at the end of line.
When `cider-eval-result-font-lock' is `clojure', this face is applied with
lower priority than the syntax highlighting."
  :group 'cider
  :package-version '(cider . "0.9.1"))

(defface cider-error-overlay-face
  '((((class color) (background light))
     :background "orange red"
     :extend t)
    (((class color) (background dark))
     :background "firebrick"
     :extend t))
  "Like `cider-result-overlay-face', but for evaluation errors."
  :group 'cider
  :package-version '(cider . "0.25.0"))

(define-obsolete-variable-alias 'cider-result-use-clojure-font-lock 'cider-eval-result-font-lock "2.0.0")
(define-obsolete-variable-alias 'cider-overlays-use-font-lock 'cider-eval-result-font-lock "2.0.0")
(define-obsolete-variable-alias 'cider-use-overlays 'cider-eval-result-display "2.0.0")
(define-obsolete-variable-alias 'cider-result-overlay-position 'cider-eval-result-position "2.0.0")

(defcustom cider-eval-result-font-lock 'clojure
  "How to highlight interactive evaluation results.
If `clojure' (the default), the result is font-locked as Clojure code, both in
the echo area and in the result overlay (where the syntax highlighting shows
beneath `cider-result-overlay-face').
If nil, the result is not syntax-highlighted: the overlay is shown using
`cider-result-overlay-face' and the echo-area result is shown as plain text.

This replaces the older `cider-result-use-clojure-font-lock' and
`cider-overlays-use-font-lock' options, which together covered the same ground."
  :group 'cider
  :type '(choice (const :tag "Highlight as Clojure" clojure)
                 (const :tag "Use the result overlay face" nil))
  :package-version '(cider . "2.0.0"))

(defcustom cider-eval-result-display 'both
  "Where to display interactive evaluation results.
If `overlay', show the result in an overlay (positioned per
`cider-eval-result-position').
If `echo', show it in the echo area.
If `both' (the default), show it in both places.
If `errors-only', use an overlay only for error results and the echo area for
everything else.
If `none', show the result nowhere, which suits someone who reads results
elsewhere, in the inspector, say.  An error still goes to the echo area.

For backward compatibility the legacy values t (overlay) and nil (echo) are
still accepted.

Only applies to evaluation commands.  To configure the debugger overlays,
see `cider-debug-use-overlays'."
  :type '(choice (const :tag "Overlay" overlay)
                 (const :tag "Echo area" echo)
                 (const :tag "Both" both)
                 (const :tag "Overlay for errors only" errors-only)
                 (const :tag "Nowhere" none))
  :group 'cider
  :package-version '(cider . "2.1.0"))

(defcustom cider-eval-result-position 'at-eol
  "Where to place result overlays for inline evaluation and the debugger.
If `at-eol', place at the end of the line.
If `at-point', place at the end of the evaluated sexp."
  :group 'cider
  :type '(choice (const :tag "End of line" at-eol)
                 (const :tag "End of sexp" at-point))
  :package-version '(cider . "2.0.0"))

(defcustom cider-eval-result-prefix "=> "
  "The prefix displayed before an interactive evaluation result.
Used both in the echo area and in result overlays."
  :type 'string
  :group 'cider
  :package-version '(cider . "0.5.0"))

(defcustom cider-eval-result-duration 'command
  "Duration, in seconds, of CIDER's eval-result overlays.
If nil, overlays last indefinitely.
If the symbol `command', they're erased after the next command.
If the symbol `change', they last until the next change to the buffer.
Also see `cider-eval-result-display'."
  :type '(choice (number :tag "Duration in seconds")
                 (const :tag "Until next command" command)
                 (const :tag "Until next buffer change" change)
                 (const :tag "Last indefinitely" nil))
  :group 'cider
  :package-version '(cider . "0.10.0"))

(defun cider--eval-result-display ()
  "Return `cider-eval-result-display', normalizing the legacy t/nil values."
  (pcase cider-eval-result-display
    ('t 'overlay)
    ('nil 'echo)
    (value value)))


;;; Overlay logic
(defun cider--delete-overlay (ov &rest _)
  "Safely delete overlay OV.
Never throws errors, and can be used in an overlay's modification-hooks."
  (ignore-errors (delete-overlay ov)))

(defun cider--make-overlay (l r type &rest props)
  "Place an overlay between L and R and return it.
TYPE is a symbol put on the overlay's category property.  It is used to
easily remove all overlays from a region with:
    (remove-overlays start end \\='category TYPE)
PROPS is a plist of properties and values to add to the overlay."
  (let ((o (make-overlay l (or r l) (current-buffer))))
    (overlay-put o 'category type)
    (overlay-put o 'cider-temporary t)
    (while props (overlay-put o (pop props) (pop props)))
    (push #'cider--delete-overlay (overlay-get o 'modification-hooks))
    o))

(defun cider--remove-result-overlay (&rest _)
  "Remove result overlay from current buffer.
This function also removes itself from `post-command-hook' and
`after-change-functions'."
  (let ((hook (pcase cider-eval-result-duration
                (`command 'post-command-hook)
                (`change 'after-change-functions))))
    (remove-hook hook #'cider--remove-result-overlay 'local))
  (remove-overlays nil nil 'category 'result))

(defun cider--remove-result-overlay-after-command ()
  "Add `cider--remove-result-overlay' locally to `post-command-hook'.
This function also removes itself from `post-command-hook'."
  (remove-hook 'post-command-hook #'cider--remove-result-overlay-after-command 'local)
  (add-hook 'post-command-hook #'cider--remove-result-overlay nil 'local))

(defface cider-flash-face
  '((t (:inherit highlight)))
  "Face for the brief flash over the region CIDER just evaluated.
See `cider-flash-evaluated-region'."
  ;; Emacs 28 refuses to infer the group
  :group 'cider
  :package-version '(cider . "2.1.0"))

(defface cider-fringe-good-face
  '((((class color) (background light)) :foreground "lightgreen")
    (((class color) (background dark)) :foreground "darkgreen"))
  "Face used on the fringe indicator for successful evaluation."
  :group 'cider)

(defface cider-fringe-stale-face
  '((((class color) (background light)) :foreground "orange3")
    (((class color) (background dark)) :foreground "orange"))
  "Face used on the fringe indicator for a form edited since it was evaluated."
  :group 'cider
  :package-version '(cider . "2.0.0"))

(defconst cider--fringe-overlay-good
  (propertize " " 'display '(left-fringe empty-line cider-fringe-good-face))
  "The before-string property that adds a green indicator on the fringe.")

(defconst cider--fringe-overlay-stale
  (propertize " " 'display '(left-fringe empty-line cider-fringe-stale-face))
  "The before-string property that adds a stale indicator on the fringe.")

(defface cider-fringe-bad-face
  '((((class color) (background light)) :foreground "red3")
    (((class color) (background dark)) :foreground "red1"))
  "Face used on the fringe indicator for a failing test."
  :group 'cider
  :package-version '(cider . "2.0.0"))

(defconst cider--fringe-overlay-bad
  (propertize " " 'display '(left-fringe empty-line cider-fringe-bad-face))
  "The before-string property that adds a red indicator on the fringe.")

(define-obsolete-variable-alias 'cider-use-fringe-indicators 'cider-fringe-indicators "2.0.0")

(defcustom cider-fringe-indicators t
  "Whether to display indicators on the left fringe.
The value selects which kinds of indicators are shown:
  t      - all kinds (the default);
  nil    - none;
  a list - only the listed kinds, e.g. (eval) or (eval test).

Recognized kinds:
  `eval' - a marker on each evaluated top-level form;
  `test' - a green/red marker on each `deftest' after a test run."
  :safe (lambda (x) (or (booleanp x)
                        (and (listp x) (seq-every-p #'symbolp x))))
  :group 'cider
  :type '(choice (const :tag "All kinds" t)
                 (const :tag "None" nil)
                 (set :tag "Selected kinds"
                      (const :tag "Evaluated forms" eval)
                      (const :tag "Test results" test)))
  :package-version '(cider . "2.0.0"))

(defun cider--use-fringe-indicators-p (kind)
  "Return non-nil when fringe indicators are enabled for KIND.
KIND is `eval' or `test'.  See `cider-fringe-indicators'."
  (cond ((null cider-fringe-indicators) nil)
        ((listp cider-fringe-indicators)
         (memq kind cider-fringe-indicators))
        (t t)))

(defcustom cider-mark-stale-after-edit t
  "Whether editing an evaluated form marks its fringe indicator stale.
When non-nil, editing a top-level form that carries an evaluation fringe
indicator recolors it (`cider-fringe-stale-face') to show the form is out of
sync with the REPL, instead of removing the indicator outright.  Re-evaluating
the form restores the in-sync indicator."
  :safe #'booleanp
  :group 'cider
  :type 'boolean
  :package-version '(cider . "2.0.0"))

(defun cider--fringe-overlay-mark-stale (ov after-p _beg _end &optional _len)
  "Recolor fringe indicator overlay OV to the stale face once its form is edited.
Installed on OV's `modification-hooks': it acts only after the change (when
AFTER-P is non-nil), then stops reacting, since the form stays stale until it
is re-evaluated."
  (when after-p
    (overlay-put ov 'before-string cider--fringe-overlay-stale)
    (overlay-put ov 'modification-hooks nil)))

(defun cider--make-fringe-overlay (&optional end)
  "Place an eval indicator at the fringe before a sexp.
END is the position where the sexp ends, and defaults to point."
  (when (cider--use-fringe-indicators-p 'eval)
    (with-current-buffer (if (markerp end)
                             (marker-buffer end)
                           (current-buffer))
      (save-excursion
        (if end
            (goto-char end)
          (setq end (point)))
        (clojure-forward-logical-sexp -1)
        ;; Drop any prior indicator on this form (e.g. a stale one) so a
        ;; re-evaluation replaces it with a fresh in-sync indicator.
        (remove-overlays (point) end 'category 'cider-fringe-indicator)
        ;; Create the green-circle overlay.
        (let ((ov (cider--make-overlay (point) end 'cider-fringe-indicator
                                       'before-string cider--fringe-overlay-good)))
          (when cider-mark-stale-after-edit
            ;; `cider--make-overlay' installs a delete-on-edit hook; swap just
            ;; that one out for mark-stale, leaving any other hooks intact.
            (overlay-put ov 'modification-hooks
                         (cons #'cider--fringe-overlay-mark-stale
                               (remq #'cider--delete-overlay
                                     (overlay-get ov 'modification-hooks)))))
          ov)))))

(cl-defun cider--make-result-overlay (value &rest props &key where duration (type 'result)
                                            (format (concat " " cider-eval-result-prefix "%s "))
                                            (prepend-face 'cider-result-overlay-face)
                                            &allow-other-keys)
  "Place an overlay displaying VALUE at the position determined by WHERE.
VALUE is used as the overlay's after-string property, meaning it is
displayed at the end of the overlay.
Return nil if the overlay was not placed or if it might not be visible, and
return the overlay otherwise.

This function takes some optional keyword arguments:

  If WHERE is a number or a marker, apply the overlay as determined by
  `cider-eval-result-position'.  If it is a cons cell, the car and cdr
  determine the start and end of the overlay.
  DURATION takes the same possible values as the
  `cider-eval-result-duration' variable.
  TYPE is passed to `cider--make-overlay' (defaults to `result').
  FORMAT is a string passed to `format'.  It should have
  exactly one %s construct (for VALUE).

All arguments beyond these (PROPS) are properties to be used on the
overlay."
  (declare (indent 1))
  (while (keywordp (car props))
    (setq props (cdr (cdr props))))
  ;; If the marker points to a dead buffer, don't do anything.
  (let ((buffer (cond
                 ((markerp where) (marker-buffer where))
                 ((markerp (car-safe where)) (marker-buffer (car where)))
                 (t (current-buffer)))))
    (with-current-buffer buffer
      (save-excursion
        (when (number-or-marker-p where)
          (goto-char where))
        ;; Make sure the overlay is actually at the end of the sexp.
        (skip-chars-backward "\r\n[:blank:]")
        (let* ((beg (if (consp where)
                        (car where)
                      (save-excursion
                        (clojure-backward-logical-sexp 1)
                        (point))))
               (end (if (consp where)
                        (cdr where)
                      (pcase cider-eval-result-position
                        ('at-eol (line-end-position))
                        ('at-point (point)))))
               ;; Specify `default' face, otherwise unformatted text will
               ;; inherit the face of the following text.
               (display-string (format (propertize format 'face 'default) value))
               ;; Maximum value width at which we truncate it.
               (truncation-threshold (* 3 (window-width)))
               (o nil))
          ;; Huge results get truncated to the threshold below anyway; cut
          ;; them down early so the face and width bookkeeping doesn't have
          ;; to walk the full text.
          (when (> (length display-string) (* 2 truncation-threshold))
            (setq display-string
                  (substring display-string 0 (* 2 truncation-threshold))))
          ;; Remove any overlay at the position we're creating a new one, if it
          ;; exists.
          (remove-overlays beg end 'category type)
          (funcall (if cider-eval-result-font-lock
                       #'font-lock-prepend-text-property
                     #'put-text-property)
                   0 (length display-string)
                   'face prepend-face
                   display-string)
          ;; If the display spans multiple lines or is very long, display it at
          ;; the beginning of the next line.
          (when (or (string-match "\n." display-string)
                    ;; string-width can be very slow on large results, so check
                    ;; with a cheaper predicate first. Conservatively limit to
                    ;; truncation threshold.
                    (> (length display-string) truncation-threshold)
                    (> (string-width display-string)
                       (- (window-width) (current-column))))
            (setq display-string (concat " \n" display-string)))
          (when (or (> (length display-string) truncation-threshold)
                    (> (string-width display-string) truncation-threshold))
            (setq display-string
                  (concat (substring display-string 0 truncation-threshold)
                          (substitute-command-keys
                           "...\nResult truncated. Type `\\[cider-inspect-last-result]' to inspect it."))))
          ;; Put the cursor property only once we're done manipulating the
          ;; string, since we want it to be at the first char.
          (put-text-property 0 1 'cursor 0 display-string)
          ;; Create the result overlay.
          (setq o (apply #'cider--make-overlay
                         beg end type
                         'after-string display-string
                         props))
          (pcase duration
            ((pred numberp) (run-at-time duration nil #'cider--delete-overlay o))
            (`command
             ;; Since the previous overlay was already removed above, we should
             ;; remove the hook to remove all overlays after this function
             ;; ends. Otherwise, we would inadvertently remove the newly created
             ;; overlay too.
             (remove-hook 'post-command-hook 'cider--remove-result-overlay 'local)
             ;; If inside a command-loop, tell `cider--remove-result-overlay'
             ;; to only remove after the *next* command.
             (if this-command
                 (add-hook 'post-command-hook
                           #'cider--remove-result-overlay-after-command
                           nil 'local)
               (cider--remove-result-overlay-after-command)))
            (`change
             (add-hook 'after-change-functions
                       #'cider--remove-result-overlay
                       nil 'local)))
          (when-let* ((win (get-buffer-window buffer)))
            ;; Left edge is visible.
            (when (and (<= (window-start win) (point) (window-end win))
                       ;; Right edge is visible. This is a little conservative
                       ;; if the overlay contains line breaks.
                       (or (< (+ (current-column) (string-width display-string))
                              (window-width win))
                           (not truncate-lines)))
              o)))))))


;;; Displaying eval result
(defun cider--display-interactive-eval-result (value value-type &optional point overlay-face)
  "Display the result VALUE of an interactive eval operation.
VALUE is syntax-highlighted and displayed in the echo area.
VALUE-TYPE is one of: `value', `error'.
OVERLAY-FACE is the face applied to the overlay, which defaults to
`cider-result-overlay-face' if nil.
If POINT is non-nil and `cider-eval-result-display' calls for an overlay, the
result is also displayed in an overlay at the end of the line containing POINT.
Note that, while POINT can be a number, it's preferable to be a marker, as
that will better handle some corner cases where the original buffer is not
focused."
  (cl-assert (symbolp value-type)) ;; We assert because for avoiding confusion with the optional args.
  (unless (and (eq (cider--eval-result-display) 'none)
               (not (eq value-type 'error)))
    (let* ((value (string-trim-right value))
           (font-value (if cider-eval-result-font-lock
                           (cider-font-lock-as-clojure value)
                         value))
           (display-mode (cider--eval-result-display))
           (used-overlay (when (and point
                                    (if (equal 'error value-type)
                                        (memq display-mode '(overlay both errors-only))
                                      (memq display-mode '(overlay both))))
                           (cider--make-result-overlay font-value
                             :where point
                             :duration cider-eval-result-duration
                             :prepend-face (or overlay-face 'cider-result-overlay-face))))
           (msg (format "%s%s" cider-eval-result-prefix font-value))
           (max-msg-length (* (floor (* (frame-height) max-mini-window-height))
                              (frame-width)))
           (msg (if (> (string-width msg) max-msg-length)
                    (format "%s..." (substring msg 0 (- max-msg-length 3)))
                  msg)))
      (message
       "%s"
       (propertize msg
                   ;; The following hides the message from the echo-area, but
                   ;; displays it in the Messages buffer. We only hide the message
                   ;; if the user wants to AND if the overlay succeeded.
                   'invisible (and used-overlay
                                   (not (eq display-mode 'both))))))))


;;; Fragile buttons
(defface cider-fragile-button-face
  '((((type graphic))
     :box (:line-width 3 :style released-button)
     :inherit font-lock-warning-face)
    (t :inverse-video t))
  "Face for buttons that vanish when clicked."
  :package-version '(cider . "0.12.0")
  :group 'cider)

(define-button-type 'cider-fragile
  'action #'cider--overlay-destroy
  'follow-link t
  'face nil
  'modification-hooks '(cider--overlay-destroy)
  'help-echo "RET: delete this.")

(defun cider--overlay-destroy (ov &rest r)
  "Delete overlay OV and its underlying text.
If any other arguments are given (collected in R), only actually do anything
if the first one is non-nil.  This is so it works in `modification-hooks'."
  (unless (and r (not (car r)))
    (let ((inhibit-modification-hooks t)
          (beg (copy-marker (overlay-start ov)))
          (end (copy-marker (overlay-end ov))))
      (delete-overlay ov)
      (delete-region beg end)
      (goto-char beg)
      (when (= (char-after) (char-before) ?\n)
        (delete-char 1)))))

(provide 'cider-overlays)
;;; cider-overlays.el ends here
