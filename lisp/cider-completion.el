;;; cider-completion.el --- Smart REPL-powered code completion -*- lexical-binding: t -*-

;; Copyright © 2013-2026 Bozhidar Batsov, Artur Malabarba and CIDER contributors
;;
;; Author: Bozhidar Batsov <bozhidar@batsov.dev>
;;         Artur Malabarba <bruce.connor.am@gmail.com>

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Smart REPL-powered code completion, exposed through `completion-at-point'
;; so it works with the built-in UI, `corfu' and `company' alike.

;;; Code:

(require 'subr-x)
(require 'thingatpt)

(require 'cider-client)
(require 'cider-common)
(require 'cider-completion-context)
(require 'cider-doc)
(require 'cider-docstring)
(require 'cider-eldoc)
(require 'nrepl-dict)
(require 'seq)

(defcustom cider-annotate-completion-candidates t
  "When true, annotate completion candidates with some extra information."
  :type 'boolean
  :group 'cider
  :package-version '(cider . "0.8.0"))

(defcustom cider-annotate-completion-function
  #'cider-default-annotate-completion-function
  "Controls how the annotations for completion candidates are formatted.
Must be a function that takes two arguments: the abbreviation of the
candidate type according to `cider-completion-annotations-alist' and the
candidate's namespace."
  :type 'function
  :group 'cider
  :package-version '(cider . "0.9.0"))

(defcustom cider-completion-annotations-alist
  '(("class" "c")
    ("field" "fi")
    ("function" "f")
    ("import" "i")
    ("keyword" "k")
    ("local" "l")
    ("macro" "m")
    ("method" "me")
    ("namespace" "n")
    ("protocol" "p")
    ("protocol-function" "pf")
    ("record" "r")
    ("resource" "rs")
    ("special-form" "s")
    ("static-field" "sf")
    ("static-method" "sm")
    ("type" "t")
    ("var" "v"))
  "Controls the abbreviations used when annotating completion candidates.

Must be a list of elements with the form (TYPE . ABBREVIATION), where TYPE
is a possible value of the candidate's type returned from the completion
backend, and ABBREVIATION is a short form of that type."
  :type '(alist :key-type string :value-type (group string))
  :group 'cider
  :package-version '(cider . "0.9.0"))

(defconst cider-completion-kind-alist
  '(("class" class)
    ("field" field)
    ("function" function)
    ("import" class)
    ("keyword" keyword)
    ("local" variable)
    ("macro" macro)
    ("method" method)
    ("namespace" module)
    ("protocol" enum)
    ("protocol-function" enum-member)
    ("record" struct)
    ("resource" file)
    ("special-form" keyword)
    ("static-field" field)
    ("static-method" interface)
    ("type" parameter)
    ("var" variable))
  "Kind mapping for the `:company-kind' capf property.
Both company and corfu (via `kind-icon') use it to pick a candidate's icon.")

(defcustom cider-completion-annotations-include-ns 'unqualified
  "Controls passing of namespaces to `cider-annotate-completion-function'.

When set to `always', the candidate's namespace will always be passed if it
is available.  When set to `unqualified', the namespace will only be passed
if the candidate is not namespace-qualified."
  :type '(choice (const always)
                 (const unqualified)
                 (const :tag "never" nil))
  :group 'cider
  :package-version '(cider . "0.9.0"))

(defun cider-completion--parse-candidate-map (candidate-map)
  "Get \"candidate\" from CANDIDATE-MAP.
Put the rest of what the server said about the candidate on it as text
properties: `type' and `ns', plus `arglists' and `deprecated' when present."
  (let ((candidate (nrepl-dict-get candidate-map "candidate")))
    (dolist (key '("type" "ns" "arglists" "deprecated"))
      (when-let* ((value (nrepl-dict-get candidate-map key)))
        (put-text-property 0 1 (intern key) value candidate)))
    candidate))

(defun cider-complete (prefix)
  "Complete PREFIX with context at point.
Completion relies on nREPL middleware.  First
we check if cider-nrepl's complete op is available
and afterward we fallback on nREPL's built-in
completion functionality."
  (cond
   ;; if we don't have a connection, end early
   ((not (cider-connected-p)) nil)
   ;; next we try if cider-nrepl's completion is available
   ((cider-nrepl-op-supported-p "cider/complete")
    (let* ((context (cider-completion-get-context))
           (candidates (cider-sync-request:complete prefix context)))
      (mapcar #'cider-completion--parse-candidate-map candidates)))
   ;; then we fallback to nREPL's built-in op (available in nREPL 0.8+)
   ((cider-nrepl-op-supported-p "completions")
    (mapcar #'cider-completion--parse-candidate-map (cider-sync-request:completion prefix)))
   (t nil)))

(defun cider-completion--get-candidate-type (symbol)
  "Get candidate type for SYMBOL."
  (let ((type (get-text-property 0 'type symbol)))
    (or (cadr (assoc type cider-completion-annotations-alist))
        type)))

(defun cider-completion--get-candidate-ns (symbol)
  "Get candidate ns for SYMBOL."
  (when (or (eq 'always cider-completion-annotations-include-ns)
            (and (eq 'unqualified cider-completion-annotations-include-ns)
                 (not (cider-namespace-qualified-p symbol))))
    (get-text-property 0 'ns symbol)))

(defun cider-default-annotate-completion-function (type ns)
  "Return an annotation string built from TYPE and NS."
  (concat (when ns (format " (%s)" ns))
          (when type (format " <%s>" type))))

(defun cider-company-symbol-kind (symbol)
  "Get SYMBOL kind for company-mode."
  (let ((type (get-text-property 0 'type symbol)))
    (or (cadr (assoc type cider-completion-kind-alist))
        type)))

(defun cider-annotate-symbol (symbol)
  "Return a string suitable for annotating SYMBOL.
If SYMBOL has a text property `type` whose value is recognised, its
abbreviation according to `cider-completion-annotations-alist' will be
used.  If `type` is present but not recognised, its value will be used
unaltered.  If SYMBOL has a text property `ns`, then its value will be used
according to `cider-completion-annotations-include-ns'.  The formatting is
performed by `cider-annotate-completion-function'."
  (when cider-annotate-completion-candidates
    (let* ((type (cider-completion--get-candidate-type symbol))
           (ns (cider-completion--get-candidate-ns symbol)))
      (funcall cider-annotate-completion-function type ns))))

(defun cider-affixate-symbol (candidates)
  "Affixate CANDIDATES for display, aligning their annotations into a column.
Return a list of (CANDIDATE PREFIX SUFFIX) triples, where SUFFIX carries the
same type/namespace information as `cider-annotate-symbol', left-padded so the
annotations line up across candidates.  This is the richer successor to
`annotation-function' (Emacs 28+); completion UIs that support it (the
built-in `*Completions*', Corfu, Vertico, ...) render aligned annotations,
while `company' keeps using the `annotation-function' we provide alongside."
  (let ((width (seq-reduce (lambda (acc cand) (max acc (length cand))) candidates 0)))
    (mapcar
     (lambda (cand)
       (let ((annotation (cider-annotate-symbol cand)))
         (list cand ""
               (if (and annotation (not (string-empty-p annotation)))
                   (concat (make-string (max 1 (- (1+ width) (length cand))) ?\s)
                           (propertize (string-trim-left annotation)
                                       'face 'completions-annotations))
                 ""))))
     candidates)))

(defun cider--completion-table (candidates-fn &optional metadata-extra)
  "Return a programmed-completion table over CANDIDATES-FN.
CANDIDATES-FN is called with the current completion string and returns the
candidate list, each candidate carrying `type'/`ns' text properties; it owns
its own caching.  METADATA-EXTRA is spliced into the `metadata' response - use
it for `completing-read' tables, which (unlike a capf, whose plist carries
them) must announce their `annotation-function'/`affixation-function' through
metadata.  See Info node `(elisp) Programmed Completion'."
  (lambda (string pred action)
    (cond
     ((eq action 'metadata)
      `(metadata
        (category . cider) ;; our completion category, keyed on by `completion-category-overrides'
        (display-sort-function . identity) ;; keep the backend's ranking
        ,@metadata-extra))
     ((eq (car-safe action) 'boundaries) nil)
     (t (complete-with-action action (funcall candidates-fn string) string pred)))))

(defun cider-completion--in-resource-call-p ()
  "Return non-nil if point is in a string passed to a `resource' call.
That is the one place inside a string the server completes: it offers the
resources of the project there."
  (save-excursion
    (when-let* ((string-start (ppss-comment-or-string-start (syntax-ppss))))
      (goto-char string-start)
      (ignore-errors
        (backward-up-list)
        (when (eq (char-after) ?\()
          (forward-char)
          (when-let* ((head (thing-at-point 'symbol t)))
            (string-match-p "\\(?:\\`\\|/\\)resource\\'" head)))))))

(defun cider-complete-at-point ()
  "Complete the symbol at point.
Inside a string only the argument of a `resource' call is completed, with
the resources of the project.  A resource name can hold any character, so
there all of the string is the thing to complete."
  (let* ((in-string (cider-completion--string-bounds))
         (bounds (or in-string
                     (bounds-of-thing-at-point 'symbol)
                     (cons (point) (point))))
         (bounds-string (buffer-substring (car bounds) (cdr bounds))))
    (when (and (cider-connected-p)
               (not (cider-in-comment-p))
               (or (not in-string)
                   (and (cider-nrepl-op-supported-p "cider/complete")
                        (cider-completion--in-resource-call-p))))
      (let* (last-bounds-string
             last-result
             (complete
              (lambda (_string)
                ;; We do NOT use the string the completion table is called with:
                ;; under some completion styles it can be an empty string, which is
                ;; unreliable.  The bounds of the symbol at point are dependable.
                ;;
                ;; Caching just within the function is sufficient. Keeping it local
                ;; ensures that it will not extend across different CIDER sessions.
                (unless (string= bounds-string last-bounds-string)
                  (setq last-bounds-string bounds-string)
                  (setq last-result
                        (if in-string
                            ;; The other sources don't know the prefix sits
                            ;; in a string and would offer vars for it.
                            (seq-filter (lambda (candidate)
                                          (equal (get-text-property 0 'type candidate)
                                                 "resource"))
                                        (cider-complete bounds-string))
                          (cider-complete bounds-string))))
                last-result)))
        (append
         (list (car bounds) (cdr bounds)
               (cider--completion-table complete)
               :annotation-function #'cider-annotate-symbol
               :affixation-function #'cider-affixate-symbol
               :company-kind #'cider-company-symbol-kind
               :company-doc-buffer #'cider-create-compact-doc-buffer
               :company-location #'cider-company-location
               :company-docsig #'cider-company-docsig
               :company-deprecated #'cider-company-deprecated)
         ;; A string that names no resource is left to whatever else
         ;; completes in strings, such as file names.
         (when in-string '(:exclusive no)))))))

(defun cider-completion-flush-caches ()
  "Force Compliment to refill its caches.
This command should be used if Compliment fails to pick up new classnames
and methods from dependencies that were loaded dynamically after the REPL
has started."
  (interactive)
  (cider-sync-request:complete-flush-caches))

(defcustom cider-completion-symbol-prompt-min-length 2
  "Minimum input length before a symbol prompt queries the runtime.
Completing an empty prompt would ask the runtime for every symbol, so
`cider-completing-read-symbol' only starts querying once you've typed at
least this many characters."
  :type 'integer
  :group 'cider
  :package-version '(cider . "2.1.0"))

(defun cider--symbol-completion-table ()
  "Return a `completing-read' collection backed by the `complete' op.
Candidates for the current input are fetched from the runtime lazily (so
nothing is dumped up front), cached per input, and carry `type'/`ns' text
properties so `cider-annotate-symbol' can annotate them.  Querying only
starts once the input reaches `cider-completion-symbol-prompt-min-length'
characters, which keeps an empty prompt from asking for every symbol."
  (let ((cache-key 'none) cache-val)
    (cider--completion-table
     (lambda (string)
       (unless (equal string cache-key)
         (setq cache-key string
               cache-val (when (>= (length string)
                                   cider-completion-symbol-prompt-min-length)
                           (cider-complete string))))
       cache-val)
     ;; `completing-read' has no capf plist, so the annotation/affixation
     ;; functions must ride along in the metadata.
     `((annotation-function . ,#'cider-annotate-symbol)
       (affixation-function . ,#'cider-affixate-symbol)))))

(defun cider-company-location (var)
  "Open VAR's definition in a buffer.
Returns the cons of the buffer itself and the location of VAR's definition
in the buffer."
  (when-let* ((info (cider-var-info var nil cider-info-location-keys))
              (file (nrepl-dict-get info "file"))
              (line (nrepl-dict-get info "line"))
              (buffer (cider-find-file file)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (forward-line (1- line))
        (cons buffer (point))))))

(defconst cider-completion--special-form-macros '("fn" "let" "letfn" "loop")
  "The macros of clojure.core that are documented as special forms.
Their arglists say less than the forms eldoc has for them.")

(defun cider-completion--format-docsig (ns name macro arglists)
  "Format the signature of NAME from NS with ARGLISTS, a string.
MACRO is non-nil if NAME is a macro."
  (format "%s: %s"
          (cider-eldoc-format-thing ns name name (if macro 'macro 'fn))
          arglists))

(defun cider-company-deprecated (thing)
  "Return non-nil if completion candidate THING is deprecated."
  (get-text-property 0 'deprecated thing))

(defun cider-company-docsig (thing)
  "Return signature for THING.
The arglists that came with the completion candidates are used when THING
has them.  Otherwise the signature takes a request: cider-nrepl's eldoc,
or nREPL's own lookup when that is all the server has."
  (let ((ns (get-text-property 0 'ns thing))
        (name (substring-no-properties
               (if (string-match "\\`.+?/\\(.+\\)\\'" thing)
                   (match-string 1 thing)
                 thing))))
    (cider-company--docsig thing ns name)))

(defun cider-company--docsig (thing ns name)
  "Return the signature for the candidate THING, which is NAME from NS."
  (cond
   ((and (get-text-property 0 'arglists thing)
         (not (and (equal ns "clojure.core")
                   (member name cider-completion--special-form-macros))))
    (cider-completion--format-docsig
     ns name
     (equal (get-text-property 0 'type thing) "macro")
     (format "(%s)" (string-join (get-text-property 0 'arglists thing) " "))))
   ((or (cider-eldoc--use-info-view-p)
        (cider-nrepl-op-supported-p "cider/eldoc"))
    (when-let* ((eldoc-info (cider-eldoc-info thing)))
      (let* ((ns (cider-plist-get eldoc-info "ns"))
             (symbol (cider-plist-get eldoc-info "symbol"))
             (arglists (cider-plist-get eldoc-info "arglists")))
        (format "%s: %s"
                (cider-eldoc-format-thing ns symbol thing
                                          (cider-eldoc-thing-type eldoc-info))
                (cider-eldoc-format-arglist arglists 0
                                            (cider-plist-get eldoc-info "argtypes"))))))
   ;; Only the op will do here: an evaluation standing in for it can't be
   ;; given up on when there's input, and this runs for every candidate.
   ((cider-nrepl-op-supported-p "lookup")
    (when-let* ((info (cider-sync-request:lookup thing nil 'abort-on-input))
                (arglists (nrepl-dict-get info "arglists-str")))
      (unless (string-empty-p arglists)
        (cider-completion--format-docsig (nrepl-dict-get info "ns")
                                         (nrepl-dict-get info "name")
                                         (nrepl-dict-get info "macro")
                                         arglists))))))

;; Fuzzy completion for company-mode

(defun cider-company-unfiltered-candidates (string &rest _)
  "Return CIDER completion candidates for STRING as is, unfiltered."
  (cider-complete string))

;; defines a completion style named `cider' (which ideally would have been named `cider-fuzzy').
;; note that there's already a completion category named `cider' (grep for `(metadata (category . cider))` in this file),
;; which can be confusing given the identical name.
;; The `cider' completion style should be removed because the `flex' style is essentially equivalent.
;; (To be fair, `flex' was introduced in Emacs 27, 3 years in after our commit 04e428b
;;  which introduced `cider-company-enable-fuzzy-completion')
(add-to-list 'completion-styles-alist
             '(cider
               ;; Use `ignore' in place of "try-competion function".
               ignore
               cider-company-unfiltered-candidates
               "CIDER backend-driven completion style."))

(defun cider-company-enable-fuzzy-completion ()
  "Enable `cider' completion style for CIDER in all buffers.

DEPRECATED: please use `cider-enable-cider-completion-style' instead."
  (interactive)
  (cider-enable-cider-completion-style))

(defvar cider-completion--style-configured nil
  "Non-nil once the user called `cider-enable-cider-completion-style'.
From then on the styles of the `cider' completion category are left alone.")

(defun cider-enable-cider-completion-style (&optional arg)
  "Enable or disable `cider' completion style for CIDER in all buffers.

This style supports non-prefix completion candidates returned by the
completion backend.  Only affects the `cider' completion category.  If ARG
is `1' or nil, enables the custom completion style; if `-1', disables it."
  (interactive)
  (setq cider-completion--style-configured t)
  (if (eq arg -1)
      (setq completion-category-overrides
            (assq-delete-all 'cider completion-category-overrides))
    (let* ((cider (assq 'cider completion-category-overrides))
           (found-styles (assq 'styles cider))
           (new-styles (if found-styles
                           (cons 'styles (cons 'cider (remq 'cider (cdr found-styles))))
                         '(styles cider basic)))
           (new-cider (if cider
                          (cons 'cider
                                (cons new-styles
                                      (seq-remove (lambda (x) (equal 'styles (car x)))
                                                  (cdr cider))))
                        (list 'cider new-styles)))
           (new-overrides (cons new-cider
                                (seq-remove (lambda (x) (equal 'cider (car x)))
                                            completion-category-overrides))))
      (setq completion-category-overrides new-overrides))))

(make-obsolete 'cider-company-enable-fuzzy-completion 'cider-enable-cider-completion-style "1.17.0")

(defun cider-completion--enable-default-style ()
  "Enable the `cider' completion style, unless that's been settled already.
It is once the user turned the style on or off, or the `cider' completion
category has styles in `completion-category-overrides', so that neither
gets undone by the next buffer `cider-mode' is enabled in."
  (unless (or cider-completion--style-configured
              (assq 'styles (cdr (assq 'cider completion-category-overrides))))
    ;; not the user's doing, so it doesn't settle anything
    (let ((cider-completion--style-configured nil))
      (cider-enable-cider-completion-style 1))))

(defun cider-enable-flex-completion ()
  "Enable `flex' (fuzzy) completion for CIDER in all buffers.

Only affects the `cider' completion category."
  (interactive)
  (let ((found-styles (when-let* ((cider (assq 'cider completion-category-overrides)))
                        (assq 'styles cider)))
        (found-cycle (when-let* ((cider (assq 'cider completion-category-overrides)))
                       (assq 'cycle cider))))
    (setq completion-category-overrides (seq-remove (lambda (x)
                                                      (equal 'cider (car x)))
                                                    completion-category-overrides))
    (unless found-styles
      (setq found-styles '(styles basic)))
    (unless (member 'flex found-styles)
      ;; This expression makes sure that 'flex style has a priority over other
      ;; styles, see https://github.com/clojure-emacs/cider/pull/3696.
      (setq found-styles (apply #'list 'styles 'flex (cdr found-styles))))
    (add-to-list 'completion-category-overrides (apply #'list 'cider found-styles (when found-cycle
                                                                                    (list found-cycle))))))

(provide 'cider-completion)
;;; cider-completion.el ends here
