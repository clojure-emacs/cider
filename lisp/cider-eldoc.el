;;; cider-eldoc.el --- eldoc support for Clojure -*- lexical-binding: t -*-

;; Copyright © 2012-2026 Tim King, Phil Hagelberg, Bozhidar Batsov
;; Copyright © 2013-2026 Bozhidar Batsov, Artur Malabarba and CIDER contributors
;;
;; Author: Tim King <kingtim@gmail.com>
;;         Phil Hagelberg <technomancy@gmail.com>
;;         Bozhidar Batsov <bozhidar@batsov.dev>
;;         Artur Malabarba <bruce.connor.am@gmail.com>
;;         Hugo Duncan <hugo@hugoduncan.org>
;;         Steve Purcell <steve@sanityinc.com>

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

;; eldoc support for Clojure.

;;; Code:

(require 'cider-client)
(require 'cider-common) ; for cider-symbol-at-point
(require 'cider-completion-context)
(require 'cider-docstring)
(require 'subr-x)
(require 'cider-util)
(require 'nrepl-dict)

(require 'seq)

(require 'eldoc)

(defvar cider-extra-eldoc-commands '("yas-expand")
  "Extra commands to be added to eldoc's safe commands list.")

(defcustom cider-eldoc-max-num-sexps-to-skip 30
  "Max number of sexps to skip while searching the beginning of current sexp."
  :type 'integer
  :group 'cider
  :package-version '(cider . "0.10.1"))

(defvar-local cider-eldoc-last-symbol nil
  "The eldoc information for the last symbol we checked.")
(make-obsolete-variable 'cider-eldoc-last-symbol
                        "eldoc remembers more than the last symbol now." "2.1.0")

(defvar cider-eldoc--cache-tick 0
  "Counts the times the signatures of symbols may have changed.
See `cider-eldoc-clear-cache'.")

(defvar-local cider-eldoc--cache nil
  "What the server said of the symbols eldoc asked it about in this buffer.
A cons of the `cider-eldoc--cache-tick' it goes with and a hash table from
a key (see `cider-eldoc--cache-key') to an eldoc plist, or to the symbol
`none' when the server knows nothing of the symbol.")

(defconst cider-eldoc--cache-size 100
  "The number of symbols `cider-eldoc--cache' holds before it starts over.")

(defun cider-eldoc--cache-key (thing)
  "Return the key to remember the eldoc of THING under, or nil for none.
The same name may stand for something else in another namespace or on
another REPL.  A member that comes without its class, like `.close', isn't
remembered at all: the server tells its class from the code around it."
  (unless (string-prefix-p "." thing)
    (list thing (cider-current-ns) (cider-current-repl))))

(defun cider-eldoc--cached (key)
  "Return what's remembered under KEY: an eldoc plist, `none' or nil."
  (when (and key (eq (car cider-eldoc--cache) cider-eldoc--cache-tick))
    (gethash key (cdr cider-eldoc--cache))))

(defun cider-eldoc--remember (key info)
  "Remember INFO as the eldoc plist that goes under KEY, and return it.
A nil INFO says that the server knows nothing of the symbol, and a nil KEY
that there's nothing to remember."
  (when key
    (unless (and (eq (car cider-eldoc--cache) cider-eldoc--cache-tick)
                 (< (hash-table-count (cdr cider-eldoc--cache)) cider-eldoc--cache-size))
      (setq cider-eldoc--cache (cons cider-eldoc--cache-tick
                                     (make-hash-table :test #'equal))))
    (puthash key (or info 'none) (cdr cider-eldoc--cache)))
  info)

(defun cider-eldoc-clear-cache ()
  "Forget what the server said of the symbols eldoc asked it about.
That's in every buffer, and for when signatures may have changed: after an
evaluation, a file load or a change of the state of the REPL."
  (setq cider-eldoc--cache-tick (1+ cider-eldoc--cache-tick)))

(add-hook 'cider-after-eval-done-hook #'cider-eldoc-clear-cache)
(add-hook 'cider-file-loaded-hook #'cider-eldoc-clear-cache)

(defcustom cider-eldoc-ns-function #'identity
  "A function that returns a ns string to be used by eldoc.
Takes one argument, a namespace name.
For convenience, some functions are already provided for this purpose:
`cider-abbreviate-ns', and `cider-last-ns-segment'."
  :type '(choice (const :tag "Full namespace" identity)
                 (const :tag "Abbreviated namespace" cider-abbreviate-ns)
                 (const :tag "Last name in namespace" cider-last-ns-segment)
                 (function :tag "Custom function"))
  :group 'cider
  :package-version '(cider . "0.13.0"))

(defcustom cider-eldoc-max-class-names-to-display 3
  "The maximum number of classes to display in an eldoc string.
An eldoc string for Java interop forms can have a number of classes prefixed to
it, when the form belongs to more than 1 class.  When, not nil we only display
the names of first `cider-eldoc-max-class-names-to-display' classes and add
a \"& x more\" suffix. Otherwise, all the classes are displayed."
  :type 'integer
  :safe #'integerp
  :group 'cider
  :package-version '(cider . "0.13.0"))

(defcustom cider-eldoc-display-for-symbol-at-point t
  "When non-nil, display eldoc for symbol at point if available.
So in (map inc ...) when the cursor is over inc its eldoc would be
displayed.  When nil, always display eldoc for first symbol of the sexp."
  :type 'boolean
  :safe #'booleanp
  :group 'cider
  :package-version '(cider . "0.13.0"))

(defvar cider-eldoc-display-context-dependent-info nil)
(make-obsolete-variable 'cider-eldoc-display-context-dependent-info
                        "the inputs of Datomic queries are no longer shown as eldoc."
                        "2.1.0")

(defun cider--eldoc-format-class-names (class-names)
  "Return a formatted CLASS-NAMES prefix string.
CLASS-NAMES is a list of classes to which a Java interop form belongs.
Only keep the first `cider-eldoc-max-class-names-to-display' names, and
add a \"& x more\" suffix.  Return nil if the CLASS-NAMES list is empty or
mapping `cider-eldoc-ns-function' on it returns an empty list."
  (when-let* ((eldoc-class-names (seq-remove #'null (mapcar (apply-partially cider-eldoc-ns-function) class-names)))
              (eldoc-class-names-length (length eldoc-class-names)))
    (cond
     ;; truncate class-names list and then format it
     ((and cider-eldoc-max-class-names-to-display
           (> eldoc-class-names-length cider-eldoc-max-class-names-to-display))
      (format "(%s & %s more)"
              (thread-first
                eldoc-class-names
                (seq-take cider-eldoc-max-class-names-to-display)
                (string-join " ")
                (cider-propertize 'ns))
              (- eldoc-class-names-length cider-eldoc-max-class-names-to-display)))

     ;; format the whole list but add surrounding parentheses
     ((> eldoc-class-names-length 1)
      (format "(%s)"
              (thread-first
                eldoc-class-names
                (string-join " ")
                (cider-propertize 'ns))))

     ;; don't add the parentheses
     (t (format "%s" (car eldoc-class-names))))))

(defun cider-eldoc-format-thing (ns symbol thing type)
  "Format the eldoc subject defined by NS, SYMBOL, THING and TYPE.
THING represents the thing at point which triggered eldoc.  Normally NS and
SYMBOL are used (they are derived from THING), but when empty we fallback to
THING (e.g. for Java methods).  TYPE is used to propertize the subject's name."
  (if-let* ((method-name (if (and symbol (not (string= symbol "")))
                             symbol
                           thing))
            (propertized-method-name (cider-propertize method-name type))
            (ns-or-class (if (and ns (stringp ns))
                             (funcall cider-eldoc-ns-function ns)
                           (cider--eldoc-format-class-names ns))))
      (format "%s/%s"
              ;; we set font-lock properties of classes in `cider--eldoc-format-class-names'
              ;; to avoid font locking the parentheses and "& x more"
              ;; so we only propertize ns-or-class if not already done
              (if (get-text-property 1 'face ns-or-class)
                  ;; it is already propertized
                  ns-or-class
                (cider-propertize ns-or-class 'ns))
              propertized-method-name)
    ;; in case ns-or-class is nil
    propertized-method-name))

(defun cider-eldoc-format-sym-doc (var ns docstring)
  "Return the formatted eldoc string for VAR and DOCSTRING.

Consider the value of `eldoc-echo-area-use-multiline-p' while formatting.
If the entire line cannot fit in the echo area, the var name may be
truncated or eliminated entirely from the output to make room for the
description.

Try to truncate the var with various strategies, so that the var and
the docstring can be displayed in the minibuffer without resizing the window.
We start with `cider-abbreviate-ns' and `cider-last-ns-segment'.
Next, if the var is in current namespace, we remove NS from the eldoc string.
Otherwise, only the docstring is returned."
  (let* ((ea-multi eldoc-echo-area-use-multiline-p)
         ;; Subtract 1 from window width since emacs will not write
         ;; any chars to the last column, or in later versions, will
         ;; cause a wraparound and resize of the echo area.
         (ea-width (1- (window-width (minibuffer-window))))
         (strip (- (+ (length var) (length docstring)) ea-width))
         (newline (string-match-p "\n" docstring))
         ;; Truncated var can be ea-var long
         ;; Subtract 2 to account for the : and / added when including
         ;; the namespace prefixed form in eldoc string
         (ea-var (- (- ea-width (length docstring)) 2)))
    (cond
     ((or (eq ea-multi t)
          (and (<= strip 0) (null newline))
          (and ea-multi (or (> (length docstring) ea-width) newline)))
      (format "%s: %s" var docstring))

     ;; Now we have to truncate either the docstring or the var
     (newline (cider-eldoc-format-sym-doc var ns (substring docstring 0 newline)))

     ;; Only return the truncated docstring
     ((> (length docstring) ea-width)
      (substring docstring 0 ea-width))

     ;; Try to truncate the var with cider-abbreviate-ns
     ((<= (length (cider-abbreviate-ns var)) ea-var)
      (format "%s: %s" (cider-abbreviate-ns var) docstring))

     ;; Try to truncate var with cider-last-ns-segment
     ((<= (length (cider-last-ns-segment var)) ea-var)
      (format "%s: %s" (cider-last-ns-segment var) docstring))

     ;; If the var is in current namespace, we try to truncate the var by
     ;; skipping the namespace from the returned eldoc string
     ((and (stringp ns)
           (string-equal ns (cider-current-ns))
           (<= (- (length var) (length ns)) ea-var))
      (format "%s: %s"
              (replace-regexp-in-string (format "%s/" ns) "" var)
              docstring))

     ;; We couldn't fit the var and docstring in the available space,
     ;; so we just display the docstring
     (t docstring))))

(defun cider-eldoc-format-variable (thing eldoc-info)
  "Return the formatted eldoc string for a variable.

THING is the variable name.  ELDOC-INFO is a p-list containing the eldoc
information."
  (let* ((ns (cider-plist-get eldoc-info "ns"))
         (symbol (cider-plist-get eldoc-info "symbol"))
         (docstring (or (cider--render-docstring-first-sentence eldoc-info)
                        (cider--render-docstring eldoc-info)
                        (when-let* ((docstring (cider-plist-get eldoc-info "docstring")))
                          (cider-docstring--trim
                           (cider-docstring--format docstring)))))
         (formatted-var (cider-eldoc-format-thing ns symbol thing 'var)))
    (when docstring
      (cider-eldoc-format-sym-doc formatted-var ns docstring))))

(defun cider-eldoc-format-function (thing pos eldoc-info)
  "Return the formatted eldoc string for a function.
THING is the function name.  POS is the argument-index of the functions
arglists.  ELDOC-INFO is a p-list containing the eldoc information."
  (let ((ns (cider-plist-get eldoc-info "ns"))
        (symbol (cider-plist-get eldoc-info "symbol"))
        (arglists (cider-plist-get eldoc-info "arglists")))
    (format "%s: %s"
            (cider-eldoc-format-thing ns symbol thing 'fn)
            (cider-eldoc-format-arglist arglists pos
                                        (cider-plist-get eldoc-info "argtypes")))))

(defun cider-eldoc-format-special-form (thing pos eldoc-info)
  "Return the formatted eldoc string for a special-form.
THING is the special form's name.  POS is the argument index of the
special-form's arglists.  ELDOC-INFO is a p-list containing the eldoc
information."
  (let* ((ns (cider-plist-get eldoc-info "ns"))
         (special-form-symbol (cider-plist-get eldoc-info "symbol"))
         (arglists (mapcar (lambda (arglist)
                             (if (equal (car arglist) special-form-symbol)
                                 (cdr arglist)
                               arglist))
                           (cider-plist-get eldoc-info "arglists"))))
    (format "%s: %s"
            (cider-eldoc-format-thing ns special-form-symbol thing 'fn)
            (cider-eldoc-format-arglist arglists pos))))

(defun cider-highlight-args (arglist pos &optional types)
  "Format the function ARGLIST for eldoc.
POS is the index of the currently highlighted argument.  TYPES, when given,
holds the type of each argument of ARGLIST, an empty string where it has
none: a type goes before its argument, as a type hint."
  (let* ((rest-pos (cider--find-rest-args-position arglist))
         (i 0))
    (mapconcat
     (lambda (arg)
       (let ((argstr (format "%s" arg))
             (type (pop types)))
         (if (string= arg "&")
             argstr
           (prog1
               (concat
                (when (and type (not (string-empty-p type)))
                  (concat (propertize (concat "^" type) 'face 'font-lock-type-face) " "))
                (if (or (= (1+ i) pos)
                        (and rest-pos
                             (> (1+ i) rest-pos)
                             (> pos rest-pos)))
                    (propertize argstr 'face
                                'eldoc-highlight-function-argument)
                  argstr))
             (setq i (1+ i)))))) arglist " ")))

(defun cider--find-rest-args-position (arglist)
  "Find the position of & in the ARGLIST vector."
  (seq-position arglist "&"))

(defun cider-highlight-arglist (arglist pos &optional types)
  "Format the ARGLIST for eldoc.
POS is the index of the argument to highlight.  TYPES holds the types of the
arguments, see `cider-highlight-args'."
  (concat "[" (cider-highlight-args arglist pos types) "]"))

(defun cider-eldoc-format-arglist (arglist pos &optional argtypes)
  "Format all the ARGLIST for eldoc.
POS is the index of current argument.  ARGTYPES, when given, holds the
types of the arguments of each of the ARGLIST, in the same order."
  (concat "("
          (mapconcat (lambda (args) (cider-highlight-arglist args pos (pop argtypes)))
                     arglist
                     " ")
          ")"))

(defun cider-eldoc-beginning-of-sexp ()
  "Move to the beginning of current sexp.

Return the number of nested sexp the point was over or after.  Return nil
if the maximum number of sexps to skip is exceeded."
  (let ((parse-sexp-ignore-comments t)
        (num-skipped-sexps 0))
    (condition-case _
        (progn
          ;; First account for the case the point is directly over a
          ;; beginning of a nested sexp.
          (condition-case _
              (let ((p (point)))
                (forward-sexp -1)
                (forward-sexp 1)
                (when (< (point) p)
                  (setq num-skipped-sexps 1)))
            (error))
          (while
              (let ((p (point)))
                (clojure-backward-logical-sexp 1)
                (when (< (point) p)
                  (setq num-skipped-sexps
                        (unless (and cider-eldoc-max-num-sexps-to-skip
                                     (>= num-skipped-sexps
                                         cider-eldoc-max-num-sexps-to-skip))
                          ;; Without the above guard,
                          ;; `cider-eldoc-beginning-of-sexp' could traverse the
                          ;; whole buffer when the point is not within a
                          ;; list. This behavior is problematic especially with
                          ;; a buffer containing a large number of
                          ;; non-expressions like a REPL buffer.
                          (1+ num-skipped-sexps)))))))
      (error))
    num-skipped-sexps))

(defun cider-eldoc-thing-type (eldoc-info)
  "Return the type of the ELDOC-INFO being displayed by eldoc.
It can be `fn', `special-form', `macro', `method' or `var'."
  (or (pcase (cider-plist-get eldoc-info "type")
        ("function" 'fn)
        ("special-form" 'special-form)
        ("macro" 'macro)
        ("method" 'method)
        ((or "variable" "namespace" "class" "field" "static-field") 'var)
        ((or "static-method" "constructor") 'method))
      'fn))

(defun cider-eldoc-info-at-point (k)
  "Compute eldoc info at point and call K with the sexp-eldoc plist (or nil).
First go to the beginning of the sexp and check if the eldoc is to be
considered (i.e sexp is a method call) and not a map or vector literal.
Then go back to the point and look up its eldoc."
  (save-excursion
    (if (cider-in-comment-p)
        (funcall k nil)
      (let ((current-point (point)))
        (cider-eldoc-beginning-of-sexp)
        (if (member (or (char-before (point)) 0) '(?\" ?\{ ?\[))
            (funcall k nil)
          (goto-char current-point)
          (let ((thing (cider-symbol-at-point)))
            (cider-eldoc-info-async
             (cider--eldoc-remove-dot thing)
             (lambda (eldoc-info)
               (funcall k (when eldoc-info
                            `("eldoc-info" ,eldoc-info
                              "thing" ,thing
                              "pos" 0)))))))))))

(defun cider-eldoc-info-at-sexp-beginning (k)
  "Compute eldoc info for the first symbol in the sexp; call K with it (or nil)."
  (save-excursion
    (let ((beginning-of-sexp (cider-eldoc-beginning-of-sexp)))
      (if (not beginning-of-sexp)
          (funcall k nil)
        ;; If we are at the beginning of function name, this will be -1
        (let ((argument-index (max 0 (1- beginning-of-sexp))))
          (if (or (memq (or (char-before (point)) 0) '(?\" ?\{ ?\[))
                  (cider-in-comment-p))
              (funcall k nil)
            (let ((thing (cider-symbol-at-point)))
              (cider-eldoc-info-async
               (cider--eldoc-remove-dot thing)
               (lambda (eldoc-info)
                 (funcall k (when eldoc-info
                              `("eldoc-info" ,eldoc-info
                                "thing" ,thing
                                "pos" ,argument-index))))))))))))

(defun cider-eldoc-info-in-current-sexp (k)
  "Compute eldoc information from the sexp and call K with the plist (or nil).
If `cider-eldoc-display-for-symbol-at-point' is non-nil and the symbol at
point has a valid eldoc, use that; otherwise use the first symbol of the sexp."
  (if cider-eldoc-display-for-symbol-at-point
      (cider-eldoc-info-at-point
       (lambda (info)
         (if info
             (funcall k info)
           (cider-eldoc-info-at-sexp-beginning k))))
    (cider-eldoc-info-at-sexp-beginning k)))

(defun cider-eldoc--convert-ns-keywords (thing)
  "Convert THING values that match ns macro keywords to function names."
  (pcase thing
    (":import" "clojure.core/import")
    (":refer-clojure" "clojure.core/refer-clojure")
    (":use" "clojure.core/use")
    (":refer" "clojure.core/refer")
    (_ thing)))

(defun cider-eldoc--lookup-applicable-p (thing)
  "Return non-nil when an eldoc lookup makes sense for THING."
  (and (or (cider-eldoc--use-info-view-p)
           (cider-nrepl-op-supported-p "cider/eldoc")
           (cider-nrepl-op-supported-p "lookup"))
       thing
       ;; ignore blank things
       (not (string-blank-p thing))
       ;; ignore string literals
       (not (string-prefix-p "\"" thing))
       ;; ignore regular expressions
       (not (string-prefix-p "#" thing))
       ;; ignore chars
       (not (string-prefix-p "\\" thing))
       ;; ignore numbers
       (not (string-match-p "^[0-9]" thing))))

(defun cider-eldoc--constructor-info (thing)
  "Return an eldoc plist for THING if it reads as `Classname.', else nil.
It stands for constructors that nothing is known of."
  (when (string-match-p "^[A-Z].+\\.$" thing)
    (list "symbol" thing "type" "function"
          "arglists" '(("args*")))))

(defun cider-eldoc--local-info (thing key)
  "Return a locally-computed eldoc plist for THING, without an nREPL round-trip.
KEY is what THING is remembered under, see `cider-eldoc--cache-key'.
Handles map-access keywords, `Classname.' constructors, and the symbols the
server was asked about already: for one that it knows nothing of, that's the
symbol `none'.  Returns nil when a server lookup is needed."
  (cond
   ;; handle keywords for map access
   ((string-prefix-p ":" thing)
    (list "symbol" thing "type" "function"
          "arglists" '(("map") ("map" "not-found"))))
   ;; handle Classname. by displaying the eldoc for new, unless the server
   ;; knows the constructors of the class
   ((and (not (cider-eldoc--use-info-view-p))
         (cider-eldoc--constructor-info thing)))
   ;; middleware lookups are expensive, and eldoc asks on nearly every
   ;; cursor move, mostly for what it asked about a moment ago
   ((cider-eldoc--cached key))))

(defun cider-eldoc--signature-plist (signature)
  "Return the eldoc plist for SIGNATURE.
That's what `cider/info' says of a symbol with the \"eldoc\" view: its
\"name\", its \"kind\", the \"ns\" or \"class\" it comes from (or the
\"classes\", for a member that more than one of them has), its \"arglists\"
with the \"argtypes\" of a Java member next to them, and its \"doc\"."
  (nrepl-dbind-response signature (name kind ns class classes arglists argtypes doc)
    (let ((owner (or ns class classes)))
      (list "ns" (unless (member kind '("namespace" "class")) owner)
            "symbol" (pcase kind
                       ("method" (concat "." name))
                       ("field" (concat ".-" name))
                       ("constructor" "new")
                       ("class" class)
                       (_ name))
            "arglists" arglists
            "argtypes" argtypes
            "docstring" doc
            "doc-fragments" (nrepl-dict-get signature "doc-fragments")
            "doc-first-sentence-fragments" (nrepl-dict-get signature
                                                           "doc-first-sentence-fragments")
            "doc-block-tags-fragments" (nrepl-dict-get signature
                                                       "doc-block-tags-fragments")
            "type" kind))))

(defun cider-eldoc--legacy-signature (response)
  "Return RESPONSE, an answer of the \"cider/eldoc\" op, as a signature.
That's the op of a cider-nrepl older than 0.66.  It has a var under \"ns\"
and \"name\", and a Java member under \"member\" and the list of the classes
that have it, without a word on whether the member is static.  Return nil
when RESPONSE is nil."
  (when response
    (nrepl-dbind-response response (ns name class member eldoc docstring type)
      (let ((signature
             (cond
              ((and class (null member))
               (nrepl-dict "name" (car class) "kind" "class" "class" (car class)))
              ((and name (not (string= name "")))
               (nrepl-dict "name" name "kind" type
                           "ns" (unless (equal ns "") ns)))
              (t
               (nrepl-dict "name" member
                           ;; fields are mostly looked up as `Class/FIELD'
                           "kind" (if (equal type "variable") "static-field" "method")
                           (if (cdr class) "classes" "class")
                           (if (cdr class) class (car class)))))))
        (nrepl-dict-put signature "arglists" eldoc)
        (nrepl-dict-put signature "doc" docstring)
        (dolist (key '("doc-fragments" "doc-first-sentence-fragments" "doc-block-tags-fragments"))
          (when-let* ((fragments (nrepl-dict-get response key)))
            (nrepl-dict-put signature key fragments)))
        signature))))

(defun cider-eldoc-info (thing)
  "Return the eldoc info plist for THING, synchronously.
This includes the arglist and ns and symbol name (if available).  On the
eldoc hot path prefer `cider-eldoc-info-async', which doesn't block; this
synchronous variant is kept for callers like company's docsig that need an
immediate result."
  (let* ((thing (cider-eldoc--convert-ns-keywords thing))
         (key (and thing (cider-eldoc--cache-key thing))))
    (when (cider-eldoc--lookup-applicable-p thing)
      (if-let* ((local (cider-eldoc--local-info thing key)))
          (unless (eq local 'none) local)
        (if-let* ((eldoc-info
                   (cond
                    ((cider-eldoc--use-info-view-p)
                     (cider-eldoc--signature-response
                      (cider-nrepl-sync-request
                       (cider-eldoc--signature-request thing)
                       :connection (cider-current-repl)
                       :abort-on-input 'abort-on-input)))
                    ((cider-eldoc--use-lookup-p)
                     (cider-eldoc--lookup-response
                      (cider-sync-request:lookup thing nil 'abort-on-input)))
                    (t (cider-eldoc--legacy-signature
                        (cider-eldoc-request
                         :sym thing
                         :context (cider-completion-get-context t)))))))
            (cider-eldoc--remember key (cider-eldoc--signature-plist eldoc-info))
          ;; A class the server knows nothing of.  Nothing is remembered
          ;; here: the request may just have been given up on user input.
          (cider-eldoc--constructor-info thing))))))

(defun cider-eldoc--use-info-view-p ()
  "Return non-nil when the server says what to show as eldoc in its info op.
That's cider-nrepl 0.66 and newer, whose \"cider/info\" op takes a view."
  (when-let* ((repl (cider-current-repl))
              (version (nrepl-dict-get (nrepl-aux-info "cider-version" repl)
                                       "version-string")))
    (ignore-errors (version<= "0.66.0-alpha2" version))))

(defun cider-eldoc--signature-request (thing)
  "Return the request for what to show of THING as eldoc."
  `("op" "cider/info"
    "view" "eldoc"
    "ns" ,(cider-current-ns)
    "sym" ,thing
    "context" ,(cider-completion-get-context t)))

(defun cider-eldoc--signature-response (response)
  "Return RESPONSE, an answer to a signature request, or nil if it has nothing."
  (when (and response (nrepl-dict-get response "kind"))
    response))

(defun cider-eldoc--use-lookup-p ()
  "Return non-nil when eldoc has to make do with nREPL's own lookup op.
That's the case when the server has no eldoc op, which comes with
cider-nrepl."
  (and (not (cider-eldoc--use-info-view-p))
       (not (cider-nrepl-op-supported-p "cider/eldoc"))
       (cider-nrepl-op-supported-p "lookup")))

(defun cider-eldoc--parse-arglists (arglists-str)
  "Split ARGLISTS-STR into a list of arglists, each a list of strings.
ARGLISTS-STR holds the argument vectors of a var the way the lookup op
prints them, as in \"([x] [x & more])\".  Return nil if it doesn't read as
that."
  (with-temp-buffer
    (set-syntax-table clojure-mode-syntax-table)
    (insert arglists-str)
    (goto-char (point-min))
    (condition-case nil
        (let (arglists)
          (while (re-search-forward "\\[" nil t)
            (let ((end (save-excursion (backward-char) (forward-sexp) (1- (point))))
                  args)
              (skip-chars-forward " \t\n,")
              (while (< (point) end)
                (let ((start (point)))
                  (forward-sexp)
                  (push (buffer-substring-no-properties start (point)) args))
                (skip-chars-forward " \t\n,"))
              (goto-char (1+ end))
              (push (nreverse args) arglists)))
          (nreverse arglists))
      (scan-error nil))))

(defun cider-eldoc--form-string (form)
  "Return FORM, a part of a special form's signature, as a string.
The lookup op sends a nested part, like the bindings of `let', as a list."
  (if (listp form)
      (format "[%s]" (mapconcat #'cider-eldoc--form-string form " "))
    form))

(defun cider-eldoc--lookup-response (info)
  "Return what the lookup op said about a symbol, INFO, as a signature.
Return nil when INFO has nothing to show: lookup knows vars and special
forms, but nothing of the host platform."
  (when (and (nrepl-dict-p info) (nrepl-dict-get info "name"))
    (let* ((special (nrepl-dict-get info "special-form"))
           (arglists (if special
                         (mapcar (lambda (form)
                                   (mapcar #'cider-eldoc--form-string form))
                                 (nrepl-dict-get info "forms"))
                       (when-let* ((str (nrepl-dict-get info "arglists-str")))
                         (cider-eldoc--parse-arglists str))))
           (docstring (nrepl-dict-get info "doc")))
      (when (or arglists docstring)
        (nrepl-dict "ns" (nrepl-dict-get info "ns")
                    "name" (nrepl-dict-get info "name")
                    "arglists" arglists
                    "doc" docstring
                    "kind" (cond
                            (special "special-form")
                            ((nrepl-dict-get info "macro") "macro")
                            (arglists "function")
                            (t "variable")))))))

(defun cider-eldoc--request-async (thing k)
  "Request the eldoc of THING asynchronously and call K with the dict or nil.
Unlike the synchronous path this never blocks Emacs, so it needs no
`abort-on-input'.  The request is the info op's eldoc view where the server
has it (see `cider-eldoc--use-info-view-p'), else `cider/eldoc', and a
server without that is asked to look THING up instead (see
`cider-eldoc--use-lookup-p')."
  (if-let* ((connection (cider-current-repl)))
      (let ((accumulated nil)
            (view (cider-eldoc--use-info-view-p))
            (lookup (cider-eldoc--use-lookup-p)))
        (cider-nrepl-send-request
         (cond
          (view (cider-eldoc--signature-request thing))
          (lookup `("op" "lookup"
                    "ns" ,(cider-current-ns)
                    "sym" ,thing))
          (t `("op" "cider/eldoc"
               "ns" ,(cider-current-ns)
               "sym" ,thing
               "context" ,(cider-completion-get-context t))))
         (lambda (response)
           (nrepl-dbind-response response (status id)
             (setq accumulated (if accumulated
                                   (nrepl-dict-merge accumulated response)
                                 response))
             (when (member "done" status)
               ;; Eldoc fires on nearly every cursor move, so the request must
               ;; be retired from `nrepl-pending-requests' once done - otherwise
               ;; the table grows unbounded for the whole session.
               (nrepl--mark-id-completed id)
               ;; Like the synchronous `cider-sync-request:eldoc', treat
               ;; `no-eldoc' as no info, so callers fall back.
               (funcall k (cond
                           (view (cider-eldoc--signature-response accumulated))
                           (lookup (cider-eldoc--lookup-response
                                    (nrepl-dict-get accumulated "info")))
                           ((not (member "no-eldoc"
                                         (nrepl-dict-get accumulated "status")))
                            (cider-eldoc--legacy-signature accumulated)))))))
         connection))
    (funcall k nil)))

(defun cider-eldoc-info-async (thing k)
  "Asynchronously compute the eldoc info plist for THING and call K with it.
K receives the plist, or nil when there's nothing to show.  It may be called
synchronously (for local/cached cases) or later, once the nREPL response
arrives, so this never blocks the eldoc hot path."
  (let* ((thing (cider-eldoc--convert-ns-keywords thing))
         (key (and thing (cider-eldoc--cache-key thing))))
    (if (not (cider-eldoc--lookup-applicable-p thing))
        (funcall k nil)
      (if-let* ((local (cider-eldoc--local-info thing key)))
          (funcall k (unless (eq local 'none) local))
        (let ((buffer (current-buffer)))
          (cider-eldoc--request-async
           thing
           (lambda (signature)
             ;; the answer comes in whatever buffer is current by then
             (funcall k (when (buffer-live-p buffer)
                          (with-current-buffer buffer
                            (cider-eldoc--remember
                             key
                             (if signature
                                 (cider-eldoc--signature-plist signature)
                               ;; a class the server knows nothing of
                               (cider-eldoc--constructor-info thing)))))))))))))

(defun cider--eldoc-remove-dot (sym)
  "Remove the preceding \".\" from a namespace qualified SYM and return sym.
Only useful for interop forms.  Clojure forms would be returned unchanged."
  (when sym (replace-regexp-in-string "/\\." "/" sym)))

(defun cider--eldoc-edn-file-p (file-name)
  "Check whether FILE-NAME is representing an EDN file."
  (and file-name (equal (file-name-extension file-name) "edn")))

(defun cider-eldoc--render (sexp-eldoc-info)
  "Render SEXP-ELDOC-INFO into an eldoc string, or nil when there's nothing."
  (when sexp-eldoc-info
    (let ((eldoc-info (cider-plist-get sexp-eldoc-info "eldoc-info"))
          (pos (cider-plist-get sexp-eldoc-info "pos"))
          (thing (cider-plist-get sexp-eldoc-info "thing")))
      (when eldoc-info
        (cond
         ((eq (cider-eldoc-thing-type eldoc-info) 'var)
          (cider-eldoc-format-variable thing eldoc-info))
         ((eq (cider-eldoc-thing-type eldoc-info) 'special-form)
          (cider-eldoc-format-special-form thing pos eldoc-info))
         (t (cider-eldoc-format-function thing pos eldoc-info)))))))

(defun cider-eldoc (callback &rest _ignored)
  "Backend for `eldoc-documentation-functions' showing the arglist in the echo area.
The doc is fetched asynchronously and handed to CALLBACK, so moving the cursor
never blocks on an nREPL round-trip.  Returns nil (declining the slot) when
CIDER can't help, so other eldoc sources still get a turn."
  (when (and (cider-connected-p)
             ;; don't clobber an error message in the minibuffer
             (not (member last-command '(next-error previous-error)))
             ;; don't try to provide eldoc in EDN buffers
             (not (cider--eldoc-edn-file-p buffer-file-name)))
    (cider-eldoc-info-in-current-sexp
     (lambda (sexp-eldoc-info)
       (funcall callback (cider-eldoc--render sexp-eldoc-info))))
    ;; tell eldoc the result will arrive (possibly nil) via the callback
    t))

(defun cider-eldoc-setup ()
  "Setup eldoc in the current buffer.
eldoc mode has to be enabled for this to have any effect."
  (add-hook 'eldoc-documentation-functions #'cider-eldoc nil t)
  (apply #'eldoc-add-command cider-extra-eldoc-commands))

(provide 'cider-eldoc)

;;; cider-eldoc.el ends here
