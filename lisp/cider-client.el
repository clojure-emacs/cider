;;; cider-client.el --- A layer of abstraction above low-level nREPL client code. -*- lexical-binding: t -*-

;; Copyright © 2013-2026 Bozhidar Batsov
;;
;; Author: Bozhidar Batsov <bozhidar@batsov.dev>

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

;; A layer of abstraction above the low-level nREPL client code.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'parseedn)

(require 'spinner)

(require 'cider-session)
(require 'cider-completion-context)
(require 'cider-common)
(require 'cider-util)
(require 'nrepl-client)
(require 'cider-eval-fallbacks)

(declare-function cider--render-stacktrace-causes "cider-eval")
(declare-function cider-make-eval-handler "cider-eval")


;;; Spinner
(define-obsolete-variable-alias 'cider-eval-spinner-type 'cider-spinner-type "1.18.0")
(define-obsolete-variable-alias 'cider-show-eval-spinner 'cider-show-spinner "1.18.0")
(define-obsolete-variable-alias 'cider-eval-spinner-delay 'cider-spinner-delay "1.18.0")

(defcustom cider-spinner-type 'progress-bar
  "Appearance of the spinner.

Value is a symbol.  The possible values are the symbols in the
`spinner-types' variable."
  :type 'symbol
  :group 'cider
  :package-version '(cider . "0.10.0"))

(defcustom cider-show-spinner t
  "When true, show a spinner in the mode line for long-running operations."
  :type 'boolean
  :group 'cider
  :package-version '(cider . "0.10.0"))

(defvar cider--eval-spinner-inhibit-mode-line nil
  "When non-nil, `cider-nrepl-send-eval-request' skips the mode-line spinner.
Bound by `cider-interactive-eval' when it shows a spinner overlay at the
evaluated form instead, so a single evaluation never spins in two places.")

(defcustom cider-spinner-delay 1
  "Amount of time, in seconds, after which the spinner will be shown."
  :type 'integer
  :group 'cider
  :package-version '(cider . "0.10.0"))

(defcustom cider-enhanced-cljs-completion-p t
  "This setting enables dynamic cljs completions.
That is, expressions at point are evaluated and the properties of the
resulting value are used to compute completions."
  :type 'boolean
  :group 'cider
  :package-version '(cider . "0.23.0"))

(defcustom cider-before-eval-hook nil
  "List of functions to call before eval request is sent to nrepl."
  :type 'hook
  :group 'cider
  :package-version '(cider . "1.2.0"))

(defcustom cider-after-eval-done-hook nil
  "List of functions to call after eval was responded by nrepl with done status."
  :type 'hook
  :group 'cider
  :package-version '(cider . "1.2.0"))

(defun cider-spinner-start (buffer)
  "Start a spinner in BUFFER.
Do nothing if `cider-show-spinner' is nil."
  (when cider-show-spinner
    (with-current-buffer buffer
      (spinner-start cider-spinner-type nil
                     cider-spinner-delay))))

(defun cider-eval-spinner (eval-buffer response)
  "Handle RESPONSE stopping the spinner.
EVAL-BUFFER is the buffer where the spinner was started."
  ;; buffer still exists and
  ;; we've got status "done" from nrepl
  ;; stop the spinner
  (when (and (buffer-live-p eval-buffer)
             (let ((status (nrepl-dict-get response "status")))
               (or (member "done" status)
                   (member "eval-error" status)
                   (member "error" status))))
    (with-current-buffer eval-buffer
      (when spinner-current (spinner-stop)))))


;;; Evaluation helpers
(defun cider-ns-form-p (form)
  "Check if FORM is an ns form."
  (string-match-p "\\`[[:space:]]*\(ns\\([[:space:]]*$\\|[[:space:]]+\\)" form))

(defun cider-ns-from-form (ns-form)
  "Get ns substring from NS-FORM."
  (when (string-match "^[ \t\n]*\(ns[ \t\n]+\\([^][ \t\n(){}]+\\)" ns-form)
    (match-string-no-properties 1 ns-form)))

(defvar-local cider-buffer-ns nil
  "Current Clojure namespace of some buffer.
Useful for special buffers (e.g. REPL, doc buffers) that have to keep track
of a namespace.  This should never be set in Clojure buffers, as there the
namespace should be extracted from the buffer's ns form.")

(defun cider-current-ns (&optional no-default no-repl-check)
  "Return the current ns.
The ns is extracted from the ns form for Clojure buffers and from
`cider-buffer-ns' for all other buffers.  If it's missing, use the current
REPL's ns, otherwise fall back to \"user\".
When NO-DEFAULT is non-nil, it will return nil instead of \"user\".
When NO-REPL-CHECK is non-nil, `cider-current-repl' will not be queried,
improving performance (at the possible cost of accuracy)."
  (or cider-buffer-ns
      (cider-get-ns-name)
      (unless no-repl-check
        (when-let* ((repl (cider-current-repl)))
          (buffer-local-value 'cider-buffer-ns repl)))
      (if no-default nil "user")))

(defun cider-path-to-ns (relpath)
  "Transform RELPATH to Clojure namespace.
Remove extension and substitute \"/\" with \".\", \"_\" with \"-\"."
  (thread-last
    relpath
    (file-name-sans-extension)
    (replace-regexp-in-string "/" ".")
    (replace-regexp-in-string "_" "-")))

(defcustom cider-directory-prefixes
  '("\\`clj[scxd]?\\.")
  "Namespace prefixes to strip after deriving a ns from a file path.
Used by `cider-expected-ns' to discard intermediate source directories
that aren't really part of the namespace, e.g. a file at
\"src/clj/foo/bar.clj\" should give the namespace \"foo.bar\" rather
than \"clj.foo.bar\"."
  :type '(repeat string)
  :group 'cider
  :safe (lambda (value)
          (and (listp value)
               (cl-every #'stringp value)))
  :package-version '(cider . "1.22.0"))

(defun cider--ns-from-path (path)
  "Derive a Clojure namespace from PATH using project layout heuristics.
PATH is expected to be an absolute file path inside a project (see
`cider-project-dir').  The first directory component of the project-
relative path is dropped (typically `src' or `test') and any prefix
matching an entry in `cider-directory-prefixes' is stripped from the
result.  Returns nil when PATH isn't inside a recognized project."
  (when-let* ((proj (cider-project-dir (file-name-directory path)))
              (relative (file-relative-name path proj))
              (drop-first (mapconcat #'identity
                                     (cdr (split-string relative "/"))
                                     "/")))
    (cl-reduce (lambda (acc re) (replace-regexp-in-string re "" acc))
               cider-directory-prefixes
               :initial-value (cider-path-to-ns drop-first))))

(defun cider-expected-ns (&optional path)
  "Return the namespace string matching PATH, or nil if not found.
If PATH is nil, use the path to the file backing the current buffer.

When an nREPL connection is active, the namespace is preferentially
derived from the connection's classpath entries.  Otherwise (or when
PATH isn't on the classpath) it falls back to `cider--ns-from-path',
which uses project layout heuristics."
  (when-let* ((path (file-truename (or path buffer-file-name))))
    (if (cider-connected-p)
        (let ((relpath (thread-last
                         (cider-classpath-entries)
                         (seq-filter #'file-directory-p)
                         (seq-map (lambda (dir)
                                    (when (file-in-directory-p path dir)
                                      (file-relative-name path dir))))
                         (seq-filter #'identity)
                         (seq-sort (lambda (a b)
                                     (< (length a) (length b))))
                         (car))))
          (if relpath
              (cider-path-to-ns relpath)
            (cider--ns-from-path path)))
      (cider--ns-from-path path))))

(defun cider--fallback-op (op connection)
  "Return the effective op name for OP on CONNECTION.
Try OP as-is first, then fall back to the unprefixed name for
backward compatibility with older cider-nrepl versions that don't
use namespaced ops."
  (let ((legacy (string-remove-prefix "cider/" op)))
    (cond
     ((nrepl-op-supported-p op connection) op)
     ((and (not (equal op legacy))
           (nrepl-op-supported-p legacy connection))
      legacy)
     (t op))))

(defun cider-nrepl-op-supported-p (op &optional connection skip-ensure)
  "Check whether the CONNECTION supports the nREPL middleware OP.
Also checks for the unprefixed legacy name when OP starts with
\"cider/\", for backward compatibility with older cider-nrepl.
Skip check if repl is active if SKIP-ENSURE is non nil."
  (let ((conn (or connection
                  (cider-current-repl 'infer (if skip-ensure nil 'ensure)))))
    (or (nrepl-op-supported-p op conn)
        (let ((legacy (string-remove-prefix "cider/" op)))
          (and (not (equal op legacy))
               (nrepl-op-supported-p legacy conn))))))

(defun cider-nrepl-op-available-p (op &optional connection)
  "Check whether OP can be requested from CONNECTION.
That's the case when the server supports it, as with
`cider-nrepl-op-supported-p', or when CIDER can stand in for it with an
evaluation (see `cider-eval-fallback-p').  Use it to guard a request whose
response is all that matters, and `cider-nrepl-op-supported-p' when the
middleware itself has to be there."
  (or (cider-nrepl-op-supported-p op connection 'skip-ensure)
      (when-let* ((conn (or connection (cider-current-repl 'infer))))
        (cider-eval-fallback-p op conn))))

(defun cider--op-unsupported-error (op &optional connection)
  "Signal the `user-error' saying that CONNECTION lacks the nREPL OP.
It points at cider-nrepl, unless the server is of a runtime that cider-nrepl
doesn't run on.  CONNECTION defaults to the current REPL."
  (let* ((command (or this-command "This request"))
         (repl (or connection (cider-current-repl)))
         ;; Failing to tell the runtime mustn't get in the way of the error
         ;; that this is about.
         (runtime (and (buffer-live-p repl)
                       (ignore-errors
                         (with-current-buffer repl (cider-runtime)))))
         (name (and runtime (cider--runtime-get :name runtime))))
    (if (and name (not (cider--runtime-get :cider-nrepl runtime)))
        (user-error "`%s' requires the nREPL op \"%s\", which the nREPL server of %s doesn't have"
                    command op name)
      (user-error "`%s' requires the nREPL op \"%s\" (provided by cider-nrepl)"
                  command op))))

(defun cider-ensure-op-supported (op &optional connection)
  "Check for support of middleware op OP for CONNECTION.
Signal an error if it is not supported."
  (unless (cider-nrepl-op-supported-p op connection)
    (cider--op-unsupported-error op connection)))

(make-obsolete 'cider-ensure-op-supported
               "op support is now enforced automatically by the nREPL senders, \
so commands no longer need an explicit check."
               "2.0.0")

(defvar cider--skip-op-ensure nil
  "When non-nil, skip the automatic op-support check in CIDER's nREPL senders.
Background or best-effort callers that should degrade silently when an op
isn't available (instead of signaling) can bind this around their sends.
Note that callers which already probe `cider-nrepl-op-supported-p' before
sending never reach the check, so they don't need this.")

(defun cider--ensure-request-op-supported (request connection)
  "Signal a `user-error' when REQUEST's op isn't supported by CONNECTION.
Only namespaced middleware ops (those containing a \"/\", e.g.
\"cider/apropos\") are checked; core nREPL ops pass through.  Does nothing
when `cider--skip-op-ensure' is non-nil.

This is the central enforcement that lets interactive commands omit explicit
`cider-ensure-op-supported' calls: every CIDER-level send routes through
`cider--resolve-op-in-request', so an unsupported op fails uniformly with a
clear message no matter which command sent it."
  (let ((op (cider-plist-get request "op")))
    (when (and op
               (not cider--skip-op-ensure)
               (string-search "/" op)
               (not (cider-nrepl-op-supported-p op connection 'skip-ensure)))
      (cider--op-unsupported-error op connection))))

(defun cider--resolve-op-in-request (request connection)
  "Resolve the op in REQUEST to a name supported by CONNECTION.
Falls back to the unprefixed legacy op name when the server
doesn't support namespaced ops.  Signals a `user-error' when the op isn't
available at all (see `cider--ensure-request-op-supported')."
  (cider--ensure-request-op-supported request connection)
  (let* ((op (cider-plist-get request "op"))
         (effective (cider--fallback-op op connection)))
    (if (equal op effective)
        request
      (cider-plist-put (copy-sequence request) "op" effective))))

(defun cider--asking-for-input (callback buffer)
  "Return CALLBACK wrapped to ask for the input that its request reads.
Any op that runs code can be asked for input, not only an evaluation: a test
or a function run around a reload reads from the standard input as well, and
is stuck if nothing answers.  BUFFER is the one that the request is sent
from.  CALLBACK doesn't get to see the need-input status, so that one made
with `cider-make-eval-handler' doesn't ask a second time."
  (lambda (response)
    (let ((status (nrepl-dict-get response "status")))
      (if (member "need-input" status)
          (progn
            (nrepl-dict-put response "status" (remove "need-input" status))
            ;; Ask even if the callback fails, or the request stays stuck.
            (unwind-protect
                (funcall callback response)
              (cider-need-input (if (buffer-live-p buffer) buffer (current-buffer))
                                response)))
        (funcall callback response)))))

(defun cider-nrepl-send-request (request callback &optional connection tooling)
  "Send REQUEST and register response handler CALLBACK.
REQUEST is a pair list of the form (\"op\" \"operation\" \"par1-name\"
                                    \"par1\" ... ).
If CONNECTION is provided dispatch to that connection instead of
the current connection.  Return the id of the sent message.
If TOOLING is truthy then the tooling session is used.
When the request reads from the standard input, the user is asked for the
input, see `cider-need-input'."
  (let ((conn (or connection (cider-current-repl 'infer 'ensure))))
    (if-let* ((code (cider--eval-fallback-code request conn)))
        (cider--eval-fallback-send-request request code callback conn)
      (nrepl-send-request (cider--resolve-op-in-request request conn)
                          (if tooling
                              callback
                            (cider--asking-for-input callback (current-buffer)))
                          conn tooling))))

(cl-defun cider-nrepl-sync-request (request &key connection abort-on-input callback)
  "Send REQUEST to the nREPL server synchronously using CONNECTION.
Hold till final \"done\" message has arrived and join all response messages
of the same \"op\" that came along and return the accumulated response.
If ABORT-ON-INPUT is non-nil, the function will return nil
at the first sign of user input, so as not to hang the
interface.
if CALLBACK is non-nil, it will additionally be called on all received messages.

This is the keyword-argument form; `cider-nrepl-send-sync-request' is the
legacy positional shim retained for backward compatibility."
  (let* ((conn (or connection (cider-current-repl 'infer 'ensure)))
         (fallback-code (cider--eval-fallback-code request conn))
         (response (if fallback-code
                       (cider--eval-fallback-sync-request request fallback-code conn)
                     (nrepl-sync-request (cider--resolve-op-in-request request conn)
                                         conn
                                         :abort-on-input abort-on-input
                                         :callback callback))))
    ;; Handle cider-nrepl middleware's pp-stacktrace in sync responses.
    (when response
      (nrepl-dbind-response response (ex err pp-stacktrace status)
        (when (and ex err pp-stacktrace)
          (cider--render-stacktrace-causes pp-stacktrace
                                           (remove "done" status)))))
    response))

(defun cider-nrepl-send-sync-request (request &optional connection
                                              abort-on-input callback)
  "Send REQUEST to the nREPL server synchronously using CONNECTION.
Hold till final \"done\" message has arrived and join all response messages
of the same \"op\" that came along and return the accumulated response.
If ABORT-ON-INPUT is non-nil, the function will return nil
at the first sign of user input, so as not to hang the
interface.
if CALLBACK is non-nil, it will additionally be called on all received messages.

This positional form is kept for backward compatibility; new code should
prefer the keyword-argument `cider-nrepl-sync-request'."
  (cider-nrepl-sync-request request
                           :connection connection
                           :abort-on-input abort-on-input
                           :callback callback))

(make-obsolete 'cider-nrepl-send-sync-request 'cider-nrepl-sync-request "2.0.0")

(defun cider-nrepl-send-unhandled-request (request &optional connection)
  "Send REQUEST to the nREPL CONNECTION and ignore any responses.
Immediately mark the REQUEST as done.  Return the id of the sent message."
  (let* ((conn (or connection (cider-current-repl 'infer 'ensure)))
         (id (nrepl-send-request (cider--resolve-op-in-request request conn)
                                 #'ignore conn)))
    (with-current-buffer conn
      (nrepl--mark-id-completed id))
    id))

(cl-defun cider-nrepl-send-eval-request (input callback
                                               &key ns line column additional-params connection)
  "Send the request INPUT and register the CALLBACK as the response handler.
If NS is non-nil, include it in the request.  LINE and COLUMN, if non-nil,
define the position of INPUT in its buffer.  ADDITIONAL-PARAMS is a plist
to be appended to the request message.  CONNECTION is the connection
buffer, defaults to (cider-current-repl).

This is the keyword-argument form; `cider-nrepl-request:eval' is the legacy
positional shim retained for backward compatibility."
  (let ((connection (or connection (cider-current-repl 'infer 'ensure)))
        ;; Show the spinner in the buffer the evaluation was initiated from
        ;; (the source buffer, or the REPL when evaluating at its prompt),
        ;; rather than always in the REPL, which is often not even visible.
        (eval-buffer (current-buffer)))
    (run-hooks 'cider-before-eval-hook)
    (nrepl-send-eval-request input
                             (lambda (response)
                               (when cider-show-spinner
                                 (cider-eval-spinner eval-buffer response))
                               (when (and (buffer-live-p eval-buffer)
                                          (member "done" (nrepl-dict-get response "status")))
                                 (with-current-buffer eval-buffer
                                   (run-hooks 'cider-after-eval-done-hook)))
                               (funcall callback response))
                             connection
                             :ns ns :line line :column column
                             :additional-params additional-params)
    (unless cider--eval-spinner-inhibit-mode-line
      (cider-spinner-start eval-buffer))))

(defun cider-nrepl-request:eval (input callback &optional ns line column additional-params connection)
  "Send the request INPUT and register the CALLBACK as the response handler.
If NS is non-nil, include it in the request.  LINE and COLUMN, if non-nil,
define the position of INPUT in its buffer.  ADDITIONAL-PARAMS is a plist
to be appended to the request message.  CONNECTION is the connection
buffer, defaults to (cider-current-repl).

This positional form is kept for backward compatibility; new code should
prefer the keyword-argument `cider-nrepl-send-eval-request'."
  (cider-nrepl-send-eval-request input callback
                                 :ns ns :line line :column column
                                 :additional-params additional-params
                                 :connection connection))

(make-obsolete 'cider-nrepl-request:eval 'cider-nrepl-send-eval-request "2.0.0")

(defun cider-nrepl-sync-request:eval (input &optional connection ns)
  "Send the INPUT to the nREPL CONNECTION synchronously.
If NS is non-nil, include it in the eval request."
  (nrepl-sync-request:eval input
                           (or connection
                               (cider-current-repl 'infer 'ensure))
                           ns))

(defcustom cider-format-code-options nil
  "A map of options that will be passed to `cljfmt' to format code.
Assuming this is the Clojure map you want to use as `cljfmt' options:

  {:indents {org.me/foo [[:inner 0]]}
   :alias-map {\"me\" \"org.me\"}}

you need to encode it as the following plist:

  \\='((\"indents\" ((\"org.me/foo\" ((\"inner\" 0))))) (\"alias-map\" ((\"me\" \"org.me\"))))"
  :type '(repeat sexp)
  :group 'cider
  :package-version '(cider . "1.1.0"))

(defun cider--nrepl-format-code-request-options (&optional format-options)
  "Map to merge into requests that require code formatting.
If non-nil, FORMAT-OPTIONS specifies the options cljfmt will use to format
the code.  See `cider-format-code-options' for details."
  (when format-options
    (apply #'nrepl-dict
           (thread-last format-options
                        (seq-mapcat
                         (pcase-lambda (`(,key ,value))
                           (list key
                                 (if (member key '("indents" "alias-map"))
                                     (thread-last value
                                                  (seq-mapcat #'identity)
                                                  (apply #'nrepl-dict))
                                   value))))))))

(defcustom cider-print-fn 'pprint
  "Sets the function to use for printing.

nil – to defer to nREPL to choose the printing function.  This will use
the bound value of \\=`nrepl.middleware.print/*print-fn*\\=`, which
defaults to the equivalent of \\=`clojure.core/pr\\=`.

`pr' – to use the equivalent of \\=`clojure.core/pr\\=`.

`pprint' – to use a printer backed by \\=`clojure.pprint\\=`.  This is the
default.

`orchard' – to use \\=`orchard.pp\\=`, a pretty-printer bundled with
cider-nrepl.  It's significantly faster than \\=`clojure.pprint\\=` and
doesn't realize lazy sequences while printing them, although its output
differs from that of \\=`clojure.pprint\\=` in places.

`fipp' – to use the Fast Idiomatic Pretty Printer, approximately 5-10x
faster than \\=`clojure.core/pprint\\=`.

`puget' – to use Puget, which provides canonical serialization of data on
top of fipp, but at a slight performance cost.

`zprint' – to use zprint, a fast and flexible alternative to the libraries
mentioned above.

Alternatively can be the namespace-qualified name of a Clojure var whose
function takes three arguments: the object to print, the
\\=`java.io.PrintWriter\\=` to print on, and a (possibly nil) map of
options.  If the function cannot be resolved, will behave as if set to
nil."
  :type '(choice (const nil)
                 (const pr)
                 (const pprint)
                 (const orchard)
                 (const fipp)
                 (const puget)
                 (const zprint)
                 string)
  :group 'cider
  :package-version '(cider . "0.21.0"))

(defcustom cider-print-options nil
  "A map of options that will be passed to `cider-print-fn'.
Here's an example for `pprint':

  \\='((\"length\" 50) (\"right-margin\" 70))"
  :type '(repeat sexp)
  :group 'cider
  :package-version '(cider . "0.21.0"))

(defcustom cider-print-quota (* 1024 1024)
  "A hard limit on the number of bytes to return from any printing operation.
Set to nil for no limit."
  :type '(choice (integer :tag "Bytes")
                 (const :tag "No limit" nil))
  :group 'cider
  :package-version '(cider . "0.21.0"))

(defcustom cider-print-buffer-size (* 4 1024)
  "The size in bytes of each value/output chunk when using print streaming.
Smaller values mean faster first feedback, but also more messages for large
results, with the associated decoding overhead.

The default value in nREPL is 1024."
  :type 'integer
  :group 'cider
  :package-version '(cider . "0.25.0"))

(defcustom cider-download-java-sources t
  "Whether to automatically download source artifacts for 3rd-party Java classes.

When enabled, CIDER will attempt to download source JARs from Maven for
Java classes if the source file is not found locally.  This downloading only
happens once per artifact, and only when the user jumps to definition or
requests `cider-doc' on a Java class or a member of the class."
  :type 'boolean
  :group 'cider
  :package-version '(cider . "1.17.1"))

(defun cider--print-fn ()
  "Return the value to send in the nrepl.middleware.print/print slot."
  (pcase cider-print-fn
    (`pr      "cider.nrepl.pprint/pr")
    ;; cider-nrepl 0.61 pointed its `pprint` var at orchard.pp, so target the
    ;; explicit wrappers to keep `pprint` meaning clojure.pprint everywhere.
    (`pprint  "cider.nrepl.pprint/clojure-pprint")
    (`orchard "cider.nrepl.pprint/orchard-pprint")
    (`fipp    "cider.nrepl.pprint/fipp-pprint")
    (`puget   "cider.nrepl.pprint/puget-pprint")
    (`zprint  "cider.nrepl.pprint/zprint-pprint")
    (_ cider-print-fn)))

(defvar cider--print-options-mapping
  '((right-margin
     ((fipp . width) (puget . width) (zprint . width)))
    (length
     ((fipp . print-length) (puget . print-length) (zprint . max-length)))
    (level
     ((fipp . print-level) (puget . print-level) (zprint . max-depth))))
  "A mapping of print option for the various supported print engines.")

(defun cider--print-option (name printer)
  "Convert the generic NAME to its PRINTER specific variant.
E.g. pprint's right-margin would become width for fipp.
The function is useful when you want to generate dynamically
print options.

NAME can be a string or a symbol.  PRINTER has to be a symbol.
The result will be a string."
  (let* ((name (cider-maybe-intern name))
         (result (cdr (assoc printer (cadr (assoc name cider--print-options-mapping))))))
    (symbol-name (or result name))))

(defun cider--nrepl-print-request-plist (&optional right-margin)
  "Map to merge into requests that require pretty-printing.
RIGHT-MARGIN specifies the maximum column-width of the printed result, and
is included in the request if non-nil."
  (let* ((width-option (cider--print-option "right-margin" cider-print-fn))
         (print-options (thread-last
                          (map-merge 'hash-table
                                     `((,width-option ,right-margin))
                                     cider-print-options)
                          (map-pairs)
                          (seq-mapcat #'identity)
                          (apply #'nrepl-dict))))
    `("nrepl.middleware.print/stream?" "1"
      ,@(when cider-print-fn
          `("nrepl.middleware.print/print" ,(cider--print-fn)))
      ,@(when cider-print-quota
          `("nrepl.middleware.print/quota" ,cider-print-quota))
      ,@(when cider-print-buffer-size
          `("nrepl.middleware.print/buffer-size" ,cider-print-buffer-size))
      ,@(unless (nrepl-dict-empty-p print-options)
          `("nrepl.middleware.print/options" ,print-options)))))

(defun cider--nrepl-pr-request-plist ()
  "Map to merge into requests that do not require pretty printing."
  (let ((print-options (thread-last
                         cider-print-options
                         (map-pairs)
                         (seq-mapcat #'identity)
                         (apply #'nrepl-dict))))
    ;; An empty list is nREPL's spelling of false here; nil would drop
    ;; the key and leave streaming to the session's default.
    `("nrepl.middleware.print/print" "cider.nrepl.pprint/pr"
      "nrepl.middleware.print/stream?" []
      ,@(unless (nrepl-dict-empty-p print-options)
          `("nrepl.middleware.print/options" ,print-options))
      ,@(when cider-print-quota
          `("nrepl.middleware.print/quota" ,cider-print-quota)))))

(defun cider-tooling-eval (input callback &optional ns connection)
  "Send the request INPUT to CONNECTION and register the CALLBACK.
NS specifies the namespace in which to evaluate the request.  Requests
evaluated in the tooling nREPL session don't affect the thread-local
bindings of the primary eval nREPL session (e.g. this is not going to
clobber *1/2/3)."
  ;; namespace forms are always evaluated in the "user" namespace
  (nrepl-send-eval-request input
                           callback
                           (or connection (cider-current-repl 'infer 'ensure))
                           :ns ns :tooling 'tooling))

(defun cider-sync-tooling-eval (input &optional ns connection)
  "Send the request INPUT to CONNECTION and evaluate in synchronously.
NS specifies the namespace in which to evaluate the request.  Requests
evaluated in the tooling nREPL session don't affect the thread-local
bindings of the primary eval nREPL session (e.g. this is not going to
clobber *1/2/3)."
  ;; namespace forms are always evaluated in the "user" namespace
  (nrepl-sync-request:eval input
                           (or connection (cider-current-repl 'infer 'ensure))
                           ns
                           'tooling))

(defun cider-library-present-p (lib-ns)
  "Check whether LIB-NS is present.
If a certain well-known ns in a library is present we assume that library
itself is present."
  (nrepl-dict-get (cider-sync-tooling-eval (format "(require '%s)" lib-ns)) "value"))


;;; Interrupt evaluation

(defun cider-interrupt-handler (buffer)
  "Create an interrupt response handler for BUFFER.
It says so when the server turns out to have no interrupt op, as the
evaluation keeps running then."
  (let ((handler (cider-make-eval-handler :buffer buffer)))
    (lambda (response)
      (when (member "unknown-op" (nrepl-dict-get response "status"))
        (message "This nREPL server can't interrupt evaluations"))
      (funcall handler response))))

(defun cider-interrupt-repl (repl)
  "Interrupt any pending evaluations in REPL."
  (with-current-buffer repl
    (dolist (request-id (cider-util--hash-keys nrepl-pending-requests))
      (nrepl-request:interrupt
       request-id
       (cider-interrupt-handler repl)
       repl))))

(defun cider-interrupt ()
  "Interrupt any pending evaluations.
In a `.cljc' buffer this interrupts every REPL that evaluations are
dispatched to (both Clojure and ClojureScript), mirroring `cider-map-repls'."
  (interactive)
  (cider-map-repls :auto #'cider-interrupt-repl))

(defun cider-nrepl-eval-session ()
  "Return the eval nREPL session id of the current connection."
  (with-current-buffer (cider-current-repl)
    nrepl-session))

(defun cider-nrepl-tooling-session ()
  "Return the tooling nREPL session id of the current connection."
  (with-current-buffer (cider-current-repl)
    nrepl-tooling-session))

(declare-function ido-exit-minibuffer "ido" t)

;; Not used anywhere, except in documentation as a suggestion for users.
(defmacro cider--with-temporary-ido-keys (UP DOWN &rest body)
  "Temporarily define UP, DOWN keys for ido and execute BODY.

This makes the UX for auto-completion more streamlined,
since one often wants to go to the next candidate (DOWN key)
without having to specify a Java class for the current candidate
\(because the current candidate may be irrelevant to the user)."
  `(if (bound-and-true-p ido-common-completion-map)
       (let ((original-up-binding (lookup-key ido-common-completion-map (kbd ,UP)))
             (original-down-binding (lookup-key ido-common-completion-map (kbd ,DOWN))))
         (define-key ido-common-completion-map (kbd ,UP) (lambda ()
                                                           (interactive)
                                                           (ido-exit-minibuffer)))
         (define-key ido-common-completion-map (kbd ,DOWN) (lambda ()
                                                             (interactive)
                                                             (ido-exit-minibuffer)))
         (unwind-protect
             (progn ,@body)
           (define-key ido-common-completion-map (kbd ,UP) original-up-binding)
           (define-key ido-common-completion-map (kbd ,DOWN) original-down-binding)))
     ,@body))

(defun cider-class-choice-completing-read (prompt candidates)
  "Read a class choice, forwarding PROMPT and CANDIDATES as-is.
This is a `completing-read' wrapper that can be customized with the
`advice' mechanism.

See also: `cider--with-temporary-ido-keys'."
  (completing-read prompt candidates))

(defun cider--var-choice (var-info)
  "Prompt to choose from among multiple VAR-INFO candidates, if required.
This is needed only when the symbol queried is an unqualified host platform
method, and multiple classes have a so-named member.  If VAR-INFO does not
contain a `candidates' key, it is returned as is."
  (let ((candidates (nrepl-dict-get var-info "candidates")))
    (if candidates
        (let* ((classes (nrepl-dict-keys candidates))
               (choice (cider-class-choice-completing-read "Member in class: " classes))
               (info (nrepl-dict-get candidates choice)))
          info)
      var-info)))

(defconst cider-info-location-keys '("ns" "name" "class" "member" "file" "file-url" "line" "column")
  "The keys of an info dict that say what a symbol is and where it's defined.
For the KEYS of `cider-var-info' and `cider-member-info'.")

(defconst cider-info-name-keys '("ns" "name" "class" "member")
  "The keys of an info dict that say what a symbol is.
For the KEYS of `cider-var-info' and `cider-member-info'.")

(defun cider-var-info (var &optional all keys)
  "Return info for VAR as an nREPL dict.
When multiple matching vars are returned you'll be prompted to select one,
unless ALL is truthy.

KEYS is a list of the keys the caller needs of the dict, like
`cider-info-location-keys'.  Without it the dict has everything known of
VAR, which is a lot to transfer and decode for a class.  A server that
doesn't know of KEYS, like a cider-nrepl older than 0.66.0-alpha4, returns everything."
  (when (and var (not (string= var "")))
    (let ((var-info (cond
                     ((cider-nrepl-op-supported-p "cider/info") (cider-info-request :sym var :context (cider-completion-get-context t) :keys keys))
                     ((cider-nrepl-op-supported-p "lookup") (cider-sync-request:lookup var)))))
      (if all var-info (cider--var-choice var-info)))))

(defun cider-member-info (class member &optional keys)
  "Return info for MEMBER of CLASS as an nREPL dict.
KEYS is a list of the keys the caller needs of it, as in `cider-var-info'."
  (when (and class member)
    (cider-info-request :class class :member member :context (cider-completion-get-context t) :keys keys)))


;;; Namespace and symbol resolution diagnostics
;;
;; A lot of commands resolve a symbol (via `cider-var-info' and friends) and do
;; nothing useful when it can't be resolved - typically because the buffer's
;; namespace hasn't been evaluated into the REPL yet.  These helpers turn that
;; silent no-op into an actionable message, distinguishing "the namespace isn't
;; loaded" (load the buffer) from "the symbol doesn't exist" (a typo, a missing
;; require, or a definition that hasn't been evaluated yet).  They're meant to be
;; called only on the failure path, so they never slow down the common case.

(defvar cider-repl-ns-cache) ; defined in cider-repl.el, populated by track-state

(defun cider-ns-load-cache (&optional repl)
  "Return the track-state namespace cache dict for REPL, or nil.
REPL defaults to the current connection (function `cider-current-repl').
This is the low-level accessor for `cider-repl-ns-cache' - a buffer-local
in the REPL buffer kept up to date by the track-state middleware (or by an
eval of CIDER's own when the server lacks it).  Readers
layer their own policy (membership, full-dict lookup, the unknown-versus-not-
loaded distinction) on top of this single access point."
  (when-let* ((repl (or repl (cider-current-repl))))
    (buffer-local-value 'cider-repl-ns-cache repl)))

(defun cider-ns-loaded-p (&optional ns)
  "Return non-nil when NS is loaded in the connected runtime.
NS defaults to the current namespace.  Consults the track-state namespace
cache first - which is free, but doesn't cover every namespace or runtime -
and otherwise falls back to a `find-ns' eval.  Returns nil when the namespace can't be determined."
  (when-let* ((ns (or ns (cider-current-ns 'no-default)))
              (repl (cider-current-repl)))
    (or
     ;; Fast path: track-state already knows about this namespace.
     (and (nrepl-dict-get (cider-ns-load-cache repl) ns) t)
     ;; Fallback: ask the runtime directly (works without cider-nrepl).
     (equal "true"
            (nrepl-dict-get
             (cider-sync-tooling-eval (format "(some? (find-ns '%s))" ns) nil repl)
             "value")))))

(defun cider-resolution-failure-message (sym)
  "Return an actionable message explaining why SYM failed to resolve.
When the current namespace isn't loaded in the REPL, point the user at
evaluating the buffer.  When it is loaded, the likely causes are a typo, a
missing require, or a definition that hasn't been (re-)evaluated yet - the
last one being the out-of-sync case where the namespace is loaded but stale."
  (let ((ns (cider-current-ns 'no-default)))
    (if (and ns (not (cider-ns-loaded-p ns)))
        (substitute-command-keys
         (format "Can't resolve `%s' - the namespace `%s' isn't loaded yet; evaluate the buffer with \\[cider-load-buffer] and try again"
                 sym ns))
      (format "Can't resolve `%s'%s - check for a typo, a missing require, or a definition you haven't evaluated yet"
              sym (if ns (format " in `%s'" ns) "")))))

(defun cider--symbol-operator-p (operator)
  "Return non-nil when OPERATOR could name a Clojure var (a plain symbol)."
  (and (stringp operator)
       (not (string-empty-p operator))
       (not (string-match-p "\\`[][:\"(){}0-9]" operator))))

(declare-function cider-resolve-var "cider-resolve")

(defun cider--cached-macro-p (sym)
  "Return non-nil if the namespace cache knows SYM as a macro.
The cache gets a say because the lookup op of some nREPL servers (nbb,
Basilisp, let-go) doesn't tell macros from other vars."
  (when-let* ((ns (cider-current-ns 'no-default)))
    (and (fboundp 'cider-resolve-var)
         (nrepl-dict-get (ignore-errors (cider-resolve-var ns sym)) "macro"))))

(defun cider-ensure-macro (operator)
  "Signal a helpful `user-error' unless OPERATOR names a resolvable macro.
This turns the silent \"nothing happens\" case (e.g. the namespace hasn't
been evaluated yet) into an actionable message, distinguishing an unresolved
symbol from a special form or an ordinary (non-macro) var.

A nil or non-symbol OPERATOR (a literal, reader syntax like \\=`::kw\\=` or
\\=`#(...)\\=`, and so on) passes the check: expanding it is a no-op on the
runtime side, but the reader may still normalize the form usefully."
  (when (and (cider--symbol-operator-p operator)
             (not (cider--cached-macro-p operator)))
    (let ((info (cider-var-info operator)))
      (cond
       ((null info)
        (user-error "%s" (cider-resolution-failure-message operator)))
       ;; `let', `fn', `loop' and `letfn' carry both `:macro' and
       ;; `:special-form' metadata - they are real macros delegating to the
       ;; `*'-suffixed special forms - so the macro check must come first.
       ((nrepl-dict-get info "macro") nil)
       ((nrepl-dict-get info "special-form")
        (user-error "`%s' is a special form; there's nothing to macroexpand" operator))
       (t
        (user-error "`%s' is not a macro" operator))))))


;;; Requests

(declare-function cider-load-file-handler "cider-eval")
(cl-defun cider-load-file-request (file-contents file-path file-name &key connection callback)
  "Perform the nREPL \"load-file\" op.
FILE-CONTENTS, FILE-PATH and FILE-NAME are details of the file to be
loaded.  If CONNECTION is nil, use `cider-current-repl'.  If CALLBACK
is nil, use `cider-load-file-handler'.

This is the keyword-argument form; `cider-request:load-file' is the legacy
positional shim retained for backward compatibility."
  (cider-nrepl-send-request `("op" "load-file"
                              "file" ,file-contents
                              "file-path" ,file-path
                              "file-name" ,file-name
                              ;; Honor the print settings (notably `cider-print-quota')
                              ;; so a huge value from the last form doesn't flood the
                              ;; echo area and freeze Emacs, matching `eval' requests.
                              ,@(cider--nrepl-pr-request-plist))
                            (or callback
                                (cider-load-file-handler (current-buffer)))
                            connection))

(defun cider-request:load-file (file-contents file-path file-name &optional connection callback)
  "Perform the nREPL \"load-file\" op.
FILE-CONTENTS, FILE-PATH and FILE-NAME are details of the file to be
loaded.  If CONNECTION is nil, use `cider-current-repl'.  If CALLBACK
is nil, use `cider-load-file-handler'.

This positional form is kept for backward compatibility; new code should
prefer the keyword-argument `cider-load-file-request'."
  (cider-load-file-request file-contents file-path file-name
                           :connection connection :callback callback))


;;; Sync Requests

(defcustom cider-filtered-namespaces-regexps
  '("^cider.nrepl" "^refactor-nrepl" "^nrepl")
  "List of regexps used to filter out some vars/symbols/namespaces.
When nil, nothing is filtered out.  Otherwise, all namespaces matching any
regexp from this list are dropped out of the \"ns-list\" op.  Also,
\"apropos\" won't include vars from such namespaces.  This list is passed
on to the nREPL middleware without any pre-processing.  So the regexps have
to be in Clojure format (with twice the number of backslashes) and not
Emacs Lisp."
  :type '(repeat string)
  :safe #'listp
  :group 'cider
  :package-version '(cider . "0.13.0"))

(cl-defun cider-apropos-request (query &key search-ns docs-p privates-p case-sensitive-p)
  "Send \"apropos\" request for regexp QUERY.

Optional arguments include SEARCH-NS, DOCS-P, PRIVATES-P, CASE-SENSITIVE-P.

This is the keyword-argument form; `cider-sync-request:apropos' is the legacy
positional shim retained for backward compatibility."
  ;; Apropos resolves symbols against the JVM Clojure runtime (orchard has no
  ;; ClojureScript branch), so it returns misleading results in a cljs context.
  ;; Other runtimes are left to the op check: Babashka provides the op.
  ;; Without a REPL the request itself signals the regular "no REPL" error.
  ;; The capability is set when connecting, so it misses a REPL that
  ;; switched to ClojureScript later.  That takes the REPL type.
  (when-let* ((repl (cider-current-repl 'infer)))
    (when (or (eq (cider-repl-type repl) 'cljs)
              (cider-connection-has-capability-p 'cljs repl))
      (user-error "Apropos isn't supported for ClojureScript")))
  (let* ((query (replace-regexp-in-string "[ \t]+" ".+" query))
         (response (cider-nrepl-sync-request
                    `("op" "cider/apropos"
                      "ns" ,(cider-current-ns)
                      "query" ,query
                      ;; The op takes the namespaces to search as an ns-query.
                      ,@(when search-ns `("exactly" (,search-ns)))
                      ,@(when docs-p '("docs?" "t"))
                      ,@(when privates-p '("privates?" "t"))
                      ,@(when case-sensitive-p '("case-sensitive?" "t"))
                      "exclude-regexps" ,cider-filtered-namespaces-regexps))))
    (if (member "apropos-regexp-error" (nrepl-dict-get response "status"))
        (user-error "Invalid regexp: %s" (nrepl-dict-get response "error-msg"))
      (nrepl-dict-get response "apropos-matches"))))

(defun cider-sync-request:apropos (query &optional search-ns docs-p privates-p case-sensitive-p)
  "Send \"apropos\" request for regexp QUERY.

Optional arguments include SEARCH-NS, DOCS-P, PRIVATES-P, CASE-SENSITIVE-P.

This positional form is kept for backward compatibility; new code should
prefer the keyword-argument `cider-apropos-request'."
  (cider-apropos-request query
                         :search-ns search-ns
                         :docs-p docs-p
                         :privates-p privates-p
                         :case-sensitive-p case-sensitive-p))

(defun cider-sync-request:classpath (&optional connection)
  "Return a list of classpath entries for CONNECTION."
  (thread-first
    '("op" "cider/classpath")
    (cider-nrepl-sync-request :connection connection)
    (nrepl-dict-get "classpath")))

(defun cider--get-abs-path (path project)
  "Resolve PATH to an absolute path relative to PROJECT.
Do nothing if PATH is already absolute."
  (if (not (file-name-absolute-p path))
      (expand-file-name path project)
    path))

(defun cider-fallback-eval:classpath ()
  "Return a list of classpath entries using eval.

Sometimes the classpath contains entries like src/main and we need to
resolve those to absolute paths."
  (when (cider-runtime-clojure-p)
    (let ((classpath (thread-first
                       ;; Split on the platform path separator (`;' on Windows,
                       ;; where `:' also appears inside `C:\\...' paths).
                       "(seq (.split (System/getProperty \"java.class.path\") (System/getProperty \"path.separator\")))"
                       (cider-sync-tooling-eval)
                       (nrepl-dict-get "value")
                       read))
          (project (cider-project-dir)))
      (mapcar (lambda (path) (cider--get-abs-path path project)) classpath))))

(defun cider-classpath-entries (&optional connection)
  "Return a list of classpath entries for CONNECTION."
  (seq-map #'expand-file-name ; normalize filenames for e.g. Windows
           (if (cider-nrepl-op-supported-p "cider/classpath" connection)
               (cider-sync-request:classpath connection)
             (cider-fallback-eval:classpath))))

(defun cider-sync-request:completion (prefix)
  "Return a list of completions for PREFIX using nREPL's \"completion\" op."
  (when-let* ((dict (thread-first `("op" "completions"
                                    "ns" ,(cider-current-ns)
                                    "prefix" ,prefix)
                                  (cider-nrepl-sync-request :connection (cider-current-repl)
                                                           :abort-on-input 'abort-on-input))))
    (nrepl-dict-get dict "completions")))

(defun cider--middleware-at-least-p (version &optional repl)
  "Return non-nil when REPL runs cider-nrepl VERSION or a newer one.
REPL defaults to the current one.  A server without cider-nrepl, and one
whose version can't be read, count as older."
  (when-let* ((repl (or repl (cider-current-repl)))
              (running (nrepl-dict-get (nrepl-aux-info "cider-version" repl)
                                       "version-string")))
    (ignore-errors (version<= version running))))

(defun cider--complete-extra-metadata ()
  "The metadata to ask `cider/complete' for with each candidate.
A cider-nrepl older than 0.65 fails to answer when asked for the
deprecated flag of a var that has it."
  (if (cider--middleware-at-least-p "0.65.0-alpha1")
      '("arglists" "deprecated")
    '("arglists")))

(defun cider-sync-request:complete (prefix context)
  "Return a list of completions for PREFIX using nREPL's \"complete\" op.
CONTEXT represents a completion context for compliment."
  (when-let* ((dict (thread-first `("op" "cider/complete"
                                    "ns" ,(cider-current-ns)
                                    "prefix" ,prefix
                                    "context" ,context
                                    "sort-order" "by-name"
                                    "extra-metadata" ,(cider--complete-extra-metadata)
                                    ,@(when cider-enhanced-cljs-completion-p '("enhanced-cljs-completion?" "t")))
                                  (cider-nrepl-sync-request :connection (cider-current-repl)
                                                           :abort-on-input 'abort-on-input))))
    (nrepl-dict-get dict "completions")))

(defun cider-sync-request:complete-flush-caches ()
  "Send \"complete-flush-caches\" op to flush Compliment's caches."
  (cider-nrepl-sync-request (list "op" "cider/complete-flush-caches"
                                 "session" (cider-nrepl-eval-session))
                           :abort-on-input 'abort-on-input))

(cl-defun cider-info-request (&key sym class member context keys)
  "Send \"info\" op with parameters SYM or CLASS and MEMBER, honor CONTEXT.
KEYS is a list of the keys to ask for of the info, instead of all of it.

This is the keyword-argument form; `cider-sync-request:info' is the legacy
positional shim retained for backward compatibility."
  (let* ((req
          `("op" "cider/info"
            "ns" ,(cider-current-ns)
            ,@(when sym `("sym" ,sym))
            ,@(when class `("class" ,class))
            ,@(when member `("member" ,member))
            ,@(when context `("context" ,context))
            ,@(when keys `("keys" ,keys))
            ,@(when cider-download-java-sources `("download-sources-jar" "1"))))
         (callback
          (lambda (resp)
            (let ((status (nrepl-dict-get resp "status"))
                  (coords (nrepl-dict-get resp "coords")))
              (when (member "download-sources-jar" status)
                (message "Local source not found, downloading Java sources for artifact %s/%s %s..."
                         (nrepl-dict-get coords "group")
                         (nrepl-dict-get coords "artifact")
                         (nrepl-dict-get coords "version"))))))
         (var-info
          (cider-nrepl-sync-request req :connection (cider-current-repl) :callback callback)))
    (if (member "no-info" (nrepl-dict-get var-info "status"))
        nil
      var-info)))

(defun cider-sync-request:info (symbol &optional class member context)
  "Send \"info\" op with parameters SYMBOL or CLASS and MEMBER, honor CONTEXT.

This positional form is kept for backward compatibility; new code should
prefer the keyword-argument `cider-info-request'."
  (cider-info-request :sym symbol :class class :member member :context context))

(defun cider-sync-request:lookup (symbol &optional lookup-fn abort-on-input)
  "Send \"lookup\" op request with parameters SYMBOL and LOOKUP-FN.
With ABORT-ON-INPUT non-nil, give up and return nil as soon as there is
user input."
  (let ((var-info (thread-first `("op" "lookup"
                                  "ns" ,(cider-current-ns)
                                  ,@(when symbol `("sym" ,symbol))
                                  ,@(when lookup-fn `("lookup-fn" ,lookup-fn)))
                                (cider-nrepl-sync-request :connection (cider-current-repl)
                                                          :abort-on-input abort-on-input))))
    (if (member "lookup-error" (nrepl-dict-get var-info "status"))
        nil
      (nrepl-dict-get var-info "info"))))

(cl-defun cider-eldoc-request (&key sym class member context)
  "Send \"eldoc\" op with parameters SYM or CLASS and MEMBER, honor CONTEXT.

This is the keyword-argument form; `cider-sync-request:eldoc' is the legacy
positional shim retained for backward compatibility."
  (when-let* ((eldoc (thread-first `("op" "cider/eldoc"
                                     "ns" ,(cider-current-ns)
                                     ,@(when sym `("sym" ,sym))
                                     ,@(when class `("class" ,class))
                                     ,@(when member `("member" ,member))
                                     ,@(when context `("context" ,context)))
                                   (cider-nrepl-sync-request :connection (cider-current-repl)
                                                            :abort-on-input 'abort-on-input))))
    (if (member "no-eldoc" (nrepl-dict-get eldoc "status"))
        nil
      eldoc)))

(defun cider-sync-request:eldoc (symbol &optional class member context)
  "Send \"eldoc\" op with parameters SYMBOL or CLASS and MEMBER, honor CONTEXT.

This positional form is kept for backward compatibility; new code should
prefer the keyword-argument `cider-eldoc-request'."
  (cider-eldoc-request :sym symbol :class class :member member :context context))

(defun cider-sync-request:spec-list (&optional filter-regex)
  "Get a list of the available specs in the registry.
Optional argument FILTER-REGEX filters specs.  By default, all specs are
returned."
  (setq filter-regex (or filter-regex ""))
  (thread-first `("op" "cider/spec-list"
                  "filter-regex" ,filter-regex
                  "ns" ,(cider-current-ns))
                (cider-nrepl-sync-request)
                (nrepl-dict-get "spec-list")))

(defun cider-sync-request:spec-form (spec)
  "Get SPEC's form from registry."
  (thread-first `("op" "cider/spec-form"
                  "spec-name" ,spec
                  "ns" ,(cider-current-ns))
                (cider-nrepl-sync-request)
                (nrepl-dict-get "spec-form")))

(defun cider-sync-request:spec-example (spec)
  "Get an example for SPEC."
  (thread-first `("op" "cider/spec-example"
                  "spec-name" ,spec)
                (cider-nrepl-sync-request)
                (nrepl-dict-get "spec-example")))

(defun cider-sync-request:ns-list ()
  "Get a list of the available namespaces."
  (thread-first `("op" "cider/ns-list"
                  "exclude-regexps" ,cider-filtered-namespaces-regexps)
                (cider-nrepl-sync-request)
                (nrepl-dict-get "ns-list")))

(defun cider-sync-request:ns-vars (ns)
  "Get a list of the vars in NS."
  (thread-first `("op" "cider/ns-vars"
                  "ns" ,ns)
                (cider-nrepl-sync-request)
                (nrepl-dict-get "ns-vars")))

(defun cider-sync-request:ns-path (ns &optional favor-url)
  "Get the path to the file containing NS, FAVOR-URL if specified.

FAVOR-URL ensures a Java URL is returned.

* This always is the case if the underlying runtime is JVM Clojure.
* For ClojureScript, the default is a resource name.
  * This often cannot be open by `cider-find-file'
    (unless there was already a buffer opening that file)

Generally, you always want to FAVOR-URL.
The option is kept for backwards compatibility.

Note that even when favoring a url, the url itself might be nil,
in which case we'll fall back to the resource name."
  (unless ns
    (error "No ns provided"))
  (let ((response (cider-nrepl-sync-request `("op" "cider/ns-path"
                                                   "ns" ,ns))))
    ;; Babashka answers with empty strings for a namespace it can't place.
    (nrepl-dbind-response response (path url)
      (let ((path (and path (not (string-empty-p path)) path))
            (url (and url (not (string-empty-p url)) url)))
        (if (and favor-url url)
            url
          path)))))

(defun cider-sync-request:ns-vars-with-meta (ns &optional all)
  "Get a map of the public vars in NS to their metadata information.
With ALL non-nil, get the private vars of NS too.  A cider-nrepl older than
0.66 doesn't say which of them are private."
  (thread-first `("op" "cider/ns-vars-with-meta"
                  "ns" ,ns
                  ,@(when all `("var-query" ,(nrepl-dict "private?" "t"))))
                (cider-nrepl-sync-request)
                (nrepl-dict-get "ns-vars-with-meta")))

(defun cider-sync-request:private-ns-vars-with-meta (ns)
  "Get a map of the private vars in NS to their metadata information."
  (thread-first `("op" "cider/ns-vars-with-meta"
                  "ns" ,ns
                  "var-query" ,(nrepl-dict "private?" "t"
                                           "include-meta-key" '("private")))
                (cider-nrepl-sync-request)
                (nrepl-dict-get "ns-vars-with-meta")))

(defun cider-sync-request:ns-load-all ()
  "Load all project namespaces."
  (thread-first '("op" "cider/ns-load-all")
                (cider-nrepl-sync-request)
                (nrepl-dict-get "loaded-ns")))

(defun cider-sync-request:resolve-missing (symbol &optional ns)
  "Return what could provide SYMBOL, as written in the code of NS.
That's a list of dicts, each with the \"name\" of a namespace or class
and its \"type\": \"ns\" or \"macro\" for a namespace to require,
\"class\" for a class to import, and \"type\" for a class made by
`deftype' or `defrecord', which also has the \"ns\" defining it."
  (let ((repl (cider-current-repl 'infer 'ensure)))
    ;; No falling back to the unprefixed op: refactor-nrepl has a
    ;; `resolve-missing' that answers in another format.
    (let ((op "cider/resolve-missing"))
      (unless (nrepl-op-supported-p op repl)
        (cider--op-unsupported-error op repl)))
    (let ((response (cider-nrepl-sync-request `("op" "cider/resolve-missing"
                                                "symbol" ,symbol
                                                "ns" ,ns)
                                              :connection repl)))
      ;; Not the same as finding nothing.
      (when (member "cider/resolve-missing-error" (nrepl-dict-get response "status"))
        (error "Looking up %s failed: %s" symbol (nrepl-dict-get response "ex")))
      (nrepl-dict-get response "candidates"))))

(defun cider-sync-request:resolve-alias (alias &optional ns platform preferred)
  "Return the namespaces ALIAS could stand for in NS.
PLATFORM is \"clj\" (the default), \"cljs\", or \"cljc\", where a
namespace has to work for both.  PREFERRED is a list of namespaces to
offer when the project's source files don't use ALIAS.  The result is a
list of dicts, each with the \"ns\" as written in a libspec and its
\"source\": \"project\", with the \"count\" of the files giving it
ALIAS, \"preferred\" or \"suggested\".  Typing aborts the request,
which then finds nothing."
  (let ((response (cider-nrepl-sync-request `("op" "cider/resolve-alias"
                                              "alias" ,alias
                                              "ns" ,ns
                                              "platform" ,platform
                                              "preferred" ,preferred)
                                            :abort-on-input 'abort-on-input)))
    ;; Not the same as finding nothing.
    (when (member "cider/resolve-alias-error" (nrepl-dict-get response "status"))
      (error "Looking up %s failed: %s" alias (nrepl-dict-get response "ex")))
    (nrepl-dict-get response "candidates")))

(defun cider-sync-request:clean-ns (code &optional line platform)
  "Return what the ns form at the start of CODE has that CODE doesn't use.
LINE is the line CODE starts on, and PLATFORM is \"clj\", \"cljs\", or
\"cljc\" for both.  The result is a dict with the \"libspecs\" and the
\"imports\" that can go, as the cider/clean-ns op describes them.
Signal a `user-error' when CODE doesn't read."
  (let ((repl (cider-current-repl 'infer 'ensure)))
    ;; No falling back to the unprefixed op: refactor-nrepl has a
    ;; `clean-ns' that answers in another format.
    (let ((op "cider/clean-ns"))
      (unless (nrepl-op-supported-p op repl)
        (cider--op-unsupported-error op repl)))
    (let ((response (cider-nrepl-sync-request `("op" "cider/clean-ns"
                                                "code" ,code
                                                "line" ,line
                                                "platform" ,platform)
                                              :connection repl)))
      (when (member "cider/clean-ns-error" (nrepl-dict-get response "status"))
        (let ((err (or (nrepl-dict-get response "error")
                       (nrepl-dict-get response "ex")))
              (err-line (nrepl-dict-get response "line")))
          (if err-line
              (user-error "Unreadable code at line %s: %s" err-line err)
            (user-error "Cleaning the ns form failed: %s" err))))
      response)))

(defun cider-sync-request:resource (name)
  "Perform nREPL \"resource\" op with resource name NAME."
  (thread-first `("op" "cider/resource"
                  "name" ,name)
                (cider-nrepl-sync-request)
                (nrepl-dict-get "resource-path")))

(defun cider-sync-request:resources-list ()
  "Return a list of all resources on the classpath.
The result entries are relative to the classpath."
  (when-let* ((resources (thread-first '("op" "cider/resources-list")
                                       (cider-nrepl-sync-request)
                                       (nrepl-dict-get "resources-list"))))
    (seq-map (lambda (resource) (nrepl-dict-get resource "relpath")) resources)))

(defun cider--sync-request-ns-sym (op ns sym)
  "Send the ns/sym request OP for NS and SYM and return its like-named result.
OP is the bare op name (without the \"cider/\" prefix), which is also the key
the result is stored under."
  (thread-first `("op" ,(concat "cider/" op)
                  "ns" ,ns
                  "sym" ,sym)
                (cider-nrepl-sync-request)
                (nrepl-dict-get op)))

(defun cider-sync-request:fn-refs (ns sym)
  "Return a list of functions that reference the function identified by NS and SYM."
  (cider--sync-request-ns-sym "fn-refs" ns sym))

(defun cider-sync-request:fn-deps (ns sym)
  "Return a list of function deps for the function identified by NS and SYM."
  (cider--sync-request-ns-sym "fn-deps" ns sym))

(defun cider-sync-request:who-implements (ns sym)
  "Return the implementations of the protocol or multimethod NS and SYM.
The result is a dict with a \"kind\" of \"protocol\", \"multimethod\" or
\"other\"; for a protocol an \"impls\" list, for a multimethod a
\"dispatch-values\" list."
  (cider--sync-request-ns-sym "who-implements" ns sym))

(defun cider-sync-request:type-protocols (ns sym)
  "Return the protocols implemented by the type NS and SYM.
Each is a dict with a \"name\" and source location."
  (cider--sync-request-ns-sym "type-protocols" ns sym))

(defun cider-sync-request:protocols-with-method (method)
  "Return the protocols declaring a method named METHOD.
Each is a dict with a \"name\" and source location."
  (thread-first `("op" "cider/protocols-with-method"
                  "method" ,method)
                (cider-nrepl-sync-request)
                (nrepl-dict-get "protocols-with-method")))

(defun cider-sync-request:format-code (code &optional format-options)
  "Perform nREPL \"format-code\" op with CODE.
FORMAT-OPTIONS is an optional configuration map for cljfmt."
  (let* ((request `("op" "cider/format-code"
                    "options" ,(cider--nrepl-format-code-request-options format-options)
                    "code" ,code))
         (response (cider-nrepl-sync-request request))
         (err (nrepl-dict-get response "err")))
    (when err
      ;; err will be a stacktrace with a first line that looks like:
      ;; "clojure.lang.ExceptionInfo: Unmatched delimiter ]"
      (error (car (split-string err "\n"))))
    (nrepl-dict-get response "formatted-code")))

(defun cider-sync-request:format-edn (edn right-margin)
  "Perform \"format-edn\" op with EDN and RIGHT-MARGIN."
  (let* ((request `("op" "cider/format-edn"
                    "edn" ,edn
                    ,@(cider--nrepl-print-request-plist right-margin)))
         (response (cider-nrepl-sync-request request))
         (err (nrepl-dict-get response "err")))
    (when err
      ;; err will be a stacktrace with a first line that looks like:
      ;; "clojure.lang.ExceptionInfo: Unmatched delimiter ]"
      (error (car (split-string err "\n"))))
    (nrepl-dict-get response "formatted-edn")))

;;; Dealing with input
(defcustom cider-stdin-source 'auto
  "Where to type the input that an evaluation reads from its standard input.
The value is one of:

`auto'        the REPL buffer when the evaluation was sent from it, the
              minibuffer otherwise.
`minibuffer'  always the minibuffer.
`repl'        always the REPL buffer, which is popped up for an evaluation
              sent from elsewhere.

In the REPL buffer the input is typed after the output of the evaluation,
with `cider-repl-stdin-mode' on for as long as the evaluation runs.  An
evaluation that a command waits on always reads at the minibuffer, as Emacs
is busy until it's done."
  :type '(choice (const :tag "The REPL for its own evaluations, else the minibuffer" auto)
                 (const :tag "The minibuffer" minibuffer)
                 (const :tag "The REPL buffer" repl))
  :group 'cider
  :package-version '(cider . "2.1.0"))

(declare-function cider-repl-read-stdin "cider-repl")

(defun cider-need-input--in-repl-p (buffer repl id)
  "Whether the input for request ID, sent from BUFFER, is to be read in REPL.
See `cider-stdin-source'."
  (and id
       (buffer-live-p repl)
       (not nrepl-sync-request-needs-input)
       (pcase cider-stdin-source
         ('repl t)
         ('auto (eq buffer repl)))))

(defun cider-stdin-handler (&optional _buffer)
  "Make a stdin response handler for _BUFFER.
Intentionally swallows value/out/err so the response is consumed without
side effects; only the global handlers fire (need-input, eval-error, ...)."
  (cider-make-eval-handler :buffer (current-buffer)))

(defun cider-need-input--prompt (repl)
  "Return the stdin minibuffer prompt for REPL.
When the session has more than one connection, name REPL so it's clear which
evaluation is waiting for input."
  (let ((keys "C-c C-d EOF, C-c C-f file, C-c C-e buffer, C-g cancel"))
    (if (and (bufferp repl) (cdr (cider-repls)))
        (format "Stdin for %s (%s): " (buffer-name repl) keys)
      (format "Stdin (%s): " keys))))

(defvar cider-stdin-history nil
  "History of the lines typed at the stdin minibuffer prompt.")

(defvar cider-need-input--action nil
  "What to do in place of sending the line typed at the stdin prompt.
The commands of the prompt set it before they exit the minibuffer:
`eof' ends the input, `edit' opens the buffer to write the input in, and
\(file . EOF) asks for a file to send, followed by the end of the input
when EOF is non-nil.  `cider-need-input--at-minibuffer' binds it.")

(defun cider-need-input--exit (action)
  "Leave the stdin prompt to do ACTION, see `cider-need-input--action'."
  (setq cider-need-input--action action)
  (exit-minibuffer))

(defun cider-need-input-send-eof ()
  "End the current stdin read by sending end-of-input to the evaluation.
Bound in the stdin minibuffer prompt (see `cider-need-input'); the empty
string CIDER sends is what nREPL turns into EOF, so `read-line' returns nil,
`slurp' completes, and read loops terminate - which pressing \\`RET' (an empty
line) does not do."
  (interactive)
  (cider-need-input--exit 'eof))

(defun cider-need-input-send-file (&optional eof)
  "Leave the stdin prompt to send the contents of a file to the evaluation.
With the prefix argument EOF the end of the input follows them."
  (interactive "P")
  (cider-need-input--exit (cons 'file eof)))

(defun cider-need-input-edit ()
  "Leave the stdin prompt to write the input in a buffer of its own.
See `cider-stdin-edit'."
  (interactive)
  (when nrepl-sync-request-needs-input
    (user-error "A command is waiting for this evaluation, so its input can't be written in a buffer"))
  (cider-need-input--exit 'edit))

(defun cider-stdin-send (repl text &optional eof)
  "Send TEXT to the standard input of the evaluations on REPL.
Follow it with the end of the input when EOF is non-nil.  An empty TEXT
isn't sent, as an empty string is what nREPL takes for the end of the input."
  (unless (string-empty-p text)
    (nrepl-request:stdin text (cider-stdin-handler) repl))
  (when eof
    (nrepl-request:stdin "" (cider-stdin-handler) repl)))

(defun cider-stdin--whole-lines (text)
  "Return TEXT with a newline at its end, if it's not empty.
A last line without one isn't read by `read-line' until more input comes.
The end of the input does end such a line, but then it isn't seen by the
next read, which waits for input again."
  (if (or (string-empty-p text) (string-suffix-p "\n" text))
      text
    (concat text "\n")))

(defun cider-stdin--request-pending-p (repl id)
  "Whether the request ID is still pending on REPL.
A nil ID stands for a request that isn't known, which counts as pending,
as does any request on a buffer that keeps no track of them."
  (or (null id)
      (and (buffer-live-p repl)
           (let ((pending (buffer-local-value 'nrepl-pending-requests repl)))
             (or (not (hash-table-p pending))
                 (gethash id pending))))))

(defun cider-stdin--ensure-pending (repl id)
  "Signal a `user-error' unless the evaluation ID still runs on REPL.
Input sent after it's done would be read by the next evaluation that reads."
  (unless (cider-stdin--request-pending-p repl id)
    (user-error "The evaluation that was reading input is done")))

(defun cider-stdin-send-file (repl &optional eof id)
  "Read a file name and send the file's contents to the standard input of REPL.
A newline is added to contents that don't end in one.  Follow them with the
end of the input when EOF is non-nil.  When ID is non-nil it's the
evaluation that reads the input, and nothing is sent if it's done by the
time the file is chosen."
  ;; With the directory as the default, a bare RET doesn't pick the file of
  ;; the current buffer.
  (let ((file (read-file-name (if eof
                                  "Send as the whole input: "
                                "Send as input: ")
                              nil default-directory t)))
    (unless (file-regular-p file)
      (user-error "%s is not a file" (abbreviate-file-name file)))
    (let ((text (with-temp-buffer
                  (insert-file-contents file)
                  (buffer-string))))
      (when (and (string-empty-p text) (not eof))
        (user-error "%s is empty" (abbreviate-file-name file)))
      (cider-stdin--ensure-pending repl id)
      (cider-stdin-send repl (cider-stdin--whole-lines text) eof)
      (message "Sent %s to the evaluation%s"
               (abbreviate-file-name file)
               (if eof ", and the end of the input" "")))))

;;;; Writing the input in a buffer

(defvar-local cider-stdin-edit--repl nil
  "The REPL whose evaluation the input in this buffer is for.")

(defvar-local cider-stdin-edit--request-id nil
  "The id of the evaluation that the input in this buffer is for, if known.")

(defvar-local cider-stdin-edit--interrupt-on-cancel nil
  "Whether to interrupt the evaluation when the input isn't sent.")

;; The buffer is text, so the user may well switch it to another major mode.
(dolist (var '(cider-stdin-edit--repl
               cider-stdin-edit--request-id
               cider-stdin-edit--interrupt-on-cancel))
  (put var 'permanent-local t))

(defvar cider-stdin-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'cider-stdin-edit-send)
    (define-key map (kbd "C-c C-k") #'cider-stdin-edit-cancel)
    map)
  "Keymap of `cider-stdin-edit-mode'.")

(define-derived-mode cider-stdin-edit-mode text-mode "Stdin"
  "Major mode for writing the input of an evaluation that reads it.

\\{cider-stdin-edit-mode-map}"
  (setq header-line-format
        (substitute-command-keys
         "\\[cider-stdin-edit-send] sends this input, \\[universal-argument] \\[cider-stdin-edit-send] ends the input after it, \\[cider-stdin-edit-cancel] cancels")))

(defun cider-stdin-edit--abandon ()
  "Interrupt the evaluation that waits for the input of this buffer.
That's done only for an evaluation with no other place to type its input in."
  (let ((repl cider-stdin-edit--repl)
        (id cider-stdin-edit--request-id))
    (when (and cider-stdin-edit--interrupt-on-cancel
               id
               (cider-stdin--request-pending-p repl id))
      (nrepl-request:interrupt id (cider-interrupt-handler repl) repl))
    (setq cider-stdin-edit--interrupt-on-cancel nil)))

(put 'cider-stdin-edit--abandon 'permanent-local-hook t)

(defun cider-stdin-edit (repl &optional request-id interrupt-on-cancel)
  "Pop up a buffer to write the input of an evaluation on REPL in.
The buffer keeps what was sent from it the last time, so that it can be
changed and sent again.  An evaluation that the buffer was still the only
place to give input to is interrupted, as with `cider-stdin-edit-cancel'.
REQUEST-ID is the id of the evaluation, if known.
When INTERRUPT-ON-CANCEL is non-nil, cancelling or killing the buffer
interrupts that evaluation, which is for an evaluation with no other place
to type its input in."
  (pop-to-buffer (get-buffer-create "*cider-stdin*"))
  (unless (derived-mode-p 'cider-stdin-edit-mode)
    (cider-stdin-edit-mode))
  ;; An evaluation that still waits for this buffer would be left with no
  ;; way to get its input.
  (unless (and (eq repl cider-stdin-edit--repl)
               (equal request-id cider-stdin-edit--request-id))
    (cider-stdin-edit--abandon))
  (add-hook 'kill-buffer-hook #'cider-stdin-edit--abandon nil t)
  (setq cider-stdin-edit--repl repl
        cider-stdin-edit--request-id request-id
        cider-stdin-edit--interrupt-on-cancel interrupt-on-cancel))

(defun cider-stdin-edit-send (&optional eof)
  "Send the text of this buffer to the evaluation that reads input.
A newline is added to text that doesn't end in one, so that the last line
is read too.  With the prefix argument EOF the end of the input follows the
text."
  (interactive "P")
  (unless (buffer-live-p cider-stdin-edit--repl)
    (user-error "The REPL this input was for is gone"))
  (when (and (= (buffer-size) 0) (not eof))
    (user-error "There's nothing to send"))
  (cider-stdin--ensure-pending cider-stdin-edit--repl cider-stdin-edit--request-id)
  (cider-stdin-send cider-stdin-edit--repl
                    (cider-stdin--whole-lines (buffer-string))
                    eof)
  (setq cider-stdin-edit--interrupt-on-cancel nil)
  (quit-window))

(defun cider-stdin-edit-cancel ()
  "Leave this buffer without sending its text.
Interrupt the evaluation if it has no other place to type its input in."
  (interactive)
  (cider-stdin-edit--abandon)
  (quit-window))

(defun cider--connection-for-session (session)
  "Return the connection buffer whose nREPL SESSION matches, or nil.
Matches the main or the tooling session, so stdin and interrupts can be
routed to the exact connection that requested input rather than whichever
one `cider-current-repl' happens to resolve to."
  (when session
    (seq-find (lambda (buf)
                (and (buffer-live-p buf)
                     (or (equal session (buffer-local-value 'nrepl-session buf))
                         (equal session (buffer-local-value 'nrepl-tooling-session buf)))))
              (buffer-list))))

(defun cider-need-input--send-file (repl eof id)
  "Send a file to the evaluation ID on REPL, and the end of the input if EOF.
Return non-nil if it was sent.  Quitting the file prompt or picking
something that can't be sent returns nil, to go back to the stdin prompt."
  (condition-case err
      (progn (cider-stdin-send-file repl eof id) t)
    (quit nil)
    ((file-error user-error)
     (message "%s" (error-message-string err))
     (sit-for 1.5)
     nil)))

(defun cider-need-input--at-minibuffer (buffer repl id)
  "Read a line at the minibuffer and send it to the evaluation ID on REPL.
BUFFER is the one that the evaluation was sent from.  The prompt has keys to
end the input, to send a file and to write the input in a buffer instead.
Quitting interrupts the evaluation, or all of those pending on REPL when ID
is nil."
  (let ((map (make-sparse-keymap))
        done)
    (set-keymap-parent map minibuffer-local-map)
    (define-key map (kbd "C-c C-c") #'abort-recursive-edit)
    (define-key map (kbd "C-c C-d") #'cider-need-input-send-eof)
    (define-key map (kbd "C-c C-f") #'cider-need-input-send-file)
    (define-key map (kbd "C-c C-e") #'cider-need-input-edit)
    (condition-case nil
        ;; The evaluation can be over by the time a file prompt is left.
        (while (and (not done) (cider-stdin--request-pending-p repl id))
          (let* ((cider-need-input--action nil)
                 (input (read-from-minibuffer (cider-need-input--prompt repl) nil map
                                              nil 'cider-stdin-history)))
            (setq done
                  (pcase cider-need-input--action
                    ('eof (cider-stdin-send repl "" t) t)
                    ('edit (cider-stdin-edit repl id t) t)
                    (`(file . ,eof) (cider-need-input--send-file repl eof id))
                    (_ (nrepl-request:stdin (concat input "\n")
                                            (cider-stdin-handler buffer)
                                            repl)
                       t)))))
      (quit
       (when (buffer-live-p repl)
         (if id
             (nrepl-request:interrupt id (cider-interrupt-handler repl) repl)
           (cider-interrupt-repl repl)))))))

(defun cider-need-input (buffer &optional response)
  "Handle a need-input request from BUFFER.
Have the input typed in the REPL buffer when `cider-stdin-source' says so.
Otherwise read a line at the minibuffer and send it to the blocked evaluation.
Cancelling the prompt interrupts that evaluation instead: the previous
behavior sent nil, which bencodes to an empty list rather than a string - a
type-incorrect `stdin' op that nREPL treated as EOF, so cancelling silently
ended the read and let the evaluation continue instead of cancelling it.

RESPONSE is the nREPL need-input response (the message whose status is
\"need-input\").  When given, its `session' selects the exact connection to
answer (important with several connections) and its `id' lets a cancel
interrupt just the blocked evaluation.  Without it, both fall back to
`cider-current-repl' and a connection-wide interrupt.

At the prompt, \\`RET' sends the line, `cider-need-input-send-eof' sends
end-of-input, `cider-need-input-send-file' sends a file,
`cider-need-input-edit' opens a buffer to write the input in, and
cancelling (quit) interrupts the evaluation."
  (with-current-buffer buffer
    (let* ((session (and response (nrepl-dict-get response "session")))
           (id (and response (nrepl-dict-get response "id")))
           (repl (or (cider--connection-for-session session)
                     (cider-current-repl))))
      (if (cider-need-input--in-repl-p buffer repl id)
          (cider-repl-read-stdin repl id (not (eq buffer repl)))
        (cider-need-input--at-minibuffer buffer repl id)))))

(provide 'cider-client)

;;; cider-client.el ends here
