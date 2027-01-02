;;; cider-eval-fallbacks.el --- Stand-ins for cider-nrepl ops, done with eval  -*- lexical-binding: t; -*-

;; Copyright © 2026 Bozhidar Batsov and CIDER contributors

;; Author: Bozhidar Batsov <bozhidar@batsov.dev>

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

;; Some of what cider-nrepl's ops do can be done, more crudely, with a plain
;; evaluation.  An eval fallback registered for an op makes CIDER's request
;; functions (`cider-nrepl-sync-request' and `cider-nrepl-send-request') use
;; such an evaluation when the server lacks the op, and hand its result to
;; the caller in the shape of the op's response.  Most callers don't have to
;; know which of the two they got.  The server state is the exception: the
;; middleware pushes it, so its fallback is asked for explicitly, and takes
;; arguments the op doesn't.
;;
;; A fallback is a function that takes the request and returns Clojure code.
;; The code evaluates to a string holding the response: an nREPL dict in its
;; Emacs Lisp printed form, put together with the helpers of
;; `cider--eval-fallback-prelude'.  It runs in the tooling session, and in
;; its default namespace unless the fallback asks for the one of the request.
;;
;; The code is tried on any server that lacks the op, whatever it runs, so it
;; has to stick to what the Clojure dialects have in common:
;;
;; - no host interop, no exception handling, no dynamic var bindings
;; - no sets or keywords-with-defaults called as functions
;; - nothing printed with `pr' that Emacs has to read back as data
;; - a feature some dialects lack (`ns-unalias', clojure.pprint,
;;   clojure.walk/macroexpand-all) is looked up with `resolve' and done
;;   without when it's missing
;;
;; The first time a fallback fails on a connection it's given up on there,
;; and the op is reported as unsupported, as it would be with no fallback.
;; That's per op, so the code shouldn't fail because of the arguments of a
;; request: a namespace that isn't loaded gets an empty response, and a
;; missing feature is reported in the response.  Where the code can't help
;; failing (a macro that throws while expanding), the fallback is registered
;; as one that fails on its input, and is never given up on.
;;
;; The fallbacks are known to work on Clojure, nbb, Basilisp and let-go,
;; except for the lookup one on let-go, which can't resolve a symbol.
;; jank can't run the server state one yet, as it has no `ns-aliases'.
;; Scittle is untested.  A ClojureScript REPL hosted by a Clojure server
;; (shadow-cljs, figwheel) gets no fallbacks: the code would run in Clojure
;; there, and answer for the wrong runtime.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'nrepl-dict)
(require 'ansi-color)
(require 'cider-session)

(declare-function cider-nrepl-op-supported-p "cider-client")
(declare-function cider--op-unsupported-error "cider-client")
(declare-function cider-tooling-eval "cider-client")
(declare-function cider-sync-tooling-eval "cider-client")


;;; The convention

(defvar cider--eval-fallbacks (make-hash-table :test #'equal)
  "The eval fallbacks, as a map of an op to the function building its code.")

(defvar-local cider--failed-eval-fallbacks nil
  "The ops whose eval fallback failed on this connection.")

(defconst cider--eval-fallback-prelude
  "(let [q (fn [x] (pr-str (str x)))
      lst (fn [items] (str \"(\" (apply str (interpose \" \" items)) \")\"))
      dict (fn [items] (lst (cons \"dict\" items)))
      props (fn [m ks init]
              (reduce (fn [acc k]
                        (if-let [x (get m k)]
                          (conj acc (q (subs (str k) 1)) (q (pr-str x)))
                          acc))
                      init ks))]
  %s)"
  "The Clojure code an eval fallback's code runs in.
It provides q, which quotes a value as a string, and lst and dict, which
make a list and an nREPL dict out of items that are quoted already.  props
adds to the items init the entries of the map m under the keywords ks, each
as a name and the printed form of its value.")

(defun cider-register-eval-fallback (op function &rest props)
  "Register FUNCTION as the eval fallback of the nREPL OP.
FUNCTION takes the request, a plist, and returns the Clojure code to evaluate
when the server doesn't support OP.  The code evaluates to a string holding
the response dict; see `cider--eval-fallback-prelude' for the helpers it can
use.

PROPS is a plist saying how the code is run:

:in-ns           Evaluate the code in the \"ns\" of the request, instead of
                 the default namespace of the session.  Only for code that
                 needs it to read or resolve what the user wrote: a namespace
                 is free to shadow the core functions the code relies on.

:fails-on-input  The evaluation can fail because of what the request asks
                 for (a form that doesn't expand, say).  A failure is then
                 reported to the user as it is, and isn't held against the
                 fallback."
  (puthash op (cons function props) cider--eval-fallbacks))

(defun cider--eval-fallback-prop (op prop)
  "Return the value of PROP for the eval fallback of OP."
  (plist-get (cdr (gethash op cider--eval-fallbacks)) prop))

(defun cider-eval-fallback-p (op connection)
  "Return non-nil if OP is done with its eval fallback on CONNECTION.
That's the case when the server lacks OP, and OP has a fallback that hasn't
failed there.  A ClojureScript REPL hosted by a Clojure server never gets
one, as the code would be evaluated in Clojure."
  (and (gethash op cider--eval-fallbacks)
       (buffer-live-p connection)
       (not (cider-nrepl-op-supported-p op connection 'skip-ensure))
       (with-current-buffer connection
         (not (or (member op cider--failed-eval-fallbacks)
                  (and (eq cider-repl-type 'cljs)
                       (cider-runtime-clojure-p)))))))

(defun cider--eval-fallback-code (request connection)
  "Return the code to evaluate instead of sending REQUEST to CONNECTION.
Return nil if the op of REQUEST isn't done with an eval fallback there."
  (when-let* ((op (cider-plist-get request "op")))
    (when (cider-eval-fallback-p op connection)
      (format cider--eval-fallback-prelude
              (funcall (car (gethash op cider--eval-fallbacks)) request)))))

(defun cider--eval-fallback-ns (request)
  "Return the namespace to evaluate the eval fallback of REQUEST in, if any."
  (and (cider--eval-fallback-prop (cider-plist-get request "op") :in-ns)
       (cider-plist-get request "ns")))

(defun cider--eval-fallback-response (op connection response)
  "Return the response of OP that the eval RESPONSE from CONNECTION holds.
Return nil if RESPONSE holds none.  If it reports that the evaluation
failed, the eval fallback of OP is given up on for CONNECTION, unless that
can be put down to the request."
  (let* ((value (nrepl-dict-get response "value"))
         ;; The value is the printed form of a string, hence the two reads.
         (result (and value (ignore-errors (read (read value)))))
         (status (nrepl-dict-get response "status")))
    (cond
     ((nrepl-dict-p result) result)
     ((or (member "namespace-not-found" status)
          (cider--eval-fallback-prop op :fails-on-input))
      nil)
     ((or value
          (nrepl-dict-get response "ex")
          (member "eval-error" status)
          (member "error" status))
      (when (buffer-live-p connection)
        (with-current-buffer connection
          (cl-pushnew op cider--failed-eval-fallbacks :test #'equal)))
      nil))))

(defun cider--eval-fallback-sync-request (request code connection)
  "Evaluate CODE on CONNECTION and return it as the response to REQUEST.
Signal a `user-error' if the evaluation doesn't produce a response."
  (let* ((op (cider-plist-get request "op"))
         (response (cider-sync-tooling-eval code (cider--eval-fallback-ns request)
                                            connection)))
    (if-let* ((result (cider--eval-fallback-response op connection response)))
        (nrepl-dict-put result "status"
                        (append (nrepl-dict-get result "status") '("done")))
      (cond
       ((member "namespace-not-found" (nrepl-dict-get response "status"))
        (user-error "The namespace `%s' isn't loaded" (cider-plist-get request "ns")))
       ((cider--eval-fallback-prop op :fails-on-input)
        (user-error "%s" (if-let* ((err (nrepl-dict-get response "err")))
                             (string-trim (ansi-color-filter-apply err))
                           "The evaluation standing in for the nREPL op failed")))
       (t (cider--op-unsupported-error op connection))))))

(defun cider--eval-fallback-send-request (request code callback connection)
  "Evaluate CODE on CONNECTION and pass CALLBACK the responses to REQUEST.
Return the id of the sent message."
  (let ((op (cider-plist-get request "op")))
    (cider-tooling-eval
     code
     (lambda (response)
       (let ((result (cider--eval-fallback-response op connection response))
             (id (nrepl-dict-get response "id"))
             (status (nrepl-dict-get response "status")))
         (cond
          (result
           (nrepl-dict-put result "id" id)
           ;; Some servers send the value along with the final status.
           (when status
             (nrepl-dict-put result "status"
                             (append (nrepl-dict-get result "status") status)))
           (funcall callback result))
          ;; Errors and the final status go to the caller as they are.
          ((not (nrepl-dict-contains response "value"))
           (funcall callback response))
          (status
           (funcall callback (nrepl-dict "id" id "status" status))))))
     (cider--eval-fallback-ns request)
     connection)))

(defun cider--eval-fallback-strings (strings)
  "Return STRINGS, a list, as the text of a Clojure vector of strings."
  (format "[%s]" (mapconcat #'prin1-to-string strings " ")))


;;; Server state
;;
;; What the track-state middleware reports after every evaluation, for the
;; namespaces the request names and the ones they alias.  The functions
;; asking for it, and the limitations of this compared to the middleware,
;; are in cider-repl.el.

(defconst cider--eval-fallback-state-code
  "(let [core (some find-ns '[clojure.core basilisp.core])
      core-map (ns-map core)
      core-name (ns-name core)
      core? (fn [n] (= core-name (ns-name n)))
      ks [:deprecated :macro :test :indent :style/indent]
      index-of (fn [coll x] (first (keep-indexed (fn [i y] (when (= x y) i)) coll)))
      infer-indent (fn [sym m]
                     (let [arglists (:arglists m)
                           arglist (remove (fn [a] (or (= a '&env) (= a '&form))) (first arglists))
                           idx (partial index-of arglist)]
                       (when (and (= 1 (count arglists))
                                  (sequential? (first arglists))
                                  (not (re-find #\"^def\" (str sym))))
                         (or (idx '&)
                             (let [then (idx 'then) else (idx 'else)]
                               (when (and then else (= else (dec (count arglist))))
                                 then))
                             (some idx '[body forms clauses args body-expr fntail fn-tail])))))
      infer-indent? (fn [sym m]
                      (and (:macro m)
                           (not (contains? m :style/indent))
                           (not (contains? m :indent))
                           (not (:macro (meta (get core-map sym))))
                           (not (re-find #\"^(clojure[.]|cljs[.]|basilisp[.]core)\"
                                         (if-let [n (:ns m)] (str (ns-name n)) \"\")))))
      var-meta (fn [sym v]
                 (let [m (meta v)
                       indent (when (infer-indent? sym m) (infer-indent sym m))
                       m (if indent (assoc m :style/indent indent) m)
                       o (deref v)]
                   (dict (props m ks
                                (if (and (not (:macro m))
                                         (or (fn? o)
                                             (re-find #\"[Mm]ulti_?[Ff](n|unction)\" (str (type o)))))
                                  [(q \"fn\") (q \"true\")]
                                  [])))))
      state (fn [n]
              (dict [(q \"aliases\")
                     (dict (mapcat (fn [[a n]] [(q a) (q (ns-name n))]) (ns-aliases n)))
                     (q \"interns\")
                     (dict (reduce-kv (fn [acc s v]
                                        (if (and (var? v)
                                                 (or (core? n)
                                                     (not (identical? v (get core-map s)))))
                                          (conj acc (q s) (var-meta s v))
                                          acc))
                                      [] (ns-map n)))]))
      wanted (keep (comp find-ns symbol) %s)
      nss (reduce (fn [acc n] (assoc acc (ns-name n) n))
                  {} (concat wanted (mapcat (comp vals ns-aliases) wanted)))
      nss (vals (if %s (assoc nss core-name core) (dissoc nss core-name)))]
  (dict [(q \"changed-namespaces\")
         (dict (mapcat (fn [n] [(q (if (core? n) %s (ns-name n))) (state n)]) nss))]))"
  "Clojure code computing what the track-state middleware reports.
A format string taking a vector of namespace names, whether to include the
core namespace, and the name to report it under.  The response maps each of
those namespaces that's loaded, and each namespace they alias, to its
aliases and vars.  The core namespace goes by the name CIDER looks for it
under, whatever the dialect calls it.  Namespaces are told apart by name:
in Basilisp the one an alias points to isn't the object `find-ns' returns.

A macro without indentation metadata gets its indentation inferred from its
arglist, by the rules of `orchard.indent' that need nothing else: the
position of `&', of a `then' followed by a final `else', or of a parameter
named like a body.  The rules matching a macro's name against the ones in
clojure.core are left out, except that a macro named exactly like one there
gets nothing inferred - `clojure-mode' then indents it like its namesake.")

(defun cider--eval-fallback:get-state (request)
  "Return the code standing in for the cider/get-state REQUEST.
Unlike the op, which reports every namespace that changed, it wants to be
told what to report: the \"namespaces\" to look at, the name CIDER knows the
core namespace by as \"core-ns\", and \"skip-core\" to leave that one out."
  (format cider--eval-fallback-state-code
          (cider--eval-fallback-strings (cider-plist-get request "namespaces"))
          (if (cider-plist-get request "skip-core") "false" "true")
          (prin1-to-string (cider-plist-get request "core-ns"))))


;;; Macroexpansion

(defun cider--eval-fallback:macroexpand (request)
  "Return the code standing in for the cider/macroexpand REQUEST.
The expansion isn't tidied up the way the middleware does it: every symbol
is as the expander left it.  It's pretty-printed where the runtime has
clojure.pprint, and reported as failed where it lacks the expander.

The code runs in the namespace of the request, to read the form the way its
buffer would.  In a namespace that shadows the core functions the code uses
the expansion fails."
  (format "(do (require 'clojure.pprint) (require 'clojure.walk)
  (let [pp (resolve 'clojure.pprint/pprint)
        expand %s]
    (if expand
      (let [form (expand '%s)
            text (if pp (with-out-str (pp form)) (pr-str form))
            ;; The pretty-printer ends its output with a line break, which
            ;; is two characters on Windows with some runtimes.
            chop (fn [s c]
                   (let [end (dec (count s))]
                     (if (and (>= end 0) (= c (subs s end))) (subs s 0 end) s)))]
        (dict [(q \"expansion\") (q (chop (chop text \"\\n\") \"\\r\"))]))
      (dict [(q \"status\") (lst [(q \"macroexpand-error\")])]))))"
          (pcase (cider-plist-get request "expander")
            ("macroexpand-all" "(resolve 'clojure.walk/macroexpand-all)")
            ("macroexpand" "macroexpand")
            (_ "macroexpand-1"))
          (cider-plist-get request "code")))


;;; Undefining vars

(defun cider--eval-fallback:undef (request)
  "Return the code standing in for the cider/undef REQUEST.
A qualified symbol is removed from the namespace it names, by alias or in
full; an unqualified one from the namespace of the request, along with an
alias of that name."
  (let* ((ns (cider-plist-get request "ns"))
         (sym (cider-plist-get request "sym"))
         (slash (and (> (length sym) 1) (string-search "/" sym)))
         (qualifier (and slash (substring sym 0 slash)))
         (name (if slash (substring sym (1+ slash)) sym)))
    (format "(let [n (find-ns '%s)
      target %s
      unalias (resolve 'ns-unalias)]
  (when target (ns-unmap target '%s))
  (when (and n unalias %s) (unalias n '%s))
  (dict [(q \"undef\") (q %S)]))"
            ns
            (if qualifier
                (format "(when n (or (get (ns-aliases n) '%s) (find-ns '%s)))"
                        qualifier qualifier)
              "n")
            name
            (if qualifier "false" "true")
            name
            sym)))

(defun cider--eval-fallback:undef-all (request)
  "Return the code standing in for the cider/undef-all REQUEST.
Only the vars and the aliases of the namespace go, not what it refers to."
  (let ((ns (cider-plist-get request "ns")))
    (format "(let [n (find-ns '%s)
      unalias (resolve 'ns-unalias)]
  (when n
    (doseq [s (keys (ns-interns n))] (ns-unmap n s))
    (when unalias (doseq [a (keys (ns-aliases n))] (unalias n a))))
  (dict [(q \"undef-all\") (q '%s)]))"
            ns ns)))


;;; Namespaces and their vars

(defun cider--eval-fallback:ns-list (request)
  "Return the code standing in for the cider/ns-list REQUEST."
  (format "(let [excluded %s]
  (dict [(q \"ns-list\")
         (lst (map q (sort (remove (fn [n] (some (fn [r] (re-find (re-pattern r) n)) excluded))
                                   (map (comp str ns-name) (all-ns))))))]))"
          (cider--eval-fallback-strings (cider-plist-get request "exclude-regexps"))))

(defun cider--eval-fallback:ns-vars (request)
  "Return the code standing in for the cider/ns-vars REQUEST."
  (format "(let [n (find-ns '%s)]
  (dict [(q \"ns-vars\") (lst (map q (sort (map str (keys (if n (ns-publics n) {}))))))]))"
          (cider-plist-get request "ns")))

(defun cider--eval-fallback:ns-path (request)
  "Return the code standing in for the cider/ns-path REQUEST.
A namespace doesn't know its file, so this is the file of the first of its
vars that has one, leaving out the stand-ins runtimes use for code that
came from a REPL.  Where the file is relative to the classpath and the
runtime can tell where that leads, it's given as a url, like the op does."
  (format "(let [n (find-ns '%s)
      file (when n
             (some (fn [v]
                     (let [f (:file (meta v))]
                       (when (and (string? f)
                                  (not= f \"NO_SOURCE_PATH\")
                                  (re-find #\"^[^<*]\" f))
                         f)))
                   (vals (ns-interns n))))
      resource (resolve 'clojure.java.io/resource)
      path (when file (if-let [u (when resource (resource file))] (str u) file))]
  (dict (if path [(q \"path\") (q path) (q \"url\") (q path)] [])))"
          (cider-plist-get request "ns")))

(defun cider--eval-fallback:ns-vars-with-meta (request)
  "Return the code standing in for the cider/ns-vars-with-meta REQUEST.
Of the var queries the op takes it knows a single one: any \"var-query\"
means the private vars, and none the public ones."
  (format "(let [n (find-ns '%s)
      publics (if n (ns-publics n) {})
      vars (if %s
             (remove (fn [[s v]] (contains? publics s)) (if n (ns-interns n) {}))
             publics)]
  (dict [(q \"ns-vars-with-meta\")
         (dict (mapcat (fn [[s v]]
                         [(q s) (dict (props (meta v) [:arglists :doc :macro :test] []))])
                       vars))]))"
          (cider-plist-get request "ns")
          (if (cider-plist-get request "var-query") "true" "false")))


;;; Looking a symbol up
;;
;; What the lookup op of nREPL reports for a var: enough for its
;; documentation, its eldoc and for jumping to its definition.

(defun cider--eval-fallback:lookup (request)
  "Return the code standing in for the lookup REQUEST.
The symbol is resolved in the namespace of the request, or in the one of
the session when that isn't loaded, and only a var is reported: a special
form or a class gets an empty response.  The symbol is passed as a string,
as what's at point needn't be something the reader takes.  One that looks
like a class is left alone, as resolving it fails in some dialects when
there's no such class.  The parameters that Basilisp lists for every macro
are left out of its arglists."
  (format "(let [sym (symbol %S)
      n (or (find-ns (symbol %S)) *ns*)
      v (when (or (namespace sym) (not (re-find #\"[.]\" (name sym))))
          (ns-resolve n sym))
      m (when (var? v) (meta v))
      implicit? (fn [x] (or (= x '&env) (= x '&form)))
      arglist (fn [a] (if (sequential? a) (vec (remove implicit? a)) a))]
  (dict (if m
          [(q \"info\")
           (dict (reduce (fn [acc [k x]] (if (nil? x)
                                            acc
                                            (conj acc (q k) (if (integer? x) (str x) (q x)))))
                         []
                         [[\"ns\" (when-let [vn (:ns m)] (if (symbol? vn) vn (ns-name vn)))]
                          [\"name\" (:name m)]
                          [\"arglists-str\" (when-let [a (:arglists m)]
                                            (when (sequential? a)
                                              (apply str (interpose \"\\n\" (map arglist a)))))]
                          [\"doc\" (:doc m)]
                          [\"file\" (:file m)]
                          [\"line\" (:line m)]
                          [\"column\" (:column m)]
                          [\"macro\" (when (:macro m) \"true\")]]))]
          [])))"
          (or (cider-plist-get request "sym") "")
          (or (cider-plist-get request "ns") "")))

(cider-register-eval-fallback "lookup" #'cider--eval-fallback:lookup)
(cider-register-eval-fallback "cider/get-state" #'cider--eval-fallback:get-state)
(cider-register-eval-fallback "cider/macroexpand" #'cider--eval-fallback:macroexpand
                              :in-ns t :fails-on-input t)
(cider-register-eval-fallback "cider/undef" #'cider--eval-fallback:undef)
(cider-register-eval-fallback "cider/undef-all" #'cider--eval-fallback:undef-all)
(cider-register-eval-fallback "cider/ns-list" #'cider--eval-fallback:ns-list)
(cider-register-eval-fallback "cider/ns-path" #'cider--eval-fallback:ns-path)
(cider-register-eval-fallback "cider/ns-vars" #'cider--eval-fallback:ns-vars)
(cider-register-eval-fallback "cider/ns-vars-with-meta" #'cider--eval-fallback:ns-vars-with-meta)

(provide 'cider-eval-fallbacks)

;;; cider-eval-fallbacks.el ends here
