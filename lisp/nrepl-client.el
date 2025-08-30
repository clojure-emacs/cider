;;; nrepl-client.el --- Client for Clojure nREPL -*- lexical-binding: t -*-

;; Copyright © 2012-2026 Tim King, Phil Hagelberg, Bozhidar Batsov
;; Copyright © 2013-2026 Bozhidar Batsov, Artur Malabarba and CIDER contributors
;;
;; Author: Tim King <kingtim@gmail.com>
;;         Phil Hagelberg <technomancy@gmail.com>
;;         Bozhidar Batsov <bozhidar@batsov.dev>
;;         Artur Malabarba <bruce.connor.am@gmail.com>
;;         Hugo Duncan <hugo@hugoduncan.org>
;;         Steve Purcell <steve@sanityinc.com>
;;         Reid McKenzie <me@arrdem.com>
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Provides an Emacs Lisp client to connect to Clojure nREPL servers.
;;
;; A connection is an abstract idea of the communication between Emacs (client)
;; and nREPL server.  On the Emacs side connections are represented by two
;; running processes.  The two processes are the server process and client
;; process (the connection to the server).  Each of these is represented by its
;; own process buffer, filter and sentinel.
;;
;; The nREPL communication process can be broadly represented as follows:
;;
;;    1) The server process is started as an Emacs subprocess (e.g. via
;;       `nrepl-start-server-process').  Note that if a connection was
;;       established directly there won't be a server process.
;;
;;    2) The server's process filter (`nrepl-server-filter') detects the
;;       connection port from the first plain text response from the server and
;;       starts a communication process (socket connection) as another Emacs
;;       subprocess.  This is the nREPL client process (`nrepl-client-filter').
;;       All requests and responses handling happens through this client
;;       connection.
;;
;;    3) Requests are sent by `nrepl-send-request' and
;;       `nrepl-send-sync-request'.  A request is simply a list containing a
;;       requested operation name and the parameters required by the
;;       operation.  Each request has an associated callback that is called once
;;       the response for the request has arrived.  Besides the above functions
;;       there are specialized request senders for each type of common
;;       operations.  Examples are `nrepl-request:eval', `nrepl-request:clone',
;;       `nrepl-sync-request:describe'.
;;
;;    4) Responses from the server are decoded in `nrepl-client-filter' and are
;;       physically represented by alists whose structure depends on the type of
;;       the response.  After having been decoded, the data from the response is
;;       passed over to the callback that was registered by the original
;;       request.
;;
;; Please see the comments in dedicated sections of this file for more detailed
;; description.

;;; Code:
(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'queue)
(require 'nrepl-dict)
(require 'nrepl-bencode)
(require 'tramp)

;;; Custom

(defgroup nrepl nil
  "Interaction with the Clojure nREPL Server."
  :prefix "nrepl-"
  :group 'applications)

(defcustom nrepl-connected-hook nil
  "List of functions to call when connecting to the nREPL server."
  :type 'hook
  :package-version '(cider . "0.1.2"))

(defcustom nrepl-disconnected-hook nil
  "List of functions to call when disconnected from the nREPL server."
  :type 'hook
  :package-version '(cider . "0.1.6"))

(defcustom nrepl-force-ssh-for-remote-hosts nil
  "If non-nil, do not attempt a direct connection for remote hosts."
  :type 'boolean
  :package-version '(cider . "0.8.0"))

(defcustom nrepl-use-ssh-fallback-for-remote-hosts nil
  "If non-nil, Use ssh as a fallback to connect to remote hosts.
It will attempt to connect via ssh to remote hosts when unable to connect
directly."
  :type 'boolean
  :package-version '(cider . "0.15.0"))

(defcustom nrepl-ssh-tunnel-timeout 30
  "Maximum number of seconds to wait for an SSH tunnel's forwarding to come up.
The countdown resets whenever the ssh process produces output, so an
interactive password or 2FA prompt won't trip the timeout."
  :type 'integer
  :package-version '(cider . "2.0.0"))

(defcustom nrepl-sync-request-timeout 10
  "The number of seconds to wait for a sync response.
Setting this to nil disables the timeout functionality."
  :type '(choice (number :tag "Seconds")
                 (const :tag "No timeout" nil))
  :package-version '(cider . "0.7.0"))

(defcustom nrepl-hide-special-buffers nil
  "Control the display of some special buffers in buffer switching commands.
When true some special buffers like the server buffer will be hidden."
  :type 'boolean
  :package-version '(cider . "0.1.7"))

(defcustom nrepl-completed-requests-max-size 1000
  "Maximum number of completed-request handlers retained per connection.

nREPL servers occasionally send late messages for requests whose
\"done\" status has already arrived (typically a sub-second window).
We keep the recently-completed handlers around so those messages still
get dispatched.  Without a bound, the table grew unbounded for the
lifetime of the connection.

Eviction is FIFO: when the table is full, the oldest entry is dropped
to make room for the newest.  1000 is ample in practice -- requests
complete in milliseconds, so this caps roughly a second of activity.
Set to 0 to disable the cache entirely; late messages will then become
log warnings."
  :type 'integer
  :safe #'integerp
  :package-version '(cider . "1.22.0"))

;;; Buffer Local Declarations

;; These variables are used to track the state of nREPL connections
(defvar-local nrepl-server-buffer nil)
(defvar-local nrepl-messages-buffer nil)
(defvar-local nrepl-endpoint nil)
(defvar-local nrepl-connect-params nil
  "Connection parameters plist, used for buffer naming.")
(defvar-local nrepl-project-dir nil)
(defvar-local nrepl-is-server nil)
(defvar-local nrepl-server-command nil)
(defvar-local nrepl-tunnel-buffer nil)

(defvar-local nrepl-session nil
  "Current nREPL session id.")

(defvar-local nrepl-tooling-session nil
  "Current nREPL tooling session id.
To be used for tooling calls (i.e. completion, eldoc, etc)")

(defvar-local nrepl-request-counter 0
  "Continuation serial number counter.")

(defvar-local nrepl-pending-requests nil)

(defvar-local nrepl-completed-requests nil)

(defvar-local nrepl--completed-requests-order nil
  "FIFO of ids in `nrepl-completed-requests', used for bounded eviction.
See `nrepl-completed-requests-max-size'.")

(defvar-local nrepl-ops nil
  "Available nREPL server ops (from describe).")

(defvar-local nrepl-versions nil
  "Version information received from the describe op.")

(defvar-local nrepl-aux nil
  "Auxiliary information received from the describe op.")

;;; nREPL Buffer Names

(defconst nrepl-message-buffer-name-template "*nrepl-messages %s(%r:%S)*")
(defconst nrepl-error-buffer-name "*nrepl-error*")
(defvar nrepl-repl-buffer-name-template "*nrepl-repl %s(%r:%S)*"
  "Template for naming REPL buffers.
See `nrepl-format-buffer-name-function' for the format specifiers.")
(defconst nrepl-server-buffer-name-template "*nrepl-server %s*")
(defconst nrepl-tunnel-buffer-name-template "*nrepl-tunnel %s*")

(defvar nrepl-format-buffer-name-function nil
  "Function to format buffer names from a template and params.
Called with two arguments: TEMPLATE (string) and PARAMS (plist).
When nil, TEMPLATE is used as-is.")

(defun nrepl-make-buffer-name (template params &optional dup-ok)
  "Generate a buffer name using TEMPLATE and PARAMS.
TEMPLATE is a format string and PARAMS a plist of connection parameters.
Formatting is done by `nrepl-format-buffer-name-function' if set.
If optional DUP-OK is non-nil, the returned buffer is not \"uniquified\" by a
call to `generate-new-buffer-name'."
  (let ((name (if nrepl-format-buffer-name-function
                  (funcall nrepl-format-buffer-name-function template params)
                template)))
    (if dup-ok
        name
      (generate-new-buffer-name name))))

(defun nrepl--make-hidden-name (buffer-name)
  "Apply a prefix to BUFFER-NAME that will hide the buffer."
  (concat (if nrepl-hide-special-buffers " " "") buffer-name))

(defun nrepl-repl-buffer-name (params &optional dup-ok)
  "Return the name of the repl buffer.
PARAMS and DUP-OK are as in `nrepl-make-buffer-name'."
  (nrepl-make-buffer-name nrepl-repl-buffer-name-template params dup-ok))

(defun nrepl-server-buffer-name (params)
  "Return the name of the server buffer.
PARAMS is as in `nrepl-make-buffer-name'."
  (nrepl-make-buffer-name (nrepl--make-hidden-name nrepl-server-buffer-name-template)
                          params))

(defun nrepl-tunnel-buffer-name (params)
  "Return the name of the tunnel buffer.
PARAMS is as in `nrepl-make-buffer-name'."
  (nrepl-make-buffer-name (nrepl--make-hidden-name nrepl-tunnel-buffer-name-template)
                          params))

(defun nrepl-messages-buffer-name (params)
  "Return the name for the message buffer given connection PARAMS."
  (nrepl-make-buffer-name nrepl-message-buffer-name-template params))

;;; Utilities
(defun nrepl-op-supported-p (op connection)
  "Return t iff the given operation OP is supported by the nREPL CONNECTION."
  (when (buffer-live-p connection)
    (with-current-buffer connection
      (and nrepl-ops (nrepl-dict-get nrepl-ops op)))))

(defun nrepl-aux-info (key connection)
  "Return KEY's aux info, as returned via the :describe op for CONNECTION."
  (with-current-buffer connection
    (and nrepl-aux (nrepl-dict-get nrepl-aux key))))

(defun nrepl-local-host-p (host)
  "Return t if HOST is local."
  (string-match-p tramp-local-host-regexp host))

(defun nrepl-extract-ports (dir)
  "Read ports from applicable repl-port files in directory DIR."
  (condition-case nil
      (delq nil
            (list (nrepl--port-from-file (expand-file-name "repl-port" dir))
                  (nrepl--port-from-file (expand-file-name ".nrepl-port" dir))
                  (nrepl--port-from-file (expand-file-name "target/repl-port" dir))
                  (nrepl--port-from-file (expand-file-name ".shadow-cljs/nrepl.port" dir))))
    ;; This operation can hit permission errors, particularly on macOS:
    (error nil)))

(defun nrepl--port-string-to-number (s)
  "Convert S from string to number when suitable."
  (when (string-match "^\\([0-9]+\\)" s)
    (string-to-number (match-string 0 s))))

(defun nrepl--port-alive-p (port-number)
  "Return non-nil unless PORT-NUMBER can be shown to have no listener.
Checks for a listening TCP socket with lsof; errs on the side of
liveness when that cannot be determined (Windows, or no lsof - minimal
systems often lack it, and absence of the tool is not evidence the
port is dead).  `process-file-shell-command' honors `default-directory'
and so runs lsof on the remote host in TRAMP contexts."
  (if (or (eq system-type 'windows-nt)
          (not (executable-find "lsof" (file-remote-p default-directory))))
      t
    ;; -sTCP:LISTEN: only a listening socket proves a live server; a
    ;; mere established connection involving the port does not.
    (not (equal ""
                (with-temp-buffer
                  (process-file-shell-command
                   (format "lsof -i:%s -sTCP:LISTEN" port-number) nil t)
                  (buffer-string))))))

(defun nrepl--port-from-file (file)
  "Attempt to read port from a file named by FILE.

Discards it if it can be determined that the port is not active."
  (when (file-exists-p file)
    (when-let* ((port-string (with-temp-buffer
                               (insert-file-contents file)
                               ;; trim: some tools write a trailing newline,
                               ;; which pollutes completion candidates and
                               ;; breaks dedup against lsof-sourced ports
                               (string-trim (buffer-string))))
                ;; extract the number, most of all for not passing garbage to `lsof' (which might even be a security risk):
                (port-number (nrepl--port-string-to-number port-string)))
      (when (nrepl--port-alive-p port-number)
        port-string))))

(defun nrepl--tramp-container-method (&optional dir)
  "Return DIR's TRAMP container method (\"docker\" or \"podman\"), or nil.
DIR defaults to `default-directory'.  Purely syntactic; no connection is
opened."
  (when-let* ((method (file-remote-p (or dir default-directory) 'method)))
    (car (member method '("docker" "podman")))))

(defun nrepl--container-published-port (method container port)
  "Return the host port CONTAINER publishes PORT on, as a string, or nil.
METHOD is the container CLI to use (\"docker\" or \"podman\"), run on
the local machine.  Ports that the container doesn't publish yield nil."
  (with-temp-buffer
    (when (eq 0 (ignore-errors
                  (call-process method nil t nil
                                "port" container (format "%s/tcp" port))))
      ;; output looks like "0.0.0.0:12345\n[::]:12345"
      (goto-char (point-min))
      (when (re-search-forward ":\\([0-9]+\\)$" nil t)
        (match-string 1)))))

(defun nrepl--ssh-file-name-matches-host-p (file-name host)
  "Return t, if FILE-NAME is a tramp-file-name on HOST via ssh."
  (when (tramp-tramp-file-p file-name)
    (with-parsed-tramp-file-name file-name v
      (and (member v-method '("ssh" "sshx"))
           (member host (list v-host (concat v-host "#" v-port)))))))

;;; Client: Process Filter

(defvar nrepl-response-handler-functions nil
  "List of functions to call on each nREPL message.
Each of these functions should be a function with one argument, which will
be called by `nrepl-client-filter' on every response received.  The current
buffer will be connection (REPL) buffer of the process.  These functions
should take a single argument, a dict representing the message.  See
`nrepl--dispatch-response' for an example.

These functions are called before the message's own callbacks, so that they
can affect the behavior of the callbacks.  Errors signaled by these
functions are demoted to messages, so that they don't prevent the
callbacks from running.")

(defun nrepl-client-filter (proc string)
  "Decode message(s) from PROC contained in STRING and dispatch them.
Errors raised by individual response handlers (or by the global
`nrepl-response-handler-functions' hook) are demoted to messages so that
a single misbehaving callback cannot poison the response queue and drop
later responses on the floor."
  (let ((string-q (process-get proc :string-q)))
    (queue-enqueue string-q string)
    ;; Start decoding only if the last letter is 'e'
    (when (eq ?e (aref string (1- (length string))))
      (let ((response-q (process-get proc :response-q)))
        (nrepl-bdecode string-q response-q)
        (while (queue-head response-q)
          (with-current-buffer (process-buffer proc)
            (let ((response (queue-dequeue response-q)))
              (with-demoted-errors "Error in one of the `nrepl-response-handler-functions': %s"
                (run-hook-with-args 'nrepl-response-handler-functions response))
              (with-demoted-errors "Error in nREPL response dispatch: %s"
                (nrepl--dispatch-response response)))))))))

(defun nrepl--clojure-only-error (response)
  "Return RESPONSE's Clojure-only message, or nil.
Non-nil when RESPONSE's status reports the op as `clojure-only' - i.e. the
server (cider-nrepl) declined to run it because a ClojureScript REPL is
active (see clojure-emacs/cider#2198).  Falls back to a generic message when
the server didn't supply one."
  (when (member "clojure-only" (nrepl-dict-get response "status"))
    (string-trim (or (nrepl-dict-get response "err")
                     "This operation isn't available in a ClojureScript REPL."))))

(defvar nrepl-orphaned-output-function nil
  "Function called with a RESPONSE whose id has no registered handler.
It runs in the connection buffer and should return non-nil when it handled
the response (e.g. emitted its stdout/stderr somewhere), or nil to let the
dispatcher log the usual \"No response handler\" message.  Higher layers
\(CIDER) set this to route stray output - such as prints from a long-lived
core.async go-loop still using a completed eval's id - to the REPL.")

(defun nrepl--dispatch-response (response)
  "Dispatch the RESPONSE to associated callback.
First we check the callbacks of pending requests.  If no callback was found,
we check the completed requests, since responses could be received even for
older requests with \"done\" status.

When neither table has a callback for the response's id, log a message
instead of raising an error: there is nothing actionable for the
dispatcher to do, and signaling here used to abort processing of any
later responses sitting in the queue."
  (nrepl-dbind-response response (id)
    (nrepl-log-message response 'response)
    ;; Surface a Clojure-only rejection for asynchronous ops.  Synchronous
    ;; requests get a `user-error' from `nrepl-sync-request' so the calling
    ;; command aborts cleanly instead of reporting empty results.
    (when-let* ((msg (nrepl--clojure-only-error response)))
      (message "%s" msg))
    (let ((callback (or (gethash id nrepl-pending-requests)
                        (gethash id nrepl-completed-requests))))
      (cond
       (callback (funcall callback response))
       ;; No handler: the request finished long ago and was evicted from
       ;; `nrepl-completed-requests', yet output keeps arriving (e.g. a
       ;; core.async go-loop still printing under the original eval's id).
       ;; Let a higher layer route the stray output rather than dropping it.
       ;; This must never abort the dispatcher (see the #853 history), hence
       ;; `with-demoted-errors'.
       ((and nrepl-orphaned-output-function
             (with-demoted-errors "[nREPL] orphaned-response handler error: %S"
               (funcall nrepl-orphaned-output-function response))))
       (t (message "[nREPL] No response handler with id %s found for %s" id (buffer-name)))))))

(defvar nrepl-client-disconnected-handler-function)

(defun nrepl-client-sentinel (process message)
  "Handle sentinel events from PROCESS.
Notify MESSAGE and if the process is closed run `nrepl-disconnected-hook'
and kill the process buffer."
  (if (string-match "deleted\\b" message)
      (message "[nREPL] Connection closed")
    (message "[nREPL] Connection closed unexpectedly (%s)"
             (substring message 0 -1)))
  (when (equal (process-status process) 'closed)
    (when-let* ((client-buffer (process-buffer process)))
      (when nrepl-client-disconnected-handler-function
        (funcall nrepl-client-disconnected-handler-function
                 client-buffer
                 (not (process-get process :keep-server))))
      (nrepl--clear-client-sessions client-buffer)
      (with-current-buffer client-buffer
        (goto-char (point-max))
        (insert-before-markers
         (propertize
          (format "\n*** Closed on %s ***\n" (replace-regexp-in-string "  +"
                                                                       " "
                                                                       (current-time-string)))
          'face 'error))
        (run-hooks 'nrepl-disconnected-hook)
        ;; Tear down the SSH tunnel, if any, so its `ssh' subprocess
        ;; doesn't outlive the connection.  The orderly path through
        ;; `cider--close-connection' already does this; we duplicate it
        ;; here so abnormal disconnects (server crash, network drop,
        ;; client process killed) don't leak the tunnel.
        (when (buffer-live-p nrepl-tunnel-buffer)
          (when-let* ((tunnel-proc (get-buffer-process nrepl-tunnel-buffer)))
            (when (process-live-p tunnel-proc)
              (delete-process tunnel-proc)))
          (kill-buffer nrepl-tunnel-buffer))
        (setq nrepl-tunnel-buffer nil)
        (let ((server-buffer nrepl-server-buffer))
          (when (and (buffer-live-p server-buffer)
                     (not (process-get process :keep-server)))
            (setq nrepl-server-buffer nil)
            (nrepl--maybe-kill-server-buffer server-buffer)))))))

;;; Network

(defun nrepl--unix-connect (socket-file &optional no-error)
  "If SOCKET-FILE is given, try to `make-network-process'.
If NO-ERROR is non-nil, show messages instead of throwing an error."
  (if (not socket-file)
      (unless no-error
        (error "[nREPL] Socket file not provided"))
    (message "[nREPL] Establishing unix socket connection to %s ..." socket-file)
    (condition-case nil
        (prog1 (list :proc (make-network-process :name "nrepl-connection" :buffer nil
                                                 :family 'local :service socket-file)
                     :host "local-unix-domain-socket"
                     :port socket-file
                     :socket-file socket-file)
          (message "[nREPL] Unix socket connection to %s established" socket-file))
      (error (let ((msg (format "[nREPL] Unix socket connection to %s failed" socket-file)))
               (if no-error
                   (message msg)
                 (error msg))
               nil)))))

(defun nrepl--normalize-port (port)
  "Return PORT as a string, whatever it arrived as.
Ports are strings throughout the client, but a number is the natural thing
to hand to `nrepl-connect' or `cider-connect' from Lisp.  Accepting both and
settling on one keeps the `equal' comparisons that match sessions and REPLs
from failing on a number that looks just like the string beside it."
  (if (numberp port)
      (number-to-string port)
    port))

(defun nrepl-connect (host port)
  "Connect to the nREPL server identified by HOST and PORT.
For local hosts use a direct connection.  For remote hosts, if
`nrepl-force-ssh-for-remote-hosts' is nil, attempt a direct connection
first.  If `nrepl-force-ssh-for-remote-hosts' is non-nil or the direct
connection failed (and `nrepl-use-ssh-fallback-for-remote-hosts' is
non-nil), try to start a SSH tunneled connection.  Return a plist of the
form (:proc PROC :host \"HOST\" :port PORT) that might contain additional
key-values depending on the connection type."
  (let ((localp (if host
                    (nrepl-local-host-p host)
                  (not (file-remote-p default-directory)))))
    (if localp
        (nrepl--direct-connect (or host "localhost") port)
      ;; we're dealing with a remote host
      (if (and host (not nrepl-force-ssh-for-remote-hosts))
          (or (nrepl--direct-connect host port 'no-error)
              ;; direct connection failed
              ;; fallback to ssh tunneling if enabled
              (when nrepl-use-ssh-fallback-for-remote-hosts
                ;; `when' rather than an `and' threaded through `message':
                ;; `message' returning its string is not guaranteed in every
                ;; environment (Eldev's batch wrapper returns nil), and control
                ;; flow must not hinge on it
                (message "[nREPL] Falling back to SSH tunneled connection ...")
                (nrepl--ssh-tunnel-connect host port))
              ;; fallback is either not enabled or it failed as well
              (if (and (null nrepl-use-ssh-fallback-for-remote-hosts)
                       (not localp))
                  (error "[nREPL] Direct connection to %s:%s failed; try setting `nrepl-use-ssh-fallback-for-remote-hosts' to t"
                         host port)
                (error "[nREPL] Cannot connect to %s:%s" host port)))
        ;; `nrepl-force-ssh-for-remote-hosts' is non-nil
        (nrepl--ssh-tunnel-connect host port)))))

(defun nrepl--direct-connect (host port &optional no-error)
  "If HOST and PORT are given, try to `open-network-stream'.
If NO-ERROR is non-nil, show messages instead of throwing an error."
  (if (not (and host port))
      (unless no-error
        (unless host
          (error "[nREPL] Host not provided"))
        (unless port
          (error "[nREPL] Port not provided")))
    (message "[nREPL] Establishing direct connection to %s:%s ..." host port)
    (condition-case nil
        (prog1 (list :proc (open-network-stream "nrepl-connection" nil host port)
                     :host host :port (nrepl--normalize-port port))
          (message "[nREPL] Direct connection to %s:%s established" host port))
      (error (let ((msg (format "[nREPL] Direct connection to %s:%s failed" host port)))
               (if no-error
                   (message msg)
                 (error msg))
               nil)))))

(defun nrepl--port-open-p (host port)
  "Return non-nil if a TCP connection to HOST:PORT can be established."
  (condition-case nil
      (let ((proc (open-network-stream "nrepl-port-check" nil host port)))
        (delete-process proc)
        t)
    (error nil)))

(defun nrepl--available-local-port ()
  "Return a TCP port on localhost that currently has no listener.
Used to pick the local end of an SSH tunnel.  Random ports are probed with
`nrepl--port-open-p' rather than binding a throwaway server socket, which
keeps the check portable (notably to MS-Windows, where reading back a
system-assigned port is unreliable)."
  (let ((port nil)
        (tries 0))
    (while (and (not port) (< tries 100))
      (let ((candidate (+ 1024 (random (- 65536 1024)))))
        (unless (nrepl--port-open-p "localhost" candidate)
          (setq port candidate)))
      (setq tries (1+ tries)))
    (or port
        (error "[nREPL] Could not find a free local port for the SSH tunnel"))))

(defun nrepl--ssh-tunnel-connect (host port)
  "Connect to a remote machine identified by HOST and PORT through an SSH tunnel.
A free local port is forwarded to PORT on the remote host and the connection
is made to that local port, so several remote REPLs that happen to share the
same remote port don't collide on localhost."
  (message "[nREPL] Establishing SSH tunneled connection to %s:%s ..." host port)
  (let* ((file-name (or (buffer-file-name) nrepl-project-dir))
         (remote-dir (cond
                      ;; If current buffer is a TRAMP buffer and its host is
                      ;; the same as HOST, reuse its connection parameters for
                      ;; SSH tunnel.
                      ((nrepl--ssh-file-name-matches-host-p file-name host) file-name)
                      ;; Otherwise, if HOST was provided, use it for connection.
                      (host (format "/ssh:%s:" host))
                      ;; Use default directory as fallback.
                      (t default-directory)))
         (ssh (or (executable-find "ssh")
                  (error "[nREPL] Cannot locate 'ssh' executable")))
         (local-port (nrepl--available-local-port))
         (args (nrepl--ssh-tunnel-args remote-dir local-port port))
         (tunnel-buf (nrepl-tunnel-buffer-name
                      `((:host ,host) (:port ,port))))
         (tunnel (apply #'start-process "nrepl-tunnel" tunnel-buf ssh args))
         (deadline (time-add (current-time) nrepl-ssh-tunnel-timeout))
         (ready nil))
    (set-process-filter tunnel #'nrepl--ssh-tunnel-filter)
    ;; Wait for the forwarded port to start accepting connections.  We probe by
    ;; actually connecting, which is robust across ssh versions and locales --
    ;; unlike scraping ssh's diagnostic output.  The deadline is pushed back
    ;; whenever ssh emits output, so an interactive password or 2FA prompt
    ;; doesn't trip the timeout.
    (while (and (not ready)
                (process-live-p tunnel)
                (time-less-p (current-time) deadline))
      (if (nrepl--port-open-p "localhost" local-port)
          (setq ready t)
        (when (accept-process-output tunnel 0.2)
          (setq deadline (time-add (current-time) nrepl-ssh-tunnel-timeout)))))
    (let ((endpoint (and ready
                         (nrepl--direct-connect "localhost" local-port 'no-error))))
      (cond
       (endpoint
        (message "[nREPL] SSH tunnel established (localhost:%s -> %s:%s)"
                 local-port host port)
        (thread-first
          endpoint
          (plist-put :tunnel tunnel)
          (plist-put :remote-host host)))
       (t
        (when (process-live-p tunnel)
          (nrepl--kill-process tunnel))
        (error "[nREPL] SSH tunnel to %s:%s failed or timed out; check the '%s' buffer"
               host port tunnel-buf))))))

(defun nrepl--ssh-tunnel-args (dir local-port remote-port)
  "Build ssh program-args forwarding LOCAL-PORT to REMOTE-PORT via DIR's host.
Returns the args as a list so the caller can pass them to `start-process'
without shell intermediation -- this avoids any quoting hazards in the
host, user or port components.

The -v option is kept so the tunnel buffer carries ssh's diagnostic
output, which is handy when a forwarding attempt fails."
  (with-parsed-tramp-file-name dir v
    (append (list "-v" "-N"
                  "-L" (format "%s:localhost:%s" local-port remote-port))
            (when v-user (list "-l" v-user))
            (when v-port (list "-p" v-port))
            (list v-host))))

(autoload 'comint-watch-for-password-prompt "comint"  "(autoload).")

(defun nrepl--ssh-tunnel-filter (proc string)
  "Process filter for the ssh tunnel PROC handling STRING.
Echo ssh's output into the tunnel buffer and answer password prompts."
  (when (and (process-live-p proc)
             (buffer-live-p (process-buffer proc)))
    (with-current-buffer (process-buffer proc)
      (let ((moving (= (point) (process-mark proc))))
        (save-excursion
          (goto-char (process-mark proc))
          (insert string)
          (set-marker (process-mark proc) (point))
          (comint-watch-for-password-prompt string))
        (if moving (goto-char (process-mark proc)))))))

;;; Client: Process Handling

(defun nrepl--kill-process (proc)
  "Attempt to kill PROC tree.
On MS-Windows, using the standard API is highly likely to leave the child
processes still running in the background as orphans.  As a workaround, an
attempt is made to delegate the task to the `taskkill` program, which comes
with windows since at least Windows XP, and fallback to the Emacs API if it
can't be found.

It is expected that the `(process-status PROC)` return value after PROC is
killed is `exit` when `taskkill` is used and `signal` otherwise."
  (cond
   ((and (eq system-type 'windows-nt)
         (process-live-p proc)
         (executable-find "taskkill"))
    ;; try to use `taskkill` if available
    (with-temp-buffer
      (call-process-shell-command (format "taskkill /PID %s /T /F" (process-id proc))
                                  nil (buffer-name) )
      ;; useful for debugging.
      ;;(message ":PROCESS-KILL-OUPUT %s" (buffer-string))
      ))

   ((memq system-type '(cygwin windows-nt))
    ;; fallback, this is considered to work better than `kill-process` on
    ;; MS-Windows.
    (interrupt-process proc))

   (t (kill-process proc))))

(defun nrepl-kill-server-buffer (server-buf)
  "Kill SERVER-BUF and its process."
  (when (buffer-live-p server-buf)
    (let ((proc (get-buffer-process server-buf)))
      (when (process-live-p proc)
        (set-process-query-on-exit-flag proc nil)
        (nrepl--kill-process proc))
      (kill-buffer server-buf))))

(defun nrepl--maybe-kill-server-buffer (server-buf)
  "Kill SERVER-BUF and its process.
Do not kill the server if there is a REPL connected to that server."
  (when (buffer-live-p server-buf)
    (with-current-buffer server-buf
      ;; Don't kill if there is at least one REPL connected to it.
      (unless (seq-find (lambda (b)
                          (eq (buffer-local-value 'nrepl-server-buffer b)
                              server-buf))
                        (buffer-list))
        (nrepl-kill-server-buffer server-buf)))))

(defun nrepl-start-client-process (&optional host port server-proc buffer-builder socket-file)
  "Create new client process identified by either HOST and PORT or SOCKET-FILE.
If SOCKET-FILE is non-nil, it takes precedence.  In remote buffers, HOST
and PORT are taken from the current tramp connection.  SERVER-PROC must be
a running nREPL server process within Emacs.  BUFFER-BUILDER is a function
of one argument (endpoint returned by `nrepl-connect') which returns a
client buffer.  Return the newly created client process."
  (let* ((endpoint (if socket-file
                       (nrepl--unix-connect (expand-file-name socket-file))
                     (nrepl-connect host port)))
         (client-proc (plist-get endpoint :proc))
         (builder (or buffer-builder (error "`buffer-builder' must be provided")))
         (client-buf (funcall builder endpoint)))

    (set-process-buffer client-proc client-buf)

    (set-process-filter client-proc #'nrepl-client-filter)
    (set-process-sentinel client-proc #'nrepl-client-sentinel)
    (set-process-coding-system client-proc 'utf-8-unix 'utf-8-unix)

    (process-put client-proc :string-q (queue-create))
    (process-put client-proc :response-q (nrepl-response-queue))

    (with-current-buffer client-buf
      (when-let* ((server-buf (and server-proc (process-buffer server-proc))))
        (setq nrepl-project-dir (buffer-local-value 'nrepl-project-dir server-buf)
              nrepl-server-buffer server-buf))
      (setq nrepl-endpoint endpoint
            nrepl-tunnel-buffer (when-let* ((tunnel (plist-get endpoint :tunnel)))
                                  (process-buffer tunnel))
            nrepl-pending-requests (make-hash-table :test 'equal)
            nrepl-completed-requests (make-hash-table :test 'equal)
            nrepl--completed-requests-order (queue-create)))

    (with-current-buffer client-buf
      (nrepl--init-client-sessions client-proc)
      (nrepl--init-capabilities client-buf)
      (run-hooks 'nrepl-connected-hook))

    client-proc))

(defun nrepl--init-client-sessions (client)
  "Initialize CLIENT connection nREPL sessions.
We create two client nREPL sessions per connection - a main session and a
tooling session.  The main session is general purpose and is used for pretty
much every request that needs a session.  The tooling session is used only
for functionality that's implemented in terms of the \"eval\" op, so that
eval requests for functionality like pretty-printing won't clobber the
values of *1, *2, etc."
  (let* ((client-conn (process-buffer client))
         (response-main (nrepl-sync-request:clone client-conn))
         (response-tooling (nrepl-sync-request:clone client-conn t))) ; t for tooling
    (nrepl-dbind-response response-main (new-session err)
      (if new-session
          (with-current-buffer client-conn
            (setq nrepl-session new-session))
        (error "Could not create new session (%s)" err)))
    (nrepl-dbind-response response-tooling (new-session err)
      (if new-session
          (with-current-buffer client-conn
            (setq nrepl-tooling-session new-session))
        (error "Could not create new tooling session (%s)" err)))))

(defun nrepl--init-capabilities (conn-buffer)
  "Store locally in CONN-BUFFER the capabilities of nREPL server."
  (let ((description (nrepl-sync-request:describe conn-buffer)))
    (nrepl-dbind-response description (ops versions aux)
      (with-current-buffer conn-buffer
        (setq nrepl-ops ops)
        (setq nrepl-versions versions)
        (setq nrepl-aux aux)))))

(defun nrepl--clear-client-sessions (conn-buffer)
  "Clear information about nREPL sessions in CONN-BUFFER.
CONN-BUFFER refers to a (presumably) dead connection,
which we can eventually reuse."
  (with-current-buffer conn-buffer
    (setq nrepl-session nil)
    (setq nrepl-tooling-session nil)))

;;; Client: Response Handling
;; After being decoded, responses (aka, messages from the server) are dispatched
;; to handlers. Handlers for `eval'-style requests are typically built with
;; `nrepl-make-eval-handler'.

(define-obsolete-variable-alias 'nrepl-err-handler 'nrepl-err-handler-function "1.17.0")
(defvar nrepl-err-handler-function nil
  "Function to call on evaluation errors.
Called with one argument: the REPL buffer.")

(defvar nrepl-need-input-handler-function nil
  "Function to call when the server requests stdin input.
Called with two arguments: the REPL buffer and the nREPL need-input response
\(the message whose status is \"need-input\"; its `session' and `id' identify
the blocked evaluation).
When nil, need-input requests are ignored.")

(defvar nrepl-namespace-handler-function nil
  "Function to call when the server reports a namespace change.
Called with two arguments: BUFFER and NS (string).
When nil, namespace changes are ignored.")

(defvar nrepl-client-disconnected-handler-function nil
  "Function to call when a client connection is closed.
Called with two arguments: CLIENT-BUFFER and KILL-SERVER-P.
Used by the client to clean up session state on disconnect.")

(defun nrepl--mark-id-completed (id)
  "Move ID from `nrepl-pending-requests' to `nrepl-completed-requests'.
The completed table is bounded by `nrepl-completed-requests-max-size';
when the cap is reached the oldest entry is evicted FIFO.

It is safe to call this function multiple times on the same ID -- the
second call is a no-op because the entry has already been moved out of
`nrepl-pending-requests'."
  (when-let* ((handler (gethash id nrepl-pending-requests)))
    (puthash id handler nrepl-completed-requests)
    (remhash id nrepl-pending-requests)
    (when nrepl--completed-requests-order
      (queue-enqueue nrepl--completed-requests-order id)
      (when (and (> nrepl-completed-requests-max-size 0)
                 (> (queue-length nrepl--completed-requests-order)
                    nrepl-completed-requests-max-size))
        (remhash (queue-dequeue nrepl--completed-requests-order)
                 nrepl-completed-requests)))))

(defun nrepl-notify (msg type)
  "Handle a server notification with MSG and TYPE.
Displays the notification via `message'."
  (let* ((face (pcase type
                 ((or "message" `nil) 'font-lock-builtin-face)
                 ("warning" 'warning)
                 ("error"   'error)))
         (msg (if face
                  (propertize msg 'face face)
                (format "%s: %s" (upcase type) msg))))
    ;; MSG is server-provided, so pass it as an argument rather than as the
    ;; format string - a stray `%' would otherwise misparse or error.
    (message "%s" msg)))

(cl-defun nrepl-make-eval-handler (&key on-value on-stdout on-stderr on-done
                                        on-ns on-status
                                        on-eval-error on-content-type on-truncated)
  "Build a callback for an nREPL `eval'-style response stream.

Returns a function of one argument (the decoded response dict).  The
handler is a transport-layer building block: it dispatches on the
standard eval response slots and invokes whichever of the keyword
sub-handlers has been provided.  All UI concerns (namespace tracking,
default error handling, need-input prompting, status messages) live in
higher layers -- see `cider-make-eval-handler' for the editor wrapper.

Sub-handlers (ON-VALUE, ON-STDOUT, ON-STDERR, ON-DONE, ON-NS, ON-STATUS,
ON-EVAL-ERROR, ON-CONTENT-TYPE and ON-TRUNCATED), all optional:

  :on-value         called with VALUE when the response carries one.
  :on-stdout        called with the OUT string for stdout chunks.
  :on-stderr        called with the ERR string for stderr chunks.
  :on-done          called with no arguments on the final \"done\" status.
  :on-ns            called with NS whenever the response carries an `ns'
                    slot, regardless of which other slots are present.
  :on-status        called with (STATUS RESPONSE) when the response
                    carries a `status' slot.  STATUS is the list of
                    status flags; RESPONSE is the full response dict
                    so the handler can read sibling slots if needed.
  :on-eval-error    called with no arguments on \"eval-error\" status.
  :on-content-type  called with (BODY CONTENT-TYPE) when the response
                    carries a `content-type' slot.  BODY has been
                    base64-decoded when the response indicates so.
  :on-truncated     called with no arguments when the response is flagged
                    as truncated by `nrepl.middleware.print'."
  (lambda (response)
    (nrepl-dbind-response response (content-type content-transfer-encoding body
                                                 value ns out err status id)
      (when (and ns on-ns)
        (funcall on-ns ns))
      ;; The value/output slots are mutually exclusive within a single
      ;; message, so they stay in a `cond'.
      (cond ((and content-type on-content-type)
             (funcall on-content-type
                      (if (string= content-transfer-encoding "base64")
                          (base64-decode-string body)
                        body)
                      content-type))
            (value
             (when on-value (funcall on-value value)))
            (out
             (when on-stdout (funcall on-stdout out)))
            (err
             (when on-stderr (funcall on-stderr err))))
      ;; A `status' can accompany any of the slots above in the same
      ;; message -- e.g. jank sends `value' and `("done")' together -- so
      ;; it has to be handled independently rather than as a `cond' branch,
      ;; otherwise the prompt is never refreshed on such responses (#3869).
      (when status
        (when on-status (funcall on-status status response))
        (when (and on-truncated
                   (member "nrepl.middleware.print/truncated" status))
          (funcall on-truncated))
        (when (and on-eval-error (member "eval-error" status))
          (funcall on-eval-error))
        (when (member "done" status)
          (nrepl--mark-id-completed id)
          (when on-done (funcall on-done)))))))

(defun nrepl-make-response-handler (buffer value-handler stdout-handler
                                           stderr-handler done-handler
                                           &optional eval-error-handler
                                           content-type-handler
                                           truncated-handler)
  "Make a response handler for connection BUFFER.

This is the legacy positional-arg form retained for backward
compatibility with extensions.  New code should use
`nrepl-make-eval-handler' (transport-only) or, in CIDER, the higher-
level `cider-make-eval-handler' which layers UI concerns on top.

The shim adapts the (BUFFER VALUE)-style sub-handlers expected here to
the simpler (VALUE)-style sub-handlers of `nrepl-make-eval-handler',
and additionally wires up the global handler hooks
\\(`nrepl-namespace-handler-function', `nrepl-err-handler-function',
`nrepl-need-input-handler-function') and the legacy status messages
that used to live inside `nrepl-make-eval-handler' itself.  Anything
that was visible behavior of the original 7-positional-arg API stays
visible behavior here.

VALUE-HANDLER, STDOUT-HANDLER, STDERR-HANDLER, DONE-HANDLER and
EVAL-ERROR-HANDLER each receive BUFFER as their first argument; the
optional CONTENT-TYPE-HANDLER receives BUFFER plus content and content
type; TRUNCATED-HANDLER receives BUFFER alone.  Any handler given as nil
results in the corresponding response branch being a no-op."
  (declare (obsolete nrepl-make-eval-handler "1.22"))
  (nrepl-make-eval-handler
   :on-value (when value-handler
               (lambda (value) (funcall value-handler buffer value)))
   :on-stdout (when stdout-handler
                (lambda (out) (funcall stdout-handler buffer out)))
   :on-stderr (when stderr-handler
                (lambda (err) (funcall stderr-handler buffer err)))
   :on-done (when done-handler
              (lambda () (funcall done-handler buffer)))
   :on-ns (when nrepl-namespace-handler-function
            (lambda (ns) (funcall nrepl-namespace-handler-function buffer ns)))
   :on-status (lambda (status response)
                (when (member "interrupted" status)
                  (message "Evaluation interrupted."))
                (when (member "namespace-not-found" status)
                  (nrepl-dbind-response response (ns)
                    (message "Namespace `%s' not found." ns)))
                (when (and (member "need-input" status)
                           nrepl-need-input-handler-function)
                  (funcall nrepl-need-input-handler-function buffer response)))
   :on-eval-error (cond (eval-error-handler
                         (lambda () (funcall eval-error-handler buffer)))
                        (nrepl-err-handler-function
                         (lambda () (funcall nrepl-err-handler-function buffer))))
   :on-content-type (when content-type-handler
                      (lambda (decoded type)
                        (funcall content-type-handler buffer decoded type)))
   :on-truncated (when truncated-handler
                   (lambda () (funcall truncated-handler buffer)))))

;;; Client: Request Core API

;; Requests are messages from an nREPL client (like CIDER) to an nREPL server.
;; Requests can be asynchronous (sent with `nrepl-send-request') or
;; synchronous (send with `nrepl-send-sync-request'). The request is a pair list
;; of operation name and operation parameters. The core operations are described
;; at https://github.com/nrepl/nrepl/blob/master/doc/ops.md. CIDER adds
;; many more operations through nREPL middleware. See
;; https://github.com/clojure-emacs/cider-nrepl#supplied-nrepl-middleware for
;; the up-to-date list.

(defun nrepl-next-request-id (connection)
  "Return the next request id for CONNECTION."
  (with-current-buffer connection
    (number-to-string (setq nrepl-request-counter (1+ nrepl-request-counter)))))

(defun nrepl-send-request (request callback connection &optional tooling)
  "Send REQUEST and register response handler CALLBACK using CONNECTION.
REQUEST is a pair list of the form (\"op\" \"operation\" \"par1-name\"
\"par1\" ... ). See the code of `nrepl-request:clone',
`nrepl-request:stdin', etc. This expects that the REQUEST does not have a
session already in it. This code will add it as appropriate to prevent
connection/session drift.
Return the ID of the sent message.
Optional argument TOOLING Set to t if desiring the tooling session rather than
the standard session."
  (with-current-buffer connection
    (when-let* ((session (if tooling nrepl-tooling-session nrepl-session)))
      (setq request (append request `("session" ,session))))
    (let* ((id (nrepl-next-request-id connection))
           (request (cons 'dict (nrepl-plist-put request "id" id)))
           (message (nrepl-bencode request)))
      (nrepl-log-message request 'request)
      (puthash id callback nrepl-pending-requests)
      (process-send-string nil message)
      id)))

(defvar nrepl-ongoing-sync-request nil
  "Dynamically bound to t while a sync request is ongoing.")

(defvar nrepl-sync-request-needs-input nil
  "Dynamically bound to t while a sync request has its need-input handled.
`nrepl-need-input-handler-function' can tell by it that the caller is
waiting for the request, so the input has to be read right away.")

(cl-defun nrepl-sync-request (request connection &key abort-on-input
                                      tooling callback)
  "Send REQUEST to the nREPL server synchronously using CONNECTION.
Hold till final \"done\" message has arrived and join all response messages
of the same \"op\" that came along.
If ABORT-ON-INPUT is non-nil, the function will return nil at the first
sign of user input, so as not to hang the interface.
If TOOLING, use the tooling session rather than the standard session.

If CALLBACK is non-nil, it will additionally be called on all received
messages.  This shouldn't be used this for any control logic - use the
asynchronous `nrepl-send-request' directly for that.  CALLBACK here should
be used to react to some intermediate events in an otherwise synchronous
command and e.g. notify the user about them.

This is the keyword-argument form; `nrepl-send-sync-request' is the legacy
positional shim retained for backward compatibility."
  (let* ((time0 (current-time))
         (response (cons 'dict nil))
         (nrepl-ongoing-sync-request t)
         (cb (lambda (resp)
               ;; If caller has provided `callback', call it on the response.
               (when callback
                 (funcall callback resp))
               (nrepl--merge response resp)))
         status
         (id (nrepl-send-request request cb connection tooling))
         (process (get-buffer-process connection)))
    (unwind-protect
        (progn
          ;; The status is read right after the wait, so the loop ends as
          ;; soon as the response is in.
          (while (and (not (member "done" (setq status (nrepl-dict-get response "status"))))
                      (not (and abort-on-input
                                (input-pending-p))))
            ;; On a need-input response the eval is blocked reading stdin and
            ;; won't finish on its own, so forward it to the user (who provides
            ;; input or cancels) instead of waiting for the timeout.
            (if (and (member "need-input" status)
                     nrepl-need-input-handler-function)
                (progn (let ((nrepl-sync-request-needs-input t))
                         (funcall nrepl-need-input-handler-function (current-buffer) response))
                       ;; If the user took a few seconds to respond, we might
                       ;; unnecessarily timeout, so let's reset the timer.
                       (setq time0 (current-time)))
              ;; break out in case we don't receive a response for a while
              (when (and nrepl-sync-request-timeout
                         (time-less-p
                          nrepl-sync-request-timeout
                          (time-subtract nil time0)))
                ;; Not the whole request, which can hold a whole file.
                (error "Sync nREPL request (op %s) timed out after %s secs"
                       (nrepl-plist-get request "op") nrepl-sync-request-timeout)))
            ;; Clean up the response, otherwise we might repeatedly ask for input.
            (nrepl-dict-put response "status" (remove "need-input" status))
            ;; Waiting on the connection's own process returns the moment it
            ;; has output.  With no process to wait on, the wait is over only
            ;; when its time is up, however early the response arrives.  A dead
            ;; process would return at once, and spin the loop until the
            ;; request times out, and one locked to another thread can't be
            ;; waited on from this one.
            (accept-process-output (and (process-live-p process)
                                        (eq (process-thread process) (current-thread))
                                        process)
                                   0.01))
          ;; If we couldn't finish, return nil.
          (when (member "done" status)
            (nrepl-dbind-response response (ex err eval-error)
              (when (and ex err eval-error nrepl-err-handler-function)
                (funcall nrepl-err-handler-function connection))
              ;; The op was declined because a ClojureScript REPL is active; abort
              ;; the calling command with a clear message (clojure-emacs/cider#2198).
              (when-let* ((msg (nrepl--clojure-only-error response)))
                (user-error "%s" msg))
              response)))
      ;; Always reap the pending callback -- even on an abort-on-input or
      ;; timeout exit -- so it isn't leaked for the life of the connection.
      (when (buffer-live-p connection)
        (with-current-buffer connection
          (nrepl--mark-id-completed id))))))

(defun nrepl-send-sync-request (request connection &optional abort-on-input
                                        tooling callback)
  "Send REQUEST to the nREPL server synchronously using CONNECTION.
Hold till final \"done\" message has arrived and join all response messages
of the same \"op\" that came along.
If ABORT-ON-INPUT is non-nil, the function will return nil at the first
sign of user input, so as not to hang the interface.
If TOOLING, use the tooling session rather than the standard session.

If CALLBACK is non-nil, it will additionally be called on all received
messages.  This shouldn't be used this for any control logic - use the
asynchronous `nrepl-send-request' directly for that.  CALLBACK here should
be used to react to some intermediate events in an otherwise synchronous
command and e.g. notify the user about them.

This positional form is kept for backward compatibility; new code should
prefer the keyword-argument `nrepl-sync-request'."
  (nrepl-sync-request request connection
                      :abort-on-input abort-on-input
                      :tooling tooling
                      :callback callback))

(make-obsolete 'nrepl-send-sync-request 'nrepl-sync-request "2.0.0")

(defun nrepl-request:stdin (input callback connection)
  "Send a :stdin request with INPUT using CONNECTION.
Register CALLBACK as the response handler."
  (nrepl-send-request `("op" "stdin"
                        "stdin" ,input)
                      callback
                      connection))

(defun nrepl-request:interrupt (pending-request-id callback connection)
  "Send an :interrupt request for PENDING-REQUEST-ID.
The request is dispatched using CONNECTION.
Register CALLBACK as the response handler."
  (nrepl-send-request `("op" "interrupt"
                        "interrupt-id" ,pending-request-id)
                      callback
                      connection))

(defvar nrepl-extra-eval-params-function nil
  "Function returning extra params to append to eval requests.
Called with no arguments.  Should return a plist of string
key-value pairs, or nil.")

(defun nrepl--eval-request (input &optional ns line column)
  "Prepare :eval request message for INPUT.
NS provides context for the request.
If LINE and COLUMN are non-nil and current buffer is a file buffer, \"line\",
\"column\" and \"file\" are added to the message."
  `("op" "eval"
    "code" ,(substring-no-properties input)
    ,@(when ns `("ns" ,ns))
    ,@(let ((file (or (buffer-file-name) (buffer-name))))
        (when (and line column file)
          `("file" ,file
            "line" ,line
            "column" ,column)))))

(defun nrepl--connection-eval-params (connection)
  "Extra eval-request params contributed by CONNECTION's client.
`nrepl-extra-eval-params-function' is local to the connection buffer, while
eval requests are assembled in the originating source buffer (whose file and
position they carry), so the lookup must target CONNECTION explicitly."
  (when-let* ((buffer (cond ((buffer-live-p connection) connection)
                            ((stringp connection) (get-buffer connection))))
              (f (buffer-local-value 'nrepl-extra-eval-params-function buffer)))
    (funcall f)))

(cl-defun nrepl-send-eval-request (input callback connection
                                         &key ns line column additional-params tooling)
  "Send the request INPUT and register the CALLBACK as the response handler.
The request is dispatched via CONNECTION.  If NS is non-nil,
include it in the request.  LINE and COLUMN, if non-nil, define the position
of INPUT in its buffer.  A CONNECTION uniquely determines two connections
available: the standard interaction one and the tooling session.  If the
tooling is desired, set TOOLING to true.
ADDITIONAL-PARAMS is a plist to be appended to the request message.

This is the keyword-argument form; `nrepl-request:eval' is the legacy
positional shim retained for backward compatibility."
  (nrepl-send-request (append (nrepl--eval-request input ns line column)
                              (nrepl--connection-eval-params connection)
                              additional-params)
                      callback
                      connection
                      tooling))

(defun nrepl-request:eval (input callback connection &optional ns line column additional-params tooling)
  "Send the request INPUT and register the CALLBACK as the response handler.
The request is dispatched via CONNECTION.  If NS is non-nil,
include it in the request.  LINE and COLUMN, if non-nil, define the position
of INPUT in its buffer.  A CONNECTION uniquely determines two connections
available: the standard interaction one and the tooling session.  If the
tooling is desired, set TOOLING to true.
ADDITIONAL-PARAMS is a plist to be appended to the request message.

This positional form is kept for backward compatibility; new code should
prefer the keyword-argument `nrepl-send-eval-request'."
  (nrepl-send-eval-request input callback connection
                           :ns ns :line line :column column
                           :additional-params additional-params :tooling tooling))

(make-obsolete 'nrepl-request:eval 'nrepl-send-eval-request "2.0.0")

(defvar nrepl-client-name "nrepl.el"
  "Name of the nREPL client, sent in clone requests.")

(defvar nrepl-client-version nil
  "Version of the nREPL client, sent in clone requests.")

(defun nrepl-sync-request:clone (connection &optional tooling)
  "Send a :clone request to create a new client session.
The request is dispatched via CONNECTION.
Optional argument TOOLING Tooling is set to t if wanting the tooling session
from CONNECTION."
  (nrepl-sync-request `("op" "clone"
                        "client-name" ,nrepl-client-name
                        ,@(when nrepl-client-version
                            `("client-version" ,nrepl-client-version)))
                      connection
                      :tooling tooling))

(defun nrepl-sync-request:close (connection)
  "Send a :close request to close CONNECTION's SESSION."
  (nrepl-sync-request '("op" "close") connection)
  (nrepl-sync-request '("op" "close") connection :tooling t)) ;; close tooling session

(defun nrepl-sync-request:describe (connection)
  "Perform a :describe request for CONNECTION."
  (nrepl-sync-request '("op" "describe")
                           connection))

(defun nrepl-sync-request:ls-sessions (connection)
  "Perform :ls-sessions request for CONNECTION."
  (nrepl-sync-request '("op" "ls-sessions") connection))

(defun nrepl-sync-request:ls-middleware (connection)
  "Perform :ls-middleware request for CONNECTION."
  (nrepl-sync-request '("op" "ls-middleware") connection))

(defun nrepl-sync-request:eval (input connection &optional ns tooling)
  "Send the INPUT to the nREPL server synchronously.
The request is dispatched via CONNECTION.
If NS is non-nil, include it in the request
If TOOLING is non-nil the evaluation is done using the tooling nREPL
session."
  (nrepl-sync-request
   (append (nrepl--eval-request input ns)
           (nrepl--connection-eval-params connection))
   connection
   :tooling tooling))

(defun nrepl-sessions (connection)
  "Get a list of active sessions on the nREPL server using CONNECTION."
  (nrepl-dict-get (nrepl-sync-request:ls-sessions connection) "sessions"))

(defun nrepl-middleware (connection)
  "Get a list of middleware on the nREPL server using CONNECTION."
  (nrepl-dict-get (nrepl-sync-request:ls-middleware connection) "middleware"))

;;; Server

;; The server side process is started by `nrepl-start-server-process' and has a
;; very simple filter that pipes its output directly into its process buffer
;; (*nrepl-server*). The main purpose of this process is to start the actual
;; nrepl communication client (`nrepl-client-filter') when the message "nREPL
;; server started on port ..." is detected.

;; internal variables used for state transfer between nrepl-start-server-process
;; and nrepl-server-filter.
(defvar-local nrepl-on-port-callback nil)

(defun nrepl-server-p (buffer-or-process)
  "Return t if BUFFER-OR-PROCESS is an nREPL server."
  (let ((buffer (if (processp buffer-or-process)
                    (process-buffer buffer-or-process)
                  buffer-or-process)))
    (buffer-local-value 'nrepl-is-server buffer)))

(defun nrepl-start-server-process (directory cmd on-port-callback)
  "Start nREPL server process in DIRECTORY using shell command CMD.
Return a newly created process.  Set `nrepl-server-filter' as the process
filter, which starts REPL process with its own buffer once the server has
started.  ON-PORT-CALLBACK is a function of one argument (server buffer)
which is called by the process filter once the port of the connection has
been determined."
  (let* ((default-directory (or directory default-directory))
         (serv-buf (get-buffer-create
                    (nrepl-server-buffer-name
                     `(:project-dir ,default-directory)))))
    (with-current-buffer serv-buf
      (setq nrepl-is-server t
            nrepl-project-dir default-directory
            nrepl-server-command cmd
            nrepl-on-port-callback on-port-callback))
    (let ((serv-proc (start-file-process-shell-command
                      "nrepl-server" serv-buf cmd)))
      (set-process-filter serv-proc #'nrepl-server-filter)
      (set-process-sentinel serv-proc #'nrepl-server-sentinel)
      (set-process-coding-system serv-proc 'utf-8-unix 'utf-8-unix)
      (message "[nREPL] Starting server via %s"
               (propertize cmd 'face 'font-lock-keyword-face))
      serv-proc)))

(defconst nrepl-listening-unix-address-regexp
  (rx
   (and "nREPL server listening on" (+ " ")
        "nrepl+unix:" (group-n 1 (+ not-newline)))))

(defconst nrepl-listening-inet-address-regexp
  (rx (or
       ;; standard
       (and "nREPL server started on port " (group-n 1 (+ (any "0-9"))))
       ;; babashka and ClojureCLR.  The host is matched greedily, as an
       ;; IPv6 address like ::1 has colons of its own.
       (and "Started nREPL server at "
            (group-n 2 (+ (not (any " \n")))) ":" (group-n 1 (+ (any "0-9"))))))
  "A regexp to search an nREPL's stdout for the address it is listening on.

If it matches, the address components can be extracted using the following
match groups:
1  for the port, and
2  for the host (babashka and ClojureCLR only).")

(defun nrepl--process-plist-put (proc prop val)
  "Change value in PROC's plist of PROP to VAL.
Value is changed using `plist-put', of which see."
  (set-process-plist proc (plist-put (process-plist proc) prop val)))

(defun nrepl-server-filter (process output)
  "Process nREPL server output from PROCESS contained in OUTPUT.

The PROCESS plist is updated as (non-exhaustive list):

:nrepl-server-ready set to t when the server is successfully brought
up."
  ;; In Windows this can be false:
  (let ((server-buffer (process-buffer process)))
    (when (buffer-live-p server-buffer)
      (with-current-buffer server-buffer
        ;; auto-scroll on new output
        (let ((moving (= (point) (process-mark process))))
          (save-excursion
            (goto-char (process-mark process))
            (insert output)
            (ansi-color-apply-on-region (process-mark process) (point))
            (set-marker (process-mark process) (point)))
          (when moving
            (goto-char (process-mark process))
            (when-let* ((win (get-buffer-window)))
              (set-window-point win (point)))))
        ;; detect the port the server is listening on from its output
        (when (null nrepl-endpoint)
          (let ((end (cond
                      ((string-match nrepl-listening-unix-address-regexp output)
                       (let ((path (match-string 1 output)))
                         (message "[nREPL] server started on nrepl+unix:%s" path)
                         (list :host "local-unix-domain-socket"
                               :port path
                               :socket-file path)))
                      ((string-match nrepl-listening-inet-address-regexp output)
                       (let* ((printed-host (match-string 2 output))
                              (tramp-host (file-remote-p default-directory 'host))
                              (container-method (nrepl--tramp-container-method))
                              (port (match-string 1 output))
                              (published (and container-method tramp-host
                                              (nrepl--container-published-port
                                               container-method tramp-host port)))
                              ;; When the server prints a wildcard or loopback
                              ;; address, use the TRAMP host (if any) so we
                              ;; connect to the remote machine, not the local
                              ;; one.  Otherwise trust the printed host.
                              ;; Containers are special: their TRAMP host (the
                              ;; container name) is not a reachable address, so
                              ;; resolve the port the container publishes on
                              ;; the local host instead.
                              (host (cond
                                     (published "localhost")
                                     ((or (null printed-host)
                                          (member printed-host
                                                  '("localhost" "127.0.0.1"
                                                    "0.0.0.0" "::1" "::")))
                                      (or tramp-host "localhost"))
                                     (t printed-host))))
                         (when (and container-method (not published))
                           (message "[nREPL] Warning: container %s doesn't publish port %s; connecting will likely fail (publish it, e.g. `-p %s:%s`, and make sure the server binds 0.0.0.0)"
                                    tramp-host port port port))
                         (when published
                           (message "[nREPL] Container port %s is published on localhost:%s; connecting there" port published))
                         (message "[nREPL] server started on %s" (or published port))
                         (list :host host :port (or published port)))))))
            (when end
              (setq nrepl-endpoint end)
              (nrepl--process-plist-put process :nrepl-server-ready t)
              (when nrepl-on-port-callback
                (funcall nrepl-on-port-callback (process-buffer process))))))))))

(defvar nrepl-close-connection-handler-function nil
  "Function to call to close a client connection buffer.
Called with one argument: the REPL buffer to close.
When nil, client buffers are not cleaned up on server exit.")

(defun nrepl-server-sentinel (process event)
  "Handle nREPL server PROCESS EVENT.
If the nREPL PROCESS failed to initiate and encountered a fatal EVENT
signal, raise an `error'.  Additionally, if the EVENT signal is SIGHUP,
close any existing client connections."
  ;; only interested on fatal signals.
  (unless (process-live-p process)
    (let* ((server-buffer (process-buffer process))
           (clients (seq-filter (lambda (b)
                                  (eq (buffer-local-value 'nrepl-server-buffer b)
                                      server-buffer))
                                (buffer-list))))

      ;; see https://github.com/clojure-emacs/cider/pull/3333
      (when (and (string-match-p "^hangup" event)
                 nrepl-close-connection-handler-function)
        (mapc nrepl-close-connection-handler-function clients))

      (if (process-get process :nrepl-server-ready)
          (progn
            (when server-buffer (kill-buffer server-buffer))
            (message "nREPL server exited."))
        (let ((problem (when (and server-buffer (buffer-live-p server-buffer))
                         (with-current-buffer server-buffer
                           (buffer-substring (point-min) (point-max))))))
          (error "Could not start nREPL server: %s (%S)" problem (string-trim event)))))))

;;; Messages

(defcustom nrepl-log-messages nil
  "If non-nil, log protocol messages to an nREPL messages buffer.
This is extremely useful for debug purposes, as it allows you to inspect
the communication between Emacs and an nREPL server.  Enabling the logging
might have a negative impact on performance, so it's not recommended to
keep it enabled unless you need to debug something."
  :type 'boolean
  :safe #'booleanp
  :package-version '(cider . "0.7.0"))

(defcustom nrepl-message-buffer-max-size 1000000
  "Maximum size for the nREPL message buffer.
Defaults to 1000000 characters, which should be an insignificant
memory burden, while providing reasonable history."
  :type 'integer
  :package-version '(cider . "1.22.0"))

(defcustom nrepl-message-buffer-reduce-denominator 4
  "Divisor by which to reduce message buffer size.
When the maximum size for the nREPL message buffer is exceeded, the size of
the buffer is reduced by one over this value.  Defaults to 4, so that 1/4
of the buffer is removed, which should ensure the buffer's maximum is
reasonably utilized, while limiting the number of buffer shrinking
operations."
  :type 'integer
  :package-version '(cider . "1.22.0"))

(defvar nrepl-messages-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n")   #'next-line)
    (define-key map (kbd "p")   #'previous-line)
    (define-key map (kbd "c")   #'nrepl-clear-messages)
    (define-key map (kbd "TAB") #'forward-button)
    (define-key map (kbd "RET") #'nrepl-log-expand-button)
    (define-key map (kbd "e")   #'nrepl-log-expand-button)
    (define-key map (kbd "E")   #'nrepl-log-expand-all-buttons)
    (define-key map (kbd "<backtab>") #'backward-button)
    map))

(define-derived-mode nrepl-messages-mode special-mode "nREPL Messages"
  "Major mode for displaying nREPL messages.

\\{nrepl-messages-mode-map}"
  (setq-local truncate-lines t)
  (setq-local electric-indent-chars nil)
  (setq-local comment-start ";")
  (setq-local comment-end "")
  (setq-local paragraph-start "(-->\\|(<--")
  (setq-local paragraph-separate "(<--"))

(defun nrepl-decorate-msg (msg type)
  "Decorate nREPL MSG according to its TYPE."
  (pcase type
    (`request (cons '--> (cdr msg)))
    (`response (cons '<-- (cdr msg)))))

(defun nrepl-log-message (msg type)
  "Log the nREPL MSG.
TYPE is either request or response.  The message is logged to a buffer
described by `nrepl-message-buffer-name-template'."
  (when nrepl-log-messages
    ;; Prepend a time-stamp pair to a fresh head, sharing the original
    ;; cdr as the tail.  Using `nrepl-plist-put' here would mutate the
    ;; live message dict, so downstream response handlers would see an
    ;; unexpected "time-stamp" key appearing on the response they got.
    (setq msg (cons (car msg)
                    (cons "time-stamp"
                          (cons (format-time-string "%Y-%m-%0d %H:%M:%S.%N")
                                (cdr msg)))))
    (let ((log-buffer (nrepl-messages-buffer (current-buffer))))
      (with-current-buffer log-buffer
        (setq buffer-read-only nil)
        ;; Snapshot which windows were already at end-of-buffer before we
        ;; insert, so we only auto-follow those.  Windows the user has
        ;; scrolled back to read history are left where they are.
        (let ((following (seq-filter
                          (lambda (w) (= (window-point w) (point-max)))
                          (get-buffer-window-list log-buffer nil t))))
          (when (> (buffer-size) nrepl-message-buffer-max-size)
            (goto-char (/ (buffer-size) nrepl-message-buffer-reduce-denominator))
            (re-search-forward "^(" nil t)
            (delete-region (point-min) (- (point) 1)))
          (goto-char (point-max))
          (nrepl-log-pp-object (nrepl-decorate-msg msg type)
                               (nrepl-log--message-face (nrepl-plist-get (cdr msg) "id"))
                               t)
          (dolist (w following)
            (set-window-point w (point-max))))
        (setq buffer-read-only t)))))

(defun nrepl-toggle-message-logging ()
  "Toggle the value of `nrepl-log-messages' between nil and t.

This in effect enables or disables the logging of nREPL messages."
  (interactive)
  (setq nrepl-log-messages (not nrepl-log-messages))
  (if nrepl-log-messages
      (message "nREPL message logging enabled")
    (message "nREPL message logging disabled")))

(defun nrepl-clear-messages ()
  "Wipe the current nREPL messages buffer."
  (interactive)
  (unless (derived-mode-p 'nrepl-messages-mode)
    (user-error "Not in an `nrepl-messages-mode' buffer"))
  (let ((inhibit-read-only t))
    (erase-buffer)))

(defun nrepl-show-messages ()
  "Pop up an nREPL messages buffer.
With more than one active connection, prompt for which one to show.
When message logging is disabled (`nrepl-log-messages'), offer to enable
it; the log then fills as nREPL traffic flows."
  (interactive)
  (let ((buffers (seq-filter (lambda (b)
                               (with-current-buffer b
                                 (derived-mode-p 'nrepl-messages-mode)))
                             (buffer-list))))
    (pcase (length buffers)
      (1 (pop-to-buffer (car buffers)))
      (0 (cond
          (nrepl-log-messages
           (user-error "No nREPL messages have been logged yet (logging is on)"))
          ((y-or-n-p "Message logging is disabled; enable it? ")
           (setq nrepl-log-messages t)
           (message "Enabled nREPL message logging; the log will fill as traffic flows"))))
      (_ (pop-to-buffer
          (get-buffer
           (completing-read "nREPL messages buffer: "
                            (let ((names (mapcar #'buffer-name buffers)))
                              (lambda (string pred action)
                                (if (eq action 'metadata)
                                    '(metadata (category . buffer))
                                  (complete-with-action action names string pred))))
                            nil t)))))))

;; The colors below are a qualitative palette: their only job is to tell one
;; message exchange from the next, so they default to eight distinct hues
;; rather than inheriting semantic font-lock faces (which would imply meaning
;; that isn't there, and would collapse into weight/slant differences on themes
;; that don't distinguish font-lock by color).  Each hue has a darker variant
;; for light backgrounds and a brighter one for dark backgrounds; remap or
;; customize the faces to taste.

(defface nrepl-message-1-face
  '((((background light)) :foreground "#2166ac")
    (t :foreground "#6cb6ff"))
  "Face 1 of the palette cycled through when coloring nREPL messages."
  :package-version '(cider . "2.0.0"))

(defface nrepl-message-2-face
  '((((background light)) :foreground "#b35900")
    (t :foreground "#e8a15a"))
  "Face 2 of the palette cycled through when coloring nREPL messages."
  :package-version '(cider . "2.0.0"))

(defface nrepl-message-3-face
  '((((background light)) :foreground "#237a23")
    (t :foreground "#89c559"))
  "Face 3 of the palette cycled through when coloring nREPL messages."
  :package-version '(cider . "2.0.0"))

(defface nrepl-message-4-face
  '((((background light)) :foreground "#a3187a")
    (t :foreground "#f57ac8"))
  "Face 4 of the palette cycled through when coloring nREPL messages."
  :package-version '(cider . "2.0.0"))

(defface nrepl-message-5-face
  '((((background light)) :foreground "#00808b")
    (t :foreground "#4fcfc4"))
  "Face 5 of the palette cycled through when coloring nREPL messages."
  :package-version '(cider . "2.0.0"))

(defface nrepl-message-6-face
  '((((background light)) :foreground "#c62828")
    (t :foreground "#ff6e6e"))
  "Face 6 of the palette cycled through when coloring nREPL messages."
  :package-version '(cider . "2.0.0"))

(defface nrepl-message-7-face
  '((((background light)) :foreground "#7b2fa3")
    (t :foreground "#c58af0"))
  "Face 7 of the palette cycled through when coloring nREPL messages."
  :package-version '(cider . "2.0.0"))

(defface nrepl-message-8-face
  '((((background light)) :foreground "#8a6d00")
    (t :foreground "#d4b24a"))
  "Face 8 of the palette cycled through when coloring nREPL messages."
  :package-version '(cider . "2.0.0"))

(defcustom nrepl-message-faces
  '(nrepl-message-1-face nrepl-message-2-face nrepl-message-3-face
    nrepl-message-4-face nrepl-message-5-face nrepl-message-6-face
    nrepl-message-7-face nrepl-message-8-face)
  "Faces cycled through when coloring the messages buffer.
Each message is assigned a face based on its id, so the requests and
responses belonging to the same exchange share a color.  The defaults are a
palette of eight distinct hues (with light- and dark-background variants) so
that adjacent exchanges stay easy to tell apart on any theme."
  :type '(repeat face)
  :package-version '(cider . "2.0.0"))

(defcustom nrepl-message-colors nil
  "Colors used in the messages buffer.
When non-nil, this list of color names takes precedence over
`nrepl-message-faces'."
  :type '(choice (const :tag "Use nrepl-message-faces" nil)
                 (repeat color)))
(make-obsolete-variable 'nrepl-message-colors 'nrepl-message-faces "2.0.0")

(defun nrepl-log-expand-button (&optional button)
  "Expand the objects hidden in BUTTON's :nrepl-object property.
BUTTON defaults the button at point."
  (interactive)
  (if-let* ((button (or button (button-at (point)))))
      (let* ((start (overlay-start button))
             (end   (overlay-end   button))
             (obj   (overlay-get button :nrepl-object))
             (inhibit-read-only t))
        (save-excursion
          (goto-char start)
          (delete-overlay button)
          (delete-region start end)
          (nrepl-log-pp-object obj)
          (delete-char -1)))
    (error "No button at point")))

(defun nrepl-log-expand-all-buttons ()
  "Expand all buttons in nREPL log buffer."
  (interactive)
  (if (not (eq major-mode 'nrepl-messages-mode))
      (user-error "Not in a `nrepl-messages-mode'")
    (save-excursion
      (let* ((pos (point-min))
             (button (next-button pos)))
        (while button
          (setq pos (overlay-start button))
          (nrepl-log-expand-button button)
          (setq button (next-button pos)))))))

(defun nrepl-log--expand-button-mouse (event)
  "Expand the text hidden under overlay button.
EVENT gives the button position on window."
  (interactive "e")
  (pcase (elt event 1)
    (`(,window ,_ ,_ ,_ ,_ ,point . ,_)
     (with-selected-window window
       (nrepl-log-expand-button (button-at point))))))

(defun nrepl-log-insert-button (label object)
  "Insert button with LABEL and :nrepl-object property as OBJECT."
  (insert-button label
                 :nrepl-object object
                 'action #'nrepl-log-expand-button
                 'face 'link
                 'help-echo "RET: Expand object."
                 ;; Workaround for bug#1568 (don't use local-map here; it
                 ;; overwrites major mode map.)
                 'keymap `(keymap (mouse-1 . nrepl-log--expand-button-mouse)))
  (insert "\n"))

(defun nrepl-log--message-face (id)
  "Return the face to use when pretty-printing the nREPL message with ID.
The obsolete `nrepl-message-colors' takes precedence when customized, in
which case an anonymous face with the matching foreground color is
returned.  If ID is nil, return nil."
  (when id
    (let ((idx (string-to-number id)))
      (if nrepl-message-colors
          `(:foreground ,(nth (mod idx (length nrepl-message-colors))
                              nrepl-message-colors))
        (nth (mod idx (length nrepl-message-faces)) nrepl-message-faces)))))

(defconst nrepl-log--special-keys '("id" "op" "session" "time-stamp")
  "Keys that are displayed first, in this order, in `nrepl-log--pp-listlike'.")

(defun nrepl-log--pp-listlike (object &optional face button)
  "Pretty print nREPL list like OBJECT.
FACE and BUTTON are as in `nrepl-log-pp-object'."
  (cl-flet ((color (str)
                   (propertize str 'face
                               (if face
                                   (list '(:weight ultra-bold) face)
                                 '(:weight ultra-bold)))))
    (let ((head (format "(%s" (car object))))
      (insert (color head))
      (if (null (cdr object))
          (insert ")\n")
        ;; Walk the plist once: bucket pairs whose key is in
        ;; `nrepl-log--special-keys' into a fixed-position vector so they
        ;; emit in canonical order, collect the rest in insertion order,
        ;; and track the widest key for column alignment.  Replaces a
        ;; pipeline that copy-sequence'd, partitioned, sorted, mapped,
        ;; filtered, removed, and concatenated the plist for every message.
        (let* ((indent (+ 2 (- (current-column) (length head))))
               (specials (make-vector (length nrepl-log--special-keys) nil))
               (others nil)
               (longest-name 0))
          (cl-loop for (k v) on (cdr object) by #'cddr
                   do (setq longest-name (max longest-name (length k)))
                   do (let ((idx (cl-position k nrepl-log--special-keys :test #'equal)))
                        (if idx
                            (aset specials idx (cons k v))
                          (push (cons k v) others))))
          (insert "\n")
          (let ((indent-str (make-string indent ?\s))
                ;; Only highlight top-level keys.
                (face (unless (eq (car object) 'dict) 'font-lock-keyword-face)))
            (dolist (pair (nconc (delq nil (append specials nil)) (nreverse others)))
              (let* ((k (car pair))
                     (v (cdr pair))
                     (spaces-str (make-string (- longest-name (length k)) ?\s)))
                (insert indent-str (propertize k 'face face) spaces-str " ")
                (nrepl-log-pp-object v nil button))))
          (when (eq (car object) 'dict)
            (delete-char -1))
          (insert (color ")\n")))))))

(defun nrepl-log-pp-object (object &optional face button)
  "Pretty print nREPL OBJECT, its delimiters colored with FACE.
FACE can be a face symbol or an anonymous face.  If BUTTON is non-nil, try
making a button from OBJECT instead of inserting it into the buffer."
  (let ((min-dict-fold-size   1)
        (min-list-fold-size   10)
        (min-string-fold-size 60))
    (if-let* ((head (car-safe object)))
        ;; list-like objects
        (cond
         ;; top level dicts (always expanded)
         ((memq head '(<-- -->))
          (nrepl-log--pp-listlike object face button))
         ;; inner dicts
         ((eq head 'dict)
          (if (and button (> (length object) min-dict-fold-size))
              (nrepl-log-insert-button "(dict ...)" object)
            (nrepl-log--pp-listlike object face button)))
         ;; lists
         (t
          (if (and button (> (length object) min-list-fold-size))
              (nrepl-log-insert-button (format "(%s ...)" (prin1-to-string head)) object)
            (prin1 object (current-buffer))
            (insert "\n"))))
      ;; non-list objects
      (if (stringp object)
          (if (and button (> (length object) min-string-fold-size))
              (nrepl-log-insert-button (format "\"%s...\"" (substring object 0 min-string-fold-size)) object)
            (insert (prin1-to-string object) "\n"))
        (prin1 object (current-buffer))
        (insert "\n")))))

(defun nrepl-messages-buffer (conn)
  "Return or create the buffer for CONN.
The default buffer name is *nrepl-messages connection*."
  (with-current-buffer conn
    (or (and (buffer-live-p nrepl-messages-buffer)
             nrepl-messages-buffer)
        (setq nrepl-messages-buffer
              (let ((buffer (get-buffer-create
                             (nrepl-messages-buffer-name
                              (or nrepl-connect-params
                                  nrepl-endpoint)))))
                (with-current-buffer buffer
                  (buffer-disable-undo)
                  (nrepl-messages-mode)
                  buffer))))))

(defun nrepl-error-buffer ()
  "Return or create the buffer.
The default buffer name is *nrepl-error*."
  (or (get-buffer nrepl-error-buffer-name)
      (let ((buffer (get-buffer-create nrepl-error-buffer-name)))
        (with-current-buffer buffer
          (buffer-disable-undo)
          (nrepl--ensure-fundamental-mode)
          buffer))))

(defun nrepl-log-error (msg)
  "Log the given MSG to the buffer given by `nrepl-error-buffer'."
  (with-current-buffer (nrepl-error-buffer)
    (setq buffer-read-only nil)
    (goto-char (point-max))
    (insert msg)
    (when-let* ((win (get-buffer-window)))
      (set-window-point win (point-max)))
    (setq buffer-read-only t)))

(provide 'nrepl-client)

;;; nrepl-client.el ends here
