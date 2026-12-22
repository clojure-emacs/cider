;;; cider-profile.el --- CIDER support for profiling  -*- lexical-binding: t; -*-

;; Copyright © 2014-2026 Edwin Watkeys and CIDER contributors

;; Author: Edwin Watkeys <edw@poseur.com>
;;         Juan E. Maya <jmayaalv@gmail.com>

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

;; Provides coarse-grained interactive profiling support.
;; Based on earlier work by Edwin Watkeys (https://github.com/thunknyc/nrepl-profile).

;;; Code:

(require 'cider-client)
(require 'cider-common) ; for `cider-auto-select-buffer-p'
(require 'cider-popup)
(require 'cider-eval)
(require 'cider-inspector)
(require 'cider-util) ; for `cider-symbol-at-point'
(require 'seq)
(require 'transient)


(defconst cider-profile-easy-menu
  '("Profile"
    ["Toggle var profiling" cider-profile-toggle]
    ["Toggle namespace profiling" cider-profile-ns-toggle]
    ["List what's profiled" cider-profile-list]
    ["Stop profiling everything" cider-unprofile-all]
    "--"
    ["Display summary" cider-profile-summary]
    ["Clear data" cider-profile-clear])
  "CIDER profiling submenu (for the menu bar).")

;;;###autoload (autoload 'cider-profile-map "cider-profile" "CIDER profiling keymap." nil 'keymap)
(defvar cider-profile-map
  (let ((map (define-prefix-command 'cider-profile-map)))
    (define-key map (kbd "t") #'cider-profile-toggle)
    (define-key map (kbd "C-t") #'cider-profile-toggle)
    (define-key map (kbd "c") #'cider-profile-clear)
    (define-key map (kbd "C-c") #'cider-profile-clear)
    (define-key map (kbd "s") #'cider-profile-summary)
    (define-key map (kbd "C-s") #'cider-profile-summary)
    (define-key map (kbd "n") #'cider-profile-ns-toggle)
    (define-key map (kbd "C-n") #'cider-profile-ns-toggle)
    (define-key map (kbd "l") #'cider-profile-list)
    (define-key map (kbd "u") #'cider-unprofile-all)
    map)
  "CIDER profiler keymap, grouping the profiling commands.
No longer bound by default - `C-c C-=' opens `cider-profile-menu' instead - but
retained so existing user bindings into this prefix keep working.")

;;;###autoload (autoload 'cider-profile-menu "cider-profile" "Menu for CIDER's profiling commands." t)
(transient-define-prefix cider-profile-menu ()
  "Transient menu for CIDER's profiling commands."
  [["Profile"
    ("t" "Toggle var profiling" cider-profile-toggle)
    ("n" "Toggle namespace profiling" cider-profile-ns-toggle)
    ("l" "List what's profiled" cider-profile-list)
    ("u" "Stop profiling everything" cider-unprofile-all)]
   ["Data"
    ("s" "Display summary" cider-profile-summary)
    ("c" "Clear data" cider-profile-clear)]]
  [:hide (lambda () t)
   ("C-t" "Toggle var profiling" cider-profile-toggle)
   ("C-n" "Toggle namespace profiling" cider-profile-ns-toggle)
   ("C-s" "Display summary" cider-profile-summary)
   ("C-c" "Clear data" cider-profile-clear)]
  (interactive)
  (cider--setup-menu 'cider-profile-menu))

(defun cider-profile--make-response-handler (handler &optional buffer)
  "Make a response handler that calls HANDLER with the response value.
HANDLER takes one argument (the value).  Some replies carry no value and
report their outcome as a \"profile-\" status instead, in which case
HANDLER is called with that status.  BUFFER, defaulting to the current
buffer, is used by the global nREPL handlers (e.g. error)."
  (let ((eval-handler (cider-make-eval-handler
                       :buffer (or buffer (current-buffer))
                       :on-value handler)))
    (lambda (response)
      (when-let* ((status (seq-find (lambda (status)
                                      (string-prefix-p "profile-" status))
                                    (nrepl-dict-get response "status"))))
        (funcall handler status))
      (funcall eval-handler response))))

;;;###autoload
(defun cider-profile-ns-toggle (&optional query)
  "Toggle profiling for the ns associated with optional QUERY.

If optional argument QUERY is non-nil, prompt for ns.  Otherwise use
current ns."
  (interactive "P")
  (let ((ns (if query
                (cider--read-ns "Toggle profiling for ns" (cider-current-ns))
              (cider-current-ns))))
    (cider-nrepl-send-request
     `("op" "cider/profile-toggle-ns"
       "ns" ,ns)
     (cider-profile--make-response-handler
      (lambda (value)
        (pcase value
          ("profiled" (message "Profiling enabled for %s" ns))
          ("unprofiled" (message "Profiling disabled for %s" ns))))))))

;;;###autoload
(defun cider-profile-toggle (query)
  "Toggle profiling for a var.
Defaults to the symbol at point.  With a prefix arg QUERY, or when there is
no symbol at point, prompt for the var."
  (interactive "P")
  (let ((toggle
         (lambda (sym)
           (let ((ns (cider-current-ns)))
             (cider-nrepl-send-request
              `("op" "cider/profile-toggle-var"
                "ns" ,ns
                "sym" ,sym)
              (cider-profile--make-response-handler
               (lambda (value)
                 (pcase value
                   ("profiled" (message "Profiling enabled for %s/%s" ns sym))
                   ("unprofiled" (message "Profiling disabled for %s/%s" ns sym))
                   ("profile-no-such-var" (message "Var %s/%s not found" ns sym))
                   ("profile-invalid-var"
                    (message "Var %s/%s can't be profiled because it isn't a function"
                             ns sym))))))))))
    (if-let* ((sym (and (not query) (cider-symbol-at-point))))
        (funcall toggle sym)
      (cider-read-symbol-name "Toggle profiling for var: " toggle))))

;;; What's profiled

(defconst cider-profiled-buffer "*cider-profiled*"
  "The name of the buffer listing the profiled vars and namespaces.")

(defun cider-profile--var-ns (var)
  "Return the namespace of VAR, a qualified name like \"my.ns/my-fn\"."
  (car (split-string var "/")))

(defun cider-profile-list--render (nses vars)
  "Render the profiled NSES and VARS in `cider-profiled-buffer'.
The server lists the functions of a profiled namespace among the VARS as
well.  Those are left out here, as the namespace stands for them."
  (let ((vars (seq-remove (lambda (var) (member (cider-profile--var-ns var) nses))
                          vars)))
    (with-current-buffer (cider-popup-buffer cider-profiled-buffer
                                             (cider-auto-select-buffer-p 'profile 'default)
                                             (cider--preferred-clojure-mode))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (when nses
          (insert ";; Profiled namespaces\n")
          (dolist (ns (sort (copy-sequence nses) #'string<))
            (insert ns "\n"))
          (insert "\n"))
        (when vars
          (insert ";; Profiled vars\n")
          (dolist (var (sort (copy-sequence vars) #'string<))
            (insert var "\n")))
        (goto-char (point-min))))))

;;;###autoload
(defun cider-profile-list ()
  "Display the vars and namespaces that are being profiled."
  (interactive)
  (let* ((response (cider-nrepl-sync-request '("op" "cider/profile-list")))
         (vars (nrepl-dict-get response "vars"))
         (nses (nrepl-dict-get response "namespaces")))
    (if (and (null vars) (null nses))
        (message "Nothing is being profiled")
      (cider-profile-list--render nses vars))))

;;;###autoload
(defun cider-unprofile-all ()
  "Stop profiling every var and namespace that's being profiled.
The data collected so far stays, see `cider-profile-clear' for that."
  (interactive)
  (cider-nrepl-send-request
   '("op" "cider/unprofile")
   (cider-profile--make-response-handler
    (lambda (value)
      (when (equal value "unprofiled")
        (message "Stopped profiling everything"))))))

;;;###autoload
(defun cider-profile-summary ()
  "Display a summary of currently collected profile data."
  (interactive)
  (cider-inspector--render-value
   (cider-nrepl-sync-request '("op" "cider/profile-summary"))))

;;;###autoload
(defun cider-profile-clear ()
  "Clear any collected profile data."
  (interactive)
  (cider-nrepl-send-request
   '("op" "cider/profile-clear")
   (cider-profile--make-response-handler
    (lambda (value)
      (when (equal value "profile-cleared")
        (message "Cleared profile data"))))))

(provide 'cider-profile)

;;; cider-profile.el ends here
