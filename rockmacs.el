;;; rockmacs.el --- Rocket.Chat client for Emacs  -*- lexical-binding: t; -*-

;; Author: rockmacs contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (websocket "1.15"))
;; Keywords: comm, chat
;; URL: https://example.invalid/rockmacs

;;; Commentary:

;; A lean Rocket.Chat client.  Built-in facilities are used wherever
;; possible: native JSON (`json-parse-buffer' / `json-serialize'),
;; `url.el' over GnuTLS, `sqlite-open' for a small cache and
;; `notifications.el' for desktop notifications.  The only hard
;; third-party dependency is `websocket.el' (Emacs has no built-in
;; WebSocket client).  `treemacs' is used for the room list when it is
;; installed; otherwise a `tabulated-list-mode' sidebar is shown.
;;
;; Actions go through the REST API; the realtime DDP websocket is used
;; only for push events.
;;
;; Quick start:
;;
;;   (setq rockmacs-server "https://chat.example.com")
;;   ;; ~/.authinfo.gpg:
;;   ;;   machine chat.example.com login <user-id> password <personal-access-token>
;;   M-x rockmacs-connect

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'url-parse)
(require 'parse-time)

(defgroup rockmacs nil
  "Rocket.Chat client."
  :group 'comm
  :prefix "rockmacs-")

(defcustom rockmacs-server nil
  "Base URL of the Rocket.Chat server, e.g. \"https://chat.example.com\"."
  :type '(choice (const nil) string))

(defcustom rockmacs-auth-method 'password
  "How to authenticate.
`password': username (or e-mail) and password, like the web and
desktop clients.  LDAP is used automatically when the server has it
enabled; two-factor codes are prompted for.
`token': login = user id, secret = a Personal Access Token."
  :type '(choice (const password) (const token)))

(defcustom rockmacs-remember-session t
  "When non-nil, keep the session token in the cache database.
The next `rockmacs-connect' then skips the password prompt, like
the desktop client.  `rockmacs-logout' forgets it."
  :type 'boolean)

(defcustom rockmacs-history-count 50
  "Number of messages fetched per history request."
  :type 'natnum)

(defcustom rockmacs-cache-file
  (locate-user-emacs-file "rockmacs-cache.sqlite")
  "SQLite file caching the room list between sessions; nil disables it."
  :type '(choice (const nil) file))

(defvar rockmacs-connected-hook nil
  "Hook run after the REST login succeeded and the room list is loaded.")

(defvar rockmacs-reconnected-hook nil
  "Hook run after the realtime connection was re-established.")

;;;; Account state

(cl-defstruct (rockmacs-account (:constructor rockmacs-account--create)
                                (:copier nil))
  url            ; base URL without trailing slash
  host           ; host name, for auth-source
  uid            ; user id
  token          ; auth token
  me             ; alist of the logged-in user
  version        ; server version string
  ddp)           ; `rockmacs-ddp' connection

(defvar rockmacs--account nil
  "The current `rockmacs-account', or nil when disconnected.")

(defun rockmacs--account ()
  "Return the current account or signal an error."
  (or rockmacs--account (user-error "Rockmacs: not connected")))

(defun rockmacs-my-username ()
  "Return the username of the logged-in user."
  (when rockmacs--account
    (alist-get 'username (rockmacs-account-me rockmacs--account))))

(defun rockmacs-version>= (version)
  "Non-nil if the server version is at least VERSION (a string)."
  (when-let* ((acct rockmacs--account)
              (v (rockmacs-account-version acct)))
    (ignore-errors
      (version-list-<= (version-to-list version)
                       (version-to-list (car (split-string v "[-+]")))))))

;;;; Utilities

(defun rockmacs-ts (ts)
  "Normalize a Rocket.Chat timestamp TS to a float (seconds since epoch).
TS is an ISO-8601 string (REST), an alist with `$date' in ms (DDP),
a number of milliseconds, or nil."
  (cond
   ((null ts) nil)
   ((stringp ts) (float-time (parse-iso8601-time-string ts)))
   ((numberp ts) (/ ts 1000.0))
   ((consp ts) (rockmacs-ts (alist-get '$date ts)))))

(defun rockmacs-iso8601 (time)
  "Format TIME (float seconds) as an ISO-8601 UTC string with ms."
  (format-time-string "%Y-%m-%dT%H:%M:%S.%3NZ" time t))

(defun rockmacs-random-id (&optional len)
  "Return a random Meteor-style id of LEN (default 17) characters."
  (let ((chars "23456789ABCDEFGHJKLMNPQRSTWXYZabcdefghijkmnopqrstuvwxyz"))
    (apply #'string
           (cl-loop repeat (or len 17)
                    collect (aref chars (random (length chars)))))))

;;;; Global commands

;;;###autoload
(defvar-keymap rockmacs-prefix-map
  :doc "Global rockmacs commands.  Bind it to a prefix, e.g.
  (keymap-global-set \"C-c r\" rockmacs-prefix-map)
which-key shows the descriptions after the prefix."
  "c" '("connect" . rockmacs-connect)
  "b" '("switch room" . rockmacs-switch-room)
  "s" '("show room list" . rockmacs-sidebar)
  "m" '("direct message" . rockmacs-direct-message)
  "d" '("disconnect" . rockmacs-disconnect)
  "l" '("log out" . rockmacs-logout)
  "R" '("reload rockmacs" . rockmacs-reload)
  "D" '("diagnose connection" . rockmacs-diagnose))

;;;; Connect / disconnect

(declare-function rockmacs-auth-credentials "rockmacs-auth")
(declare-function rockmacs-http-request "rockmacs-http")
(declare-function rockmacs-store-reset "rockmacs-store")
(declare-function rockmacs-store-sync-rooms "rockmacs-store")
(declare-function rockmacs-store-cache-load "rockmacs-store")
(declare-function rockmacs-store-kv-get "rockmacs-store")
(declare-function rockmacs-store-kv-put "rockmacs-store")
(declare-function rockmacs-ddp-start "rockmacs-ddp")
(declare-function rockmacs-ddp-stop "rockmacs-ddp")
(declare-function rockmacs-sidebar "rockmacs-tree")
(declare-function rockmacs-notify-setup "rockmacs-notify")
(declare-function rockmacs-notify-teardown "rockmacs-notify")

;;;###autoload
(defun rockmacs-connect (&optional server)
  "Connect to the Rocket.Chat SERVER (default `rockmacs-server')."
  (interactive
   (list (if (or current-prefix-arg (not rockmacs-server))
             (read-string "Server URL: " rockmacs-server)
           rockmacs-server)))
  (require 'rockmacs-auth)
  (require 'rockmacs-http)
  (require 'rockmacs-store)
  (require 'rockmacs-ddp)
  (require 'rockmacs-tree)
  (require 'rockmacs-room)
  (require 'rockmacs-notify)
  (when rockmacs--account (rockmacs-disconnect))
  (let* ((url (string-trim-right server "/+"))
         (host (url-host (url-generic-parse-url url)))
         (acct (rockmacs-account--create :url url :host host)))
    (setq rockmacs--account acct)
    (rockmacs-store-reset)
    (rockmacs-store-cache-load host)
    (rockmacs--login acct)))

(defun rockmacs--fetch-version (acct then)
  "Store the server version of ACCT, then call THEN.
Uses /api/info (not under /api/v1).  Newer servers reveal the
version only to authenticated users, so this runs after login.
Failure is not fatal: version switches then use the legacy API."
  (let ((done (lambda (info)
                (setf (rockmacs-account-version acct)
                      (or (alist-get 'version info)
                          (alist-get 'version (alist-get 'info info))))
                (funcall then))))
    (rockmacs-http-request
     "GET" "/api/info"
     :callback done
     :errback (lambda (err &rest _)
                (message "Rockmacs: server version unknown (%s)" err)
                (funcall done nil)))))

(defun rockmacs--login (acct)
  "Authenticate ACCT: reuse a saved session, else log in afresh."
  (let ((saved (and rockmacs-remember-session
                    (rockmacs-store-kv-get (rockmacs-account-host acct) "session"))))
    (if (not saved)
        (rockmacs--login-fresh acct)
      (setf (rockmacs-account-uid acct) (car saved)
            (rockmacs-account-token acct) (cdr saved))
      (rockmacs-http-request
       "GET" "me"
       :callback (lambda (me) (rockmacs--logged-in acct me))
       :errback (lambda (&rest _)
                  ;; expired or revoked: forget it and ask again
                  (rockmacs-store-kv-put (rockmacs-account-host acct) "session" nil)
                  (rockmacs--login-fresh acct))))))

(defun rockmacs--login-fresh (acct &optional ask)
  "Log ACCT in with credentials from auth-source or the minibuffer.
ASK non-nil skips auth-source and prompts."
  (pcase-let ((`(,login . ,secret) (rockmacs-auth-credentials
                                    (rockmacs-account-host acct) ask)))
    (pcase rockmacs-auth-method
      ('token
       (setf (rockmacs-account-uid acct) login
             (rockmacs-account-token acct) secret)
       (rockmacs-http-request
        "GET" "me"
        :callback (lambda (me) (rockmacs--logged-in acct me))
        :errback (lambda (err &rest _) (rockmacs--login-failed acct err))))
      (_
       ;; Same decision as the web/desktop login form.
       (rockmacs-http-request
        "GET" "settings.public" :auth nil
        :params '((_id . "LDAP_Enable"))
        :callback
        (lambda (resp)
          (let ((ldap (seq-some (lambda (st) (and (equal (alist-get '_id st) "LDAP_Enable")
                                                  (alist-get 'value st)))
                                (alist-get 'settings resp))))
            (rockmacs--login-password acct login secret ldap)))
        :errback
        (lambda (&rest _) (rockmacs--login-password acct login secret nil)))))))

(defun rockmacs--login-password (acct login secret ldap &optional code tries)
  "Log ACCT in with LOGIN and SECRET.
LDAP non-nil sends the LDAP login payload.  CODE is a 2FA code;
TRIES counts 2FA attempts."
  (rockmacs-http-request
   "POST" "login"
   :auth nil
   :body `(,@(if ldap
                 `((ldap . t) (username . ,login) (ldapPass . ,secret)
                   (ldapOptions . ,(make-hash-table)))
               `((user . ,login) (password . ,secret)))
           ,@(when code `((code . ,code))))
   :callback
   (lambda (resp)
     (let ((data (alist-get 'data resp)))
       (setf (rockmacs-account-uid acct) (alist-get 'userId data)
             (rockmacs-account-token acct) (alist-get 'authToken data))
       (when rockmacs-remember-session
         (rockmacs-store-kv-put (rockmacs-account-host acct) "session"
                                (cons (alist-get 'userId data)
                                      (alist-get 'authToken data))))
       (rockmacs--logged-in acct (alist-get 'me data))))
   :errback
   (lambda (err &rest _)
     (let ((tries (or tries 0)))
       (if (and (member err '("totp-required" "totp-invalid")) (< tries 3))
           (rockmacs--login-password
            acct login secret ldap
            (read-string
             (if (equal err "totp-invalid")
                 "Wrong code.  Two-factor code: "
               "Two-factor code (authenticator app or e-mail): "))
            (1+ tries))
         (if ldap
             ;; LDAP payload refused: try the plain form, which servers
             ;; with an LDAP password hook also accept.
             (rockmacs--login-password acct login secret nil code tries)
           (rockmacs--login-failed acct err)))))))

(defun rockmacs--login-failed (acct err)
  "Report the failed login of ACCT with ERR; offer to retry by hand."
  (if (and (eq rockmacs--account acct)
           (y-or-n-p (format "Rockmacs: login to %s failed (%s).  Enter credentials again? "
                             (rockmacs-account-host acct) err)))
      (rockmacs--login-fresh acct t)
    (when (eq rockmacs--account acct) (setq rockmacs--account nil))
    (message "Rockmacs: login to %s failed: %s" (rockmacs-account-host acct) err)))

(defun rockmacs--logged-in (acct me)
  "Finish connecting ACCT as user ME (alist; fetched if nil)."
  (if (null me)
      (rockmacs-http-request "GET" "me"
                             :callback (lambda (m) (rockmacs--logged-in acct m)))
    (setf (rockmacs-account-me acct) me)
    (rockmacs--fetch-version
     acct
     (lambda ()
       (message "Rockmacs: connected to %s (server %s) as %s"
                (rockmacs-account-host acct)
                (or (rockmacs-account-version acct) "?")
                (alist-get 'username me))
       (rockmacs-notify-setup)
       (rockmacs-sidebar)
       (rockmacs-store-sync-rooms
        (lambda () (run-hooks 'rockmacs-connected-hook)))
       (rockmacs-ddp-start acct)))))

;;;###autoload
(defun rockmacs-disconnect ()
  "Close the realtime connection and forget the session."
  (interactive)
  (when rockmacs--account
    (rockmacs-ddp-stop rockmacs--account)
    (rockmacs-notify-teardown)
    (setq rockmacs--account nil)
    (message "Rockmacs: disconnected")))

;;;###autoload
(defun rockmacs-logout ()
  "Log out on the server, forget the saved session and disconnect."
  (interactive)
  (when-let* ((acct rockmacs--account))
    (rockmacs-store-kv-put (rockmacs-account-host acct) "session" nil)
    (rockmacs-http-request "POST" "logout" :errback #'ignore)
    (rockmacs-disconnect)))

;;;###autoload
(defun rockmacs-reload ()
  "Reload all rockmacs files (picks up a rebuild without restarting)."
  (interactive)
  (when rockmacs--account (rockmacs-disconnect))
  (dolist (f (quote (rockmacs rockmacs-auth rockmacs-http rockmacs-store rockmacs-ddp rockmacs-image rockmacs-avatar rockmacs-emoji
                        rockmacs-render rockmacs-room rockmacs-tree
                        rockmacs-treemacs rockmacs-notify rockmacs-diag)))
    (when (featurep f) (load (symbol-name f) nil t)))
  (message "Rockmacs reloaded"))

(provide 'rockmacs)
;;; rockmacs.el ends here
