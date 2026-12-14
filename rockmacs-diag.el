;;; rockmacs-diag.el --- Connection diagnostics  -*- lexical-binding: t; -*-

;;; Commentary:

;; M-x rockmacs-diagnose walks through every step of connecting and
;; reports what the server answers.  Passwords and tokens are never
;; written to the report.  A session created by the test is logged
;; out again.

;;; Code:

(require 'rockmacs)
(require 'rockmacs-http)
(require 'rockmacs-auth)

(defun rockmacs-diag--call (method endpoint &rest args)
  "Run a REST request synchronously; return (OK . RESULT).
METHOD, ENDPOINT and ARGS are as for `rockmacs-http-request'."
  (let (done)
    (apply #'rockmacs-http-request method endpoint
           :callback (lambda (r) (setq done (cons t r)))
           :errback (lambda (e &rest _) (setq done (cons nil e)))
           :retries 0
           args)
    (with-timeout (20 (setq done (cons nil "timeout after 20s")))
      (while (not done) (accept-process-output nil 0.05)))
    done))

;;;###autoload
(defun rockmacs-diagnose (&optional server)
  "Test each connection step to SERVER and show the results."
  (interactive)
  (let* ((url (string-trim-right (or server rockmacs-server
                                     (read-string "Server URL: "))
                                 "/+"))
         (host (url-host (url-generic-parse-url url)))
         (rockmacs--account (rockmacs-account--create :url url :host host))
         (out (get-buffer-create "*rockmacs-diagnose*"))
         (line (lambda (fmt &rest a)
                 (with-current-buffer out
                   (goto-char (point-max))
                   (insert (apply #'format fmt a) "\n"))
                 (redisplay))))
    (with-current-buffer out (erase-buffer))
    (pop-to-buffer out)
    (funcall line "rockmacs loaded from: %s" (symbol-file 'rockmacs-connect))
    (funcall line "basic-auth guard installed: %s"
             (if (advice-member-p #'rockmacs-http--no-basic-auth
                                  'url-http-handle-authentication)
                 "yes" "NO (stale code: restart Emacs)"))
    (funcall line "auth method: %s   server: %s" rockmacs-auth-method url)
    (pcase-let ((`(,ok . ,r) (rockmacs-diag--call "GET" "/api/info" :auth nil)))
      (funcall line "1. /api/info: %s" (if ok (format "ok, version %s" (alist-get 'version r))
                                         (format "FAILED %s" r))))
    (pcase-let* ((`(,ok . ,r) (rockmacs-diag--call "GET" "settings.public" :auth nil
                                                   :params '((_id . "LDAP_Enable"))))
                 (ldap (and ok (seq-some (lambda (st) (alist-get 'value st))
                                         (alist-get 'settings r)))))
      (funcall line "2. LDAP enabled on server: %s" (if ok (if ldap "yes" "no") (format "FAILED %s" r)))
      (pcase-let ((`(,login . ,secret) (rockmacs-auth-credentials host (y-or-n-p "Type credentials (n = use authinfo)? "))))
        (funcall line "3. credentials: login %S, secret of %d chars"
                 login (length secret))
        (let (session)
          (dolist (variant '(ldap plain))
            (unless session
              (pcase-let ((`(,ok . ,r)
                           (rockmacs-diag--call
                            "POST" "login" :auth nil
                            :body (if (eq variant 'ldap)
                                      `((ldap . t) (username . ,login) (ldapPass . ,secret)
                                        (ldapOptions . ,(make-hash-table)))
                                    `((user . ,login) (password . ,secret))))))
                (funcall line "4. login (%s payload): %s" variant
                         (if ok "ok" (format "FAILED %s" r)))
                (when ok
                  (let ((data (alist-get 'data r)))
                    (setq session (cons (alist-get 'userId data)
                                        (alist-get 'authToken data))))))))
          (when session
            (setf (rockmacs-account-uid rockmacs--account) (car session)
                  (rockmacs-account-token rockmacs--account) (cdr session))
            (pcase-let ((`(,ok . ,r) (rockmacs-diag--call "GET" "me")))
              (funcall line "5. /me with new session: %s"
                       (if ok (format "ok, user %s" (alist-get 'username r))
                         (format "FAILED %s" r))))
            (pcase-let ((`(,ok . ,r) (rockmacs-diag--call "GET" "subscriptions.get")))
              (funcall line "6. subscriptions.get: %s"
                       (if ok (format "ok, %d rooms" (length (alist-get 'update r)))
                         (format "FAILED %s" r))))
            (rockmacs-diag--call "POST" "logout")
            (funcall line "(test session logged out)")))))
    (funcall line "done.")))

(provide 'rockmacs-diag)
;;; rockmacs-diag.el ends here
