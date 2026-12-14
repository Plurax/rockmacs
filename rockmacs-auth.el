;;; rockmacs-auth.el --- Credentials via auth-source  -*- lexical-binding: t; -*-

;;; Commentary:

;; Credentials are looked up with the built-in `auth-source', so they
;; can live in ~/.authinfo.gpg, the Secret Service, pass, etc.
;;
;;   machine chat.example.com login <user-id> password <access-token>
;;   machine chat.example.com login <username> password <password>

;;; Code:

(require 'auth-source)

(defun rockmacs-auth-credentials (host &optional ask)
  "Return (LOGIN . SECRET) for HOST from auth-source.
Prompts if nothing is found, or always when ASK is non-nil."
  (let* ((entry (unless ask
                  (car (auth-source-search :host host :max 1
                                           :require '(:user :secret)))))
         (login (plist-get entry :user))
         (secret (plist-get entry :secret)))
    (when (functionp secret) (setq secret (funcall secret)))
    (unless (and login secret)
      (setq login (read-string
                   (format "Rocket.Chat username, e-mail or user ID for %s: " host))
            secret (read-passwd
                    (format "Password or access token for %s: " login))))
    (cons login secret)))

(provide 'rockmacs-auth)
;;; rockmacs-auth.el ends here
