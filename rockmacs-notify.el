;;; rockmacs-notify.el --- Desktop notifications and mode line  -*- lexical-binding: t; -*-

;;; Commentary:

;; Desktop notifications via the built-in `notifications.el' (D-Bus),
;; falling back to `message'.  A global mode-line indicator shows the
;; number of rooms with unread messages and the mention count.

;;; Code:

(require 'rockmacs)
(require 'rockmacs-store)
(require 'rockmacs-ddp)
(require 'rockmacs-tree)

(defcustom rockmacs-notify-desktop t
  "Show desktop notifications for mentions and direct messages."
  :type 'boolean :group 'rockmacs)

(defvar rockmacs-notify--modeline ""
  "Mode-line string with unread counts.")
(put 'rockmacs-notify--modeline 'risky-local-variable t)

(declare-function notifications-notify "notifications")
(declare-function rockmacs-open-room "rockmacs-room")
(declare-function rockmacs-room-buffer "rockmacs-room")

(defun rockmacs-notify--update-modeline ()
  "Recompute `rockmacs-notify--modeline'."
  (let ((rooms 0) (mentions 0))
    (maphash (lambda (rid sub)
               (pcase-let ((`(,u . ,m) (rockmacs-store-unread rid)))
                 (when (or (> u 0) (alist-get 'alert sub)) (cl-incf rooms))
                 (cl-incf mentions m)))
             rockmacs-store-subscriptions)
    (setq rockmacs-notify--modeline
          (if (and (zerop rooms) (zerop mentions)) ""
            (propertize (format " RC:%d%s" rooms
                                (if (> mentions 0) (format "/@%d" mentions) ""))
                        'face (if (> mentions 0) 'rockmacs-badge 'bold)
                        'help-echo "Rocket.Chat: rooms with unread / mentions"
                        'mouse-face 'mode-line-highlight
                        'local-map (make-mode-line-mouse-map
                                    'mouse-1 #'rockmacs-sidebar))))
    (force-mode-line-update t)))

(defun rockmacs-notify--on-notification (payload)
  "Show a desktop notification for PAYLOAD unless its room is in view."
  (let* ((rid (alist-get 'rid (alist-get 'payload payload)))
         (buf (and rid (fboundp 'rockmacs-room-buffer) (rockmacs-room-buffer rid)))
         (title (or (alist-get 'title payload) "Rocket.Chat"))
         (text (or (alist-get 'text payload) "")))
    (unless (and buf (get-buffer-window buf 'visible) (frame-focus-state))
      (if (and rockmacs-notify-desktop (require 'notifications nil t)
               (ignore-errors
                 (notifications-notify
                  :title title :body text :app-name "Emacs rockmacs"
                  :actions '("default" "Open")
                  :on-action (lambda (_id _key)
                               (when rid (rockmacs-open-room rid))))))
          nil
        (message "[RC] %s: %s" title text)))))

(defun rockmacs-notify-setup ()
  "Install notification hooks and the mode-line indicator."
  (add-hook 'rockmacs-ddp-notification-hook #'rockmacs-notify--on-notification)
  (add-hook 'rockmacs-store-rooms-changed-hook #'rockmacs-notify--update-modeline)
  (unless (memq 'rockmacs-notify--modeline global-mode-string)
    (setq global-mode-string (append global-mode-string
                                     '(rockmacs-notify--modeline)))))

(defun rockmacs-notify-teardown ()
  "Remove notification hooks and the mode-line indicator."
  (remove-hook 'rockmacs-ddp-notification-hook #'rockmacs-notify--on-notification)
  (remove-hook 'rockmacs-store-rooms-changed-hook #'rockmacs-notify--update-modeline)
  (setq global-mode-string (delq 'rockmacs-notify--modeline global-mode-string))
  (force-mode-line-update t))

(provide 'rockmacs-notify)
;;; rockmacs-notify.el ends here
