;;; rockmacs-tree.el --- Room list side pane  -*- lexical-binding: t; -*-

;;; Commentary:

;; The room list is a treemacs extension rendered in its own buffer
;; (*rockmacs-rooms*), so the user's project tree is never touched.
;; Groups: Favorites, Channels, Private groups, Direct messages,
;; Discussions, Teams.  Updates are debounced and refresh the whole
;; extension through its hidden root node, which keeps expansion state.
;;
;; Without treemacs a `tabulated-list-mode' buffer is used instead.

;;; Code:

(require 'rockmacs)
(require 'rockmacs-store)
(require 'rockmacs-avatar)

(defcustom rockmacs-sidebar-width 32
  "Width of the room list side window."
  :type 'natnum :group 'rockmacs)

(defcustom rockmacs-sidebar-use-treemacs t
  "Use treemacs for the room list when it is available."
  :type 'boolean :group 'rockmacs)

(defconst rockmacs-tree--groups
  '((favorites   . "Favorites")
    (channels    . "Channels")
    (groups      . "Private groups")
    (teams       . "Teams")
    (discussions . "Discussions")
    (directs     . "Direct messages")
    (other       . "Other"))
  "Sidebar groups in display order.")

(defconst rockmacs-tree--buffer-name "*rockmacs-rooms*")

(defvar rockmacs-tree--timer nil)

(declare-function rockmacs-open-room "rockmacs-room")

(defface rockmacs-unread '((t :weight bold))
  "Rooms with unread messages."
  :group 'rockmacs)
(defface rockmacs-badge '((t :inherit warning :weight bold))
  "Mention badges."
  :group 'rockmacs)
(defface rockmacs-presence-online '((t :foreground "#2de0a5"))
  "Online presence dot."
  :group 'rockmacs)
(defface rockmacs-presence-away '((t :foreground "#ffd21f"))
  "Away presence dot."
  :group 'rockmacs)
(defface rockmacs-presence-busy '((t :foreground "#f5455c"))
  "Busy presence dot."
  :group 'rockmacs)
(defface rockmacs-presence-offline '((t :inherit shadow))
  "Offline presence dot."
  :group 'rockmacs)

;;;; Shared helpers

(defun rockmacs-tree--glyph (rid)
  "Return the text icon for RID (used when no avatar is available)."
  (pcase (rockmacs-store-room-type rid)
    ("d" "@ ")
    ("p" "🔒 ")
    ("l" "☎ ")
    (_ "# ")))

(defun rockmacs-tree--presence-dot (rid)
  "Return a presence dot for direct room RID."
  (let* ((user (rockmacs-store-dm-username rid))
         (status (or (gethash user rockmacs-store-presence) 'offline)))
    (propertize "●" 'face (intern (format "rockmacs-presence-%s" status)))))

(defun rockmacs-tree--icon (rid)
  "Return the icon string for RID: avatar if available, else a glyph.
Direct messages are prefixed with the partner's presence dot."
  (concat (when (equal (rockmacs-store-room-type rid) "d")
            (rockmacs-tree--presence-dot rid))
          (or (rockmacs-avatar-icon rid)
              (if (equal (rockmacs-store-room-type rid) "d") " " (rockmacs-tree--glyph rid)))))

(defun rockmacs-tree--label (rid)
  "Return the propertized label for RID with unread badges."
  (pcase-let* ((`(,unread . ,mentions) (rockmacs-store-unread rid))
               (sub (gethash rid rockmacs-store-subscriptions))
               (alert (alist-get 'alert sub))
               (name (rockmacs-store-room-name rid)))
    (concat (propertize name 'face (if (or alert (> unread 0))
                                       'rockmacs-unread 'default))
            (when (> mentions 0)
              (propertize (format " @%d" mentions) 'face 'rockmacs-badge))
            (when (> unread 0)
              (propertize (format " (%d)" unread) 'face 'shadow)))))

(defun rockmacs-tree--nonempty-groups ()
  "Return group symbols that have rooms."
  (cl-loop for (g . _) in rockmacs-tree--groups
           when (rockmacs-store-room-ids g) collect g))

(defun rockmacs-tree--display (buf)
  "Show BUF in a left side window."
  (let ((win (display-buffer-in-side-window
              buf `((side . left) (slot . 0)
                    (window-width . ,rockmacs-sidebar-width)
                    (preserve-size . (t . nil))
                    (window-parameters . ((no-delete-other-windows . t)
                                          (no-other-window . nil)))))))
    (when win (set-window-dedicated-p win t))
    win))

(defun rockmacs-tree--open (rid)
  "Open room RID from the sidebar."
  (require 'rockmacs-room)
  (rockmacs-open-room rid nil (bound-and-true-p rockmacs-room-display-action)))

;;;; Treemacs implementation (see rockmacs-treemacs.el)

(declare-function rockmacs-treemacs-buffer "rockmacs-treemacs")
(declare-function rockmacs-treemacs-refresh "rockmacs-treemacs")

(defun rockmacs-tree--treemacs-p ()
  "Non-nil if treemacs should and can be used."
  (and rockmacs-sidebar-use-treemacs
       (locate-library "treemacs")
       (require 'rockmacs-treemacs nil t)))

(defun rockmacs-tree--modeline-host ()
  "Return the host for the sidebar mode line."
  (if rockmacs--account (rockmacs-account-host rockmacs--account) "offline"))

;;;; Tabulated-list fallback

(defvar-keymap rockmacs-rooms-list-mode-map
  "RET" #'rockmacs-rooms-list-open
  "g"   #'rockmacs-rooms-list-refresh)

(define-derived-mode rockmacs-rooms-list-mode tabulated-list-mode "RC-Rooms"
  "Room list without treemacs."
  (setq tabulated-list-format [("" 2 nil) ("Room" 22 nil) ("" 6 nil)]
        tabulated-list-padding 1)
  (tabulated-list-init-header))

(defun rockmacs-rooms-list-refresh ()
  "Re-populate the room list."
  (interactive)
  (when-let* ((buf (get-buffer rockmacs-tree--buffer-name)))
    (with-current-buffer buf
      (when (derived-mode-p 'rockmacs-rooms-list-mode)
        (setq tabulated-list-entries
              (cl-loop for (g . _) in rockmacs-tree--groups
                       append (mapcar (lambda (rid)
                                        (pcase-let ((`(,u . ,m) (rockmacs-store-unread rid)))
                                          (list rid (vector (rockmacs-tree--icon rid)
                                                            (rockmacs-tree--label rid)
                                                            (cond ((> m 0) (format "@%d" m))
                                                                  ((> u 0) (number-to-string u))
                                                                  (t ""))))))
                                      (rockmacs-store-room-ids g))))
        (tabulated-list-print t)))))

(defun rockmacs-rooms-list-open ()
  "Open the room at point."
  (interactive)
  (when-let* ((rid (tabulated-list-get-id))) (rockmacs-tree--open rid)))

;;;; Entry points

;;;###autoload
(defun rockmacs-sidebar ()
  "Show the room list in a left side window."
  (interactive)
  (let ((buf (if (rockmacs-tree--treemacs-p)
                 (rockmacs-treemacs-buffer)
               (with-current-buffer (get-buffer-create rockmacs-tree--buffer-name)
                 (unless (derived-mode-p 'rockmacs-rooms-list-mode)
                   (rockmacs-rooms-list-mode))
                 (current-buffer)))))
    (rockmacs-tree-refresh-now)
    (rockmacs-tree--display buf)))

(defun rockmacs-tree-refresh-now ()
  "Refresh the room list immediately."
  (setq rockmacs-tree--timer nil)
  (when-let* ((buf (get-buffer rockmacs-tree--buffer-name)))
    (if (with-current-buffer buf (derived-mode-p 'rockmacs-rooms-list-mode))
        (rockmacs-rooms-list-refresh)
      (rockmacs-treemacs-refresh))))

(defun rockmacs-tree-refresh ()
  "Schedule a debounced refresh of the room list."
  (unless rockmacs-tree--timer
    (setq rockmacs-tree--timer (run-with-idle-timer 0.2 nil #'rockmacs-tree-refresh-now))))

(add-hook 'rockmacs-store-rooms-changed-hook #'rockmacs-tree-refresh)

(provide 'rockmacs-tree)
;;; rockmacs-tree.el ends here
