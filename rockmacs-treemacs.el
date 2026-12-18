;;; rockmacs-treemacs.el --- Treemacs room list  -*- lexical-binding: t; -*-

;;; Commentary:

;; Treemacs node types for the room list.  Loaded only when treemacs is
;; installed (see `rockmacs-tree--treemacs-p').  Uses the treelib API
;; (`treemacs-initialize') to render into a dedicated buffer.

;;; Code:

(require 'treemacs)
(require 'treemacs-treelib)
;; `:double-click-action' expands to `treemacs-define-doubleclick-action',
;; which treelib does not load (only treemacs' package autoloads do)
(require 'treemacs-mouse-interface)
(require 'rockmacs)
(require 'rockmacs-store)
(require 'rockmacs-tree)

(defun rockmacs-treemacs--ret-action (&optional _arg)
  "Open the room of the treemacs node at point."
  (interactive "P")
  (let* ((btn (treemacs-current-button))
         (rid (and btn (treemacs-button-get btn :item))))
    (if (stringp rid)
        (rockmacs-tree--open rid)
      (treemacs-TAB-action))))

(treemacs-define-leaf-node-type rockmacs-room
  :icon (rockmacs-tree--icon item)
  :label (rockmacs-tree--label item)
  :key item
  :ret-action #'rockmacs-treemacs--ret-action
  :double-click-action #'rockmacs-treemacs--ret-action)

(treemacs-define-expandable-node-type rockmacs-group
  :closed-icon "▸ "
  :open-icon "▾ "
  :label (propertize (alist-get item rockmacs-tree--groups)
                     'face 'font-lock-keyword-face)
  :key item
  :children (rockmacs-store-room-ids item)
  :child-type 'rockmacs-room)

(treemacs-define-variadic-entry-node-type rockmacs-rooms
  :key 'rockmacs-rooms
  :children (rockmacs-tree--nonempty-groups)
  :child-type 'rockmacs-group)

(defvar-local rockmacs-treemacs--groups nil
  "Groups currently rendered in the room list.")

(defun rockmacs-treemacs-buffer ()
  "Create or return the treemacs room list buffer."
  (or (get-buffer rockmacs-tree--buffer-name)
      (with-current-buffer (get-buffer-create rockmacs-tree--buffer-name)
        (treemacs-initialize rockmacs-rooms :with-expand-depth 1)
        (setq rockmacs-treemacs--groups (rockmacs-tree--nonempty-groups))
        (setq-local mode-line-format
                    '(" Rocket.Chat " (:eval (rockmacs-tree--modeline-host))))
        (current-buffer))))

(defun rockmacs-treemacs--group-expanded-p (group)
  "Non-nil if GROUP's node is expanded."
  (when-let* ((pos (treemacs-find-node (list 'rockmacs-rooms group))))
    (treemacs-is-node-expanded? pos)))

(defun rockmacs-treemacs--expand-group (group)
  "Expand GROUP's node if it is collapsed."
  (when-let* ((pos (treemacs-find-node (list 'rockmacs-rooms group))))
    (unless (treemacs-is-node-expanded? pos)
      (save-excursion (goto-char pos) (treemacs-TAB-action)))))

(defun rockmacs-treemacs-refresh ()
  "Refresh the room list (order, badges, presence), keeping expansion state.
Each group node is updated on its own, which keeps it open or
closed.  Only when groups appear or disappear is the whole list
rebuilt; previously open groups and new groups are then reopened."
  (when-let* ((buf (get-buffer rockmacs-tree--buffer-name)))
    (with-current-buffer buf
      (let ((groups (rockmacs-tree--nonempty-groups)))
        (treemacs-save-position
         (if (equal groups rockmacs-treemacs--groups)
             (dolist (g groups)
               (treemacs-do-update-node (list 'rockmacs-rooms g)))
           (let ((open (seq-filter #'rockmacs-treemacs--group-expanded-p
                                   rockmacs-treemacs--groups)))
             (treemacs-do-update-node '(rockmacs-rooms))
             (dolist (g groups)
               (when (or (memq g open) (not (memq g rockmacs-treemacs--groups)))
                 (rockmacs-treemacs--expand-group g)))
             (setq rockmacs-treemacs--groups groups))))))))

(provide 'rockmacs-treemacs)
;;; rockmacs-treemacs.el ends here
