;;; rockmacs-avatar.el --- User and room avatars  -*- lexical-binding: t; -*-

;;; Commentary:

;; Avatars for the room list: /avatar/room/<rid> for channels, groups,
;; teams and discussions, /avatar/<username> for direct messages.  The
;; server returns either an uploaded picture or an SVG with initials;
;; both are scaled to the line height.
;;
;; Avatars are cached in memory (one image object per avatar, so
;; Emacs' image cache can reuse the decoded image) and on disk, so the
;; sidebar shows them instantly on the next start.  A disk entry older
;; than `rockmacs-avatar-ttl' is still shown, then refreshed in the
;; background.  Downloads share the image queue (a few at a time).
;; When avatars arrive, `rockmacs-store-rooms-changed-hook' runs, which
;; triggers the debounced sidebar refresh.

;;; Code:

(require 'rockmacs)
(require 'rockmacs-store)
(require 'rockmacs-image)

(defcustom rockmacs-avatars t
  "When non-nil, show user and room avatars in the room list."
  :type 'boolean :group 'rockmacs)

(defcustom rockmacs-avatar-size nil
  "Avatar size in pixels; nil means the height of the default font."
  :type '(choice (const nil) natnum) :group 'rockmacs)

(defcustom rockmacs-avatar-directory (locate-user-emacs-file "rockmacs-avatars/")
  "Directory for the on-disk avatar cache; nil disables it."
  :type '(choice (const nil) directory) :group 'rockmacs)

(defcustom rockmacs-avatar-ttl (* 24 3600)
  "Seconds after which a cached avatar is refreshed in the background."
  :type 'natnum :group 'rockmacs)

(defvar rockmacs-avatar--cache (make-hash-table :test #'equal)
  "Avatar path -> image, `failed' or `loading'.")

(defun rockmacs-avatar-available-p ()
  "Non-nil if avatars can be shown."
  (and rockmacs-avatars (display-images-p)
       rockmacs--account
       ;; only once logged in: unauthenticated requests get placeholders
       (rockmacs-account-me rockmacs--account)))

(defun rockmacs-avatar--size ()
  "Return the avatar size in pixels."
  (or rockmacs-avatar-size (max 12 (default-font-height))))

(defun rockmacs-avatar-path (rid)
  "Return the server path of the avatar for room RID."
  (let* ((room (gethash rid rockmacs-store-rooms))
         (etag (alist-get 'avatarETag room))
         (user (rockmacs-store-dm-username rid)))
    (if (and user (not (string-search "," user)))
        (concat "/avatar/" (url-hexify-string user))
      (concat "/avatar/room/" rid (if etag (concat "?etag=" etag) "")))))

;;;; Disk cache

(defun rockmacs-avatar--file (path)
  "Return the cache file for avatar PATH, or nil."
  (when (and rockmacs-avatar-directory rockmacs--account)
    (expand-file-name (md5 (concat (rockmacs-account-host rockmacs--account) path))
                      rockmacs-avatar-directory)))

(defun rockmacs-avatar--read-disk (path)
  "Return (BYTES . FRESH-P) for PATH from the disk cache, or nil."
  (when-let* ((file (rockmacs-avatar--file path))
              ((file-readable-p file)))
    (cons (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file)
            (buffer-string))
          (< (float-time (time-since (file-attribute-modification-time
                                      (file-attributes file))))
             rockmacs-avatar-ttl))))

(defun rockmacs-avatar--write-disk (path bytes)
  "Store BYTES for avatar PATH on disk."
  (when-let* ((file (rockmacs-avatar--file path)))
    (make-directory (file-name-directory file) t)
    (let ((coding-system-for-write 'no-conversion))
      (write-region bytes nil file nil 'silent))))

;;;; Images

(defun rockmacs-avatar--image (bytes)
  "Create the avatar image from BYTES, or nil if it cannot be decoded."
  (ignore-errors
    (let* ((size (rockmacs-avatar--size))
           (img (create-image bytes nil t :width size :height size
                              :ascent 'center)))
      (image-size img t)                ; decode now: broken data fails here
      img)))

(defun rockmacs-avatar--fetch (path)
  "Download avatar PATH in the background."
  (rockmacs-image-fetch
   (rockmacs-image-absolute path)
   (lambda (bytes)
     (let ((img (and bytes (> (length bytes) 0) (rockmacs-avatar--image bytes))))
       (cond
        (img
         (rockmacs-avatar--write-disk path bytes)
         (puthash path img rockmacs-avatar--cache)
         (run-hooks 'rockmacs-store-rooms-changed-hook))
        ;; keep a stale image rather than replacing it by failure
        ((not (consp (gethash path rockmacs-avatar--cache)))
         (puthash path 'failed rockmacs-avatar--cache)))))))

(defun rockmacs-avatar (rid)
  "Return the avatar image for room RID, or nil if not (yet) available.
A missing avatar is fetched; the sidebar refreshes when it arrives."
  (when (rockmacs-avatar-available-p)
    (let* ((path (rockmacs-avatar-path rid))
           (cached (gethash path rockmacs-avatar--cache)))
      (cond
       ((consp cached) cached)
       ((memq cached '(failed loading)) nil)
       (t
        (let* ((disk (rockmacs-avatar--read-disk path))
               (img (and disk (rockmacs-avatar--image (car disk)))))
          (puthash path (or img 'loading) rockmacs-avatar--cache)
          (unless (and img (cdr disk))
            (rockmacs-avatar--fetch path))
          img))))))

(defun rockmacs-avatar-icon (rid)
  "Return an icon string showing the avatar of RID, or nil."
  (when-let* ((img (rockmacs-avatar rid)))
    (concat (propertize " " 'display img) " ")))

(defun rockmacs-avatar-clear-cache ()
  "Forget all avatars, in memory and on disk, and reload them."
  (interactive)
  (clrhash rockmacs-avatar--cache)
  (when (and rockmacs-avatar-directory (file-directory-p rockmacs-avatar-directory))
    (dolist (f (directory-files rockmacs-avatar-directory t "\\`[0-9a-f]\\{32\\}\\'"))
      (delete-file f)))
  (run-hooks 'rockmacs-store-rooms-changed-hook))

(provide 'rockmacs-avatar)
;;; rockmacs-avatar.el ends here
