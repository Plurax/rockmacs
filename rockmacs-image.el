;;; rockmacs-image.el --- Inline images  -*- lexical-binding: t; -*-

;;; Commentary:

;; Images (uploaded files and image links) are rendered as
;; placeholders carrying the text property `rockmacs-image-url'.  After
;; a room buffer inserts messages it calls
;; `rockmacs-image-load-region', which shows cached images directly
;; and fetches the rest asynchronously (a few at a time).  When an
;; image arrives, every placeholder for that URL in every room buffer
;; gets a `display' property; the text itself never changes, so
;; message ids, read-only state and point are untouched.
;;
;; Uploaded images carry a tiny blurred `image_preview' (base64 JPEG)
;; and their dimensions; the preview is shown at the final size while
;; loading, so the layout does not jump.

;;; Code:

(require 'rockmacs)
(require 'rockmacs-http)
(require 'button)
(require 'text-property-search)

(defcustom rockmacs-inline-images t
  "When non-nil, show images inline in room buffers.
Otherwise images are buttons that open the image on RET."
  :type 'boolean :group 'rockmacs)

(defcustom rockmacs-image-max-width 480
  "Maximum width of inline images in pixels."
  :type 'natnum :group 'rockmacs)

(defcustom rockmacs-image-max-height 360
  "Maximum height of inline images in pixels."
  :type 'natnum :group 'rockmacs)

(defcustom rockmacs-image-cache-bytes (* 32 1024 1024)
  "Bytes of downloaded images kept in memory for redisplay.
The oldest images are dropped beyond this.  Images shown in live
room buffers stay in memory with their buffer either way."
  :type 'natnum :group 'rockmacs)

(defcustom rockmacs-image-max-bytes (* 20 1024 1024)
  "Images larger than this many bytes are not shown inline."
  :type 'natnum :group 'rockmacs)

(defconst rockmacs-image--parallel 4
  "Maximum number of concurrent image downloads.")

(defvar rockmacs-image--cache (make-hash-table :test #'equal)
  "URL -> image descriptor, or `failed'.")
(defvar rockmacs-image--cache-order nil
  "Cached URLs, most recent first (for eviction).")
(defvar rockmacs-image--cache-used 0
  "Bytes held by `rockmacs-image--cache'.")
(defvar rockmacs-image--queue nil "URLs waiting to be fetched.")
(defvar rockmacs-image--active 0 "Number of running downloads.")
(defvar rockmacs-image--pending (make-hash-table :test #'equal)
  "URL -> list of buffers waiting for it.")

(defvar rockmacs-image-after-display-functions nil
  "Abnormal hook called with a buffer after images were shown in it.")

(defun rockmacs-image-available-p ()
  "Non-nil if inline images can be displayed."
  (and rockmacs-inline-images (display-images-p)))

(defun rockmacs-image-absolute (url)
  "Return URL made absolute against the server."
  (if (string-match-p "\\`https?://" url) url
    (concat (rockmacs-account-url (rockmacs--account)) url)))

;;;; Sizing

(defun rockmacs-image--fit (width height)
  "Return (W . H) for WIDTH x HEIGHT scaled down into the max box."
  (when (and (numberp width) (numberp height) (> width 0) (> height 0))
    (let ((scale (min 1.0
                      (/ (float rockmacs-image-max-width) width)
                      (/ (float rockmacs-image-max-height) height))))
      (cons (max 1 (round (* width scale))) (max 1 (round (* height scale)))))))

(defun rockmacs-image--preview (att)
  "Return a preview image for attachment ATT, or nil."
  (when-let* ((b64 (alist-get 'image_preview att))
              (dims (alist-get 'image_dimensions att))
              (size (rockmacs-image--fit (alist-get 'width dims)
                                         (alist-get 'height dims))))
    (ignore-errors
      (create-image (base64-decode-string b64) nil t
                    :width (car size) :height (cdr size)))))

;;;; Placeholders

(defvar-keymap rockmacs-image-map
  :parent button-map
  "RET" #'rockmacs-image-open
  "<mouse-2>" #'rockmacs-image-open
  "o" #'rockmacs-image-open
  "w" #'rockmacs-image-copy-url)

(defun rockmacs-image-placeholder (url title &optional att)
  "Return a placeholder string for the image at URL with TITLE.
ATT is the attachment alist (for preview and dimensions)."
  (let* ((url (rockmacs-image-absolute url))
         (label (format "[image: %s]" (if (string-empty-p (or title "")) url title)))
         (cached (gethash url rockmacs-image--cache))
         (preview (and (rockmacs-image-available-p) (not cached) att
                       (rockmacs-image--preview att))))
    (apply #'propertize label
           'rockmacs-image-url url
           'keymap rockmacs-image-map
           'mouse-face 'highlight
           'follow-link t
           'help-echo (concat title "\nRET: open full size, w: copy URL")
           (cond ((and (rockmacs-image-available-p) cached (not (eq cached 'failed)))
                  (list 'display cached))
                 (preview (list 'display preview))
                 (t nil)))))

(defun rockmacs-image--url-at (pos)
  "Return the image URL at POS or signal."
  (or (get-text-property pos 'rockmacs-image-url)
      (user-error "No image here")))

;;;; Loading

(defun rockmacs-image-load-region (start end)
  "Show or fetch all image placeholders between START and END."
  (when (rockmacs-image-available-p)
    (let ((pos start) url)
      (while (and (< pos end)
                  (setq pos (text-property-not-all pos end 'rockmacs-image-url nil)))
        (setq url (get-text-property pos 'rockmacs-image-url))
        (let ((cached (gethash url rockmacs-image--cache)))
          (cond
           ((eq cached 'failed))
           (cached (rockmacs-image--apply (current-buffer) url cached))
           (t (rockmacs-image--request url (current-buffer)))))
        (setq pos (or (next-single-property-change pos 'rockmacs-image-url nil end)
                      end))))))

(defun rockmacs-image--request (url buffer)
  "Queue URL for download; BUFFER wants it."
  (let ((waiting (gethash url rockmacs-image--pending 'none)))
    (if (not (eq waiting 'none))
        (cl-pushnew buffer (gethash url rockmacs-image--pending))
      (puthash url (list buffer) rockmacs-image--pending)
      (rockmacs-image-fetch url (lambda (bytes) (rockmacs-image--arrived url bytes))))))

(defun rockmacs-image-fetch (url handler)
  "Download URL through the shared queue; call HANDLER with bytes or nil.
At most `rockmacs-image--parallel' downloads run at once."
  (setq rockmacs-image--queue (append rockmacs-image--queue (list (cons url handler))))
  (rockmacs-image--pump))

(defun rockmacs-image--pump ()
  "Start downloads while below the parallel limit."
  (while (and rockmacs-image--queue
              (< rockmacs-image--active rockmacs-image--parallel))
    (pcase-let ((`(,url . ,handler) (pop rockmacs-image--queue)))
      (cl-incf rockmacs-image--active)
      (let ((done (lambda (bytes)
                    (cl-decf rockmacs-image--active)
                    (unwind-protect (funcall handler bytes)
                      (rockmacs-image--pump)))))
        (rockmacs-http-fetch-binary url done (lambda () (funcall done nil)))))))

(defun rockmacs-image--arrived (url bytes)
  "Handle the download of URL finishing with BYTES (nil on failure)."
  (let* ((image (and bytes (> (length bytes) 0)
                     (<= (length bytes) rockmacs-image-max-bytes)
                     (ignore-errors
                       (let ((img (create-image bytes nil t
                                                :max-width rockmacs-image-max-width
                                                :max-height rockmacs-image-max-height)))
                         ;; force decoding now so broken data fails here
                         (image-size img t)
                         img))))
         (entry (or image 'failed))
         (buffers (gethash url rockmacs-image--pending)))
    (remhash url rockmacs-image--pending)
    (rockmacs-image--cache-put url entry)
    (dolist (buf buffers)
      (when (buffer-live-p buf)
        (if image
            (rockmacs-image--apply buf url image)
          (rockmacs-image--mark-failed buf url))))))

(defun rockmacs-image--entry-bytes (url entry)
  "Return the bytes held for URL by cache ENTRY (an image or `failed')."
  (+ (length url)
     (if (eq entry 'failed) 0 (length (plist-get (cdr entry) :data)))))

(defun rockmacs-image--cache-drop (url)
  "Remove URL from the cache."
  (when-let* ((entry (gethash url rockmacs-image--cache)))
    (cl-decf rockmacs-image--cache-used (rockmacs-image--entry-bytes url entry))
    (remhash url rockmacs-image--cache)
    (setq rockmacs-image--cache-order (delete url rockmacs-image--cache-order))))

(defun rockmacs-image--cache-put (url entry)
  "Cache ENTRY for URL, evicting the oldest entries beyond the byte limit.
The newest entry is kept even if it alone exceeds the limit."
  (rockmacs-image--cache-drop url)
  (puthash url entry rockmacs-image--cache)
  (push url rockmacs-image--cache-order)
  (cl-incf rockmacs-image--cache-used (rockmacs-image--entry-bytes url entry))
  (while (and (> rockmacs-image--cache-used rockmacs-image-cache-bytes)
              (cdr rockmacs-image--cache-order))
    (rockmacs-image--cache-drop (car (last rockmacs-image--cache-order)))))

(defun rockmacs-image--placeholders (buffer url)
  "Return (START . END) pairs of placeholders for URL in BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (let (regions match)
        (while (setq match (text-property-search-forward 'rockmacs-image-url url t))
          (push (cons (prop-match-beginning match) (prop-match-end match)) regions))
        regions))))

(defun rockmacs-image--apply (buffer url image)
  "Display IMAGE on all placeholders for URL in BUFFER."
  (with-current-buffer buffer
    (with-silent-modifications
      (pcase-dolist (`(,beg . ,end) (rockmacs-image--placeholders buffer url))
        (put-text-property beg end 'display image))))
  (run-hook-with-args 'rockmacs-image-after-display-functions buffer))

(defun rockmacs-image--mark-failed (buffer url)
  "Drop previews of URL in BUFFER so the text label shows."
  (with-current-buffer buffer
    (with-silent-modifications
      (pcase-dolist (`(,beg . ,end) (rockmacs-image--placeholders buffer url))
        (remove-text-properties beg end '(display nil))
        (put-text-property beg end 'help-echo "Image could not be loaded")))))

;;;; Commands

(defun rockmacs-image-open (&optional pos)
  "Open the image at POS (or point) at full size."
  (interactive (list (if (mouse-event-p last-input-event)
                         (posn-point (event-start last-input-event))
                       (point))))
  (let* ((url (rockmacs-image--url-at (or pos (point))))
         (name (format "*rc image: %s*" (file-name-nondirectory
                                         (car (split-string url "[?#]"))))))
    (rockmacs-http-fetch-binary
     url
     (lambda (bytes)
       (with-current-buffer (get-buffer-create name)
         (let ((inhibit-read-only t))
           (erase-buffer)
           (set-buffer-multibyte nil)
           (insert bytes)
           (image-mode))
         (pop-to-buffer (current-buffer))))
     (lambda () (message "Rockmacs: could not load %s" url)))))

(defun rockmacs-image-copy-url (&optional pos)
  "Copy the URL of the image at POS (or point)."
  (interactive)
  (let ((url (rockmacs-image--url-at (or pos (point)))))
    (kill-new url)
    (message "Copied %s" url)))

(defun rockmacs-image-clear-cache ()
  "Forget all cached images."
  (interactive)
  (clrhash rockmacs-image--cache)
  (setq rockmacs-image--cache-order nil
        rockmacs-image--cache-used 0))

(provide 'rockmacs-image)
;;; rockmacs-image.el ends here
