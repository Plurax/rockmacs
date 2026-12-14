;;; rockmacs-render.el --- Message rendering  -*- lexical-binding: t; -*-

;;; Commentary:

;; Turns message alists into propertized strings.  Every rendered
;; message carries the text property `rockmacs-msg-id' so it can be
;; found and re-rendered in place.  Markup handled: *bold*, _italic_,
;; ~strike~, `code', ```lang fenced blocks``` (fontified with the
;; language's major mode), URLs, [label](url) links, @mentions,
;; :emoji: shortcodes (when known to the built-in `emoji' data),
;; quotes, attachments and reactions.

;;; Code:

(require 'rockmacs)
(require 'rockmacs-store)
(require 'button)
(require 'rockmacs-image)
(require 'rockmacs-emoji)

(defgroup rockmacs-faces nil
  "Faces used by rockmacs."
  :group 'rockmacs)

(defface rockmacs-author '((t :inherit font-lock-function-name-face :weight bold))
  "Author name.")
(defface rockmacs-self '((t :inherit font-lock-keyword-face :weight bold))
  "Own name.")
(defface rockmacs-time '((t :inherit shadow))
  "Timestamps.")
(defface rockmacs-system '((t :inherit shadow :slant italic))
  "System messages (joins, topic changes, ...).")
(defface rockmacs-mention '((t :inherit warning :weight bold))
  "Mentions of the current user.")
(defface rockmacs-other-mention '((t :inherit font-lock-constant-face))
  "Mentions of other users.")
(defface rockmacs-code '((t :inherit fixed-pitch :extend t))
  "Code spans and blocks.")
(defface rockmacs-quote '((t :inherit font-lock-doc-face))
  "Quoted text.")
(defface rockmacs-meta '((t :inherit shadow :height 0.9))
  "Reactions, edit markers, thread counters.")

(defcustom rockmacs-time-format "%H:%M"
  "Format for message timestamps."
  :type 'string :group 'rockmacs)

(defcustom rockmacs-group-seconds 300
  "Consecutive messages by one author within this window share a header."
  :type 'natnum :group 'rockmacs)

(defcustom rockmacs-body-indent 2
  "Indentation of message bodies."
  :type 'natnum :group 'rockmacs)

;;;; Inline markup

(defun rockmacs-render--emoji (name)
  "Return the emoji glyph for shortname NAME (without colons), or nil."
  (rockmacs-emoji-glyph name))

(defun rockmacs-render--emoji-name (glyph-or-name)
  "Return a display string for reaction GLYPH-OR-NAME like \":thumbsup:\"."
  (if (string-match "\\`:\\([^:]+\\):\\'" glyph-or-name)
      (or (rockmacs-render--emoji (match-string 1 glyph-or-name)) glyph-or-name)
    glyph-or-name))

(defun rockmacs-render--fontify-code (lang code)
  "Fontify CODE with the major mode for LANG; return a string."
  (let ((mode (and lang (not (string-empty-p lang))
                   (or (let ((m (intern-soft (concat lang "-ts-mode"))))
                         (and m (fboundp m) m))
                       (let ((m (intern-soft (concat lang "-mode"))))
                         (and m (fboundp m) m))
                       (assoc-default (concat "x." lang) auto-mode-alist
                                      #'string-match-p)))))
    (if (not (functionp mode))
        (propertize code 'face 'rockmacs-code)
      (with-temp-buffer
        (insert code)
        (delay-mode-hooks (ignore-errors (funcall mode)))
        (ignore-errors (font-lock-ensure))
        (let ((s (buffer-string)))
          (font-lock-append-text-property 0 (length s) 'face 'rockmacs-code s)
          ;; font-lock-ensure sets `face' via font-lock-face in some modes
          (dotimes (i (length s))
            (when-let* ((f (get-text-property i 'font-lock-face s)))
              (put-text-property i (1+ i) 'face f s)))
          s)))))

(defun rockmacs-render--buttonize (start end url)
  "Make the region START..END a link to URL."
  (make-text-button start end
                    'action (lambda (_) (browse-url url))
                    'help-echo url
                    'follow-link t
                    'rockmacs-url url))

(defun rockmacs-render-markup (text)
  "Return TEXT with Rocket.Chat markdown rendered."
  (with-temp-buffer
    (insert text)
    ;; fenced code blocks first, so inner markup is left alone
    (goto-char (point-min))
    (while (re-search-forward "```\\([[:alnum:]+#-]*\\)\n?\\(\\(?:.\\|\n\\)*?\\)```" nil t)
      (let ((code (rockmacs-render--fontify-code (match-string 1) (match-string 2))))
        (replace-match "")
        (insert (propertize (concat (string-trim-right code) "\n")
                            'rockmacs-code t))))
    (cl-flet ((plain-p (pos) (not (get-text-property pos 'rockmacs-code))))
      ;; inline code
      (goto-char (point-min))
      (while (re-search-forward "`\\([^`\n]+\\)`" nil t)
        (when (plain-p (match-beginning 0))
          (replace-match (propertize (match-string 1) 'face 'rockmacs-code
                                     'rockmacs-code t)
                         t t)))
      ;; [label](url)
      (goto-char (point-min))
      (while (re-search-forward "\\[\\([^]\n]+\\)\\](\\(https?://[^) \n]+\\))" nil t)
        (when (plain-p (match-beginning 0))
          (let ((label (match-string 1)) (url (match-string 2))
                (start (match-beginning 0)))
            (replace-match label t t)
            (rockmacs-render--buttonize start (point) url))))
      ;; bare URLs
      (goto-char (point-min))
      (while (re-search-forward "https?://[^][ \t\n<>\"]+[^][ \t\n<>\".,;:!?)]" nil t)
        (when (and (plain-p (match-beginning 0))
                   (not (get-text-property (match-beginning 0) 'button)))
          (rockmacs-render--buttonize (match-beginning 0) (match-end 0)
                                      (match-string 0))))
      ;; emphasis
      (pcase-dolist (`(,re . ,face)
                     '(("\\(?:^\\|[[:space:](]\\)\\(\\*\\([^*\n]+\\)\\*\\)" . bold)
                       ("\\(?:^\\|[[:space:](]\\)\\(_\\([^_\n]+\\)_\\)" . italic)
                       ("\\(?:^\\|[[:space:](]\\)\\(~\\([^~\n]+\\)~\\)" . (:strike-through t))))
        (goto-char (point-min))
        (while (re-search-forward re nil t)
          (when (and (plain-p (match-beginning 1))
                     (not (get-text-property (match-beginning 1) 'button)))
            (let ((inner (match-string 2)))
              (replace-match (propertize inner 'face face) t t nil 1)))))
      ;; mentions
      (goto-char (point-min))
      (let ((me (rockmacs-my-username)))
        (while (re-search-forward "@\\([[:alnum:]._-]+\\)" nil t)
          (when (plain-p (match-beginning 0))
            (let ((who (match-string 1)))
              (add-face-text-property
               (match-beginning 0) (match-end 0)
               (if (member who (list me "all" "here"))
                   'rockmacs-mention
                 'rockmacs-other-mention))))))
      ;; :emoji:
      (goto-char (point-min))
      (while (re-search-forward ":\\([a-z0-9_+-]+\\):" nil t)
        (when (plain-p (match-beginning 0))
          (when-let* ((glyph (rockmacs-render--emoji (match-string 1))))
            (replace-match glyph t t))))
      ;; > quotes
      (goto-char (point-min))
      (while (re-search-forward "^>\\s-?\\(.*\\)$" nil t)
        (when (plain-p (match-beginning 0))
          (add-face-text-property (match-beginning 0) (match-end 0)
                                  'rockmacs-quote))))
    (buffer-string)))

;;;; Messages

(defun rockmacs-render--indent (string)
  "Indent every line of STRING by `rockmacs-body-indent'."
  (let ((pad (make-string rockmacs-body-indent ?\s)))
    (replace-regexp-in-string "^." (lambda (m) (concat pad m)) string t t)))

(defun rockmacs-render--system-text (msg)
  "Return a description for system message MSG, or nil if not a system msg."
  (let ((user (alist-get 'username (alist-get 'u msg)))
        (arg (alist-get 'msg msg)))
    (pcase (alist-get 't msg)
      ('nil nil)
      ("uj" (format "%s joined" user))
      ("ul" (format "%s left" user))
      ("ru" (format "%s removed %s" user arg))
      ("au" (format "%s added %s" user arg))
      ("room_changed_topic" (format "%s changed the topic to: %s" user arg))
      ("room_changed_description" (format "%s changed the description" user))
      ("room_changed_announcement" (format "%s changed the announcement" user))
      ("r" (format "%s renamed the room to %s" user arg))
      ("rm" (format "%s's message was removed" user))
      ("discussion-created" (format "%s started a discussion: %s" user arg))
      ("message_pinned" (format "%s pinned a message" user))
      (type (format "[%s] %s %s" type user (or arg ""))))))

(defun rockmacs-render--attachments (msg)
  "Return a string describing the attachments of MSG."
  (mapconcat
   (lambda (att)
     (let* ((title (or (alist-get 'title att) (alist-get 'author_name att) ""))
            (link (or (alist-get 'title_link att) (alist-get 'image_url att)))
            (image (alist-get 'image_url att))
            (text (or (alist-get 'text att) (alist-get 'description att))))
       (concat
        (when (alist-get 'message_link att)
          (propertize "↪ quoted: " 'face 'rockmacs-meta))
        (cond
         (image (rockmacs-image-placeholder image title att))
         (link
          (with-temp-buffer
            (insert (format "[file: %s]" title))
            (rockmacs-render--buttonize
             (point-min) (point-max)
             (if (string-prefix-p "/" link)
                 (concat (rockmacs-account-url (rockmacs--account)) link)
               link))
            (buffer-string)))
         ((not (string-empty-p title)) title))
        (when text
          (concat "\n" (propertize (rockmacs-render-markup text)
                                   'face 'rockmacs-quote)))
        "\n")))
   (alist-get 'attachments msg) ""))

(defun rockmacs-render--url-images (msg)
  "Return placeholders for image links in MSG (its `urls' field)."
  (mapconcat
   (lambda (u)
     (let ((type (alist-get 'contentType (alist-get 'headers u)))
           (url (alist-get 'url u)))
       (if (and url type (string-prefix-p "image/" type))
           (concat (rockmacs-image-placeholder url (file-name-nondirectory
                                                    (car (split-string url "[?#]"))))
                   "\n")
         "")))
   (alist-get 'urls msg) ""))

(defun rockmacs-render--reactions (msg)
  "Return a reactions line for MSG or nil."
  (when-let* ((reactions (alist-get 'reactions msg)))
    (propertize
     (mapconcat (lambda (r)
                  (format "%s %d" (rockmacs-render--emoji-name (symbol-name (car r)))
                          (length (alist-get 'usernames (cdr r)))))
                reactions "  ")
     'face 'rockmacs-meta)))

(defun rockmacs-render-message (msg &optional prev)
  "Return the propertized string for MSG.
PREV is the preceding message, used to decide whether a header is needed."
  (let* ((user (alist-get 'u msg))
         (username (alist-get 'username user))
         (ts (rockmacs-ts (alist-get 'ts msg)))
         (time (propertize (format-time-string rockmacs-time-format ts)
                           'face 'rockmacs-time))
         (system (rockmacs-render--system-text msg))
         (header-p (or (null prev)
                       (alist-get 't prev)
                       (not (equal username (alist-get 'username (alist-get 'u prev))))
                       (> (- ts (rockmacs-ts (alist-get 'ts prev)))
                          rockmacs-group-seconds)))
         (text
          (if system
              (concat time " " (propertize system 'face 'rockmacs-system) "\n")
            (concat
             (when header-p
               (concat (propertize (or (alist-get 'alias msg)
                                       (alist-get 'name user) username)
                                   'face (if (equal username (rockmacs-my-username))
                                             'rockmacs-self 'rockmacs-author))
                       " " time "\n"))
             (rockmacs-render--indent
              (concat
               (when (alist-get 'tmid msg)
                 (propertize "↳ " 'face 'rockmacs-meta))
               (rockmacs-render-markup (or (alist-get 'msg msg) ""))
               (when (alist-get 'editedAt msg)
                 (propertize " (edited)" 'face 'rockmacs-meta))
               "\n"
               (let ((atts (rockmacs-render--attachments msg)))
                 (unless (string-empty-p atts) atts))
               (rockmacs-render--url-images msg)
               (when-let* ((r (rockmacs-render--reactions msg))) (concat r "\n"))
               (when-let* ((n (alist-get 'tcount msg)))
                 (propertize (format "💬 %d replies (C-c C-t)\n" n)
                             'face 'rockmacs-meta))))))))
    (when (alist-get 'rockmacs-pending msg)
      (setq text (propertize text 'face 'shadow)))
    (propertize text
                'rockmacs-msg-id (alist-get '_id msg)
                'rockmacs-header header-p)))

(provide 'rockmacs-render)
;;; rockmacs-render.el ends here
