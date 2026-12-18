;;; rockmacs-room.el --- Room and thread buffers  -*- lexical-binding: t; -*-

;;; Commentary:

;; A room buffer is a read-only message log followed by a prompt and
;; an editable input area at the bottom (like ERC/lui).  Messages carry
;; the `rockmacs-msg-id' text property, so live edits and deletions
;; re-render just that message.  Thread buffers are room buffers with
;; `rockmacs-room-tmid' set.

;;; Code:

(require 'rockmacs)
(require 'rockmacs-http)
(require 'rockmacs-store)
(require 'rockmacs-render)
(require 'rockmacs-image)
(require 'rockmacs-emoji)
(require 'rockmacs-ddp)
(require 'text-property-search)
(require 'mailcap)

(defcustom rockmacs-show-thread-replies nil
  "When non-nil, thread replies are also shown in the main room buffer."
  :type 'boolean :group 'rockmacs)

(defcustom rockmacs-send-typing nil
  "When non-nil, tell others when you are typing."
  :type 'boolean :group 'rockmacs)

(defcustom rockmacs-room-display-action
  '((display-buffer-reuse-window display-buffer-use-some-window)
    (inhibit-same-window . t))
  "`display-buffer' action used when opening rooms from the sidebar."
  :type 'sexp :group 'rockmacs)

(defvar-local rockmacs-room-rid nil "Room id of this buffer.")
(defvar-local rockmacs-room-tmid nil "Thread parent id for thread buffers.")
(defvar-local rockmacs-room--log-end nil "Marker: end of the message log.")
(defvar-local rockmacs-room--input-start nil "Marker: start of user input.")
(defvar-local rockmacs-room--editing nil "Id of the message being edited.")
(defvar-local rockmacs-room--typing-sub nil "DDP subscription id for typing.")
(defvar-local rockmacs-room--typing nil "Usernames currently typing.")
(defvar-local rockmacs-room--loading nil "Non-nil while history is loading.")
(defvar-local rockmacs-room--sent-typing nil "Non-nil while we announce typing.")

(defvar rockmacs-room--buffers (make-hash-table :test #'equal)
  "Map (RID . TMID) to live room buffers.")

(defvar rockmacs-room--read-timer nil)

;;;; Mode

(defvar-keymap rockmacs-room-mode-map
  :doc "Keys of room buffers.  Descriptions are shown by which-key."
  "RET"        #'rockmacs-room-send
  "C-j"        #'rockmacs-room-newline
  "S-<return>" #'rockmacs-room-newline
  "<remap> <beginning-of-buffer>" #'rockmacs-room-beginning
  "M-p"        #'rockmacs-room-previous-message
  "M-n"        #'rockmacs-room-next-message
  "C-c C-r"    '("react with emoji" . rockmacs-room-react)
  "C-c C-t"    '("open thread" . rockmacs-room-thread)
  "C-c C-e"    '("edit message" . rockmacs-room-edit)
  "C-c C-g"    '("cancel edit" . rockmacs-room-cancel-edit)
  "C-c C-k"    '("delete message" . rockmacs-room-delete)
  "C-c C-a"    '("upload file" . rockmacs-room-upload)
  "<remap> <yank>" #'rockmacs-room-yank
  "C-c C-o"    '("load older messages" . rockmacs-room-load-older)
  "C-c C-w"    '("copy message link" . rockmacs-room-copy-link)
  "C-c C-b"    '("switch room" . rockmacs-switch-room)
  "C-c C-s"    '("show room list" . rockmacs-sidebar)
  "C-c ?"      '("show these keys" . rockmacs-room-help))

(defun rockmacs-room-help ()
  "Show the room buffer keys (via which-key when available)."
  (interactive)
  (if (fboundp 'which-key-show-keymap)
      (which-key-show-keymap 'rockmacs-room-mode-map)
    (describe-keymap 'rockmacs-room-mode-map)))

(defcustom rockmacs-room-use-corfu t
  "When non-nil and corfu is installed, enable `corfu-mode' in rooms.
Emoji completion then pops up while typing, e.g. after \":th\"."
  :type 'boolean :group 'rockmacs)

(declare-function corfu-mode "corfu")

(define-derived-mode rockmacs-room-mode fundamental-mode "RC"
  "Major mode for Rocket.Chat room buffers.

\\{rockmacs-room-mode-map}"
  (setq-local buffer-undo-list t
              truncate-lines nil
              word-wrap t
              scroll-conservatively 101
              header-line-format '(:eval (rockmacs-room--header-line)))
  (visual-line-mode 1)
  (add-hook 'kill-buffer-hook #'rockmacs-room--on-kill nil t)
  (add-hook 'post-command-hook #'rockmacs-room--post-command nil t)
  (add-hook 'after-change-functions #'rockmacs-room--after-change nil t)
  (add-hook 'completion-at-point-functions #'rockmacs-emoji-completion-at-point nil t)
  (yank-media-handler "image/.*" #'rockmacs-room--yank-media-image)
  (when (and rockmacs-room-use-corfu (fboundp 'corfu-mode))
    (corfu-mode 1)))

(defun rockmacs-room--header-line ()
  "Return the header line for the current room."
  (let* ((sub (gethash rockmacs-room-rid rockmacs-store-subscriptions))
         (room (gethash rockmacs-room-rid rockmacs-store-rooms))
         (topic (or (alist-get 'topic room) "")))
    (concat
     (propertize (rockmacs-store-room-name rockmacs-room-rid) 'face 'bold)
     (when rockmacs-room-tmid (propertize "  [thread]" 'face 'rockmacs-meta))
     (unless (string-empty-p topic) (concat "  — " topic))
     (when rockmacs-room--editing (propertize "  [editing, C-c C-g cancels]"
                                              'face 'warning))
     (when rockmacs-room--typing
       (propertize (format "  %s typing…"
                           (string-join rockmacs-room--typing ", "))
                   'face 'rockmacs-meta))
     (when (and sub (alist-get 'archived sub)) "  (archived)"))))

(defun rockmacs-room--prompt ()
  "Return the prompt string."
  (propertize (if rockmacs-room-tmid "thread> " "> ")
              'face 'minibuffer-prompt
              'read-only t
              'rear-nonsticky t
              'front-sticky '(read-only)
              'field 'prompt))

(defun rockmacs-room--setup (rid tmid)
  "Prepare the current buffer for room RID and thread TMID."
  (rockmacs-room-mode)
  (setq rockmacs-room-rid rid
        rockmacs-room-tmid tmid)
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (rockmacs-room--prompt))
    (setq rockmacs-room--input-start (point-max-marker)
          ;; created after the prompt so it stays in front of it
          rockmacs-room--log-end (copy-marker (point-min) t)))
  (puthash (cons rid tmid) (current-buffer) rockmacs-room--buffers)
  (setq rockmacs-room--typing-sub (rockmacs-ddp-watch-room rid)))

(defun rockmacs-room--on-kill ()
  "Clean up when a room buffer is killed."
  (remhash (cons rockmacs-room-rid rockmacs-room-tmid) rockmacs-room--buffers)
  (when rockmacs-room--typing-sub
    (ignore-errors (rockmacs-ddp-unwatch-room rockmacs-room--typing-sub))))

;;;; Opening rooms

(defun rockmacs-room-buffer (rid &optional tmid)
  "Return the live buffer for RID / TMID or nil."
  (let ((buf (gethash (cons rid tmid) rockmacs-room--buffers)))
    (and (buffer-live-p buf) buf)))

;;;###autoload
(defun rockmacs-open-room (rid &optional tmid action)
  "Open the buffer for room RID (thread TMID), display it with ACTION."
  (let ((buf (rockmacs-room-buffer rid tmid)))
    (if buf
        ;; buffer kept across a reconnect: its messages are no longer loaded
        (with-current-buffer buf
          (unless (or rockmacs-room--loading (rockmacs-room--loaded-p))
            (rockmacs-room--reload)))
      (setq buf (generate-new-buffer
                 (format "*rc: %s%s*" (rockmacs-store-room-name rid)
                         (if tmid " (thread)" ""))))
      (with-current-buffer buf
        (rockmacs-room--setup rid tmid)
        (rockmacs-room--redraw)
        (cond (tmid (rockmacs-room--fetch-thread))
              ;; live messages may be there already, history not yet
              ((not (rockmacs-room--loaded-p)) (rockmacs-room-load-older)))))
    (let ((win (display-buffer buf action)))
      (when win
        (select-window win)
        (goto-char (point-max))))
    (rockmacs-room--mark-read rid)
    buf))

;;;###autoload
(defun rockmacs-switch-room (rid)
  "Open a room chosen with completion; RID is its id."
  (interactive
   (let* ((ids (rockmacs-store-room-ids))
          (table (mapcar (lambda (r)
                           (let ((u (rockmacs-store-unread r)))
                             (cons (format "%s%s" (rockmacs-store-room-name r)
                                           (if (> (car u) 0)
                                               (format " (%d)" (car u)) ""))
                                   r)))
                         ids)))
     (list (cdr (assoc (completing-read
                        "Room: "
                        ;; keep our order (latest activity first)
                        (lambda (str pred action)
                          (if (eq action 'metadata)
                              '(metadata (display-sort-function . identity)
                                         (cycle-sort-function . identity))
                            (complete-with-action action table str pred)))
                        nil t)
                       table)))))
  (rockmacs-open-room rid nil '(display-buffer-same-window)))

;;;###autoload
(defun rockmacs-direct-message (username)
  "Open (creating if needed) a direct message room with USERNAME."
  (interactive "sUsername: ")
  (rockmacs-http-request
   "POST" "im.create" :body `((username . ,username))
   :callback (lambda (resp)
               (let* ((room (alist-get 'room resp))
                      (rid (or (alist-get 'rid room) (alist-get '_id room))))
                 (rockmacs-open-room rid nil '(display-buffer-same-window))))))

;;;; Rendering into the buffer

(defun rockmacs-room--visible-p (msg)
  "Non-nil if MSG belongs in the current buffer."
  (let ((tmid (alist-get 'tmid msg)))
    (if rockmacs-room-tmid
        (or (equal tmid rockmacs-room-tmid)
            (equal (alist-get '_id msg) rockmacs-room-tmid))
      (or (null tmid) rockmacs-show-thread-replies (alist-get 'tshow msg)))))

(defun rockmacs-room--messages ()
  "Return messages displayed in this buffer, oldest first."
  (seq-filter #'rockmacs-room--visible-p (rockmacs-store-messages rockmacs-room-rid)))

(defmacro rockmacs-room--preserving-input (&rest body)
  "Run BODY writable, keeping point in the input area if it was there."
  (declare (indent 0) (debug t))
  `(let ((in-input (>= (point) rockmacs-room--input-start))
         (off (- (point) rockmacs-room--input-start))
         (inhibit-read-only t)
         (inhibit-modification-hooks t))
     (save-excursion ,@body)
     (when in-input
       (goto-char (+ rockmacs-room--input-start off)))))

(defun rockmacs-room--redraw ()
  "Re-render all messages of the current buffer."
  (let ((anchor (get-text-property (point) 'rockmacs-msg-id)))
    (rockmacs-room--preserving-input
      (delete-region (point-min) rockmacs-room--log-end)
      (goto-char (point-min))
      (let ((h (gethash rockmacs-room-rid rockmacs-store-histories)))
        (when (and h (rockmacs-history-complete h) (not rockmacs-room-tmid))
          (insert (propertize "— beginning of history —\n"
                              'face 'rockmacs-meta 'read-only t 'front-sticky '(read-only)))))
      (let (prev)
        (dolist (m (rockmacs-room--messages))
          (rockmacs-room--insert-message m prev)
          (setq prev m))))
    (when anchor (rockmacs-room--goto-message anchor))))

(defun rockmacs-room--insert-message (msg prev)
  "Insert the rendering of MSG (after PREV) at point and load its images."
  (let ((start (point)))
    (insert (propertize (rockmacs-render-message msg prev) 'read-only t 'front-sticky '(read-only)))
    (rockmacs-image-load-region start (point))))

(defun rockmacs-room--keep-bottom (buffer)
  "Keep windows on BUFFER that follow the conversation scrolled to the end.
Called when an image changes the height of the log."
  (dolist (win (get-buffer-window-list buffer nil t))
    (with-current-buffer buffer
      (when (>= (window-point win) rockmacs-room--input-start)
        (with-selected-window win
          (unless (pos-visible-in-window-p (point-max))
            (recenter -1)))))))

(add-hook 'rockmacs-image-after-display-functions #'rockmacs-room--keep-bottom)

(defun rockmacs-room--message-region (id)
  "Return (START . END) of message ID in the buffer, or nil."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward 'rockmacs-msg-id id t)))
      (cons (prop-match-beginning match) (prop-match-end match)))))

(defun rockmacs-room--goto-message (id)
  "Move point to message ID."
  (when-let* ((r (rockmacs-room--message-region id)))
    (goto-char (car r))))

(defun rockmacs-room--prev (id)
  "Return the visible message preceding message ID."
  (let (prev)
    (catch 'found
      (dolist (m (rockmacs-room--messages))
        (when (equal (alist-get '_id m) id) (throw 'found prev))
        (setq prev m))
      nil)))

(defun rockmacs-room--append (msg)
  "Render MSG at the end of the log."
  (let* ((win (get-buffer-window (current-buffer) t))
         (follow (and win (>= (window-point win) rockmacs-room--input-start))))
    (rockmacs-room--preserving-input
      (goto-char rockmacs-room--log-end)
      (rockmacs-room--insert-message msg (rockmacs-room--prev (alist-get '_id msg))))
    (when follow
      (set-window-point win (point-max))
      (with-selected-window win
        (unless (pos-visible-in-window-p (point-max))
          (recenter -1))))))

(defun rockmacs-room--replace (msg)
  "Re-render MSG in place."
  (let* ((id (alist-get '_id msg))
         (region (rockmacs-room--message-region id)))
    (if (not region)
        (rockmacs-room--redraw)
      (rockmacs-room--preserving-input
        (goto-char (car region))
        (delete-region (car region) (cdr region))
        (rockmacs-room--insert-message msg (rockmacs-room--prev id))))))

(defun rockmacs-room--remove (id)
  "Remove message ID from the buffer."
  (when-let* ((region (rockmacs-room--message-region id)))
    (rockmacs-room--preserving-input
      (delete-region (car region) (cdr region)))))

(defun rockmacs-room--on-message (rid msg kind)
  "Store hook: update buffers of RID for MSG of KIND."
  (dolist (tmid (delete-dups (list nil (alist-get 'tmid msg) (alist-get '_id msg))))
    (when-let* ((buf (rockmacs-room-buffer rid tmid)))
      (with-current-buffer buf
        (when (or (rockmacs-room--visible-p msg) (eq kind 'delete))
          (pcase kind
            ('new (if (equal (alist-get '_id msg)
                             (alist-get '_id (car (last (rockmacs-room--messages)))))
                      (rockmacs-room--append msg)
                    (rockmacs-room--redraw)))
            ('edit (rockmacs-room--replace msg))
            ('delete (rockmacs-room--remove (alist-get '_id msg)))))
        (when (and (eq kind 'new) (get-buffer-window buf 'visible)
                   (frame-focus-state))
          (rockmacs-room--mark-read rid))))))

(add-hook 'rockmacs-store-message-hook #'rockmacs-room--on-message)

;;;; History

(defun rockmacs-room--loaded-p ()
  "Non-nil if the store holds what the current buffer shows.
For a room, a page of its history was fetched; for a thread, its
first message is known."
  (if rockmacs-room-tmid
      (rockmacs-store-message rockmacs-room-rid rockmacs-room-tmid)
    (when-let* ((h (gethash rockmacs-room-rid rockmacs-store-histories)))
      (rockmacs-history-loaded h))))

(defun rockmacs-room--history-endpoint (rid)
  "Return the legacy history endpoint for RID."
  (pcase (rockmacs-store-room-type rid)
    ("p" "groups.history") ("d" "im.history") (_ "channels.history")))

(defun rockmacs-room-load-older ()
  "Fetch an older page of history for the current room."
  (interactive)
  (unless (or rockmacs-room--loading rockmacs-room-tmid)
    (let* ((rid rockmacs-room-rid)
           (buf (current-buffer))
           (h (rockmacs-store-history rid))
           (oldest (rockmacs-store-oldest-ts rid))
           (new-api (rockmacs-version>= "8.9.0")))
      (if (rockmacs-history-complete h)
          (message "Beginning of history")
        (setq rockmacs-room--loading t)
        (message "Loading history…")
        (rockmacs-http-request
         "GET" (if new-api "rooms.history" (rockmacs-room--history-endpoint rid))
         :params `((roomId . ,rid) (count . ,rockmacs-history-count)
                   ,@(if new-api
                         `((previous . ,(rockmacs-history-cursor h)))
                       `((latest . ,(and oldest (rockmacs-iso8601 oldest))))))
         :callback
         (lambda (resp)
           (let ((msgs (alist-get 'messages resp)))
             (seq-do (lambda (m) (rockmacs-store-add-message m t)) msgs)
             (setf (rockmacs-history-loaded h) t
                   (rockmacs-history-cursor h)
                   (alist-get 'previous (alist-get 'cursor resp)))
             (when (or (< (length msgs) rockmacs-history-count)
                       (and new-api (null (rockmacs-history-cursor h))))
               (setf (rockmacs-history-complete h) t))
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (setq rockmacs-room--loading nil)
                 (rockmacs-room--redraw)
                 (message nil)))))
         :errback
         (lambda (err &rest _)
           (when (buffer-live-p buf)
             (with-current-buffer buf (setq rockmacs-room--loading nil)))
           (message "Rockmacs: history failed: %s" err)))))))

(defun rockmacs-room-beginning ()
  "Go to the beginning of the buffer; if already there, load older history."
  (interactive)
  (if (bobp) (rockmacs-room-load-older)
    (push-mark) (goto-char (point-min))))

(defun rockmacs-room--fetch-thread ()
  "Load the messages of the current thread."
  (let ((buf (current-buffer)) (rid rockmacs-room-rid) (tmid rockmacs-room-tmid))
    (rockmacs-http-request
     "GET" "chat.getMessage" :params `((msgId . ,tmid))
     :callback (lambda (resp)
                 (rockmacs-store-add-message (alist-get 'message resp) t)))
    (rockmacs-http-request
     "GET" "chat.getThreadMessages"
     :params `((tmid . ,tmid) (count . 200) (sort . "{\"ts\":1}"))
     :callback
     (lambda (resp)
       (seq-do (lambda (m)
                 (unless (alist-get 'rid m) (setf (alist-get 'rid m) rid))
                 (rockmacs-store-add-message m t))
               (alist-get 'messages resp))
       (when (buffer-live-p buf)
         (with-current-buffer buf (rockmacs-room--redraw)))))))

(defun rockmacs-room--reload ()
  "Reload the current room or thread buffer from the server.
Needed after `rockmacs-connect', which starts with an empty store."
  (setq rockmacs-room--loading nil
        rockmacs-room--editing nil
        rockmacs-room--typing nil
        rockmacs-room--typing-sub (rockmacs-ddp-watch-room rockmacs-room-rid))
  (if rockmacs-room-tmid
      (rockmacs-room--fetch-thread)
    (rockmacs-room-load-older)))

(defun rockmacs-room--reload-all ()
  "Reload every live room buffer (after a fresh connect)."
  (maphash (lambda (_key buf)
             (when (buffer-live-p buf)
               (with-current-buffer buf (rockmacs-room--reload))))
           rockmacs-room--buffers))

(add-hook 'rockmacs-connected-hook #'rockmacs-room--reload-all)

(defun rockmacs-room--catch-up ()
  "After a reconnect, fetch messages missed in all open rooms."
  (let (done)
    (maphash
     (lambda (key buf)
       (let ((rid (car key)))
         (when (and (buffer-live-p buf) (not (member rid done)))
           (push rid done)
           (let* ((h (rockmacs-store-history rid))
                  (since (or (rockmacs-history-last-update h)
                             (rockmacs-store--msg-ts
                              (car (last (rockmacs-store-messages rid)))))))
             (rockmacs-http-request
              "GET" "chat.syncMessages"
              :params `((roomId . ,rid) (lastUpdate . ,(rockmacs-iso8601 since)))
              :callback
              (lambda (resp)
                (let ((result (alist-get 'result resp)))
                  (seq-do #'rockmacs-store-add-message (alist-get 'updated result))
                  (seq-do (lambda (d) (rockmacs-store-delete-message
                                       rid (alist-get '_id d)))
                          (alist-get 'deleted result)))))))))
     rockmacs-room--buffers)))

(add-hook 'rockmacs-reconnected-hook #'rockmacs-room--catch-up)

;;;; Read state, typing

(defun rockmacs-room--mark-read (rid)
  "Mark RID as read (debounced)."
  (when (> (car (rockmacs-store-unread rid)) 0)
    (when rockmacs-room--read-timer (cancel-timer rockmacs-room--read-timer))
    (setq rockmacs-room--read-timer
          (run-with-idle-timer
           1 nil
           (lambda ()
             (rockmacs-http-request "POST" "subscriptions.read"
                                    :body `((rid . ,rid))))))))

(defun rockmacs-room--on-typing (rid user typing-p)
  "DDP hook: USER is (not) typing in RID."
  (unless (equal user (rockmacs-my-username))
    (dolist (buf (list (rockmacs-room-buffer rid)))
      (when buf
        (with-current-buffer buf
          (setq rockmacs-room--typing
                (if typing-p (cl-adjoin user rockmacs-room--typing :test #'equal)
                  (delete user rockmacs-room--typing)))
          (force-mode-line-update))))))

(add-hook 'rockmacs-ddp-typing-hook #'rockmacs-room--on-typing)

(defun rockmacs-room--after-change (beg _end _len)
  "Announce typing when the input area changes at BEG."
  (when (and rockmacs-send-typing (>= beg rockmacs-room--input-start)
             (not rockmacs-room--sent-typing))
    (setq rockmacs-room--sent-typing t)
    (rockmacs-ddp-notify-typing rockmacs-room-rid t)
    (let ((buf (current-buffer)))
      (run-at-time 5 nil
                   (lambda ()
                     (when (buffer-live-p buf)
                       (with-current-buffer buf
                         (setq rockmacs-room--sent-typing nil)
                         (rockmacs-ddp-notify-typing rockmacs-room-rid nil))))))))

(defun rockmacs-room--post-command ()
  "Mark the room read when the user interacts with it."
  (when (and (eq (current-buffer) (window-buffer (selected-window)))
             (>= (point) rockmacs-room--input-start))
    (rockmacs-room--mark-read rockmacs-room-rid)))

;;;; Input and actions

(defun rockmacs-room--input ()
  "Return the current input text."
  (buffer-substring-no-properties rockmacs-room--input-start (point-max)))

(defun rockmacs-room--set-input (text)
  "Replace the input area with TEXT."
  (delete-region rockmacs-room--input-start (point-max))
  (goto-char (point-max))
  (insert text))

(defun rockmacs-room-newline ()
  "Insert a newline in the input."
  (interactive)
  (if (>= (point) rockmacs-room--input-start) (insert "\n")
    (goto-char (point-max))))

(defun rockmacs-room-send ()
  "Send the input, or follow a link at point in the log."
  (interactive)
  (cond
   ((< (point) rockmacs-room--input-start)
    (if (button-at (point)) (push-button) (goto-char (point-max))))
   (t
    (let ((text (string-trim (rockmacs-room--input))))
      (unless (string-empty-p text)
        (rockmacs-room--set-input "")
        (if rockmacs-room--editing
            (rockmacs-room--send-edit rockmacs-room--editing text)
          (rockmacs-room--send-new text)))))))

(defun rockmacs-room--send-new (text)
  "Send TEXT as a new message with optimistic echo."
  (let* ((id (rockmacs-random-id))
         (rid rockmacs-room-rid)
         (message `((_id . ,id) (rid . ,rid) (msg . ,text)
                    ,@(when rockmacs-room-tmid `((tmid . ,rockmacs-room-tmid))))))
    (rockmacs-store-add-message
     `(,@message (u . ((username . ,(rockmacs-my-username))
                       (name . ,(alist-get 'name (rockmacs-account-me
                                                  (rockmacs--account))))))
                 (ts . ,(* 1000 (float-time)))
                 (rockmacs-pending . t)))
    (rockmacs-http-request
     "POST" "chat.sendMessage" :body `((message . ,message))
     :callback (lambda (resp)
                 (when-let* ((m (alist-get 'message resp)))
                   (rockmacs-store-add-message m)))
     :errback (lambda (err &rest _)
                (message "Rockmacs: send failed: %s" err)
                (rockmacs-store-delete-message rid id)))))

(defun rockmacs-room--send-edit (id text)
  "Replace message ID with TEXT."
  (setq rockmacs-room--editing nil)
  (rockmacs-http-request
   "POST" "chat.update"
   :body `((roomId . ,rockmacs-room-rid) (msgId . ,id) (text . ,text))))

(defun rockmacs-room--own-p (msg)
  "Non-nil if MSG was written by the current user."
  (equal (alist-get 'username (alist-get 'u msg)) (rockmacs-my-username)))

(defun rockmacs-room--target (&optional own)
  "Return the message an action applies to.
With point on a message, that message.  Otherwise (e.g. in the
input area) the most recent message, or with OWN your most recent
one.  System messages (joins etc.) are skipped.  With OWN, a
message at point written by someone else is refused."
  (if-let* ((id (get-text-property (point) 'rockmacs-msg-id)))
      (let ((msg (rockmacs-store-message rockmacs-room-rid id)))
        (cond
         ((null msg)
          ;; text shown, data gone (e.g. after a reconnect)
          (unless rockmacs-room--loading (rockmacs-room--reload))
          (user-error "Room was out of date and is reloading; try again"))
         ((and own (not (rockmacs-room--own-p msg)))
          (user-error "That is not your message"))
         (t msg)))
    (or (seq-find (lambda (m) (and (not (alist-get 't m))
                                   (or (not own) (rockmacs-room--own-p m))))
                  (reverse (rockmacs-room--messages)))
        (user-error (if own "You have not written a message here yet"
                      "No messages in this room yet")))))

(defun rockmacs-room-edit ()
  "Edit the message at point (or your last message)."
  (interactive)
  (let ((msg (rockmacs-room--target t)))
    (setq rockmacs-room--editing (alist-get '_id msg))
    (rockmacs-room--set-input (alist-get 'msg msg))
    (force-mode-line-update)))

(defun rockmacs-room-cancel-edit ()
  "Abort editing."
  (interactive)
  (setq rockmacs-room--editing nil)
  (rockmacs-room--set-input "")
  (force-mode-line-update))

(defun rockmacs-room-delete ()
  "Delete the message at point, or your last message from the input area.
Whether you may delete others' messages is up to the server."
  (interactive)
  (let ((msg (if (get-text-property (point) 'rockmacs-msg-id)
                 (rockmacs-room--target)
               (rockmacs-room--target t))))
    (when (yes-or-no-p (format "Delete \"%s\"? "
                               (truncate-string-to-width
                                (or (alist-get 'msg msg) "") 40 nil nil "…")))
      (rockmacs-http-request
       "POST" "chat.delete"
       :body `((roomId . ,rockmacs-room-rid) (msgId . ,(alist-get '_id msg)))
       :callback (lambda (_) (rockmacs-store-delete-message
                              (alist-get 'rid msg) (alist-get '_id msg)))))))

(defun rockmacs-room--reactions (msg)
  "Return (NAMES . MINE) for the reactions on MSG, names without colons."
  (let ((me (rockmacs-my-username)) names mine)
    (pcase-dolist (`(,emoji . ,info) (alist-get 'reactions msg))
      (let ((name (string-trim (symbol-name emoji) ":" ":")))
        (push name names)
        (when (seq-contains-p (alist-get 'usernames info) me)
          (push name mine))))
    (cons (nreverse names) mine)))

(defun rockmacs-room-react (msg emoji)
  "Toggle reaction EMOJI (a shortname) on MSG.
Interactively, MSG is the message at point, or the latest message
when point is in the input area; EMOJI is read with a picker
showing each emoji, the message's reactions listed first."
  (interactive
   (let* ((msg (rockmacs-room--target))
          (r (rockmacs-room--reactions msg)))
     (list msg (rockmacs-emoji-read
                (format "React to %s: %s → "
                        (alist-get 'username (alist-get 'u msg))
                        (truncate-string-to-width
                         (string-replace "\n" " " (or (alist-get 'msg msg) ""))
                         40 nil nil "…"))
                (car r) (cdr r)))))
  (rockmacs-emoji-note-used emoji)
  (rockmacs-http-request
   "POST" "chat.react"
   :body `((messageId . ,(alist-get '_id msg))
           (emoji . ,(concat ":" emoji ":")))
   :errback (lambda (err &rest _)
              (message "Rockmacs: reaction :%s: failed: %s" emoji err))))

(defun rockmacs-room-thread ()
  "Open the thread of the message at point."
  (interactive)
  (let* ((msg (rockmacs-room--target))
         (tmid (or (alist-get 'tmid msg) (alist-get '_id msg))))
    (rockmacs-open-room rockmacs-room-rid tmid
                        '((display-buffer-below-selected) (window-height . 0.4)))))

(defun rockmacs-room-upload (file &optional description)
  "Upload FILE to the current room with DESCRIPTION."
  (interactive (list (read-file-name "Upload: " nil nil t)
                     (read-string "Description: ")))
  (rockmacs-room--upload (file-name-nondirectory file)
                         (with-temp-buffer
                           (set-buffer-multibyte nil)
                           (insert-file-contents-literally file)
                           (buffer-string))
                         (or (mailcap-file-name-to-mime-type file)
                             "application/octet-stream")
                         description))

(defun rockmacs-room--upload (name bytes mime &optional description)
  "Upload BYTES (unibyte) as file NAME of type MIME with DESCRIPTION.
The file goes to the current room, or thread in a thread buffer."
  (let ((rid rockmacs-room-rid)
        (tmid rockmacs-room-tmid)
        (desc (unless (string-empty-p (or description "")) description)))
    (message "Uploading %s..." name)
    (if (rockmacs-version>= "6.8.0")
        (pcase-let ((`(,body . ,ctype)
                     (rockmacs-http-multipart nil "file" name bytes mime)))
          (rockmacs-http-request
           "POST" (concat "rooms.media/" rid)
           :raw-body body :content-type ctype
           :callback
           (lambda (resp)
             (let ((fid (alist-get '_id (alist-get 'file resp))))
               (rockmacs-http-request
                "POST" (format "rooms.mediaConfirm/%s/%s" rid fid)
                :body `((msg . "")
                        ,@(when desc `((description . ,desc)))
                        ,@(when tmid `((tmid . ,tmid))))
                :callback (lambda (_) (message "Uploaded %s" name)))))))
      (pcase-let ((`(,body . ,ctype)
                   (rockmacs-http-multipart
                    `(,@(when desc `(("description" . ,desc)))
                      ,@(when tmid `(("tmid" . ,tmid))))
                    "file" name bytes mime)))
        (rockmacs-http-request
         "POST" (concat "rooms.upload/" rid)
         :raw-body body :content-type ctype
         :callback (lambda (_) (message "Uploaded %s" name)))))))

;;;; Pasting images

(defconst rockmacs-room--image-types '(image/png image/jpeg image/gif image/webp)
  "Clipboard image types that are uploaded on yank, preferred first.")

(defconst rockmacs-room--text-types
  '(UTF8_STRING STRING TEXT COMPOUND_TEXT text/plain text/plain\;charset=utf-8)
  "Clipboard types that mean the clipboard holds text.")

(defun rockmacs-room--clipboard-image ()
  "Return (MIME . BYTES) of an image on the clipboard, or nil.
Nil as well when the clipboard also offers text: then yanking that
text is meant (spreadsheets, for one, add a picture of copied cells).
Only graphical frames can read images from the clipboard."
  (when (display-graphic-p)
    (let ((targets (ignore-errors (gui-get-selection 'CLIPBOARD 'TARGETS))))
      (when (and (vectorp targets)
                 (not (seq-intersection targets rockmacs-room--text-types)))
        (seq-some
         (lambda (type)
           (when-let* (((seq-contains-p targets type))
                       (data (rockmacs-room--clipboard-data type)))
             (cons (symbol-name type) data)))
         rockmacs-room--image-types)))))

(defun rockmacs-room--clipboard-data (type)
  "Return the clipboard contents of TYPE as unibyte bytes, or nil."
  ;; a `selection-coding-system' set for text would decode the bytes
  (let* ((selection-coding-system nil)
         (next-selection-coding-system nil)
         (data (ignore-errors (gui-get-selection 'CLIPBOARD type))))
    (when (and (stringp data) (> (length data) 0))
      (rockmacs-room--unibyte data))))

(defun rockmacs-room--unibyte (data)
  "Return DATA as a unibyte string of its bytes, or nil if it has none."
  (if (multibyte-string-p data)
      (ignore-errors (string-to-unibyte data))
    data))

(defun rockmacs-room--image-preview (bytes)
  "Return a string displaying image BYTES that fits the minibuffer, or nil."
  (let* ((line (frame-char-height))
         (mini (if (floatp max-mini-window-height)
                   (* max-mini-window-height (frame-pixel-height))
                 (* max-mini-window-height line)))
         (height (min rockmacs-image-max-height (truncate (- mini (* 2 line))))))
    (when-let* (((display-images-p))
                ((> height (* 2 line)))
                (image (ignore-errors
                         (create-image bytes nil t
                                       :max-width rockmacs-image-max-width
                                       :max-height height))))
      (concat (propertize " " 'display image) "\n"))))

(defun rockmacs-room--paste-image (mime bytes)
  "Upload image BYTES of type MIME, after showing it with a prompt.
The prompt asks for a description; \\[keyboard-quit] cancels the upload."
  (let* ((ext (if (equal mime "image/jpeg") "jpg"
                (cadr (split-string mime "/"))))
         (name (format-time-string (concat "Clipboard %Y-%m-%d %H-%M-%S." ext)))
         (desc (read-string
                (concat (rockmacs-room--image-preview bytes)
                        (format "Upload %s (%s), description: "
                                name (file-size-human-readable (length bytes) 'iec " "))))))
    (rockmacs-room--upload name bytes mime desc)))

(defun rockmacs-room-yank (&optional arg)
  "Upload the image on the clipboard, or else yank as `yank' does.
An image (a screenshot, say) is shown in the minibuffer with a prompt
for its description.  When the clipboard holds text, or nothing from
another program, this is `yank' with ARG.  With `select-enable-clipboard'
off, `yank' ignores the clipboard and so does this: use `yank-media'."
  (interactive "*P")
  (if-let* ((select-enable-clipboard)
            (image (rockmacs-room--clipboard-image)))
      (rockmacs-room--paste-image (car image) (cdr image))
    (yank arg)))

;; `delete-selection-mode' replaces the region on yank, as with `yank'
(put 'rockmacs-room-yank 'delete-selection 'yank)

(defun rockmacs-room--yank-media-image (type data)
  "Upload image DATA of TYPE: the `yank-media' handler of room buffers."
  (if-let* ((bytes (rockmacs-room--unibyte data)))
      (rockmacs-room--paste-image (symbol-name type) bytes)
    (user-error "Clipboard image could not be read")))

(defun rockmacs-room-previous-message ()
  "Move to the previous message."
  (interactive)
  (let ((m (text-property-search-backward 'rockmacs-msg-id nil nil t)))
    (when m (goto-char (prop-match-beginning m)))))

(defun rockmacs-room-next-message ()
  "Move to the next message."
  (interactive)
  (let ((m (text-property-search-forward 'rockmacs-msg-id nil nil t)))
    (when m (goto-char (prop-match-beginning m)))))

(defun rockmacs-room-copy-link ()
  "Copy a permalink to the message at point."
  (interactive)
  (let* ((msg (rockmacs-room--target))
         (rid rockmacs-room-rid)
         (type (pcase (rockmacs-store-room-type rid)
                 ("p" "group") ("d" "direct") (_ "channel")))
         (url (format "%s/%s/%s?msg=%s" (rockmacs-account-url (rockmacs--account))
                      type (or (alist-get 'name (gethash rid rockmacs-store-subscriptions))
                               rid)
                      (alist-get '_id msg))))
    (kill-new url)
    (message "Copied %s" url)))

(provide 'rockmacs-room)
;;; rockmacs-room.el ends here
