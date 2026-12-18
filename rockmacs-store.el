;;; rockmacs-store.el --- In-memory state and SQLite cache  -*- lexical-binding: t; -*-

;;; Commentary:

;; All state lives in hash tables keyed by Rocket.Chat ids:
;;
;; - subscriptions: rid -> subscription alist (name, unread, alert, ...)
;; - rooms:         rid -> room alist (lastMessage, prid, teamMain, ...)
;; - histories:     rid -> `rockmacs-history' (messages of loaded rooms)
;; - presence:      username -> status symbol
;;
;; Consumers register on `rockmacs-store-rooms-changed-hook' and
;; `rockmacs-store-message-hook'.  The room list is cached in SQLite so
;; the sidebar can be drawn before the network answers.

;;; Code:

(require 'rockmacs)
(require 'rockmacs-http)
(require 'seq)
(require 'sqlite)

(defvar rockmacs-store-subscriptions (make-hash-table :test #'equal))
(defvar rockmacs-store-rooms (make-hash-table :test #'equal))
(defvar rockmacs-store-histories (make-hash-table :test #'equal))
(defvar rockmacs-store-presence (make-hash-table :test #'equal))
(defvar rockmacs-store--activity (make-hash-table :test #'equal)
  "Room id -> float time of the newest message seen live or in history.")

(defvar rockmacs-store--last-sync nil
  "Float time of the last successful room sync.")

(defvar rockmacs-store-rooms-changed-hook nil
  "Hook run (with no args) when subscriptions, rooms or presence change.")

(defvar rockmacs-store-message-hook nil
  "Abnormal hook called with (RID MSG KIND).
KIND is `new', `edit' or `delete'.")

(cl-defstruct (rockmacs-history (:constructor rockmacs-history--create)
                                (:copier nil))
  (by-id (make-hash-table :test #'equal))
  (order nil)          ; list of message ids, oldest first
  (complete nil)       ; non-nil when the beginning of history is loaded
  (cursor nil)         ; rooms.history "previous" cursor (server >= 8.9)
  (loaded nil)         ; non-nil once a page of history was fetched
  (last-update nil))   ; float time of the newest update seen

(defun rockmacs-store-reset ()
  "Clear all state."
  (dolist (tbl (list rockmacs-store-subscriptions rockmacs-store-rooms
                     rockmacs-store-histories rockmacs-store-presence
                     rockmacs-store--activity))
    (clrhash tbl))
  (setq rockmacs-store--last-sync nil))

;;;; Rooms and subscriptions

(defun rockmacs-store-room-name (rid)
  "Return the display name for RID."
  (let ((sub (gethash rid rockmacs-store-subscriptions)))
    (or (alist-get 'fname sub) (alist-get 'name sub)
        (alist-get 'fname (gethash rid rockmacs-store-rooms))
        (alist-get 'name (gethash rid rockmacs-store-rooms))
        rid)))

(defun rockmacs-store-room-type (rid)
  "Return the room type of RID as a string: c, p, d or l."
  (or (alist-get 't (gethash rid rockmacs-store-subscriptions))
      (alist-get 't (gethash rid rockmacs-store-rooms))))

(defun rockmacs-store-room-category (rid)
  "Return the sidebar category symbol for RID."
  (let ((sub (gethash rid rockmacs-store-subscriptions))
        (room (gethash rid rockmacs-store-rooms)))
    (cond ((alist-get 'f sub) 'favorites)
          ((or (alist-get 'prid sub) (alist-get 'prid room)) 'discussions)
          ((alist-get 'teamMain room) 'teams)
          (t (pcase (rockmacs-store-room-type rid)
               ("c" 'channels) ("p" 'groups) ("d" 'directs)
               (_ 'other))))))

(defun rockmacs-store-dm-username (rid)
  "For a direct room RID return the other participant's username."
  (let ((sub (gethash rid rockmacs-store-subscriptions)))
    (when (equal (alist-get 't sub) "d")
      (alist-get 'name sub))))

(defun rockmacs-store-unread (rid)
  "Return (UNREAD . MENTIONS) for RID."
  (let ((sub (gethash rid rockmacs-store-subscriptions)))
    (cons (or (alist-get 'unread sub) 0)
          (+ (or (alist-get 'userMentions sub) 0)
             (or (alist-get 'groupMentions sub) 0)))))

(defcustom rockmacs-room-sort 'activity
  "Order of rooms in the sidebar and room completion.
`activity': most recent message first.  `name': alphabetical."
  :type '(choice (const activity) (const name))
  :group 'rockmacs)

(defun rockmacs-store-room-activity (rid)
  "Return the time (float) of the latest activity in RID, or 0."
  (let ((room (gethash rid rockmacs-store-rooms))
        (sub (gethash rid rockmacs-store-subscriptions)))
    (max (or (gethash rid rockmacs-store--activity) 0)
         (or (rockmacs-ts (alist-get 'lm room)) 0)
         (or (rockmacs-ts (alist-get 'ts (alist-get 'lastMessage room))) 0)
         ;; rooms without messages: when we joined / last changed
         (or (rockmacs-ts (alist-get 'ts sub)) 0))))

(defun rockmacs-store--note-activity (rid ts)
  "Record message time TS for RID.  Return non-nil if it is the newest."
  (when (and ts (> ts (rockmacs-store-room-activity rid)))
    (puthash rid ts rockmacs-store--activity)
    t))

(defun rockmacs-store-room-ids (&optional category)
  "Return open room ids, optionally only those in CATEGORY.
Sorted according to `rockmacs-room-sort'."
  (let (ids)
    (maphash (lambda (rid sub)
               (when (and (not (eq (alist-get 'open sub 'none) nil))
                          (or (null category)
                              (eq category (rockmacs-store-room-category rid))))
                 (push rid ids)))
             rockmacs-store-subscriptions)
    (if (eq rockmacs-room-sort 'name)
        (sort ids :key (lambda (r) (downcase (rockmacs-store-room-name r))))
      ;; newest first; ties (no activity known) alphabetically
      (sort ids :key (lambda (r) (list (- (rockmacs-store-room-activity r))
                                       (downcase (rockmacs-store-room-name r))))))))

(defun rockmacs-store-put-subscription (sub)
  "Insert or update subscription SUB."
  (puthash (alist-get 'rid sub) sub rockmacs-store-subscriptions))

(defun rockmacs-store-remove-subscription (sub)
  "Remove subscription SUB (alist with at least rid or _id)."
  (let ((rid (alist-get 'rid sub)))
    (if rid
        (remhash rid rockmacs-store-subscriptions)
      (let ((id (alist-get '_id sub)))
        (maphash (lambda (k v) (when (equal (alist-get '_id v) id)
                                 (remhash k rockmacs-store-subscriptions)))
                 rockmacs-store-subscriptions)))))

(defun rockmacs-store-put-room (room)
  "Insert or update ROOM."
  (puthash (alist-get '_id room) room rockmacs-store-rooms))

(defun rockmacs-store-set-presence (username status &optional quiet)
  "Record STATUS (symbol) for USERNAME.
Return non-nil if it changed; run the rooms-changed hook unless QUIET."
  (unless (eq (gethash username rockmacs-store-presence) status)
    (puthash username status rockmacs-store-presence)
    (unless quiet (run-hooks 'rockmacs-store-rooms-changed-hook))
    t))

(defun rockmacs-store-dm-partners ()
  "Return an alist (UID . USERNAME) of one-to-one direct-message partners."
  (let ((me (rockmacs-account-uid (rockmacs--account))) partners)
    (maphash
     (lambda (rid sub)
       (when (equal (alist-get 't sub) "d")
         (let* ((uids (alist-get 'uids (gethash rid rockmacs-store-rooms)))
                (others (if uids
                            (remove me (append uids nil))
                          ;; no room record: a 1:1 room id is both user ids
                          (cond ((string-prefix-p me rid) (list (substring rid (length me))))
                                ((string-suffix-p me rid) (list (string-remove-suffix me rid)))))))
           (when (and (= (length others) 1) (not (string-empty-p (car others))))
             (push (cons (car others) (alist-get 'name sub)) partners)))))
     rockmacs-store-subscriptions)
    partners))

(defun rockmacs-store-dm-partner-p (username)
  "Non-nil if there is a direct-message room with USERNAME."
  (catch 'found
    (maphash (lambda (_rid sub)
               (when (and (equal (alist-get 't sub) "d")
                          (equal (alist-get 'name sub) username))
                 (throw 'found t)))
             rockmacs-store-subscriptions)
    nil))

(defun rockmacs-store--status-symbol (status)
  "Map the presence STATUS string of the REST API to a symbol."
  (pcase status
    ("online" 'online) ("away" 'away) ("busy" 'busy) (_ 'offline)))

(defun rockmacs-store-fetch-presence (uids)
  "Fetch and record the presence of users UIDS.
The server leaves offline users out of its answer."
  (let ((names (rockmacs-store-dm-partners)))
    (dolist (chunk (seq-split uids 100))
      (rockmacs-http-request
       "GET" "users.presence" :params `((ids . ,(string-join chunk ",")))
       :callback
       (lambda (resp)
         (let ((changed nil) (seen nil))
           (seq-do (lambda (u)
                     (push (alist-get '_id u) seen)
                     (when (rockmacs-store-set-presence
                            (alist-get 'username u)
                            (rockmacs-store--status-symbol (alist-get 'status u)) t)
                       (setq changed t)))
                   (alist-get 'users resp))
           (dolist (uid chunk)
             (when-let* (((not (member uid seen)))
                         (name (alist-get uid names nil nil #'equal)))
               (when (rockmacs-store-set-presence name 'offline t)
                 (setq changed t))))
           (when changed (run-hooks 'rockmacs-store-rooms-changed-hook))))
       :errback (lambda (err &rest _)
                  (message "Rockmacs: presence not available: %s" err))))))

(defun rockmacs-store-sync-rooms (&optional done)
  "Fetch subscriptions and rooms incrementally, then call DONE."
  (let* ((since (and rockmacs-store--last-sync
                     (rockmacs-iso8601 rockmacs-store--last-sync)))
         (started (float-time))
         (pending 2)
         (finish (lambda ()
                   (when (zerop (cl-decf pending))
                     (setq rockmacs-store--last-sync started)
                     (rockmacs-store-cache-save)
                     (run-hooks 'rockmacs-store-rooms-changed-hook)
                     (when done (funcall done))))))
    (rockmacs-http-request
     "GET" "subscriptions.get" :params `((updatedSince . ,since))
     :callback
     (lambda (resp)
       (seq-do #'rockmacs-store-put-subscription
               (or (alist-get 'update resp) (alist-get 'subscriptions resp)))
       (seq-do #'rockmacs-store-remove-subscription (alist-get 'remove resp))
       (funcall finish)))
    (rockmacs-http-request
     "GET" "rooms.get" :params `((updatedSince . ,since))
     :callback
     (lambda (resp)
       (seq-do #'rockmacs-store-put-room
               (or (alist-get 'update resp) (alist-get 'rooms resp)))
       (seq-do (lambda (r) (remhash (alist-get '_id r) rockmacs-store-rooms))
               (alist-get 'remove resp))
       (funcall finish)))))

;;;; Messages

(defun rockmacs-store-history (rid)
  "Return the `rockmacs-history' of RID, creating it if needed."
  (or (gethash rid rockmacs-store-histories)
      (puthash rid (rockmacs-history--create) rockmacs-store-histories)))

(defun rockmacs-store-message (rid id)
  "Return message ID of room RID, or nil."
  (when-let* ((h (gethash rid rockmacs-store-histories)))
    (gethash id (rockmacs-history-by-id h))))

(defun rockmacs-store-messages (rid)
  "Return the loaded messages of RID, oldest first."
  (when-let* ((h (gethash rid rockmacs-store-histories)))
    (let ((tbl (rockmacs-history-by-id h)))
      (mapcar (lambda (id) (gethash id tbl)) (rockmacs-history-order h)))))

(defun rockmacs-store--msg-ts (msg)
  "Return the timestamp of MSG as a float."
  (or (rockmacs-ts (alist-get 'ts msg)) 0))

(defun rockmacs-store-add-message (msg &optional quiet)
  "Insert or update MSG.  Return `new', `edit' or `delete'.
Runs `rockmacs-store-message-hook' unless QUIET."
  (let* ((rid (alist-get 'rid msg))
         (id (alist-get '_id msg))
         (h (rockmacs-store-history rid))
         (tbl (rockmacs-history-by-id h))
         (kind (if (gethash id tbl) 'edit 'new))
         (upd (rockmacs-ts (alist-get '_updatedAt msg))))
    (when (and upd (or (null (rockmacs-history-last-update h))
                       (> upd (rockmacs-history-last-update h))))
      (setf (rockmacs-history-last-update h) upd))
    (puthash id msg tbl)
    (when (eq kind 'new)
      (let ((ts (rockmacs-store--msg-ts msg))
            (order (rockmacs-history-order h)))
        ;; Fast path: newest message goes at the end.
        (if (or (null order)
                (>= ts (rockmacs-store--msg-ts (gethash (car (last order)) tbl))))
            (setf (rockmacs-history-order h) (nconc order (list id)))
          (setf (rockmacs-history-order h)
                (sort (cons id order)
                      :key (lambda (i) (rockmacs-store--msg-ts (gethash i tbl))))))))
    (when (and (rockmacs-store--note-activity rid (rockmacs-store--msg-ts msg))
               (not quiet))
      ;; a room moved up in the activity order
      (run-hooks 'rockmacs-store-rooms-changed-hook))
    (unless quiet (run-hook-with-args 'rockmacs-store-message-hook rid msg kind))
    kind))

(defun rockmacs-store-delete-message (rid id)
  "Remove message ID from room RID."
  (when-let* ((h (gethash rid rockmacs-store-histories))
              (msg (gethash id (rockmacs-history-by-id h))))
    (remhash id (rockmacs-history-by-id h))
    (setf (rockmacs-history-order h) (delete id (rockmacs-history-order h)))
    (run-hook-with-args 'rockmacs-store-message-hook rid msg 'delete)))

(defun rockmacs-store-oldest-ts (rid)
  "Return the timestamp of the oldest loaded message in RID."
  (when-let* ((h (gethash rid rockmacs-store-histories))
              (id (car (rockmacs-history-order h))))
    (rockmacs-store--msg-ts (gethash id (rockmacs-history-by-id h)))))

;;;; SQLite cache

(defvar rockmacs-store--db nil)

(defun rockmacs-store--db ()
  "Return the open cache database, or nil when disabled/unavailable."
  (when (and rockmacs-cache-file (sqlite-available-p))
    (or rockmacs-store--db
        (let ((db (sqlite-open rockmacs-cache-file)))
          ;; holds the session token: owner-only access
          (set-file-modes rockmacs-cache-file #o600)
          (sqlite-execute db "CREATE TABLE IF NOT EXISTS kv (host TEXT, key TEXT, value TEXT, PRIMARY KEY (host, key))")
          (setq rockmacs-store--db db)))))

(defun rockmacs-store-kv-get (host key)
  "Return the Lisp value stored under HOST and KEY, or nil."
  (when-let* ((db (rockmacs-store--db))
              (row (car (sqlite-select db "SELECT value FROM kv WHERE host = ? AND key = ?"
                                       (list host key)))))
    (ignore-errors (car (read-from-string (car row))))))

(defun rockmacs-store-kv-put (host key value)
  "Store Lisp VALUE under HOST and KEY; nil deletes it."
  (when-let* ((db (rockmacs-store--db)))
    (if value
        (sqlite-execute db "INSERT OR REPLACE INTO kv VALUES (?, ?, ?)"
                        (list host key (prin1-to-string value)))
      (sqlite-execute db "DELETE FROM kv WHERE host = ? AND key = ?" (list host key)))))

(defun rockmacs-store-cache-save ()
  "Persist the room list for the current host."
  (when-let* ((db (rockmacs-store--db))
              (acct rockmacs--account))
    (let ((host (rockmacs-account-host acct))
          (enc (lambda (tbl)
                 (let (l) (maphash (lambda (_ v) (push v l)) tbl)
                      (json-serialize (vconcat l) :null-object :null
                                      :false-object :false)))))
      (with-sqlite-transaction db
        (dolist (kv `(("subscriptions" . ,(funcall enc rockmacs-store-subscriptions))
                      ("rooms" . ,(funcall enc rockmacs-store-rooms))
                      ("last-sync" . ,(number-to-string rockmacs-store--last-sync))))
          (sqlite-execute db "INSERT OR REPLACE INTO kv VALUES (?, ?, ?)"
                          (list host (car kv) (cdr kv))))))))

(defun rockmacs-store-cache-load (host)
  "Load the cached room list for HOST."
  (when-let* ((db (rockmacs-store--db)))
    (pcase-dolist (`(,key ,value)
                   (sqlite-select db "SELECT key, value FROM kv WHERE host = ?"
                                  (list host)))
      (pcase key
        ("subscriptions" (seq-do #'rockmacs-store-put-subscription
                                 (rockmacs-json-parse value)))
        ("rooms" (seq-do #'rockmacs-store-put-room (rockmacs-json-parse value)))
        ("last-sync" (setq rockmacs-store--last-sync (string-to-number value)))))))

(provide 'rockmacs-store)
;;; rockmacs-store.el ends here
