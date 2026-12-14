;;; rockmacs-ddp.el --- Realtime (DDP over WebSocket)  -*- lexical-binding: t; -*-

;;; Commentary:

;; Rocket.Chat's realtime API speaks Meteor DDP over a WebSocket at
;; /websocket.  It is used only for push events; actions go through
;; REST because DDP methods are deprecated (many removed in 9.0).
;;
;; Streams subscribed:
;;   stream-room-messages  "__my_messages__"            new/edited messages
;;   stream-notify-user    "<uid>/subscriptions-changed" unread, open/close
;;   stream-notify-user    "<uid>/rooms-changed"         room metadata
;;   stream-notify-user    "<uid>/notification"          desktop notifications
;;   stream-notify-logged  "user-status"                 presence
;;   stream-notify-room    "<rid>/user-activity"         typing (per open room)

;;; Code:

(require 'websocket)
(require 'rockmacs)
(require 'rockmacs-http)
(require 'rockmacs-store)

(defcustom rockmacs-ddp-max-backoff 60
  "Maximum seconds between reconnect attempts."
  :type 'natnum
  :group 'rockmacs)

(cl-defstruct (rockmacs-ddp (:constructor rockmacs-ddp--create)
                            (:copier nil))
  ws
  (next-id 0)
  (methods (make-hash-table :test #'equal))  ; id -> callback
  (subs (make-hash-table :test #'equal))     ; id -> (name . params)
  (handlers (make-hash-table :test #'equal)) ; "collection/event" -> fn
  (backoff 1)
  stopped
  ever-connected
  timer)

(defvar rockmacs-ddp-typing-hook nil
  "Abnormal hook called with (RID USERNAME TYPING-P).")

(defvar rockmacs-ddp-notification-hook nil
  "Abnormal hook called with the notification payload alist.")

(defun rockmacs-ddp--send (ddp object)
  "Serialize OBJECT and send it over DDP's websocket."
  (when-let* ((ws (rockmacs-ddp-ws ddp))
              ((websocket-openp ws)))
    (websocket-send-text ws (json-serialize object :null-object :null
                                            :false-object :false))))

(defun rockmacs-ddp--id (ddp)
  "Return a fresh message id for DDP."
  (number-to-string (cl-incf (rockmacs-ddp-next-id ddp))))

(defun rockmacs-ddp-call (ddp method params &optional callback)
  "Call DDP METHOD with PARAMS (a vector); CALLBACK gets (RESULT ERROR)."
  (let ((id (rockmacs-ddp--id ddp)))
    (when callback (puthash id callback (rockmacs-ddp-methods ddp)))
    (rockmacs-ddp--send ddp `((msg . "method") (method . ,method)
                              (id . ,id) (params . ,params)))))

(defun rockmacs-ddp-subscribe (ddp name event)
  "Subscribe DDP to stream NAME for EVENT.  Return the subscription id.
The subscription is remembered and replayed after reconnects."
  (let ((id (rockmacs-ddp--id ddp))
        (params (vector event :false)))
    (puthash id (cons name params) (rockmacs-ddp-subs ddp))
    (rockmacs-ddp--send ddp `((msg . "sub") (id . ,id) (name . ,name)
                              (params . ,params)))
    id))

(defun rockmacs-ddp-unsubscribe (ddp id)
  "Remove subscription ID from DDP."
  (when id
    (remhash id (rockmacs-ddp-subs ddp))
    (rockmacs-ddp--send ddp `((msg . "unsub") (id . ,id)))))

(defun rockmacs-ddp--ws-url (acct)
  "Return the websocket URL for ACCT."
  (concat (replace-regexp-in-string "\\`http" "ws" (rockmacs-account-url acct))
          "/websocket"))

;;;; Lifecycle

(defun rockmacs-ddp-start (acct)
  "Open the realtime connection for ACCT."
  (let ((ddp (or (rockmacs-account-ddp acct)
                 (setf (rockmacs-account-ddp acct) (rockmacs-ddp--create)))))
    (setf (rockmacs-ddp-stopped ddp) nil)
    (rockmacs-ddp--register-default-handlers ddp acct)
    (rockmacs-ddp--open ddp acct)))

(defun rockmacs-ddp-stop (acct)
  "Close the realtime connection of ACCT for good."
  (when-let* ((ddp (rockmacs-account-ddp acct)))
    (setf (rockmacs-ddp-stopped ddp) t)
    (when (rockmacs-ddp-timer ddp) (cancel-timer (rockmacs-ddp-timer ddp)))
    (when (rockmacs-ddp-ws ddp) (ignore-errors (websocket-close (rockmacs-ddp-ws ddp))))))

(defun rockmacs-ddp--open (ddp acct)
  "Open the websocket of DDP for ACCT."
  (setf (rockmacs-ddp-ws ddp)
        (websocket-open
         (rockmacs-ddp--ws-url acct)
         :on-open (lambda (_ws)
                    (rockmacs-ddp--send ddp '((msg . "connect") (version . "1")
                                              (support . ["1"]))))
         :on-message (lambda (_ws frame)
                       (rockmacs-ddp--dispatch
                        ddp acct (rockmacs-json-parse (websocket-frame-text frame))))
         :on-close (lambda (_ws) (rockmacs-ddp--schedule-reconnect ddp acct))
         :on-error (lambda (_ws type err)
                     (message "Rockmacs: websocket %s error: %S" type err)))))

(defun rockmacs-ddp--schedule-reconnect (ddp acct)
  "Reconnect DDP for ACCT after an exponential backoff."
  (unless (rockmacs-ddp-stopped ddp)
    (let ((delay (rockmacs-ddp-backoff ddp)))
      (message "Rockmacs: connection lost, reconnecting in %ds" delay)
      (setf (rockmacs-ddp-backoff ddp) (min rockmacs-ddp-max-backoff (* 2 delay))
            (rockmacs-ddp-timer ddp)
            (run-at-time delay nil #'rockmacs-ddp--open ddp acct)))))

(defun rockmacs-ddp--logged-in (ddp acct)
  "Replay subscriptions of DDP after login of ACCT."
  (let ((reconnect (rockmacs-ddp-ever-connected ddp))
        (subs (rockmacs-ddp-subs ddp)))
    (setf (rockmacs-ddp-backoff ddp) 1
          (rockmacs-ddp-ever-connected ddp) t)
    (if (zerop (hash-table-count subs))
        (let ((uid (rockmacs-account-uid acct)))
          (rockmacs-ddp-subscribe ddp "stream-room-messages" "__my_messages__")
          (dolist (ev '("subscriptions-changed" "rooms-changed" "notification"))
            (rockmacs-ddp-subscribe ddp "stream-notify-user" (concat uid "/" ev)))
          (rockmacs-ddp-subscribe ddp "stream-notify-logged" "user-status"))
      (maphash (lambda (id spec)
                 (rockmacs-ddp--send ddp `((msg . "sub") (id . ,id)
                                           (name . ,(car spec))
                                           (params . ,(cdr spec)))))
               subs))
    (when reconnect
      (rockmacs-store-sync-rooms)
      (run-hooks 'rockmacs-reconnected-hook))))

;;;; Dispatch

(defun rockmacs-ddp--dispatch (ddp acct msg)
  "Handle one parsed DDP MSG for DDP and ACCT."
  (pcase (alist-get 'msg msg)
    ("ping" (rockmacs-ddp--send ddp '((msg . "pong"))))
    ("connected"
     (rockmacs-ddp-call ddp "login"
                        (vector `((resume . ,(rockmacs-account-token acct))))
                        (lambda (_result err)
                          (if err
                              (message "Rockmacs: realtime login failed: %s"
                                       (alist-get 'reason err))
                            (rockmacs-ddp--logged-in ddp acct)))))
    ("result"
     (let* ((id (alist-get 'id msg))
            (cb (gethash id (rockmacs-ddp-methods ddp))))
       (when cb
         (remhash id (rockmacs-ddp-methods ddp))
         (funcall cb (alist-get 'result msg) (alist-get 'error msg)))))
    ("nosub"
     (when-let* ((err (alist-get 'error msg)))
       (message "Rockmacs: subscription %s refused: %s"
                (alist-get 'id msg) (alist-get 'reason err))))
    ("changed"
     (let* ((fields (alist-get 'fields msg))
            (collection (alist-get 'collection msg))
            (event (alist-get 'eventName fields))
            (args (alist-get 'args fields)))
       (rockmacs-ddp--handle-event ddp collection event args)))))

(defun rockmacs-ddp--handle-event (ddp collection event args)
  "Route stream COLLECTION EVENT with ARGS to the DDP handler table."
  (let* ((suffix (if (and event (string-match "/\\([^/]+\\)\\'" event))
                     (match-string 1 event)
                   event))
         (handler (or (gethash (concat collection "/" suffix)
                               (rockmacs-ddp-handlers ddp))
                      (gethash collection (rockmacs-ddp-handlers ddp)))))
    (when handler
      (condition-case err
          (funcall handler event args)
        (error (message "Rockmacs: handler for %s/%s failed: %S"
                        collection event err))))))

(defun rockmacs-ddp--status-symbol (n)
  "Map numeric presence N to a symbol."
  (pcase n (0 'offline) (1 'online) (2 'away) (3 'busy) (_ 'offline)))

(defun rockmacs-ddp--register-default-handlers (ddp _acct)
  "Install the standard stream handlers on DDP."
  (let ((h (rockmacs-ddp-handlers ddp)))
    (puthash "stream-room-messages"
             (lambda (_event args)
               (seq-do (lambda (m) (rockmacs-store-add-message m)) args))
             h)
    (puthash "stream-notify-user/subscriptions-changed"
             (lambda (_event args)
               (let ((action (aref args 0)) (sub (aref args 1)))
                 (if (equal action "removed")
                     (rockmacs-store-remove-subscription sub)
                   (rockmacs-store-put-subscription sub))
                 (run-hooks 'rockmacs-store-rooms-changed-hook)))
             h)
    (puthash "stream-notify-user/rooms-changed"
             (lambda (_event args)
               (let ((action (aref args 0)) (room (aref args 1)))
                 (if (equal action "removed")
                     (remhash (alist-get '_id room) rockmacs-store-rooms)
                   (rockmacs-store-put-room room))
                 (run-hooks 'rockmacs-store-rooms-changed-hook)))
             h)
    (puthash "stream-notify-user/notification"
             (lambda (_event args)
               (run-hook-with-args 'rockmacs-ddp-notification-hook (aref args 0)))
             h)
    (puthash "stream-notify-logged/user-status"
             (lambda (_event args)
               ;; args: [[uid, username, status, statusText]]
               (seq-do (lambda (entry)
                         (rockmacs-store-set-presence
                          (aref entry 1)
                          (rockmacs-ddp--status-symbol (aref entry 2))))
                       args))
             h)
    (let ((typing
           (lambda (event args)
             (let* ((rid (car (split-string event "/")))
                    (user (aref args 0))
                    (state (and (> (length args) 1) (aref args 1)))
                    ;; >= 4.x: ["user-typing"] / []; older: t / nil
                    (typing-p (if (vectorp state)
                                  (seq-contains-p state "user-typing")
                                state)))
               (run-hook-with-args 'rockmacs-ddp-typing-hook rid user typing-p)))))
      (puthash "stream-notify-room/user-activity" typing h)
      (puthash "stream-notify-room/typing" typing h))))

(defun rockmacs-ddp-watch-room (rid)
  "Subscribe to typing events of RID.  Return the subscription id."
  (when-let* ((acct rockmacs--account)
              (ddp (rockmacs-account-ddp acct)))
    (rockmacs-ddp-subscribe ddp "stream-notify-room" (concat rid "/user-activity"))))

(defun rockmacs-ddp-unwatch-room (sub-id)
  "Drop the typing subscription SUB-ID."
  (when-let* ((acct rockmacs--account)
              (ddp (rockmacs-account-ddp acct)))
    (rockmacs-ddp-unsubscribe ddp sub-id)))

(defun rockmacs-ddp-notify-typing (rid typing-p)
  "Tell the server we are (not) typing in RID."
  (when-let* ((acct rockmacs--account)
              (ddp (rockmacs-account-ddp acct)))
    (rockmacs-ddp-call ddp "stream-notify-room"
                       (vector (concat rid "/user-activity")
                               (rockmacs-my-username)
                               (if typing-p ["user-typing"] [])
                               '((tmid . :null))))))

(provide 'rockmacs-ddp)
;;; rockmacs-ddp.el ends here
