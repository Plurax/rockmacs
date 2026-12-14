;;; rockmacs-test.el --- Tests for rockmacs  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'rockmacs)
(require 'rockmacs-http)
(require 'rockmacs-store)
(require 'rockmacs-render)
(require 'rockmacs-ddp)
(require 'rockmacs-room)
(require 'rockmacs-image)
(require 'rockmacs-avatar)
(require 'rockmacs-tree)
(require 'rockmacs-emoji)

(defmacro rockmacs-test-with-account (&rest body)
  "Run BODY with a fake account and a clean store."
  (declare (indent 0))
  `(let ((rockmacs--account (rockmacs-account--create
                             :url "https://chat.example.com" :host "chat.example.com"
                             :uid "U1" :token "T" :version "7.4.1"
                             :me '((username . "me") (name . "Me"))))
         (rockmacs-cache-file nil)
         (rockmacs-store-rooms-changed-hook nil))
     (rockmacs-store-reset)
     ,@body))

(defun rockmacs-test-msg (id ts user text &rest extra)
  "Build a message alist."
  `((_id . ,id) (rid . "R1") (ts . ((\$date . ,(* 1000 ts))))
    (u . ((username . ,user))) (msg . ,text) ,@extra))

(ert-deftest rockmacs-test-ts ()
  (should (= (rockmacs-ts "1970-01-01T00:00:01.000Z") 1.0))
  (should (= (rockmacs-ts '(($date . 2500))) 2.5))
  (should (null (rockmacs-ts nil))))

(ert-deftest rockmacs-test-json-roundtrip ()
  (let ((obj (rockmacs-json-parse "{\"a\":[1,{\"b\":null,\"c\":false}],\"d\":\"ü\"}")))
    (should (equal (alist-get 'd obj) "ü"))
    (should (vectorp (alist-get 'a obj)))
    (should (null (alist-get 'c (aref (alist-get 'a obj) 1))))
    (should (equal (decode-coding-string
                    (rockmacs-json-encode '((x . "ü") (y . :false))) 'utf-8)
                   "{\"x\":\"ü\",\"y\":false}"))))

(ert-deftest rockmacs-test-version ()
  (rockmacs-test-with-account
    (should (rockmacs-version>= "7.0.0"))
    (should-not (rockmacs-version>= "8.9.0"))
    (setf (rockmacs-account-version rockmacs--account) "8.10.0-rc.1")
    (should (rockmacs-version>= "8.9.0"))))

(ert-deftest rockmacs-test-store-order-and-edit ()
  (rockmacs-test-with-account
    (let (events)
      (let ((rockmacs-store-message-hook
             (list (lambda (_rid m kind) (push (cons (alist-get '_id m) kind) events)))))
        (rockmacs-store-add-message (rockmacs-test-msg "b" 20 "x" "second"))
        (rockmacs-store-add-message (rockmacs-test-msg "a" 10 "x" "first"))
        (rockmacs-store-add-message (rockmacs-test-msg "c" 30 "x" "third"))
        (rockmacs-store-add-message (rockmacs-test-msg "b" 20 "x" "edited"))
        (rockmacs-store-delete-message "R1" "c"))
      (should (equal (mapcar (lambda (m) (alist-get '_id m)) (rockmacs-store-messages "R1"))
                     '("a" "b")))
      (should (equal (alist-get 'msg (rockmacs-store-message "R1" "b")) "edited"))
      (should (equal (reverse events)
                     '(("b" . new) ("a" . new) ("c" . new) ("b" . edit) ("c" . delete)))))))

(ert-deftest rockmacs-test-room-categories ()
  (rockmacs-test-with-account
    (rockmacs-store-put-subscription '((rid . "c1") (name . "general") (t . "c") (open . t)))
    (rockmacs-store-put-subscription '((rid . "d1") (name . "bob") (t . "d") (open . t) (unread . 3)))
    (rockmacs-store-put-subscription '((rid . "p1") (name . "secret") (t . "p") (open . t) (f . t)))
    (rockmacs-store-put-subscription '((rid . "x1") (name . "hidden") (t . "c") (open)))
    (should (equal (rockmacs-store-room-ids 'channels) '("c1")))
    (should (equal (rockmacs-store-room-ids 'favorites) '("p1")))
    (should (equal (rockmacs-store-room-ids 'directs) '("d1")))
    (should (equal (rockmacs-store-unread "d1") '(3 . 0)))))

(ert-deftest rockmacs-test-markup ()
  (rockmacs-test-with-account
    (let ((s (rockmacs-render-markup "hi *bold* and `code` @me see https://x.org/a.")))
      (should (string-match-p "\\`hi bold and code @me see https://x.org/a\\.\\'" s))
      (should (eq (get-text-property (string-search "bold" s) 'face s) 'bold))
      (should (get-text-property (string-search "code" s) 'rockmacs-code s))
      (should (equal (get-text-property (string-search "https" s) 'rockmacs-url s)
                     "https://x.org/a"))
      (should (memq 'rockmacs-mention
                    (ensure-list (get-text-property (string-search "@me" s) 'face s)))))
    (let ((s (rockmacs-render-markup "```elisp\n(setq x 1)\n```")))
      (should (equal (string-trim s) "(setq x 1)")))
    (should (equal (rockmacs-render-markup ":+1:") "👍"))))

(ert-deftest rockmacs-test-render-grouping ()
  (rockmacs-test-with-account
    (let* ((a (rockmacs-test-msg "a" 1000 "alice" "one"))
           (b (rockmacs-test-msg "b" 1010 "alice" "two"))
           (c (rockmacs-test-msg "c" 2000 "alice" "three")))
      (should (string-match-p "alice" (rockmacs-render-message a nil)))
      (should-not (string-match-p "alice" (rockmacs-render-message b a)))
      (should (string-match-p "alice" (rockmacs-render-message c b))))))

(ert-deftest rockmacs-test-ddp-dispatch ()
  (rockmacs-test-with-account
    (let* ((ddp (rockmacs-ddp--create))
           (sent nil)
           (rockmacs-store-message-hook nil))
      (cl-letf (((symbol-function 'rockmacs-ddp--send)
                 (lambda (_ddp obj) (push obj sent))))
        (rockmacs-ddp--register-default-handlers ddp rockmacs--account)
        (rockmacs-ddp--dispatch ddp rockmacs--account '((msg . "ping")))
        (should (equal (car sent) '((msg . "pong"))))
        (rockmacs-ddp--dispatch
         ddp rockmacs--account
         (rockmacs-json-parse
          "{\"msg\":\"changed\",\"collection\":\"stream-room-messages\",\"fields\":{\"eventName\":\"R1\",\"args\":[{\"_id\":\"m1\",\"rid\":\"R1\",\"msg\":\"hey\",\"ts\":{\"$date\":1000},\"u\":{\"username\":\"bob\"}}]}}"))
        (should (equal (alist-get 'msg (rockmacs-store-message "R1" "m1")) "hey"))
        (rockmacs-ddp--dispatch
         ddp rockmacs--account
         (rockmacs-json-parse
          "{\"msg\":\"changed\",\"collection\":\"stream-notify-user\",\"fields\":{\"eventName\":\"U1/subscriptions-changed\",\"args\":[\"updated\",{\"rid\":\"R1\",\"name\":\"general\",\"t\":\"c\",\"unread\":2}]}}"))
        (should (equal (rockmacs-store-unread "R1") '(2 . 0)))
        (rockmacs-ddp--dispatch
         ddp rockmacs--account
         (rockmacs-json-parse
          "{\"msg\":\"changed\",\"collection\":\"stream-notify-logged\",\"fields\":{\"eventName\":\"user-status\",\"args\":[[\"U2\",\"bob\",2,\"\"]]}}"))
        (should (eq (gethash "bob" rockmacs-store-presence) 'away))))))

(ert-deftest rockmacs-test-room-buffer ()
  (rockmacs-test-with-account
    (rockmacs-store-put-subscription '((rid . "R1") (name . "general") (t . "c") (open . t)))
    (rockmacs-store-add-message (rockmacs-test-msg "a" 1000 "alice" "hello") t)
    (cl-letf (((symbol-function 'rockmacs-ddp-watch-room) #'ignore)
              ((symbol-function 'rockmacs-http-request) #'ignore))
      (let ((buf (rockmacs-open-room "R1" nil '(display-buffer-same-window))))
        (unwind-protect
            (with-current-buffer buf
              (should (string-match-p "hello" (buffer-string)))
              ;; live message appended before the prompt
              (rockmacs-store-add-message (rockmacs-test-msg "b" 1010 "alice" "world"))
              (should (< (string-search "world" (buffer-string))
                         (1- rockmacs-room--input-start)))
              ;; edit re-renders in place
              (rockmacs-store-add-message (rockmacs-test-msg "b" 1010 "alice" "WORLD"))
              (should (string-match-p "WORLD" (buffer-string)))
              (should-not (string-search "world" (buffer-string)))
              ;; input area is editable, log is not
              (goto-char (point-max))
              (insert "typed")
              (should (equal (rockmacs-room--input) "typed"))
              (goto-char (point-min))
              (should-error (insert "x") :type 'text-read-only))
          (kill-buffer buf))))))

;;;; Room order

(ert-deftest rockmacs-test-room-order-activity ()
  (rockmacs-test-with-account
    (let ((rockmacs-room-sort 'activity))
      (dolist (r '("a1" "b1" "c1"))
        (rockmacs-store-put-subscription `((rid . ,r) (name . ,r) (t . "c") (open . t))))
      ;; REST (ISO string) and DDP ($date) timestamps both count
      (rockmacs-store-put-room '((_id . "a1") (lm . "2026-01-01T00:00:00.000Z")))
      (rockmacs-store-put-room '((_id . "b1") (lm . (($date . 1767312000000))))) ; 2026-01-02
      (should (equal (rockmacs-store-room-ids 'channels) '("b1" "a1" "c1")))
      ;; a live message moves its room to the top and notifies the sidebar
      (let* ((changed 0)
             (rockmacs-store-rooms-changed-hook (list (lambda () (cl-incf changed)))))
        (rockmacs-store-add-message
         `((_id . "m") (rid . "c1") (ts . (($date . 1767398400000))) ; 2026-01-03
           (u . ((username . "x"))) (msg . "hi")))
        (should (= changed 1))
        (should (equal (rockmacs-store-room-ids 'channels) '("c1" "b1" "a1")))
        ;; an older message (history) does not reorder or notify
        (rockmacs-store-add-message
         `((_id . "old") (rid . "a1") (ts . (($date . 1000)))
           (u . ((username . "x"))) (msg . "old")))
        (should (= changed 1))
        (should (equal (rockmacs-store-room-ids 'channels) '("c1" "b1" "a1")))))
    (let ((rockmacs-room-sort 'name))
      (should (equal (rockmacs-store-room-ids 'channels) '("a1" "b1" "c1"))))))

;;;; Images

(defmacro rockmacs-test-with-images (fetches &rest body)
  "Run BODY with images enabled; FETCHES collects requested URLs.
Downloads are captured, not performed: each element of FETCHES is
\(URL CALLBACK ERRBACK)."
  (declare (indent 1))
  `(let ((rockmacs-image--cache (make-hash-table :test #'equal))
         (rockmacs-image--cache-order nil)
         (rockmacs-image--queue nil)
         (rockmacs-image--active 0)
         (rockmacs-image--pending (make-hash-table :test #'equal))
         (rockmacs-image-after-display-functions nil))
     (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
               ((symbol-function 'create-image)
                (lambda (data &rest _) (list 'image :type 'png :data data)))
               ((symbol-function 'image-size) (lambda (&rest _) '(10 . 10)))
               ((symbol-function 'rockmacs-http-fetch-binary)
                (lambda (url cb &optional eb) (push (list url cb eb) ,fetches))))
       ,@body)))

(defun rockmacs-test-image-msg (id url)
  "A message with an uploaded image at URL."
  (rockmacs-test-msg id 1000 "alice" ""
                     `(attachments . [((title . "cat.png") (image_url . ,url)
                                       (image_dimensions . ((width . 800) (height . 600))))])))

(ert-deftest rockmacs-test-image-fit ()
  (let ((rockmacs-image-max-width 400) (rockmacs-image-max-height 300))
    (should (equal (rockmacs-image--fit 800 600) '(400 . 300)))
    (should (equal (rockmacs-image--fit 100 50) '(100 . 50)))
    (should (equal (rockmacs-image--fit 1000 100) '(400 . 40)))
    (should-not (rockmacs-image--fit nil 10))))

(ert-deftest rockmacs-test-image-placeholder ()
  (rockmacs-test-with-account
    (let (fetches)
      (rockmacs-test-with-images fetches
        (let* ((s (rockmacs-render-message (rockmacs-test-image-msg "m" "/file-upload/x/cat.png")))
               (pos (string-search "[image: cat.png]" s)))
          (should pos)
          (should (equal (get-text-property pos 'rockmacs-image-url s)
                         "https://chat.example.com/file-upload/x/cat.png"))
          ;; not cached yet: no display, nothing fetched by rendering alone
          (should-not (get-text-property pos 'display s))
          (should-not fetches))
        ;; a cached image is shown directly
        (puthash "https://chat.example.com/file-upload/x/cat.png" '(image :type png)
                 rockmacs-image--cache)
        (let ((s (rockmacs-render-message (rockmacs-test-image-msg "m" "/file-upload/x/cat.png"))))
          (should (equal (get-text-property (string-search "[image" s) 'display s)
                         '(image :type png))))))))

(ert-deftest rockmacs-test-image-room-loading ()
  (rockmacs-test-with-account
    (rockmacs-store-put-subscription '((rid . "R1") (name . "general") (t . "c") (open . t)))
    (rockmacs-store-add-message (rockmacs-test-image-msg "a" "/file-upload/a.png") t)
    (rockmacs-store-add-message
     (rockmacs-test-msg "b" 1010 "bob" "same again"
                        '(attachments . [((title . "a") (image_url . "/file-upload/a.png"))]))
     t)
    (let (fetches)
      (rockmacs-test-with-images fetches
        (cl-letf (((symbol-function 'rockmacs-ddp-watch-room) #'ignore)
                  ((symbol-function 'rockmacs-http-request) #'ignore))
          (let ((buf (rockmacs-open-room "R1" nil '(display-buffer-same-window))))
            (unwind-protect
                (with-current-buffer buf
                  ;; two placeholders, one download
                  (should (= (length fetches) 1))
                  (should (equal (car (car fetches)) "https://chat.example.com/file-upload/a.png"))
                  (let ((text (buffer-string)))
                    (funcall (nth 1 (car fetches)) "PNGDATA")
                    ;; text unchanged, both placeholders display the image
                    (should (equal (buffer-string) text)))
                  (let ((n 0) (pos (point-min)))
                    (while (setq pos (text-property-not-all pos (point-max) 'rockmacs-image-url nil))
                      (should (equal (plist-get (cdr (get-text-property pos 'display)) :data)
                                     "PNGDATA"))
                      (cl-incf n)
                      (setq pos (next-single-property-change pos 'rockmacs-image-url nil (point-max))))
                    (should (= n 2)))
                  (should (= rockmacs-image--active 0))
                  ;; redraw uses the cache, no new download
                  (rockmacs-room--redraw)
                  (should (= (length fetches) 1)))
              (kill-buffer buf))))))))

(ert-deftest rockmacs-test-image-parallel-limit-and-failure ()
  (rockmacs-test-with-account
    (let (fetches)
      (rockmacs-test-with-images fetches
        (with-temp-buffer
          (dotimes (i 6)
            (insert (rockmacs-image-placeholder (format "/f/%d.png" i) "x") "\n"))
          (rockmacs-image-load-region (point-min) (point-max))
          (should (= (length fetches) rockmacs-image--parallel))
          (should (= (length rockmacs-image--queue) 2))
          ;; a failure frees a slot and leaves the label without display
          (let ((first (car (last fetches))))
            (funcall (nth 2 first))
            (should (eq (gethash (car first) rockmacs-image--cache) 'failed)))
          (should (= (length fetches) 5))
          (goto-char (point-min))
          (should-not (get-text-property (point) 'display)))))))

(ert-deftest rockmacs-test-image-auth-only-own-server ()
  (rockmacs-test-with-account
    (should (rockmacs-http-own-url-p "https://chat.example.com/file-upload/x"))
    (should-not (rockmacs-http-own-url-p "https://chat.example.com.evil.org/x"))
    (should-not (rockmacs-http-own-url-p "https://imgur.com/x.png"))))

;;;; Avatars

(defmacro rockmacs-test-with-avatars (fetches dir &rest body)
  "Run BODY logged in, with avatars on, downloads captured in FETCHES
and the disk cache in temporary directory DIR."
  (declare (indent 2))
  `(let ((,dir (make-temp-file "rockmacs-av" t)))
     (unwind-protect
         (let ((rockmacs-avatar-directory (file-name-as-directory ,dir))
               (rockmacs-avatar--cache (make-hash-table :test #'equal))
               (rockmacs-avatar-size 16))
           (rockmacs-test-with-images ,fetches
             ,@body))
       (delete-directory ,dir t))))

(ert-deftest rockmacs-test-avatar-paths ()
  (rockmacs-test-with-account
    (rockmacs-store-put-subscription '((rid . "c1") (name . "general") (t . "c") (open . t)))
    (rockmacs-store-put-room '((_id . "c1") (avatarETag . "e1")))
    (rockmacs-store-put-subscription '((rid . "d1") (name . "bob.smith") (t . "d") (open . t)))
    (rockmacs-store-put-subscription '((rid . "d2") (name . "bob, eve") (t . "d") (open . t)))
    (should (equal (rockmacs-avatar-path "c1") "/avatar/room/c1?etag=e1"))
    (should (equal (rockmacs-avatar-path "d1") "/avatar/bob.smith"))
    ;; group DM: room avatar
    (should (equal (rockmacs-avatar-path "d2") "/avatar/room/d2"))))

(ert-deftest rockmacs-test-avatar-not-before-login ()
  (rockmacs-test-with-account
    (setf (rockmacs-account-me rockmacs--account) nil)
    (rockmacs-store-put-subscription '((rid . "c1") (name . "general") (t . "c") (open . t)))
    (let (fetches)
      (rockmacs-test-with-avatars fetches dir
        (should-not (rockmacs-avatar "c1"))
        (should-not fetches)))))

(ert-deftest rockmacs-test-avatar-fetch-cache-refresh ()
  (rockmacs-test-with-account
    (rockmacs-store-put-subscription '((rid . "c1") (name . "general") (t . "c") (open . t)))
    (let (fetches (changed 0))
      (rockmacs-test-with-avatars fetches dir
        (let ((rockmacs-store-rooms-changed-hook (list (lambda () (cl-incf changed)))))
          ;; first call: nothing yet, one download, and only one
          (should-not (rockmacs-avatar "c1"))
          (should-not (rockmacs-avatar "c1"))
          (should (= (length fetches) 1))
          (should (equal (car (car fetches)) "https://chat.example.com/avatar/room/c1"))
          ;; arrival: cached, written to disk, sidebar notified
          (funcall (nth 1 (car fetches)) "<svg/>")
          (should (= changed 1))
          (should (equal (plist-get (cdr (rockmacs-avatar "c1")) :data) "<svg/>"))
          (should (= (length (directory-files dir nil "\\`[0-9a-f]\\{32\\}\\'")) 1))
          ;; same object every time (Emacs image cache reuse)
          (should (eq (rockmacs-avatar "c1") (rockmacs-avatar "c1")))
          ;; new session: fresh disk copy is used without downloading
          (clrhash rockmacs-avatar--cache)
          (setq fetches nil)
          (should (equal (plist-get (cdr (rockmacs-avatar "c1")) :data) "<svg/>"))
          (should-not fetches)
          ;; stale disk copy: shown immediately, refreshed in the background
          (clrhash rockmacs-avatar--cache)
          (let ((rockmacs-avatar-ttl -1))
            (should (rockmacs-avatar "c1"))
            (should (= (length fetches) 1))
            ;; failed refresh keeps the stale image
            (funcall (nth 2 (car fetches)))
            (should (rockmacs-avatar "c1"))))))))

(ert-deftest rockmacs-test-avatar-tree-icon ()
  (rockmacs-test-with-account
    (rockmacs-store-put-subscription '((rid . "c1") (name . "general") (t . "c") (open . t)))
    (rockmacs-store-put-subscription '((rid . "d1") (name . "bob") (t . "d") (open . t)))
    (puthash "bob" 'online rockmacs-store-presence)
    (let (fetches)
      (rockmacs-test-with-avatars fetches dir
        ;; not loaded yet: text glyphs
        (should (equal (substring-no-properties (rockmacs-tree--icon "c1")) "# "))
        (should (equal (substring-no-properties (rockmacs-tree--icon "d1")) "● "))
        (dolist (f fetches) (funcall (nth 1 f) "<svg/>"))
        ;; loaded: avatar image, DM keeps its presence dot in front
        (let ((icon (rockmacs-tree--icon "d1")))
          (should (equal (get-text-property 0 'face icon) 'rockmacs-presence-online))
          (should (eq (car (get-text-property 1 'display icon)) 'image)))
        (should (eq (car (get-text-property 0 'display (rockmacs-tree--icon "c1"))) 'image))))))

;;;; Emoji

(ert-deftest rockmacs-test-emoji-lookup ()
  (should (equal (rockmacs-emoji-lookup ":+1:") '("thumbsup" "👍" people)))
  (should (equal (car (rockmacs-emoji-lookup "facepalm")) "person_facepalming"))
  (should (equal (rockmacs-emoji-glyph "joy") "😂"))
  (should-not (rockmacs-emoji-lookup "no_such_emoji_xyz"))
  (let ((rockmacs-emoji-custom '(("partyparrot" ("pparrot") "gif"))))
    (should (equal (rockmacs-emoji-lookup ":pparrot:") '("partyparrot" nil custom)))
    ;; a custom alias never shadows a standard emoji
    (should (equal (rockmacs-emoji-glyph "parrot") "🦜"))))

(ert-deftest rockmacs-test-emoji-picker ()
  (let ((rockmacs-emoji-recent '("rocket"))
        (seen nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (let* ((md (funcall table "" nil 'metadata))
                        (affix (alist-get 'affixation-function (cdr md)))
                        (cands (all-completions "" table)))
                   (setq seen (list (seq-take cands 3)
                                    (funcall affix '("thumbsup" "+1" "tada"))))
                   "+1"))))
      ;; returns the primary name for an alternate
      (should (equal (rockmacs-emoji-read "React: " '("tada") '("tada")) "thumbsup"))
      ;; message reactions first, then recently used
      (should (equal (car seen) '("tada" "rocket" "grinning")))
      (should (equal (mapcar #'cadr (cadr seen)) '("👍 " "👍 " "🎉 ")))
      (should (string-match-p "= thumbsup" (nth 2 (nth 1 (cadr seen)))))
      (should (string-match-p "yours" (nth 2 (nth 2 (cadr seen))))))))

(ert-deftest rockmacs-test-emoji-react-request ()
  (rockmacs-test-with-account
    (let ((rockmacs-emoji-recent nil) sent)
      (cl-letf (((symbol-function 'rockmacs-http-request)
                 (lambda (m ep &rest args) (setq sent (list m ep (plist-get args :body))))))
        (rockmacs-room-react '((_id . "m1")) "thumbsup")
        (should (equal sent '("POST" "chat.react" ((messageId . "m1") (emoji . ":thumbsup:")))))
        (should (equal rockmacs-emoji-recent '("thumbsup")))
        (should (equal (rockmacs-room--reactions
                        '((reactions . ((:tada: . ((usernames . ["me" "bob"])))
                                        (:eyes: . ((usernames . ["bob"])))))))
                       '(("tada" "eyes") "tada")))))))

(ert-deftest rockmacs-test-emoji-capf ()
  (rockmacs-test-with-account
    (rockmacs-store-put-subscription '((rid . "R1") (name . "general") (t . "c") (open . t)))
    (rockmacs-store-add-message (rockmacs-test-msg "a" 1000 "alice" "at 12:30 :x") t)
    (cl-letf (((symbol-function 'rockmacs-ddp-watch-room) #'ignore)
              ((symbol-function 'rockmacs-http-request) #'ignore)
              ((symbol-function 'corfu-mode) #'ignore))
      (let ((buf (rockmacs-open-room "R1" nil '(display-buffer-same-window))))
        (unwind-protect
            (with-current-buffer buf
              (should (memq #'rockmacs-emoji-completion-at-point completion-at-point-functions))
              (goto-char (point-max))
              (insert "great :thu")
              (let ((res (rockmacs-emoji-completion-at-point)))
                (should res)
                (should (equal (buffer-substring (nth 0 res) (nth 1 res)) ":thu"))
                (should (member ":thumbsup:" (all-completions ":thu" (nth 2 res)))))
              ;; a unique prefix completes fully
              (insert "mbsu")
              (completion-at-point)
              (should (string-suffix-p ":thumbsup:" (rockmacs-room--input)))
              ;; no completion for times
              (insert " meet at 12:3")
              (should-not (rockmacs-emoji-completion-at-point))
              ;; nor in the message log
              (goto-char (point-min))
              (search-forward ":x")
              (should-not (rockmacs-emoji-completion-at-point)))
          (kill-buffer buf))))))

;;;; Message targeting

(ert-deftest rockmacs-test-room-target ()
  (rockmacs-test-with-account
    (rockmacs-store-put-subscription '((rid . "R1") (name . "bob") (t . "d") (open . t)))
    ;; 1:1 chat: only the other person has written, plus a system message
    (rockmacs-store-add-message (rockmacs-test-msg "a" 1000 "bob" "hi there") t)
    (rockmacs-store-add-message (rockmacs-test-msg "b" 1010 "bob" "you around?") t)
    (rockmacs-store-add-message (rockmacs-test-msg "j" 1020 "bob" "" '(t . "uj")) t)
    (cl-letf (((symbol-function 'rockmacs-ddp-watch-room) #'ignore)
              ((symbol-function 'rockmacs-http-request) #'ignore))
      (let ((buf (rockmacs-open-room "R1" nil '(display-buffer-same-window))))
        (unwind-protect
            (with-current-buffer buf
              ;; in the input area: react/thread target the latest real message
              (goto-char (point-max))
              (should (equal (alist-get '_id (rockmacs-room--target)) "b"))
              ;; edit has nothing of ours to fall back to
              (should-error (rockmacs-room--target t) :type 'user-error)
              ;; on a message: that message
              (goto-char (point-min))
              (search-forward "hi there")
              (should (equal (alist-get '_id (rockmacs-room--target)) "a"))
              ;; editing someone else's message is refused
              (should-error (rockmacs-room--target t) :type 'user-error)
              ;; after we write, edit falls back to our message
              (rockmacs-store-add-message (rockmacs-test-msg "c" 1030 "me" "yes") t)
              (goto-char (point-max))
              (should (equal (alist-get '_id (rockmacs-room--target t)) "c")))
          (kill-buffer buf))))))

;;;; Reconnect with open room buffers

(ert-deftest rockmacs-test-room-reload-after-reconnect ()
  (rockmacs-test-with-account
    (rockmacs-store-put-subscription '((rid . "R1") (name . "bob") (t . "d") (open . t)))
    (rockmacs-store-add-message (rockmacs-test-msg "a" 1000 "bob" "hi there") t)
    (let (requests)
      (cl-letf (((symbol-function 'rockmacs-ddp-watch-room) #'ignore)
                ((symbol-function 'rockmacs-http-request)
                 (lambda (m ep &rest args) (push (list m ep args) requests))))
        (let ((buf (rockmacs-open-room "R1" nil '(display-buffer-same-window))))
          (unwind-protect
              (with-current-buffer buf
                ;; reconnect: store is emptied, the buffer still shows the text
                (rockmacs-store-reset)
                (rockmacs-store-put-subscription
                 '((rid . "R1") (name . "bob") (t . "d") (open . t)))
                (setq requests nil)
                (goto-char (point-min))
                (search-forward "hi there")
                (should-error (rockmacs-room--target) :type 'user-error)
                ;; ... which triggered a history reload
                (should (assoc "GET" requests))
                (let ((args (nth 2 (car requests))))
                  ;; serve the reload: the message is back and targetable
                  (funcall (plist-get args :callback)
                           `((messages . [,(rockmacs-test-msg "a" 1000 "bob" "hi there")]))))
                (goto-char (point-min))
                (search-forward "hi there")
                (should (equal (alist-get '_id (rockmacs-room--target)) "a"))
                ;; a real connect empties the store, then the connected
                ;; hook reloads all open buffers
                (setq requests nil)
                (rockmacs-store-reset)
                ;; the hook runs after the room list has synced
                (rockmacs-store-put-subscription
                 '((rid . "R1") (name . "bob") (t . "d") (open . t)))
                (run-hooks 'rockmacs-connected-hook)
                (should (seq-find (lambda (r) (member (nth 1 r)
                                                      '("im.history")))
                                  requests)))
            (kill-buffer buf)))))))

;;; rockmacs-test.el ends here
