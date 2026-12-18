;;; rockmacs-http.el --- Async REST client  -*- lexical-binding: t; -*-

;;; Commentary:

;; Thin asynchronous wrapper around `url-retrieve'.  Request and
;; response bodies are converted with the native (C) JSON functions
;; `json-serialize' and `json-parse-string'.  JSON objects become
;; alists with symbol keys, arrays become vectors, null/false become
;; nil.

;;; Code:

(require 'url)
(require 'url-http)
(require 'rockmacs)

(defvar url-http-end-of-headers)
(defvar url-http-response-status)

(defcustom rockmacs-http-debug nil
  "When non-nil, log REST requests to *Messages*."
  :type 'boolean
  :group 'rockmacs)

(defun rockmacs-http--bytes (string)
  "Return STRING as a unibyte string, UTF-8 encoded if it is multibyte.
url.el joins the request line, headers and body into one string and
refuses it if that comes out multibyte.  One multibyte part is
enough, even a pure ASCII one: strings from `json-parse-string' (the
session token) or from mailcap (MIME types) are multibyte, and
joined with UTF-8 bytes of a body they turn it multibyte."
  ;; no NOCOPY: with it, a pure ASCII string comes back still multibyte
  (if (multibyte-string-p string) (encode-coding-string string 'utf-8) string))

(defun rockmacs-http--header-bytes (headers)
  "Return the alist HEADERS with unibyte names and values."
  (mapcar (lambda (h) (cons (rockmacs-http--bytes (car h)) (rockmacs-http--bytes (cdr h))))
          headers))

(defun rockmacs-json-parse (string)
  "Parse JSON STRING with the native parser."
  (json-parse-string string :object-type 'alist :array-type 'array
                     :null-object nil :false-object nil))

(defun rockmacs-json-encode (object)
  "Serialize OBJECT to a UTF-8 encoded unibyte JSON string."
  (rockmacs-http--bytes (json-serialize object :null-object :null
                                        :false-object :false)))

(defvar-local rockmacs-http--own-request nil
  "Non-nil in `url-retrieve' buffers of rockmacs requests.")

(defun rockmacs-http--no-basic-auth (orig proxy)
  "Around advice for `url-http-handle-authentication'.
On a 401, url.el would look up auth-source / prompt for HTTP Basic
credentials and retry.  Rocket.Chat uses token headers, so for
rockmacs requests just let the 401 through to our handler.
ORIG is the advised function, PROXY its argument."
  (if rockmacs-http--own-request t (funcall orig proxy)))

(advice-add 'url-http-handle-authentication :around #'rockmacs-http--no-basic-auth)

(defun rockmacs-http--query (params)
  "Build a query string from PARAMS, an alist of (KEY . VALUE)."
  (url-build-query-string
   (cl-loop for (k . v) in params
            when v collect (list (if (symbolp k) (symbol-name k) k)
                                 (if (numberp v) (number-to-string v) v)))))

(defun rockmacs-http--retrieve (url callback &rest args)
  "Like `url-retrieve' for URL with CALLBACK and ARGS, marked as ours."
  (let ((buf (apply #'url-retrieve url callback args)))
    (when (buffer-live-p buf)
      (with-current-buffer buf (setq rockmacs-http--own-request t)))
    buf))

(defun rockmacs-http-headers (&optional auth)
  "Return the auth header alist; AUTH nil means none."
  (when auth
    (let ((acct (rockmacs--account)))
      `(("X-Auth-Token" . ,(rockmacs-account-token acct))
        ("X-User-Id" . ,(rockmacs-account-uid acct))))))

(defun rockmacs-http--default-errback (endpoint err &optional url)
  "Report ERR for ENDPOINT (requested as URL)."
  (message "Rockmacs: %s failed: %s%s" endpoint err
           (if url (format " [%s]" url) "")))

(cl-defun rockmacs-http-request (method endpoint
                                        &key params body raw-body content-type
                                        (auth t) callback errback (retries 2))
  "Send an async REST request to /api/v1/ENDPOINT.
An ENDPOINT starting with \"/\" is taken as a path from the server root.
METHOD is an HTTP verb string.  PARAMS is an alist for the query
string.  BODY is a Lisp object serialized to JSON; RAW-BODY a
unibyte string sent as is with CONTENT-TYPE.  AUTH non-nil adds
the session headers.  CALLBACK is called with the parsed response,
ERRBACK with an error string.  Rate-limited (429) requests are
retried up to RETRIES times."
  (let* ((acct (rockmacs--account))
         (url (concat (rockmacs-account-url acct)
                      (if (string-prefix-p "/" endpoint) endpoint
                        (concat "/api/v1/" endpoint))
                      (when params (concat "?" (rockmacs-http--query params)))))
         (url-request-method method)
         (url-request-extra-headers
          (rockmacs-http--header-bytes
           (append (rockmacs-http-headers auth)
                   (cond (raw-body `(("Content-Type" . ,content-type)))
                         (body '(("Content-Type" . "application/json")))))))
         (url-request-data (if raw-body (rockmacs-http--bytes raw-body)
                             (and body (rockmacs-json-encode body))))
         (errback (or errback (apply-partially #'rockmacs-http--default-errback
                                               endpoint))))
    (when rockmacs-http-debug (message "Rockmacs: %s %s" method url))
    (rockmacs-http--retrieve
     url
     (lambda (status)
       (let ((buf (current-buffer)))
         (unwind-protect
             (rockmacs-http--handle status method endpoint url
                                    (list :params params :body body
                                          :raw-body raw-body
                                          :content-type content-type
                                          :auth auth :callback callback
                                          :errback errback
                                          :retries (1- retries)))
           (kill-buffer buf))))
     nil t t)))

(defun rockmacs-http--handle (status method endpoint url args)
  "Handle a finished request for METHOD ENDPOINT.
STATUS is the `url-retrieve' status plist, ARGS the request
keyword arguments for a possible retry."
  (let* ((code (bound-and-true-p url-http-response-status))
         (callback (plist-get args :callback))
         (errback (plist-get args :errback))
         (json (when (and (boundp 'url-http-end-of-headers)
                          url-http-end-of-headers)
                 (ignore-errors
                   (rockmacs-json-parse
                    (decode-coding-string
                     (buffer-substring-no-properties
                      (1+ url-http-end-of-headers) (point-max))
                     'utf-8))))))
    (cond
     ((and (eql code 429) (> (plist-get args :retries) 0))
      (let* ((reset (rockmacs-http--header "x-ratelimit-reset"))
             (delay (if reset
                        (max 1 (- (/ (string-to-number reset) 1000.0)
                                  (float-time)))
                      2)))
        (run-at-time delay nil
                     (lambda () (apply #'rockmacs-http-request
                                       method endpoint args)))))
     ((and (null (plist-get status :error))
           code (< code 300)
           (not (eq (alist-get 'success json 'none) nil)))
      (when callback (funcall callback json)))
     (t
      (funcall errback
               (or (alist-get 'error json)
                   (alist-get 'message json)
                   (format "HTTP %s %S" code (plist-get status :error)))
               url)))))

(defun rockmacs-http--header (name)
  "Return the value of response header NAME in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward (concat "^" (regexp-quote name) ": *\\(.*\\)\r?$")
                             (bound-and-true-p url-http-end-of-headers) t)
      (string-trim (match-string 1)))))

(defun rockmacs-http-multipart (fields file-field file-name file-bytes mime)
  "Build a multipart/form-data body.
FIELDS is an alist of extra text fields.  FILE-FIELD names the file
part, FILE-NAME its name, FILE-BYTES the unibyte content, MIME its
type.  Returns (BODY . CONTENT-TYPE), BODY a unibyte string."
  (let* ((boundary (rockmacs-http--bytes (concat "rockmacs" (rockmacs-random-id 24))))
         (enc #'rockmacs-http--bytes)
         (body
          (concat
           (mapconcat
            (lambda (f)
              (concat "--" boundary "\r\n"
                      "Content-Disposition: form-data; name=\""
                      (funcall enc (format "%s" (car f))) "\"\r\n\r\n"
                      (funcall enc (cdr f)) "\r\n"))
            fields "")
           "--" boundary "\r\n"
           "Content-Disposition: form-data; name=\"" (funcall enc file-field)
           "\"; filename=\"" (funcall enc file-name) "\"\r\n"
           ;; MIME types from mailcap are multibyte strings
           "Content-Type: " (funcall enc mime) "\r\n\r\n"
           file-bytes "\r\n"
           "--" boundary "--\r\n")))
    (cons body (concat "multipart/form-data; boundary=" boundary))))

(defun rockmacs-http-own-url-p (url)
  "Non-nil if URL points at the connected server."
  (string-prefix-p (concat (rockmacs-account-url (rockmacs--account)) "/") url))

(defun rockmacs-http-fetch-binary (path callback &optional errback)
  "Fetch PATH (server-relative or absolute) and call CALLBACK with the bytes.
Session credentials (headers and the rc_uid/rc_token cookies that
/file-upload checks) are sent only to the connected server.  ERRBACK
is called with no arguments on failure."
  (let* ((acct (rockmacs--account))
         (url (if (string-match-p "\\`https?://" path) path
                (concat (rockmacs-account-url acct) path)))
         (url-request-method "GET")
         (url-request-data nil)
         (url-request-extra-headers
          (when (rockmacs-http-own-url-p url)
            (rockmacs-http--header-bytes
             `(,@(rockmacs-http-headers t)
               ("Cookie" . ,(format "rc_uid=%s; rc_token=%s"
                                    (rockmacs-account-uid acct)
                                    (rockmacs-account-token acct))))))))
    (rockmacs-http--retrieve
     url
     (lambda (status)
       (let ((buf (current-buffer))
             (code (bound-and-true-p url-http-response-status)))
         (unwind-protect
             (if (or (plist-get status :error) (not code) (>= code 300)
                     (not url-http-end-of-headers))
                 (if errback (funcall errback)
                   (message "Rockmacs: fetch %s failed (HTTP %s)" path code))
               (funcall callback
                        (buffer-substring-no-properties
                         (1+ url-http-end-of-headers) (point-max))))
           (kill-buffer buf))))
     nil t t)))

(provide 'rockmacs-http)
;;; rockmacs-http.el ends here
