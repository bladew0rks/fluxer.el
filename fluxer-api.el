;;; fluxer-api.el --- -*- lexical-binding: t; -*-

(require 'url)
(require 'url-http)
(require 'fluxer-core)
(require 'fluxer-account)

(defconst fluxer--user-agent "fluxer.el (Emacs)")

(defun fluxer--endpoint (name)
  (or (alist-get name fluxer--endpoints)
      (error "Fluxer is not connected")))

(defun fluxer--api-url (path)
  (concat (fluxer--endpoint 'api_public) "/v1" path))

(defun fluxer--media-url (path &rest arguments)
  (let ((base (alist-get 'media fluxer--endpoints)))
    (when base
      (concat base (apply #'format path arguments)))))

(defun fluxer--response-status ()
  (and (boundp 'url-http-response-status)
       url-http-response-status))

(defun fluxer--response-json ()
  (goto-char (point-min))
  (when (re-search-forward "\n\n" nil t)
    (let* ((bytes (buffer-substring-no-properties (point) (point-max)))
           (text (decode-coding-string bytes 'utf-8)))
      (unless (string-blank-p text)
        (ignore-errors (fluxer--parse-json text))))))

(defun fluxer--discover ()
  (unless fluxer--endpoints
    (let* ((url (concat fluxer-instance "/.well-known/fluxer"))
           (buffer (url-retrieve-synchronously url t t 15)))
      (unless buffer
        (error "Could not reach %s" fluxer-instance))
      (with-current-buffer buffer
        (setq fluxer--endpoints (fluxer--get (fluxer--response-json) 'endpoints))
        (kill-buffer)))))

(defun fluxer--headers ()
  (list (cons "Authorization" (encode-coding-string (fluxer--token) 'utf-8))
        (cons "Content-Type" "application/json")
        (cons "User-Agent" fluxer--user-agent)))

(defun fluxer--request (method path &optional body callback)
  (let ((url-request-method method)
        (url-request-extra-headers (fluxer--headers))
        (url-request-data (and body (json-serialize body))))
    (url-retrieve (fluxer--api-url path)
                  #'fluxer--on-response
                  (list method path body callback)
                  t
                  t)))

(defun fluxer--on-response (status method path body callback)
  (let ((failure (plist-get status :error))
        (code (fluxer--response-status))
        (data (fluxer--response-json)))
    (kill-buffer)
    (cond
     ((eql code 429)
      (fluxer--retry-later data method path body callback))
     ((or failure (and code (>= code 400)))
      (message "Fluxer: %s %s failed: %s"
               method path (or (fluxer--get data 'message) code failure))
      (when callback
        (funcall callback nil)))
     (callback
      (funcall callback data)))))

(defun fluxer--retry-later (data method path body callback)
  (let ((seconds (or (fluxer--get data 'retry_after) 2)))
    (message "Fluxer: the server asked to slow down, retrying in %ss" seconds)
    (run-at-time seconds nil #'fluxer--request method path body callback)))

(defun fluxer--ack (channel-id message-id)
  (fluxer--mark-read channel-id message-id)
  (fluxer--request "POST"
                   (format "/channels/%s/messages/%s/ack" channel-id message-id)
                   '((manual . :false))))

(defun fluxer--upload (channel-id payload files)
  (let ((process (make-process
                  :name "fluxer-upload"
                  :buffer (generate-new-buffer " *fluxer-upload*")
                  :noquery t
                  :command (fluxer--upload-command channel-id payload files)
                  :sentinel (apply-partially #'fluxer--upload-done (length files)))))
    (process-send-string process (concat "Authorization: " (fluxer--token) "\n"))
    (process-send-eof process)
    (message "Fluxer: uploading %d file(s)..." (length files))))

(defun fluxer--upload-command (channel-id payload files)
  (let ((json (decode-coding-string (json-serialize payload) 'utf-8))
        (url (fluxer--api-url (format "/channels/%s/messages" channel-id)))
        (file-arguments (seq-map-indexed #'fluxer--upload-file-argument files)))
    (append (list "curl" "-sS" "-X" "POST"
                  "-H" "@-"
                  "-A" fluxer--user-agent
                  "-o" "/dev/null"
                  "-w" "%{http_code}"
                  "--form-string" (concat "payload_json=" json))
            (apply #'append file-arguments)
            (list url))))

(defun fluxer--upload-file-argument (file index)
  (list "-F" (format "files[%d]=@%s" index (expand-file-name file))))

(defun fluxer--upload-done (count process _event)
  (unless (process-live-p process)
    (let* ((buffer (process-buffer process))
           (code (with-current-buffer buffer
                   (string-trim (buffer-string)))))
      (kill-buffer buffer)
      (if (string-prefix-p "2" code)
          (message "Fluxer: sent with %d attachment(s)" count)
        (message "Fluxer: upload failed (HTTP %s)" code)))))

(provide 'fluxer-api)
