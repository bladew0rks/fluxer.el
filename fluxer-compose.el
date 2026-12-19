;;; fluxer-compose.el --- -*- lexical-binding: t; -*-

(require 'fluxer-core)
(require 'fluxer-api)
(require 'fluxer-buffer)

(defun fluxer--input-text ()
  (string-trim (buffer-substring-no-properties fluxer--input-start (point-max))))

(defun fluxer--clear-input ()
  (let ((inhibit-read-only t))
    (delete-region fluxer--input-start (point-max))))

(defun fluxer--attachment-list (files)
  (vconcat (seq-map-indexed (lambda (file index)
                              (list (cons 'id index)
                                    (cons 'filename (file-name-nondirectory file))))
                            files)))

(defun fluxer--message-payload (text)
  (let ((payload (list (cons 'content text)
                       (cons 'nonce (number-to-string (random most-positive-fixnum))))))
    (when fluxer--attachments
      (push (cons 'attachments (fluxer--attachment-list fluxer--attachments))
            payload))
    payload))

(defun fluxer--send-message (text)
  (let ((payload (fluxer--message-payload text)))
    (if fluxer--attachments
        (fluxer--upload fluxer--channel-id payload fluxer--attachments)
      (fluxer--request "POST"
                       (format "/channels/%s/messages" fluxer--channel-id)
                       payload))))

(defun fluxer-send ()
  "Send what you typed."
  (interactive)
  (let ((text (fluxer--input-text)))
    (when (and (string-empty-p text)
               (null fluxer--attachments))
      (user-error "Nothing to send"))
    (fluxer--clear-input)
    (fluxer--send-message text)
    (setq fluxer--attachments nil)
    (force-mode-line-update)))

(defun fluxer-ret ()
  "Send on the input line, open the link at point anywhere else."
  (interactive)
  (cond
   ((>= (point) fluxer--input-start)
    (fluxer-send))
   ((ignore-errors (goto-address-at-point) t)
    nil)
   (t
    (message "Fluxer: go to the input line to type"))))

(defun fluxer-cancel ()
  "Forget the attachments you were preparing."
  (interactive)
  (setq fluxer--attachments nil)
  (force-mode-line-update)
  (message "Cancelled"))

(defun fluxer-load-older ()
  "Load older messages at the top."
  (interactive)
  (if fluxer--oldest-id
      (fluxer--load-messages fluxer--channel-id fluxer--oldest-id)
    (message "Fluxer: nothing loaded yet")))

(defun fluxer--attach (file)
  (setq fluxer--attachments (append fluxer--attachments (list file)))
  (force-mode-line-update))

(defun fluxer-attach-file (file)
  "Send FILE with your next message."
  (interactive "fAttach file: ")
  (fluxer--attach (expand-file-name file))
  (message "Attached %s (C-c C-k removes it)" (file-name-nondirectory file)))

(defun fluxer--clipboard-has-image-p ()
  (let ((types (ignore-errors (process-lines "wl-paste" "--list-types"))))
    (member "image/png" types)))

(defun fluxer--save-clipboard-image (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'binary)
          (coding-system-for-write 'binary))
      (call-process "wl-paste" nil t nil "--type" "image/png")
      (write-region nil nil file nil 'silent))))

(defun fluxer-paste-image ()
  "Send the image on the clipboard with your next message."
  (interactive)
  (unless (fluxer--clipboard-has-image-p)
    (user-error "No image on the clipboard"))
  (let ((file (make-temp-file "fluxer-paste-" nil ".png")))
    (fluxer--save-clipboard-image file)
    (fluxer--attach file)
    (message "Pasted image attached (C-c C-k removes it)")))

(provide 'fluxer-compose)
