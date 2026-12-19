;;; fluxer-buffer.el --- -*- lexical-binding: t; -*-

(require 'fluxer-core)
(require 'fluxer-api)
(require 'fluxer-render)

(defvar-local fluxer--channel-id nil)
(defvar-local fluxer--messages-end nil)
(defvar-local fluxer--input-start nil)
(defvar-local fluxer--oldest-id nil)
(defvar-local fluxer--attachments nil)

(defvar fluxer-mode-map (make-sparse-keymap))

(define-derived-mode fluxer-mode fundamental-mode "Fluxer"
  "Chat in a Fluxer channel."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (display-line-numbers-mode -1)
  (visual-line-mode 1)
  (goto-address-mode 1)
  (setq header-line-format '(:eval (fluxer--header-line)))
  (add-hook 'meow-insert-enter-hook #'fluxer--jump-to-input nil t))

(defun fluxer--jump-to-input ()
  (when (and fluxer--input-start
             (< (point) fluxer--input-start))
    (goto-char (point-max))))

(defun fluxer--warning (text)
  (propertize (concat "   " text) 'face 'warning))

(defun fluxer--header-line ()
  (let* ((channel (gethash fluxer--channel-id fluxer--channels))
         (topic (fluxer--get channel 'topic))
         (files (mapconcat #'file-name-nondirectory fluxer--attachments ", ")))
    (concat " "
            (fluxer--channel-title fluxer--channel-id)
            (when topic
              (concat "  ·  " topic))
            (when fluxer--attachments
              (fluxer--warning (format "[attached: %s]" files))))))

(defun fluxer--insert-prompt ()
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert "\n")
    (let ((prompt-start (point)))
      (insert (propertize "› "
                          'face 'fluxer-prompt
                          'field 'prompt
                          'read-only t
                          'front-sticky t
                          'rear-nonsticky t))
      (setq fluxer--input-start (point-marker))
      (setq fluxer--messages-end (copy-marker prompt-start t)))))

(defun fluxer--open-channel-buffer (channel-id)
  (let ((buffer (get-buffer-create (format "*fluxer %s*" channel-id))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'fluxer-mode)
        (fluxer-mode)
        (setq fluxer--channel-id channel-id)
        (setq mode-line-buffer-identification
              (list (propertize (fluxer--channel-title channel-id) 'face 'bold)))
        (fluxer--insert-prompt)))
    buffer))

(defun fluxer--window-at-bottom-p (window)
  (>= (window-point window) fluxer--input-start))

(defun fluxer--scroll-to-bottom (window)
  (set-window-point window (point-max))
  (with-selected-window window
    (recenter -1)))

(defun fluxer--note-oldest (message)
  (let ((id (fluxer--get message 'id)))
    (when (or (null fluxer--oldest-id)
              (fluxer--older-p id fluxer--oldest-id))
      (setq fluxer--oldest-id id))))

(defun fluxer--add-messages (messages)
  (let ((inhibit-read-only t)
        (following (>= (point) fluxer--input-start))
        (windows (get-buffer-window-list nil nil t))
        (text (mapconcat #'fluxer--format-message-safely messages "")))
    (save-excursion
      (goto-char fluxer--messages-end)
      (insert text))
    (fluxer--note-oldest (car messages))
    (when following
      (goto-char (point-max)))
    (dolist (window (seq-filter #'fluxer--window-at-bottom-p windows))
      (fluxer--scroll-to-bottom window))))

(defun fluxer--add-older-messages (messages)
  (let ((inhibit-read-only t)
        (fluxer--previous-author nil)
        (fluxer--previous-time nil)
        (fluxer--previous-day nil))
    (save-excursion
      (goto-char (point-min))
      (insert (mapconcat #'fluxer--format-message-safely messages "")))
    (setq fluxer--oldest-id (fluxer--get (car messages) 'id))))

(defun fluxer--looking-at-channel-p (channel-id)
  (let ((buffer (fluxer--channel-buffer channel-id)))
    (and buffer
         (get-buffer-window buffer 'visible)
         (frame-focus-state))))

(defun fluxer--on-new-message (message)
  (let* ((channel-id (fluxer--get message 'channel_id))
         (buffer (fluxer--channel-buffer channel-id)))
    (when buffer
      (with-current-buffer buffer
        (fluxer--add-messages (list message))))
    (when (and (not (fluxer--me-p (fluxer--get message 'author)))
               (fluxer--looking-at-channel-p channel-id))
      (fluxer--ack channel-id (fluxer--get message 'id)))))

(defun fluxer--buffer-on-event (type data)
  (pcase type
    ("MESSAGE_CREATE"
     (fluxer--on-new-message data))))

(add-hook 'fluxer-event-functions #'fluxer--buffer-on-event)

(defun fluxer--oldest-first (messages)
  (sort (copy-sequence messages)
        (lambda (a b)
          (fluxer--older-p (fluxer--get a 'id) (fluxer--get b 'id)))))

(defun fluxer--load-messages (channel-id &optional before)
  (let ((path (format "/channels/%s/messages?limit=%d"
                      channel-id (min 100 fluxer-history-size))))
    (when before
      (setq path (concat path "&before=" before)))
    (fluxer--request "GET" path nil
                     (apply-partially #'fluxer--messages-loaded channel-id before))))

(defun fluxer--messages-loaded (channel-id before messages)
  (let ((buffer (fluxer--channel-buffer channel-id))
        (sorted (fluxer--oldest-first messages)))
    (when buffer
      (with-current-buffer buffer
        (cond
         ((and before (null messages))
          (message "Fluxer: no older messages"))
         ((null messages)
          nil)
         (before
          (fluxer--add-older-messages sorted))
         (t
          (fluxer--add-messages sorted)
          (goto-char (point-max))
          (fluxer--ack channel-id (fluxer--get (car (last sorted)) 'id))))))))

(defun fluxer--catch-up (channel-id)
  (let ((channel (gethash channel-id fluxer--channels)))
    (when (fluxer--unread-p channel)
      (fluxer--ack channel-id (fluxer--get channel 'last_message_id)))))

(defun fluxer--show-channel (channel-id)
  (let ((already-open (fluxer--channel-buffer channel-id)))
    (pop-to-buffer-same-window (fluxer--open-channel-buffer channel-id))
    (if already-open
        (fluxer--catch-up channel-id)
      (fluxer--load-messages channel-id))
    (goto-char (point-max))))

(provide 'fluxer-buffer)
