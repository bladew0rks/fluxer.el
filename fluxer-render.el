;;; fluxer-render.el --- -*- lexical-binding: t; -*-

(require 'rx)
(require 'parse-time)
(require 'fluxer-core)
(require 'fluxer-images)

(defvar-local fluxer--previous-author nil)
(defvar-local fluxer--previous-time nil)
(defvar-local fluxer--previous-day nil)

(defun fluxer--touches-code-p (start end)
  (text-property-not-all start end 'fluxer-code nil))

(defun fluxer--replace-all (regexp make-replacement)
  (goto-char (point-min))
  (while (re-search-forward regexp nil t)
    (unless (fluxer--touches-code-p (match-beginning 0) (match-end 0))
      (let* ((group-numbers (number-sequence 1 (regexp-opt-depth regexp)))
             (groups (mapcar #'match-string group-numbers))
             (replacement (save-match-data (apply make-replacement groups))))
        (replace-match replacement t t)))))

(defun fluxer--code (code)
  (propertize (string-trim-right code)
              'face 'fluxer-code
              'fluxer-code t))

(defun fluxer--user-mention (user-id)
  (let ((user (gethash user-id fluxer--users))
        (face (if (equal user-id (fluxer--get fluxer--me 'id))
                  'fluxer-mention-me
                'fluxer-mention)))
    (propertize (concat "@" (if user (fluxer--name user) user-id))
                'face face)))

(defun fluxer--channel-mention (channel-id)
  (let ((channel (gethash channel-id fluxer--channels)))
    (propertize (concat "#" (or (fluxer--get channel 'name) "channel"))
                'face 'fluxer-mention)))

(defun fluxer--custom-emoji (name emoji-id)
  (fluxer--image-string (fluxer--emoji-url emoji-id)
                        'emoji
                        (concat ":" name ":")))

(defun fluxer--everyone-mention (word)
  (propertize (concat "@" word) 'face 'fluxer-mention-me))

(defun fluxer--bold (text)
  (propertize text 'face 'bold))

(defun fluxer--italic (before text)
  (concat before (propertize text 'face 'italic)))

(defun fluxer--strike (text)
  (propertize text 'face '(:strike-through t)))

(defun fluxer--markup (text)
  (with-temp-buffer
    (insert text)
    (fluxer--replace-all (rx "```"
                             (? (* (any alnum "_+-")) "\n")
                             (group (*? anything))
                             "```")
                         #'fluxer--code)
    (fluxer--replace-all (rx "`" (group (+ (not (any "`\n")))) "`")
                         #'fluxer--code)
    (fluxer--replace-all (rx "<@" (? "!") (group (+ digit)) ">")
                         #'fluxer--user-mention)
    (fluxer--replace-all (rx "<#" (group (+ digit)) ">")
                         #'fluxer--channel-mention)
    (fluxer--replace-all (rx "<" (? "a") ":" (group (+ (any alnum "_"))) ":" (group (+ digit)) ">")
                         #'fluxer--custom-emoji)
    (fluxer--replace-all (rx "@" (group (or "everyone" "here")))
                         #'fluxer--everyone-mention)
    (fluxer--replace-all (rx "**" (group (+ (not (any "*\n")))) "**")
                         #'fluxer--bold)
    (fluxer--replace-all (rx (group (or bol (not (any "*")))) "*" (group (+ (not (any "*\n")))) "*")
                         #'fluxer--italic)
    (fluxer--replace-all (rx "~~" (group (+ (not (any "~\n")))) "~~")
                         #'fluxer--strike)
    (buffer-string)))

(defun fluxer--attachment (attachment)
  (let ((url (or (fluxer--get attachment 'proxy_url)
                 (fluxer--get attachment 'url)))
        (name (or (fluxer--get attachment 'filename) "file"))
        (type (or (fluxer--get attachment 'content_type) "")))
    (if (and url
             (string-prefix-p "image/" type)
             (fluxer--images-p))
        (propertize (fluxer--image-string url 'image (format "[image: %s]" name))
                    'help-echo url)
      (concat (propertize (format "[%s] " name) 'face 'fluxer-meta)
              (or url "")))))

(defun fluxer--message-body (message)
  (mapc #'fluxer--remember-user (fluxer--get message 'mentions))
  (let ((text (fluxer--markup (or (fluxer--get message 'content) "")))
        (lines nil))
    (unless (string-empty-p text)
      (push text lines))
    (dolist (attachment (fluxer--get message 'attachments))
      (push (fluxer--attachment attachment) lines))
    (string-join (nreverse lines) "\n")))

(defun fluxer--indented (text prefix)
  (propertize (concat text "\n")
              'line-prefix prefix
              'wrap-prefix prefix))

(defun fluxer--message-time (message)
  (let ((timestamp (fluxer--get message 'timestamp)))
    (if timestamp
        (parse-iso8601-time-string timestamp)
      (current-time))))

(defun fluxer--day (time)
  (format-time-string "%Y-%m-%d" time))

(defun fluxer--message-guild (message)
  (let ((channel (gethash (fluxer--get message 'channel_id) fluxer--channels)))
    (or (fluxer--get message 'guild_id)
        (fluxer--get channel 'guild_id))))

(defun fluxer--continues-previous-p (author-id time)
  (let ((minutes-apart (and fluxer--previous-time
                            (/ (float-time (time-subtract time fluxer--previous-time))
                               60))))
    (and (equal author-id fluxer--previous-author)
         minutes-apart
         (< minutes-apart fluxer-group-minutes)
         (equal (fluxer--day time) fluxer--previous-day))))

(defun fluxer--indent ()
  (let ((width (if (fluxer--images-p)
                   (list (+ fluxer-avatar-size 12))
                 2)))
    (propertize " "
                'face 'default
                'display (list 'space :width width))))

(defun fluxer--day-line (time)
  (let ((dashes (make-string 3 ?─))
        (date (format-time-string "%A, %B %-d, %Y" time)))
    (propertize (format "\n%s %s %s\n" dashes date dashes)
                'face 'fluxer-date)))

(defun fluxer--author-face (author guild-id)
  (let ((color (fluxer--role-color guild-id (fluxer--get author 'id))))
    (cond
     ((fluxer--me-p author) 'fluxer-self)
     (color (list :inherit 'fluxer-author :foreground color))
     (t 'fluxer-author))))

(defun fluxer--message-header (author guild-id time)
  (let ((name (or (fluxer--nickname guild-id (fluxer--get author 'id))
                  (fluxer--name author)))
        (gap (if (fluxer--images-p)
                 (propertize " " 'display '(space :width (12)))
               ""))
        (sent-at (format-time-string "  %-m/%-d/%Y, %-I:%M %p" time)))
    (concat "\n"
            (fluxer--avatar author guild-id)
            gap
            (propertize name 'face (fluxer--author-face author guild-id))
            (propertize sent-at 'face 'fluxer-time)
            "\n")))

(defun fluxer--remember-message-author (message author guild-id)
  (let ((member (fluxer--get message 'member)))
    (fluxer--remember-user author)
    (when (and guild-id member)
      (fluxer--remember-member guild-id (cons (cons 'user author) member)))))

(defun fluxer--format-message (message)
  (let* ((system-time-locale "C")
         (author (fluxer--get message 'author))
         (author-id (fluxer--get author 'id))
         (guild-id (fluxer--message-guild message))
         (time (fluxer--message-time message))
         (indent (fluxer--indent))
         (parts nil))
    (fluxer--remember-message-author message author guild-id)
    (unless (equal (fluxer--day time) fluxer--previous-day)
      (push (fluxer--day-line time) parts))
    (unless (fluxer--continues-previous-p author-id time)
      (push (fluxer--message-header author guild-id time) parts))
    (let ((body (fluxer--message-body message)))
      (unless (string-empty-p body)
        (push (fluxer--indented body indent) parts)))
    (setq fluxer--previous-author author-id)
    (setq fluxer--previous-time time)
    (setq fluxer--previous-day (fluxer--day time))
    (propertize (apply #'concat (nreverse parts))
                'read-only t
                'front-sticky nil
                'rear-nonsticky t)))

(defun fluxer--format-message-safely (message)
  (condition-case problem
      (fluxer--format-message message)
    (error
     (message "Fluxer: could not show message %s: %S" (fluxer--get message 'id) problem)
     "")))

(provide 'fluxer-render)
