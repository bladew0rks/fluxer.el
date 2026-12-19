;;; fluxer-images.el --- -*- lexical-binding: t; -*-

(require 'xml)
(require 'fluxer-core)
(require 'fluxer-api)

(defvar fluxer--downloads (make-hash-table :test #'equal))
(defvar fluxer--downloading (make-hash-table :test #'equal))
(defvar fluxer--converted (make-hash-table :test #'equal))
(defvar fluxer--converting (make-hash-table :test #'equal))
(defvar fluxer--magick-queue nil)
(defvar fluxer--magick-running 0)
(defconst fluxer--magick-limit 3)

(defconst fluxer--letter-avatar-svg
  (concat "<svg xmlns='http://www.w3.org/2000/svg' width='%d' height='%d'>"
          "<circle cx='%s' cy='%s' r='%s' fill='%s'/>"
          "<text x='50%%' y='50%%' dy='.35em' text-anchor='middle'"
          " font-family='sans-serif' font-size='%d' fill='white'>%s</text>"
          "</svg>"))

(defun fluxer--images-p ()
  (display-images-p))

(defun fluxer--magick-p ()
  (executable-find "magick"))

(defun fluxer--cache-file (key)
  (expand-file-name (secure-hash 'sha1 key) fluxer-cache-dir))

(defun fluxer--converted-file (key)
  (concat (fluxer--cache-file key) ".png"))

(defun fluxer--read-bytes (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun fluxer--write-bytes (file bytes)
  (make-directory (file-name-directory file) t)
  (let ((coding-system-for-write 'binary))
    (write-region bytes nil file nil 'silent)))

(defun fluxer--from-cache (table key file)
  (or (gethash key table)
      (when (file-readable-p file)
        (puthash key (fluxer--read-bytes file) table))))

(defun fluxer--downloaded (url)
  (fluxer--from-cache fluxer--downloads url (fluxer--cache-file url)))

(defun fluxer--conversion-key (url kind)
  (format "%s|%s" kind url))

(defun fluxer--converted-image (key)
  (fluxer--from-cache fluxer--converted key (fluxer--converted-file key)))

(defun fluxer--download (url)
  (unless (or (fluxer--downloaded url)
              (gethash url fluxer--downloading))
    (puthash url t fluxer--downloading)
    (run-at-time 0 nil #'fluxer--start-download url)))

(defun fluxer--start-download (url)
  (url-retrieve url #'fluxer--download-done (list url) t t))

(defun fluxer--response-bytes ()
  (set-buffer-multibyte nil)
  (goto-char (point-min))
  (when (and (eql (fluxer--response-status) 200)
             (re-search-forward "\r?\n\r?\n" nil t))
    (let ((bytes (buffer-substring-no-properties (point) (point-max))))
      (unless (string-empty-p bytes)
        bytes))))

(defun fluxer--download-done (status url)
  (remhash url fluxer--downloading)
  (let ((bytes (unless (plist-get status :error)
                 (fluxer--response-bytes))))
    (kill-buffer)
    (when bytes
      (puthash url bytes fluxer--downloads)
      (fluxer--write-bytes (fluxer--cache-file url) bytes)
      (fluxer--show-image url))))

(defun fluxer--circle-arguments (pixels)
  (let ((size (format "%dx%d" pixels pixels))
        (middle (/ pixels 2)))
    (list "-resize" (concat size "^")
          "-gravity" "center"
          "-extent" size
          "-alpha" "set"
          "(" "-size" size "xc:none" "-fill" "white"
          "-draw" (format "circle %d,%d %d,0" middle middle middle) ")"
          "-compose" "DstIn"
          "-composite")))

(defun fluxer--magick-arguments (kind)
  (pcase kind
    ('avatar (fluxer--circle-arguments (* 2 fluxer-avatar-size)))
    ('avatar-small (fluxer--circle-arguments (* 2 fluxer-small-avatar-size)))
    (_ (list "-resize" (format "%dx%d>" fluxer-image-max-width 360)))))

(defun fluxer--convert (url kind)
  (let ((key (fluxer--conversion-key url kind)))
    (unless (gethash key fluxer--converting)
      (puthash key t fluxer--converting)
      (setq fluxer--magick-queue
            (append fluxer--magick-queue (list (list url kind key))))
      (fluxer--run-magick-queue))))

(defun fluxer--run-magick-queue ()
  (while (and fluxer--magick-queue
              (< fluxer--magick-running fluxer--magick-limit))
    (apply #'fluxer--run-magick (pop fluxer--magick-queue))))

(defun fluxer--run-magick (url kind key)
  (let ((input (concat (fluxer--cache-file url) "[0]"))
        (output (concat "png:" (fluxer--converted-file key))))
    (setq fluxer--magick-running (1+ fluxer--magick-running))
    (make-process
     :name "fluxer-magick"
     :noquery t
     :connection-type 'pipe
     :buffer nil
     :stderr nil
     :command (append (list "magick" input)
                      (fluxer--magick-arguments kind)
                      (list output))
     :sentinel (apply-partially #'fluxer--magick-done url key))))

(defun fluxer--magick-done (url key process _event)
  (unless (process-live-p process)
    (setq fluxer--magick-running (1- fluxer--magick-running))
    (remhash key fluxer--converting)
    (when (fluxer--converted-image key)
      (fluxer--show-image url))
    (fluxer--run-magick-queue)))

(defun fluxer--emoji-image (bytes)
  (create-image bytes nil t
                :height (round (* 1.4 (default-font-height)))
                :ascent 'center))

(defun fluxer--avatar-image (bytes size)
  (create-image bytes nil t
                :width size
                :height size
                :ascent 'center))

(defun fluxer--converted-version (url kind)
  (let ((png (fluxer--converted-image (fluxer--conversion-key url kind))))
    (cond
     ((null png)
      (fluxer--convert url kind)
      nil)
     ((eq kind 'avatar)
      (fluxer--avatar-image png fluxer-avatar-size))
     ((eq kind 'avatar-small)
      (fluxer--avatar-image png fluxer-small-avatar-size))
     (t
      (create-image png 'png t)))))

(defun fluxer--make-image (url kind)
  (let ((bytes (fluxer--downloaded url)))
    (cond
     ((null bytes)
      nil)
     ((eq kind 'emoji)
      (ignore-errors (fluxer--emoji-image bytes)))
     ((fluxer--magick-p)
      (fluxer--converted-version url kind))
     ((eq kind 'avatar)
      (ignore-errors (fluxer--avatar-image bytes fluxer-avatar-size))))))

(defun fluxer--image-string (url kind fallback)
  (if (not (and url (fluxer--images-p)))
      fallback
    (let ((image (fluxer--make-image url kind)))
      (unless image
        (fluxer--download url))
      (propertize fallback
                  'fluxer-image url
                  'fluxer-image-kind kind
                  'display image))))

(defun fluxer--fluxer-buffer-p (buffer)
  (or (eq (buffer-local-value 'major-mode buffer) 'fluxer-mode)
      (equal (buffer-name buffer) "*Fluxer*")))

(defun fluxer--show-image (url)
  (dolist (buffer (seq-filter #'fluxer--fluxer-buffer-p (buffer-list)))
    (with-current-buffer buffer
      (fluxer--show-image-here url))))

(defun fluxer--show-image-here (url)
  (let ((inhibit-read-only t)
        (position (point-min)))
    (while (setq position (next-single-property-change position 'fluxer-image))
      (when (equal (get-text-property position 'fluxer-image) url)
        (let ((end (or (next-single-property-change position 'fluxer-image)
                       (point-max)))
              (image (fluxer--make-image url (get-text-property position 'fluxer-image-kind))))
          (when image
            (put-text-property position end 'display image)))))))

(defun fluxer--color-from-text (text)
  (let ((hash (string-to-number (substring (secure-hash 'md5 text) 0 6) 16)))
    (format "#%02x%02x%02x"
            (+ 70 (% (ash hash -16) 120))
            (+ 70 (% (logand (ash hash -8) 255) 120))
            (+ 70 (% (logand hash 255) 120)))))

(defun fluxer--letter-avatar (user size)
  (let* ((name (fluxer--name user))
         (letter (upcase (substring name 0 (min 1 (length name)))))
         (color (fluxer--get user 'avatar_color))
         (fill (if (integerp color)
                   (format "#%06x" color)
                 (fluxer--color-from-text (or (fluxer--get user 'id) name))))
         (half (/ size 2.0))
         (svg (format fluxer--letter-avatar-svg
                      size size
                      half half half fill
                      (round (* size 0.45))
                      (xml-escape-string letter))))
    (create-image svg 'svg t :ascent 'center)))

(defun fluxer--avatar-url (user &optional guild-id)
  (let* ((user-id (fluxer--get user 'id))
         (server-avatar (fluxer--get (fluxer--member guild-id user-id) 'avatar))
         (avatar (fluxer--get user 'avatar))
         (size (* 2 fluxer-avatar-size)))
    (cond
     (server-avatar
      (fluxer--media-url "/guilds/%s/users/%s/avatars/%s.png?size=%d"
                         guild-id user-id server-avatar size))
     (avatar
      (fluxer--media-url "/avatars/%s/%s.png?size=%d" user-id avatar size)))))

(defun fluxer--avatar (user &optional guild-id)
  (let ((url (fluxer--avatar-url user guild-id)))
    (cond
     ((not (fluxer--images-p))
      "")
     (url
      (fluxer--image-string url 'avatar "  "))
     (t
      (propertize "  " 'display (fluxer--letter-avatar user fluxer-avatar-size))))))

(defun fluxer--emoji-url (emoji-id)
  (fluxer--media-url "/emojis/%s.webp?size=44" emoji-id))

(provide 'fluxer-images)
