;;; fluxer-tree.el --- -*- lexical-binding: t; -*-

(require 'treemacs)
(require 'treemacs-treelib)
(require 'fluxer)

(defface fluxer-tree-unread '((t :inherit default :weight bold))
  "Channels with unread messages."
  :group 'fluxer)

(defface fluxer-tree-read '((t :inherit shadow))
  "Channels you have read."
  :group 'fluxer)

(defface fluxer-tree-server '((t :inherit default :weight bold))
  "Server names."
  :group 'fluxer)

(defface fluxer-tree-category '((t :inherit shadow :weight bold))
  "Category names."
  :group 'fluxer)

(defcustom fluxer-tree-width 34
  "Width of the channel panel."
  :type 'integer
  :group 'fluxer)

(defconst fluxer-tree-buffer "*Fluxer*")

(defun fluxer-tree--channels-where (keep-p)
  (let ((found nil))
    (maphash (lambda (_channel-id channel)
               (when (funcall keep-p channel)
                 (push channel found)))
             fluxer--channels)
    found))

(defun fluxer-tree--position< (a b)
  (let ((a-category (if (fluxer--category-p a) 1 0))
        (b-category (if (fluxer--category-p b) 1 0))
        (a-position (or (fluxer--get a 'position) 0))
        (b-position (or (fluxer--get b 'position) 0)))
    (cond
     ((/= a-category b-category) (< a-category b-category))
     ((/= a-position b-position) (< a-position b-position))
     (t (fluxer--older-p (fluxer--get a 'id) (fluxer--get b 'id))))))

(defun fluxer-tree--newest-first (a b)
  (fluxer--older-p (fluxer--get b 'last_message_id)
                   (fluxer--get a 'last_message_id)))

(defun fluxer-tree--server-name< (a b)
  (string< (downcase (fluxer--guild-name a))
           (downcase (fluxer--guild-name b))))

(defun fluxer-tree--servers ()
  (cons :dms (sort (hash-table-keys fluxer--guilds) #'fluxer-tree--server-name<)))

(defun fluxer-tree--dms ()
  (sort (fluxer-tree--channels-where #'fluxer--dm-p)
        #'fluxer-tree--newest-first))

(defun fluxer-tree--top-level-p (channel guild-id)
  (and (equal (fluxer--get channel 'guild_id) guild-id)
       (null (fluxer--get channel 'parent_id))
       (memq (fluxer--get channel 'type) '(0 2 4 5 13 15))))

(defun fluxer-tree--top-level-channels (guild-id)
  (sort (fluxer-tree--channels-where
         (lambda (channel) (fluxer-tree--top-level-p channel guild-id)))
        #'fluxer-tree--position<))

(defun fluxer-tree--category-channels (category)
  (let ((category-id (fluxer--get category 'id)))
    (sort (fluxer-tree--channels-where
           (lambda (channel) (equal (fluxer--get channel 'parent_id) category-id)))
          #'fluxer-tree--position<)))

(defun fluxer-tree--children (item)
  (cond
   ((eq item :dms) (fluxer-tree--dms))
   ((stringp item) (fluxer-tree--top-level-channels item))
   ((fluxer--category-p item) (fluxer-tree--category-channels item))))

(defun fluxer-tree--key (item)
  (cond
   ((eq item :dms) "dms")
   ((stringp item) item)
   (t (fluxer--get item 'id))))

(defun fluxer-tree--letter-icon (user)
  (propertize "  " 'display (fluxer--letter-avatar user fluxer-small-avatar-size)))

(defun fluxer-tree--server-icon (guild-id)
  (let* ((guild (gethash guild-id fluxer--guilds))
         (icon (or (fluxer--get guild 'properties 'icon)
                   (fluxer--get guild 'icon)))
         (url (and icon (fluxer--media-url "/icons/%s/%s.png?size=64" guild-id icon)))
         (stand-in (list (cons 'id guild-id)
                         (cons 'global_name (fluxer--guild-name guild-id)))))
    (cond
     ((not (fluxer--images-p)) "◆")
     (url (fluxer--image-string url 'avatar-small "  "))
     (t (fluxer-tree--letter-icon stand-in)))))

(defun fluxer-tree--dm-icon (channel)
  (let* ((user (car (fluxer--get channel 'recipients)))
         (url (fluxer--avatar-url user)))
    (cond
     ((not (and user (fluxer--images-p))) "@")
     (url (fluxer--image-string url 'avatar-small "  "))
     (t (fluxer-tree--letter-icon user)))))

(defun fluxer-tree--channel-icon (channel)
  (let ((type (fluxer--get channel 'type)))
    (cond
     ((fluxer--dm-p channel) (fluxer-tree--dm-icon channel))
     ((fluxer--voice-p channel) (propertize "󰕾" 'face 'fluxer-tree-read))
     ((eql type 5) (propertize "󰎟" 'face 'fluxer-tree-read))
     ((eql type 15) (propertize "󰊌" 'face 'fluxer-tree-read))
     (t (propertize "#" 'face 'fluxer-tree-read)))))

(defun fluxer-tree--icon (item open)
  (cond
   ((eq item :dms) "󰭹 ")
   ((stringp item) (concat (fluxer-tree--server-icon item) " "))
   ((fluxer--category-p item) (if open "▾ " "▸ "))
   (t (concat (fluxer-tree--channel-icon item) " "))))

(defun fluxer-tree--channel-face (channel)
  (if (fluxer--unread-p channel)
      'fluxer-tree-unread
    'fluxer-tree-read))

(defun fluxer-tree--channel-label (channel)
  (let ((name (if (fluxer--dm-p channel)
                  (string-remove-prefix "@" (fluxer--channel-name channel))
                (fluxer--get channel 'name))))
    (propertize (or name "?")
                'face (fluxer-tree--channel-face channel)
                'fluxer-channel (fluxer--get channel 'id))))

(defun fluxer-tree--label (item)
  (cond
   ((eq item :dms)
    (propertize "Direct Messages" 'face 'fluxer-tree-server))
   ((stringp item)
    (propertize (fluxer--guild-name item) 'face 'fluxer-tree-server))
   ((fluxer--category-p item)
    (propertize (upcase (or (fluxer--get item 'name) "")) 'face 'fluxer-tree-category))
   (t
    (fluxer-tree--channel-label item))))

(defun fluxer-tree--openable-p (item)
  (and (consp item)
       (not (fluxer--category-p item))
       (not (fluxer--voice-p item))))

(defun fluxer-tree--last-window ()
  (or (get-mru-window nil nil t)
      (next-window)))

(defun fluxer-tree--open-channel (channel-id)
  (select-window (fluxer-tree--last-window))
  (fluxer-switch-channel channel-id)
  (fluxer-tree--restyle channel-id))

(defun fluxer-tree--open (&optional _argument)
  "Open the channel at point, or fold a server or category."
  (interactive)
  (let* ((button (treemacs-current-button))
         (item (and button (treemacs-button-get button :item))))
    (cond
     ((fluxer-tree--openable-p item)
      (fluxer-tree--open-channel (fluxer--get item 'id)))
     ((treemacs-is-node-expanded? button)
      (treemacs-collapse-extension-node))
     (t
      (treemacs-expand-extension-node)))))

(treemacs-define-expandable-node-type fluxer-tree-node
  :closed-icon (fluxer-tree--icon item nil)
  :open-icon (fluxer-tree--icon item t)
  :label (fluxer-tree--label item)
  :key (fluxer-tree--key item)
  :children (fluxer-tree--children item)
  :child-type 'fluxer-tree-node
  :more-properties (list :item item)
  :ret-action #'fluxer-tree--open
  :double-click-action #'fluxer-tree--open)

(treemacs-define-variadic-entry-node-type fluxer-tree-root
  :key 'fluxer-tree-root
  :children (fluxer-tree--servers)
  :child-type 'fluxer-tree-node)

(defun fluxer-tree--setup-buffer ()
  (setq-local treemacs-indentation 2)
  (setq-local mode-line-format nil)
  (setq-local header-line-format (propertize " Fluxer" 'face 'bold)))

(defun fluxer-tree--render ()
  (with-current-buffer (get-buffer-create fluxer-tree-buffer)
    (treemacs-initialize fluxer-tree-root
      :with-expand-depth 2
      :and-do (fluxer-tree--setup-buffer))))

(defun fluxer-tree--show ()
  (fluxer-tree--render)
  (let ((window (display-buffer-in-side-window
                 (get-buffer fluxer-tree-buffer)
                 (list (cons 'side 'left)
                       (cons 'slot 1)
                       (cons 'window-width fluxer-tree-width)
                       (cons 'window-parameters '((no-delete-other-windows . t)))))))
    (select-window window)))

(defun fluxer-tree ()
  "Show or hide the Fluxer channel panel."
  (interactive)
  (let ((window (get-buffer-window fluxer-tree-buffer)))
    (if window
        (delete-window window)
      (fluxer--when-ready #'fluxer-tree--show))))

(defun fluxer-tree--restyle-here (channel-id face)
  (let ((inhibit-read-only t)
        (position (point-min)))
    (while (setq position (next-single-property-change position 'fluxer-channel))
      (when (equal (get-text-property position 'fluxer-channel) channel-id)
        (let ((end (or (next-single-property-change position 'fluxer-channel)
                       (point-max))))
          (put-text-property position end 'face face))))))

(defun fluxer-tree--restyle (channel-id)
  (let ((buffer (get-buffer fluxer-tree-buffer))
        (channel (gethash channel-id fluxer--channels)))
    (when (and buffer channel)
      (with-current-buffer buffer
        (fluxer-tree--restyle-here channel-id (fluxer-tree--channel-face channel))))))

(defun fluxer-tree--on-event (type data)
  (pcase type
    ("MESSAGE_CREATE"
     (fluxer-tree--restyle (fluxer--get data 'channel_id)))
    ((or "CHANNEL_CREATE" "CHANNEL_DELETE" "GUILD_CREATE" "GUILD_DELETE")
     (when (get-buffer-window fluxer-tree-buffer)
       (fluxer-tree--render)))))

(add-hook 'fluxer-event-functions #'fluxer-tree--on-event 90)
(add-hook 'fluxer-read-functions #'fluxer-tree--restyle)

(provide 'fluxer-tree)
