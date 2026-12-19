;;; fluxer-core.el --- -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)

(defgroup fluxer nil
  "Fluxer chat client."
  :group 'comm
  :prefix "fluxer-")

(defcustom fluxer-instance "https://api.fluxer.app"
  "Address of the Fluxer instance."
  :type 'string)

(defcustom fluxer-token-file "~/.config/fluxer-token"
  "Token file used when no account is logged in."
  :type 'file)

(defcustom fluxer-accounts-dir "~/.config/fluxer.el/accounts"
  "Where logged-in accounts are saved."
  :type 'directory)

(defcustom fluxer-cache-dir "~/.cache/fluxer.el"
  "Where downloaded pictures are kept."
  :type 'directory)

(defcustom fluxer-history-size 50
  "How many messages to load when opening a channel."
  :type 'integer)

(defcustom fluxer-group-minutes 7
  "Messages from the same person this close together share one header."
  :type 'integer)

(defcustom fluxer-avatar-size 40
  "Avatar size in pixels."
  :type 'integer)

(defcustom fluxer-small-avatar-size 20
  "Size of small avatars and server icons in pixels."
  :type 'integer)

(defcustom fluxer-image-max-width 420
  "Widest an inline image can be, in pixels."
  :type 'integer)

(defface fluxer-author '((t :inherit font-lock-function-name-face :weight bold))
  "Names of other people.")

(defface fluxer-self '((t :inherit font-lock-keyword-face :weight bold))
  "Your own name.")

(defface fluxer-time '((t :inherit shadow))
  "Times next to names.")

(defface fluxer-date '((t :inherit shadow :weight bold))
  "Lines between days.")

(defface fluxer-meta '((t :inherit shadow :slant italic))
  "Small grey notes like (edited).")

(defface fluxer-mention '((t :inherit font-lock-type-face :weight bold))
  "Mentions of other people.")

(defface fluxer-mention-me '((t :inherit (warning highlight)))
  "Mentions of you.")

(defface fluxer-code '((t :inherit font-lock-string-face))
  "Code.")

(defface fluxer-prompt '((t :inherit minibuffer-prompt))
  "The input prompt.")

(defface fluxer-unread '((t :inherit warning))
  "Unread markers.")

(defvar fluxer--me nil)
(defvar fluxer--session-id nil)
(defvar fluxer--endpoints nil)

(defvar fluxer--guilds (make-hash-table :test #'equal))
(defvar fluxer--channels (make-hash-table :test #'equal))
(defvar fluxer--users (make-hash-table :test #'equal))
(defvar fluxer--members (make-hash-table :test #'equal))
(defvar fluxer--read-up-to (make-hash-table :test #'equal))

(defvar fluxer-event-functions nil
  "Called with the type and data of every live event.")

(defvar fluxer-read-functions nil
  "Called with a channel id when that channel is marked read.")

(defun fluxer--get (object &rest keys)
  (dolist (key keys object)
    (setq object (alist-get key object))))

(defun fluxer--older-p (id other-id)
  (and id
       other-id
       (or (< (length id) (length other-id))
           (and (= (length id) (length other-id))
                (string< id other-id)))))

(defun fluxer--parse-json (text)
  (json-parse-string text
                     :object-type 'alist
                     :array-type 'list
                     :null-object nil
                     :false-object nil))

(defun fluxer--name (user)
  (or (fluxer--get user 'global_name)
      (fluxer--get user 'username)
      "?"))

(defun fluxer--me-p (user)
  (equal (fluxer--get user 'id)
         (fluxer--get fluxer--me 'id)))

(defun fluxer--remember-user (user)
  (let ((id (fluxer--get user 'id)))
    (when id
      (puthash id user fluxer--users))))

(defun fluxer--member-key (guild-id user-id)
  (concat guild-id "/" user-id))

(defun fluxer--member (guild-id user-id)
  (and guild-id
       (gethash (fluxer--member-key guild-id user-id) fluxer--members)))

(defun fluxer--remember-member (guild-id member)
  (let* ((user (fluxer--get member 'user))
         (user-id (or (fluxer--get user 'id)
                      (fluxer--get member 'id))))
    (when user-id
      (puthash (fluxer--member-key guild-id user-id) member fluxer--members)
      (when user
        (fluxer--remember-user user)))))

(defun fluxer--nickname (guild-id user-id)
  (fluxer--get (fluxer--member guild-id user-id) 'nick))

(defun fluxer--higher-role-p (role other-role)
  (or (null other-role)
      (> (fluxer--get role 'position)
         (fluxer--get other-role 'position))))

(defun fluxer--role-color (guild-id user-id)
  (let* ((guild (gethash guild-id fluxer--guilds))
         (my-roles (fluxer--get (fluxer--member guild-id user-id) 'roles))
         (best nil))
    (dolist (role (fluxer--get guild 'roles))
      (when (and (member (fluxer--get role 'id) my-roles)
                 (> (or (fluxer--get role 'color) 0) 0)
                 (fluxer--higher-role-p role best))
        (setq best role)))
    (when best
      (format "#%06x" (fluxer--get best 'color)))))

(defun fluxer--guild-name (guild-id)
  (let ((guild (gethash guild-id fluxer--guilds)))
    (or (fluxer--get guild 'properties 'name)
        (fluxer--get guild 'name)
        "?")))

(defun fluxer--dm-p (channel)
  (memq (fluxer--get channel 'type) '(1 3 999)))

(defun fluxer--category-p (channel)
  (eql (fluxer--get channel 'type) 4))

(defun fluxer--voice-p (channel)
  (memq (fluxer--get channel 'type) '(2 13)))

(defun fluxer--text-channel-p (channel)
  (memq (fluxer--get channel 'type) '(0 1 3 5 999)))

(defun fluxer--channel-title (channel-id)
  (let ((channel (gethash channel-id fluxer--channels)))
    (if channel
        (fluxer--channel-name channel)
      channel-id)))

(defun fluxer--channel-name (channel)
  (let ((type (fluxer--get channel 'type)))
    (cond
     ((eq type 999)
      "@notes")
     ((fluxer--dm-p channel)
      (or (fluxer--get channel 'name)
          (concat "@" (mapconcat #'fluxer--name (fluxer--get channel 'recipients) ", "))))
     (t
      (concat (fluxer--guild-name (fluxer--get channel 'guild_id))
              " › #"
              (or (fluxer--get channel 'name) "?"))))))

(defun fluxer--unread-p (channel)
  (let ((newest (fluxer--get channel 'last_message_id))
        (read-up-to (gethash (fluxer--get channel 'id) fluxer--read-up-to "0")))
    (and newest
         (fluxer--older-p read-up-to newest))))

(defun fluxer--mark-read (channel-id message-id)
  (puthash channel-id message-id fluxer--read-up-to)
  (run-hook-with-args 'fluxer-read-functions channel-id))

(defun fluxer--channel-buffer (channel-id)
  (get-buffer (format "*fluxer %s*" channel-id)))

(provide 'fluxer-core)
