;;; fluxer-gateway.el --- -*- lexical-binding: t; -*-

(require 'websocket)
(require 'fluxer-core)
(require 'fluxer-account)
(require 'fluxer-api)

(defconst fluxer--op-event 0)
(defconst fluxer--op-heartbeat 1)
(defconst fluxer--op-identify 2)
(defconst fluxer--op-resume 6)
(defconst fluxer--op-reconnect 7)
(defconst fluxer--op-invalid-session 9)
(defconst fluxer--op-hello 10)
(defconst fluxer--op-heartbeat-ack 11)

(defvar fluxer--socket nil)
(defvar fluxer--want-connection nil)
(defvar fluxer--sequence nil)
(defvar fluxer--resume-url nil)
(defvar fluxer--heartbeat-timer nil)
(defvar fluxer--heartbeat-answered t)
(defvar fluxer--frame-pieces nil)
(defvar fluxer--ready-functions nil)

(defun fluxer--connected-p ()
  (and fluxer--socket
       (websocket-openp fluxer--socket)))

(defun fluxer--send (op data)
  (when (fluxer--connected-p)
    (let ((json (json-serialize (list (cons 'op op) (cons 'd data)))))
      (websocket-send-text fluxer--socket (decode-coding-string json 'utf-8)))))

(defun fluxer--send-heartbeat ()
  (fluxer--send fluxer--op-heartbeat (or fluxer--sequence :null)))

(defun fluxer--heartbeat ()
  (if fluxer--heartbeat-answered
      (progn
        (setq fluxer--heartbeat-answered nil)
        (fluxer--send-heartbeat))
    (message "Fluxer: the connection stopped answering, reconnecting")
    (fluxer--reconnect)))

(defun fluxer--stop-heartbeat ()
  (when fluxer--heartbeat-timer
    (cancel-timer fluxer--heartbeat-timer)
    (setq fluxer--heartbeat-timer nil)))

(defun fluxer--start-heartbeat (milliseconds)
  (let* ((interval (/ milliseconds 1000.0))
         (first-beat (* interval (random 1.0))))
    (fluxer--stop-heartbeat)
    (setq fluxer--heartbeat-answered t)
    (setq fluxer--heartbeat-timer
          (run-at-time first-beat interval #'fluxer--heartbeat))))

(defun fluxer--introduce-ourselves ()
  (if (and fluxer--session-id fluxer--sequence)
      (fluxer--send fluxer--op-resume
                    (list (cons 'token (fluxer--token))
                          (cons 'session_id fluxer--session-id)
                          (cons 'seq fluxer--sequence)))
    (fluxer--send fluxer--op-identify
                  (list (cons 'token (fluxer--token))
                        (cons 'properties '((os . "Linux")
                                            (browser . "fluxer.el")
                                            (device . "desktop")))))))

(defun fluxer--on-frame (_socket frame)
  (push (websocket-frame-payload frame) fluxer--frame-pieces)
  (when (websocket-frame-completep frame)
    (let ((text (apply #'concat (reverse fluxer--frame-pieces))))
      (setq fluxer--frame-pieces nil)
      (condition-case problem
          (fluxer--on-payload (fluxer--parse-json (decode-coding-string text 'utf-8)))
        (error
         (message "Fluxer: could not handle a live update: %S" problem))))))

(defun fluxer--on-payload (payload)
  (let ((op (fluxer--get payload 'op))
        (data (fluxer--get payload 'd))
        (sequence (fluxer--get payload 's)))
    (when sequence
      (setq fluxer--sequence sequence))
    (cond
     ((eql op fluxer--op-hello)
      (fluxer--start-heartbeat (fluxer--get data 'heartbeat_interval))
      (fluxer--introduce-ourselves))
     ((eql op fluxer--op-heartbeat-ack)
      (setq fluxer--heartbeat-answered t))
     ((eql op fluxer--op-heartbeat)
      (fluxer--send-heartbeat))
     ((eql op fluxer--op-reconnect)
      (fluxer--reconnect))
     ((eql op fluxer--op-invalid-session)
      (setq fluxer--session-id nil)
      (setq fluxer--sequence nil)
      (run-at-time (+ 1 (random 4)) nil #'fluxer--introduce-ourselves))
     ((eql op fluxer--op-event)
      (fluxer--on-event (fluxer--get payload 't) data)))))

(defun fluxer--open-socket ()
  (let ((url (concat (or fluxer--resume-url (fluxer--endpoint 'gateway))
                     "/?v=1&encoding=json")))
    (setq fluxer--frame-pieces nil)
    (setq fluxer--socket
          (websocket-open url
                          :on-message #'fluxer--on-frame
                          :on-close #'fluxer--on-close
                          :on-error #'fluxer--on-socket-error))))

(defun fluxer--close-socket ()
  (let ((socket fluxer--socket))
    (setq fluxer--socket nil)
    (fluxer--stop-heartbeat)
    (when socket
      (ignore-errors (websocket-close socket)))))

(defun fluxer--reconnect ()
  (fluxer--close-socket)
  (fluxer--open-socket))

(defun fluxer--on-socket-error (_socket kind problem)
  (message "Fluxer: connection %s error: %S" kind problem))

(defun fluxer--on-close (socket)
  (when (eq socket fluxer--socket)
    (fluxer--stop-heartbeat)
    (setq fluxer--socket nil)
    (message "Fluxer: disconnected, reconnecting in 3s")
    (run-at-time 3 nil #'fluxer--reconnect-if-wanted)))

(defun fluxer--reconnect-if-wanted ()
  (when (and fluxer--want-connection
             (null fluxer--socket))
    (fluxer--open-socket)))

(defun fluxer-connect ()
  "Connect to Fluxer."
  (interactive)
  (fluxer--token)
  (fluxer--discover)
  (setq fluxer--want-connection t)
  (unless (fluxer--connected-p)
    (setq fluxer--session-id nil)
    (setq fluxer--sequence nil)
    (message "Fluxer: connecting...")
    (fluxer--open-socket)))

(defun fluxer-disconnect ()
  "Disconnect from Fluxer."
  (interactive)
  (setq fluxer--want-connection nil)
  (fluxer--close-socket)
  (setq fluxer--session-id nil)
  (setq fluxer--sequence nil)
  (message "Fluxer: disconnected"))

(defun fluxer--when-ready (function)
  (if fluxer--session-id
      (funcall function)
    (add-hook 'fluxer--ready-functions function)
    (fluxer-connect)))

(defun fluxer--run-ready-functions ()
  (let ((functions fluxer--ready-functions))
    (setq fluxer--ready-functions nil)
    (mapc #'funcall functions)))

(defun fluxer--add-channel (channel &optional guild-id)
  (when guild-id
    (setf (alist-get 'guild_id channel) guild-id))
  (puthash (fluxer--get channel 'id) channel fluxer--channels)
  (mapc #'fluxer--remember-user (fluxer--get channel 'recipients)))

(defun fluxer--add-guild (guild)
  (let ((guild-id (fluxer--get guild 'id)))
    (puthash guild-id guild fluxer--guilds)
    (dolist (channel (fluxer--get guild 'channels))
      (fluxer--add-channel channel guild-id))
    (dolist (member (fluxer--get guild 'members))
      (fluxer--remember-member guild-id member))))

(defun fluxer--on-ready (data)
  (setq fluxer--session-id (fluxer--get data 'session_id))
  (setq fluxer--resume-url (fluxer--get data 'resume_gateway_url))
  (setq fluxer--me (fluxer--get data 'user))
  (clrhash fluxer--guilds)
  (clrhash fluxer--channels)
  (clrhash fluxer--read-up-to)
  (fluxer--remember-user fluxer--me)
  (mapc #'fluxer--remember-user (fluxer--get data 'users))
  (mapc #'fluxer--add-guild (fluxer--get data 'guilds))
  (mapc #'fluxer--add-channel (fluxer--get data 'private_channels))
  (dolist (state (fluxer--get data 'read_states))
    (puthash (fluxer--get state 'id)
             (fluxer--get state 'last_message_id)
             fluxer--read-up-to))
  (message "Fluxer: connected as %s (%d servers, %d channels)"
           (fluxer--name fluxer--me)
           (hash-table-count fluxer--guilds)
           (hash-table-count fluxer--channels))
  (fluxer--run-ready-functions))

(defun fluxer--note-new-message (message)
  (let* ((channel-id (fluxer--get message 'channel_id))
         (channel (gethash channel-id fluxer--channels))
         (message-id (fluxer--get message 'id)))
    (when channel
      (setf (alist-get 'last_message_id channel) message-id)
      (puthash channel-id channel fluxer--channels))
    (when (fluxer--me-p (fluxer--get message 'author))
      (fluxer--mark-read channel-id message-id))))

(defun fluxer--on-event (type data)
  (pcase type
    ("READY"
     (fluxer--on-ready data))
    ("RESUMED"
     (message "Fluxer: reconnected"))
    ((or "GUILD_CREATE" "GUILD_UPDATE")
     (fluxer--add-guild data))
    ("GUILD_DELETE"
     (remhash (fluxer--get data 'id) fluxer--guilds))
    ((or "CHANNEL_CREATE" "CHANNEL_UPDATE")
     (fluxer--add-channel data))
    ("CHANNEL_DELETE"
     (remhash (fluxer--get data 'id) fluxer--channels))
    ("MESSAGE_CREATE"
     (fluxer--note-new-message data))
    ("MESSAGE_ACK"
     (fluxer--mark-read (fluxer--get data 'channel_id)
                        (fluxer--get data 'message_id))))
  (run-hook-with-args 'fluxer-event-functions type data))

(provide 'fluxer-gateway)
