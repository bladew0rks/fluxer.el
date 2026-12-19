;;; fluxer.el --- Fluxer chat client -*- lexical-binding: t; -*-

;; Copyright (C) 2026 bladew0rks
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'fluxer-core)
(require 'fluxer-account)
(require 'fluxer-api)
(require 'fluxer-gateway)
(require 'fluxer-images)
(require 'fluxer-render)
(require 'fluxer-buffer)
(require 'fluxer-compose)
(require 'fluxer-login)

(defun fluxer--choice-label (channel)
  (concat (if (fluxer--unread-p channel)
              (propertize "● " 'face 'fluxer-unread)
            "  ")
          (fluxer--channel-name channel)))

(defun fluxer--choice-unread-p (choice)
  (string-prefix-p "●" (car choice)))

(defun fluxer--choice< (a b)
  (let ((a-unread (fluxer--choice-unread-p a))
        (b-unread (fluxer--choice-unread-p b)))
    (if (eq a-unread b-unread)
        (string< (car a) (car b))
      a-unread)))

(defun fluxer--channel-choices ()
  (let ((choices nil))
    (maphash (lambda (channel-id channel)
               (when (fluxer--text-channel-p channel)
                 (push (cons (fluxer--choice-label channel) channel-id) choices)))
             fluxer--channels)
    (sort choices #'fluxer--choice<)))

(defun fluxer--keep-order (choices)
  (lambda (input predicate action)
    (if (eq action 'metadata)
        '(metadata (display-sort-function . identity))
      (complete-with-action action choices input predicate))))

(defun fluxer--pick-channel ()
  (unless fluxer--session-id
    (user-error "Not connected yet, use M-x fluxer"))
  (let* ((choices (fluxer--channel-choices))
         (picked (completing-read "Channel: " (fluxer--keep-order choices) nil t)))
    (cdr (assoc picked choices))))

(defun fluxer-switch-channel (channel-id)
  "Open a channel or DM. Unread ones are listed first."
  (interactive (list (fluxer--pick-channel)))
  (fluxer--show-channel channel-id))

(defun fluxer--open-picker ()
  (call-interactively #'fluxer-switch-channel))

(defun fluxer ()
  "Connect to Fluxer if needed, then pick a channel."
  (interactive)
  (fluxer--when-ready #'fluxer--open-picker))

(keymap-set fluxer-mode-map "RET" #'fluxer-ret)
(keymap-set fluxer-mode-map "C-c C-c" #'fluxer-send)
(keymap-set fluxer-mode-map "C-c C-j" #'fluxer-switch-channel)
(keymap-set fluxer-mode-map "C-c C-o" #'fluxer-load-older)
(keymap-set fluxer-mode-map "C-c C-k" #'fluxer-cancel)
(keymap-set fluxer-mode-map "C-c C-a" #'fluxer-attach-file)
(keymap-set fluxer-mode-map "C-c C-v" #'fluxer-paste-image)

(provide 'fluxer)
