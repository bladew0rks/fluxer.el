;;; fluxer-account.el --- -*- lexical-binding: t; -*-

(require 'fluxer-core)

(defun fluxer--read-file (file)
  (string-trim
   (with-temp-buffer
     (insert-file-contents file)
     (buffer-string))))

(defun fluxer--write-private-file (file text)
  (let ((folder (file-name-directory file)))
    (make-directory folder t)
    (set-file-modes folder #o700)
    (with-temp-file file
      (insert text))
    (set-file-modes file #o600)))

(defun fluxer--active-account-file ()
  (expand-file-name "../active" fluxer-accounts-dir))

(defun fluxer--account-file (name)
  (expand-file-name name fluxer-accounts-dir))

(defun fluxer--active-account ()
  (let ((file (fluxer--active-account-file)))
    (when (file-readable-p file)
      (let ((name (fluxer--read-file file)))
        (unless (string-empty-p name)
          name)))))

(defun fluxer--saved-accounts ()
  (when (file-directory-p fluxer-accounts-dir)
    (directory-files fluxer-accounts-dir nil "^[^.]")))

(defun fluxer--token-file ()
  (let ((account (fluxer--active-account)))
    (if (and account
             (file-readable-p (fluxer--account-file account)))
        (fluxer--account-file account)
      (expand-file-name fluxer-token-file))))

(defun fluxer--token ()
  (let ((file (fluxer--token-file)))
    (unless (file-readable-p file)
      (user-error "Not logged in, use M-x fluxer-login"))
    (fluxer--read-file file)))

(defun fluxer--save-account (name token)
  (fluxer--write-private-file (fluxer--account-file name) token)
  (fluxer--use-account name))

(defun fluxer--use-account (name)
  (fluxer--write-private-file (fluxer--active-account-file) name))

(defun fluxer--forget-account (name)
  (delete-file (fluxer--account-file name))
  (delete-file (fluxer--active-account-file)))

(provide 'fluxer-account)
