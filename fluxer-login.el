;;; fluxer-login.el --- -*- lexical-binding: t; -*-

(require 'fluxer-core)
(require 'fluxer-account)
(require 'fluxer-api)
(require 'fluxer-gateway)

(declare-function fluxer "fluxer")

(defconst fluxer--captcha-solver
  (expand-file-name "altcha-solve.py"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun fluxer--post-now (path body &optional extra-headers)
  (let* ((url-request-method "POST")
         (url-request-extra-headers (append (list (cons "Content-Type" "application/json")
                                                  (cons "User-Agent" fluxer--user-agent))
                                            extra-headers))
         (url-request-data (json-serialize body))
         (buffer (url-retrieve-synchronously (fluxer--api-url path) t t 30)))
    (unless buffer
      (error "Fluxer did not answer"))
    (with-current-buffer buffer
      (prog1 (fluxer--response-json)
        (kill-buffer)))))

(defun fluxer--solve-captcha (challenge)
  (message "Fluxer: solving the login captcha...")
  (with-temp-buffer
    (insert (json-serialize challenge))
    (let ((exit-code (call-process-region (point-min) (point-max)
                                          "python3" t t nil
                                          "-I" fluxer--captcha-solver)))
      (unless (eq exit-code 0)
        (error "Fluxer: the captcha solver failed: %s" (buffer-string)))
      (string-trim (buffer-string)))))

(defun fluxer--post-with-captcha (path body)
  (let ((answer (fluxer--post-now path body)))
    (if (equal (fluxer--get answer 'code) "CAPTCHA_REQUIRED")
        (let ((token (fluxer--solve-captcha (fluxer--get answer 'altcha_challenge))))
          (fluxer--post-now path body (list (cons "X-Captcha-Token" token))))
      answer)))

(defun fluxer--login-problem (answer)
  (let ((errors (fluxer--get answer 'errors)))
    (or (when errors
          (mapconcat (lambda (problem) (fluxer--get problem 'message)) errors "; "))
        (fluxer--get answer 'message)
        "unknown error")))

(defun fluxer--two-factor (ticket)
  (let ((code (read-string "Two-factor code: ")))
    (fluxer--post-with-captcha "/auth/login/mfa/totp"
                               (list (cons 'code code)
                                     (cons 'ticket ticket)))))

(defun fluxer--forget-everything ()
  (setq fluxer--me nil)
  (setq fluxer--session-id nil)
  (setq fluxer--sequence nil)
  (setq fluxer--resume-url nil)
  (clrhash fluxer--guilds)
  (clrhash fluxer--channels)
  (clrhash fluxer--users)
  (clrhash fluxer--members)
  (clrhash fluxer--read-up-to)
  (dolist (buffer (buffer-list))
    (when (eq (buffer-local-value 'major-mode buffer) 'fluxer-mode)
      (kill-buffer buffer))))

(defun fluxer--start-over ()
  (fluxer-disconnect)
  (fluxer--forget-everything)
  (fluxer))

(defun fluxer--finish-login (answer)
  (let* ((token (fluxer--get answer 'token))
         (user (fluxer--get answer 'user))
         (name (or (fluxer--get user 'username)
                   (fluxer--get answer 'user_id)
                   "account")))
    (unless token
      (user-error "Fluxer login failed: %s" (fluxer--login-problem answer)))
    (fluxer--save-account name token)
    (message "Fluxer: logged in as %s" (fluxer--name user))
    (fluxer--start-over)))

(defun fluxer-login (login password)
  "Log in to Fluxer and remember the account."
  (interactive (list (read-string "Fluxer email or username: ")
                     (read-passwd "Fluxer password: ")))
  (fluxer--discover)
  (let* ((field (if (string-search "@" login) 'email 'login))
         (body (list (cons field login) (cons 'password password)))
         (answer (fluxer--post-with-captcha "/auth/login" body)))
    (when (equal (fluxer--get answer 'code) "IP_AUTHORIZATION_REQUIRED")
      (read-string "Fluxer emailed you a link to approve this login. Click it, then press RET: ")
      (setq answer (fluxer--post-with-captcha "/auth/login" body)))
    (when (and (not (fluxer--get answer 'token))
               (fluxer--get answer 'ticket))
      (setq answer (fluxer--two-factor (fluxer--get answer 'ticket))))
    (clear-string password)
    (fluxer--finish-login answer)))

(defun fluxer--pick-account ()
  (let ((accounts (fluxer--saved-accounts))
        (current (or (fluxer--active-account) "token file")))
    (unless accounts
      (user-error "No saved accounts yet, use M-x fluxer-login"))
    (completing-read (format "Account (now %s): " current) accounts nil t)))

(defun fluxer-switch-account (name)
  "Switch to another saved account."
  (interactive (list (fluxer--pick-account)))
  (fluxer--use-account name)
  (message "Fluxer: switched to %s" name)
  (fluxer--start-over))

(defun fluxer-logout ()
  "Log out of the current account and forget it."
  (interactive)
  (let ((account (fluxer--active-account)))
    (unless account
      (user-error "No account is logged in"))
    (when (y-or-n-p (format "Log out %s? " account))
      (fluxer--request "POST" "/auth/logout" nil
                       (lambda (_answer)
                         (fluxer--forget-account account)))
      (fluxer-disconnect)
      (fluxer--forget-everything)
      (message "Fluxer: logged out %s" account))))

(provide 'fluxer-login)
