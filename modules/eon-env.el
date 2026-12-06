;;; eon-env.el --- Capture path and shell environment -*- lexical-binding: t; no-byte-compile: t; -*-

;; Version: 2.0.0
;; URL: https://github.com/monkeyjunglejuice/emacs.ontop
;; Package-Requires: ((emacs "30.1")
;;                    (use-package "2.4.6"))
;; Keywords: eon config convenience
;; Author: Dan Dee <monkeyjunglejuice@pm.me>
;; Maintainer: Dan Dee <monkeyjunglejuice@pm.me>
;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Copyright (C) 2021-2026 Dan Dee

;;; Commentary:
;;
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon))

;; _____________________________________________________________________________
;;; EXEC PATH FROM SHELL
;; <https://github.com/purcell/exec-path-from-shell>

;; Make Emacs use the $PATH and other environment variables set up by your
;; shell; especially helpful when on MacOS, or starting Emacs via Systemd or
;; similar, who don't adopt certain environment variables.

(when (or
       ;; Always enable when Emacs starts as daemon
       (daemonp)
       ;; Enable on macOS if not started from the terminal
       (and (eon-macp)
            (not (eon-terminalp))
            (not (getenv "TERM_PROGRAM"))))

  (use-package exec-path-from-shell :ensure t

    :init

    (defvar eon-exec-path-from-shell-blocklist
      ;; Shell/process state from temporary shell
      '("^HOME$"
        "^\\(OLD\\)?PWD$"
        "^SHLVL$"
        "^_$"

        ;; Interactive shell state
        "^PS[0-9]+$"
        "^R?PROMPT\\(_COMMAND\\)?$"
        "^COLUMNS$"
        "^LINES$"

        ;; Terminal state
        "^TERM\\(CAP\\)?$"
        "^TERM_PROGRAM\\(_VERSION\\)?$"
        "^TERM_SESSION_ID$"

        ;; Identity variables that GUI Emacs already has
        "^USER$"
        "^LOGNAME$"

        ;; Emacs recursion / nested shell state
        "^INSIDE_EMACS$"

        ;; Per-process Git overrides
        "^GIT_CONFIG$"
        "^GIT_CONFIG_COUNT$"
        "^GIT_CONFIG_KEY_[0-9]+$"
        "^GIT_CONFIG_VALUE_[0-9]+$"
        "^GIT_CONFIG_PARAMETERS$"

        ;; Display/session state
        "^\\(WAYLAND_\\)?DISPLAY$"
        "^DBUS_SESSION_BUS_ADDRESS$"
        "^XAUTHORITY$"

        ;; XDG runtime/session state
        "^XDG_CURRENT_DESKTOP$"
        "^XDG_RUNTIME_DIR$"
        "^XDG_\\(VTNR$\\|SEAT$\\|BACKEND$\\|SESSION_\\)"

        ;; MacOS launch/session state
        "^TMPDIR$"
        "^XPC_"
        "^SECURITYSESSIONID$"
        "^LaunchInstanceID$"
        "^COMMAND_MODE$"

        ;; WSL process state
        "^WSL_INTEROP$"

        ;; Socket-like variables; these are commonly stale when copied
        "\\(_SOCK\\|_SOCKET\\)$"

        ;; SSH/GPG agent and session state
        "^SSH_\\(AUTH_SOCK\\|AGENT_PID\\|CLIENT\\|CONNECTION\\)$"
        "^\\(SSH\\|GPG\\)_TTY$"
        "^GPG_AGENT_INFO$")
      "Regexps for environment variable names not imported from the shell.")

    (defun eon-exec-path-from-shell--blocklisted-p (var)
      (seq-some (lambda (re) (string-match-p re var))
                eon-exec-path-from-shell-blocklist))

    (defun eon-exec-path-from-shell--env-lines ()
      (let* ((sh (or exec-path-from-shell-shell-name
                     shell-file-name
                     (getenv "SHELL")))
             (ok (and sh (executable-find sh)))
             (args (append exec-path-from-shell-arguments '("-c" "env"))))
        (cond
         (ok (or (ignore-errors (apply #'process-lines sh args))
                 (and (executable-find "printenv")
                      (process-lines "printenv"))
                 (split-string (shell-command-to-string "env") "\n" t)))
         ((executable-find "printenv") (process-lines "printenv"))
         (t (split-string (shell-command-to-string "env") "\n" t)))))

    (defun eon-exec-path-from-shell--env-names ()
      (seq-keep (lambda (s)
                  (when (string-match-p "=" s)
                    (car (split-string s "="))))
                (eon-exec-path-from-shell--env-lines)))

    (defun eon-exec-path-from-shell-refresh ()
      (interactive)
      (require 'exec-path-from-shell)
      (let* ((default
              (eval (car (get 'exec-path-from-shell-variables 'standard-value))))
             (current exec-path-from-shell-variables)
             (names (if (equal current default)
                        (seq-remove
                         #'eon-exec-path-from-shell--blocklisted-p
                         ;; TODO Currently inefficient, causes 1st shell spawn
                         (eon-exec-path-from-shell--env-names))
                      current)))
        (setopt exec-path-from-shell-variables names)
        ;; TODO Causes 2nd shell spawn to do the work; should do all at once
        (exec-path-from-shell-initialize)
        (when (called-interactively-p 'interactive)
          ;; TODO Also show the issued shell command in the message
          (message "exec-path-from-shell (%d): %s"
                   (length names) (mapconcat #'identity names " ")))
        names))

    :custom

    ;; Shell arguments; the default is shown below:
    (exec-path-from-shell-arguments '("-l" "-i"))

    ;; You can set variables to import manually, then autoselection won't happen:
    ;; (exec-path-from-shell-variables '("PATH" "MANPATH"))

    ;; Use a specific shell if you need:
    ;; (exec-path-from-shell-shell-name "/bin/bash")

    :config

    ;; Trigger environment capture
    (eon-exec-path-from-shell-refresh)))

;; _____________________________________________________________________________
(provide 'eon-env)
;;; eon-env.el ends here
