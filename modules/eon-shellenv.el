;;; eon-shellenv.el --- Capture path and shell environment -*- lexical-binding: t; no-byte-compile: t; -*-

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
;; Capture $PATH and other exported shell settings; especially helpful when on
;; MacOS, or starting Emacs via Systemd or similar, who adopt only a specific
;; limited set of environment variables.
;;
;; While `exec-path-from-shell' normally works with an allow-list, this config
;; works with a blocklist to prevent from capturing undesired environment
;; variables, while letting the (hopefully) desired ones get captured.
;;
;; Automatic discovery excludes temporary shell and session state, but can
;; still import credentials exported by startup files. Exclusions preserve
;; existing Emacs values; restart Emacs to discard previously imported state.
;;
;; Enabling this module doesn't trigger environment capture automatically;
;; capturing triggers conditionally when:
;; - Emacs starts as a daemon (e.g. as a user/system service)
;; - Emacs starts on macOS not from the terminal (e.g. via app)
;; 
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon))

;; _____________________________________________________________________________
;;; EXEC PATH FROM SHELL
;; <https://github.com/purcell/exec-path-from-shell>

(use-package exec-path-from-shell :ensure t

  :when (or
         ;; Always enable when Emacs starts as daemon
         (daemonp)
         ;; Enable on macOS if not started from the terminal
         (and (eon-macp)
              (not (eon-terminalp))
              (not (getenv "TERM_PROGRAM"))))

  :init

  (defvar eon-exec-path-from-shell-blocklist
    ;; Shell/process state from temporary shell
    '("^HOME$"
      "^\\(OLD\\)?PWD$"
      "^SHLVL$"
      "^_$"
      "^__NIX_DARWIN_SET_ENVIRONMENT_DONE$"
      "^__ETC_.*_SOURCED$"
      "^__HM_SESS_VARS_SOURCED$"

      ;; Interactive shell state
      "^PS[0-9]+$"
      "^R?PROMPT\\([0-9]+\\|_COMMAND\\)?$"
      "^HIST\\(FILE\\(SIZE\\)?\\|SIZE\\|CONTROL\\|IGNORE\\|TIMEFORMAT\\)$"
      "^COLUMNS$"
      "^LINES$"

      ;; Terminal state
      "^TERM\\(CAP\\)?$"
      "^TERM_PROGRAM\\(_VERSION\\)?$"
      "^TERM_SESSION_ID$"
      "^TMUX\\(_PANE\\)?$"
      "^STY$"
      "^WINDOWID$"
      "^GHOSTTY_\\(RESOURCES_DIR\\|BIN_DIR\\|SURFACE_ID\\)$"
      "^EMACS_GHOSTEL_PATH$"
      "^GHOSTEL_BASH_\\(INJECT\\|ENV\\|UNEXPORT_HISTFILE\\)$"
      "^GHOSTEL_ZSH_ZDOTDIR$"
      "^GHOSTEL_SHELL_INTEGRATION_XDG_DIR$"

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
      "^GIT_\\(DIR\\|WORK_TREE\\|INDEX_FILE\\|COMMON_DIR\\|PREFIX\\)$"
      "^GIT_\\(OBJECT_DIRECTORY\\|ALTERNATE_OBJECT_DIRECTORIES\\)$"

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
    "Regexps for names excluded from automatic shell imports.
Explicit nondefault `exec-path-from-shell-variables' bypass these exclusions.
Matching variables already in Emacs are not removed.")

  (defun eon-exec-path-from-shell--blocklisted-p (var)
    "Return non-nil if VAR is excluded from automatic imports."
    (seq-some (lambda (re) (string-match-p re var))
              eon-exec-path-from-shell-blocklist))

  (defun eon-exec-path-from-shell--environment ()
    "Capture shell environment pairs without evaluating their contents.
Ignore startup output before the capture marker and nonidentifier names.
Signal an error if the shell fails or the capture is malformed."
    (when (file-remote-p default-directory)
      (error "Cannot import a shell environment from a remote buffer"))
    (let* ((shell (exec-path-from-shell--shell))
           (env (or (executable-find "env")
                    (error "Cannot find env; env -0 is required")))
           (command (concat "printf '\\000EON_ENV\\000'; "
                            (shell-quote-argument env) " -0"))
           (args (append exec-path-from-shell-arguments
                         (list "-c"
                               (cond
                                ((exec-path-from-shell--standard-shell-p
                                  shell)
                                 command)
                                ((exec-path-from-shell--nushell-p shell)
                                 (concat "^sh -c " (prin1-to-string command)))
                                (t
                                 (concat "sh -c "
                                         (shell-quote-argument command))))))))
      (with-temp-buffer
        (let ((status (apply #'call-process shell nil (list t nil) nil args)))
          (unless (eq status 0)
            (error "Shell environment capture failed: %s" status)))
        (goto-char (point-min))
        (unless (and (search-forward "\0EON_ENV\0" nil t)
                     (eq (char-before (point-max)) 0))
          (error "Malformed shell environment capture; env -0 is required"))
        (unless (eobp)
          (seq-keep
           (lambda (entry)
             (unless (string-match "\\`\\([^=]+\\)=" entry)
               (error "Malformed shell environment entry"))
             (let ((name (match-string 1 entry))
                   (value (substring entry (match-end 0))))
               (when (string-match-p
                      "\\`[a-zA-Z_][a-zA-Z0-9_]*\\'" name)
                 (cons name value))))
           (split-string
            (buffer-substring-no-properties (point) (1- (point-max)))
            "\0"))))))

  (defun eon-exec-path-from-shell-refresh ()
    "Import shell settings and return the imported variable names.
The upstream default selection enables automatic discovery on every call.
A nondefault selection imports only its listed names, ignoring exclusions.
Keep existing values for variables absent from the captured environment."
    (interactive)
    (require 'exec-path-from-shell)
    (let* ((default
            (eval (car (get 'exec-path-from-shell-variables
                            'standard-value))))
           (current exec-path-from-shell-variables)
           (pairs (seq-filter
                   (lambda (pair)
                     (if (equal current default)
                         (not (eon-exec-path-from-shell--blocklisted-p
                               (car pair)))
                       (member (car pair) current)))
                   (eon-exec-path-from-shell--environment)))
           (names (mapcar #'car pairs)))
      (dolist (pair pairs)
        (exec-path-from-shell-setenv (car pair) (cdr pair)))
      (when (called-interactively-p 'interactive)
        (message "exec-path-from-shell (%d): %s"
                 (length names) (mapconcat #'identity names " ")))
      names))

  ;; :custom

  ;; Shell arguments; the default is shown below:
  ;; (exec-path-from-shell-arguments '("-l" "-i"))

  ;; Any nondefault selection bypasses automatic discovery and exclusions:
  ;; (exec-path-from-shell-variables '("PATH" "MANPATH" "LANG"))

  ;; Use a specific shell if you need:
  ;; (exec-path-from-shell-shell-name "/bin/bash")

  :config

  ;; Trigger environment capture
  (eon-exec-path-from-shell-refresh))

;; _____________________________________________________________________________
(provide 'eon-shellenv)
;;; eon-shellenv.el ends here
