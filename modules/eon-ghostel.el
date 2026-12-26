;;; eon-ghostel.el --- Terminal emulator powered by libghostty -*- lexical-binding: t; no-byte-compile: t; -*-

;; Version: 2.0.3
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
;; Requirements: Emacs with dynamic module support, on macOS, Linux, FreeBSD,
;; Android/Termux, or native Windows. The native module is a prebuilt binary
;; that auto-downloads on first use. No toolchain or build step required.
;;
;; Windows release binaries are built for common native Windows Emacs builds on
;; x86_64 and aarch64. Releases include optional ConPTY support files from
;; Microsoft's redistributable console runtime, which can improve latency and
;; correctness compared with older inbox Windows ConPTY versions.
;;
;;; Shell integration
;;
;; Bash - add to ~/.bashrc:
;;    [[ "${INSIDE_EMACS%%,*}" = 'ghostel' ]] &&
;;        source "$EMACS_GHOSTEL_PATH/etc/shell/ghostel.bash"
;;
;; Zsh - add to ~/.zshrc:
;;    [[ "${${INSIDE_EMACS-}%%,*}" = 'ghostel' ]] &&
;;        source "$EMACS_GHOSTEL_PATH/etc/shell/ghostel.zsh"
;;
;; Fish - add to ~/.config/fish/config.fish:
;;    string match -qr '^ghostel(,|$)' -- "$INSIDE_EMACS";
;;    and source "$EMACS_GHOSTEL_PATH/etc/shell/ghostel.fish"
;;
;;; Website:
;; <https://dakra.github.io/ghostel>
;; <https://github.com/dakra/ghostel
;;
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon eon-base))

;; _____________________________________________________________________________
;;; GHOSTEL

(use-package ghostel :ensure t

  :init

  (defun eon-ghostel-new ()
    "Open a new Ghostel instance."
    (interactive)
    (ghostel t))

  ;; Login-shell discovery on MacOS
  (defun eon-ghostel-tramp-shell-spec (function method)
    "Use MacOS login-shell discovery around FUNCTION for METHOD."
    (let ((spec (cdr (assoc method ghostel-tramp-shells))))
      (if (eq (car spec) 'login-shell)
          (if-let* ((shell (eon-tramp-macos-login-shell)))
              (cons shell (cddr spec))
            (funcall function method))
        (funcall function method))))

  :custom

  (ghostel-max-scrollback (* 8 1024 1024))  ; MiB
  (ghostel-ignore-cursor-change t)
  (ghostel-readonly-fake-cursor nil)
  (ghostel-spinner-type nil)

  ;; The shell that gets run in Ghostel for Tramp connections;
  ;; prefer the user's login shell, fall back to /bin/sh.
  (ghostel-tramp-shells '((t login-shell "/bin/sh")
                          ("docker" "/bin/sh")))

  ;; Automatically transfer integration scripts to the remote host.
  ;; This creates small temporary files on the remote host;
  ;; supposed to be cleaned up when the terminal exits.
  (ghostel-tramp-shell-integration t)

  ;; Inject Ghostel into the `project-switch-commands' dispatch menu
  (project-switch-commands
   (append project-switch-commands
           '((ghostel-project "Ghostel" ?t))))

  :config

  (advice-add 'ghostel--tramp-shell-spec
              :around #'eon-ghostel-tramp-shell-spec)

  ;; God mode integration: Don't pass "<escape>" to the terminal in
  ;; semi-char-mode, because it's reserved for `eon-god-local-mode-activate'.
  ;; Use "C-c e" or "C-q ESC" instead.
  (when (eq (keymap-lookup (current-global-map) "<escape>")
            'eon-god-local-mode-activate)
    (setopt ghostel-keymap-exceptions
            (eon-adjoin ghostel-keymap-exceptions "<escape>")))

  ;; "M-o" is reserved for `other-window' by `eon.el'.
  (when (commandp (keymap-lookup (current-global-map) "M-o"))
    (setopt ghostel-keymap-exceptions
            (eon-adjoin ghostel-keymap-exceptions "M-o")))

  (defun eon-ghostel-send-esc ()
    "Send the Escape key directly to the Ghostel terminal."
    (interactive)
    (ghostel-send-key "escape"))

  (defun eon-ghostel-send-double-esc ()
    "Send two Escape keys directly to the Ghostel terminal."
    (interactive)
    (ghostel-send-key "escape")
    (ghostel-send-key "escape"))

  :hook

  (ghostel-readonly-change . eon-cursor-update)

  :bind

  (:map ghostel-mode-map
        ;; Send next key directly to the terminal, regardless Emacs keybindings
        ("C-q" . ghostel-send-next-key)
        ("C-c e" . eon-ghostel-send-esc)
        ("C-c E" . eon-ghostel-send-double-esc))
  (:map ctl-z-e-map
        ;; Set Ghostel as the default terminal emulator
        ("t" . ghostel)
        ("T" . eon-ghostel-new)))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; GHOSTEL EXTENSIONS

;; Make `eshell-visual-commands' run in Ghostel.
(use-package ghostel-eshell :ensure nil
  :hook
  (eshell-load . ghostel-eshell-visual-command-mode))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; CONSULT INTEGRATION

;; Pick a Ghostel terminal via consult with live preview (and create-on-miss)
;; with the consult-ghostel extension; with a prefix argument the pickers behave
;; like ghostel / ghostel-project (C-u creates a new terminal).
(with-eval-after-load 'eon-consult
  (use-package consult-ghostel :ensure t
    :config
    (consult-ghostel-mode 1)
    :bind
    (:map ctl-z-g-map
          ("C-t" . consult-ghostel)
          :map project-prefix-map
          ("C-t" . consult-ghostel-project)
          :map ghostel-semi-char-mode-map
          ("C-c h" . consult-ghostel-history))))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; EVIL INTEGRATION

(with-eval-after-load 'eon-evil
  (use-package evil-ghostel :ensure t
    :after (ghostel evil)
    :hook
    (ghostel-mode . evil-ghostel-mode)))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; MEOW INTEGRATION
;; <https://github.com/dakra/meow-ghostel>

(with-eval-after-load 'eon-meow
  (use-package meow-ghostel :ensure t
    :after (ghostel meow)
    :hook
    (ghostel-mode . meow-ghostel-mode)))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; WITH-EDITOR
;; <https://github.com/magit/with-editor>
;; <https://doc.emacsen.de/with-editor>
;; In every interactive Ghostel shell, $EDITOR shall ultimately point to the
;; Emacs instance containing that Ghostel buffer.

(with-eval-after-load 'eon-with-editor
  (use-package with-editor :ensure nil
    :after ghostel
    :hook
    (ghostel-pre-spawn . with-editor-export-editor)))

;; _____________________________________________________________________________
(provide 'eon-ghostel)
;;; eon-ghostel.el ends here
