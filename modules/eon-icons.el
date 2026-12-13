;;; eon-icons.el --- Icons everywhere -*- lexical-binding: t; no-byte-compile: t; -*-

;; Version: 2.0.1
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
;; Please go to Nerd Fonts website and get a Nerd font. After installing the
;; font on your machine, you need to set nerd-icons-font-family to match its
;; font name so that the font can be properly used under GUI. If you want Nerd
;; Fonts to work under a terminal, please change your terminal’s font to a Nerd
;; font.
;;
;; If the Nerd Font you installed does not display correctly (e.g. appear
;; cut off), it is recommended to use Symbols Nerd Font Mono.
;;
;; You can use "M-x nerd-icons-install-fonts" to install Symbols Nerd Font
;; Mono for you. Note that for Windows you’ll need to manually install the font
;; after you used this function.
;;
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon))

;; _____________________________________________________________________________
;;; NERD ICONS

;; <https://github.com/rainstormstudio/nerd-icons.el>
(use-package nerd-icons :ensure t
  :custom
  ;; The Nerd Font you want to use in GUI
  ;; "Symbols Nerd Font Mono" is the default and is recommended,
  ;; but you can use any other Nerd Font if you want.
  (nerd-icons-font-family "Symbols Nerd Font Mono"))

;; Dired
;; <https://github.com/rainstormstudio/nerd-icons-dired>
(with-eval-after-load 'eon-dired
  (use-package nerd-icons-dired :ensure t
    :after dired
    :diminish
    :hook
    (dired-mode . nerd-icons-dired-mode)
    ;; Display icons for subtrees
    (dired-subtree-after-insert . nerd-icons-dired--refresh)))

;; Ibuffer
;; <https://github.com/seagle0128/nerd-icons-ibuffer>
(use-package nerd-icons-ibuffer :ensure t
  :after ibuffer
  :hook
  (ibuffer-mode . nerd-icons-ibuffer-mode))

;; Completion
;; <https://github.com/rainstormstudio/nerd-icons-completion>
(use-package nerd-icons-completion :ensure t
  :config
  (nerd-icons-completion-mode))

;; Marginalia
;; <https://github.com/rainstormstudio/nerd-icons-completion>
(with-eval-after-load 'eon-marginalia
  (use-package nerd-icons-completion :ensure t
    :hook
    (marginalia-mode #'nerd-icons-completion-marginalia-setup)))

;; Corfu
;; <https://github.com/LuigiPiucco/nerd-icons-corfu>
(with-eval-after-load 'eon-corfu
  (use-package nerd-icons-corfu :ensure t
    :config
    (eon-add-to-list* 'corfu-margin-formatters
                      #'nerd-icons-corfu-formatter)))

;; Treemacs
;; <https://github.com/rainstormstudio/treemacs-nerd-icons>
(with-eval-after-load 'eon-treemacs
  (use-package treemacs-nerd-icons :ensure t
    :config
    (treemacs-nerd-icons-config)))

;; _____________________________________________________________________________
(provide 'eon-icons)
;;; eon-icons.el ends here
