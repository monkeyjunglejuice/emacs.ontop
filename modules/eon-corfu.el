;;; eon-corfu.el --- Code (auto-)completion -*- lexical-binding: t; no-byte-compile: t; -*-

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
;; Source: <https://github.com/minad/corfu>
;; Wiki: <https://github.com/minad/corfu/wiki>
;; Orderless: <https://github.com/minad/corfu?tab=readme-ov-file#orderless-completion>
;;
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon))

;; _____________________________________________________________________________
;;; CORFU

(use-package corfu :ensure t
  :init

  ;; Prevent *Completions* buffer from popping up
  ;; (setopt completion-auto-help nil)

  ;; Enable Corfu globally
  (global-corfu-mode)

  :custom

  ;; Autocompletion on?
  (corfu-auto t)
  (corfu-auto-delay 0.1)
  (corfu-auto-prefix 3)
  (corfu-auto-trigger "")

  ;; Enable Corfu completion in the minibuffer too?
  (global-corfu-minibuffer t)

  (corfu-cycle nil)
  (corfu-count 12)
  (corfu-max-width 120)
  (corfu-scroll-margin 1)
  (corfu-preselect 'valid)
  (corfu-preview-current nil)
  (corfu-on-exact-match nil)
  (corfu-quit-at-boundary 'separator)
  (corfu-quit-no-match 'separator)

  ;; :hook

  ;; Disable auto-completion in shell buffers? ((shell-mode eshell-mode) .
  ;; (lambda () (setq-local corfu-auto nil)))

  :bind

  (:map corfu-map
        ("TAB" . corfu-complete)
        ([tab] . corfu-complete)
        ;; Don't steal these keybindings
        ("RET" . nil)))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; Corfu history

(use-package corfu-history :ensure nil

  :config

  (eon-add-to-list* 'savehist-additional-variables 'corfu-history)

  ;; History duplicates are globally removed by the `eon' module. Keep
  ;; duplicates in Corfu's history to preserve ranking of candidates by
  ;; frequency for its fallback sorter.
  (defun eon-corfu-history-keep-duplicates (function history &rest arguments)
    "Keep repeated Corfu selections without changing other histories."
    (let ((history-delete-duplicates
           (unless (eq history 'corfu-history) history-delete-duplicates)))
      (apply function history arguments)))

  (advice-add 'add-to-history :around #'eon-corfu-history-keep-duplicates)

  :hook

  (corfu-mode . corfu-history-mode))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; Corfu echo area

;; Show candidate autodoc in the echo area; less intrusive than the popup info.
(use-package corfu-echo :ensure nil
  :custom
  (corfu-echo-delay '(0.5 . 0.2))
  :hook
  (corfu-mode . corfu-echo-mode))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; Corfu popup info

;; To display documentation in a popup only via "M-h" on demand, it's initial
;; timer is set to 60 seconds.
(use-package corfu-popupinfo :ensure nil
  :custom
  (corfu-popupinfo-delay '(60.0 . 0.1))
  (corfu-popupinfo-max-height 10)
  :hook
  (corfu-mode . corfu-popupinfo-mode))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; Corfu indexed mode

;; While the Corfu popup is open, enter the displayed number as a numeric prefix
;; argument, then press Tab; e.g. "M-3 TAB" to select the second candidate.
(use-package corfu-indexed-mode :ensure nil
  :hook
  (corfu-mode . corfu-indexed-mode))

;; _____________________________________________________________________________
(provide 'eon-corfu)
;;; eon-corfu.el ends here
