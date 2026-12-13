;;; eon-embark.el --- Minibuffer actions and context menu -*- lexical-binding: t; no-byte-compile: t; -*-

;; Version: 2.0.2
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
;;; EMBARK
;; <https://github.com/oantolin/embark>
;; <https://github.com/oantolin/embark/wiki>

(use-package embark :ensure t

  :init

  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)

  :config

  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none))))

  :bind

  ("C-."   . embark-act)
  ("C-;"   . embark-dwim)
  ("C-h B" . embark-bindings))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; VERTICO INTEGRATION

(with-eval-after-load 'eon-vertico

  (use-package embark :ensure t
    :after vertico

    :config

    (defun eon-embark-live-vertico ()
      "Shrink Vertico minibuffer when `embark-live' is active."
      (and-let* ((win (active-minibuffer-window))
                 (_   (string-prefix-p "*Embark Live" (buffer-name))))
        (with-selected-window win
          (when (and (bound-and-true-p vertico--input)
                     (fboundp 'vertico-multiform-unobtrusive))
            (vertico-multiform-unobtrusive)))))
    
    :hook

    (embark-collect-mode . eon-embark-live-vertico)))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; CONSULT INTEGRATION

(with-eval-after-load 'eon-consult

  (use-package embark-consult :ensure t
    :after consult

    :hook

    (embark-collect-mode . consult-preview-at-point-mode)))

;; _____________________________________________________________________________
(provide 'eon-embark)
;;; eon-embark.el ends here
