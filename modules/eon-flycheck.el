;;; eon-flycheck.el --- Syntax check; alternative to Flymake -*- lexical-binding: t; no-byte-compile: t; -*-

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
;; Alternative for the built-in Flymake
;;
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon))

;; _____________________________________________________________________________
;;; SYNTAX CHECKER / LINTER
;; <https://www.flycheck.org/en/latest/>

(use-package flycheck :ensure t

  :preface

  (defun eon-flycheck--enabling-p (cur arg)
    "Return non-nil if the mode should enable given CUR and ARG.
CUR is the current mode state (non-nil means enabled).
ARG follows the calling convention of `define-minor-mode'."
    (pcase arg
      ('toggle (not cur))
      ((pred integerp) (> arg 0))
      (_ t)))

  (defun eon-flycheck--prefer (orig &optional arg)
    "Call ORIG with ARG, then prefer automatically enabled Flycheck.
ORIG is the advised `flycheck-mode'. ARG is the prefix arg.
Disable Flymake only after Flycheck has enabled successfully."
    (let ((automatic (not (called-interactively-p 'interactive))))
      (prog1 (funcall orig arg)
        (when (and automatic
                   (bound-and-true-p flycheck-mode)
                   (bound-and-true-p flymake-mode))
          (flymake-mode -1)))))

  (defun eon-flymake--yield (orig &optional arg)
    "Make Flymake yield to Flycheck on auto-enable.
ORIG is the advised `flymake-mode'. ARG is the prefix arg.
If enabling non-interactively while Flycheck is on, skip enabling."
    (if (and (not (called-interactively-p 'interactive))
             (eon-flycheck--enabling-p
              (bound-and-true-p flymake-mode) arg)
             (bound-and-true-p flycheck-mode))
        nil
      (funcall orig arg)))

  (defun eon-flycheck-elisp-maybe ()
    "Conditionally enable `flycheck-mode' for Emacs Lisp.
Don't enable in:
- buffers without a file, e.g. created by `pp-eval-last-sexp';
- `lisp-interaction-mode', e.g. the *scratch* buffer."
    (when (and buffer-file-name
               (not (derived-mode-p 'lisp-interaction-mode)))
      (flycheck-mode 1)))

  :commands flycheck-mode

  :init

  (advice-add 'flycheck-mode :around #'eon-flycheck--prefer)
  (with-eval-after-load 'flymake
    (advice-add 'flymake-mode :around #'eon-flymake--yield))

  :hook

  (emacs-lisp-mode . eon-flycheck-elisp-maybe))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; - Use Eglot with Flycheck rather than Flymake
;; <https://github.com/flycheck/flycheck-eglot>

(use-package flycheck-eglot :ensure t
  :after eglot
  :custom
  (flycheck-eglot-exclusive nil)
  :config
  (global-flycheck-eglot-mode 1))

;; _____________________________________________________________________________
(provide 'eon-flycheck)
;;; eon-flycheck.el ends here
