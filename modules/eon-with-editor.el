;;; eon-with-editor.el --- Use Emacsclient as the $EDITOR of child processes -*- lexical-binding: t; no-byte-compile: t; -*-

;; Version: 2.2.0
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
;; Set Emacsclient as the $EDITOR for shell commands, Term/ANSI-Term, Eshell
;; and terminal emulators within Emacs.
;;
;; Documentation: <https://doc.emacsen.de/with-editor>
;; Source: <https://github.com/magit/with-editor>
;;
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon))

;; _____________________________________________________________________________
;;; WITH-EDITOR

(use-package with-editor :ensure t

  :config

  ;; Automatically export $EDITOR making sure the executed command uses the
  ;; current Emacs instance as “the editor”.
  (shell-command-with-editor-mode)

  ;; Cosmetics - remove the duplicate prompt from `shell' buffers
  (defun eon-with-editor-export-editor-shell ()
    "Export `$EDITOR' and replace With-Editor's output with a fresh prompt."
    (with-editor-export-editor)
    (when-let* ((process (get-buffer-process (current-buffer))))
      (let ((inhibit-read-only t))
        (delete-region (point-min) (process-mark process)))
      (comint-simple-send process "")))

  ;; Cosmetics - remove the with-editor output from `term' buffers
  (defun eon-with-editor-export-editor-term ()
    "Export `$EDITOR' and clear With-Editor's setup from Term."
    (with-editor-export-editor)
    (term-send-invisible "clear"))

  :hook

  (eshell-mode . with-editor-export-editor)
  (shell-mode . eon-with-editor-export-editor-shell)
  (term-exec . eon-with-editor-export-editor-term))

;; _____________________________________________________________________________
(provide 'eon-with-editor)
;;; eon-with-editor.el ends here
