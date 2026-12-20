;;; eon-gptel-provider-chatgpt.el --- Gptel preset for ChatGPT provider -*- lexical-binding: t; no-byte-compile: t; -*-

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
;; This helper module registers ChatGPT as a provider backend for Gptel.
;; ChatGPT Plus or Pro subscription needed (this is different from OpenAI API).
;; Authenticate via "M-x gptel-openai-oauth-login".
;;
;; - Documentation: <https://github.com/karthink/gptel#openai-chatgpt-pluspro-subscription>
;; 
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon-gptel))

;; _____________________________________________________________________________
;;; CHATGPT BACKEND

(use-package gptel-openai-oauth :ensure nil
  :after gptel

  :config

  (defun eon-gptel-provider-chatgpt-setup ()
    "Setup ChatGPT subscription as a provider backend for `gptel'."
    (interactive)
    (gptel-make-openai-oauth "ChatGPT"))

  (eon-gptel-provider-chatgpt-setup))

;; _____________________________________________________________________________
(provide 'eon-gptel-provider-chatgpt)
;;; eon-gptel-provider-chatgpt.el ends here
