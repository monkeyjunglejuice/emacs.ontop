;;; eon-gptel-provider-llama.el --- Gptel preset for Llama.cpp provider -*- lexical-binding: t; no-byte-compile: t; -*-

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
;; This helper module registers Llama.cpp as a provider backend for Gptel.
;;
;; - Documentation: <https://github.com/karthink/gptel#other-llm-backends>
;; - Llama.cpp website: <https://github.com/ggml-org/llama.cpp>
;;
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon-gptel))

;; _____________________________________________________________________________
;;; LLAMA.CPP BACKEND

(defcustom eon-gptel-provider-llama-api-base-url
  "http://localhost:9931"
  "Base URL of the Llama.cpp OpenAI-compatible API.
The URL is the prefix preceding the `/v1' API path."
  :type 'string
  :group 'eon-ai)

(use-package gptel-openai :ensure nil
  :after gptel

  :config

  (defun eon-gptel-provider-llama-setup ()
    "Setup Llama.cpp as a provider backend for `gptel'.
Uses the wrapper `eon-gptel-make-openai-compatible' around
`gptel-make-openai' to pass the required parameters `:stream',
`:protocol', `:host' and `:models'."
    (interactive)
    (eon-gptel-make-openai-compatible
     "Llama.cpp"
     eon-gptel-provider-llama-api-base-url))

  (eon-gptel-provider-llama-setup))

;; _____________________________________________________________________________
(provide 'eon-gptel-provider-llama)
;;; eon-gptel-provider-llama.el ends here
