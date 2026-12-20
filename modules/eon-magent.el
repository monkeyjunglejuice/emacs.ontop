;;; eon-magent.el --- Coding harness in Emacs, powered by Gptel -*- lexical-binding: t; no-byte-compile: t; -*-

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
;; An Emacs Lisp AI coding agent with multi-agent architecture, permission-based
;; tool access, and LLM integration via Gptel. It uses `agent-shell' as its
;; frontend.
;;
;; Source: <https://github.com/Jamie-Cui/magent>
;; 
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon eon-ai eon-gptel eon-agent-shell))

;; _____________________________________________________________________________
;;; MAGENT
;; <https://github.com/Jamie-Cui/magent>

(use-package magent :ensure t

  :config

  (magent-agent-shell-ensure-config)

  :bind

  (:map ctl-z-a-map
        ("A" . magent-start)))

;; _____________________________________________________________________________
(provide 'eon-magent)
;;; eon-magent.el ends here
