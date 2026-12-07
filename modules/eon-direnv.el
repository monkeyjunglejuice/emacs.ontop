;;; eon-direnv.el --- Buffer-local Direnv integration -*- lexical-binding: t; no-byte-compile: t; -*-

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
;;
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon))

;; _____________________________________________________________________________
;;; ENVRC
;; <https://github.com/purcell/exec-path-from-shell>
;; <https://direnv.net>

(use-package envrc :ensure t

  :hook

  (after-init . envrc-global-mode))

;; _____________________________________________________________________________
(provide 'eon-direnv)
;;; eon-direnv.el ends here
