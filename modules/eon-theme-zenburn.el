;;; eon-theme-zenburn.el --- Muted, low-contrast theme -*- lexical-binding: t; no-byte-compile: t; -*-

;; Version: 2.0.0
;; URL: https://github.com/monkeyjunglejuice/emacs.ontop
;; Package-Requires: ((emacs "30.1")
;;                    (use-package "2.4.6"))
;; Keywords: eon config convenience themes
;; Author: Dan Dee <monkeyjunglejuice@pm.me>
;; Maintainer: Dan Dee <monkeyjunglejuice@pm.me>
;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Copyright (C) 2021-2026 Dan Dee

;;; Commentary:
;;
;; Zenburn for Emacs is a low-contrast color theme designed to reduce eye strain
;; during extended coding sessions. This direct port of the popular Vim theme
;; provides a carefully crafted color palette with muted tones that work
;; harmoniously across Emacs interfaces and syntax highlighting.
;;
;; It comes in 3 variants:
;;
;; 'zenburn
;; 'zenburn-high-contrast
;; 'zenburn-light
;;
;; Example how to set the theme variants in your init.el:
;;
;; (setopt eon-theme-light 'zenburn-light
;;         eon-theme-dark 'zenburn
;;         eon-theme-variant-default 'light)
;;
;; (eon-theme-load-default)
;;
;; Source: <https://github.com/bbatsov/zenburn-emacs>
;;
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon))

;; _____________________________________________________________________________
;;; ZENBURN THEME

(use-package zenburn-theme :ensure t)

;; _____________________________________________________________________________
(provide 'eon-theme-zenburn)
;;; eon-theme-zenburn.el ends here
