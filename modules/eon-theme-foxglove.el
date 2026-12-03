;;; eon-theme-foxglove.el --- Paper-like themes with subtle colors -*- lexical-binding: t; no-byte-compile: t; -*-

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
;; Foxglove Themes is a family of subtle, academic journal-inspired themes for
;; Emacs. It's built on Modus themes and designed to stay legible on e-ink
;; displays.
;;
;; Foxglove uses color sparingly. Text modes use a near-black body color and
;; three greys, while prog modes have just enough color to be useful. Every
;; color also differs in lightness, weight or slant, so it's clear what each
;; face represents even when the color is gone.
;;
;; Foxglove comes in 6 flavors:
;;
;; 'foxglove
;; 'foxglove-dark
;; - The main themes, on Linen, a near-neutral paper.
;;
;; 'foxglove-vellum
;; 'foxglove-vellum-dark
;; - The same inks on Vellum, a warmer paper.
;;
;; 'foxglove-mono
;; 'foxglove-mono-dark
;; - No color at all, only exact greys, for e-ink displays.
;;
;; Example how to set the theme flavors in your init.el:
;;
;; (setopt eon-theme-light 'foxglove
;;         eon-theme-dark 'foxglove-dark
;;         eon-theme-variant-default 'light)
;;
;; (eon-theme-load-default)
;;
;; Website: <https://gitlab.com/vegasharmon/foxglove-themes>
;;
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon))

;; _____________________________________________________________________________
;;; FOXGLOVE THEMES

(use-package foxglove-themes
  :vc (:url "https://gitlab.com/vegasharmon/foxglove-themes"
            :rev :newest))

;; _____________________________________________________________________________
(provide 'eon-theme-foxglove)
;;; eon-theme-foxglove.el ends here
