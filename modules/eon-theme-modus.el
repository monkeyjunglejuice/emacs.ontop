;;; eon-theme-modus.el --- Tweaks for the Modus themes -*- lexical-binding: t; no-byte-compile: t; -*-

;; Version: 2.0.1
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
;; The Modus themes provide a collection of highly accessible, extensive, and
;; fully customisable themes, conforming with the highest standard for colour
;; contrast between background and foreground values (WCAG AAA).
;;
;; The ultra high contrast mave has its downsides for certain surroundings, so
;; this module provides some tweaks to reduce the glare.
;;
;; Light variants:
;; 'modus-operandi
;; 'modus-operandi-tinted
;; 'modus-operandi-deuteranopia
;; 'modus-operandi-tritanopia
;;
;; Dark variants:
;; 'modus-vivendi
;; 'modus-vivendi-tinted
;; 'modus-vivendi-deuteranopia
;; 'modus-vivendi-tritanopia
;;
;; Example how to set the theme variants and apply the tweaks in your
;; eon-personal.el or init.el:
;;
;; (setopt eon-theme-light 'modus-operandi-tinted
;;         eon-theme-dark 'modus-vivendi-tinted
;;         eon-theme-variant-default 'light)
;;
;; (eon-theme-adapt)
;;
;; Manual: <https://protesilaos.com/emacs/modus-themes>
;; Changelog: <https://protesilaos.com/emacs/modus-themes-changelog>
;; Source: <https://github.com/protesilaos/modus-themes>
;;
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon))

;; _____________________________________________________________________________
;;; MODUS THEMES

;; TODO Decide what to do, or if there should be done anything with the light
;; Modus theme variants. Glare is not an issue, because the backgrounds are
;; light; and the high contrast is beneficial in bright daylight. However, there
;; might be a preference to lower the contrast for the light variants too.

(use-package modus-themes :ensure t
  :init

  (defgroup eon-theme-modus nil
    "Tweaking the Modus themes."
    :group 'eon)

  (defun eon-theme-modus--reload-dark ()
    "Reload the current theme if it's a dark Modus theme."
    (let ((theme (car custom-enabled-themes)))
      (when (memq theme (modus-themes-filter-by-background-mode
                         modus-themes-items 'dark))
        (load-theme theme t))))

  (defun eon-theme-modus--set-adjustment (option value)
    "Set OPTION to VALUE and refresh the active dark Modus theme."
    (unless (and (numberp value) (<= 0 value 1))
      (user-error "%s must be a number between 0 and 1" option))
    (unless (equal value (default-value option))
      (set-default option value)
      (when (assq 'user (get option 'theme-value))
        (custom-push-theme 'theme-value option 'user 'set value))
      (when eon-theme-modus-adjust-colors-mode
        (eon-theme-modus--reload-dark))))

  (defcustom eon-theme-modus-dim-factor 0.75
    "Brightness factor for dark Modus themes, from 0 to 1.
Lower values make colors darker. A value of 1 leaves them undimmed."
    :group 'eon-theme-modus
    :type 'number
    :initialize #'custom-initialize-default
    :set #'eon-theme-modus--set-adjustment)

  (defcustom eon-theme-modus-chroma-retention 0.50
    "Lower: less chroma preservation; higher: preserve more chroma.
0.00  Faithful, uniformly dimmed original palette
0.25  Slightly richer colors without much additional contrast loss
0.50  More pronounced syntax coloration
0.75  Strongly saturated colors
1.00  Maximum chroma compensation within RGB limits."
    :group 'eon-theme-modus
    :type 'number
    :initialize #'custom-initialize-default
    :set #'eon-theme-modus--set-adjustment)

  (defun eon-theme-modus--adjust-once ()
    "Apply the current settings once when automatic adjustment is off."
    (unless eon-theme-modus-adjust-colors-mode
      (unwind-protect
          (progn
            (advice-add 'modus-themes-theme :filter-args
                        #'eon-theme-modus--adjust-palette)
            (eon-theme-modus--reload-dark))
        (advice-remove 'modus-themes-theme #'eon-theme-modus--adjust-palette))))

  (defun eon-theme-modus-dim-colors (factor)
    "Set the dimming FACTOR for dark Modus themes and apply it immediately."
    (interactive (list (read-number "Dimming factor (0–1): "
                                    eon-theme-modus-dim-factor)))
    (setopt eon-theme-modus-dim-factor factor)
    (eon-theme-modus--adjust-once))

  (defun eon-theme-modus-set-chroma (retention)
    "Set chroma RETENTION for dark Modus themes and apply it immediately."
    (interactive (list (read-number "Chroma retention (0–1): "
                                    eon-theme-modus-chroma-retention)))
    (setopt eon-theme-modus-chroma-retention retention)
    (eon-theme-modus--adjust-once))

  (defcustom eon-theme-modus-background-colors
    '((modus-vivendi              . "#101010")
      (modus-vivendi-tinted       . "#0d0e1c")
      (modus-vivendi-deuteranopia . "#101010")
      (modus-vivendi-tritanopia   . "#101010"))
    "Main background colors by theme. Omitted themes keep their background."
    :group 'eon-theme-modus
    :type '(alist :key-type symbol :value-type color))

  (defun eon-modus--dim-color (value factor retention)
    "Dim RGB VALUE by FACTOR while restoring RETENTION of lost chroma."
    ;; Parse RGB values independently of the selected frame to avoid
    ;; display-dependent color approximation during Emacs startup.
    (let* ((rgb (mapcar (lambda (component)
                          (/ component 65535.0))
                        (color-values-from-color-spec value)))
           (peak (apply #'max rgb))
           (chroma (- peak (apply #'min rgb)))
           (dimmed-peak (* peak factor))
           ;; Restore chroma within the available RGB range,
           ;; preserving neutral colors and avoiding clipping.
           (chroma-factor
            (if (zerop chroma)
                factor
              (min (+ factor (* retention (- 1.0 factor)))
                   (/ dimmed-peak chroma)))))
      (apply #'color-rgb-to-hex
             (append
              (mapcar (lambda (component)
                        (- dimmed-peak (* chroma-factor (- peak component))))
                      rgb)
              '(2)))))

  (defun eon-modus-dim-chroma-palette (palette factor retention
                                               &optional background)
    "Return PALETTE dimmed by FACTOR with chroma RETENTION from 0 to 1.
Keep symbolic mappings and use BACKGROUND or the original main background."
    (mapcar
     (pcase-lambda (`(,name ,value))
       (list name
             (cond ((eq name 'bg-main) (or background value))
                   ((stringp value)
                    (eon-modus--dim-color value factor retention))
                   (t value))))
     palette))

  :config

  (unless (equal (feature-file 'modus-themes) (locate-library "modus-themes"))
    (load "modus-themes"))

  (defun eon-theme-modus--adjust-palette (args)
    "Give dark Modus themes in ARGS a separate, adjusted core palette.
Modus reads the palette symbol both when building faces and afterwards."
    (pcase args
      (`(,theme modus-themes ,description dark ,core . ,rest)
       (let ((adjusted (make-symbol (format "eon-%s-palette" theme))))
         (set adjusted
              (eon-modus-dim-chroma-palette
               (symbol-value core)
               eon-theme-modus-dim-factor
               eon-theme-modus-chroma-retention
               (alist-get theme eon-theme-modus-background-colors)))
         `(,theme modus-themes ,description dark ,adjusted ,@rest)))
      (_ args)))

  (define-minor-mode eon-theme-modus-adjust-colors-mode
    "Automatically adjust colors when loading a dark Modus theme.
Turning the mode off restores the active theme's original palette.
With the mode off, `eon-theme-modus-dim-colors' and
`eon-theme-modus-set-chroma' still apply until the next theme load."
    :group 'eon-theme-modus
    :global t
    :init-value t
    :set (lambda (mode enabled)
           (unless (eq enabled (default-value mode))
             (custom-set-minor-mode mode enabled)))
    (when (assq 'user (get 'eon-theme-modus-adjust-colors-mode 'theme-value))
      (customize-mark-as-set 'eon-theme-modus-adjust-colors-mode))
    (if eon-theme-modus-adjust-colors-mode
        (advice-add 'modus-themes-theme :filter-args
                    #'eon-theme-modus--adjust-palette)
      (advice-remove 'modus-themes-theme #'eon-theme-modus--adjust-palette))
    (eon-theme-modus--reload-dark))

  (when eon-theme-modus-adjust-colors-mode
    (eon-theme-modus-adjust-colors-mode 1)))

;; _____________________________________________________________________________
(provide 'eon-theme-modus)
;;; eon-theme-modus.el ends here
