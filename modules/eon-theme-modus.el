;;; eon-theme-modus.el --- Modus themes with contrast adjustments -*- lexical-binding: t; no-byte-compile: t; -*-

;; Version: 2.1.0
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
;; The Modus themes are highly customizable and designed to meet the WCAG AAA
;; standard for contrast between foreground and background colors.
;;
;; In darker environments, the high contrast can make text uncomfortably bright.
;; To reduce the glare, `eon-theme-modus-adjust-colors-mode' dims the dark Modus
;; variants in the perceptually uniform OKLab color space. The adjusted colors
;; may no longer meet the original contrast standard.
;;
;; The mode is off by default. To enable it globally:
;;
;;    (with-eval-after-load 'eon-theme-modus
;;      (eon-theme-modus-adjust-colors-mode 1))
;;
;; You can adjust lightness and chroma independently. Here are the defaults:
;;
;;    (setopt eon-theme-modus-lightness-factor 0.85
;;            eon-theme-modus-chroma-factor 0.95)
;;
;; You can experiment with both settings interactively using
;; "M-x eon-theme-modus-set-lightness" and "M-x eon-theme-modus-set-chroma".
;; With the mode off, these commands still adjust the current dark Modus theme,
;; but the effect lasts only until you reload the theme.
;;
;; The mode doesn't dim the main background (`bg-main'). You can set it for
;; each theme with `eon-theme-modus-background-colors'. Themes you leave out
;; keep their original background.
;;
;; Light variants:
;; 'modus-operandi
;; 'modus-operandi-tinted
;; 'modus-operandi-deuteranopia
;; 'modus-operandi-tritanopia
;;
;; Dark variants (tweakable with `eon-theme-modus-adjust-colors-mode'):
;; 'modus-vivendi
;; 'modus-vivendi-tinted
;; 'modus-vivendi-deuteranopia
;; 'modus-vivendi-tritanopia
;;
;; Here's how to choose the theme variants and enable the adjustments in
;; `eon-personal.el' or `init.el' after the module has loaded:
;;
;;    (with-eval-after-load 'eon-theme-modus
;;      (eon-theme-modus-adjust-colors-mode 1))
;;
;;    (setopt eon-theme-light 'modus-operandi-tinted
;;            eon-theme-dark 'modus-vivendi-tinted
;;            eon-theme-variant-default 'light)
;;    (eon-theme-adapt)
;;
;; `eon-theme-adapt' follows your desktop's light or dark appearance. If it
;; can't determine the desktop preference, it uses `eon-theme-variant-default'.
;;
;; This module uses the separately distributed `modus-themes' package instead
;; of the version bundled with Emacs.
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

;; TODO Decide what, or if there should be done anything with the light Modus
;; theme variants. Foreground glare is not an issue, because the backgrounds are
;; light; and the high contrast is beneficial in bright daylight. However, there
;; might be a preference to lower the contrast for the light variants too, or at
;; least a less bright background for someone who prefers a light theme in a
;; dark environment.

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
    (pcase option
      ('eon-theme-modus-hue-shift
       (unless (or (integerp value)
                   (and (floatp value) (< (abs value) 1.0e+INF)))
         (user-error "Hue shift must be a finite number of degrees")))
      ((or 'eon-theme-modus-lightness-factor 'eon-theme-modus-chroma-factor)
       (unless (and (numberp value) (<= 0 value 1))
         (user-error "%s must be a number between 0 and 1" option))))
    (unless (equal value (default-value option))
      (set-default option value)
      (when (assq 'user (get option 'theme-value))
        (custom-push-theme 'theme-value option 'user 'set (custom-quote value)))
      (when eon-theme-modus-adjust-colors-mode
        (eon-theme-modus--reload-dark))))

  (defcustom eon-theme-modus-lightness-factor 0.85
    "Fraction of the original OKLab lightness to retain, from 0 to 1.
 A value of 1 keeps the original lightness."
    :group 'eon-theme-modus
    :type 'number
    :initialize #'custom-initialize-default
    :set #'eon-theme-modus--set-adjustment)

  (defcustom eon-theme-modus-chroma-factor 0.95
    "Fraction of the original OKLCH chroma to retain, from 0 to 1.
Zero produces grayscale. At 1, only colors outside sRGB lose chroma."
    :group 'eon-theme-modus
    :type 'number
    :initialize #'custom-initialize-default
    :set #'eon-theme-modus--set-adjustment)

  (defcustom eon-theme-modus-hue-shift 0
    "Rotate the original hues of dark Modus themes by this many degrees.
Use negative values to rotate backwards or zero to keep the original hues.
Rotation also changes the colors used for errors, warnings and diffs,
therefore you might want to rotate only by a small angle."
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

  (defun eon-theme-modus-set-lightness (factor)
    "Set the lightness FACTOR for dark Modus themes."
    (interactive (list (read-number "Lightness factor (0–1): "
                                    eon-theme-modus-lightness-factor)))
    (setopt eon-theme-modus-lightness-factor factor)
    (eon-theme-modus--adjust-once))

  (defun eon-theme-modus-set-chroma (factor)
    "Set the chroma FACTOR for dark Modus themes."
    (interactive (list (read-number "Chroma factor (0–1): "
                                    eon-theme-modus-chroma-factor)))
    (setopt eon-theme-modus-chroma-factor factor)
    (eon-theme-modus--adjust-once))

  (defun eon-theme-modus-shift-hue (degrees)
    "Rotate dark Modus colors by DEGREES relative to the original palette."
    (interactive (list (read-number "Hue shift (degrees): "
                                    eon-theme-modus-hue-shift)))
    (setopt eon-theme-modus-hue-shift degrees)
    (eon-theme-modus--adjust-once))

  (defcustom eon-theme-modus-background-colors
    '((modus-vivendi              . "#101010")
      (modus-vivendi-tinted       . "#0d0e1c")
      (modus-vivendi-deuteranopia . "#101010")
      (modus-vivendi-tritanopia   . "#101010"))
    "Main background colors by theme. Omitted themes keep their background."
    :group 'eon-theme-modus
    :type '(alist :key-type symbol :value-type color)
    :initialize #'custom-initialize-default
    :set #'eon-theme-modus--set-adjustment)

  (defun eon-modus--srgb (lightness a b)
    "Convert OKLab LIGHTNESS, A and B to sRGB, reducing chroma as needed."
    (cl-labels ((rgb-at (scale)
                  (let ((rgb (mapcar (lambda (v) (round (* 255 v)))
                                     (color-oklab-to-srgb
                                      lightness (* scale a) (* scale b)))))
                    (when (seq-every-p (lambda (v) (<= 0 v 255)) rgb)
                      rgb))))
      (let ((rgb (rgb-at 1.0)))
        (unless rgb
          (let ((low 0.0) (high 1.0))
            (dotimes (_ 12)
              (let* ((scale (/ (+ low high) 2.0))
                     (candidate (rgb-at scale)))
                (if candidate
                    (setq low scale rgb candidate)
                  (setq high scale))))))
        (apply #'format "#%02x%02x%02x" (or rgb (rgb-at 0.0))))))

  (defun eon-modus--adjust-color (color lightness cosine sine)
    "Scale COLOR's OKLab lightness by LIGHTNESS.
COSINE and SINE are the hue rotation scaled by the chroma factor."
    (pcase-let* ((rgb (color-values-from-color-spec color))
                 (`(,l ,a ,b) (apply #'color-srgb-to-oklab
                                     (mapcar (lambda (v) (/ v 65535.0)) rgb)))
                 (level (* l lightness)))
      (if (or (apply #'= rgb) (and (zerop cosine) (zerop sine)))
          (let ((gray (round (* 255 (cadr (color-oklab-to-srgb level 0 0))))))
            (format "#%02x%02x%02x" gray gray gray))
        (eon-modus--srgb level (- (* a cosine) (* b sine))
                         (+ (* a sine) (* b cosine))))))

  (defun eon-modus-adjust-palette (palette lightness chroma degrees
                                           &optional background)
    "Scale LIGHTNESS and CHROMA and rotate PALETTE's hues by DEGREES.
Keep symbolic mappings and use BACKGROUND or the original main background."
    (let* ((angle (degrees-to-radians (mod degrees 360)))
           (cosine (* chroma (cos angle)))
           (sine (* chroma (sin angle))))
      (mapcar
       (pcase-lambda (`(,name ,value))
         (list name
               (cond ((eq name 'bg-main) (or background value))
                     ((stringp value)
                      (eon-modus--adjust-color value lightness cosine sine))
                     (t value))))
       palette)))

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
              (eon-modus-adjust-palette
               (symbol-value core)
               eon-theme-modus-lightness-factor
               eon-theme-modus-chroma-factor
               eon-theme-modus-hue-shift
               (alist-get theme eon-theme-modus-background-colors)))
         `(,theme modus-themes ,description dark ,adjusted ,@rest)))
      (_ args)))

  (define-minor-mode eon-theme-modus-adjust-colors-mode
    "Automatically adjust colors when loading a dark Modus theme.
Turning the mode off restores the active theme's original palette.
With the mode off, `eon-theme-modus-set-lightness',
`eon-theme-modus-set-chroma' and `eon-theme-modus-shift-hue' still apply
until the next theme load."
    :group 'eon-theme-modus
    :global t
    :init-value nil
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
