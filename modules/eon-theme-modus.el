;;; eon-theme-modus.el --- Tweaks for the built-in Modus themes -*- lexical-binding: t; no-byte-compile: t; -*-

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
;; The Modus themes provide a collection of highly accessible, extensive, and
;; fully customisable themes, conforming with the highest standard for colour
;; contrast between background and foreground values (WCAG AAA).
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
;; The ultra high contrast mave has its downsides for certain surroundings, so
;; this module provides some tweaks to reduce the glare.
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

;; TODO Set the FACTOR for the currently active modus theme interactively via
;; `eon-theme-modus-dim-colors' to the default FACTOR value, specified in the
;; custom variable `eon-theme-modus-dim-factor'. The command reloads the
;; currently active Modus theme for the adjustment to take effect. The defcustom
;; includes a setter who does that.

;; TODO Set the RETENTION for the currently active modus theme interactively via
;; `eon-theme-modus-set-chroma' to the default RETENTION value, specified in the
;; custom variable `eon-theme-modus-chroma-retention'. The command reloads the
;; curently active Modus theme for the adjustment to take effect. The defcustom
;; includes a setter who does that.

;; TODO The modus theme overrides/settings from `modules/eon.el' don't get
;; picked up. Cleanly applying the settings has probably something to do with
;; the loading order. The variable with the overrides/settings is
;; `modus-themes-common-palette-overrides'.

;; TODO Integration with the theme switcher in `eon.el': Probably enable/disable
;; the tweaks with a global minor and the `eon-theme-dark-pre-load-hook' and
;; `eon-theme-light-pre-load-hook' since the overrides must happen before the
;; theme loads. Minor mode name: `eon-theme-modus-adjust-colors-mode'. The
;; interactive commands `eon-theme-modus-dim-colors' and
;; `eon-theme-modus-set-chroma' must be available wether the mode is enabled or
;; not.

;; TODO The main background color(s) `bg-main' should be set explicitly for each
;; Modus theme variant, because slightly different colors could make sense for
;; each theme variant. Therefore we'll need a custom variable with an alist that
;; holds the theme names as the keys, and the hex background color values. But
;; there's a problem: the Modus themes use various background colors for
;; different cases, e.g. Org mode sourche code boxes, diffs and so on.
;; Specifying all of these alternative background colors is impractical; so
;; they should be adjusted dynamically, in relation to the manually specified
;; main background color and the dimmed foreground colors.
;; `eon-modus-dim-chroma-palette' dims and adjusts chroma for the whole color
;; palette, so we'll need to split that up and do it selectively

;; TODO Needs to work with the built-in Modus themes; but if the Modus themes
;; are installed separately, it must work transparently with the separately
;; installed Modus themes.

;; TODO Decide what to do, or if there should be done anything with the light
;; Modus theme variants. Glare is not an issue, because the backgrounds are
;; light; and the high contrast is beneficial in bright daylight. However, there
;; might be a preference to lower the contrast for the light variants too.

(use-package emacs
  
  :init

  (defgroup eon-theme-modus nil
    "Tweaking the Modus themes."
    :group 'eon)

  (defcustom eon-theme-modus-dim-factor 0.75
    "The lower the factor, the darker."
    :group 'eon-theme-modus)

  (defcustom eon-theme-modus-chroma-retention 0.90
    "Lower: less chroma preservation; higher: preserve more chroma.
0.00  Uniform dimming without chroma compensation
0.25  Subtle chroma compensation
0.50  Moderate chroma compensation
0.75  Substantial chroma preservation
1.00  Maximum possible chroma preservation."
    :group 'eon-theme-modus)

  (defcustom eon-theme-modus-background-colors
    '((modus-operandi              . "#aaaaaa")
      (modus-operandi-tinted       . "#bbbbbb")
      (modus-operandi-deuteranopia . "#cccccc")
      (modus-operandi-tritanopia   . "#dddddd")
      (modus-vivendi               . "#eeeeee")
      (modus-vivendi-tinted        . "#ffffff")
      (modus-vivendi-deuteranopia  . "#000000")
      (modus-vivendi-tritanopia    . "#111111"))
    "Less contrasting `bg-main' for all Modus theme variants."
    :group 'eon-theme-modus)

  ;; The version of the Modus themes that is included in Emacs cannot use the
  ;; standard `require' that `use-package' calls internally. This is because the
  ;; built-in themes are not included in the `load-path'. The `require-theme'
  ;; function must be used instead.
  (require-theme 'modus-themes)

  (defun eon-modus-dim-chroma-palette (palette factor retention)
    "Dim RGB colors in PALETTE by FACTOR while preserving chroma.
RETENTION controls how much lost RGB chroma is restored, from 0 to 1.
Return palette overrides without changing semantic mappings.

Chroma retention:
0.00  Uniform dimming without chroma compensation
0.25  Subtle chroma compensation
0.50  Moderate chroma compensation
0.75  Substantial chroma preservation
1.00  Maximum possible chroma preservation."
    (mapcar
     (pcase-lambda (`(,name ,value))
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
         (list name
               (apply #'color-rgb-to-hex
                      (append
                       (mapcar
                        (lambda (component)
                          (- dimmed-peak
                             (* chroma-factor (- peak component))))
                        rgb)
                       '(2))))))
     ;; Transform concrete RGB values only, leaving semantic color
     ;; mappings and special symbolic values untouched.
     (seq-filter (lambda (entry) (stringp (cadr entry)))
                 palette)))

  :config

  ;; All customizations must be evaluated before loading the theme.
  ;; Reload the theme for new customizations to take effect.

  ;; TEMP Placeholders for now

  (setopt modus-vivendi-palette-overrides
          `((bg-main "#101010")
            ,@(eon-modus-dim-chroma-palette
               modus-themes-vivendi-palette 0.75 0.90)))

  (setopt modus-vivendi-deuteranopia-palette-overrides
          `((bg-main "#101010")
            ,@(eon-modus-dim-chroma-palette
               modus-themes-vivendi-deuteranopia-palette 0.75 0.90)))

  (setopt modus-vivendi-tritanopia-palette-overrides
          `((bg-main "#101010")
            ,@(eon-modus-dim-chroma-palette
               modus-themes-vivendi-tritanopia-palette 0.75 0.90)))

  (setopt modus-vivendi-tinted-palette-overrides
          `((bg-main "#0d0e1c")
            ,@(eon-modus-dim-chroma-palette
               modus-themes-vivendi-tinted-palette 0.75 0.90))))

;; _____________________________________________________________________________
(provide 'eon-theme-modus)
;;; eon-theme-modus.el ends here
