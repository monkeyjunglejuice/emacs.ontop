;;; eon-pdftools.el --- Sophisticated PDF tool suite -*- lexical-binding: t; no-byte-compile: t; -*-

;; Version: 2.0.2
;; URL: https://github.com/monkeyjunglejuice/emacs.ontop
;; Package-Requires: ((emacs "30.1")
;;                    (use-package "2.4.6"))
;; Keywords: eon config convenience tools
;; Author: Dan Dee <monkeyjunglejuice@pm.me>
;; Maintainer: Dan Dee <monkeyjunglejuice@pm.me>
;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Copyright (C) 2021-2026 Dan Dee

;;; Commentary:
;;
;; PDF Tools detects whether the epdfinfo server is available and offers
;; to build it when necessary.
;;
;; On NixOS and nix-darwin, automatic compilation may fail. To provide
;; epdfinfo through Nix instead, add the following expression to
;; `environment.systemPackages' in your configuration.nix:
;;
;; # PDF Tools native server
;; (pkgs.runCommand "epdfinfo" { } ''
;;   dir=${pkgs.emacsPackages.pdf-tools}/share/emacs/site-lisp/elpa
;;   mkdir -p "$out/bin"
;;   ln -s "$dir"/pdf-tools-*/epdfinfo "$out/bin/epdfinfo"
;;   test -x "$out/bin/epdfinfo"
;; '')
;;
;; PDF Tools discovers the executable automatically if it is available
;; on Emacs' `exec-path'.
;;
;;; Code:

(eon-module-metadata
 :conflicts '()
 :requires  '(eon))

;; _____________________________________________________________________________
;;; PDF-TOOLS
;; <https://github.com/vedang/pdf-tools/>
;; Compiles binary automatically at the first run and after upgrades

(use-package pdf-tools :ensure t
  :hook
  ;; Verify epdfinfo and offer to build it if necessary
  (after-init . pdf-tools-install)
  ;; No jumping between pages
  (pdf-view-mode . pdf-view-roll-minor-mode))

;; _____________________________________________________________________________
(provide 'eon-pdftools)
;;; eon-pdftools.el ends here
