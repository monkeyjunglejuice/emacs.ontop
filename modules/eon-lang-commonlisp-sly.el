;;; eon-lang-commonlisp-sly.el --- Common Lisp / Sly  -*- lexical-binding: t; no-byte-compile: t; -*-

;; Version: 2.0.2
;; URL: https://github.com/monkeyjunglejuice/emacs.ontop
;; Package-Requires: ((emacs "30.1")
;;                    (use-package "2.4.6"))
;; Keywords: eon config convenience languages lisp sly
;; Author: Dan Dee <monkeyjunglejuice@pm.me>
;; Maintainer: Dan Dee <monkeyjunglejuice@pm.me>
;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Copyright (C) 2021-2026 Dan Dee

;;; Commentary:
;;
;;; Code:

(eon-module-metadata
 :conflicts '(eon-lang-commonlisp-slime)
 :requires  '(eon))

;; _____________________________________________________________________________
;;; COMMON LISP
;; <https://www.gnu.org/software/emacs/manual/html_mono/emacs.html#Executing-Lisp>

(use-package inf-lisp :ensure nil
  :custom
  ;; Set default Lisp implementation
  (inferior-lisp-program "sbcl"))

;; _____________________________________________________________________________
;;; SLY
;; <http://joaotavora.github.io/sly/>
;; <https://github.com/joaotavora/sly>

(use-package sly :ensure t

  :init

  ;; Create local leader maps
  (eon-localleader-defkeymap sly-editing-mode eon-localleader-sly-editing-map
    :doc "Local leader keymap for `sly-editing-mode'.")

  (eon-localleader-defkeymap sly-mrepl-mode eon-localleader-sly-mrepl-map
    :doc "Local leader keymap for `sly-mrepl-mode'.")

  ;; Set Sly Lisp implementations
  (setq sly-lisp-implementations
        '((sbcl ("sbcl"
                 "--noinform"
                 ;; Size of control stack reserved for each thread - default 2
                 ;; "The Stack" for function calls etc.
                 "--control-stack-size" "16"  ; MiB
                 ;; Size of dynamic space reserved on startup - default 1024
                 ;; "The Heap", global main memory area for Lisp objects
                 "--dynamic-space-size" "8192")  ; MiB
                :coding-system utf-8-unix)
          ))

  :custom

  ;; Select Sly default Lisp implementation
  (sly-default-lisp 'sbcl)
  ;; General configuration
  (sly-net-coding-system 'utf-8-unix)
  ;; Disable Slime when installed to prevent conflicts
  (sly-replace-slime t)
  ;; Select description window on display
  (sly-description-autofocus t)
  ;; Default formatting style
  (sly-common-lisp-style-default 'modern)

  :config

  ;; Setup Emacs so that lisp-mode buffers always use Slime
  (sly-setup sly-contribs)

  ;; Remove clutter from Sly completions buffer
  (setq sly--completion-explanation "")

  ;; Prevent these buffers from cluttering certain buffer listings:
  (eon-boring-buffers-add '("\\`\\*sly-inferior-lisp"
                            "\\`\\*sly-compilation"
                            "\\`\\*sly-description"
                            "\\`\\*sly-events"))

  ;; :hook

  ;; Automatically start a Lisp REPL when opening a Lisp buffer
  ;; (sly-editing-mode . (lambda ()
  ;;                       (unless (sly-connected-p)
  ;;                         (save-excursion (sly)))))

  :bind

  (:map eon-localleader-sly-editing-map
        ;; TODO Add ergonomic keybindings to the local leader map
        ("c" . sly-compile-defun)))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; Common Lisp documentation

;; The hyperspec must be installed on your computer.
;; To adapt the path, set the variable `common-lisp-hyperspec-root'.

(use-package hyperspec :ensure nil
  :after sly
  :custom
  (common-lisp-hyperspec-root
   (concat "file://" (expand-file-name "~/common-lisp/.hyperspec/HyperSpec/")))
  (common-lisp-hyperspec-symbol-table
   (concat common-lisp-hyperspec-root "Data/Map_Sym.txt"))
  (common-lisp-hyperspec-issuex-table
   (concat common-lisp-hyperspec-root "Data/Map_IssX.txt")))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; SLY EXTENSIONS

;; <https://github.com/mmgeorge/sly-asdf>
(use-package sly-asdf :ensure t
  :init
  (add-to-list 'sly-contribs 'sly-asdf))

;; <https://github.com/joaotavora/sly-quicklisp>
(use-package sly-quicklisp :ensure t
  :init
  (add-to-list 'sly-contribs 'sly-quicklisp)
  :config
  (add-to-list 'sly-mrepl-shortcut-alist '("quickload" . sly-quickload)))

;; <https://github.com/joaotavora/sly-macrostep>
(use-package sly-macrostep :ensure t
  :init
  (add-to-list 'sly-contribs 'sly-macrostep))

(use-package sly-stepper
  :vc (:url "https://github.com/joaotavora/sly-stepper.git"
            :rev :newest)
  :init
  (add-to-list 'sly-contribs 'sly-stepper))

;; _____________________________________________________________________________
;;; AUTO-INDENTATION

;; Enable `aggressive-indent-mode' per major mode
(with-eval-after-load 'eon-indent
  (use-package aggressive-indent :ensure t
    :hook
    (lisp-mode . aggressive-indent-mode)))

;; _____________________________________________________________________________
;;; ORG-MODE BABEL
;; <https://orgmode.org/worg/org-contrib/babel/intro.html>
;; Support literate programming in Emacs with Common Lisp
;; Evaluate Common Lisp code in Org source code blocks via "C-c C-c"

;; <https://orgmode.org/worg/org-contrib/babel/languages/ob-doc-lisp.html>
(use-package ob-lisp :ensure nil
  :after org
  :custom
  ;; Make the function aware of Sly (defaults to Slime)
  (org-babel-lisp-eval-fn #'sly-eval))

;; _____________________________________________________________________________
(provide 'eon-lang-commonlisp-sly)
;;; eon-lang-commonlisp-sly.el ends here
