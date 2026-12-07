;;; eon-lang-neocaml.el --- OCaml -*- lexical-binding: t; no-byte-compile: t; -*-

;; Version: 2.0.0
;; URL: https://github.com/monkeyjunglejuice/emacs.ontop
;; Package-Requires: ((emacs "30.1")
;;                    (use-package "2.4.6"))
;; Keywords: eon config convenience languages ocaml
;; Author: Dan Dee <monkeyjunglejuice@pm.me>
;; Maintainer: Dan Dee <monkeyjunglejuice@pm.me>
;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Copyright (C) 2021-2026 Dan Dee

;;; Commentary:
;;
;; OCaml development with Neocaml, Eglot (LSP client), REPL and Dune
;; integration. Install ocaml-lsp-server and dune in the project's OPAM switch.
;; There is no need to load OPAM's `opam-user-setup.el'.
;;
;; The switch environment must be available before Eglot starts ocamllsp.
;; Neocaml and Project.el do not activate it. Bash may activate it through
;; prompt hooks in Shell or Ghostel, but this does not update Emacs buffers
;; or Eshell. `exec-path-from-shell' does not run those prompt hooks either.
;;
;; To activate an existing project-local switch in Emacs:
;; 1. Install direnv, enable `eon-direnv' in `eon-setup-modules.el' and
;;    restart Emacs. This module uses Envrc for buffer-local environments.
;; 2. In the project root containing _opam, create .envrc with one line:
;;
;;      layout opam
;;
;; 3. Review .envrc, then run "direnv allow" in the project root.
;;    Authorize only trusted contents: .envrc executes shell code.
;;
;; Envrc then supplies the switch environment to project buffers, including
;; Eshell, without changing other projects' environments. After environment
;; changes, run `envrc-reload' and restart affected Eglot servers or REPLs.
;;
;; This module also sets `neocaml-dune-use-opam-exec' to t, running Dune
;; commands through "opam exec --". With Envrc supplying the environment,
;; this wrapper is normally redundant and the option can be nil. It only
;; affects Dune commands, not Eglot or Eshell.
;;
;; For manual switch selection, `opam-switch-mode' provides a menu. Enabling
;; the mode does not activate a switch; `opam-switch-set-switch' changes the
;; session-wide environment. Prefer Envrc for separate project environments.
;;
;; Documentation: <https://neocaml.org/>
;; Source: <https://github.com/bbatsov/neocaml>
;;
;;; Code:

(eon-module-metadata
 :conflicts '(eon-lang-ocaml)
 :requires  '(eon))

;; _____________________________________________________________________________
;;; NEOCAML
;; <https://neocaml.org/>
;; <https://github.com/bbatsov/neocaml>

(use-package neocaml :ensure t

  :init

  (eon-localleader-defkeymap neocaml-base-mode eon-localleader-neocaml-base-map
    :doc "Local leader keymap for the Neocaml major mode.")

  :hook

  (neocaml-base-mode . eglot-ensure))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; TOPLEVEL (REPL)
;; <https://neocaml.org/repl>

(use-package neocaml-repl :ensure nil
  :after neocaml

  :custom

  ;; Set which OCaml toplevel neocaml-repl launches.
  ;; - ocaml: the standard ocaml toplevel, using neocaml-repl-program-name
  ;; and neocaml-repl-program-args (recommended in Emacs);
  ;; - utop: the utop toplevel;
  ;; - dune-utop: dune utop for the current dune project, run from its
  ;; root and following `neocaml-dune-program' and `neocaml-dune-use-opam-exec';
  ;; Set this globally or per project via a .dir-locals.el file;
  ;; the REPL reads it when it starts.
  (neocaml-repl-flavor 'ocaml)

  :hook

  (neocaml-base-mode . neocaml-repl-minor-mode))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; DUNE
;; <https://neocaml.org/opam_and_dune>

(use-package neocaml-dune-interaction :ensure nil
  :after neocaml

  :custom

  (neocaml-dune-use-opam-exec t)

  :hook

  (neocaml-base-mode . neocaml-dune-interaction-mode))

;; _____________________________________________________________________________
;;; EGLOT SUPPORT
;; <https://github.com/tarides/ocaml-eglot>

(use-package ocaml-eglot :ensure t
  :after neocaml
  :hook
  (neocaml-base-mode . ocaml-eglot-mode)
  (ocaml-eglot-mode . eglot-ensure))

;; _____________________________________________________________________________
;;; OPAM SWITCH MANAGEMENT
;; <https://github.com/ProofGeneral/opam-switch-mode>

;; Use the command "M-x opam-switch-set-switch" to select a Opam switch for the
;; whole Emacs session. Prefer Envrc for separate project environments.

(use-package opam-switch-mode :ensure t
  :after neocaml
  :hook
  (neocaml-base-mode . opam-switch-mode)
  :bind
  (:map eon-localleader-neocaml-base-map
        ("s" . opam-switch-set-switch)))

;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
;;; - Install basic packages with Opam

;; Install basic package selection via Opam
(defun eon-opam-switch-install-packages ()
  "Install basic package selection for editor support and development."
  (interactive)
  (message (concat "Opam: installing packages for switch: "
                   (opam-switch--get-current-switch)))
  (start-process
   "opam install"       ; Emacs process name
   "*opam install*"     ; Emacs output buffer
   "opam" "install"     ; Shell command
   "--yes"              ; Answer "yes" to all questions
   ;; Package selection
   "dune"
   "dune-release"
   "ocaml-lsp-server"
   "utop"
   "odoc"
   "omod"))

;; _____________________________________________________________________________
;;; AUTO-INDENTATION

;; Enable `aggressive-indent-mode' per major mode
(when (eon-modulep 'eon-indent)
  (use-package aggressive-indent :ensure t
    :hook
    (neocaml-base-mode . aggressive-indent-mode)))

;; _____________________________________________________________________________
;;; ORG-MODE BABEL
;; <https://orgmode.org/worg/org-contrib/babel/index.html>
;; Notebook-like literate programming in Emacs
;; Evaluate OCaml code in Org source code blocks via "C-c C-c"

(use-package ob-ocaml :ensure nil
  :after org
  :custom
  (org-babel-ocaml-command "ocaml -nopromptcont"))

;; _____________________________________________________________________________
(provide 'eon-lang-neocaml)
;;; eon-lang-neocaml.el ends here
