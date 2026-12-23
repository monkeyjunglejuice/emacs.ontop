;;; eon-setup-modules.el --- Module selection -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;;
;; --> Setup your user directory first via "M-x eon-user-setup"
;;     or "<leader> x C-u" (doesn't overwrite existing files).
;;     Visit your user directory via "<leader> x u" and edit this file there.
;;
;; --> 1. Enable or disable modules below by uncommenting and commenting.
;;     2. Save the file.
;;     3. Run "<leader> x M" to read the saved selection and load the new
;;        modules. Restart Emacs to remove or replace already loaded modules.
;;        You can also load single modules at runtime via "<leader> x m".
;;
;; --> Documentation lives in the module files. To learn more, place the cursor
;;     on a module name below and do "<leader> f ." to visit a module file.
;;
;; The modules will be loaded one after another, as listed below.
;; Required modules load first, even if they are not explicitly selected here.
;; A module is skipped if a prerequisite fails or a conflict prevents loading.
;; Conflict warnings show which selections brought in the conflicting modules.
;; User modules shadow built-in modules of the same name; .el source is required.
;;
;;; Code:

;; _____________________________________________________________________________
;;; AVAILABLE MODULES

(setq
 eon-modules
 '(;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
   ;;; CORE MODULES
   ;; Basic and shared functionality.

   eon                              ; Configures built-in Emacs packages
   eon-shellenv                     ; Capture path and shell environment
   eon-direnv                       ; Buffer-local Direnv integration
   eon-base                         ; Configures generally useful packages

   ;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
   ;;; MODAL EDITING - choose one; if none enabled, stay with Emacs keybindings.

   ;; eon-evil                      ; Vim keybindings
   ;; eon-god                       ; Emacs keybindings
   ;; eon-helix                     ; Helix keybindings (experimental)
   ;; eon-meow                      ; Meow keybindings (experimental)

   ;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
   ;;; THEMES
   ;; Install a theme, but it won't be enabled. Do that in your
   ;; `eon-personal.el' or `init.el'

   ;; eon-theme-batppuccin          ; Soothing pastel themes
   ;; eon-theme-doom                ; Doom Emacs theme pack
   ;; eon-theme-foxglove            ; Paper-like themes with subtle colors
   ;; eon-theme-lambda              ; Theme set with limited color palette
   ;; eon-theme-matrix              ; Inspired by "The Matrix" movie
   ;; eon-theme-modus               ; Modus themes with contrast adjustments
   ;; eon-theme-spacemacs           ; Spacemacs themes
   ;; eon-theme-zenburn             ; Muted, low-contrast theme

   ;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
   ;;; OPTIONAL MODULES

   ;; eon-activities                ; Suspend/resume windows, buffers, etc.
   ;; eon-autoupdate                ; Update packages automatically
   ;; eon-cape                      ; Completion-at-point extensions
   ;; eon-consult                   ; Navigation and search
   ;; eon-corfu                     ; Code (auto-)completion
   ;; eon-dired                     ; Classic Dired with improvements
   ;; eon-embark                    ; Minibuffer actions and context menu
   ;; eon-epubreader                ; Read EPUBs in Emacs
   ;; eon-everywhere                ; Use Emacs for text input in other apps
   ;; eon-flycheck                  ; Syntax check; alternative to Flymake
   ;; eon-ghostel                   ; Terminal emulator powered by libghostty
   ;; eon-git                       ; Magit user interface and friends
   ;; eon-helpful                   ; Extended help viewer
   ;; eon-icons                     ; Icons everywhere
   ;; eon-indent                    ; Indent code immediately
   ;; eon-marginalia                ; Rich annotations
   ;; eon-paredit                   ; Edit Lisp code structurally
   ;; eon-paren-face                ; Less visible parenthesis
   ;; eon-pdftools                  ; Sophisticated PDF tool suite
   ;; eon-rainbow-delimiters        ; Color-code nested parenthesis
   ;; eon-scratch                   ; Scratch buffer enhancements
   ;; eon-smartparens               ; More general Paredit alternative
   ;; eon-switchwindow              ; Navigate windows
   ;; eon-tempel                    ; Code snippets and language server support
   ;; eon-todo                      ; Highlight todo keywords in comments
   ;; eon-vertico                   ; Vertical minibuffer completion UI
   ;; eon-with-editor               ; Emacsclient as $EDITOR of child processes
   ;; eon-yasnippet                 ; Code snippets and language server support

   ;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
   ;;; OPERATING SYSTEM

   ;; eon-system-packages           ; Manage OS packages within Emacs

   ;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
   ;;; LLM / AI

   ;; eon-ai                        ; Shared functionality for AI integration
   ;; eon-agent-shell               ; Use your ACP-capable harness in Emacs
   ;; eon-gptel                     ; Comprehensive LLM integration
   ;; eon-gptel-agent               ; Tools and presets for Gptel
   ;; eon-gptel-provider-chatgpt    ; Gptel preset for ChatGPT provider
   ;; eon-gptel-provider-llama      ; Gptel preset for Llama.cpp provider
   ;; eon-magent                    ; Coding harness in Emacs, powered by Gptel

   ;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
   ;;; PROGRAMMING LANGUAGES

   ;; eon-lang-clojure              ; Clojure and ClojureScript programming
   ;; eon-lang-commonlisp-slime     ; Common Lisp programming with Slime
   ;; eon-lang-commonlisp-sly       ; Common Lisp programming with Sly
   ;; eon-lang-elixir               ; Elixir programming
   ;; eon-lang-erlang               ; Erlang programming
   ;; eon-lang-gleam                ; Gleam programming
   ;; eon-lang-haskell              ; Haskell programming
   ;; eon-lang-janet                ; Janet programming
   ;; eon-lang-julia                ; Julia programming with Snail
   ;; eon-lang-lean                 ; Lean programming
   ;; eon-lang-lfe                  ; Lisp Flavoured Erlang programming
   ;; eon-lang-lua                  ; Lua programming
   ;; eon-lang-neocaml              ; Ocaml programming with Neocaml
   ;; eon-lang-nix                  ; Nix programming
   ;; eon-lang-ocaml                ; Ocaml programming with Tuareg/Merlin
   ;; eon-lang-racket               ; Racket programming
   ;; eon-lang-scheme               ; Shared config for Scheme programming
   ;; eon-lang-scheme-chez          ; Chez Scheme
   ;; eon-lang-scheme-chibi         ; Chibi Scheme
   ;; eon-lang-scheme-chicken       ; Chicken Scheme
   ;; eon-lang-scheme-gambit        ; Gambit Scheme
   ;; eon-lang-scheme-gauche        ; Gauche Scheme
   ;; eon-lang-scheme-guile         ; Guile Scheme
   ;; eon-lang-scheme-kawa          ; Kawa Scheme
   ;; eon-lang-scheme-mit           ; MIT Scheme
   ;; eon-lang-scheme-racket        ; Consider `eon-lang-racket' instead
   ;; eon-lang-scheme-stklos        ; Stklos Scheme
   ;; eon-lang-unison               ; Unison programming
   ;; eon-lang-web                  ; HTML/CSS editing

   ;; . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . .
   ;;; PERSONAL MODULES

   eon-personal                     ; Your personal Emacs Lisp code

   ))

;; _____________________________________________________________________________
(provide 'eon-setup-modules)
;;; eon-setup-modules.el ends here
