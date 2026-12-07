;;; eon-init.el --- Emacs ONTOP extension layers -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;;
;;    ▒░▒░▒░   ▒░     ▒░ ▒░▒░▒░▒░▒░  ▒░▒░▒░   ▒░▒░▒░▒░
;;   ▒░    ▒░  ▒░▒░   ▒░ ▒░  ▒░  ▒░ ▒░    ▒░  ▒░     ▒░
;;  ▒░      ▒░ ▒░ ▒░  ▒░     ▒░    ▒░      ▒░ ▒░     ▒░
;;  ▒░      ▒░ ▒░  ▒░ ▒░     ▒░    ▒░      ▒░ ▒░▒░▒░▒░
;;  ▒░      ▒░ ▒░   ▒░▒░     ▒░    ▒░      ▒░ ▒░
;;   ▒░    ▒░  ▒░     ▒░     ▒░     ▒░    ▒░  ▒░
;;    ▒░▒░▒░  ▒░      ▒░     ▒░      ▒░▒░▒░   ▒░
;;
;;
;; Version: 2.2.0
;; URL: https://github.com/monkeyjunglejuice/emacs.ontop
;; Package-Requires: ((emacs "30.1")
;;                    (use-package "2.4.6"))
;; Keywords: eon config convenience
;; Author: Dan Dee <monkeyjunglejuice@pm.me>
;; Maintainer: Dan Dee <monkeyjunglejuice@pm.me>
;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Copyright (C) 2021-2026 Dan Dee
;;
;; EON "Emacs ONTOP" is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option) any
;; later version.
;;
;; EON "Emacs ONTOP" is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
;; details.
;;
;; You should have received a copy of the GNU General Public License along with
;; this program. If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; EON is an Emacs distribution built on top of the Emacs ONBOARD starter-kit.
;;
;;  --> LOAD THIS FILE from your init file `~/.emacs.d/init.el' or `~/.emacs'
;;      via (load-file (expand-file-name "~/.emacs.ontop/eon-init.el"))
;;
;;; Code:

;; _____________________________________________________________________________
;;; PLANS AND IDEAS

;; MAYBE The loader could be extended to provide additional value, for
;; instance clean unloading and undefining on the fly for vars, functions and
;; keybindings introduced by a module; meaning all of that may work without
;; restarting Emacs.

;; MAYBE Enabling/disabling modules shouldn't be done by uncommenting and
;; commenting. There might be more elegant and sensible ways; must work from
;; Lisp code and the `customize' UI.

;; MAYBE Generate hooks for all modules automatically, since using
;; `with-eval-after-load' alone is quite blunt.
;; As there are:
;; before-load-hook, after-load-hook, before-unload-hook, after-unload-hook.

;; MAYBE Explore how to further leverage `use-package' regarding modules.

;; TODO Optimize for startup speed (reasonably), but don't lazy-load everything
;; per default, as run-time snappiness is more important than immediate startup
;; (use emacsclient for fast startup). However, a test has shown that through
;; deferred loading, startup-time almost could be cut in half.

;; _____________________________________________________________________________
;;; USE-PACKAGE

;; Let `imenu' recognize `use-package' and `require' forms?
(setopt use-package-enable-imenu-support t)

(require 'use-package)
(require 'loadhist)

;; Setup `use-package' options
(setopt use-package-always-ensure nil
        use-package-always-defer nil
        use-package-expand-minimally t)

;; Options when Emacs is started via "emacs --debug-init"
(when init-file-debug
  (setopt use-package-verbose t
          use-package-expand-minimally t
          ;; "M-x use-package-report" to see the result for statistics
          use-package-compute-statistics t
          debug-on-error t))

;; Enable the built-in `use-package' extension ":ensure-system-package"
(use-package use-package-ensure-system-package :ensure nil)

;; _____________________________________________________________________________
;;; ROOT DIRECTORY

;; Detect and define the path of the EON root directory
(defvar eon-root-dir
  (file-name-as-directory
   (file-name-directory (or load-file-name
                            ;; Provide file name for `eval-buffer' and friends
                            buffer-file-name
                            ;; Only works if directory is in `load-path'
                            (locate-library "eon-init"))))
  "Directory containing 'eon-init.el'.
The value always ends with a directory separator.")

;; _____________________________________________________________________________
;;; BUILT-IN MODULES

;; Directory for built-in modules
(defvar eon-modules-dir
  (file-name-as-directory
   (expand-file-name "modules" eon-root-dir))
  "Directory containing the built-in EON modules.
The value always ends with a directory separator.")

;; List of modules ready to load
(defvar eon-modules nil
  "List of built-in and user EON modules (features) to load.
Each element is a symbol naming an Emacs feature. Edit
`eon-setup-modules.el' to change the startup selection.")

(defun eon-modulep (module-name)
  "Return non-nil if MODULE-NAME is in `eon-modules'.
This does not indicate whether MODULE-NAME is already loaded;
for that, use `featurep'."
  (memq module-name eon-modules))

;; _____________________________________________________________________________
;;; USER DIRECTORY

;; Define the path of the Emacs ONTOP user directory
(defcustom eon-user-dir
  (file-name-as-directory
   (expand-file-name "eon" user-emacs-directory))
  "EON user directory.

Defaults to the `eon' subdirectory of `user-emacs-directory', e.g.
`~/.emacs.d/eon/'. The value always ends with a directory
separator.

If you don't like the default path, move your user directory
somewhere else and customize this variable."
  :type '(directory)
  :group 'eon)

;; _____________________________________________________________________________
;;; USER-DEFINED MODULES

;; Define the path of the Emacs ONTOP user modules directory
(defvar eon-user-modules-dir
  (file-name-as-directory
   (expand-file-name "modules" eon-user-dir))
  "Directory containing the EON user modules.
The value always ends with a directory separator.")

(setq load-path
      (cons eon-user-modules-dir
            (cons eon-modules-dir
                  (remove eon-user-modules-dir
                          (remove eon-modules-dir load-path)))))

;; _____________________________________________________________________________
;;; USER SETUP

;; Create user directories according to the variables
;; `eon-user-dir' and `eon-user-modules-dir',
;; then copy eon-setup-modules.el into `eon-user-dir'.

(defun eon-user-setup--dirs ()
  "Create user directory and sub-directories if they don't exist."
  (dolist (entry `((,eon-user-dir "User directory")
                   (,eon-user-modules-dir "User modules directory")))
    (pcase-let ((`(,dir ,label) entry))
      (unless (file-directory-p dir)
        (make-directory dir 'parents)
        (message "%s created: %s" label dir)))))

(defun eon-user-setup--files ()
  "Create user files if they don't exist."
  (let* ((src-mod-setup (expand-file-name "eon-setup-modules.el"
                                          eon-root-dir))
         (dest-mod-setup (expand-file-name "eon-setup-modules.el"
                                           eon-user-dir))
         (src-user-mod  (expand-file-name "eon-personal.el"
                                          eon-modules-dir))
         (dest-user-mod  (expand-file-name "eon-personal.el"
                                           eon-user-modules-dir)))
    (unless (file-exists-p src-mod-setup)
      (user-error "Missing template: %s" src-mod-setup))
    (unless (file-exists-p src-user-mod)
      (user-error "Missing template: %s" src-user-mod))
    (unless (file-exists-p dest-mod-setup)
      (copy-file src-mod-setup dest-mod-setup)
      (message "Created module setup: %s" dest-mod-setup))
    (unless (file-exists-p dest-user-mod)
      (copy-file src-user-mod dest-user-mod)
      (message "Created personal module: %s" dest-user-mod))))

;; Make `eon-root-dir' and `eon-user-dir' recognizable by Project.el
(require 'project)
(add-to-list 'project-vc-extra-root-markers "eon-setup-modules.el")

(defun eon-user-setup--project ()
  "Recognize and register the EON user directory as a project.
The directory can be removed from known projects with the command
`project-forget-project'; the command `eon-user-setup' adds it again."
  (project-remember-project (project-current nil eon-user-dir)))

(defun eon-user-setup ()
  "Create user directory and files, if they don't exist yet.
Also add the user directory to the known projects."
  (interactive)
  (eon-user-setup--dirs)
  (eon-user-setup--files)
  (eon-user-setup--project)
  (message "Your user directory is ready: %s" eon-user-dir))

(defun eon-user-find-file ()
  "Find a file in `eon-user-dir', using Project.el when registered."
  (interactive)
  (unless (file-directory-p eon-user-dir)
    (user-error "User directory doesn't exist at %s; \
run `eon-user-setup' first" eon-user-dir))
  (require 'project)
  (let ((default-directory eon-user-dir))
    (call-interactively
     (if (member (abbreviate-file-name eon-user-dir)
                 (project-known-project-roots))
         #'project-find-file
       #'find-file))))

;; Add keybindings to the leader
(with-eval-after-load 'eon
  (keymap-set ctl-z-x-map "C-u" #'eon-user-setup)
  (keymap-set ctl-z-x-map "u"   #'eon-user-find-file)
  (keymap-set ctl-z-f-map "u"   #'eon-user-find-file))

;; _____________________________________________________________________________
;;; LOADER

;; Module loading with dependency- and conflict resolver.

;; The form `eon-module-metadata' should be present in each module file
;; to declare dependencies and conflicting modules using the
;; :requires and :conflicts keywords.
(defmacro eon-module-metadata (&rest plist)
  "Declare metadata as PLIST for an EON module.

The EON loader reads this form from module source files before the
module is loaded. At normal evaluation time, it expands to nil.

Supported keywords:

  :requires   List of EON modules that must be loaded before this module.
  :conflicts  List of EON modules that must not be loaded together with this
              module."
  (ignore plist)
  nil)

(defun eon-module-load-path ()
  "Return existing EON module directories, user directory first."
  (cl-remove-if-not (lambda (dir) (and dir (file-directory-p dir)))
                    (list eon-user-modules-dir eon-modules-dir)))

(defun eon--warning (message &optional level)
  "Report MESSAGE as an EON warning with optional LEVEL.

When Emacs is still starting up, delay warning display until
`emacs-startup-hook', because early startup warnings can be delayed
or otherwise not displayed reliably in `*Warnings*'."
  (message "[EON] %s" message)
  (if after-init-time
      (display-warning 'eon message (or level :error) "*Warnings*")
    (add-hook
     'emacs-startup-hook
     (lambda ()
       (display-warning 'eon message (or level :error) "*Warnings*")))))

(defun eon-module-file (module)
  "Return the readable .el source for MODULE, preferring the user directory.
Signal an error for a compiled-only module in the first matching directory."
  (when (and (symbolp module)
             (string-match-p "\\`[^./~$\\\\][^/$\\\\]*\\'" (symbol-name module)))
    (catch 'found
      (dolist (directory (eon-module-load-path))
        (let ((file (expand-file-name (concat (symbol-name module) ".el")
                                      directory)))
          (cond
           ((file-regular-p file)
            (unless (file-readable-p file)
              (error "Cannot read module source: %s" file))
            (throw 'found file))
           ((file-regular-p (concat file "c"))
            (error "Cannot load %S: byte-compiled module requires source: %s"
                   module file))))))))

(defun eon-module-known-p (module)
  "Return non-nil if MODULE has loadable EON source."
  (ignore-errors (eon-module-file module)))

(defvar eon-module--plan-metadata nil
  "Metadata table dynamically bound for the current resolution.")

(defvar eon-module--loaded-metadata nil
  "Alist mapping modules to (HISTORY-ENTRY METADATA FAILURE).")

(defvar eon-module--active-cache nil
  "Active module lookup cache for the current load operation.")

(defun eon-module-metadata--read-form (file)
  "Return the raw `eon-module-metadata' form from source FILE, or nil."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (with-syntax-table emacs-lisp-mode-syntax-table
      (catch 'metadata
        (while (progn (forward-comment (point-max)) (not (eobp)))
          (let ((form (read (current-buffer))))
            (when (eq (car-safe form) 'eon-module-metadata)
              (throw 'metadata form))))))))

(defun eon-module-metadata--symbol-list (value key module)
  "Normalize VALUE from metadata KEY in MODULE into a list of symbols."
  (when (and (consp value) (eq (car value) 'quote)
             (consp (cdr value)) (null (cddr value)))
    (setq value (cadr value)))
  (unless (proper-list-p value)
    (error "Invalid %S metadata in %S: expected a list, got %S"
           key module value))
  (dolist (entry value)
    (unless (symbolp entry)
      (error "Invalid %S metadata in %S: %S is not a symbol"
             key module entry)))
  value)

(defun eon-module-metadata-read (module &optional file)
  "Read and validate metadata for MODULE from FILE or its selected file."
  (let* ((file (or file (eon-module-file module)
                   (error "Unknown EON module: %S" module)))
         (form (eon-module-metadata--read-form file))
         (metadata (cdr-safe form))
         (requires (eon-module-metadata--symbol-list
                    (plist-get metadata :requires) :requires module))
         (conflicts (eon-module-metadata--symbol-list
                     (plist-get metadata :conflicts) :conflicts module)))
    (let (keys)
      (cl-loop for tail on metadata by #'cddr
               for key = (car tail)
               unless (and (consp (cdr tail))
                           (memq key '(:requires :conflicts))
                           (not (memq key keys)))
               do (error "Invalid or repeated metadata key %S in %S" key module)
               do (push key keys)))
    (dolist (required requires)
      (unless (or (eon-module-file required) (eon-module--active-entry required))
        (error "Module %S requires unknown EON module %S"
               module required)))
    (dolist (conflict conflicts)
      (unless (or (eon-module-file conflict) (eon-module--active-entry conflict))
        (error "Module %S conflicts with unknown EON module %S"
               module conflict)))
    (list :module module :file file :requires requires :conflicts conflicts)))

(defun eon-module-metadata-get (module)
  "Return MODULE metadata for the selected source or its matching live load."
  (or (and eon-module--plan-metadata
           (gethash module eon-module--plan-metadata))
      (let* ((entry (eon-module--active-entry module))
             (file (or (eon-module-file module) (car entry)
                      (error "Unknown EON module: %S" module)))
             (metadata
              (if (eon-module--same-file-p file (car entry))
                  (eon-module--active-metadata module entry)
                (eon-module-metadata-read module file))))
        (when eon-module--plan-metadata
          (puthash module metadata eon-module--plan-metadata))
        metadata)))

(defun eon-module-requires (module)
  "Return modules required by MODULE."
  (plist-get (eon-module-metadata-get module) :requires))

(defun eon-module-conflicts (module)
  "Return modules conflicting with MODULE."
  (plist-get (eon-module-metadata-get module) :conflicts))

(defun eon-module-conflict-p (module other-module)
  "Return non-nil if MODULE conflicts with OTHER-MODULE."
  (or (memq other-module (eon-module-conflicts module))
      (memq module (eon-module-conflicts other-module))))

(defun eon-module--same-file-p (file other)
  "Return non-nil if FILE and OTHER identify the same file."
  (and file other (or (equal file other) (file-equal-p file other))))

(defun eon-module--load-record (module entry)
  "Return MODULE's record only for the same load-history ENTRY."
  (let ((record (alist-get module eon-module--loaded-metadata)))
    (when (and entry (eq entry (car record))) record)))

(defun eon-module--active-providers (cache)
  "Return an alist of active EON modules and their load-history entries."
  (let ((snapshot (gethash :snapshot cache)))
    (unless (and snapshot (eq (car snapshot) features)
                (eq (cadr snapshot) load-history))
      (let ((paths (delq nil (list eon-user-modules-dir eon-modules-dir)))
            providers)
        (dolist (entry load-history)
          (let* ((file (car entry))
                (module (and (stringp file) (string-suffix-p ".el" file)
                             (intern-soft (file-name-base file)))))
            (when (and module (not (assq module providers))
                       (featurep module)
                       (member (cons 'provide module) (cdr entry))
                       (or (eon-module--load-record module entry)
                          (let* ((dir (file-name-directory file))
                                 (key (cons dir paths))
                                 (known (gethash key cache 'unknown)))
                            (if (eq known 'unknown)
                                (puthash key
                                         (cl-some (lambda (path)
                                                    (eon-module--same-file-p
                                                     path dir))
                                                  paths)
                                         cache)
                               known)))
                       (equal file (feature-file module)))
              (push (cons module entry) providers))))
        (setq snapshot (puthash :snapshot
                                (list features load-history (nreverse providers))
                                cache))))
    (nth 2 snapshot)))

(defun eon-module--active-entry (module)
  "Return the `load-history' entry for an active EON MODULE."
  (when (featurep module)
    (alist-get module (eon-module--active-providers
                       (or eon-module--active-cache
                          (make-hash-table :test #'equal))))))

(defun eon-module--active-metadata (module entry)
  "Return MODULE metadata for this load, recording it on first observation."
  (or (cadr (eon-module--load-record module entry))
      (let ((file (car entry)))
        (unless (file-readable-p file)
          (error "Cannot check active module %S: source unavailable at %s"
                module file))
        (let ((metadata (eon-module-metadata-read module file)))
          (setf (alist-get module eon-module--loaded-metadata)
                (list entry metadata))
          metadata))))

(defun eon-module--active-conflicts (module metadata)
  "Return active EON modules that conflict with MODULE and METADATA."
  (let ((cache (or eon-module--active-cache (make-hash-table :test #'equal)))
        conflicts)
    (pcase-dolist (`(,active . ,entry) (eon-module--active-providers cache))
      (unless (eq active module)
        (condition-case err
            (when (or (memq active (plist-get metadata :conflicts))
                     (memq module (plist-get
                                   (eon-module--active-metadata active entry)
                                   :conflicts)))
             (push active conflicts))
          (error (unless conflicts (signal (car err) (cdr err)))))))
    (nreverse conflicts)))

(defun eon-module--check-provider (module file)
  "Reject a loaded MODULE if FILE did not provide it."
  (when (featurep module)
    (let ((provider (feature-file module)))
      (unless (eon-module--same-file-p file provider)
        (error "%S is already provided by %s, not %s; restart Emacs"
               module (or provider "an unknown file") file))
      (when-let* ((failure (nth 2 (eon-module--load-record
                                   module (eon-module--active-entry module)))))
        (error "%s" failure)))))

(defun eon-module--check-conflicts (module metadata &optional report)
  "Reject active conflicts for MODULE, passing each to REPORT if supplied."
  (when-let* ((conflicts (eon-module--active-conflicts module metadata)))
    (when report (mapc report conflicts))
    (error "conflicts with active module %S" (car conflicts))))

(defun eon-module--check-requirements (metadata)
  "Check that the prerequisites in METADATA are still loaded as planned."
  (dolist (required (plist-get metadata :requires))
    (unless (featurep required)
      (error "prerequisite %S is no longer loaded" required))
    (eon-module--check-provider
     required (plist-get (eon-module-metadata-get required) :file))))

(defun eon-module--load (module)
  "Load the planned source for MODULE and check its runtime constraints."
  (let* ((metadata (eon-module-metadata-get module))
         (file (plist-get metadata :file)))
    (eon-module--check-provider module file)
    (when-let* ((entry (eon-module--active-entry module)))
      (setq metadata (eon-module--active-metadata module entry)))
    (eon-module--check-requirements metadata)
    (eon-module--check-conflicts module metadata)
    (unless (featurep module)
      (let (finished)
        (unwind-protect
            (setq finished (load file nil t t))
          (when eon-module--active-cache
            (remhash :snapshot eon-module--active-cache))
          (when (and (not finished) (featurep module) (not (feature-file module)))
            (setq features (delq module features)))))
      (unless (featurep module)
        (error "%s did not provide %S" file module))
      (eon-module--check-provider module file)
      (let ((entry (eon-module--active-entry module)))
        (condition-case err
            (progn
              (eon-module--check-requirements metadata)
              (eon-module--check-conflicts module metadata)
              (setf (alist-get module eon-module--loaded-metadata)
                    (list entry metadata)))
          (error
           (let ((failure (format "%s loaded with partial effects: %s; restart Emacs"
                                  file (error-message-string err))))
             (setf (alist-get module eon-module--loaded-metadata)
                   (list entry metadata failure))
             (error "%s" failure))))))))

(defun eon-module--conflict-paths (roots edges conflicts)
  "Return one dependency path per ROOT for each module in CONFLICTS.
EDGES contains only requirements visited by the resolver."
  (let ((targets (make-hash-table :test #'eq)))
    (dolist (pair conflicts)
      (puthash (car pair) t targets)
      (puthash (cadr pair) t targets))
    (let (paths)
      (dolist (root (delete-dups (copy-sequence roots)))
        (let ((seen (make-hash-table :test #'eq)))
          (cl-labels ((visit (module parents)
                        (unless (gethash module seen)
                          (puthash module t seen)
                          (let ((path (cons module parents)))
                            (when (gethash module targets)
                              (push (reverse path) paths))
                            (dolist (required (gethash module edges))
                              (visit required path))))))
            (visit root nil))))
      (nreverse paths))))

(defun eon-module--conflict-messages (resolution &optional requested)
  "Describe RESOLUTION conflicts, distinguishing a manually REQUESTED root."
  (let ((paths (plist-get resolution :conflict-paths)))
    (cl-labels ((describe-module (module active)
                  (let ((origins
                         (cl-loop for path in paths
                                  when (eq (car (last path)) module)
                                  collect
                                  (if (cdr path)
                                      (format "required via %s"
                                              (mapconcat #'symbol-name
                                                         path " -> "))
                                    (if (eq module requested)
                                        "requested"
                                      "selected")))))
                    (when active (push "already active" origins))
                    (format "%S (%s)" module (string-join origins "; ")))))
      (cl-loop for (module other active) in (plist-get resolution :conflicts)
               when (or (not requested)
                        (cl-some (lambda (path)
                                   (and (eq (car path) requested)
                                        (let ((endpoint (car (last path))))
                                          (or (eq endpoint module)
                                              (and (not active)
                                                   (eq endpoint other))))))
                                 paths))
               collect (format "Conflict: %s and %s; %s."
                               (describe-module module nil)
                               (describe-module other active)
                               (if active
                                   "incoming skipped; restart with compatible modules"
                                 "both skipped; review the selections above"))))))

(defun eon-module-resolve (modules)
  "Resolve MODULES into a dependency-ordered, conflict-free load list.

Return a plist with these keys:

  :load     List of modules to load.
  :skipped  Alist of skipped modules and reasons.
  :conflicts  Distinct (MODULE OTHER ACTIVE) triples; ACTIVE means OTHER is
              already loaded and blocked MODULE.
  :conflict-paths  One visited path per root and conflict endpoint.

Resolution rules:

  - :requires modules are added to the load graph and loaded before modules
    that require them.
  - If two incoming modules conflict, both are skipped.
  - An active module is kept; incoming modules conflicting with it are skipped.
  - If a module requires a skipped module, it is skipped as well.
  - Dependencies that are only needed by skipped modules are not loaded."
  (let ((eon-module--plan-metadata (or eon-module--plan-metadata
                                      (make-hash-table :test #'eq)))
        (eon-module--active-cache (or eon-module--active-cache
                                      (make-hash-table :test #'equal)))
        (roots modules)
        (edges (make-hash-table :test #'eq))
        (reported (make-hash-table :test #'equal))
        conflicts
        ordered
        seen
        visiting
        skipped)

    (cl-labels
        ((skip
           (module reason)
           (unless (assq module skipped)
             (push (cons module reason) skipped)))

         (skipped-p
           (module)
           (assq module skipped))

         (skip-for-requirement
           (module required)
           (when-let* ((failure (skipped-p required)))
             (skip module (format "requires %S, which could not load: %s"
                                  required (cdr failure)))
             t))

         (record-conflict
           (module other active)
           (let ((pair (list module other active)))
             (unless (gethash pair reported)
               (puthash pair t reported)
               (unless active
                 (puthash (list other module nil) t reported))
               (push pair conflicts))))

         (visit
           (module)
           (cond
            ((memq module seen)
             nil)
            ((memq module visiting)
             (skip module "circular dependency"))

            (t
             (condition-case err
                 (let* ((metadata (eon-module-metadata-get module))
                        (requires (plist-get metadata :requires)))
                   (eon-module--check-provider module (plist-get metadata :file))
                   (unless (featurep module)
                     (eon-module--check-conflicts
                      module metadata
                      (lambda (active) (record-conflict module active t))))
                   (puthash module requires edges)
                   (push module visiting)
                   (dolist (required requires)
                     (visit required)
                     (skip-for-requirement module required))
                   (setq visiting (delq module visiting))
                   (push module seen)
                   (push module ordered))
               (error
                (setq visiting (delq module visiting))
                (skip module (error-message-string err)))))))

         (mark-needed
           (module needed)
           (if (or (assq module skipped)
                   (memq module needed))
               needed
             (let ((next (cons module needed)))
               (dolist (required (eon-module-requires module))
                 (setq next (mark-needed required next)))
               next))))

      ;; Build dependency closure
      (dolist (module roots)
        (visit module))

      (setq ordered (cl-remove-if #'skipped-p (nreverse ordered)))

      ;; Detect conflicts. Conflict policy: no winner, skip all involved.
      (dolist (module ordered)
        (condition-case err
            (dolist (conflict (eon-module-conflicts module))
              (when (and (memq conflict ordered)
                         (not (eq module conflict)))
                (record-conflict module conflict nil)
                (skip module
                      (format "conflicts with enabled module %S" conflict))
                (skip conflict
                      (format "conflicts with enabled module %S" module))))
          (error
           (skip module (error-message-string err)))))

      ;; Propagate skipped requirements.
      ;; If A requires B and B is skipped, A must be skipped too.
      (let ((changed t))
        (while changed
          (setq changed nil)
          (dolist (module ordered)
            (unless (skipped-p module)
              (condition-case err
                  (dolist (required (eon-module-requires module))
                    (when (skip-for-requirement module required)
                      (setq changed t)))
                (error
                 (skip module (error-message-string err))
                 (setq changed t)))))))

      ;; Keep only non-skipped roots and the dependencies still needed by them.
      ;; This prevents loading dependencies that were pulled in only by modules
      ;; later skipped because of conflicts or invalid metadata.
      (let (needed)
        (setq conflicts (nreverse conflicts))
        (dolist (root roots)
          (setq needed (mark-needed root needed)))
        (list :load
              (cl-remove-if-not (lambda (module)
                                  (memq module needed))
                                ordered)
              :skipped (nreverse skipped)
              :conflicts conflicts
              :conflict-paths (when conflicts
                                (eon-module--conflict-paths
                                 roots edges conflicts)))))))

(defun eon-load-module (&optional module)
  "Load MODULE and its prerequisites, prompting for MODULE interactively."
  (interactive
   (let* ((paths (eon-module-load-path)))
     (unless paths
       (user-error "[EON] No module directories exist"))
     (let* ((files (apply #'append
                          (mapcar (lambda (directory)
                                    (directory-files
                                     directory nil "^[^.].*\\.elc?\\'"))
                                  paths)))
            (names (delete-dups
                    (mapcar #'file-name-sans-extension files)))
            (completion-table
             (lambda (string predicate action)
               (if (eq action 'metadata)
                   '(metadata (category . library))
                 (complete-with-action action names string predicate))))
            (load-path paths)
            (find-library-source-path nil))
       (list (intern
              (completing-read "EON module: " completion-table nil t))))))

  (unless module
    (error "MODULE is required"))

  ;; Single-module loading must also honor conflicts against enabled modules
  ;; and already loaded EON modules
  (let* ((eon-module--plan-metadata (make-hash-table :test #'eq))
         (eon-module--active-cache (make-hash-table :test #'equal))
         (context (eon-module-resolve (cons module eon-modules)))
         (resolution (eon-module-resolve (list module)))
         (context-entry (assq module (plist-get context :skipped)))
         (entry (or context-entry (car (plist-get resolution :skipped)))))
    (when entry
      (let ((details (eon-module--conflict-messages
                      (if context-entry context resolution) module)))
        (error "Cannot load %S: %s%s" (car entry) (cdr entry)
               (if details (concat "\n" (string-join details "\n")) ""))))
    (dolist (planned (plist-get resolution :load))
      (eon-module--load planned))))

(with-eval-after-load 'eon
  (keymap-set ctl-z-x-map "m" #'eon-load-module))

(defun eon--module-setup-file ()
  "Return the user module setup file, or the shipped setup if absent."
  (let ((user-setup (expand-file-name "eon-setup-modules.el" eon-user-dir)))
    (if (or (file-exists-p user-setup) (file-symlink-p user-setup))
        user-setup
      (expand-file-name "eon-setup-modules.el" eon-root-dir))))

(defun eon--read-module-selection ()
  "Read the saved setup and return its validated module list."
  (let* ((file (eon--module-setup-file))
         (unset (make-symbol "unset"))
         (eon-modules unset))
    (load file nil t t)
    (when (eq eon-modules unset)
      (error "%s did not set eon-modules" file))
    (unless (and (proper-list-p eon-modules) (cl-every #'symbolp eon-modules))
      (error "%s must set eon-modules to a proper list of module symbols" file))
    eon-modules))

(setq eon-modules (eon--read-module-selection))

(defun eon-load-modules (&optional modules-list)
  "Load each EON module from MODULES-LIST, defaulting to `eon-modules'.

Dependencies are loaded first, conflicting modules are skipped.
If one module fails, report the error and continue loading the rest.
Interactively, reload the saved module setup first."
  (interactive
   (progn (setq eon-modules (eon--read-module-selection)) nil))
  (let* ((eon-module--plan-metadata (make-hash-table :test #'eq))
         (eon-module--active-cache (make-hash-table :test #'equal))
         (resolution (eon-module-resolve (or modules-list eon-modules)))
         (modules (plist-get resolution :load))
         (skipped (plist-get resolution :skipped))
         loaded)

    ;; Report modules skipped by dependency/conflict resolution.
    (dolist (message (eon-module--conflict-messages resolution))
      (eon--warning message))
    (dolist (entry skipped)
      (eon--warning
       (format "Skipped module %S: %s"
               (car entry)
               (cdr entry))
       :error))

    ;; Load unaffected modules
    (dolist (module modules)
      (if-let* ((missing (cl-find-if-not
                          (lambda (required)
                            (and (memq required loaded) (featurep required)))
                          (eon-module-requires module))))
          (eon--warning
           (format "Skipped module %S: prerequisite %S did not load"
                   module missing))
        (condition-case-unless-debug err
            (progn (eon-module--load module) (push module loaded))
          (error
           (eon--warning (format "Failed to load %S: %s"
                                 module (error-message-string err)))))))))

;; Trigger loading of modules
(eon-load-modules eon-modules)

;; _____________________________________________________________________________
(provide 'eon-init)
;;; eon-init.el ends here
