;;; pel_keys.el --- PEL key binding definitions  -*-lexical-binding: t; -*-

;; Copyright (C) 2020-2026  Pierre Rouleau

;; Author: Pierre Rouleau <prouleau001@gmail.com>

;; This file is part of the PEL package
;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;;---------------------------------------------------------------------------
;;; Commentary:
;;
;;* Overview
;;  ========
;;
;; Code navigation: the layout of this file supports Emacs outline mode.  Use
;; `outline-minor-mode' (<f11> M-l) with `lispy' mode active to hide all text
;; except the section headings to get a quick overview of the structure of
;; this code.  With PEL, type:
;;
;;  - <f2> t   : to hide the entire body of code, showing only the titles
;;  - <f2> a   : to restore all code.
;;
;; This file defines most PEL key bindings, with some defined by the pel-skels
;; files and by pel__hydra file.
;;
;; This file is *only* loaded by `pel-init', nothing else.
;; This way, time is only spent when `pel-init' is executed, not when
;; Emacs starts.
;;
;; Note: the file and feature name has been selected so that the file name
;;       sorts after all other pel files but before pel.el to help ensure
;;       a byte-compilation order when the package system byte-compiles them
;;       during installation.  The use of an underscore in the file name is
;;       a little unusual in the Emacs Lisp world but provides a simple way
;;       to provide proper file name ordering.
;;

;;** Declaration of the auto-loaded interactive functions
;;   ----------------------------------------------------
;;
;; The code uses the `pel-autoload-file' macro to setup the auto-loading of
;; interactive functions.  The macro generates a call to the `autoload'
;; function and also generates a call to `declare-function' to prevent
;; byte-compiler warnings on code that reference the interactive functions
;; that are autoloaded.  The `declare-function' form does not generate any
;; extra code: it is removed by the byte-compiler, but it prevents the
;; warnings.
;;
;; Some of the defun forms in this file are not top-level forms and are
;; declared inside a conditional form.  For those, the byte-compiler would
;; generate a warning since it cannot guarantee the existence of the
;; functions.  Therefore these defun forms are followed by `declare-function'
;; forms.  The logic must therefore be correct to ensure the existence of the
;; function at run-time.

;;** Major Mode setup
;;   ----------------
;;
;; Each major mode supported by PEL is initialized when its corresponding
;; `pel-use-<mode>' user-option is turned on.
;;
;; Each major mode has a `pel-<mode>-activates-minor-modes' user-option that
;; identifies the minor-modes that must be automatically activated for the
;; major mode.  These user-options are accessed via the `pel-config-major-mode'
;; macro.

;;** Minor Modes
;;   -----------
;;
;; The definition of minor mode symbols must be done prior to the definition
;; of any major mode, since the user may request the automatic activation of a
;; minor mode for a given major mode and the `pel-config-major-mode' macro checks
;; the validity of the minor mode symbols by calling the function
;; `pel--check-minor-modes-in'.  That issues a warning if the minor mode
;; symbol is not loaded, it does not prevent Emacs from starting but the
;; warning message will be annoying.  This check is not absolutely necessary
;; but it prevents undetected invalid entries in the customization.

;;** Package Installation
;;   --------------------
;;
;; The code uses the following macros and functions  to control package installation:
;;
;; - `pel-ensure-package-elpa'  Installs an elpa-compliant package in the elpa
;;                              directory infra-structure when PEL is not
;;                              running in fast-startup mode.
;;
;; - `pel-install-github-file'  Installs a file from source stored in Github.
;;                              Used to install a file that is not an elpa
;;                              compliant package.  The file is stored in the
;;                              PEL utils directory.
;;
;; - `pel-install-github-files' Installs multiple files from source stored in
;;                              Github.  Used to install several files from a
;;                              *package* stored in GitHub that is not
;;                              elpa-compliant.  The files are stored in the
;;                              PEL utils directory.

;;** Delayed evaluation
;;   ------------------
;;
;; The code uses the following functions to delay execution:
;;
;; - `pel-eval-after-load' : macro that evaluates its BODY after the
;;                           specified FEATURE was loaded.  Useful to
;;                           extend or configure a major or minor mode.
;;                           This macro extends `with-eval-after-load' with
;;                           protection against error and formatted error
;;                           messages.
;;
;; - `with-eval-after-load' does the same with less error handling; it is used
;;                          in cases where less code is part of its BODY.
;;

;;;---------------------------------------------------------------------------
;;; Dependencies:
;;
(require 'pel--base)    ; use: `pel-system-is-macos-p'
;;                      ;      `pel-system-is-windows-p'
;;                      ;      `pel-emacs-is-a-tty-p'
;;                      ;      `pel-toggle'
;;                      ;      `pel-mode-toggle-arg'

(require 'pel--install) ; use: `pel-autoload-file'
;;                      ;      `pel-ensure-package-elpa'
;;                      ;      `pel-eval-after-load'
;;                      ;      `pel-install-github-file'
;;                      ;      `pel-install-github-files'
;;                      ;      `pel-require'
;;                      ;      `pel-require-after-init'
;;                      ;      `pel-require-at-load'
;;                      ;      `pel-set-auto-mode'
;;                      ;      `pel-soft-require-or-warn'

(require 'pel--indent)  ; use: `pel-indentation-width-control-variables',
;;                      ;      `pel-indentation-other-control-variables',
;;                      ;      `pel-tab-width-control-variables'.
(eval-when-compile
  (require 'pel--macros))  ; use: `pel-setq', `pel-seq-default'
(require 'pel--keys-macros) ; use: `pel-config-major-mode'
;;                          ;      `pel--set-indent-control-variables'.
(require 'pel--options) ; use: all `pel-use-...' variables identify what to use.
;;                      ;      also defines a set of utility functions to deal with
;;                      ;      the options: pel-auto-complete-help
;;                      ; use: `pel-emacs-is-graphic-p'
(require 'pel--process) ; use: `pel-is-os-launched-gui-p'

(eval-when-compile
  (require 'cl-macs))   ; use: `cl-eval-when'

(defvar pel-filename-at-point-finders)  ; prevent warnings

;;; --------------------------------------------------------------------------
;;; Code:

;; Debugging code  - Indetify how Org Mode is autoloaded
;; Uncomment the following code to detect why org-mode is auto-loaded

;; (add-hook 'after-load-functions
;;           (lambda (file)
;;             (when (string-match-p "org" file)
;;               (message "Org loaded by file: %s" file)
;;               (backtrace))))


;; ---------------------------------------------------------------------------
;;* Install Future-Proof Packages
;;  =============================
;;
;; Once you have PEL running and are comfortable with it, you should
;; activate the `pel-future-proof' user option.
(when pel-future-proof
  ;; - To ensure that the elpa signatures expiry becomes a problem
  ;;   install gnu-elpa-keyring-update.
  (pel-ensure-package-elpa gnu-elpa-keyring-update from: gnu)
  (push 'gnu-elpa-keyring-update pel-elpa-packages-to-keep)

  ;; Install Emacs backward compatibility package if required
  (unless pel-emacs-29-or-later-p
    (pel-ensure-package-elpa compat from: gnu)
    (push 'compat pel-elpa-packages-to-keep)))

;; ---------------------------------------------------------------------------
;;* Setup GUI launched Emacs environment
;; =====================================
(defvar pel--init-called-once nil
  "Remembers that `pel-init' was called.  DO NOT MODIFY!")

(unless pel--init-called-once
  (when (pel-is-os-launched-gui-p)
    ;; A GUI Emacs is running! Set up its process environment from user-option.
    (when (and (require 'pel-process nil 'noerror)
               (fboundp 'pel-process-update-environment-from))
      (pel-process-update-environment-from pel-gui-process-environment)))
    (setq pel--init-called-once t))

;; ---------------------------------------------------------------------------
;;* Activation Macro
;;  ================

(defmacro pel-defer-run (fun &optional after-load: feature)
  "Defer execution of FUN, optionally executing it when FEATURE loads."
  (declare (indent 2))
  (ignore after-load:)
  (if feature
      ;; if a feature is identified defer execution of FUN when the feature
      ;; loads.
      `(if after-init-time
           (pel-eval-after-load ,feature
             (,fun))
         (add-hook 'after-init-hook
                   (lambda ()
                     (pel-eval-after-load ,feature
                         (,fun)))
                   :append))
    ;; If no feature is identified, execute function directly.
    `(if after-init-time
         (,fun)
       (add-hook 'after-init-hook (function ,fun) :append))))


;; ---------------------------------------------------------------------------
;;* Configure PEL-level autoloading
;;  ===============================

;; autoload all PEL functions
(require 'pel-autoload)
(if (fboundp 'pel--autoload-init)
    (pel--autoload-init)
  (display-warning 'pel_keys "pel--autoload-init is not bound!" :error))

;; ---------------------------------------------------------------------------
;;* Control Emacs prompting
;;  =======================
(when pel-prompt-accept-y-n
  ;; Use 'y'/'n' or SPC/DEL instead of 'yes'/'no'
  (fset 'yes-or-no-p 'y-or-n-p))

;; ---------------------------------------------------------------------------
;;* Dual Environment Check
;;  ======================
;;
;; When Emacs is running in graphic mode, verifies if the dual environment has
;; been requested and if so if it is set properly, activating it if necessary
;; and warning user on any remaining issue.  Don't do it in terminal mode
;; because the terminal mode always uses the same files as Emacs usually does.
;; Schedule this check for some time after the initialization to prevent
;; slowing down Emacs startup.
(declare-function pel-check-dual-environment "pel-check" ())

;; In graphical Emacs, check when any dual-environment flag is enabled.
;; Delay the check by three seconds.  Consistent flags do not require
;; loading the setup implementation.
(when (and pel-emacs-is-graphic-p
           (or pel-support-dual-environment
               (bound-and-true-p pel-init-support-dual-environment-p)
               (bound-and-true-p
                pel-early-init-support-dual-environment-p)))
  (run-with-idle-timer 1 nil (function pel-check-dual-environment)))

;; ---------------------------------------------------------------------------
;;* Initialize Emacs source-directory if possible
;;  =============================================
(when pel-emacs-source-directory
  (if (file-directory-p pel-emacs-source-directory)
      (let ((src-subdir-name (expand-file-name "src" pel-emacs-source-directory)))
        (if (file-directory-p src-subdir-name)
            (setq source-directory pel-emacs-source-directory)
          (display-warning 'pel_keys
                           (format "\
Can't set Emacs source directory using %s : %s is not a directory!"
                                   pel-emacs-source-directory
                                   src-subdir-name)
                           :error)))
    (display-warning 'pel_keys
                     (format "\
Can't set Emacs source directory using %s : it's not a directory!"
                             pel-emacs-source-directory)
                     :error)))

;; ---------------------------------------------------------------------------
;;* PEL Modifier keys on different OS
;;  =================================
;;
;; Ideally, mostly used keybindings are available on all platforms and
;; keyboards, with an easy to use layout.
;; The following is describing the use of modifier keys in the PEL system
;; so far.
;;
;; ======== ==== ======== ======== ============== =========== ===========
;; Modifier Symb Explicit Explicit 'darwin (gr)   'darwin (t) 'windows-nt
;;               Key      Key
;; ======== ==== ======== ======== ============== =========== ===========
;; Control  C-   Control  Control  Control        Control     Control
;; Meta     M-                     Option         Option      Alt
;; Shift    S-                     Shift          Shift       Shift
;; Hyper    H-   C-x @ h                          Fn          Menu/App
;; Super    s-   C-x @ s                          Command⌘
;; Alt      A-   C-x @ a  C-x 8
;; ======== ==== ======== ======== ============== =========== ===========

;; Use the macOS Function key (Fn) as emacs Hyper modifier
;;   Note: this does not work on the terminal based emacs,
;;         only on the graphics, Carbon-based emacs.
(when (and pel-system-is-macos-p
           pel-emacs-is-graphic-p)
  (pel-setq ns-function-modifier 'hyper))

;; On Windows, the Ctrl-Alt key combination works with letter keys
;; but does not work with the <right>, <left>, <up> and <down> keys.
;; As a work-around, this maps the apps key (between the right Windows
;; and Ctrl keys) to hyper and ensure that we add an extra binding
;; with hyper for the C-M-arrow keys.
(when pel-system-is-windows-p
  ;; The following do not seem to work:
  ;; - Ref: http://ergoemacs.org/emacs/emacs_hyper_super_keys.html
  ;; (setq w32-pass-lwindow-to-system nil)
  ;; (setq w32-lwindow-modifier 'hyper)     ; Left Windows Key  := hyper
  ;; (setq w32-pass-rwindow-to-system nil)
  ;; (setq w32-rwindow-modifier 'super)     ; Right Windows key := super
  ;; but this works:
  (pel-setq w32-pass-apps-to-system nil)
  (pel-setq w32-apps-modifier 'hyper))      ; Menu/App key      := hyper

;; ---------------------------------------------------------------------------
;;* Preserve negative-argument with C-- and C-_
;;  ===========================================
;;
;; When running Emacs inside a terminal, the key C-- is not available since
;; there is no "Control -" in ASCII.  On macOS, the terminal shells generate
;; the C-_ key when C-- is typed.  Unfortunately C-_ is mapped to `undo' by
;; default, preventing quick access to the negative argument in a Control key
;; chord.  By mapping C-_ to `negative-argument' we solve the problem.
;; We do it in graphics mode also, for consistency.
;;
;; PEL also bind M-_  to `negative-argument' to help accessing it when
;; the Meta key specifiers is used, to maintain typing velocity.
;;
;; PEL reserved key::  (kbd "C-M-_")
;;
;; The last possible combination, C-M-_ is *not* bound to the
;; negative-argument function.  Instead it is *reserved* as a special
;; key sequence to use with a "lossless keyboard input" package such as
;; term-key.el to add ability to bind keys that are normally not accessible
;; in terminal mode.

(defun pel-bind-negative-argument ()
  "Bind \\='C-_\\=' and \\='M-_\\=' to `negative-argument'.
Done in this function to allow advising libraries that remap these keys."
  (global-set-key (kbd "C-_") 'negative-argument)
  (global-set-key (kbd "M-_") 'negative-argument))

;; apply the binding - the function can be used also later - if needed
;; to advise functions in other libraries.
(pel-bind-negative-argument)

;; ---------------------------------------------------------------------------
;;* Adjust behaviour of the delete key if required
;;  ==============================================
;;
(when (and (pel-emacs-is-a-tty-p)
           pel-force-normal-erase-is-backspace-off-in-terminal)
  (run-with-idle-timer
   (if (integerp pel-force-normal-erase-is-backspace-off-in-terminal)
       pel-force-normal-erase-is-backspace-off-in-terminal
     1)
   nil
   (lambda ()
     (normal-erase-is-backspace-mode -1)
     (message "FORCING (normal-erase-is-backspace-mode -1)"))))

;; ---------------------------------------------------------------------------
;;* Activate Recursive minibuffer editing if required
;;  =================================================
(when pel-allow-recursive-minibuffer
  (setq enable-recursive-minibuffers t)
  (minibuffer-depth-indicate-mode 1))
;; ---------------------------------------------------------------------------
;;* Enhance the behaviour of some Emacs standard commands
;;  =====================================================
;;
;;** comment-dwim
;;   add support for M-0 M-; to comment current line
(global-set-key (kbd "M-;") 'pel-comment-dwim)

;;** Insert empty line above
(global-set-key (kbd "M-L") 'pel-insert-line-above)

;;** ibuffer
;; Replace `list-buffer' by the nicer, more flexible and more
;; powerful `ibuffer'. Show in current window, not other one.
(global-set-key "\C-x\C-b" 'ibuffer)

;;** Yank Operation
;;
;; PEL provides a basic yank command that behaves as Emacs standard yank
;; or as text replacement when the buffer is in overwrite mode.
;; This behaviour is controlled by the `pel-activate-overwrite-yank' user
;; option, which initializes the buffer local `pel--activate-overwrite-yank'.
;; That can be further modified dynamically in each buffer by execution of the
;; `pel-toggle-overwrite-yank' command.

(global-set-key (kbd "C-y") 'pel-overwrite-yank)
;; ---------------------------------------------------------------------------
;;* Setting the mode of a fundamental-mode buffer
;;  =============================================
;;
;; Lots of script files have no extension and there's no logic in the
;; `auto-mode-alist' to identify the mode the buffer should use.
;; For those buffer you can type the <f12> key, which will prompt for
;; a major-mode to use, providing potential choices.  Once a major mode is
;; selected that command binding is no longer available if PEL is controlling
;; the selected major mode.
;;
;; The mode selection is done by the logic of pel-as, which is aliased to the
;; shorter name `as'.

(global-set-key (kbd "<f12>") 'pel-as)
(when pel-has-alias-as
  (defalias 'as 'pel-as "Select major mode for the buffer."))

;; ---------------------------------------------------------------------------
;;* Instrument `compilation-mode'
;;  =============================
(defun pel-help-compilation-mode (&optional open-github-page-p)
  "Open The `compilation-mode' PDF.
Open GitHub file if OPEN-GITHUB-PAGE-P IS non-nil."
  (interactive "P")
  (pel-help-open-pdf "compilation-mode" open-github-page-p))

(declare-function pel-compile-info      "pel-compile" ())
(declare-function pel-compile-customize "pel-compile" ())

(pel-eval-after-load compile
  (when (boundp 'compilation-mode-map)
    (define-key compilation-mode-map
                (kbd "<f12> <f1>") #'pel-help-compilation-mode)
    (define-key compilation-mode-map
                (kbd "<f12> <f2>") #'pel-compile-info)
    (define-key compilation-mode-map
                (kbd "<f12> <f3>") #'pel-compile-customize)))
(pel-eval-after-load comint
  (when (boundp 'comint-mode-map)
    (define-key comint-mode-map
                (kbd "<f12> <f1>") #'pel-help-compilation-mode)
    (define-key comint-mode-map
                (kbd "<f12> <f2>") #'pel-compile-info)
    (define-key comint-mode-map
                (kbd "<f12> <f3>") #'pel-compile-customize)))

;; ---------------------------------------------------------------------------
;;* Binding for Greek Letters
;;  =========================

(defconst pel-latin-to-greek
  '(
    ("a" . "α")
    ("b" . "β")
    ("c" . "χ")
    ("d" . "δ")
    ("e" . "ε")
    ("f" . "ϕ")
    ("g" . "γ")
    ("h" . "η")
    ("i" . "ι")
    ("j" . "φ")
    ("k" . "κ")
    ("l" . "λ")
    ("m" . "μ")
    ("n" . "ν")
    ("o" . "ο")
    ("p" . "π")
    ("q" . "θ")
    ("r" . "ρ")
    ("s" . "σ")
    ("t" . "τ")
    ("u" . "υ")
    ("w" . "ω")
    ("x" . "ξ")
    ("y" . "ψ")
    ("z" . "ζ")
    ("A" . "Α")
    ("B" . "Β")
    ("C" . "Χ")
    ("D" . "Δ")
    ("E" . "Ε")
    ("F" . "Φ")
    ("G" . "Γ")
    ("H" . "Η")
    ("I" . "Ι")
    ("J" . "Φ")
    ("K" . "Κ")
    ("L" . "Λ")
    ("M" . "Μ")
    ("N" . "Ν")
    ("O" . "Ο")
    ("P" . "Π")
    ("Q" . "Θ")
    ("R" . "Ρ")
    ("S" . "Σ")
    ("T" . "Τ")
    ("U" . "Υ")
    ("W" . "Ω")
    ("X" . "Ξ")
    ("Y" . "Ψ")
    ("Z" . "Ζ"))
  "Maps latin ASCII letter to the Greek equivalent.")

(defun pel-bind-greek-to (prefix)
  "Add bindings for Greek letters under specified PREFIX."
  (dolist (latin.greek pel-latin-to-greek)
    (define-key
      key-translation-map
      (kbd
       (format "%s %s"
               prefix (car latin.greek)))
      (cdr latin.greek))))

(pel-bind-greek-to "<f6> g")
(when pel-activate-f9-for-greek
  (pel-bind-greek-to "<f9>"))

;; ---------------------------------------------------------------------------
;;* PEL Top Level key prefix definitions - F11 and variations
;;  =========================================================

;; <f11> Global key prefixes used for multiple packages:
(define-pel-global-prefix pel:     (kbd "<f11>"))
(define-pel-global-prefix pel2:    (kbd "<M-f11>"))
(define-pel-global-prefix pel:help (kbd "<f11> ?"))
(define-pel-global-prefix pel:repeat (kbd "<f11> <f5>"))
(define-pel-global-prefix pel:cfg-goto (kbd "M-g <f4>"))

;; ---------------------------------------------------------------------------
;;* Optional Extra Package Management Support
;;  =========================================
;;
;;** Install quelpa if requested.
;;
;; Done early because some other packages are installed by quelpa.
;;
;; The installation of quelpa is done using a method suggested in its
;; documentation at:
;;  https://github.com/quelpa/quelpa/blob/master/README.org#installation
(when pel-use-quelpa
  (require 'package)
  (when (fboundp 'package-installed-p)
    (unless (package-installed-p 'quelpa)
      (condition-case err
          (with-temp-buffer
            (url-insert-file-contents "https://raw.githubusercontent.com/quelpa/quelpa/master/quelpa.el")
            (eval-buffer)
            (with-no-warnings
              (quelpa-self-upgrade)))
        (error
         (display-warning 'pel-quelpa
                          (format "Error in quelpa installation: skipping quelpa bootstrap: %s" err)))))))

(when pel-use-package-lint
  (pel-ensure-package-elpa package-lint from: melpa))
(when pel-use-flycheck-package
  (pel-ensure-package-elpa flycheck-package from: melpa))
(when pel-use-elx
  (pel-ensure-package-elpa elx from: melpa))
(when pel-use-s
  (pel-ensure-package-elpa s from: melpa))

;; ---------------------------------------------------------------------------
;;* Tree-Sitter Support
;;  ===================
;;
;; PEL supports tree-sitter starting at Emacs 30.  The `pel-use-tree-sitter'
;; user-option is forced to nil for earlier versions.

(when pel-use-tree-sitter
  (if pel-emacs-has-dynamic-module-support-p
      (if (and
           (fboundp 'treesit-available-p)
           (treesit-available-p))
          (progn
            ;; Get language grammars
            (pel-ensure-package-elpa tree-sitter-langs from: melpa)

            ;; For some reason the treesit-extra-load-path variable is not always
            ;; set to the list of directories where tree sitter language dynamic
            ;; libraries are located.  If pel-treesit-load-path is non-nil then
            ;; append it to the treesit-extra-load-path variable
            (when (and (boundp 'treesit-extra-load-path)
                       pel-treesit-load-path)
              (setq treesit-extra-load-path
                    (append treesit-extra-load-path pel-treesit-load-path)))
            ;; remember that PEL can now use tree-sitter modes.
            (setq pel-uses-tree-sitter t))
        (display-warning 'emacs-build
                         "Can't use tree-sitter:
Emacs must be compiled with --with-tree-sitter but it's not."))
    (display-warning 'pel-package-install
                     "Can't install tree-sitter:
Tree-sitter requires Emacs built with dynamic module support.
Your version of Emacs does not support dynamic module.")))

;; ---------------------------------------------------------------------------
;;* File Format Parsing Support
;;  ===========================
(pel-set-auto-mode conf-unix-mode     for: ".repo")
(pel-set-auto-mode java-mode          for: ".permission" )
(pel-set-auto-mode conf-javaprop-mode for: ".properties")
;; conf-mode further parses the file and selects an appropriate sub-mode.
(add-to-list 'auto-mode-alist  '(".+rc\\'" . conf-mode))
;; files like /etc/ssh/ssh_config
(add-to-list 'auto-mode-alist  '(".+config\\'" . conf-mode))
(when pel-system-is-linux-p
  ;; prevent Linux crypto-policy files to be opened as Pike programming language files.
  (add-to-list 'auto-mode-alist
               '("/usr/share/crypto-policies/policies/modules/.+\\.pmod\\'"
                 . conf-mode)))

(when pel-use-ini
  (pel-install-github-file "pierre-rouleau/ini.el/master" "ini.el"))
(when pel-use-emacs-toml
  (pel-ensure-package-elpa toml from: melpa)
  (unless pel-use-tomlparse
    (pel-major-mode-use-tree-sitter 'toml-mode 'toml-ts-mode)))
(when pel-use-tomlparse
  ;; This is only available when tree-sitter is available and
  ;; pel-use-tree-sitter is t.
  (pel-install-github-file "johannes-mueller/tomlparse.el/master"
                           "tomlparse.el")

  ;; Use toml-ts-mode instead of Emacs standard `conf-toml-mode'
  (pel-set-auto-mode toml-ts-mode for: ".toml")

  ;; [:todo 2025-04-09, by Pierre Rouleau: May have to do the following code.
  ;;                    But I'm not sure it's required.]
  ;; (add-to-list
  ;;  'treesit-language-source-alist
  ;;  '(toml "https://github.com/tree-sitter-grammars/tree-sitter-toml"))
  ;; (treesit-install-language-grammar "toml"
  ;;                                   (expand-file-name
  ;;                                    "tree-sitter"
  ;;                                    user-emacs-directory))

  ;; [:todo 2025-04-09, by Pierre Rouleau: not sure if the following is needed]
  (pel-autoload-function "tomlparse" for:
    tomlparse-file
    tomlparse-buffer
    toml-string))

(when pel-use-kconfig
  (pel-install-github-file "delaanthonio/kconfig-mode/master" "kconfig-mode.el")
  (pel-set-auto-mode kconfig-mode for:
                     "Kconfig"
                     "Kconfig.debug"
                     "Kconfig.board"
                     "Kconfig.soc")
  (pel-autoload-file kconfig-mode for: kconfig-mode))
(when pel-use-dockerfile
  (pel-ensure-package-elpa dockerfile-mode from: melpa))

;; ---------------------------------------------------------------------------
;;* EditorConfig Support
;;  ====================
(when pel-use-editor-config
  (pel-ensure-package-elpa  editorconfig from: melpa)
  (pel-require-after-init editorconfig 1)
  (pel-eval-after-load editorconfig
    (if (fboundp 'editorconfig-mode)
        (editorconfig-mode 1)
      (user-error "Failed loading editorconfig"))))

;; ---------------------------------------------------------------------------
;;* Visual Effect -- Font Control, Graphics Applications
;;  ====================================================

(when pel-emacs-is-graphic-p
  ;; Activate the all-the-icons package to get nice icons in graphics mode if
  ;; requested.
  ;;
  ;; NOTE: you must install the icons manually by executing:
  ;;       M-x all-the-icons-install-fonts
  ;;
  (when (or pel-use-all-the-icons
            pel-use-all-the-icons-ibuffer
            pel-use-all-the-icons-dired
            pel-use-all-the-icons-ivy
            pel-neotree-font-in-graphics)
    (pel-ensure-package-elpa all-the-icons from: melpa))

  (when pel-use-all-the-icons-ibuffer
    (pel-ensure-package-elpa  all-the-icons-ibuffer)
    (pel-require-after-init all-the-icons-ibuffer 1)
    (pel-autoload-file   all-the-icons-ibuffer for:
                         all-the-icons-ibuffer-mode)
    (pel-eval-after-load all-the-icons-ibuffer
      (all-the-icons-ibuffer-mode 1)))

  (when pel-use-all-the-icons-dired
    (pel-ensure-package-elpa  all-the-icons-dired)
    (pel-require-after-init all-the-icons-dired 1)
    (declare-function all-the-icons-dired-mode "all-the-icons-dired")
    (add-hook 'dired-mode-hook #'all-the-icons-dired-mode))

  (when pel-use-all-the-icons-ivy
    (pel-ensure-package-elpa  all-the-icons-ivy)
    (pel-require-after-init all-the-icons-ivy 1)
    (declare-function all-the-icons-ivy-setup "all-the-icons-ivy")
    (pel-defer-run all-the-icons-ivy-setup after-load: all-the-icons-ivy))

  ;; On macOS, the keys used by the OS are the same as selected here, both in
  ;; GUI mode and in terminal (TTY) mode:
  ;; - In terminal mode: the Terminal.app uses the ⌘ command keys for font size
  ;;   control (it's not Emacs that acts on them, its the Terminal.app)
  ;; - In graphics mode the same keys handled by Emacs: the Super modifier is
  ;;   assigned to the ⌘ Command key.
  (when pel-system-is-macos-p
    ;; Bind the face-remap commands. The face-remap package
    ;; is part of Emacs standard distribution.
    (global-set-key (kbd "s-=")             #'text-scale-adjust)
    (global-set-key (kbd "s-+")             #'text-scale-adjust)
    (global-set-key (kbd "s--")             #'text-scale-adjust)
    (global-set-key (kbd "s-0")             #'text-scale-adjust)
    ;; Load the pel-font file only as needed.
    ;; Configure the pel-font commands as autoload.
    (pel-autoload-file pel-font for:
                       pel-font-increase-size-all-buffers
                       pel-font-decrease-size-all-buffers
                       pel-font-reset-size-all-buffers)
    (global-set-key (kbd "<s-kp-add>")      'pel-font-increase-size-all-buffers)
    (global-set-key (kbd "<s-kp-subtract>") 'pel-font-decrease-size-all-buffers)
    (global-set-key (kbd "<s-kp-0>")        'pel-font-reset-size-all-buffers))

  ;; Graphics packages.
  (when pel-use-el-easydraw
    (pel-quelpa-install
      (el-easydraw :fetcher git
                   :url
                   "https://github.com/misohena/el-easydraw.git"))))

;; ---------------------------------------------------------------------------
;;* Visual Effect -- delight - control mode lighters
;;  ================================================
(when pel-use-delight
  (pel-ensure-package-elpa delight from: melpa)
  (when (and pel-delight-specs
             (fboundp 'delight))
    (delight pel-delight-specs)))
(unless (string= pel-electric-pair-lighter "")
  (add-to-list 'minor-mode-alist
               (list 'electric-pair-mode pel-electric-pair-lighter)))

;; ---------------------------------------------------------------------------
;;* Navigation Help
;;  ===============

;;** ace-link
;;   --------
;;
;; ace-link provides quick navigation in info-mode, help-mode, woman-mode,
;; eww-mode, compilation-mode, Custom mode and several other.
;; In these modes, the 'o' key puts a letter to identify the target links.
;; See URL https://github.com/abo-abo/ace-link
;; Delay its loading 1.5 seconds since it's normally not needed right away.
(when pel-use-ace-link
  (pel-ensure-package-elpa     ace-link from: melpa)
  (pel-require-after-init ace-link 1.5)
  (pel-eval-after-load    ace-link
    (if (fboundp 'ace-link-setup-default)
        (ace-link-setup-default)
      (display-warning 'pel-use-ace-link
                       "ace-link-setup-default is void"
                       :error))))

;;** avy: fast movement with char based decision tree
;;   ------------------------------------------------
;;
;; The avy package provides quick navigation inside any buffer and across
;; windows. See URL https://github.com/abo-abo/avy
(when pel-use-avy
  (pel-ensure-package-elpa avy from: melpa)
  (pel-autoload-file avy for:
                     avy-goto-char
                     avy-goto-char-2
                     avy-goto-char-timer
                     avy-goto-line
                     avy-goto-word-1
                     avy-goto-word-0)
  ;; Since avy uses home row keys for targets, the bindings also use keys
  ;; that are on the home row (at least for the single key bindings).
  ;; This helps speed the typing.  The meta key is used with some extra
  ;; bindings using the control key in graphics mode (since these keys are
  ;; not available in terminal mode).
  (when pel-emacs-is-graphic-p
    (global-set-key (kbd "C-:")   'avy-goto-char)
    (global-set-key (kbd "C-'")   'avy-goto-char-2))
  (global-set-key (kbd "M-G")     'avy-goto-char)
  (global-set-key (kbd "M-g M-c") 'avy-goto-char)
  (global-set-key (kbd "M-H")     'avy-goto-char-2)
  (global-set-key (kbd "M-g M-j") 'avy-goto-char-2)
  (global-set-key (kbd "M-g f")   'avy-goto-line)
  (global-set-key (kbd "M-g l")   'avy-goto-line)
  (global-set-key (kbd "M-g w")   'avy-goto-word-1)
  (global-set-key (kbd "M-g e")   'avy-goto-word-0))

;;** Calc
;;   ----
(when pel-use-calc

  (defun pel-calc-set-gnuplot-device ()
    "Return gnuplot device identified by customization and environment."
    (let ((gnuplot-device pel-calc-gnuplot-device))
      (when (listp pel-calc-gnuplot-device)
        (setq gnuplot-device (getenv (or (car-safe pel-calc-gnuplot-device)
                                         "")))
        (setq gnuplot-device (or gnuplot-device (nth 1 pel-calc-gnuplot-device)
                                 nil)))
      ;; Return only a string or nil: nothing else
      (when (stringp gnuplot-device)
        gnuplot-device)))
  (declare-function pel-calc-set-gnuplot-device "pel_keys")

  (pel-setup-major-mode calc :no-ts
    features: calc
    at-init:
    (define-pel-global-prefix pel:for-calc   (kbd "<f11> SPC SPC C"))

    after-feature-load:
    ;; For some reason, trying to setup F12 right when calc loads does not
    ;; work, but works when waiting some time; probably because it takes a
    ;; bit of time to setup the key map.
    (run-at-time 3 nil (lambda ()
                         (pel-local-set-f12 'pel:for-calc)))
    (define-pel-global-prefix pel:calc-mode-help  (kbd "<f11> SPC SPC C ?"))
    (define-key pel:calc-mode-help "i" 'calc-info)
    (let ((gnuplot-device (pel-calc-set-gnuplot-device)))
      (when (and gnuplot-device
                 (boundp 'calc-gnuplot-default-device))
        (setq calc-gnuplot-default-device gnuplot-device)))))

;;** Calendar
;;   --------
(define-pel-global-prefix pel:for-calendar   (kbd "<f11> SPC SPC c"))
(define-key pel: (kbd "M-C") 'calendar)
(pel--mode-hook-maybe-call
 (lambda ()
   (pel-local-set-f12 'pel:for-calendar))
 'calendar-mode 'calendar-mode-hook)
(define-pel-global-prefix pel:diary     (kbd "<f11> M-D"))
(define-key pel:diary (kbd "M-A")  'appt-activate)

;;** Combobulate -- Tree Sitter Based operations
;;   -------------------------------------------
(when pel-use-combobulate
  ;; Unfortunately package-installed-p is auto-loaded only on Emacs >= 29.1
  (require 'package)
  (when (fboundp 'package-installed-p)
    (unless (package-installed-p 'combobulate)
      (pel-quelpa-install
          (combobulate :fetcher git
                       :url
                       "https://github.com/mickeynp/combobulate.git")))))

;;** Move to 2-spaces, empty-/lines
;;   ------------------------------

(global-set-key (kbd "M-g M-SPC") 'pel-search-two-spaces)
(global-set-key (kbd "M-g M-RET") 'pel-search-empty-line)

;;** Move to symbol using imenu and Ido prompting
;;   --------------------------------------------


(global-set-key (kbd "M-g ?")   'pel-show-goto-symbol-settings)
(global-set-key (kbd "M-g i")   'imenu)
(global-set-key (kbd "M-g M-i") 'imenu)
(global-set-key (kbd "M-g h")   'pel-goto-symbol)
(global-set-key (kbd "M-g M-h") 'pel-goto-symbol)
(define-key pel:cfg-goto "h" 'pel-select-goto-symbol-UI)

(when pel-use-imenu-anywhere
  (pel-ensure-package-elpa imenu-anywhere from: melpa)
  (global-set-key (kbd "M-g y")    'pel-goto-symbol-any-buffer)
  (global-set-key (kbd "M-g M-y")  'pel-goto-symbol-any-buffer)
  (define-key pel:cfg-goto "y" 'pel-select-goto-symbol-any-buffer-UI))

;; pel-flimenu-mode is always available it displays info if flimenu-mode
;; is not available
(define-key pel:cfg-goto "f" 'pel-imenu-toggle-flatten)
(define-key pel:cfg-goto "o" 'pel-imenu-toggle-follows-order)
(define-key pel:cfg-goto "p" 'pel-imenu-toggle-popup)
(define-key pel:cfg-goto "R" 'pel-imenu-toggle-auto-rescan)

;; ---------------------------------------------------------------------------
;;** Dynamic configurations
;;   ----------------------
;; <f11> <f4> will be used for commands that change the behaviour of
;; some basic operations, such as yank.

(define-pel-global-prefix pel:change (kbd "<f11> <f4>"))

(define-key pel:change (kbd "C-y") 'pel-toggle-overwrite-yank)

;; ---------------------------------------------------------------------------
;;** Dired Extensions
;;   ----------------
(define-pel-global-prefix pel:for-dired (kbd "<f11> SPC M-D"))
;;
;; activate the <f12> key binding for dired
(pel--mode-hook-maybe-call
 (lambda ()
   (pel-local-set-f12 'pel:for-dired))
 'dired-mode 'dired-mode-hook)

;;** Emacs ls emulation support
;;   --------------------------
(when pel-use-emacs-ls-emulation
  ;; [:todo 2026-05-07, by Pierre Rouleau: DEFER the following to when
  ;;                                       a Dired buffer opens?]
  (defvar dired-use-ls-dired)           ; prevent byte-compile warnings
  (defvar ls-lisp-use-insert-directory-program) ; ditto
  (setq dired-use-ls-dired nil)
  (require 'ls-lisp)
  (setq ls-lisp-use-insert-directory-program nil))

(when pel-use-dired-lister
  (pel-install-github-file "MichaelKazarian/dired-lister/master"
                           "dired-lister.el")
  (pel-autoload-file dired-lister for:
                     dired-lister-mode))

(when pel-use-dired-sidebar
  (pel-ensure-package-elpa dired-sidebar from: melpa)
  (pel-autoload "dired-sidebar" for: dired-sidebar-toggle-sidebar)

  (defun pel--auto-refresh-dired-sidebar ()
    "Auto-refresh dired-sidebar for local directory."
    (unless (file-remote-p default-directory)
      (auto-revert-mode 1)))
  (declare-function pel--auto-refresh-dired-sidebar "pel_keys" ())
  (add-hook 'dired-sidebar-mode-hook #'pel--auto-refresh-dired-sidebar)

  (define-key pel: (kbd "C-d") 'dired-sidebar-toggle-sidebar)
  (define-key pel:for-dired (kbd "C-d") 'dired-sidebar-toggle-sidebar))


;; Activate dired-toggle-sudo when requested
;;
;; Future, if I have time to fork and fix its code.
;;
;; (when pel-use-dired-toggle-sudo
;;   (pel-ensure-package-elpa dired-toggle-sudo from: melpa)
;;   (with-eval-after-load 'dired
;;     (when (boundp 'dired-mode-map)
;;       (require 'dired-toggle-sudo)
;;       (define-key dired-mode-map (kbd "C-c C-s") 'dired-toggle-sudo)
;;       (with-eval-after-load 'tramp
;;         (when (boundp 'tramp-default-proxies-alist)
;;           ;; Allow to use: /sudo:user@host:/path/to/file
;;           (add-to-list 'tramp-default-proxies-alist
;; 	                   '(".*" "\\`.+\\'" "/ssh:%h:")))))))

;;** dired-narrow
;;   ------------
;; When dired-narrow is used, add <f12> prefix keys to dired-narrow specific
;; commands.

(when pel-use-dired-narrow
  (pel-ensure-package-elpa dired-narrow from: melpa)
  (pel-autoload-file dired-narrow for:
                     dired-narrow
                     dired-narrow-regexp
                     dired-narrow-fuzzy)
  ;; dired-narrow commands
  (define-key pel:for-dired "s" 'dired-narrow)
  (define-key pel:for-dired "r" 'dired-narrow-regexp)
  (define-key pel:for-dired "f" 'dired-narrow-fuzzy))

(when pel-use-dired-hide-dotfiles
  (pel-ensure-package-elpa dired-hide-dotfiles from: melpa)
  (when (eq pel-use-dired-hide-dotfiles 'hide-dot-files-by-default)
    (declare-function dired-hide-dotfiles-mode "dired-hide-dotfiles")
    (add-hook 'dired-mode-hook #'dired-hide-dotfiles-mode)))

(when pel-use-dired-git-info
  (pel-ensure-package-elpa dired-git-info from: melpa)
  (when (eq pel-use-dired-git-info 'on-for-git-directories)
    (declare-function dired-git-info-auto-enable "dired-git-info")
    (add-hook 'dired-after-readin-hook #'dired-git-info-auto-enable)))

;; Bind extra keys to dired mode map
(pel-eval-after-load dired
  (defvar dired-mode-map)   ; forward declare - dired is loaded early in Emacs
  ;; Open files with OS-registered applications from Dired
  (define-key dired-mode-map "z" 'pel-open-in-os-app)
  (define-key dired-mode-map (kbd "M-RET") 'dired-find-file-other-window)


  (when pel-use-dired-lister
    (define-key dired-mode-map (kbd "M-l")   'dired-lister-mode))

  (when pel-use-dired-git-info
    (define-key dired-mode-map ")" 'dired-git-info-mode))

  (when pel-use-dired-hide-dotfiles
    (define-key dired-mode-map "/" 'dired-hide-dotfiles-mode))

  (when pel-use-dired-x
    ;; Activate extra Dired-x features when requested.
    (load "dired-x" 'noerror 'nomessage))

  (when pel-use-undo-tree
    ;; Ensure that `dired-undo' is available in Dired buffer.
    (define-key dired-mode-map (kbd "M-u")   'dired-undo)
    (define-key dired-mode-map (kbd "C-x u") 'dired-undo)
    (define-key dired-mode-map (kbd "C-/")   'dired-undo)))

;; ---------------------------------------------------------------------------
;;** PEL: Window Behaviour & operations
;;   ------------------------------------
;;
;; Uses: pel-window, which is autoloaded.
;;
;; Use multiple techniques to control creation, killing and  navigation
;; across windows.  Provide CRiSP-like function-key/cursor operations as
;; well as extra operations via 3 packages: windmove, ace-window and
;; winner-mode.  All Emacs default windows operation key bindings are
;; retained (except for 'C-x o' which is remapped to ace-window).
;; The operations are:
;;
;; - CRiSP-like operations (implemented using windmove and PEL code):
;;   - navigation: <f11> cursor     (point where to move point to)
;;   - creation  : <f11> C-cursor   (point to where to create window)
;;   - kill      : <f11> C-S-cursor (point to window to kill)
;;
;;  - ace-window assigned to 'C-x o', replacing other-window, which
;;    provides a single digit window number in the top left corner of each
;;    window when moving windows.
;;
;; - Use winner-mode (assigned to '<f11> w p' and '<f11> w n') to restore previous
;;   or next window layout.
;;
;; - '<f11> w s' based keys to resize windows with following keys:
;;   - V : increase vertical size
;;   - v : decrease vertical size
;;   - H : increase horizontal size
;;   - h : decrease horizontal size
;;
;;   Since the above are long to type, once you type one, use 'C-x z' to
;;   repeat, typing 'z' subsequently to repeat again, or even easier: <f5>.
;;   In Emacs ≥ 28.1, Type <f11> <f5> <f5> to toggle repeat-mode (see below).
;;
;; - Original window kill: 'C-x 0' and 'C-x 1'
;; - Original window split and creation: 'C-x 2' and 'C-x 3'
;;
;; - Mode Activation - cursor window movement: windmove and framemove
;; ------------------------------------------------------------------
;; In graphics mode, more keys are accessible and some of them
;; can be used with cursor keys to help navigation across Emacs
;; windows:
;;  - for Windows: H-left, H-right, H-up and H-down
;;  - for macOS  : s-left, s-right, s-up and s-down.
;;
;; Also, in graphics mode, if a (modified) version of the
;; framemove.el file is available, then we can allow the
;; window move navigation to expand moving away from the
;; current frame into the others surrounding frames.

;; windmove is part of Emacs.  It's loading is controlled by pel-window, where
;; it is used, via autoloading. Here, just identify default keybindings when
;; Emacs is running in graphics mode.  Other keybindings are defined for the
;; pel: keybinding, somewhere else in this file.
(when pel-emacs-is-graphic-p

  ;; In graphics mode provide control over cursor color and type (shape): the
  ;; logic is in the pel-cursor.el file.
  ;; Don't delay loading: it's small enough.
  (pel-soft-require-or-warn pel-cursor
    (define-key pel: (kbd  "C-c")     'pel-set-cursor-color))

  ;; Add key cursor bindings for windmove when Emacs runs in graphics mode.
  ;; The windmove package is autoloaded via the pel-window file.  It's not
  ;; enough in graphics mode: we need to either set the default bindings (and
  ;; then we force autoload of windmove) or force users to use something else
  ;; of windmove to activate its special binding.  None of this is a good
  ;; solution. So, as a compromise to delay the loading of windmove, just
  ;; defer it for a specific amount of time, and then schedule the setting of
  ;; the special binding when it is actually loaded.
  (pel-require-after-init windmove 1)
  (pel-autoload-file windmove for: windmove-default-keybindings)
  (pel-eval-after-load windmove
    (windmove-default-keybindings (if pel-system-is-macos-p
                                      'super
                                    'hyper)))
  (when pel-use-framemove
    ;; In graphics mode, bindings to go directly to another frame
    ;; without having to move through all intervening windows in current
    ;; frame.
    ;; download and byte-compile framemove if not already present.
    ;; Do it after compiling pel_keys.el, when pel-init load pel_keys.
    (pel-install-github-file "emacsmirror/framemove/master" "framemove.el")
    (pel-autoload-file framemove for:
                       fm-up-frame
                       fm-down-frame
                       fm-left-frame
                       fm-right-frame)
    (pel-eval-after-load framemove
      (when (boundp 'framemove-hook-into-windmove)
        (setq framemove-hook-into-windmove t)))
    (global-set-key  (kbd "ESC <S-up>")    'fm-up-frame)
    (global-set-key  (kbd "ESC <S-down>")  'fm-down-frame)
    (global-set-key  (kbd "ESC <S-right>") 'fm-right-frame)
    (global-set-key  (kbd "ESC <S-left>")  'fm-left-frame)
    (define-key pel: (kbd  "<S-down>")     'fm-down-frame)
    (define-key pel: (kbd  "<S-up>")       'fm-up-frame)
    (define-key pel: (kbd  "<S-left>")     'fm-left-frame)
    (define-key pel: (kbd  "<S-right>")    'fm-right-frame)))

;;*** Full Screen and Mouse Control
;;    -----------------------------
(define-key pel: (kbd      "<f11>")        'pel-toggle-frame-fullscreen)
(when (pel-emacs-is-a-tty-p)
  (define-key pel: (kbd    "<f12>")       #'xterm-mouse-mode))

;;*** Uniquify: meaningful names when multiple buffers have the same name
;;    -------------------------------------------------------------------
;; Uniquify provides meaningful names for buffers with the same name.
;; The following code snippet evolved from what's available on
;; https://github.com/bbatsov/prelude.
;; uniquify is now part of Emacs distribution.
(when pel-use-uniquify
  (pel-require-after-init uniquify 1)
  (pel-eval-after-load uniquify
    (pel-setq uniquify-buffer-name-style 'post-forward)
    ;; rationalize buffer after killing uniquified buffer
    (pel-setq uniquify-after-kill-buffer-p t)
    ;; Don't  not uniquify special buffers
    (pel-setq uniquify-ignore-buffers-re "^\\*")
    (when (and (eq pel-use-uniquify 'project-aware)
               (boundp 'uniquify-dirname-transform))
      (setq uniquify-dirname-transform 'project-uniquify-dirname-transform))))

;; ---------------------------------------------------------------------------
;;* Extra key bindings
;;  ==================
;;

;;** Numeric Keypad Keys
;;   -------------------
;;
;; The numeric keypad has 18 keys. They are shown here:
;;
;;     +==========================+
;;     |Numlock  =     /    *     |
;;     |   7     8     9    -     |
;;     |   4     5     6    +     |
;;     |   1     2     3   Enter  |
;;     |   ---0---     .   Enter  |
;;     +==========================+
;;
;; The numeric keypad keys behave differently when Emacs is running in
;; graphics mode and when it is running in Terminal mode.  Another difference
;; is between the PC-keyboard and the macOS keyboards.  The PC-keyboard has a
;; numlock key, but the macOS keyboards do not: the Numlock is a clear key.
;;
;; PEL attempts to provide the exact same behaviour for these keys in both
;; modes for all environments despite the difference.
;;

;;*** Numlock/Clear
;;
;; For macOS, the top-left key, labelled as "NumLock" above, is detected only
;; in graphics mode and is the [clear] key.  The Terminal mode does not detect
;; that key. So 2 key bindings are done: - [clear] is mapped to
;; pel-toggle-mac-numlock - <f11> # is also mapped to pel-toggle-mac-numlock
;; (see later)

(global-set-key [clear] 'pel-toggle-mac-numlock)

;; -- The keys +, / and *
;;
;; The "=", "/" and "*" keys are untouched, left to self-insert in all cases.
;;

;;*** The numeric keys: 0 to 9
;;
;; The numeric keys are mapped to pel-0 to pel-9 commands.  These commands
;; check the state of num-locking managed by the pel-numkpad.el to determine
;; how they should behave: in num-lock they just self insert the corresponding
;; digit. When not num-locked, the keys implement other operations: cursor
;; movement, etc...
;;
;; On graphics mode Emacs is able to generate M-<kp-8> when the Meta key is
;; pressed while the keypad 8 is pressed.  That does not work in Terminal mode.

;; On macOS the keypad 0 key registers as kp-0, but on Linux and Windows it
;; registers as <insertchar> when numlock is off.
(if (or pel-system-is-macos-p pel-keypad-0-is-kp-yank)
    (global-set-key [kp-0] 'pel-0)
  (global-set-key (kbd "<insertchar>") 'pel-0))
(global-set-key [kp-1] 'pel-1)
(global-set-key [kp-2] 'pel-2)
(global-set-key [kp-3] 'pel-3)
(global-set-key [kp-4] 'pel-4)
(global-set-key [kp-5] 'pel-5)
(global-set-key [kp-6] 'pel-6)
(global-set-key [kp-7] 'pel-7)
(global-set-key [kp-8] 'pel-8)
(global-set-key [kp-9] 'pel-9)

;; On some keyboards, when in non-numlock the key 0 acts as [kp-insert].
;; This is not available on macOS but it is under Windows keyboards.
;; Also under Windows the key '5' when not num-locked is [kp-space].
;; Therefore PEL configures these keys for Windows only,
;; on macOS it does not, instead it relies on the binding of [kp-0] to pel-0
;; and of [kp-5] to pel-5 to handle it.

(when pel-system-is-windows-p
  (global-set-key [kp-insert] 'pel-overwrite-yank)
  (global-set-key [kp-space] 'recenter-top-bottom))

;;*** The . ([kp-decimal]) key
;;
;; In terminal (TTY) mode, the keypad "." is not recognized
;; as [kp-decimal] but as "M-O n" so adjust the binding accordingly.
;; In both cases, bind the key to pel-kp-decimal which behaves according
;; to the state of num-locking controlled by pel-numkpad.el

(if pel-emacs-is-graphic-p
    (global-set-key [kp-decimal] 'pel-kp-decimal)
  (global-set-key (kbd "M-O n") 'pel-kp-decimal))

;;*** The + key on the numerical keypad
;;
;; That key registers as [kp-add] when Emacs runs in graphics mode, but
;; registers as [kp-separator] when Emacs runs in terminal mode.
;; So PEL binds the appropriate key to pel-kp-add which selects the action
;; according to the state of num-locking controlled by pel-numkpad.el

(if (or pel-emacs-is-graphic-p pel-keypad-+-is-kp-add)
    (global-set-key [kp-add] 'pel-kp-add)
  (global-set-key [kp-separator] 'pel-kp-add))
;; Check for the Meta Keypad+ in terminal mode
(unless pel-emacs-is-graphic-p
  (when pel-keypad-meta+-special-sequence
    (global-set-key (kbd pel-keypad-meta+-special-sequence)
                    'pel-copy-symbol-at-point)))

;;*** The - key on the numeric keypad
;;
;; That key alwyas registers as [kp-subtract], so bind it to the
;; pel-kp-subtract which selects the action according to the state
;; of num-locking controlled by pel-numkpad.el

(global-set-key [kp-subtract] 'pel-kp-subtract)

;;*** Numerical Keypad keys with modifier keys : Copy/Delete/Kill at point
;;
;; The following code controls the following operations:
;; - Copy a `thing` from the buffer to the kill-ring (for later pasting).
;; - Delete a `thing` from the buffer, without storing to the kill-ring.
;; - Kill a `thing` from the buffer: delete it from the buffer and copy
;;   to the kill-ring (for later pasting).
;;
;; The `thing` can be one of the symbols supported by bounds-of-thing-at-point:
;;  word, symbol, list, sexp, defun, line, sentence, whitespace, page,
;;  filename, url, email.
;;
;; The goal of this is to support quick operations with simple key bindings.

(global-set-key [C-kp-add]  'pel-copy-word-at-point)
(global-set-key [M-kp-add]  'pel-copy-symbol-at-point)
(global-set-key (kbd "M-+") 'pel-copy-symbol-at-point)

(global-set-key [C-kp-subtract] 'pel-kill-word-at-point)
;; The pel-kill-symbol-at-point-terminal-binding user option can be used to
;; specify an alternate key binding.
(if (and (not pel-emacs-is-graphic-p)
         pel-kill-symbol-at-point-terminal-binding)
    (global-set-key (kbd pel-kill-symbol-at-point-terminal-binding) 'pel-kill-symbol-at-point)
  (global-set-key [M-kp-subtract] 'pel-kill-symbol-at-point))

;; -- Numerical Keypad keys with modifier keys : navigate sexp/code nesting
;; Cursor-Keys:
;; Use the numeric keypad cursor keys.
;;  On macOS, simulate the numeric keypad using the number keys
;;  on the keypad.
(if pel-system-is-macos-p
    (progn
      (global-set-key [C-kp-4]    #'backward-sexp)
      (global-set-key [C-kp-6]    #'forward-sexp)
      (global-set-key [C-kp-8]    #'backward-up-list)
      (global-set-key [C-kp-2]    #'down-list))
  (global-set-key [C-kp-left]     #'backward-sexp)
  (global-set-key [C-kp-right]    #'forward-sexp)
  (global-set-key [C-kp-up]       #'backward-up-list)
  (global-set-key [C-kp-down]     #'down-list))

;; ---------------------------------------------------------------------------
;;** Navigation control facilities
;;   -----------------------------
;; - uses: pel-navigate
;;
;; Remap standard `beginning-of-line' to `pel-beginning-of-line'.  The PEL
;; function combines the functionality of `beginning-of-line' and the function
;; `back-to-indentation' so that the cursor moves to the beginning of line and
;; then moves to the indentation.
(global-set-key (kbd "C-a") 'pel-beginning-of-line)

;; Remap standard `end-of-line' to `pel-end-of-line' for the similar reason:
;; move to the end of line and then to the last non-whitespace in case there
;; is trailing whitespace.
(global-set-key (kbd "C-e") 'pel-end-of-line)

;; Add commands that can move point to the *first* space character forward or
;; the previous last space backward (ie just past or before non-whitespace)
(global-set-key (kbd "<f11> M-SPC") 'pel-to-forward-space)
(global-set-key (kbd "<f11> C-SPC") 'pel-to-backward-space)

;; Augment word movement by adding M-n to move to the beginning of a word,
;; something that is not provided by the standard Emacs keys; it only has
;; forward-word  (which moves at the end of word forward) and backward-word
;; (which moves backward to the beginning of the word).  The backward-word
;; command is bound to M-b which is just to the left of the M-n key in QWERTY
;; and AZERTY keyboards.
(global-set-key (kbd "M-n")  'pel-forward-word-start)

;; Meta left/right to forward/backward-word as this is needed by term shells
;; and python shells from outside Emacs so we leave it to get the same
;; behaviour in these shells inside Emacs. These leave cursor at end of a
;; word.
(global-set-key (kbd "<M-left>")  #'backward-word)
(global-set-key (kbd "<M-right>") #'forward-word)
(when (and (pel-emacs-is-a-tty-p)
           pel-map-meta-left-right-to-Y-Z)
  ;; On a TTY:
  ;; map <M-left>  to the ANSI key sequence for M-Y: "\033Y"
  ;; map <M-right> to the ANSI key sequence for M-Z: "\033Z"
  (define-key esc-map "Y" #'backward-word)
  (define-key esc-map "Z" #'forward-word))

;; Control left/right to forward/backward-word but leave point to the
;; beginning of the word instead.
(global-set-key (kbd "<C-right>") 'pel-forward-token-start)
(global-set-key (kbd "<C-left>")  'pel-backward-token-start)

;;*** Navigate to beginning/end of line/window/buffer
;;    -----------------------------------------------
;;
;; Replacement for the binding of the <home> and <end>
;; bindings (originally bound respectively to 'beginning-of-buffer
;; and to 'end-of-buffer) with an improved CRiSP-like single/multi
;; home/end key implemented by 'pel-home and 'pel-end.
;;
(global-set-key [(home)] 'pel-home)
(global-set-key [(end)]  'pel-end)

;; If you run Emacs under GNU Screen you may experience a change of behaviour
;; of the <end> key that now registers as <select>.  Set
;; `pel-select-key-is-end'  to t to circumvent the problem.
(when pel-select-key-is-end
  (global-set-key (kbd "<select>") 'pel-end))

;; Navigating through Sexp/blocks (not normally bound by Emacs)
(global-set-key (kbd "C-M-]") 'up-list)

;; ---------------------------------------------------------------------------
;;** Cursor Keys
;;   -----------

;; ============ ========== ==================== =============================
;; Cursor key   Modifier   Function             Notes
;; ============ ========== ==================== =============================
;; Left         Control    left-word
;; Right        Control    right-word
;; Up           Control    backward-paragraph
;; Down         Control    forward-paragraph
;; kp-Left      Control    backward-sexp
;; kp-Right     Control    forward-sexp
;; kp-Up        Control    backward-up-list
;; kp-Down      Control    down-list
;;
;; Left         Meta       backward-word        Move to word left
;;                                              ignores all non-whitespace
;; Right        Meta       forward-word         Move to word right
;;                                              ignore all non-whitespace
;; Up           Meta       ??
;; Down         Meta       ??
;; kp-Left      Meta       digit-argument
;; kp-Right     Meta       digit-argument
;; kp-Up        Meta       digit-argument
;; kp-Down      Meta       digit-argument
;;
;; Left         Hyper      end
;; Right        Hyper      home
;; Up           Hyper      prior
;; Down         Hyper      next
;; kp-Left      Hyper      pel-4
;; kp-Right     Hyper      pel-6
;; kp-Up        Hyper      pel-8
;; kp-Down      Hyper      pel-2
;;
;; Left         Super      windmove-left        Move cursor to window at left
;; Right        Super      windmove-right       Move cursor to window at right
;; Up           Super      windmove-up          Move cursor to window above
;; Down         Super      windmove-down        Move cursor to window below
;; kp-Left      Super      ??
;; kp-Right     Super      ??
;; kp-Up        Super      ??
;; kp-Down      Super      ??
;;
;; Up           Meta-Super ??
;; Down         Meta-Super ??
;; kp-Left      Meta-Super ??
;; kp-Right     Meta-Super ??
;; kp-Up        Meta-Super ??
;; kp-Down      Meta-Super ??
;; ============ ========== ==================== ==============================

;; ---------------------------------------------------------------------------
;;** Function Keys
;;   -------------
;;
;; The first 4 function keys are used by Emacs and do not support combinations
;; with Control, Meta and Shift in macOS terminal:  I have not found a
;; way to get terminal escape sequences for the first 4 functions keys to work
;; with Emacs running in macOS Terminal.
;; For F5 through <f12>, the combinations do work and aside from F8 (used by
;; spell and flyspell), these keys are not used by the Emacs packages I use so
;; far.  I use F6 as an extra prefix and assign the other keys to various
;; operations as described below.

;; <f1>  : Emacs help system
;; <f2>  : prefix
;; <f3>  > pel-kmacro-start-macro-or-insert-counter
;; <f4>  : kmacro-end-or-call-macro
;; <f5>  > repeat           (C)                (M)
;; <f6>  > pel prefix       (C)                (M)
;; <f7>  > pel-hydra-window (C)                (M)
;; <f8>  >                  (C)                (M)
;; <f9>  >                  (C)                (M)
;;                                             (M-S) pel-show-init-time
;; <f10> > menu-bar-open,   (C) buffer-menu-open, (M) toggle-frame-maximized
;; <f11> > pel prefix,      <C-f11>:                   <M-f11>:
;; <f12> > mode-sensitive,  <C-f12>: pel-next-visible, <M-f12>: mode-sensitive

;; - PEL: Protected keyboard-macro definitions
;; -------------------------------------------
(global-set-key (kbd "<f3>") 'pel-kmacro-start-macro-or-insert-counter)

;; ---------------------------------------------------------------------------
;;*** Function Keys - <f5>
;;    --------------------
;; Bind repeat to a single key: <f5> and <S-F5>
(global-set-key (kbd "<f5>") 'repeat)
;; <S-f5> is also bound to repeat but also marks.
;; ---------------------------------------------------------------------------
;;*** Function Keys - <f6>
;;    --------------------
;;
;; pel:f6 keys:
;;  d f l o L
;;  SPC
;;  C-f C-i <C-M-i> C-n C-p
;;  M-f
;;  C-M-f
;;  <down> <up> <left> <right>
;;  <f12>
(when pel-emacs-27-or-later-p
  (define-key pel:repeat "f" 'fileloop-continue)
  (when pel-emacs-28-or-later-p
    (define-key pel:repeat (kbd "<f5>") 'repeat-mode)))

(define-pel-global-prefix pel:f6 (kbd "<f6>"))
(define-key pel:f6 (kbd "<f6>") 'pel-jump-to-mark)
(define-key pel:f6 (kbd "C-f")  'pel-insert-dirname)
(define-key pel:f6 (kbd "M-f")  'pel-insert-filename-wtilde)
(define-key pel:f6 (kbd "C-M-f") 'pel-insert-dirname-wtilde)
(define-key pel:f6 "c" 'complete-symbol)
(define-key pel:f6 "C" 'info-complete-symbol)
(define-key pel:f6 ";" #'comment-line)
(define-key pel:f6 "6" 'delete-indentation)
(define-key pel:f6 "7" 'pel-join-next-line)
(define-key pel:f6 "F" 'pel-insert-filename-and-line)
(define-key pel:f6 "f" 'pel-insert-filename)
(define-key pel:f6 "l" 'pel-insert-line)
(define-key pel:f6 "n" 'pel-insert-todo-note)
(define-key pel:f6 (kbd "<f4> f") 'pel-set-insert-filename-root)

;; Move to the beginning of next function definition (while moving forward)
;;  complements C-M-e and C-M-a
(define-key pel:f6 "d"            'pel-duplicate-line)
(define-key pel:f6 (kbd "<down>") 'pel-beginning-of-next-defun)
(define-key pel:f6 (kbd "<up>")   'beginning-of-defun)
(define-key pel:f6 (kbd "<left>") 'pel-end-of-previous-defun)
(define-key pel:f6 (kbd "<right>")'end-of-defun)
(define-key pel:f6 (kbd "C-n")    'pel-goto-next-url)
(define-key pel:f6 (kbd "C-p")    'pel-goto-previous-url)
(define-key pel:f6 (kbd "SPC")    'pel-tempo-mode)

;; (kbd "<tab>") does not work in terminal mode, it works only in graphics mode
(define-key pel:f6 (kbd "C-i")       'pel-indent-lines)
(define-key pel:f6 (kbd "<C-M-i>") 'pel-unindent-lines)
;;
;; Install the generic skeletons, 1 second after Emacs starts to reduce
;; Emacs init time.
(declare-function pel--install-generic-skel "pel--install-generic-skel")
(run-with-idle-timer 1 nil (function pel--install-generic-skel) pel:f6)

;; ---------------------------------------------------------------------------
;;*** Shutdown Server - <f11> C-x

(define-pel-global-prefix pel:server (kbd "<f11> C-x"))

(define-key pel:server (kbd "C-c") 'pel-shutdown-server)

;;*** Window navigation
(defun pel--global-windmove-on (prefix)
  "Bind windmove commands on PREFIX key followed by cursor."
  (global-set-key (kbd (format "%s <up>"        prefix)) 'windmove-up)
  (global-set-key (kbd (format "%s <down>"      prefix)) 'windmove-down)
  (global-set-key (kbd (format "%s <right>"     prefix)) 'windmove-right)
  (global-set-key (kbd (format "%s <left>"      prefix)) 'windmove-left)
  (global-set-key (kbd (format "%s <C-down>"    prefix)) 'pel-create-window-down)
  (global-set-key (kbd (format "%s <C-up>"      prefix)) 'pel-create-window-up)
  (global-set-key (kbd (format "%s <C-left>"    prefix)) 'pel-create-window-left)
  (global-set-key (kbd (format "%s <C-right>"   prefix)) 'pel-create-window-right)
  (global-set-key (kbd (format "%s <C-S-down>"  prefix)) 'pel-close-window-down)
  (global-set-key (kbd (format "%s <C-S-up>"    prefix)) 'pel-close-window-up)
  (global-set-key (kbd (format "%s <C-S-left>"  prefix)) 'pel-close-window-left)
  (global-set-key (kbd (format "%s <C-S-right>" prefix)) 'pel-close-window-right))

(when pel-windmove-on-esc-cursor  (pel--global-windmove-on "ESC"))
(when pel-windmove-on-f1-cursor   (pel--global-windmove-on "<f1>"))

(define-key pel: (kbd      "<down>")       'windmove-down)
(define-key pel: (kbd      "<up>")         'windmove-up)
(define-key pel: (kbd      "<left>")       'windmove-left)
(define-key pel: (kbd      "<right>")      'windmove-right)
(define-key pel: (kbd      "<C-down>")     'pel-create-window-down)
(define-key pel: (kbd      "<C-up>")       'pel-create-window-up)
(define-key pel: (kbd      "<C-left>")     'pel-create-window-left)
(define-key pel: (kbd      "<C-right>")    'pel-create-window-right)
(define-key pel: (kbd      "<C-S-down>")   'pel-close-window-down)
(define-key pel: (kbd      "<C-S-up>")     'pel-close-window-up)
(define-key pel: (kbd      "<C-S-left>")   'pel-close-window-left)
(define-key pel: (kbd      "<C-S-right>")  'pel-close-window-right)

(define-key pel:           "#"             'pel-toggle-mac-numlock)
(define-key pel:           "`"            #'overwrite-mode)
(if (or pel-system-is-macos-p pel-keypad-esc-0-is-overwrite-mode)
    (global-set-key  (kbd "ESC <kp-0>")       #'overwrite-mode)
  (global-set-key  (kbd "ESC <insertchar>")   #'overwrite-mode))
(define-key pel: (kbd      "RET")         #'auto-fill-mode)
(define-key pel: (kbd      "<deletechar>") 'c-hungry-delete-forward)
(define-key pel: (kbd      "M-f")          'pel-forward-syntaxchange-start)
(define-key pel: (kbd      "<M-right>")    'pel-forward-syntaxchange-start)
(define-key pel: (kbd      "M-b")          'pel-backward-syntaxchange-start)
(define-key pel: (kbd      "<M-left>")     'pel-backward-syntaxchange-start)
(define-key pel: (kbd      "0")           #'hl-line-mode)
(define-key pel: (kbd      "C-y")          'pel-replace-line-with-kill)

;; add ``<f11> C-l`` binding to recenter-top-bottom because some modes use C-l
;; as a prefix key and this feature is quite useful.
(define-key pel: (kbd      "C-l")          'recenter-top-bottom)


;;*** Electric-pair-mode control
(define-key pel: (kbd      "M-e")          'electric-pair-local-mode)

;;*** Restore current directory to the directory of the file in current buffer
(define-key pel: (kbd      "M-.")          'pel-cd-to-current)

;;*** Command Execution (Emacs 28.1 and later)
(when pel-emacs-28-or-later-p
  (define-key pel: (kbd "M-X") 'execute-extended-command-for-buffer))
;; ---------------------------------------------------------------------------
;;** Actions on File Save
;;   --------------------
;; As controlled by PEL customized user options.

(when pel-delete-trailing-whitespace
  ;; - Remove trailing whitespaces on file save
  (declare-function pel-delete-trailing-whitespace-if-activated "pel-whitespace")
  (add-hook 'before-save-hook  #'pel-delete-trailing-whitespace-if-activated))
(define-key pel: (kbd "M-W") 'pel-toggle-delete-trailing-space-on-save)

(when pel-update-time-stamp
  ;; - Update file timestamp on file same (if any)
  (declare-function pel--update-time-stamp "pel-timestamp" ())
  (add-hook 'before-save-hook  #'pel--update-time-stamp))
(with-eval-after-load 'time-stamp
  (when (boundp 'time-stamp-active)
    (setq time-stamp-active pel-update-time-stamp)))

(when pel-update-copyright
  ;; Update the copyright notice present in a file
  (declare-function pel--update-copyright "pel-timestamp" (&optional arg interactivep))
  (add-hook 'before-save-hook  #'pel--update-copyright)
  (define-key pel: (kbd "M-@") 'pel-toggle-update-copyright-on-save))

;; -- make script executable

(when pel-make-script-executable
  ;; - Make script file executable on file save
  (declare-function executable-make-buffer-file-executable-if-script-p
                    "executable" ())
  (add-hook 'after-save-hook
            #'executable-make-buffer-file-executable-if-script-p))

;; ---------------------------------------------------------------------------
;;** iedit - Powerful editing of multiple instances
;;   ------------------------------------------------

(when pel-use-iedit
  (pel-ensure-package-elpa iedit from: melpa)
  (pel-autoload-file iedit for: iedit-mode)
  (define-key pel: "e" 'iedit-mode)
  (define-key ctl-x-r-map "\r" 'iedit-rectangle-mode)

  ;; More iedit config - always required.
  (pel-eval-after-load iedit
    (declare-function pel-spell-iedit-check-conflict "pel-spell-iedit")
    (declare-function pel-add-keys-to-iedit-mode     "pel-iedit")
    (pel-spell-iedit-check-conflict)
    (pel-add-keys-to-iedit-mode))
  (pel-eval-after-load sh-script
    ;; iedit seems to work fine in sh-mode now.
    ;; [:todo 2025-09-25, by Pierre Rouleau: remove after longer test period]
    (require 'pel-iedit-modes-support)
    (declare-function pel-iedit-enhance-sh "pel-iedit-modes-support" ())
    (add-hook 'sh-mode-hook #'pel-iedit-enhance-sh)
    )
  (pel-eval-after-load tcl
    (pel-soft-require-or-warn pel-iedit-modes-support
      (declare-function pel-iedit-enhance-tcl "pel-iedit-modes-support" ())
      (add-hook 'tcl-mode-hook #'pel-iedit-enhance-tcl))))

;; ---------------------------------------------------------------------------
;;** Toggle dash and underscore
;;   --------------------------
(define-key pel: (kbd "M--") 'pel-swap-hyphen-underscore-at-point)

;;** smart-dash
;;   ----------
(when pel-use-smart-dash
  (pel-ensure-package-elpa smart-dash from: melpa)
  (pel-autoload-file smart-dash for: smart-dash-mode)
  (autoload 'smart-dash-insert-or-overwrite "smart-dash")

  ;; Prevent smart-dash-mode from preventing the <kp-subtract> from being
  ;; able to invoke pel-kp-subtract when an area is marked, retaining the
  ;; capability to copy marked text with <kp-subtract> without loosing
  ;; ability to insert a dash with it (even when the area is marked: just
  ;; toggle the numlock on)
  (declare-function smart-dash-insert-or-overwrite "smart-dash")
  (declare-function pel-kp-subtract  "pel-numkpad")
  (defun pel--smart-dash-insert-dash-or-kp-subtract ()
    "Insert dash or invoke pel-kp-subtract when area marked."
    (interactive)
    (if (use-region-p)
        (pel-kp-subtract 1)
      (smart-dash-insert-or-overwrite ?-)))
  (declare-function pel--smart-dash-insert-dash-or-kp-subtract "pel_keys")
  (advice-add 'smart-dash-insert-dash
              :override (function pel--smart-dash-insert-dash-or-kp-subtract))

  ;; when we can, activate a green lighter for Smart dash
  (when (and pel-use-delight
             (fboundp 'delight))
    (delight 'smart-dash-mode
             (propertize "-" 'font-lock-face '(:foreground "green"))
             "smart-dash"))

  (defun pel--activate-smart-dash-mode ()
    "Activate smart dash mode with check for keypad key."
    (smart-dash-mode 1)
    ;; ensure that the keypad dash is used as
    ;; pel-kp-subtract which either cuts current line or
    ;; inserts a normal dash.
    (fset 'smart-dash-insert-dash 'pel-kp-subtract))
  (declare-function pel--activate-smart-dash-mode "pel_keys" ())
  (pel-add-hook-for 'pel-modes-activating-smart-dash-mode
                    #'pel--activate-smart-dash-mode))

;; ---------------------------------------------------------------------------
;;** Display of Regular Expression -- easy-escape
;;   --------------------------------------------
(when pel-use-easy-escape
  (pel-ensure-package-elpa easy-escape from: melpa)
  (pel-autoload-file easy-escape for: easy-escape-minor-mode)
  (define-key pel: "\"" 'easy-escape-minor-mode)

  (defun pel--activate-easy-escape ()
    "Activate easy escape."
    (easy-escape-minor-mode 1))
  (declare-function pel--activate-easy-escape "pel_keys" ())
  (pel-add-hook-for 'pel-modes-activating-easy-escape
                    #'pel--activate-easy-escape))

;; ---------------------------------------------------------------------------
;;** Use undo-tree - <f11> u
;;   -------------
;; Use undo-tree which provides undo/redo ability with complete storage and
;; no loss of history even when redo is done.
;; The key bindings use keys similar to Brief & CRiSP keys: M-u, M-U
;; note that the M-u key is normally assigned to upcase-word but M-C
;; (which is bound to pel-upcase-word-or-region) replaces it.
;; Keys:
;; pel-use-undo-tree        nil                   t
;;
;;  - C-x u                 : undo              : undo-tree-undo
;;  - C-/                   : undo              : undo-tree-undo
;;  - M-u                   : undo              : undo-tree-undo
;;  - M-U                                       : undo-tree-redo
;;  - s-z                   : undo              : undo-tree-undo
;;  - s-Z                                       : undo-tree-redo
;;  - <f11> u u             : undo              : undo-tree-undo
;;  - <f11> u r                                 : undo-tree-redo
;;  - <f11> u v                                 : undo-tree-visualize / vundo
;;  - <f11> u /                                 : undo-tree-switch-branch
;;  - <f11> u \             : goto-last-change  : goto-last-change

(define-pel-global-prefix pel:undo (kbd "<f11> u"))

(define-key pel:undo    "?"      'pel-undo-info)
(pel-autoload-file pel-undo for: pel-undo-info)
(if pel-use-undo-tree
    (progn
      ;; autoload pel-undo if one of the following commands
      ;; are executed - in the case where pel-use-undo-tree is t.
      (pel-autoload-file pel-undo for:
                         pel-undo
                         pel-redo)
      (global-set-key (kbd "C-z")  'pel-undo)
      (when pel-emacs-is-graphic-p
        (global-set-key (kbd  "s-z")   'pel-undo)
        (global-set-key (kbd  "s-Z")   'pel-redo))
      (global-set-key (kbd    "C-x u") 'pel-undo)
      (global-set-key (kbd    "C-/")   'pel-undo)
      (global-set-key (kbd    "M-u")   'pel-undo)
      (global-set-key (kbd    "M-U")   'pel-redo)
      (define-key pel:undo    "u"      'pel-undo)
      (define-key pel:undo    "r"      'pel-redo)

      (pel-ensure-package-elpa undo-tree from: gnu)
      (pel-autoload-file undo-tree for:
                         undo-tree-mode
                         global-undo-tree-mode
                         undo-tree-undo
                         undo-tree-redo
                         undo-tree-visualize
                         undo-tree-switch-branch)
      (define-key pel:undo  "v"    'undo-tree-visualize)
      (define-key pel:undo  "x"    'undo-tree-switch-branch)
      ;; The file undo-tree sets the undo-tree-map key-map which
      ;; sets the binding of M-_ and C-_ to `undo-tree-undo' and
      ;; `undo-tree-redo' and therefore changes the setting that PEL
      ;; is promoting when pel-use-undo-tree is set:
      ;; the binding of M-_ and C-_ to `negative-argument'.
      ;; To correct that, we modify the undo-tree-map and install
      ;; the `negative-argument' function after activating undo tree
      ;; globally.
      (pel-eval-after-load undo-tree
        (global-undo-tree-mode)
        (if (boundp 'undo-tree-map)
            (progn
              (define-key undo-tree-map  (kbd "C-_") 'negative-argument)
              (define-key undo-tree-map  (kbd "M-_") 'negative-argument))
          (display-warning 'pel-use-undo-tree
                           "The undo-tree-map variable is not bound, \
can't bind negative-argument to C-_ and M-_"
                           :error))))

  ;; When pel-use-undo-tree is not t, and pel-use-simple-undo is also not t,
  ;; then use standard Emacs undo but map to similar keys (except the redo
  ;; keys: ``<f11> u r`` and ``M-U``)
  (unless pel-use-simple-undo
    (when pel-emacs-is-graphic-p
      (global-set-key (kbd  "s-z")    #'undo))
    (global-set-key (kbd    "C-x u")  #'undo)
    (global-set-key (kbd    "C-/")    #'undo)
    (global-set-key (kbd    "M-u")    #'undo)
    (define-key pel:undo    "u"       #'undo)))

(when pel-use-simple-undo
  (when pel-emacs-is-graphic-p
    (global-set-key (kbd  "s-z")    #'undo-only)
    (global-set-key (kbd  "s-Z")   'undo-redo))
  (global-set-key (kbd    "C-x u")  #'undo-only)
  (global-set-key (kbd    "C-/")    #'undo-only)
  (global-set-key (kbd    "M-u")    #'undo-only)
  (define-key pel:undo    "u"       #'undo-only)
  (global-set-key (kbd    "M-U")   'undo-redo)
  (define-key pel:undo    "r"      'undo-redo))

(when pel-use-undo-propose
  (pel-ensure-package-elpa undo-propose from: melpa)
  (global-set-key (kbd "C-c u")  'undo-propose))

(when pel-use-vundo
  (pel-ensure-package-elpa vundo from: gnu)
  (define-key pel:undo  "v"    'vundo))

;;*** Use goto-last-change
;;    --------------------
(when pel-use-goto-last-change
  (pel-ensure-package-elpa goto-last-change from: melpa)
  (pel-autoload-file goto-last-change for: goto-last-change)
  (define-key pel:undo "\\"          'goto-last-change)
  (define-key pel:f6   "\\"          'goto-last-change)
  (global-set-key (kbd "C-x C-\\")   'goto-last-change))

;; ---------------------------------------------------------------------------
;;** Function Keys - <f11> - Prefix ``<f11> <f10>`` : Menu commands
;; Force load of pel-imenu after load of imenu: pel-imenu-init is identified
;; as an autoload, and it configures the imenu system.
;;
;; Used keys:
;; B f F I f i o p r t
;; <f9> <f10>
;; M-b M-f M-F M-g M-P M-r

;; Initialize PEL special imenu handling
(declare-function pel-imenu-outline--split-menu "pel-imenu")
(pel-eval-after-load imenu
  ;; Initialize the use of imenu by PEL (without loading pel-imenu now)
  (advice-add 'imenu--split-menu :around #'pel-imenu-outline--split-menu))

(define-pel-global-prefix pel:menu (kbd "<f11> <f10>"))
(define-key pel:menu "B"     #'menu-bar-mode)
(define-key pel:menu "I"     #'imenu-add-menubar-index)
(define-key pel:menu "i"     #'imenu)
(define-key pel:menu "r"      'pel-imenu-rescan)
(define-key pel:menu "t"     #'tmm-menubar)
(define-key pel:menu "o"      'pel-imenu-toggle-follows-order)
(define-key pel:menu "f"      'pel-imenu-toggle-flatten)
(define-key pel:menu "p"      'pel-imenu-toggle-popup)
(define-key pel:menu "R"      'pel-imenu-toggle-auto-rescan)

(when pel-use-imenu+
  (pel-install-github-file "pierre-rouleau/imenu-plus/master"
                           "imenu+.el" "imenu%2B.el")
  (pel-autoload-file imenu+ for:
                     imenup-add-defs-to-menubar
                     imenup-toggle-showing-bookmarks
                     imenup-toggle-sort
                     imenup-toggle-case-sensitive-sorting)

  (declare-function imenup-add-defs-to-menubar "ext:imenu+")
  (defun pel--setup-imenu+ ()
    "Activate imenu+ support, protecting against error."
    ;; imenu+ will signal an error if a mode that derives from prog-mode
    ;; does not support imenu.  Prevent this error because imenu is used
    ;; inside a lot of operations.
    ;; Currently, imenu+ does not support some major modes, so do not
    ;; activate imenu+ in those major modes (sh, rst).
    (unless (memq major-mode '(sh-mode rst-mode))
      (ignore-errors
        (call-interactively (function imenup-add-defs-to-menubar)))))
  (declare-function pel--setup-imenu+ "pel_keys")

  (when (fboundp 'imenup-add-defs-to-menubar)
    (add-hook 'prog-mode-hook #'pel--setup-imenu+)
    (add-hook 'text-mode-hook #'pel--setup-imenu+)))

;; Although imenu-extra is available through MELPA, that package just provide
;; tools that may be used by other PEL code to incorporate symbol generated
;; by modes into imenu.  It has nothing to autoload.  So instead of using
;; use-package to control its download, the code downloads the file in
;; ~/.emacs.d/utils if requested by the user-option.
;; If you want to get a version of the file newer than the one you have, just
;; delete ~/.emacs.d/utils/imenu-extra.el and restart Emacs.
(when pel-use-imenu-extra
  (pel-install-github-file "redguardtoo/imenu-extra/master"
                           "imenu-extra.el"))

(when pel-use-flimenu
  (pel-ensure-package-elpa flimenu from: melpa)
  (define-key pel:menu "f" 'flimenu-mode)
  (define-key pel:menu "F" 'flimenu-global-mode))

(when pel-use-popup-imenu
  ;; No key binding - its used by pel-goto-symbol.
  (pel-install-github-file "pierre-rouleau/popup-imenu/master"
                           "popup-imenu.el")
  ;; install it's external mandatory dependencies
  (pel-ensure-package-elpa dash from: melpa)
  (pel-ensure-package-elpa popup from: melpa)
  (pel-ensure-package-elpa flx-ido from: melpa)
  (pel-autoload-file popup-imenu for: popup-imenu))

(when pel-use-popup-switcher
  (pel-install-github-file "pierre-rouleau/popup-switcher/master"
                           "popup-switcher.el")
    ;; install it's mandatory external dependencies
    (pel-ensure-package-elpa dash from: melpa)
    (pel-ensure-package-elpa popup from: melpa)
  ;; autoload when installed in utils
  (pel-autoload-file popup-switcher for:
                     psw-switch-buffer
                     psw-switch-recentf
                     psw-navigate-files
                     psw-switch-function
                     psw-switch-projectile-files
                     psw-switch-projectile-projects))

;; ---------------------------------------------------------------------------
;;** Function Keys - <f11> - Prefix ``<f11> <f2>`` : Customization
;;

;; -- Key bindings
;; Set up the key prefixes.
(define-pel-global-prefix pel:cfg           (kbd "<f11> <f2>"))
(define-pel-global-prefix pel:cfg-pel-lang  (kbd "<f11> <f2> SPC"))
(define-pel-global-prefix pel:cfg-emacs     (kbd "<f11> <f2> E"))
(define-pel-global-prefix pel:cfg-pel       (kbd "<f11> <f2> P"))

(define-key pel:cfg "?" 'pel-setup-info-dual-environment)
(define-key pel:cfg (kbd "M-d") 'pel-setup-dual-environment)

(define-key pel:cfg "c" 'customize)
(define-key pel:cfg "g" 'customize-group)
(define-key pel:cfg "o" 'customize-option)
(define-key pel:cfg "B" 'customize-browse)
(define-key pel:cfg "b" 'pel-browse-group)
(define-key pel:cfg "p" 'pel-customize-pel-base-emacs-group)
(define-key pel:cfg "v" 'customize-save-variable)
(define-key pel:cfg "." 'pel-xref-find-custom-definition-at-line)
(when pel-emacs-30-or-later-p
  (define-key pel:cfg "D" 'customize-dirlocals))
;;

(define-key pel:cfg-pel "B" 'pel-browse-pel)
(pel--cfg     ""  pel:cfg-pel "!")  ; all of PEL
;; Key bindings to access PEL customization groups quickly,
;; and optionally other related groups

(when pel-emacs-is-graphic-p
  (define-key pel:cfg-emacs (kbd "C-c") 'pel-customize-cursor))

(pel--cfg-pkg "navigation"  pel:cfg-pel "n" avy)
(pel--cfg-pkg "project-mng" pel:cfg-pel (kbd "<f8>"))

;;
(pel--cfg-pkg "lisp" pel:cfg-pel-lang (kbd "M-L") lispy) ; all Lisps

;; --
(pel--cfg-emacs pel:cfg-emacs "m" "man")
(pel--cfg-emacs pel:cfg-emacs "j" "webjump")
(pel--cfg-emacs pel:cfg-emacs "l" "locate")
(pel--cfg-emacs pel:cfg-emacs "u" "browse-url")
(pel--cfg-emacs pel:cfg-emacs "w" "woman")

(defun pel--setup-for-custom ()
  "PEL setup for `Custom-mode'."
  (pel-local-set-f12-M-f12 'pel:cfg)
  (when pel-bind-m-dot-to-xref-find-custom-definition
    (local-set-key (kbd "M-.") 'pel-xref-find-custom-definition-at-line))
  (local-set-key (kbd "<f11> X .") 'pel-xref-find-custom-definition-at-line))
(declare-function pel--setup-for-custom "pel_keys" ())
(add-hook 'Custom-mode-hook #'pel--setup-for-custom)

;; ---------------------------------------------------------------------------
;;** Function Keys - <f11> - Prefix ``<f11> M-S`` : Startup Operation Mode

(define-pel-global-prefix pel:startup     (kbd "<f11> M-S"))
(define-key pel:startup "?" 'pel-setup-info)

(define-key pel:startup "f" 'pel-setup-fast)
(define-key pel:startup "n" 'pel-setup-normal)
(define-key pel:startup (kbd "M-?") 'pel-setup-info-dual-environment)
(define-key pel:startup (kbd "M-d") 'pel-setup-dual-environment)
(when pel-emacs-27-or-later-p
  (define-key pel:startup "q" 'pel-setup-with-quickstart)
  (define-key pel:startup (kbd "M-q") 'pel-setup-no-quickstart))

;; ---------------------------------------------------------------------------
;;** Input Completion Framework activation - <f11> M-c
;;   -------------------------------------
;;
;; Activate the mode(s) available, activate the initial mode and provide keys
;; to show current mode and to select a different one. The code supports the
;; following completion modes:
;; - Emacs default (tab completion)
;; - Helm mode
;; - Ido mode
;; - Ivy mode
;; - Ivy mode with Counsel
;; - Vertico

(define-pel-global-prefix pel:completion (kbd "<f11> M-c"))

(defun pel-number-of-available-completion-modes ()
  "Return number of available completion modes."
  (let ((count 1))
    (dolist (option '(pel-use-ido
                      pel-use-ivy
                      pel-use-counsel
                      pel-use-helm))
      (when (eval option)
        (pel+= count 1)))
    count))

;;*** Helm
;;    ----
(when pel-use-helm
  (pel-ensure-package-elpa helm from: melpa)
  (pel-ensure-package-elpa helm-core from: melpa)
  (pel-autoload-file helm-mode for: helm-mode)
  (pel-eval-after-load helm
    (defvar helm-map)                   ; prevent byte-compiler warning
    ;; <tab> or C-i are mapped to helm-select-action.  Use C-M-i to run
    ;; persistent action.
    (define-key helm-map (kbd "C-M-i") 'helm-execute-persistent-action)
    ;;
    (when pel-use-helm-lsp
      (pel-ensure-package-elpa helm-lsp from: melpa))))

;;*** Ido
;;    ---
(when pel-use-ido
  ;; The Ido extenders sometime fail on ido-completions being void.
  ;; to prevent that make sure it is auto-loaded.
  (autoload 'ido-completions "ido")

  ;; When pel-use-ido is set, ensure that ido-mode is autoloaded.
  ;; Ido is distributed with Emacs, so no need to provide logic to install it.
  ;; The selection of the auto-completion mode used when Emacs starts
  ;; is done below, with a call to `pel-set-completion-mode'.
  (defvar ido-common-completion-map)    ; prevent byte-compiler warning
  (defvar ido-buffer-completion-map)    ; prevent byte-compiler warning
  (pel-autoload-file ido for: ido-mode)
  (pel-eval-after-load ido
    ;; Add binding to quickly open the input completion PDF
    (define-key ido-common-completion-map (kbd "<f12><f1>")
      'pel-help-on-completion-input)
    ;; Add key bindings for Ido prompts to complement what is available
    ;; because some bindings are hidden by other keys, like the C-c
    ;; binding to ido-toggle-case or C-p in ido-grid-mode.
    (define-key ido-common-completion-map (kbd "<f12>c") 'ido-toggle-case)
    (define-key ido-common-completion-map (kbd "<f12>p") 'ido-toggle-prefix)
    ;; Add a binding to access the command in terminal mode
    (define-key ido-buffer-completion-map (kbd "<f12>b") 'ido-bury-buffer-at-head))

  (when pel-use-idomenu
    (pel-ensure-package-elpa idomenu from: melpa))

  (when pel-use-ido-ubiquitous
    (declare-function pel-set-ido-ubiquitous "pel-completion")
    (pel-ensure-package-elpa ido-completing-read+ from: melpa)
    ;; add autoloading control for it.  The actual loading is controlled
    ;; by the logic inside pel-completion.el
    (pel-autoload-file ido-completing-read+ for:
                       ido-ubiquitous-mode)
    (pel-eval-after-load ido-completing-read+
      (pel-set-ido-ubiquitous)))

  (when pel-use-ido-grid-mode
    (pel-ensure-package-elpa ido-grid-mode from: melpa)
    (pel-autoload-file ido-grid-mode for:
                       ido-grid-mode))

  (when pel-use-ido-grid
    (pel-install-github-file "pierre-rouleau/ido-grid.el/master" "ido-grid.el")
    (pel-autoload-file ido-grid for:
                       ido-grid-enable
                       ido-grid-disable))

  (when pel-use-ido-vertical-mode
    (pel-ensure-package-elpa ido-vertical-mode from: melpa)
    (pel-autoload-file ido-vertical-mode for:
                       ido-vertical-mode))

  (when pel-use-smex
    (pel-ensure-package-elpa smex from: melpa)
    (pel-autoload-file smex for:
                       smex
                       smex-major-mode-commands)
    (global-set-key (kbd "M-x") 'smex)
    (global-set-key (kbd "M-X") 'smex-major-mode-commands)
    (define-key pel: (kbd "M-x") 'execute-extended-command)))

;;*** ivy
;;    ---
(when pel-use-ivy
  (defvar ivy-use-virtual-buffers)      ; prevent byte-compiler warning
  (defvar ivy-count-format)
  (defvar ivy-minibuffer-map)
  (pel-ensure-package-elpa ivy from: melpa)
  (pel-autoload-file ivy for: ivy-mode)
  (pel-eval-after-load ivy
    (setq ivy-use-virtual-buffers t
          ivy-count-format "%d/%d ")
    (define-key ivy-minibuffer-map (kbd "<f12><f1>") 'pel-help-on-completion-input)
    (define-key ivy-minibuffer-map (kbd "<f12>c") 'ivy-toggle-case-fold)
    (define-key ivy-minibuffer-map (kbd "C-SPC") 'ivy-restrict-to-matches)
    (when pel-use-avy
      (define-key ivy-minibuffer-map (kbd "M-H") 'ivy-avy)))

  ;; When ivy and avy are used, activate ivy-avy which integrate both.
  (when pel-use-avy
    (pel-ensure-package-elpa ivy-avy from: melpa)
    (pel-autoload-file ivy-avy for: ivy-avy))
  ;;
  (when pel-use-counsel
    (pel-ensure-package-elpa counsel from: melpa)
    (pel-require-after-init counsel 1)
    (pel-eval-after-load counsel
      (when pel-system-is-linux-p
        (define-key pel: "A" 'counsel-linux-app)))
    (when (and pel-use-ivy-hydra pel-use-hydra)
      (pel-ensure-package-elpa ivy-hydra from: melpa))
    ;;
    (when (and pel-system-is-macos-p pel-use-counsel-osx-app)
      (pel-ensure-package-elpa counsel-osx-app from: melpa)
      (pel-autoload-file counsel-osx-app for: counsel-osx-app)
      (define-key pel: "A" 'counsel-osx-app)))

  (when pel-use-lsp-ivy
    (pel-ensure-package-elpa lsp-ivy from: melpa)
    ;; TODO: create key bindings for:
    ;; lsp-ivy-workspace-symbol - workspace symbols for the current workspace
    ;; lsp-ivy-global-workspace-symbol - workspace symbols from all of the active workspaces.
    ))

;;*** flx-ido
;;    -------
(when (and pel-use-flx
           (or pel-use-ido pel-use-ivy))
  (pel-ensure-package-elpa flx-ido from: melpa)
  ;; Note: flx-ido also explicitly requires the flx package
  (pel-autoload-file flx-ido for: flx-ido-mode))

;;*** Vertico
;;    -------
(when pel-use-vertico
  (pel-ensure-package-elpa vertico from: melpa))

;;*** For all completion
;;    ------------------
;; If more than 1 completion mode is available, this means that the user may
;; not want to use Emacs default: activate the one selected by customization
;; and install the selection command.
(when (> (pel-number-of-available-completion-modes) 1)
  ;; Of all input-completion packages, Helm takes the longuest time to load.
  ;; Defer loading of pel-completion a little and allow switching only once
  ;; it's loaded.
  (declare-function pel-set-completion-mode "pel-completion")
  (pel-require-after-init pel-completion 1)
  (pel-eval-after-load pel-completion
    ;; after specified delay configure input completion:
    ;; - set the key bindings
    (define-key pel:completion (kbd "<f4>") 'pel-select-completion-mode)
    (define-key pel:completion "?"          'pel-show-active-completion-mode)
    (when pel-use-ido
      (when pel-use-ido-ubiquitous
        (define-key pel:completion (kbd "M-u") 'pel-ido-ubiquitous)
        (define-key pel:cfg-goto   (kbd "M-u") 'pel-ido-ubiquitous))
      (when (or pel-use-ido-grid-mode
                pel-use-ido-vertical-mode)
        (define-key pel:completion (kbd "M-g") 'pel-select-ido-geometry)
        (define-key pel:cfg-goto   (kbd "M-g") 'pel-select-ido-geometry))
      (when pel-use-flx
        (define-key pel:completion (kbd "M-f") 'pel-flx-ido)
        (define-key pel:cfg-goto   (kbd "M-f") 'pel-flx-ido)))
    ;; - then initialize the mode requested
    (pel-set-completion-mode pel-initial-completion-mode :silent)))

;; ---------------------------------------------------------------------------
;;** Project Management - Projectile

(when pel-use-projectile

  (defun pel--start-projectile ()
    "Activate projectile-mode."
    (when (require 'projectile nil 'noerror)
      (projectile-mode +1)))

  (when (and (eq pel-use-projectile 'use-from-start)
             (fboundp 'pel--start-projectile))
    (run-with-idle-timer 1 nil (function pel--start-projectile)))

  (pel-ensure-package-elpa projectile from: melpa)
  (pel-autoload-file projectile for: projectile-mode)
  (defvar projectile-mode-map)          ; prevent byte-compiler warning
  (defvar projectile-command-map)
  (pel-eval-after-load projectile
    (define-key projectile-mode-map (kbd "<f8>")    'projectile-command-map)
    (define-key projectile-command-map "~"  'projectile-toggle-project-read-only)
    ;; The default Projectile key-map binds ESC to
    ;; projectile-project-buffers-other-buffer this is unfortunate because it
    ;; prevents the use of any function keys in terminal mode since they are
    ;; implemented by ANSI escape sequences.  Unbind ESC and remap
    ;; projectile-project-buffers-other-buffer to a key that is physically
    ;; closely located to Esc on most keyboards: the 1 key.
    (define-key projectile-command-map (kbd "ESC") nil)
    (define-key projectile-command-map "." 'projectile-find-references)
    (define-key projectile-command-map "?" 'projectile-project-info)
    (define-key projectile-command-map "1"
      'projectile-project-buffers-other-buffer)
    (define-key projectile-command-map (kbd "<f1>") 'pel-help-pdf)
    (define-key projectile-command-map (kbd "<f2>") 'pel-customize-pel)
    (define-key projectile-command-map (kbd "<f3>") 'pel-customize-library)
    (when pel-use-popup-switcher
      (define-key projectile-command-map (kbd "M-f") 'psw-switch-projectile-files)
      (define-key projectile-command-map (kbd "M-p") 'psw-switch-projectile-projects)))
  ;; projectile uses both ripgrep and ag.  These are controlled
  ;; independently but ensure that the commands used by projectile are
  ;; identified as the autoloading commands.  See both of these in the Grep
  ;; operation section below.
  (define-pel-global-prefix pel:projectile (kbd "<f11> <f8>"))
  (define-key pel:projectile (kbd "<f8>") 'projectile-mode)
  ;;
  (when pel-use-treemacs-projectile
    (pel-ensure-package-elpa treemacs-projectile from: melpa))  )

;; ---------------------------------------------------------------------------
;;** Tempo skeleton - a powerful lisp-style templating system
;; Load pel-tempo when programming languages using it are used.
;; See the use of skeletons in the following sections.

(when (or pel-use-c
          pel-use-c++
          pel-use-common-lisp
          pel-use-erlang
          pel-use-rst)
  (pel-autoload-file pel-tempo for: pel-tempo-mode))

;; ---------------------------------------------------------------------------
;;** yasnippet - a Texmate-like templating system - <f11> y

(when pel-use-yasnippet

  (defun pel--start-yasnippet ()
    "Activate yasnippet globally."
    (when (and (require 'yasnippet nil 'noerror)
               (fboundp 'yas-global-mode))
      (yas-global-mode 1)))
  (declare-function pel--start-yasnippet "pel_keys") ; prevent warning

  (defun pel--start-yasnippet-snippets ()
    "Activate yasnippet and the yasnippet-snippets globally."
    (load-library "yasnippet-snippets")
    (when (fboundp 'yasnippet-snippets-initialize)
      (yasnippet-snippets-initialize))
    (pel--start-yasnippet))
  (declare-function pel--start-yasnippet-snippets "pel_keys")

  (define-pel-global-prefix pel:yasnippet (kbd "<f11> y"))
  (define-key pel:yasnippet "Y"          'yas-global-mode)
  (define-key pel:yasnippet "y"          'yas-minor-mode)
  (define-key pel:yasnippet "?"          'yas-about)
  (define-key pel:yasnippet "t"          'yas-describe-tables)
  (define-key pel:yasnippet "s"          'yas-insert-snippet)
  (define-key pel:yasnippet "n"          'yas-new-snippet)
  (define-key pel:yasnippet "v"          'yas-visit-snippet-file)

  (when pel-use-yasnippet-snippets
    (pel-ensure-package-elpa yasnippet-snippets from: melpa)
    (with-eval-after-load 'yasnippet
      (unless (require 'yasnippet-snippets nil 'noerror)
        (display-warning
         'pel-use-yasnippet-snippets
         "Could not load yasnippet-snippets."
         :warning))))

  (pel-ensure-package-elpa yasnippet from: melpa)
  (pel-autoload-file yasnippet for:
                     yas-global-mode
                     yas-minor-mode)
  (when (eq pel-use-yasnippet 'use-from-start)
    (run-with-idle-timer 4 nil (function pel--start-yasnippet))))

;; ---------------------------------------------------------------------------
;;* PEL Major Modes Extension Support
;;  =================================


;;** How to add major-mode support to PEL
;;   ====================================
;;
;; - Identify the name of the major-mode used and select the prefix name as
;;   the identifier for the major mode.  Later in this instruction set it is
;;   referred to as 'xxx'.  For example, for D the major-mode name is `d-mode'
;;   and the 'xxx' prefix used by PEL is 'd'.
;;
;; - Select a <f11> prefix key in the list shown below.  These are mostly for
;;   programming languages but also include markup files and others.  For
;;   example, the <f11> prefix for the D language is 'D' and for Clojure is
;;   'C-j'.  Add the name to the list below; ensure there is no duplication.
;;
;; - Create a section for the major mode, mostly in alphabetical order, where
;;   the key sequences for the major mode will be defined.
;;
;; - Inside the pel--options.el file:
;;
;;   - Look at the index of `pel-pkg-for' symbols at top of the file that list
;;     the hierarchy of PEL customization groups and add the new one inside
;;     that list under the appropriate parent.  Create one for the major mode
;;     with the name `pel-pkg-for-xxx' where 'xxx' is the major mode name.
;;
;;   - Create a `pel-use-xxx' defcustom user-option that will be used to
;;     activate support for that major mode.  Most PEL features are activated
;;     by this but if a feature is already built-in Emacs and no extra
;;     packages are required for handling it, then the support may not
;;     required optional activation and the user-option is not required.
;;     Place `pel-use-xxx' defcustom inside the group of `pel-pkg-for-xxx'.
;;
;;     - Check for the use of properties for similar `pel-use-xxx' entries and
;;       add the appropriate properties.  Refer to the property documentation
;;       at the top of the pel--options.el file.
;;
;;   - Add a `pel-xxx-activates-minor-modes' for the 'xxx' major mode.
;;     Initialize it to a list of minor modes that should be activated
;;     automatically for the major mode if there are any.  This is often left
;;     to nil to allow the end-user to select them later.
;;
;;
;; - In the section for the major-mode, add a `define-pel-global-prefix' call
;;   selecting a `pel:for-xxx' prefix for the 'xxx' major-mode and mapping it
;;   to a key sequence that starts with '<f11> SPC' followed by the prefix
;;   key identified in the first step.   This will be mapped to the <f12>
;;   prefix key in buffer with that major-mode.
;;
;; - In the pel--keys-macros.el file, add:
;;
;;   - A list entry inside the `pel--prefix-to-topic-alist' constant that
;;     holds the following values:
;;
;;    - The PEL key sequence used for the major mode
;;    - The base name string of the PEL help PDF file for the major mode.
;;    - The symbol name of the `pel-pkg-for-xxx' user-option customization group if
;;      there is one for this major-mode, nil otherwise.
;;    - The symbol name of the major-mode customization group if one exists.
;;      There can also be a list of customization groups related to the major
;;      mode when several packages are used for that mode.
;;
;;   - An entry for the major mode inside the `pel--mode-letter-alist'
;;     constant. The entry is a list that holds the following elements:
;;
;;     - The major mode prefix name as a string.  For example, if the
;;       major-mode symbol name is `emacs-lisp-mode' then the string is
;;      "emacs-lisp".  As described at the beginning of this instruction set,
;;      this should correspond to the name 'xxx' you use everywhere else in PEL
;;      for this major-mode.
;;     - The PEL key prefix sequence for that major mode.  That should be the
;;       same as what was identified inside the `pel--prefix-to-topic-alist'
;;       entry for that major-mode.
;;
;;   - Add a cons cell entry for the major-mode inside the `pel--topic-alias' to map the
;;     simple name of the major mode to the real base name of the PEL PDF file
;;     for that major mode.  For example, for D the cons cell is ("d" . "pl-d")
;;     because PEL PDF files for programming languages have a name that starts
;;     with 'pl-' (for programming language).
;;
;;   - Determine if the major mode supports indentation and whether it's
;;     indentation style is completely controlled by the code of the
;;     major-mode (like go, for instance).
;;
;;     - If this is the case add the major mode name in the
;;       `pel--tab-controlling-major-modes' defconst list.
;;     - If it is not the case, then you need to add 2 defcustom entries
;;       inside the pel--options.el for the xxx mode:
;;
;;       - pel-xxx-tab-width
;;       - pel-xxx-use-tabs

;;** Global prefixes to specialized major-mode prefixes
;;    =================================================
;;
;; All PEL specialized prefixes start with <f11> SPC followed by another
;; character. These characters are listed below.
;; Not all of these are implemented yet, but I'm documented the currently
;; reserved character.  This is for reference and planning.
;;
;; Prefix keys:
;;  SPC     - prefix for sub keys
;;  C-s     - prefix for Scheme implementation
;;
;;  *       - All programming languages
;;  .       - APL
;;  :       - Smalltalk
;;  #       - FYPP - Fortran Python Pre-Processor
;;  $       - Shen            - Lisp/Prolog
;;  0       - ssh-authorized-keys-mode
;;  1       - ssh-known-host-mode
;;  2       - Modula2
;;  3       - Meson build system
;;  4       - M4
;;  5       - Ninja build back-end
;;  6       - Xmake
;;  7       - Seed7           - Extensible language.  Syntax evolved from Pascal/Modula/Ada
;;  8       - Algol
;;  9       - Rebol
;;  A       - Ada
;;  C       - C++
;;  D       - D
;;  E       - Elm
;;  F       - FORTRAN (modern, Fortran-90 syntax)
;;  G       - Groovy
;;  H       - VHDL
;;  J       - Java            -              JVM
;;  L       - Common Lisp     - Lisp Family
;;  M       - Makefile
;;  N       - NetRexx
;;  O       - Odin
;;  P       - Perl
;;  R       - REXX
;;  S       - Scala           -              JVM
;;  T       - Janet           - Lisp Family
;;  U       - Ruby
;;  V       - Verilog
;;  W       - AWK
;;  Z       - shell script modes
;;  a       - AppleScript
;;  c       - C
;;  d       - Dart
;;  e       - Erlang          -              BEAM language
;;  f       - Forth
;;  g       - Go
;;  h       - Haskell
;;  i       - Javascript
;;  j       - Julia
;;  k       - Kotlin          -              JVM
;;  l       - Emacs Lisp      - Lisp Family
;;  n       - Nim
;;  o       - OCaml           - ML Family
;;  p       - Python
;;  r       - Rust
;;  s       - Swift
;;  t       - Tcl
;;  u       - Lua
;;  v       - V
;;  x       - Elixir          -              BEAM Language
;;  y       - Pony
;;  z       - Reserved for shell terminals
;;  C-a     - Arc             - Lisp Family
;;  C-c     - CMake
;;  C-e     - Eiffel
;;  C-f     - Fennel          - Lisp Family, Lua
;;  C-g
;;  C-h     - Hy              - Lisp Family, Python
;;  C-i     -
;;  C-j     - Clojure         - Lisp Family, JVM
;;  C-l     - LFE             - Lisp Family, BEAM language
;;  C-m
;;  C-o     - Objective-C
;;  C-p     - Pike
;;  C-r     - ReasonML        - ML Family
;;  C-s C-s - Scheme Family   - Lisp Family
;;  C-s C-z - Chez            - Lisp & Scheme Family
;;  C-s C-i - Chibi           - Lisp & Scheme Family
;;  C-s C-k - Chicken         - Lisp & Scheme Family
;;  C-s C-b - Gambit          - Lisp & Scheme Family
;;  C-s C-e - Gerbil          - Lisp & Scheme Family
;;  C-s C-g - Guile           - Lisp & Scheme Family
;;  C-s C-m - MIT/GNU Scheme  - Lisp & Scheme Family
;;  C-s C-r - Racket          - Lisp & Scheme Family
;;  C-s C-h - Scsh            - Lisp & Scheme Family
;;  C-t     - Cram testing file  (next test should go under C-t and suffix)
;;  C-u     - Raku
;;  M-a     - AsciiDoc
;;  M-c     - Common Workspace Language (CWL)
;;  M-d     - DBML
;;  M-f     - Factor
;;  M-g     - GraphViz Dot
;;  M-k     - Kconfig
;;  M-l     - Outline mode
;;  M-m     - Markdown
;;  M-o     - OrgMode
;;  M-p     - Pascal
;;  M-r     - reStructuredText
;;  M-s     - SQL
;;  M-u     - PlantUML
;;  M-v     - CSV (comma-separated-value)
;;  M-y     - YAML
;;  M-z     - Zig
;;  M-A     - Alpaca          -              BEAM Language, Functional/ML
;;  M-C     - C3
;;  M-D     - Dired
;;  M-F     - FORTRAN fixed form (FORTRAN-77 and similar)
;;  M-G     - Gleam           -              BEAM Language
;;  M-H     - Hamler          -              BEAM Language, Functional/ML/Haskell
;;  M-M     - MscGen
;;  M-O     - Creole
;;  M-P     - Prolog
;;  M-R     - RPM
;;  M-S     - RPM Specfile
;;  M-Y     - YANG            - Specification definition language
;;
;;  SPC C-l - inferior-lfe-mode
;;  SPC b   - ibuffer-mode
;;  SPC c   - calendar-mode
;;  SPC C   - calc-mode
;;  SPC d d - diff-mode
;;  SPC d e - ediff-mode
;;  SPC d s - smerge-mode
;;  SPC v   - vc-dir-mode
;;  SPC t   - term-mode
;;  SPC z s - shell-mode
;;  SPC z t - term-mode
;;  SPC z v - vterm-mode

;;           - SNMP MIP
;;           - ANS.1

;; ---------------------------------------------------------------------------
;;* All Programming Language Support - <f11> SPC *
;;  ================================

(define-pel-global-prefix pel:for-programming    (kbd "<f11> SPC *"))
(define-pel-global-prefix pel:pgm-eldoc          (kbd "<f11> SPC * d"))

(define-key pel:pgm-eldoc "d" 'eldoc-mode)
(define-key pel:pgm-eldoc "?" 'pel-eldoc-setup-info)
(when pel-use-eldoc-box
  (pel-ensure-package-elpa eldoc-box from: melpa)
  (pel-autoload-file eldoc-box for:
                     eldoc-box-hover-mode
                     eldoc-box-hover-at-point-mode)

  (define-key pel:pgm-eldoc "b" 'eldoc-box-hover-mode)
  (define-key pel:pgm-eldoc "B" 'eldoc-box-hover-at-point-mode))

;; ---------------------------------------------------------------------------
;;** Language Server Mode Support
;;   ============================
;;
;; PEL supports LSP servers starting with Emacs 28.1
;; and eglot with Emacs 29.
;; On earlier versions of Emacs LSP was not supported efficiently.
;; However, PEL does not impose a version for the moment.

;;*** lsp-mode support
;;    ----------------
(when pel-use-lsp-mode
  (pel-ensure-package-elpa lsp-mode from: melpa))

(when pel-use-lsp-ui
  (pel-ensure-package-elpa lsp-ui from: melpa))

(when pel-use-emacs-ccls
  (pel-ensure-package-elpa ccls from: melpa))

;; ---------------------------------------------------------------------------
;;** Flycheck/Flymake Syntax Checking - <f11> !
;;   ==========================================
(define-pel-global-prefix pel:fly (kbd "<f11> !"))
(define-key pel:fly "E"  'pel-fly-toggle-engine)
(define-key pel:fly "!"  'pel-fly-toggle-syntax-check)
(define-key pel:fly "I"  'pel-fly-toggle-diag-at-eol)
(define-key pel:fly "L"  'pel-fly-list-diagnostics)
(define-key pel:fly "?"  'pel-fly-show-setup-info)

(when pel-use-flymake-collection
  (pel-ensure-package-elpa flymake-collection from: melpa))

(when pel-use-flycheck-eglot
  (pel-install-github-file "flycheck/flycheck-eglot/master"
                           "flycheck-eglot.el")
  (pel-autoload-file flycheck-eglot for:
                     flycheck-eglot-mode
                     global-flycheck-eglot-mode)
  (global-flycheck-eglot-mode 1))

(when pel-use-flycheck-inline
  (pel-install-github-file "flycheck/flycheck-inline/master"
                           "flycheck-inline.el")
  (pel-autoload-file flycheck-inline for:
                     flycheck-inline-mode))

(when pel-use-flycheck-projectile
  (pel-install-github-file "nbfalcon/flycheck-projectile/master"
                           "flycheck-projectile.el")
  (pel-autoload-file flycheck-projectile for:
                     flycheck-projectile-list-errors))

;; Mode Setting Helper Functions
;; -----------------------------
(pel-eval-after-load flymake
  (when (boundp 'flymake-mode-map)
    (define-key flymake-mode-map (kbd "M-n") 'flymake-goto-next-error)
    (define-key flymake-mode-map (kbd "M-p") 'flymake-goto-prev-error)))

;; Syntax Check with Flycheck (if requested)
;; -----------------------------------------
(when pel-use-flycheck
  (pel-ensure-package-elpa flycheck from: melpa)
  (pel-autoload-file flycheck for:
                     flycheck-mode
                     flycheck-select-checker)
    (pel-eval-after-load flycheck
      ;; By default get flycheck to use the initialized `load-path', not
      ;; 'emacs -Q' empty `load-path'.
      (when (and (boundp 'flycheck-emacs-lisp-load-path)
                 (null flycheck-emacs-lisp-load-path)
                 pel-force-flycheck-emacs-lisp-load-path-inherit)
        (setq flycheck-emacs-lisp-load-path 'inherit))
      ;; Add key bindings to navigate errors.
      (when (boundp 'flycheck-mode-map)
        (define-key flycheck-mode-map (kbd "M-n") 'flycheck-next-error)
        (define-key flycheck-mode-map (kbd "M-p") 'flycheck-previous-error))))

;; ---------------------------------------------------------------------------
;;** Software Build Tool Support
;;   ===========================

;;*** CMake support
;;    -------------
(when pel-use-cmake
  (pel-ensure-package-elpa cmake-mode from: melpa)
  (if (and pel-use-tree-sitter
           pel-emacs-has-dynamic-module-support-p
           (pel-package-installed-p 'cmake-ts-mode))
      (pel-set-auto-mode cmake-ts-mode for:
                         "CMakeLists.txt"
                         ".cmake")
    (pel-set-auto-mode cmake-mode for:
                       "CMakeLists.txt"
                       ".cmake")))

;;*** Makefile editing support
;;    ------------------------
;; Nothing needs to be installed as make support is built-in Emacs.

(when pel-use-makefile
  (define-pel-global-prefix pel:for-make (kbd "<f11> SPC M"))

  ;; Add support for the make file modes specified by customization
  (dolist (pattern-mode pel-make-mode-alist)
    (add-to-list 'auto-mode-alist pattern-mode))

  (pel-eval-after-load make-mode
    (pel-config-major-mode makefile pel:for-make :no-ts
      (define-key pel:for-make (kbd "<up>")      'makefile-previous-dependency)
      (define-key pel:for-make (kbd "<down>")    'makefile-next-dependency)
      (define-key pel:for-make (kbd "<M-up>")    'pel-make-previous-macro)
      (define-key pel:for-make (kbd "<M-down>")  'pel-make-next-macro)
      (define-key pel:for-make (kbd "C-M-i")     'completion-at-point)
      (when (boundp 'makefile-mode-map)
        (let ((map makefile-mode-map))
          (define-key map (kbd "<f6> <right>") 'pel-make-forward-conditional)
          (define-key map (kbd "<f6> <left>")  'pel-make-backward-conditional)
          (define-key map (kbd "<f6> <down>")  'pel-make-outward-forward-conditional)
          (define-key map (kbd "<f6> <up>")    'pel-make-outward-backward-conditional)
          (define-key map (kbd "<f6> o")       'pel-make-conditionals-occur))))))

;;*** Meson build system
;;    ------------------
(when pel-use-meson
  (define-pel-global-prefix pel:for-meson (kbd "<f11> SPC 3"))

  (pel-ensure-package-elpa meson-mode from: melpa)
  (pel-set-auto-mode meson-mode for:
                     "meson.build"
                     "meson_options.txt"
                     "meson.options")
  (pel-eval-after-load meson-mode
    (pel-config-major-mode meson pel:for-meson :no-ts)))

;;*** Ninja build-backend
;;    -------------------
(when pel-use-ninja
  (define-pel-global-prefix pel:for-ninja (kbd "<f11> SPC 5"))

  (pel-ensure-package-elpa ninja-mode from: melpa)
  (pel-set-auto-mode ninja-mode for: ".ninja")
  (pel-eval-after-load ninja-mode
    (pel-soft-require-or-warn pel-iedit-modes-support
      (declare-function pel-iedit-enhance-ninja "pel-iedit-modes-support" ())
      (add-hook 'ninja-mode-hook #'pel-iedit-enhance-ninja)
      (pel-config-major-mode ninja pel:for-ninja :no-ts))))

;;*** Nix Package Manager Support
;;    ---------------------------
(when pel-use-nix
  (pel-ensure-package-elpa nix-mode from: melpa)
  (pel-set-auto-mode nix-mode for: ".nix")
  (pel-eval-after-load nix-mode
    (defun pel-nix-help (&optional open-github-page-p)
      "Open Nix PDF"
      (interactive "P")
      (pel-help-open-pdf "pl-nix" open-github-page-p))
    (pel-config-major-mode nix :no-f12-keys :no-ts
      (when (boundp 'nix-mode-map)
        (let ((map nix-mode-map))
          (define-key map (kbd "<f12> <f1>") 'pel-nix-help))))))

;;*** Tup Built Tool Support
;; ------------------------
(when pel-use-tup
  (pel-install-github-file "pierre-rouleau/tup-mode/master" "tup-mode.el")
  (pel-autoload-file tup-mode for: tup-mode)
  (pel-set-auto-mode tup-mode for:
                     ".tup"
                     "Tupfile"
                     "tup.config")
  (pel-eval-after-load tup-mode
    (defun pel-tup-help (&optional open-github-page-p)
      "Open Tup PDF"
      (interactive "P")
      (pel-help-open-pdf "pl-tup" open-github-page-p))

    (pel-config-major-mode tup :no-f12-keys :no-ts
      (when (boundp 'tup-mode-map)
        (let ((map tup-mode-map))
          (define-key map (kbd "<f12> <f1>") 'pel-tup-help))))))

;;*** XMake Build System Support
;;    --------------------------
(when pel-use-xmake
  (when pel-use-xmake-emacs
    (pel-install-github-file "MiroYld/xmake-emacs/master" "xmake.el")
    (pel-autoload-file "xmake.el" for:
                       xmake-build
                       xmake-clean
                       xmake-run)))
;; ---------------------------------------------------------------------------
;;** Object File/ Executable File Format Support

;;*** Intel-Hex object file format support
;;    ------------------------------------
(when pel-use-intel-hex
  (pel-ensure-package-elpa intel-hex-mode from: melpa)
  (pel-set-auto-mode intel-hex-mode for:
                     ".hex"
                     ".a90"
                     ".a43"
                     ".ihx")
  (pel-eval-after-load intel-hex-mode
    (pel-config-major-mode intel-hex :no-f12-keys :no-ts)))

;;*** ELF - Executable & Linkable File
;;    --------------------------------
(when pel-use-elf-mode
  (if (executable-find "readelf")
      (progn
        (pel-install-github-file "pierre-rouleau/elf-mode/master" "elf-mode.el")
        ;; Activate elf-mode from file content, not file name:
        ;; for files that begin with 0x7f followed by 'ELF'.
        (add-to-list 'magic-mode-alist (cons "ELF" 'elf-mode))
        (pel-autoload-file elf-mode for: elf-mode))
    (display-warning :warning
                     "pel-use-elf-mode is on, but can't find readelf executable!")))

;; ---------------------------------------------------------------------------
;;** Writing-Tools
;;   -------------
;;
(define-pel-global-prefix pel:writing-tools (kbd "<f11> W"))

(when pel-use-artbollocks-mode
  ;; (pel-ensure-package-elpa artbollocks-mode from: melpa)
  (pel-install-github-file "pierre-rouleau/artbollocks-mode/master"
                           "artbollocks-mode.el")
  (pel-autoload-file artbollocks-mode for:
                     artbollocks-mode)
  (define-key pel:writing-tools "a" 'artbollocks-mode))

;; Text Translation
(when (and pel-use-go-translate
           pel-emacs-28-or-later-p)
  (pel-ensure-package-elpa gt from: melpa)
  (define-pel-global-prefix pel:go-translate (kbd "<f11> W T"))
  (define-key pel:writing-tools "T" 'gt-translate))

(when pel-use-wc-mode
  (pel-ensure-package-elpa wc-mode from: melpa)
  (define-key pel:writing-tools "c" 'wc-mode))

(when pel-use-writegood-mode
  (pel-ensure-package-elpa writegood-mode from: melpa)
  (define-pel-global-prefix pel:writegood (kbd "<f11> W g"))
  (define-key pel:writegood "g" 'writegood-mode)
  (define-key pel:writegood "v" 'writegood-version)
  (define-key pel:writegood "r" 'writegood-reading-ease)
  (define-key pel:writegood "l" 'writegood-grade-level))

(when pel-use-writeroom-mode
  (pel-ensure-package-elpa writeroom-mode from: melpa)
  (define-pel-global-prefix pel:writeroom (kbd "<f11> W r"))
  (define-key pel:writeroom "r" 'writeroom-mode)
  (define-key pel:writeroom "+" 'writeroom-increase-width)
  (define-key pel:writeroom "-" 'writeroom-decrease-width)
  (define-key pel:writeroom "0" 'writeroom-adjust-width)
  (define-key pel:writeroom "m" 'writeroom-toggle-mode-line))

(when pel-use-harper-ls
  (when (boundp 'eglot-server-programs)
    (cond
     ((eq pel-use-harper-ls 'english-prose-mode-plaintext)
      (with-eval-after-load 'eglot
        (add-to-list
         'eglot-server-programs
         '((english-prose-mode :language-id "plaintext")
           .
           ("harper-ls" "--stdio")))))
     (t (dolist (m pel-use-harper-ls)
          (with-eval-after-load 'eglot
            (add-to-list 'eglot-server-programs
                         (cons m '("harper-ls" "--stdio")))))))))

(when pel-use-pr-whisper
  (pel-quelpa-install
      (pr-whisper :repo "pierre-rouleau/pr-whisper" :fetcher github))
  (pel-autoload-file pr-whisper for:
                     pr-whisper-stop-record
                     pr-whisper-toggle-recording
                     pr-whisper-transcribe-file
                     pr-whisper-insert-from-history)
  (define-key pel:writing-tools "W" 'pr-whisper-toggle-recording)
  (define-key pel:writing-tools "F" 'pr-whisper-transcribe-file)
  (define-key pel:writing-tools "H" 'pr-whisper-insert-from-history)
  (define-key pel:writing-tools "S" 'pr-whisper-stop-record))

(when pel-use-flymake-vale
  (pel-install-github-file "tpeacock19/flymake-vale/master"
                           "flymake-vale.el")

  (unless (fboundp 'flymake-vale-load)
    (autoload 'flymake-vale-load "flymake-vale"))
  (declare-function flymake-vale-load "flymake-vale"))

(when pel-use-flycheck-vale
  (pel-install-github-file "abingham/flycheck-vale/master"
                           "flycheck-vale.el")

  ;; (unless (fboundp 'flymake-vale-load)
  ;;   (autoload 'flymake-vale-load "flymake-vale"))
  ;; (declare-function flymake-vale-load "flymake-vale")
  )
;; ---------------------------------------------------------------------------
;;** All C-like programming languages: C, C++, Objective-C, Pike
;;   -----------------------------------------------------------
(when (or pel-use-c
          pel-use-c++
          pel-use-objc
          pel-use-pike)

  ;; Associate .h file with C/C++/Objective mode dispatcher because the .h
  ;; files are used in C, C++ and Objective-C.  The dispatcher function
  ;; detects the language from the file content and activates the appropriate
  ;; major mode. remove the old C/C++ dispatcher and use the C/C++/Objective-C
  ;; dispatcher PEL provides.
  ;;
  ;; Note that Pike also use .h files, but those files contain standard C or
  ;; C++ code.  Therefore it is important to run this code if only Pike is
  ;; activated.
  (setq auto-mode-alist (delete '("\\.h\\'" . c-or-c++-mode) auto-mode-alist))
  (pel-set-auto-mode pel-cc-mode for: ".h")

  (when pel-use-call-graph
    (pel-ensure-package-elpa call-graph from: melpa)
    (pel-autoload-file call-graph for: call-graph)))

;; ---------------------------------------------------------------------------
;;** All CC Mode keys for AWK, C, C++, D, Objective-C & Pike
;;   -------------------------------------------------------
(when (or pel-use-awk
          pel-use-c
          pel-use-c++
          pel-use-d
          pel-use-objc
          pel-use-pike
          pel-use-c3)

  ;; Autoload cc-cmds for the c-hungry-delete commands.
  ;; Also autoload c-toggle-hungry-state because it is is used for
  ;; CC Mode compliant modes (see later sections of code, below).
  (pel-autoload-file cc-cmds for:
                     c-context-open-line
                     c-fill-paragraph
                     c-hungry-delete-backwards
                     c-hungry-delete-forward
                     c-toggle-auto-newline
                     c-toggle-electric-state
                     c-toggle-hungry-state
                     c-toggle-syntactic-indentation)
  (pel-autoload-file pel-cc for: pel-c-toggle-comment-style)

  (defun pel--map-cc-for (prefix
                          setup-prefix
                          &optional guess-prefix
                          c-preproc-prefix c-search-replace-prefix)
    "Map in the PEL keys for CC Mode in the global keymap specified by PREFIX.
If C-PREPROC-PREFIX also bind the keys for C preprocessor related
commands and sub-keys inside that prefix.  If a key must be
assigned to something different for the programming language just
bind it again after this call."
    ;; sexp navigation commands
    (define-key prefix (kbd "<right>")  'forward-sexp)
    (define-key prefix (kbd "<left>")   'backward-sexp)
    (define-key prefix (kbd "<up>")     'beginning-of-defun)
    (define-key prefix (kbd "<down>")   'end-of-defun)
    (define-key prefix (kbd "<M-up>")   'pel-end-of-previous-defun)
    (define-key prefix (kbd "<M-down>") 'pel-beginning-of-next-defun)

    (when guess-prefix
      ;; guess style
      (define-key guess-prefix "g" 'c-guess-buffer-no-install)
      (define-key guess-prefix "B" 'c-guess-buffer)
      (define-key guess-prefix "G" 'c-guess)
      (define-key guess-prefix "I" 'c-guess-install)
      (define-key guess-prefix "R" 'c-guess-region)
      (define-key guess-prefix "?" 'c-guess-view))

    ;; setup - electric mode control
    (define-key setup-prefix "?"         'pel-cc-mode-info)
    (define-key setup-prefix (kbd "C-i") 'pel-cc-set-indent-width)
    (define-key setup-prefix "e"         'c-toggle-electric-state)
    (define-key setup-prefix "s"         'c-set-style) ; interactively select style
    (define-key setup-prefix "i"         'c-toggle-syntactic-indentation)
    (define-key setup-prefix (kbd "M-;") 'pel-c-toggle-comment-style)
    (define-key setup-prefix (kbd "DEL") 'c-toggle-hungry-state)
    (define-key setup-prefix (kbd "M-RET") 'c-toggle-auto-newline)
    (define-key setup-prefix (kbd "RET")   'pel-cc-change-newline-mode)

    (when (boundp 'c-mode-base-map)
      (define-key c-mode-base-map [remap c-toggle-comment-style]
                  'pel-c-toggle-comment-style))

    ;; electric mode control
    (define-key prefix (kbd "M-b")  #'subword-mode)
    (define-key prefix (kbd "M-p")  #'superword-mode)
    (define-key prefix (kbd "C-o")   'open-line)
    (define-key prefix      "F"      'c-fill-paragraph)
    (define-key prefix      "f"      'c-display-defun-name)
    ;;
    ;; reserve "." for a command that find the thing at point in C (via CTags?)
    (define-key prefix      ")"      #'check-parens)
    ;; Alternate file
    (define-key prefix (kbd "M-f") 'pel-open-file-alternate)

    (define-key prefix (kbd "h (")  #'show-paren-mode)
    (when pel-use-rainbow-delimiters
      (define-key prefix (kbd "h )")  'rainbow-delimiters-mode))
    (when c-preproc-prefix
      (define-key prefix (kbd "M-#")  'hide-ifdef-mode)
      (define-key c-preproc-prefix "#" 'c-macro-expand)
      (define-key c-preproc-prefix "H" 'hide-ifdefs)
      (define-key c-preproc-prefix "S" 'show-ifdefs)
      (define-key c-preproc-prefix "h" 'hide-ifdef-block)
      (define-key c-preproc-prefix "s" 'show-ifdef-block)
      (define-key c-preproc-prefix "d" 'hide-ifdef-define)
      (define-key c-preproc-prefix "u" 'hide-ifdef-undef)
      (define-key c-preproc-prefix "D" 'hide-ifdef-set-define-alist)
      (define-key c-preproc-prefix "U" 'hide-ifdef-use-define-alist)
      (define-key c-preproc-prefix "r" 'hide-ifdef-toggle-read-only)
      (define-key c-preproc-prefix "w" 'hide-ifdef-toggle-shadowing)
      (define-key c-preproc-prefix "C" 'hif-clear-all-ifdef-defined)
      (define-key c-preproc-prefix "e" 'hif-evaluate-macro)
      (define-key c-preproc-prefix "n" 'pel-pp-next-directive)
      (define-key c-preproc-prefix "p" 'pel-pp-prev-directive)
      (define-key c-preproc-prefix "?" 'pel-pp-show-state))
    ;; C/C++ specific commands (not provided to D)
    (when c-search-replace-prefix
      (define-key c-search-replace-prefix "n" 'pel-c-search-equal-NULL)
      (define-key c-search-replace-prefix "N" 'pel-c-search-not-equal-NULL)
      (define-key c-search-replace-prefix "f" 'pel-c-search-equal-false)
      (define-key c-search-replace-prefix "F" 'pel-c-search-not-equal-false)
      (define-key c-search-replace-prefix "t" 'pel-c-search-equal-true)
      (define-key c-search-replace-prefix "T" 'pel-c-search-not-equal-true)
      (define-key c-search-replace-prefix "*" 'pel-c-search-any-comparison-problem)
      (define-key c-search-replace-prefix (kbd "C-f") 'pel-c-fix-comparison-problems)
      (define-key c-search-replace-prefix "#" 'pel-c-search-preproc-if)
      (define-key c-search-replace-prefix "0" 'pel-c-search-preproc-if-set)
      (define-key c-search-replace-prefix (kbd "C-p") 'pel-c-fix-preproc-if-problems)))
  (declare-function pel--map-cc-for "pel_keys")

  (defun pel--setup-for-cc ()
    "More setup for CC modes: add c preprocessor hydra and navigation."
    ;; The pel-⅀c-preproc requires Hydra: load it via the `pel--load-hydra'.
    ;; Note that `pel--load-hydra' removes itself and its presence is used as an
    ;; indication.  So we must check for it being bound and we must NOT use a
    ;; `declare-function' for it even if it was conditionally defined (which
    ;; currently is not the case anyway).
    (when (and pel-use-hydra
               (fboundp 'pel--load-hydra))
      (pel--load-hydra :no-request))
    (let ((map (cond
                ((and (eq major-mode 'awk-mode)
                      (boundp 'awk-mode-map))
                 awk-mode-map)
                ((and (eq major-mode 'c-mode)
                      (boundp 'c-mode-map))
                 c-mode-map)
                ((and (eq major-mode 'c-ts-mode)
                      (boundp 'c-ts-mode-map))
                 c-ts-mode-map)
                ((and (eq major-mode 'c++-mode)
                      (boundp 'c++-mode-map))
                 c++-mode-map)
                ((and (eq major-mode 'c++-ts-mode)
                      (boundp 'c++-ts-mode-map))
                 c++-ts-mode-map)
                ((and (eq major-mode 'objc-mode)
                      (boundp 'objc-mode-map))
                 objc-mode-map)
                ((and (eq major-mode 'pike-mode)
                      (boundp 'pike-mode-map))
                 pike-mode-map)
                (t nil))))
      (when map
        ;; AWK supports the switch statement, but nothing else.
        (define-key map (kbd "<f6> t w s")  'pel-cc-to-switch-begin)
        (define-key map (kbd "<f6> t w e")  'pel-cc-to-switch-end)

        (unless (eq major-mode 'awk-mode)
          (define-key map (kbd "<f6> <right>") 'pel-c-preproc-forward-conditional)
          (define-key map (kbd "<f6> <left>")  'pel-c-preproc-backward-conditional)
          (define-key map (kbd "<f6> <down>")  'pel-c-preproc-outward-forward-conditional)
          (define-key map (kbd "<f6> <up>")    'pel-c-preproc-outward-backward-conditional)
          (define-key map (kbd "<f6> o")       'pel-c-preproc-conditionals-occur)
          (define-key map (kbd "<f6> <f8> o")  'pel-c-preproc-conditionals-multi-occur)
          ;; [:todo 2024-01-04, by Pierre Rouleau: find a way to set a prefix
          ;;                    inside the map to provide better info when the
          ;;                    which-key-mode is used to display command names]
          (define-key map (kbd "<f6> t e s")  'pel-cc-to-enum-begin)
          (define-key map (kbd "<f6> t e e")  'pel-cc-to-enum-end)
          (define-key map (kbd "<f6> t u s")  'pel-cc-to-union-begin)
          (define-key map (kbd "<f6> t u e")  'pel-cc-to-union-end)
          (define-key map (kbd "<f6> t s s")  'pel-cc-to-struct-begin)
          (define-key map (kbd "<f6> t s e")  'pel-cc-to-struct-end)
          (when (eq major-mode 'c++-mode)
            (define-key map (kbd "<f6> t c s")  'pel-cc-to-class-begin)
            (define-key map (kbd "<f6> t c e")  'pel-cc-to-class-end)))))
    ;; Set tab-width for the buffer as specified by the PEL user option for
    ;; the major mode.
    (setq-local tab-width (pel-major-mode-symbol-value "pel-%s-tab-width")))

  (declare-function pel--setup-for-cc "pel_keys")

  (defun pel--set-cc-style (mode bracket-style newline-mode)
    "Set the BRACKET-STYLE and NEWLINE-MODE for MODE.
MODE must be a symbol."
    (if (and (require 'cc-vars nil 'noerror)
             (boundp 'c-default-style))
        (progn
          (let* ((used-style  (assoc mode c-default-style))
                 (force-style (not
                               (and used-style
                                    (string-equal (cdr used-style) bracket-style)))))
            (when force-style
              (add-to-list 'c-default-style (cons mode bracket-style))
              (c-set-style bracket-style :dont-override-default)))
          ;; Activate CC mode specific local bindings
          (pel-require 'pel-cc)
          (if (boundp 'pel-cc-newline-mode)
              (setq pel-cc-newline-mode newline-mode)
            (error "Failed loading pel-align!"))
          (local-set-key     (kbd "C-o")   'c-context-open-line)
          (local-set-key     (kbd "RET")   'pel-cc-newline))
      (display-warning 'pel--set-cc-style
                       "Problem loading cc-vars!"
                       :error)))
  (declare-function pel--set-cc-style "pel_keys"))

;; ---------------------------------------------------------------------------
;;** All Lisp-style Programming languages Support
;;   --------------------------------------------

(when pel-use-lispy
  ;; abo-abo lispy has been unfortunately unmaintained for a while, enzuru
  ;; has created and maintains a fork which can be installed.
  ;; Use enzuru fork when requested (quelpa should also be available),
  ;; otherwise use abo-abo original repo.
  ;; Unfortunately package-installed-p is auto-loaded only on Emacs >= 29.1
  (require 'package)
  (when (fboundp 'package-installed-p)
    (if (and (eq pel-use-lispy 'use-enzuru-lispy)
             (not (package-installed-p 'lispy)))
        (pel-quelpa-install (lispy :repo "enzuru/lispy" :fetcher github))
      (pel-ensure-package-elpa lispy from: melpa)))

  (defun pel--activate-lispy ()
    "Activate lispy lazily."
    (if (and (require 'pel-lispy nil 'noerror)
             (fboundp 'pel-lispy-mode))
        (pel-lispy-mode)
      (display-warning
       'pel-lispy
       "Failed loading pel-lispy which controls the use of lispy within PEL.
  Verify your PEL installation: refer to PEL manual."
       :error)))
  (declare-function pel--activate-lispy "pel_keys")

  ;; Setup activation of Lispy for specified major modes that are allowed.
  (pel-add-hook-for 'pel-modes-activating-lispy
                    #'pel--activate-lispy
                    pel-allowed-modes-for-lispy)

  ;; Control some keys in the Lispy keyboard map.
  (pel-eval-after-load lispy
    ;; Update lispy key-map according to PEL user-options.
    (if (boundp 'lispy-mode-map)
        (unless pel-enable-lispy-meta-return
          (define-key lispy-mode-map (kbd "M-RET") nil))
      (display-warning 'pel-lispy
                       "The lispy-mode-map is not bound.
  Cannot disable lispy-meta-return binding to M-RET!"
                       :error)))

  ;; The pel-lispy file controls the loading of lispy.
  (pel-autoload-file lispy for: lispy-mode)
  (pel-autoload-file pel-lispy for:
                     pel-lispy-mode
                     lispy-describe-inline
                     lispy-arglist-inline))

(when pel-use-lisp-docstring-toggle
  (pel-install-github-file "gggion/lisp-docstring-toggle/master"
                           "lisp-docstring-toggle.el")
  (pel-autoload-file lisp-docstring-toggle for:
                     lisp-docstring-toggle-mode
                     lisp-docstring-toggle
                     lisp-docstring-toggle-at-point
                     lisp-docstring-toggle-debug-show-docstring-snippets))

(defun pel--lisp-languages-map-for (prefix)
  "Map in the PEL keys for Lisp-like mode in the keymap for PREFIX."
  (define-key prefix (kbd "<down>")   'pel-elisp-beginning-of-next-form)
  (define-key prefix (kbd "<up>")     'pel-elisp-beginning-of-previous-form)
  (define-key prefix (kbd "<M-down>") 'pel-elisp-beginning-of-next-defun)
  (define-key prefix (kbd "<M-up>")   'pel-elisp-beginning-of-previous-defun)
  ;;
  (define-key prefix (kbd "<C-down>")   'pel-elisp-to-name-of-next-form)
  (define-key prefix (kbd "<C-up>")     'pel-elisp-to-name-of-previous-form)
  (define-key prefix (kbd "<C-M-down>") 'pel-elisp-to-name-of-next-defun)
  (define-key prefix (kbd "<C-M-up>")   'pel-elisp-to-name-of-previous-defun)
  ;;
  (define-key prefix (kbd "<left>")  'pel-end-of-previous-defun)
  (define-key prefix (kbd "<right>") 'end-of-defun)
  ;;
  (define-key prefix   (kbd "M-p") #'superword-mode)
  (define-key prefix   ")"         #'check-parens)

  (define-key prefix   (kbd "h (") #'show-paren-mode)
  (when pel-use-rainbow-delimiters
    (define-key prefix (kbd "h )")  'rainbow-delimiters-mode))
  ;;
  (when pel-use-parinfer
    (cond
     ((memq pel-use-parinfer '(t use-pel-elpa-attic-copy))
      (define-key prefix (kbd "M-i")  'parinfer-mode)
      (define-key prefix (kbd "M-I")  'parinfer-toggle-mode))

     ((eq pel-use-parinfer 'use-parinfer-rust-mode)
      (define-key prefix (kbd "M-i") 'parinfer-rust-mode)
      (define-key prefix (kbd "M-I") 'parinfer-rust-switch-mode)
      ;; parinfer-rust-toggle-disable
      ;; parinfer-rust-toggle-debug
      ;; parinfer-rust-toggle-paren-mode2
      )))

  (define-key prefix   (kbd "M-s") #'semantic-mode)
  (define-key prefix (kbd "M-n") 'pel-elisp-set-navigate-target-form)
  (define-key prefix (kbd "M-N") 'pel-toggle-paren-in-column-0-is-defun-start)
  (when pel-use-lispy
    (define-key prefix (kbd "M-L") 'pel-lispy-mode)
    (define-key prefix "1"         'lispy-describe-inline)
    (define-key prefix "2"         'lispy-arglist-inline)
    (define-key prefix "3"         'lispy-right)
    (define-key prefix "4"         'lispy-x)
    (define-key prefix "7"         'lispy-cursor-down)
    (define-key prefix "8"         'lispy-parens-down)
    (define-key prefix "9"         'lispy-out-forward-newline)
    (define-key prefix (kbd "DEL") 'lispy-kill-at-point))
  (when pel-use-lisp-docstring-toggle
    (define-key prefix (kbd "' m") 'lisp-docstring-toggle-mode)
    (define-key prefix (kbd "' '") 'lisp-docstring-toggle)
    (define-key prefix (kbd "' .") 'lisp-docstring-toggle-at-point)
    (define-key prefix (kbd "' d") 'lisp-docstring-toggle-debug-show-docstring-snippets)))

;; ---------------------------------------------------------------------------
;;** All BEAM programming Language common tools
;;   ------------------------------------------
(when (or pel-use-erlang
          pel-use-elixir
          pel-use-lfe
          pel-use-gleam)
  (when pel-use-flycheck-rebar3
    (pel-install-github-files "joedevivo/flycheck-rebar3/master"
                              "flycheck-rebar3.el")
    (pel-autoload-file flycheck-rebar3 for:
                       flycheck-rebar3-setup)))
;; TODO: test and complete dependency management of flycheck and rebar3

;; ---------------------------------------------------------------------------
;;** Ada programming language
;;   ------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC A`` : Ada

(when pel-use-ada
  (pel-setup-major-mode ada :same-for-ts
    at-init:
    ;; 1- Install required packages for Ada
    ;;    - Always install ada-mode when Ada is used.
    (pel-ensure-package-elpa ada-mode from: gnu)
    ;;    - Install ada-ts-mode when tree-sitter is used.
    (when pel-use-tree-sitter
      (pel-ensure-package-elpa ada-ts-mode from: melpa))

    ;; 2- Associate files with Ada mode dispatcher.  Uses a mode fixer.
    ;; 3- Speedbar support for Ada
    (eval-when-compile
      (defconst pel--ada-file-patterns
        '(".ads"           ; Ada Description/Specification
          ".adb"           ; Ada Body
          ".ada"           ; general Ada source file
          ".gpr"           ; GNAT project file - Ada like syntax
          )))
    (pel-set-auto-mode pel-ada-mode for: pel--ada-file-patterns)
    (when pel-use-speedbar
      (pel-add-speedbar-for pel--ada-file-patterns))

    ;; 4- Define Buffer keymap for Ada
    (define-pel-global-prefix pel:for-ada (kbd "<f11> SPC A"))
    (define-key pel:for-ada "?" 'pel-ada-setup-info)
    (define-key pel:for-ada (kbd "M-f") 'pel-open-file-alternate)
    (define-key pel:for-ada (kbd "c")   'pel-ada-check)))

;; ---------------------------------------------------------------------------
;;** Algol programming language
;;   --------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC 8`` : Algol
(when pel-use-algol
  (pel-setup-major-mode a68 :no-ts
    key-prefix: pel:for-algol
    ;; ---------------
    at-init:
    ;; 1- Install required packages for Algol
    (pel-install-file
     "https://git.sr.ht/~jemarch/a68-mode/blob/master/a68-mode.el"
     "a68-mode.el")
    (pel-autoload-file a68-mode for: a68-mode)

    ;; 2- Associate files with Algol mode
    (pel-set-auto-mode a68-mode for: ".a68")

    ;; 3- Speedbar support for Algol
    (when pel-use-speedbar
      (pel-add-speedbar-extension ".a68"))

    ;; 4- Define Buffer keymap for Algol
    (define-pel-global-prefix pel:for-algol (kbd "<f11> SPC 8"))))

;; ---------------------------------------------------------------------------
;;** AppleScript support
;; Function Keys - <f11> - Prefix ``<f11> SPC a`` :
(when pel-use-applescript
  (pel-setup-major-mode apples :no-ts
    key-prefix:  pel:for-applescript
    ;; ---------------
    at-init:
    ;; 1- Install required packages for Applescript
    ;;    The Melpa package does not seemed maintained. Use my copy instead.
    (pel-install-github-files "pierre-rouleau/apples-mode/master"
                              '("apples-mode.el"
                                "apples-mode/comment"
                                "apples-mode/considering"
                                "apples-mode/considering-application-responses"
                                "apples-mode/display-dialog"
                                "apples-mode/if"
                                "apples-mode/ignoring"
                                "apples-mode/ignoring-application-responses"
                                "apples-mode/on"
                                "apples-mode/repeat"
                                "apples-mode/repeat-until"
                                "apples-mode/repeat-while"
                                "apples-mode/repeat-with"
                                "apples-mode/tell-application"
                                "apples-mode/tell-application-to-activate"
                                "apples-mode/try"
                                "apples-mode/using-terms-from-application"
                                "apples-mode/with-timeout-of-seconds"
                                "apples-mode/with-transaction"))
    (pel-autoload-file apples-mode for:
                       apples-mode
                       apples-open-scratch)
    ;; 2- Associate files with apples-mode
    (pel-set-auto-mode apples-mode for: ".applescript")
    ;; 3- Speedbar support for Applescript
    (when pel-use-speedbar
      (pel-add-speedbar-extension ".applescript"))
    ;; 4- Define Buffer keymap for Applescript
    (define-pel-global-prefix pel:for-applescript (kbd "<f11> SPC a"))
    (define-key pel:for-applescript "s" 'apples-open-scratch)
    (define-key pel:for-applescript "c" 'pel-applescript-compile)

    ;; ---------------
    when-buffer-opens:
    ;; When an .applescript buffer opens, `apples-mode' uses
    ;; `apples-indent-offset' for indentation.
    (when (boundp 'apples-indent-offset)
      (pel-setq-local-unless-filevar apples-indent-offset
                                     pel-apples-indent-width)
      (when (boundp 'apples-continuation-offset)
        (pel-setq-local-unless-filevar apples-continuation-offset
                                       pel-apples-indent-width)))))

;; ---------------------------------------------------------------------------
;;** Arc Programming Language Support
;;   --------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC C-a`` :
(when pel-use-arc
  (pel-setup-major-mode arc :no-ts
    features: arc
    ;; ---------------
    at-init:
    (pel-autoload-file arc for: arc-mode)
    (pel-autoload-file inferior-arc for: run-arc)
    (pel-install-github-files "arclanguage/anarki/master/extras"
                              '("arc.el"
                                "inferior-arc.el"))
    ;; associate .arc file with arc-mode
    (pel-set-auto-mode arc-mode for: ".arc")
    (when pel-use-speedbar
      (pel-add-speedbar-extension ".arc"))

    (define-pel-global-prefix pel:for-arc (kbd "<f11> SPC C-a"))
    (pel--lisp-languages-map-for pel:for-arc)))

;; ---------------------------------------------------------------------------
;;** Awk Programming Language Support
;;   -------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC W`` : Awk
(when pel-use-awk

  ;; Awk support is built-in Emacs, provided by cc-mode
  (pel-setup-major-mode awk :no-ts
    features: cc-mode
    ;; ---------------
    at-init:
    (when pel-use-speedbar (pel-add-speedbar-extension ".awk"))

    (define-pel-global-prefix pel:for-awk   (kbd "<f11> SPC W"))
    (define-pel-global-prefix pel:awk-setup (kbd "<f11> SPC W <f4>"))
    (define-pel-global-prefix pel:awk-guess (kbd "<f11> SPC W <f4> g"))

    ;; ---------------
    after-feature-load:
    (pel--map-cc-for pel:for-awk
                     pel:awk-setup
                     pel:awk-guess)

    ;; ---------------
    when-buffer-opens:
    ;; 1) set the style: it identifies everything
    (pel--set-cc-style 'awk-mode pel-awk-bracket-style pel-awk-newline-mode)
    ;; 2) apply modifications requested by PEL user options.
    ;;    set variables only available in a CC mode with PEL
    ;;    user-options unless the file-variable sets it.
    (unless (assoc 'c-basic-offset file-local-variables-alist)
      (pel-setq-local c-basic-offset pel-awk-indent-width))
    ;; 3) set fill-column to PEL specified C's default if specified
    (when pel-awk-fill-column
      (setq-local fill-column pel-awk-fill-column))
    ;; 4) Set default auto-newline mode as identified by PEL user option
    (c-toggle-auto-newline (pel-mode-toggle-arg pel-cc-auto-newline))
    ;; 5) Configure M-( to put parentheses after a function name.
    (set (make-local-variable 'parens-require-spaces) nil)
    ;; 6) Set tab-width for the buffer as specified by the PEL user option
    ;; for the major mode.
    (setq-local tab-width pel-awk-tab-width)
    ;; 7) no skeleton for AWK at the moment.
    ;; 8) extra setup
    (pel--setup-for-cc)
    (setq-local pel-indentation-width-control-variables
                '(pel-awk-indent-width c-basic-offset))
    (setq-local pel-indentation-other-control-variables
                '(c-syntactic-indentation))
    ;; Add imenu support for AWK: functions and blocks.
    (setq-local imenu-generic-expression
                '(("Functions" "^[ \t]*function[ \t]+\\([a-zA-Z0-9_]+\\)" 1)
                  ("Blocks" "^[ \t]*\\(BEGIN\\|END\\)\\_>" 1)))))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** C Programming Language Support
;;   ------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC c``
;;
;; Notes:
;; C editing is always available in Emacs via the CC Mode and the c-mode
;; that is part of Emacs.  All autoloading is already set by Emacs.  The only
;; extra code needed is to add the specialized menu and then activate it,
;; along with the specialized CC Mode minor modes via the c-mode-hook.
;;
;; For C, no mode fixer is required: using the `c-ts-mode' does not prepend
;; a new entry inside `auto-mode-alist' to always associate C files with
;; `c-ts-mode'.
;;
(when pel-use-c
  (pel-setup-major-mode c :same-for-ts
    features: (cc-mode c-ts-mode)
    ;; ---------------
    at-init:
    (define-pel-global-prefix pel:for-c         (kbd "<f11> SPC c"))
    (define-pel-global-prefix pel:c-setup       (kbd "<f11> SPC c <f4>"))
    (define-pel-global-prefix pel:c-eldoc       (kbd "<f11> SPC c <f4> d"))
    (define-pel-global-prefix pel:c-guess       (kbd "<f11> SPC c <f4> g"))
    (define-pel-global-prefix pel:for-c-preproc (kbd "<f11> SPC c #"))
    (define-pel-global-prefix pel:c-skel        (kbd "<f11> SPC c <f12>"))
    (define-pel-global-prefix pel:c-search-replace (kbd "<f11> SPC c s"))

    (when pel-use-c-eldoc
      (pel-install-github-file "nflath/c-eldoc/master" "c-eldoc.el")
      (pel-autoload-file c-eldoc for: c-turn-on-eldoc-mode)
      (when (eq pel-use-c-eldoc 'use-from-start)
        (declare-function c-turn-on-eldoc-mode "c-eldoc")
        (add-hook 'c-mode-hook #'c-turn-on-eldoc-mode))
      (define-key pel:c-eldoc "c" 'pel-toggle-c-eldoc-mode))
    (define-key pel:c-eldoc "d" 'eldoc-mode)
    (define-key pel:c-eldoc "?" 'pel-eldoc-setup-info)

    ;; Add extra key bindings specific to the C mode
    (define-key pel:c-setup "#" 'c-toggle-cpp-indent-to-body)
    (when pel-use-plantuml
      (define-key pel:for-c "u" 'pel-render-commented-plantuml))

    (when pel-use-call-graph
      (define-key pel:for-c (kbd "M-g") 'call-graph))

    (when pel-use-bison
      (pel-ensure-package-elpa bison-mode from: melpa)
      ;; the bison-mode file associates: .y -> bison-mode
      ;;                                 .l -> flex-mode
      ;;                                 .jison -> jison-mode
      ;; add missing associations
      (pel-set-auto-mode bison-mode for: ".yacc")
      (pel-set-auto-mode flex-mode for:  ".lex")
      ;; and add speedbar support when activated
      (when pel-use-speedbar
        (pel-add-speedbar-extension '(".y"
                                      ".yacc"
                                      ".lex"
                                      ".l"
                                      ".jison"))))

    (declare-function pel--install-c-skel "pel-skels-c")
    (defvar pel-c-man-section)     ; prevent byte-compiler warning in Emacs 26

    ;; ---------------
    after-feature-load:
    (pel--map-cc-for pel:for-c
                     pel:c-setup
                     pel:c-guess
                     pel:for-c-preproc
                     pel:c-search-replace)
    ;; Activate extra C styles
    (when pel-use-linux-kernel-code-style-support
      (declare-function pel-linux-kernel-code-style-setup "pel-cc-linux-kernel")
      (pel-linux-kernel-code-style-setup)
      (define-key pel:for-c (kbd "M-k") 'pel-linux-kernel-code-style))

    ;; ---------------
    when-buffer-opens:
    (defvar c-mode-map)      ; declare dynamic: prevent byte-compiler warnings
    (define-key c-mode-map (kbd "M-;") 'pel-c-comment-dwim)

    ;; Configure the CC Mode style for C from PEL custom variables
    ;; 1) set the style: it identifies everything
    (pel--set-cc-style 'c-mode pel-c-bracket-style pel-c-newline-mode)
    ;; 2) apply modifications requested by PEL user options.
    ;;    set variables only available in a CC mode with PEL
    ;;     user-options unless the file-variable sets it.
    (unless (assoc 'c-basic-offset file-local-variables-alist)
      (pel-setq-local c-basic-offset pel-c-indent-width))
    (when (and (boundp 'c-ts-mode-indent-offset)
               (not (assoc 'c-ts-mode-indent-offset
                           file-local-variables-alist)))
      (setq-local c-ts-mode-indent-offset pel-c-indent-width))
    ;; 3) set fill-column to PEL specified C's default if specified
    (when pel-c-fill-column
      (setq-local fill-column pel-c-fill-column))
    ;; 4) Set default auto-newline mode as identified by PEL user option
    (c-toggle-auto-newline (pel-mode-toggle-arg pel-cc-auto-newline))
    ;; 5) Configure M-( to put parentheses after a function name.
    (set (make-local-variable 'parens-require-spaces) nil)
    ;; 6) activate mode specific sub-key prefixes in <f12> and <M-f12>
    (pel-local-set-f12-M-f12 'pel:for-c-preproc "#")
    ;; 7) Install language-specific skeletons
    (pel--install-c-skel pel:c-skel)
    ;; 8) extra setup
    (pel--setup-for-cc)
    (setq-local pel-indentation-width-control-variables
                '(pel-c-indent-width c-basic-offset))
    (setq-local pel-indentation-other-control-variables
                '(c-syntactic-indentation))
    ;; 9) Activate Language server of choice
    (when (and pel-use-emacs-ccls-for-c
               (fboundp 'lsp))
      (lsp))
    ;; 10) Activate man section for C
    (setq-local pel-c-man-section "3")))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** C++ Programming Language Support
;;   --------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC C``
;;
;; Notes:
;; C++ editing is always available in Emacs via the CC Mode and the
;; c++-mode that is part of Emacs.  All autoloading is already set by Emacs.
;; The only extra code needed is to add the specialized menu and then activate
;; it, along with the specialized CC Mode minor modes via the c++-mode-hook.
;;
;; For C++, no mode fixer is required: using the `c++-ts-mode' does not
;; prepend a new entry inside `auto-mode-alist' to always associate C++ files
;; with `c++-ts-mode'.
;;
(when pel-use-c++
  (pel-setup-major-mode c++ :same-for-ts
    features: (cc-mode c++-ts-mode)
    ;; ---------------
    at-init:
    (define-pel-global-prefix pel:for-c++         (kbd "<f11> SPC C"))
    (define-pel-global-prefix pel:c++-setup       (kbd "<f11> SPC C <f4>"))
    (define-pel-global-prefix pel:c++-guess       (kbd "<f11> SPC C <f4> g"))
    (define-pel-global-prefix pel:for-c++-preproc (kbd "<f11> SPC C #"))
    (define-pel-global-prefix pel:c++-skel        (kbd "<f11> SPC C <f12>"))
    (define-pel-global-prefix pel:c++-search-replace (kbd "<f11> SPC C s"))

    ;; PEL code deals with the language name extracted from the
    ;; LANG-ts-mode major mode name.  For C++, this is c++.
    ;; That means that PEL code will use (treesit-ready-p 'c++)
    ;; to detect if the Tree-Sitter is ready for C++.
    ;; However, Emacs uses 'cpp' for the Tree-Sitter language name for C++.
    ;; Normally they will all be the same, but in this case they differ.
    ;; To allow PEL code to work we must associate c++ to cpp
    ;; in the `treesit-load-name-override-list'
    (when (boundp 'treesit-load-name-override-list)
      (add-to-list 'treesit-load-name-override-list
                   '(c++ "libtree-sitter-cpp" "tree_sitter_cpp")))

    (when pel-use-speedbar
      ;; Add extensions not already covered by default Emacs code
      (pel-add-speedbar-for ".cc"
                            ".C"
                            ".CC"
                            ".hh"
                            ".HH"
                            ".ii"
                            ".inl"
                            ".icc"))
    ;; Add auto support for extensions not supported by default
    (pel-set-auto-mode c++-mode for:
                       ".inl"
                       ".icc")

    ;; Add extra key bindings specific to the C++ mode
    (when pel-use-plantuml
      (define-key pel:for-c++ "u" 'pel-render-commented-plantuml))
    (when pel-use-call-graph
      (define-key pel:for-c++ (kbd "M-g") 'call-graph))

    ;; Add C++ specific commands
    (defvar pel-c++-man-section)   ; prevent byte-compiler warning in Emacs 26
    (declare-function pel--install-c++-skel "pel-skels-cpp")

    ;; ---------------
    after-feature-load:
    (pel--map-cc-for pel:for-c++
                     pel:c++-setup
                     pel:c++-guess
                     pel:for-c++-preproc
                     pel:c++-search-replace)
    (define-key pel:c++-search-replace (kbd "v") 'pel-move-down-to-class-visibility)
    (define-key pel:c++-search-replace (kbd "V") 'pel-move-up-to-class-visibility)

    ;; ---------------
    when-buffer-opens:
    ;; "Set the environment for editing C++ files."
    ;; Configure the CC Mode style for C++ from PEL custom variables
    ;; 1) set the style: it identifies everything
    (pel--set-cc-style 'c++-mode pel-c++-bracket-style pel-c++-newline-mode)
    ;; 2)  apply modifications requested by PEL user options.
    ;;     set variables only available in a CC mode with PEL
    ;;     user-options unless the file-variable sets it.
    (unless (assoc 'c-basic-offset file-local-variables-alist)
      (pel-setq c-basic-offset pel-c++-indent-width))
    (when (and (boundp 'c-ts-mode-indent-offset)
               (not (assoc c-ts-mode-indent-offset
                           file-local-variables-alist)))
      ;; Note C++ Tree Sitter uses c-ts-mode-indent-offset not c++-ts....
      (setq-local c-ts-mode-indent-offset pel-c++-indent-width))
    ;; 3) set fill-column to PEL specified C++'s default if specified
    (when pel-c++-fill-column
      (setq fill-column pel-c++-fill-column))
    ;; 4) Set default auto-newline mode as identified by PEL user option
    (c-toggle-auto-newline (pel-mode-toggle-arg pel-cc-auto-newline))
    ;; 5) Configure M-( to put parentheses after a function name.
    (set (make-local-variable 'parens-require-spaces) nil)
    ;; 6) activate mode specific sub-key prefixes in <f12> and <M-f12>
    (pel-local-set-f12-M-f12 'pel:for-c++-preproc "#")
    ;; 7) Install language-specific skeletons
    (pel--install-c++-skel pel:c++-skel)
    ;; 8) extra setup
    (pel--setup-for-cc)
    (setq-local pel-indentation-width-control-variables
                '(pel-c++-indent-width c-basic-offset))
    (setq-local pel-indentation-other-control-variables
                '(c-syntactic-indentation))
    ;; 9) Activate Language server of choice
    (when (and pel-use-emacs-ccls-for-c++
               (fboundp 'lsp))
      (lsp))
    ;; 10) Activate man section for C++
    (setq-local pel-c++-man-section "3")))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** C3 Programming Language Support
;;   -------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-C`` :
(when pel-use-c3
  (pel-setup-major-mode c3 :ts-only
    ;; ---------------
    at-init:
    ;; 1 - Install required package for C3
    (pel-install-github-file "c3lang/c3-ts-mode/master" "c3-ts-mode.el")
    (pel-autoload-file c3-ts-mode for: c3-ts-mode)

    ;; 1.1 - Install tree-sitter language grammar for C3 if missing.
    (when (and (fboundp 'treesit-language-available-p)
               (fboundp 'treesit-install-language-grammar)
               (boundp  'treesit-language-source-alist))
      (unless (treesit-language-available-p 'c3)
        (add-to-list 'treesit-language-source-alist
                     '(c3 "https://github.com/c3lang/tree-sitter-c3"))
        (treesit-install-language-grammar 'c3
                                          (expand-file-name
                                           "tree-sitter"
                                           user-emacs-directory))))
    ;; 1.2 Identify the language for LSP server
    (pel-eval-after-load lsp-mode
      (when (boundp 'lsp-language-id-configuration)
        (add-to-list 'lsp-language-id-configuration '(c3-ts-mode . "c3"))))

    ;; 2- Associate files with C3 mode dispatcher
    ;; 3- Speedbar support for C3
    (eval-when-compile
      (defconst pel--c3-file-patterns
        '(".c3"            ; C3 source
          ".c3i"           ; C3 interface file
          ".c3t"           ; C3 template/test file
          )))
    (pel-set-auto-mode c3-ts-mode for: pel--c3-file-patterns)
    (when pel-use-speedbar
      (pel-add-speedbar-for pel--c3-file-patterns))

    ;; 4- Buffer keymap for C3
    (define-pel-global-prefix pel:for-c3   (kbd "<f11> SPC M-C"))
    (define-pel-global-prefix pel:c3-setup (kbd "<f11> SPC M-C <f4>"))
    ;; (define-pel-global-prefix pel:c3-guess (kbd "<f11> SPC M-C <f4> g"))
    (define-key pel:c3-setup (kbd "M-;")   'pel-select-c3-comment-style)
    (define-key pel:for-c3 "?"         'pel-c3-setup-info)
    (define-key pel:for-c3 (kbd "M-t") 'pel-set-tab-width)
    (define-key pel:for-c3 "c"         'pel-c3-compile)
    ;; (define-key pel:for-c3 (kbd "M-s") 'pel-c3-toggle-format-on-buffer-save)
    ;; 5- Install optional packages for C3

    ;; ---------------
    after-feature-load:
    (pel--map-cc-for pel:for-c3 pel:c3-setup)

    ;; ---------------
    when-buffer-opens:
    ;; Update the treesit font lock level to what is identified by PEL
    ;; options and update the rendering of the current buffer.
    ;; This way the setting does not affect other buffers that use other
    ;; tree-sitter based major modes.
    (when (and
           (boundp 'treesit-font-lock-level)
           (fboundp 'treesit-font-lock-recompute-features)
           (fboundp 'font-lock-update))
      (setq-local treesit-font-lock-level pel-c3-treesit-font-lock-level)
      (treesit-font-lock-recompute-features)
      (font-lock-update))
    ;; Set default C3 language control values - Drive from PEL options.
    (when (boundp 'c3-ts-mode-indent-offset)
      (setq c3-ts-mode-indent-offset pel-c3-indent-width))))

;; ---------------------------------------------------------------------------
;;** Common Lisp Programming Language Support
;;   ----------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC L`` :
(when pel-use-common-lisp
  (pel-setup-major-mode lisp :no-ts
    ;; ---------------
    at-init:

    ;; PEL supports the installation of both Slime and Sly, but only supports
    ;; using one of them in an Emacs session, as they both use the same hooks.
    (cond
     ;; Using Slime
     ;; [:todo 2026-02-13, by Pierre Rouleau: should this be done when loading
     ;;                           a lisp-mode file or right away as done
     ;;                           now?]
     ((memq pel-use-common-lisp '(with-slime with-slime+))
      (pel-ensure-package-elpa slime from: melpa))
     ;;
     ;; Using SLY
     ((eq pel-use-common-lisp 'with-sly)
      (pel-ensure-package-elpa sly from: melpa)))

    ;; `inferior-lisp-program' is defined in `inf-lisp'
    (pel-eval-after-load inf-lisp
      (when (and pel-inferior-lisp-program
                 (boundp 'inferior-lisp-program))
        (setq inferior-lisp-program pel-inferior-lisp-program)))


    ;; Add support for Speedbar listing Common Lisp files:
    (when pel-use-speedbar
      (pel-add-speedbar-extension ".c?li?sp")
      (dolist (ext-regexp pel-clisp-extra-files)
        (pel-add-speedbar-extension ext-regexp)))
    ;; Add extra Common Lisp file extensions if requested by user
    (dolist (ext-regexp pel-clisp-extra-files)
      (add-to-list 'auto-mode-alist (cons ext-regexp 'lisp-mode)))

    (define-pel-global-prefix pel:for-lisp (kbd "<f11> SPC L"))
    (define-pel-global-prefix pel:cl-analyze (kbd "<f11> SPC L a"))
    (define-pel-global-prefix pel:cl-highlight (kbd "<f11> SPC L h"))
    (define-pel-global-prefix pel:cl-docstring (kbd "<f11> SPC L '"))
    (define-pel-global-prefix pel:lisp-skel (kbd "<f11> SPC L <f12>"))
    ;; Future <f12> key right inside the REPL.
    ;; (define-pel-global-prefix pel:for-lisp-repl (kbd "<f11> SPC z L"))
    (pel--lisp-languages-map-for pel:for-lisp)
    (when pel-use-plantuml
      (define-key pel:for-lisp "u" 'pel-render-commented-plantuml))
    (define-key pel:for-lisp "z" 'pel-cl-repl)
    (define-key pel:for-lisp "?" 'pel-cl-hyperspec-lookup)
    (define-key pel:for-lisp (kbd "M-?") 'pel-cl-qr-pdf)
    (define-key pel:cl-analyze "l" 'pel-cl-lint)

    (defvar pel-lisp-imenu-generic-expression nil
      "Cache copy for the PEL computed imenu index rule for Common Lisp.")

    ;; Enable use of the Common Lisp Hyperspec by setting their location.
    ;; Customize `pel-clisp-hyperspec-root' if you want to use a local copy.
    (pel-setq common-lisp-hyperspec-root
              (pel-expand-url-file-name pel-clisp-hyperspec-root))

    (declare-function pel--install-clisp-skel "pel-skels-clisp")

    ;; ---------------
    when-buffer-opens:
    (pel-local-set-f12-M-f12 'pel:elisp-function "f")
    (pel--install-clisp-skel pel:lisp-skel)
    ;;
    ;; TODO: Add keys for Common Lisp Skeletons
    ;; (pel--install-clisp-skel pel:lisp-skel)
    ;;
    ;; Add key that can add symbols for imenu parsing
    (local-set-key (kbd "M-g <f4> .") 'pel-cl-add-symbol-to-imenu)
    ;;
    ;; Common Lisp Style
    ;; Adjust fill-column if specified by user-option
    (when pel-clisp-fill-column
      (setq fill-column pel-clisp-fill-column))
    ;; Ensure that pel-separator-line uses 3 semicolons.
    (setq-local pel-comment-prefix ";;;")
    ;;
    ;; Common Lisp indentation rules differ from Emacs Lisp indentation rules:
    ;; - for Common Lisp buffers, use common-lisp-indent-function as indenter,
    ;;   replacing the default indenter (which conforms to the Emacs Lisp
    ;;   indentation rules).
    ;; NOTE: this code is already done by slime-setup, so this is therefore
    ;; not required when Slime is used.
    (unless (memq pel-use-common-lisp '(with-slime with-slime+))
      (set (make-local-variable 'lisp-indent-function)
           'common-lisp-indent-function))
    ;; When Slime is used and extra slime contributions are identified
    ;; activate them.
    (when (eq pel-use-common-lisp 'with-slime+)
      (pel-eval-after-load slime
        (when (fboundp 'slime-setup)
          (slime-setup))))
    ;; imenu support: add ability to extract more Common Lisp definitions.
    ;; compute it once after a pel-init (instead of on each file opened).
    (when (boundp 'lisp-imenu-generic-expression)
      (when (and (boundp 'lisp-mode-symbol-regexp)
                 (not pel-lisp-imenu-generic-expression))
        (pel-add-imenu-sections-to pel-clisp-define-forms
                                   'lisp-imenu-generic-expression)
        (setq pel-lisp-imenu-generic-expression
              lisp-imenu-generic-expression))
      (setq-local imenu-generic-expression lisp-imenu-generic-expression))))

;; ---------------------------------------------------------------------------
;;** Clojure Programming Language Support
;;   ------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC C-j`` :
(when pel-use-clojure
  (pel-setup-major-mode clojure :no-ts
    at-init:
    ;; Installation
    (pel-ensure-package-elpa clojure-mode from: melpa)
    (pel-autoload-file clojure-mode for: clojure-mode)

    (define-pel-global-prefix pel:for-clojure (kbd "<f11> SPC C-j"))
    (pel--lisp-languages-map-for pel:for-clojure)

    (when pel-use-cider
      (pel-ensure-package-elpa cider from: melpa)
      (pel-autoload-file cider for:
                         cider-jack-in
                         cider-connect
                         cider-connect-cljs)
      (define-key pel:for-clojure "j" 'cider-jack-in)
      (define-key pel:for-clojure "c" 'cider-connect)
      (define-key pel:for-clojure "C" 'cider-connect-cljs))

    ;; Load the Clojure snippets when Yasnippet is available.
    (when (and pel-use-clojure-snippets
               pel-use-yasnippet)
      (pel-ensure-package-elpa clojure-snippets from: melpa)
      (with-eval-after-load 'yasnippet
        (unless (require 'clojure-snippets nil 'noerror)
          (display-warning
           'pel-use-clojure-snippets
           "Could not load clojure-snippets."
           :warning))))

    (when pel-use-clj-refactor
      (pel-ensure-package-elpa clj-refactor from: melpa))

    when-buffer-opens:
    (when pel-use-clj-refactor
      ;; Activate clj-refactor and optionally Yasnippet
      (if (and (fboundp 'clj-refactor-mode)
               (fboundp 'cljr-add-keybindings-with-prefix))
          (progn
            (clj-refactor-mode 1)
            (when (and pel-use-yasnippet
                       (fboundp 'yas-minor-mode))
              ;; for adding require/use/import statements
              (yas-minor-mode 1))
            ;; This choice of keybinding leaves cider-macroexpand-1 unbound
            (cljr-add-keybindings-with-prefix "C-c C-m"))
        (display-warning 'pel-clojure
                         "clj-refactor not properly loaded"
                         :error)))))

;; ---------------------------------------------------------------------------
;;** D Programming Language Support
;;   ------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC D`` :
(when pel-use-d
  (pel-setup-major-mode d :no-ts
    ;; ---------------
    at-init:
    (pel-ensure-package-elpa d-mode from: melpa)
    ;; There are 2 supported code completion packages for D:
    (when pel-use-d-ac-dcd
      (pel-ensure-package-elpa ac-dcd from: melpa)
      (pel-autoload-file ac-dcd for: ac-dcd-setup))
    (when pel-use-d-company-dcd
      (pel-ensure-package-elpa company-dcd from: melpa)
      (pel-autoload-file company-dcd for: company-dcd-mode))

    ;; When opening a D source code file, load the d-mode feature.
    (eval-when-compile
      (defconst pel--d-file-patterns
        '(".d"             ; D source
          ".di"            ; D interface
          )))
    (pel-set-auto-mode d-mode for: pel--d-file-patterns)
    ;; Overcome omission bug in d-mode: add support for Speedbar
    (when pel-use-speedbar
      (pel-add-speedbar-for pel--d-file-patterns))

    (define-pel-global-prefix pel:for-d     (kbd "<f11> SPC D"))
    (define-pel-global-prefix pel:d-skel    (kbd "<f11> SPC D <f12>"))
    (define-pel-global-prefix pel:d-setup   (kbd "<f11> SPC D <f4>"))
    (define-pel-global-prefix pel:d-guess   (kbd "<f11> SPC D <f4> g"))

    ;; Configure commands available on the D key-map.
    (when pel-use-plantuml
      (define-key pel:for-d "u" 'pel-render-commented-plantuml))

    ;; ---------------
    after-feature-load:
    (pel--map-cc-for pel:for-d pel:d-setup pel:d-guess)
    ;; There are 2 supported code completion packages for D:
    (when pel-use-d-ac-dcd
      (if (and (require 'auto-complete nil 'noerror)
               (boundp 'ac-modes))
          (add-to-list 'ac-modes 'd-mode)
        (display-warning 'pel-use-d-ac-dcd
                         "Failed loading auto-complete: \
d-mode not added to ac-modes!"
                         :error))
      (declare-function ac-dcd-setup "ac-dcd")
      (add-hook 'd-mode-hook #'ac-dcd-setup))
    (when pel-use-d-company-dcd
      (declare-function company-dcd-mode "company-dcd")
      (add-hook 'd-mode-hook #'company-dcd-mode))

    ;; ---------------
    when-buffer-opens:
    ;; "Set the environment for editing D files."
    ;; activate skeletons
    (pel--install-generic-skel pel:d-skel 'pel-pkg-for-d "d")
    ;; Configure the CC Mode style for C++ from PEL custom variables
    ;; 1) set the style: it identifies everything
    (pel--set-cc-style 'd-mode pel-d-bracket-style pel-d-newline-mode)
    ;; 2)  apply modifications requested by PEL user options.
    ;;     set variables only available in a CC mode with PEL
    ;;     user-options unless the file-variable sets it.
    (unless (assoc 'c-basic-offset file-local-variables-alist)
      (pel-setq-local c-basic-offset pel-d-indent-width))
    ;; 3) set fill-column to PEL specified D's default if specified
    (when pel-d-fill-column
      (setq-local fill-column pel-d-fill-column))
    ;; 4) Set default auto-newline mode as identified by PEL user option
    (c-toggle-auto-newline (pel-mode-toggle-arg pel-cc-auto-newline))
    ;; Configure M-( to put parentheses after a function name.
    (set (make-local-variable 'parens-require-spaces) nil)
    ;; 5) Set tab-width for the buffer as specified by the PEL user option
    ;; for the major mode.
    (setq-local tab-width pel-d-tab-width)
    (setq-local pel-indentation-width-control-variables
                '(pel-d-indent-width c-basic-offset))
    (setq-local pel-indentation-other-control-variables
                '(c-syntactic-indentation))
    ;; 7) Install language-specific skeletons
    ;; TODO
    ))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Dart Programming Language Support
;;   ---------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC d`` :
(when pel-use-dart
  (pel-setup-major-mode dart :same-for-ts
    at-init:
    ;; 1- Install required packages for Dart
    ;;    - Always install dart-mode when Dart is used.
    (pel-ensure-package-elpa dart-mode from: melpa)
    ;;    - Install dart-ts-mode when Dart and Tree-Sitter are supported
    (when pel-use-tree-sitter
      (pel-install-github-file "50ways2sayhard/dart-ts-mode/master"
                               "dart-ts-mode.el")
      (pel-autoload-file dart-ts-mode for:
                         dart-ts-mode))

    ;; 2- Associate files with Dart mode dispatcher
    (pel-set-auto-mode pel-dart-mode for: ".dart")

    ;; 3- Speedbar support for Dart
    (when pel-use-speedbar
      (pel-add-speedbar-extension '(".dart")))

    ;; 4- Buffer keymap for Dart
    (define-pel-global-prefix pel:for-dart  (kbd "<f11> SPC d"))
    (define-key pel:for-dart "?" 'pel-dart-setup-info)

    when-buffer-opens:
    ;; Dart tab/indent logic has its own quirks:
    (if (and (bound-and-true-p dart-ts-mode)
             (boundp 'dart-ts-mode-indent-offset))
        ;; dart-ts-mode has a variable for tab with and one for indent width
        (progn
          (pel-setq-local-unless-filevar tab-width
                                         pel-dart-tab-width)
          (pel-setq-local-unless-filevar dart-ts-mode-indent-offset
                                         pel-dart-indent-width))
      ;; dart-mode has no indent width control variable; it uses tab-width
      (pel-setq-local-unless-filevar tab-width pel-dart-indent-width))
    ;; for both modes
    (pel-setq-local-unless-filevar indent-tabs-mode pel-dart-use-tabs)))

;; ---------------------------------------------------------------------------
;;** Factor Programming Language Support
;;   -----------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-f`` :
(when pel-use-factor
  (pel-setup-major-mode factor :no-ts
    ;; ----------------
    at-init:
    (pel-ensure-package-elpa fuel from: melpa)
    (pel-autoload-file factor-mode for: factor-mode)

    ;; associate .factor file with factor-mode
    (pel-set-auto-mode factor-mode for: ".factor")
    (when pel-use-speedbar (pel-add-speedbar-extension ".factor"))

    ;; the <f12> key provides access to help and customization
    (define-pel-global-prefix pel:for-factor (kbd "<f11> SPC M-f"))
    (define-key pel:for-factor  "z"  'run-factor)))

;; ---------------------------------------------------------------------------
;;** Eiffel Programming Language Support
;;   -----------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC C-e`` :
(when pel-use-eiffel
  (define-pel-global-prefix pel:for-eiffel   (kbd "<f11> SPC C-e"))
  (pel-install-github-file "pierre-rouleau/eiffel-mode/master"
                           "eiffel-mode.el")
  (pel-autoload "eiffel-mode" for: eiffel-mode)
  (pel-set-auto-mode eiffel-mode for: ".e" )
  (when pel-use-speedbar
    (pel-add-speedbar-extension ".e"))

  ;; (pel-config-major-mode eiffel pel:for-eiffel :no-ts
  ;; [:todo 2025-05-18, by Pierre Rouleau: The eiffel-mode does not fully
  ;;   comply with all the mechanics of a major mode yet and therefore the
  ;;   above macro cannot be used. Use the following expanded code instead
  ;;   until the eiffel-mode is fixed and/or the macro is adjusted to handle
  ;;   that situation. ]
  (pel-eval-after-load eiffel-mode
    (progn
      (defun pel--setup-for-eiffel nil
        "Set the environment for eiffel buffers."
        (unless (assoc 'tab-width file-local-variables-alist)
          (setq-local tab-width pel-eiffel-tab-width))
        (unless (assoc 'indent-tabs-mode file-local-variables-alist)
          (setq-local indent-tabs-mode pel-eiffel-use-tabs))
        (pel-local-set-f12-M-f12 'pel:for-eiffel)
        (pel-turn-on-local-minor-modes-in
         'pel-eiffel-activates-minor-modes)
        ;; Activate syntax checkers if necessary
        (pel--auto-activate-fly))
      (declare-function pel--setup-for-eiffel "pel_keys")

      (pel-check-minor-modes-in pel-eiffel-activates-minor-modes)
      (pel--mode-hook-maybe-call

       ;; (function pel--setup-for-eiffel-with-local-vars) 'eiffel-mode
       (function pel--setup-for-eiffel) 'eiffel-mode
       'eiffel-mode-hook))))

;; ---------------------------------------------------------------------------
;;** Elixir Programming Language Support - BEAM Language Family
;;   ----------------------------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC x`` :
(when pel-use-elixir
  (pel-setup-major-mode elixir :same-for-ts
    at-init:
    ;; 1- Install required packages for Elixir
    ;;    - Always install elixir-mode when Elixir is used.
    ;;    - elixir-ts-mode is built-in Emacs.
    (pel-ensure-package-elpa elixir-mode from: melpa)
    (pel-autoload-file elixir-mode for: elixir-mode)

    ;; 2- Associate files with Elixir mode dispatcher
    ;; 3- Speedbar support for Elixir (not done by elixir-mode.el)
    (eval-when-compile
      (defconst pel--elixir-file-patterns
        '(".ex"
          ".exs"
          ".elixir"
          "mix.lock")))
    (pel-set-auto-mode pel-elixir-mode for: pel--elixir-file-patterns)
    (when pel-use-speedbar
      (pel-add-speedbar-for pel--elixir-file-patterns))

    ;; 4- Buffer keymap for Elixir
    (define-pel-global-prefix pel:for-elixir (kbd "<f11> SPC x"))
    (define-key pel:for-elixir "?" 'pel-elixir-setup-info)
    (define-key pel:for-elixir (kbd "M-p") #'superword-mode)

    ;; 5- Install optional packages for Elixir
    (when pel-use-plantuml
      (define-key pel:for-elixir "u" 'pel-render-commented-plantuml))
    (when pel-use-alchemist
      (pel-ensure-package-elpa alchemist from: melpa)
      (pel-autoload-file alchemist for:
                         alchemist-iex-mode
                         alchemist-iex-run)
      (define-key pel:for-elixir "z"         #'alchemist-iex-run))
    (when pel-use-elixir-exunit
      (pel-ensure-package-elpa exunit from: melpa)
      (pel-autoload-file exunit for:
                         exunit-mode
                         exunit-rerun
                         exunit-verify-all
                         exunit-verify-all-in-umbrella
                         exunit-verify-single
                         exunit-verify
                         exunit-toggle-file-and-test
                         exunit-toggle-file-and-test-other-window))

    (when pel-use-elixir-lsp
      (pel-ensure-package-elpa lsp-mode from: melpa)

      (defun pel--elixir-start-lsp ()
        "Load the Elixir LSP client and start LSP in the current buffer."
        (require 'lsp-mode)
        (require 'lsp-elixir)
        (declare-function lsp "lsp-mode" (&optional arg))
        (lsp))
      (declare-function pel--elixir-start-lsp "pel_keys" ())

      (add-hook 'elixir-mode-hook    #'pel--elixir-start-lsp)
      (add-hook 'elixir-ts-mode-hook #'pel--elixir-start-lsp))

    when-buffer-opens:
    ;; 6- Activate Elixir setup.
    ;;    Schedule more configuration upon Elixir feature loading
    (when (boundp 'elixir-basic-offset)
      (setq-local elixir-basic-offset pel-elixir-indent-width))
    (when (boundp 'elixir-match-label-offset)
      (setq-local elixir-match-label-offset pel-elixir-indent-width))
    (when (boundp 'elixir-ts-indent-offset)
      (setq-local elixir-ts-indent-offset pel-elixir-indent-width))))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Emacs Lisp Programming Language Support
;;   ---------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC l`` :

;;*** Use parinfer
;;    ------------
(when pel-use-parinfer
  (cond
   ;; use-pel-elpa-attic-copy used to support a local copy.
   ;; Now it means using the emacsattic version.
   ((memq pel-use-parinfer '(t use-pel-elpa-attic-copy))
    (pel-install-github-files "emacsattic/parinfer/master"
                              '("parinfer.el"
                                "parinferlib.el"
                                "parinfer-ext.el"))
    (pel-autoload-file parinfer for:
                       parinfer-mode
                       parinfer-toggle-mode
                       parinfer-auto-fix
                       parinfer-diff))
   ;; recommended: the rust implementation
   ((eq pel-use-parinfer 'use-parinfer-rust-mode)
    (pel-ensure-package-elpa parinfer-rust-mode from: melpa))))

;;*** Emacs Lisp - Use rainbow-delimiters
;;    -----------------------------------
(when pel-use-rainbow-delimiters
  (pel-ensure-package-elpa rainbow-delimiters from: melpa)
  (pel-autoload-file rainbow-delimiters for:
                     rainbow-delimiters-mode))

;; rainbow-delimiters-max-face-count identifies max depth where colours
;; are cycled.  Its default value is 9.  That should be more than enough.
;; The color of the parentheses are identified by the user option variables
;; rainbow-delimiters-depth-X-face  (where 'X' is a digit between 1 and
;; 9 included.) Customize these user option variables.

;;*** Emacs Lisp - Other Emacs Lisp support
;;    -------------------------------------
(define-pel-global-prefix pel:for-elisp       (kbd "<f11> SPC l"))
(define-pel-global-prefix pel:elisp-help      (kbd "<f11> SPC l ?"))
(define-pel-global-prefix pel:elisp-highlight (kbd "<f11> SPC l h"))
(define-pel-global-prefix pel:elisp-docstring (kbd "<f11> SPC l '"))
(define-pel-global-prefix pel:elisp-setup     (kbd "<f11> SPC l <f4>"))
(define-pel-global-prefix pel:elisp-loadpath  (kbd "<f11> SPC l <f4> l"))
(define-pel-global-prefix pel:elisp-eldoc     (kbd "<f11> SPC l <f4> d"))
(define-pel-global-prefix pel:elisp-skel      (kbd "<f11> SPC l <f12>"))
(define-pel-global-prefix pel:ert             (kbd "<f11> SPC l C-t"))
(define-pel-global-prefix pel:testcover       (kbd "<f11> SPC l C-t C-c"))

(define-key pel:elisp-help "?"  'pel-mode-setup-info)
(define-key pel:for-elisp "z"  'ielm)
(define-key pel:elisp-loadpath "d"  'pel-add-dir-to-loadpath)
(pel--lisp-languages-map-for pel:for-elisp)
(define-key pel:for-elisp  (kbd "M-l")  'pel-toggle-lisp-modes)
;;
(define-key pel:for-elisp   "."  'pel-find-thing-at-point)
(define-key pel:ert   (kbd "C-r")  'ert)
(define-key pel:ert   (kbd "C-t")  'pel-run-ert)
(define-key pel:testcover  (kbd "C-s")  'testcover-start)
(define-key pel:testcover  (kbd "C-e")  'testcover-end)
(define-key pel:testcover  (kbd "C-a")  'testcover-mark-all)
(define-key pel:testcover  "."          'testcover-this-defun)
(define-key pel:testcover  (kbd "C-u")  'testcover-unmark-all)
(define-key pel:testcover  (kbd "C-n")  'testcover-next-mark)
(when pel-use-test-cover-mark
  (define-key pel:testcover  (kbd "C-l")  'testcover-mark-line-mode)
  (define-key pel:testcover  (kbd "C-m")  'testcover-mark-line-mark-all))

(when pel-use-plantuml
  (define-key pel:for-elisp   "u"  'pel-render-commented-plantuml))
(when (eq pel-use-parinfer t)
  (define-key pel:for-elisp "i" 'parinfer-auto-fix))

(define-key pel:elisp-eldoc "d" 'eldoc-mode)
(define-key pel:elisp-eldoc "?" 'pel-eldoc-setup-info)
(when pel-use-eldoc-box
  (define-key pel:elisp-eldoc "b" 'eldoc-box-hover-mode)
  (define-key pel:elisp-eldoc "B" 'eldoc-box-hover-at-point-mode))

(define-pel-global-prefix pel:elisp-analyze (kbd "<f11> SPC l a"))
(define-key pel:elisp-analyze ")" #'check-parens)
(when(eq pel-use-parinfer t)
  (define-key pel:elisp-analyze "D"  'parinfer-diff))
(define-key pel:elisp-analyze   "b"  'pel-lint-elisp-file)
(define-key pel:elisp-analyze   "d" #'checkdoc)
(define-key pel:elisp-analyze   "f" #'elint-file)
(define-key pel:elisp-analyze   "s"  'pel-elcode-print-properties-of-sexp-at-point)
(define-key pel:elisp-analyze   "S"  'pel-elcode-print-properties-of-next-defun-with-some)
(when pel-use-package-lint
  (define-pel-global-prefix pel:lint-package (kbd "<f11> SPC l a p"))
  (define-key pel:lint-package  "p"  'package-lint-current-buffer)
  (define-key pel:lint-package  "h"  'package-lint-describe-symbol-history)
  (when pel-use-flycheck-package
    (define-key pel:lint-package  "!" 'flycheck-package-setup)))

(define-pel-global-prefix pel:elisp-compile (kbd "<f11> SPC l c"))
(define-key pel:for-elisp (kbd "M-c") 'pel-byte-compile-file-and-load)
(define-key pel:elisp-compile "b"  'pel-byte-compile-file-and-load)
(define-key pel:elisp-compile "d" #'byte-recompile-directory)
(define-key pel:elisp-compile "f" #'byte-compile-file)
(define-key pel:elisp-compile "a" #'disassemble)

(define-pel-global-prefix pel:elisp-debug (kbd "<f11> SPC l d"))
(define-key pel:elisp-debug "f" #'debug-on-entry)
(define-key pel:elisp-debug "F" #'cancel-debug-on-entry)
(define-key pel:elisp-debug "v" #'debug-on-variable-change)
(define-key pel:elisp-debug "V" #'cancel-debug-on-variable-change)
(define-key pel:elisp-debug "!" #'toggle-debug-on-error)
(define-key pel:elisp-debug ")" #'toggle-debug-on-quit)
(define-key pel:elisp-debug "e"  'edebug-defun)

(define-pel-global-prefix pel:elisp-eval (kbd "<f11> SPC l e"))
(define-key pel:elisp-eval "e" 'pel-eval-last-sexp-and-copy)
(define-key pel:elisp-eval "b" #'eval-buffer)
(define-key pel:elisp-eval "r" #'eval-region)

(define-pel-global-prefix pel:elisp-function (kbd "<f11> SPC l f"))
(define-key pel:elisp-function "n" 'pel-elisp-beginning-of-next-defun)
(define-key pel:elisp-function "p" 'pel-elisp-beginning-of-previous-defun)

(define-pel-global-prefix pel:elisp-lib (kbd "<f11> SPC l l"))
(define-key pel:elisp-lib "f" #'load-file)
(define-key pel:elisp-lib "v"  'pel-load-visited-file)
(define-key pel:elisp-lib "l" #'find-library)  ; Open the elisp library file
(define-key pel:elisp-lib "L" #'load-library)  ; Load an elisp library file.
(define-key pel:elisp-lib "c" #'locate-library)
(define-key pel:elisp-lib "p" #'list-packages)

(define-pel-global-prefix pel:eval-step       (kbd "<f11> SPC l x"))
(define-key pel:eval-step "?" 'pel-eval-info)
(define-key pel:eval-step "b" 'pel-eval-set-target-buffer)
(define-key pel:eval-step "s" 'pel-eval-stop)
(define-key pel:eval-step "x" 'pel-eval-to-target)

(when pel-use-macrostep
  (pel-ensure-package-elpa macrostep from: melpa)
  (pel-autoload-file macrostep for: macrostep-expand)
  (define-key pel:for-elisp  (kbd "M-m") #'macrostep-expand))

(when pel-use-highlight-defined
  (pel-ensure-package-elpa highlight-defined from: melpa)
  (pel-autoload-file highlight-defined for: highlight-defined-mode)
  (define-key pel:elisp-highlight "d" 'highlight-defined-mode))

(when pel-use-eros
  (pel-ensure-package-elpa eros from: melpa)
  (pel-autoload-file eros for: eros-mode)
  (define-key pel:for-elisp "E" 'eros-mode))

(when pel-use-suggest
  (pel-ensure-package-elpa suggest from: melpa)
  (pel-autoload-file suggest for: suggest)
  (define-key pel:for-elisp "S" 'suggest))

(when pel-use-noflet
  (pel-install-github-file "pierre-rouleau/emacs-noflet/master" "noflet.el"))
(when pel-use-el-mock
  (pel-ensure-package-elpa el-mock from: melpa))
(when pel-use-el-spy
  (pel-ensure-package-elpa el-spy from: melpa))
(when pel-use-mocker
  (pel-ensure-package-elpa mocker from: melpa))
(when pel-use-coverage
  (pel-ensure-package-elpa coverage from: melpa))
(when pel-use-ert-expectations
  (pel-install-github-file "emacsorphanage/ert-expectations/master" "ert-expectations.el"))
(when pel-use-coverlay
  (pel-ensure-package-elpa coverlay from: melpa))
(when pel-use-test-cover-mark
  (pel-install-file
   "https://codeberg.org/akib/emacs-testcover-mark-line/raw/branch/master/testcover-mark-line.el"
   "testcover-mark-line.el")
  (pel-autoload-file testcover-mark-line from:
                     testcover-mark-line-mode
                     testcover-mark-line-mark-all))
(when pel-use-buttercup
  (pel-ensure-package-elpa buttercup from: melpa))
(when pel-use-ert-runner
  (pel-ensure-package-elpa ert-runner from: melpa))

;; activate the <f12> key binding for elisp-mode and other features.
(pel-check-minor-modes-in pel-emacs-lisp-activates-minor-modes)
(declare-function pel--install-elisp-skel "pel-skels-elisp")

(pel--mode-hook-maybe-call
 (lambda ()
   ;; Make M-<f12> same as <f12> for convenience.
   (pel-local-set-f12-M-f12 'pel:for-elisp)
   (pel-local-set-f12-M-f12 'pel:elisp-analyze  "a")
   (pel-local-set-f12-M-f12 'pel:elisp-compile  "c")
   (pel-local-set-f12-M-f12 'pel:elisp-debug    "d")
   (pel-local-set-f12-M-f12 'pel:elisp-eval     "e")
   (pel-local-set-f12-M-f12 'pel:elisp-function "f")
   (pel-local-set-f12-M-f12 'pel:elisp-lib      "l")
   ;; activate skeletons
   (pel--install-elisp-skel pel:elisp-skel)
   ;; activate PEL customized minor modes
   (pel-turn-on-local-minor-modes-in 'pel-emacs-lisp-activates-minor-modes)
   ;; Activate syntax checkers if necessary
   (pel--auto-activate-fly)
   ;; Activate open-at-point for elisp files
   (if (require 'pel-file nil 'noerror)
       (when (boundp 'pel-filename-at-point-finders)
         (setq-local pel-filename-at-point-finders '(pel-elisp-find-file)))
     (display-warning
      'pel-file
      "pel-file.el not found; file-at-point openers not activated.")))
 'emacs-lisp-mode 'emacs-lisp-mode-hook :append)

(when pel-use-helpful
  (pel-ensure-package-elpa helpful from: melpa)
  (define-pel-global-prefix pel:helpful (kbd "<f1> <f2>"))
  (define-key pel:helpful "a" 'helpful-callable)
  (define-key pel:helpful "f" 'helpful-function)
  (define-key pel:helpful "m" 'helpful-macro)
  (define-key pel:helpful "c" 'helpful-command)
  (define-key pel:helpful "k" 'helpful-key)
  (define-key pel:helpful "v" 'helpful-variable)
  (define-key pel:helpful "." 'helpful-at-point)
  (define-key pel:helpful "o" 'helpful-symbol)
  (when (and pel-use-helpful-with-counsel
             pel-use-counsel)
    (pel-setq counsel-describe-function-function 'helpful-callable)
    (pel-setq counsel-describe-variable-function 'helpful-variable)))

(when (or pel-use-elisp-refs            ; it will be set if pel-use-helpful
          pel-use-helpful)              ; is set, but it's done below
  (define-pel-global-prefix pel:elisp-refs (kbd "<f11> SPC l r"))
  (define-key pel:elisp-refs "f" 'elisp-refs-function)
  (define-key pel:elisp-refs "m" 'elisp-refs-macro)
  (define-key pel:elisp-refs "v" 'elisp-refs-variable)
  (define-key pel:elisp-refs "s" 'elisp-refs-special)
  (define-key pel:elisp-refs "o" 'elisp-refs-symbol))

(when pel-use-elisp-depend
  (pel-ensure-package-elpa elisp-depend from: melpa)
  (define-pel-global-prefix pel:elisp-depend (kbd "<f11> SPC l a M-d"))
  (define-key pel:elisp-depend "d" 'elisp-depend-print-dependencies)
  (define-key pel:elisp-depend "r" 'elisp-depend-insert-require)
  (define-key pel:elisp-depend "c" 'elisp-depend-insert-comment))

(when (and pel-use-elisp-depmap
           pel-emacs-is-graphic-p)
  (pel-ensure-package-elpa elisp-depmap from: melpa)
  (define-pel-global-prefix pel:elisp-depmap (kbd "<f11> SPC l a M-D"))
  (define-key pel:elisp-depmap "d" 'elisp-depmap-graphviz-digraph)
  (define-key pel:elisp-depmap "g" 'elisp-depmap-graphviz)
  (define-key pel:elisp-depmap "s" 'elisp-depmap-makesummarytable))

;; ---------------------------------------------------------------------------
;;** Erlang Programming Language Support - BEAM Language Family
;;   ----------------------------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC e`` :
(when pel-use-erlang
  ;; 1- Install required packages for Erlang
  ;;    - Always install erlang-mode from erlang.el when Erlang is used.
  (pel-ensure-package-elpa erlang from: melpa)
  ;; (pel-autoload-file erlang for: erlang-mode)
  ;;    - Install erlang-ts-mode when Erlang and Tree-Sitter are supported
  (when pel-use-tree-sitter
    (pel-ensure-package-elpa erlang-ts from: melpa))

  ;; 1.1- Install optional packages for Erlang
  (when pel-use-erlstack-mode
    (pel-ensure-package-elpa erlstack-mode from: melpa))
  (when pel-use-ivy-erlang-complete
    (pel-ensure-package-elpa ivy-erlang-complete from: melpa)
    (when pel-use-company-erlang
      (pel-ensure-package-elpa company-erlang from: melpa)))
  (when pel-use-edts
    (pel-ensure-package-elpa edts from: melpa)
    (pel-autoload-file edts for: edts-mode))
  (when pel-use-erlang-ls
    ;; install lsp-mode clients
    (pel-ensure-package-elpa lsp-mode from: melpa)
    (pel-ensure-package-elpa lsp-ui from: melpa))

  ;; 1.2 Identify the language for LSP server
  (pel-eval-after-load lsp-mode
    (when (boundp 'lsp-language-id-configuration)
      (add-to-list 'lsp-language-id-configuration
                   '(erlang-ts-mode . "erlang"))
      (add-to-list 'lsp-language-id-configuration
                   '(erlang-mode . "erlang"))))

  ;; 2- Associate files with Erlang mode dispatcher
  ;; Invocation control
  ;; - Identify Erlang files:
  ;;   - Emakefile:      Configuration file used by Erlang’s built-in build
  ;;                     system, make (specifically the make:all/0 or
  ;;                     make:files/1 functions), to compile Erlang source
  ;;                     files into beam code.  It serves a similar purpose to
  ;;                     a traditional Makefile but uses native Erlang terms to
  ;;                     specify compilation instructions.
  ;;   - rebar.config:   Central configuration file for Rebar3, which is the
  ;;                     standard, modern build tool and package manager for
  ;;                     the Erlang ecosystem
  ;;   - relx.config:    Configuration file used by Relx, a release assembly
  ;;                     tool for Erlang.
  ;;   - sys.config:     The main, production-ready system configuration file
  ;;                     for an Erlang application release.  Can only hold
  ;;                     static constants.
  ;;   - sys.config.src: The development/template system configuration file,
  ;;                     used to avoid hard-coding secrets.  It allows the use
  ;;                     of environment variable placeholders
  ;;                     (e.g., {db_password, "${DB_PASS}"}).
  ;; - Identify file extensions:
  ;;   - .erl            Erlang source
  ;;   - .hrl            Erlang header
  ;;   - .eix            Erlang documentation control
  ;;   - .escript        Erlang non-compiled scripts (but extension
  ;;                     is not necessary)
  ;;   - .erlang         Optional, user-specific initialization and
  ;;                     configuration script that the Erlang runtime system
  ;;                     automatically reads and executes whenever the Erlang
  ;;                     shell launches.
  ;;   - .config.src     Secondary configuration templates like the
  ;;                     sys.config.src file.
  ;;   - .config.script  Like sys.config but bypass its limitations: When the
  ;;                     build tool (like Rebar3) compiles or packages your
  ;;                     release, it executes this script using the
  ;;                     file:script/1 evaluation function. Whatever final
  ;;                     list of tuples the script returns becomes the actual
  ;;                     configuration used by the running system.
  ;;   - .app            Application Resource Specification file in Erlang
  ;;   - .app.src        Source blueprint for an Erlang application resource
  ;;                     file.
  (eval-when-compile
      (defconst pel--erlang-file-patterns
        '(;; files:
          "Emakefile"
          "rebar.config"
          ;; "rebar.config.script"
          "relx.config"
          "sys.config"
          ;; "sys.config.src"
          "/.erlang"
          ;; extensions:
          ".hrl"
          ".erl"
          ".eix"
          ".escript"
          ".config.src"
          ".config.script"
          ".app"
          ".app.src")))
  (pel-set-auto-mode pel-erlang-mode for: pel--erlang-file-patterns)

  ;; 3- Speedbar support for Erlang (not done by erlang.el)
  (when pel-use-speedbar
    (pel-add-speedbar-for pel--erlang-file-patterns))

  ;; 4- Buffer keymap for Erlang
  ;;    Bind keys that can be used *before* the erlang.el file is loaded
  ;;    and that essentially start the use of Erlang withing Emacs.
  ;;    The remaining keys will be mapped after erlang.el is loaded.
  ;;    Some of those are only providing the PEL F1, F2 and F3 keys.
  (define-pel-global-prefix pel:for-erlang        (kbd "<f11> SPC e"))
  (define-pel-global-prefix pel:erlang-info       (kbd "<f11> SPC e ?"))
  (define-pel-global-prefix pel:erlang-skel       (kbd "<f11> SPC e <f12>"))
  (define-pel-global-prefix pel:erlang-lsp        (kbd "<f11> SPC e L"))
  (define-pel-global-prefix pel:erlang-lsp-window (kbd "<f11> SPC e w"))
  (define-key pel:for-erlang  "z"   'erlang-shell)
  (define-key pel:erlang-info "?"   'pel-erlang-setup-info)
  (define-key pel:erlang-info "v"   'pel-show-erlang-version)

  ;; 5- Install optional packages for Erlang

  ;; 6- Activate Erlang setup.
  ;;    Schedule more configuration upon Erlang feature loading
  ;;

  ;; Augment the skeletons defined inside erlang.el.
  ;; Do this once - right after erlang.el file is loaded and
  ;; before the erlang-mode executes.
  ;; [:todo 2025-10-16, by Pierre Rouleau: Should this not be done in the hook
  ;;                                       below, in the pel-eval-after-load erlang?]
  (declare-function pel--erlang-mode-setup "pel-skels-erlang")
  (advice-add 'erlang-mode :before #'pel--erlang-mode-setup)

  (when (and pel-use-erlang-syntax-check
             (eq pel-use-erlang-syntax-check 'with-flymake))
    ;; When using flymake with Erlang:
    ;; - Remove hook unless user wants to automatically activate
    ;;   flymake on Erlang buffers.
    ;;   - The erlang-flymake.el code hooks flymake-mode to erlang-mode
    ;;     forcing flymake-mode on all Erlang files. Leave it if erlang-mode
    ;;     was identified as a mode to automatically activate syntax checking,
    ;;     otherwise remove the hook.
    (unless (memq 'erlang-mode pel-modes-activating-syntax-check)
      (remove-hook 'erlang-mode-hook #'flymake-mode)))

  ;; BEFORE loading erlang.el
  ;; Set up a wrapper function for erlang.el `erlang-man-dir', allowing it
  ;; to use the Erlang Man directory identified by the
  ;; `pel-erlang-man-parent-rootdir' user-option.  This way it's possible
  ;; to force a different location for the Erlang Man files.
  (declare-function pel-erlang-setup-erlang-man-dir-root "pel-erlang")
  (pel-erlang-setup-erlang-man-dir-root)

  (pel-eval-after-load (erlang erlang-ts)
    ;; Set erlang-root-dir from the method identified by the
    ;; `pel-erlang-version-detection-method' user-option
    (declare-function pel-erlang-root-path "pel-erlang")
    (if (boundp 'erlang-root-dir)
        (setq erlang-root-dir (pel-erlang-root-path))
      (display-warning 'pel-use-erlang "erlang-root-dir is unbound" :error))
    ;; Optionally add a Erlang Bin directory to the exec-path
    (declare-function pel-erlang-set-dirpath "pel-erlang")
    (declare-function pel-erlang-exec-path "pel-erlang")
    (pel-erlang-set-dirpath (function pel-erlang-exec-path)
                            (lambda (dirpath) (add-to-list 'exec-path
                                                           dirpath)))

    ;; Prevent erlang shell to echo back commands on request.
    (when pel-erlang-shell-prevent-echo
      (declare-function pel-erlang-shell-mode-init "pel-erlang" ())
      (add-hook 'erlang-shell-mode-hook #'pel-erlang-shell-mode-init))

    ;;
    (pel-soft-require-or-warn erlang-start)
    (defvar erlang-mode-map) ; declare dynamic: prevent byte-compiler warnings

    (pel-config-major-mode erlang pel:for-erlang :same-for-ts
      ;; Activate Erlang setup.
      (when (boundp 'erlang-indent-level)
        (setq-local erlang-indent-level pel-erlang-indent-width ))
      ;; Set fill-column to Erlang's default if specified
      (when pel-erlang-fill-column
        (setq-local fill-column pel-erlang-fill-column))
      ;;
      (when (require 'pel-file nil 'noerror)
        (setq-local pel-filename-at-point-finders '(pel-erlang-find-file)))
      ;;
      ;; setup the Erlang-specific key bindings
      (declare-function pel--install-erlang-skel "pel-skels-erlang")
      (pel--install-erlang-skel pel:erlang-skel)
      ;;
      ;; Configure M-( to put parentheses after a function name.
      (set (make-local-variable 'parens-require-spaces) nil)
      ;;
      ;; Setup requested electric key behaviour
      (declare-function pel-erlang-setup-electric-key-behaviour "pel-erlang")
      (pel-erlang-setup-electric-key-behaviour)
      ;;

      (define-pel-global-prefix pel:erlang-electric   (kbd "<f11> SPC e M-`"))
      (define-pel-global-prefix pel:erlang-analysis   (kbd "<f11> SPC e a"))
      (define-pel-global-prefix pel:erlang-clause     (kbd "<f11> SPC e c"))
      (define-pel-global-prefix pel:erlang-debug      (kbd "<f11> SPC e d"))
      (define-pel-global-prefix pel:erlang-function   (kbd "<f11> SPC e f"))
      (define-pel-global-prefix pel:erlang-highlight  (kbd "<f11> SPC e h"))
      (define-pel-global-prefix pel:erlang-statement  (kbd "<f11> SPC e s"))

      (define-key pel:erlang-electric (kbd "M-,") 'pel-erlang-toggle-space-after-comma)
      (define-key pel:erlang-electric ","         'pel-erlang-comma)
      (define-key pel:erlang-electric ">"         'pel-erlang-gt)
      (define-key pel:erlang-electric (kbd "RET") 'pel-erlang-newline)
      (define-key pel:erlang-electric ";"         'pel-erlang-semicolon)
      (define-key pel:erlang-electric "."         'pel-erlang-period)
      (when pel-use-smart-dash
        (define-key pel:erlang-electric "-"       'smart-dash-mode))

      (when pel-erlang-code-formatter-command
        (define-key pel:for-erlang "R"     'pel-erlang-format-code))
      (when pel-use-plantuml
        (define-key pel:for-erlang "u"     'pel-render-commented-plantuml))
      (define-key pel:for-erlang      (kbd "TAB") 'erlang-indent-current-buffer)
      (define-key pel:erlang-function (kbd "TAB") 'erlang-indent-function)
      (define-key pel:erlang-function "N"         'pel-beginning-of-next-defun)
      (define-key pel:erlang-function "P"         'beginning-of-defun)
      (define-key pel:erlang-function "n"         'pel-next-erl-function)
      (define-key pel:for-erlang (kbd "<down>")   'pel-next-erl-function)
      (define-key pel:erlang-function "p"         'pel-previous-erl-function)
      (define-key pel:for-erlang (kbd "<up>")     'pel-previous-erl-function)
      (define-key pel:erlang-clause   (kbd "TAB") 'erlang-indent-clause)
      (define-key pel:erlang-clause   "a"         'erlang-beginning-of-clause)
      (define-key pel:for-erlang (kbd "<M-up>")   'erlang-beginning-of-clause)
      (define-key pel:erlang-clause   "p"         'pel-end-of-previous-clause)
      (define-key pel:for-erlang (kbd "<M-left>") 'pel-end-of-previous-clause)
      (define-key pel:erlang-clause   "n"         'pel-beginning-of-next-clause)
      (define-key pel:for-erlang (kbd "<M-down>") 'pel-beginning-of-next-clause)
      (define-key pel:erlang-clause   "e"         'erlang-end-of-clause)
      (define-key pel:for-erlang (kbd "<M-right>") 'erlang-end-of-clause)
      (define-key pel:erlang-function "m"         'erlang-mark-function)
      (define-key pel:erlang-clause   "m"         'erlang-mark-clause)
      (define-key pel:erlang-statement "a"        'backward-sentence)
      (define-key pel:erlang-statement "e"        'forward-sentence)
      (define-key pel:for-erlang (kbd "M-p")     #'superword-mode)
      (define-key pel:for-erlang (kbd "M-c")      'erlang-compile)
      (define-key pel:for-erlang (kbd "M-d")      'erlang-man-function-no-prompt)
      (define-key pel:for-erlang (kbd "M-D")      'erlang-man-function)

      (define-key pel:erlang-highlight "(" #'show-paren-mode)
      (when pel-use-rainbow-delimiters
        (define-key pel:erlang-highlight ")" 'rainbow-delimiters-mode))

      (when pel-use-ivy-erlang-complete
        (if (and (require 'ivy-erlang-complete nil 'noerror)
                 (fboundp 'ivy-erlang-complete-init))
            (progn
              (ivy-erlang-complete-init)
              ;; Ensure same Erlang is used by ivy-erlang-complete
              (if (and (boundp 'erlang-root-dir)
                       (boundp 'ivy-erlang-complete-erlang-root))
                  (setq ivy-erlang-complete-erlang-root
                        (file-name-as-directory erlang-root-dir))
                (display-warning 'pel-use-ivy-erlang-complete
                                 "Can't access ivy-erlang-complete-erlang-root"
                                 :error))
              ;; automatic update completion data after save
              (declare-function ivy-erlang-complete-reparse "ivy-erlang-complete")
              ;; buffer local hook
              (add-hook 'after-save-hook #'ivy-erlang-complete-reparse nil t)
              ;; Extra key bindings
              (define-key pel:for-erlang "."          'ivy-erlang-complete)
              (define-key pel:for-erlang (kbd "M-h")  'ivy-erlang-complete-show-doc-at-point)
              (define-key pel:for-erlang (kbd "M-e")  'ivy-erlang-set-project-root)
              (define-key pel:for-erlang (kbd "M-?")  'ivy-erlang-complete-find-references)
              (define-key pel:for-erlang (kbd "C-f")  'ivy-erlang-complete-find-spec)
              (define-key pel:for-erlang (kbd "C-o")  'ivy-erlang-complete-find-file)

              ;; Restore the tags-based M-. and M-? to allow PEL controlled
              ;; selection of behaviour for these key bindings in Erlang mode.
              ;; and remap them under C-c prefix to provide direct access to
              ;; the ivy-erlang-complete commands.
              (define-key erlang-mode-map (kbd "M-.") nil)
              (define-key erlang-mode-map (kbd "M-?") nil)
              (define-key erlang-mode-map (kbd "C-c M-.") 'ivy-erlang-complete-find-definition)
              (define-key erlang-mode-map (kbd "C-c M-?") 'ivy-erlang-complete-find-references))
          (display-warning 'pel-use-ivy-erlang-complete
                           "Failed loading ivy-erlang-complete"
                           :error))
        (when (and pel-use-company-erlang
                   (require 'company-erlang nil 'noerror)
                   (fboundp 'company-erlang-init))
          (company-erlang-init)))

      ;; Erlang Syntax Checking
      (when pel-use-erlang-syntax-check
        (cond
         ;; when using flymake with Erlang
         ((eq pel-use-erlang-syntax-check 'with-flymake)
          (pel-require 'erlang-flymake :install-when-missing))
         ;;
         ;; when using flycheck with Erlang
         ((eq pel-use-erlang-syntax-check 'with-flycheck)
          (when (memq 'erlang-mode pel-modes-activating-syntax-check)
            ;; Setup flycheck.
            ;; - Note that both flycheck-select-checker and flycheck-mode
            ;;   are autoloaded.  See section: 'Syntax Check with Flycheck'
            (flycheck-select-checker 'erlang-otp)
            (flycheck-mode)))))

      ;; Activate EDTS when required.
      (when pel-use-edts
        ;; EDTS does not seem to autoload various commands.  Do it here.
        (pel-autoload "edts-code" for:
          edts-code-compile-and-display
          edts-code-eunit
          edts-code-next-issue
          edts-code-previous-issue)
        (pel-autoload "edts-debug" for:
          edts-debug-sync
          edts-debug-toggle-interpreted
          edts-debug-toggle-breakpoint
          edts-debug-finish
          edts-debug-step-into
          edts-debug-step-over)
        (pel-autoload "edts-debug-list-breakpoint-mode" for:
          edts-debug-list-breakpoints
          edts-debug-list-breakpoint-find-breakpoint
          edts-debug-list-breakpoint-delete-breakpoint)
        (pel-autoload "edts-debug-list-processes-mode" for:
          edts-debug-list-processes
          edts-debug-list-processes-find-processes
          edts-debug-list-processes-attach
          edts-debug-list-processes-continue
          edts-debug-list-processes-finish
          edts-debug-list-processes-step-into
          edts-debug-list-processes-step-over)
        (pel-autoload "edts-dialyzer" for:
          edts-dialyzer-analyze)

        (defun pel--setup-edts ()
          "Set EDTS to work within PEL."
          ;; In PEL M-. and M-, are bound to a PEL command that determine
          ;; what back-end to use.  Prevent EDTS to unbind PEL keys.
          (defvar edts-mode-map)
          (define-key edts-mode-map (kbd "M-.") nil)
          (define-key edts-mode-map (kbd "M-,") nil)
          (define-key edts-mode-map (kbd "C-c C-d M-.") 'edts-find-source-under-point)
          (define-key edts-mode-map (kbd "C-c C-d M-,") 'edts-find-source-unwind))
        (declare-function pel--setup-edts "pel_keys")
        (add-hook 'edts-mode-hook #'pel--setup-edts)

        (defun edts-mode-desktop-restore  (&rest args)
          "Restore EDTS mode desktop with specified ARGS.
        Prevent edts errors from stopping desktop restoration."
          ;; log a message for each restoration to help understand potential failure.
          (message "Desktop: (edts-mode-desktop-restore %S)" args)
          (with-demoted-errors "Desktop: Problem restoring edts-mode: %S"
            (if (fboundp 'edts-mode)
                ;; If EDTS mode is available allow restoration but catch errors.
                ;; If an error is detected, disable EDTS mode because EDTS can fail
                ;; but the mode can still show as active(!).
                (condition-case err
                    (edts-mode 1)
                  (error
                   (progn
                     (display-warning
                      'pel-use-edts
                      (format "Desktop: Error detected activating EDTS mode: %s"
                              (error-message-string err))
                      :error)
                     (edts-mode -1))))
              (display-warning 'pel-use-edts
                               "edts-mode is void.  Is it installed?"
                               :error))))

        ;; Key to start EDTS
        (define-pel-global-prefix pel:erlang-edts  (kbd "<f11> SPC e M-E"))
        (define-key pel:erlang-edts (kbd "M-E")   'edts-mode)
        (when (eq pel-use-edts 'start-automatically)
          (pel-soft-require-or-warn edts-start))
        (pel-eval-after-load edts
          (add-to-list 'desktop-minor-mode-handlers
                       '(edts-mode . edts-mode-desktop-restore))
          (unless (eq pel-use-edts 'start-automatically)
            (pel-soft-require-or-warn edts-start))
          ;; EDTS keys
          ;; The following do not seem to do anything special in Erlang.
          ;; (define-key pel:for-erlang      ">"     'ahs-forward-definition)
          ;; (define-key pel:for-erlang      "<"     'ahs-backward-definition)
          ;;  edts cross reference command keys
          (define-key pel:erlang-edts (kbd "M-m")   'edts-man-setup)
          (define-key pel:for-erlang "w" 'edts-xref-who-calls)
          (define-key pel:for-erlang "W" 'edts-xref-last-who-calls)
          ;;  edts cross reference
          (define-key pel:for-erlang (kbd "M-f") 'edts-find-local-function)
          (define-key pel:for-erlang (kbd "M-g") 'edts-find-global-function)
          ;; edts refactoring
          (define-key pel:for-erlang "r" 'edts-refactor-extract-function)
          ;; edts man page use
          (define-key pel:for-erlang "h" 'edts-show-doc-under-point)
          (define-key pel:for-erlang "H" 'edts-find-doc)
          ;; edts code analysis
          (define-key pel:erlang-analysis "a" 'edts-dialyzer-analyze)
          (define-key pel:erlang-analysis "t" 'edts-code-eunit)
          (define-key pel:erlang-analysis "c" 'edts-code-compile-and-display)
          ;; edts debug
          (define-key pel:erlang-debug "b" 'edts-debug-toggle-breakpoint)
          (define-key pel:erlang-debug "B" 'edts-debug-list-breakpoints)
          (define-key pel:erlang-debug "p" 'edts-debug-list-processes)
          (define-key pel:erlang-debug "i" 'edts-debug-toggle-interpreted)
          (define-key pel:erlang-debug "I" 'edts-debug-list-interpreted)
          ;; edts node
          (define-key pel:erlang-edts "N" 'edts-buffer-node-name)
          (define-key pel:erlang-edts "z" 'edts-shell)
          (define-key pel:erlang-edts "x" 'edts-api-start-server)
          ;; EDTS/(automatic highlight symbol)  features
          (define-key pel:for-erlang "e" 'edts-ahs-edit-current-function)
          (define-key pel:for-erlang "E" 'edts-ahs-edit-buffer)
          (define-key pel:for-erlang "n" 'ahs-forward)
          (define-key pel:for-erlang "p" 'ahs-backward)
          (define-key pel:for-erlang "." 'ahs-back-to-start)))

      (when pel-use-erlang-ls
        ;; Note: by default the lsp-keymap-prefix is s-l, which may not be
        ;;       available.
        ;;       Instead of trying to control it in PEL, since this is a
        ;;       customizable user-option, just customize it to what you need.
        ;;       With PEL, any function key not used by PEL (such as F9) could
        ;;       be used.  Also the C-l key binding is another good candidate
        ;;       since PEL provides the `<f11> C-l` binding to what C-l is
        ;;       normally bound.

        ;; Enable LSP for Erlang files
        (if (fboundp 'lsp)
            (lsp pel-erlang-ls-with-separate-session)
          (display-warning 'pel-use-erlang-ls
                           "lsp is not bound, can't start LS for Erlang!"
                           :error))

        ;; Add key bindings to toggle LSP specific settings
        (define-key pel:erlang-lsp "I" 'pel-toggle-lsp-log-io)
        (define-key pel:erlang-lsp "L" 'pel-toggle-lsp-ui-sideline)
        (define-key pel:erlang-lsp "D" 'pel-toggle-lsp-ui-doc)
        ;; Add key-bindings inside the lsp-keymap if erlang_ls is used
        (when (and (boundp 'lsp-mode-map)
                   (boundp 'lsp-keymap-prefix))
          ;; The F9 key be used for Greek letters and for the
          ;; lsp-keymap-prefix. Check if there is a conflict and report it.
          (when (and pel-activate-f9-for-greek
                     (string= lsp-keymap-prefix "<f9>"))
            (display-warning 'pel-use-erlang-ls
                             "Key prefix conflict detected!
The F9 key is used for 2 prefixes: LSP and Greek letters. Change one.
See lsp-keymap-prefix and pel-activate-f9-for-greek user-options."))
          (define-key lsp-mode-map
                      (kbd (format "%s d" lsp-keymap-prefix)) 'lsp-doctor)
          (define-key lsp-mode-map
                      (kbd (format "%s L" lsp-keymap-prefix)) 'lsp-workspace-show-log))

        ;; Enable LSP Origami Mode (for folding ranges)
        ;; TODO: this is not Erlang specific but LSP specific: move
        ;;       it to a LSP section once I have set one up.
        (when pel-use-lsp-origami
          (declare-function lsp-origami-try-enable "lsp-origami")
          (declare-function lsp-origami-mode "lsp-origami")
          (add-hook 'lsp-after-open-hook #'lsp-origami-try-enable)
          (add-hook 'origami-mode-hook #'lsp-origami-mode))
        ;; TODO (when pel-use-helm
        ;;   ;; Provide commands to list workspace symbols:
        ;;   ;; - helm-lsp-workspace-symbol
        ;;   ;; - helm-lsp-global-workspace-symbol
        ;;   )
        ;; Always show diagnostics at the bottom, using 1/3 of available space
        (add-to-list
         'display-buffer-alist
         `(,(rx bos "*Flycheck errors*" eos)
           (display-buffer-reuse-window display-buffer-in-side-window)
           (side            . bottom)
           (reusable-frames . visible)
           (window-height   . 0.33)))
        ;; Force the use of flycheck when LSP is used.
        (setq pel-use-erlang-syntax-check 'with-flycheck)

        ;; Activate commands to open lsp-treemacs windows if it is available
        (when (and pel-use-treemacs pel-use-lsp-treemacs)
          (define-key pel:erlang-lsp-window "e" 'lsp-treemacs-errors-list)
          (define-key pel:erlang-lsp-window "s" 'lsp-treemacs-symbols)
          (define-key pel:erlang-lsp-window "x" 'lsp-treemacs-references)
          (define-key pel:erlang-lsp-window "i" 'lsp-treemacs-implementations)
          (define-key pel:erlang-lsp-window "c" 'lsp-treemacs-call-hierarchy)
          (define-key pel:erlang-lsp-window "t" 'lsp-treemacs-type-hierarchy)))

      ;; Override global keys with PEL specific ones in Erlang mode.
      ;; Use pel-erlang-comment-dwim instead of comment-dwim
      (define-key erlang-mode-map (kbd "M-;") 'pel-erlang-comment-dwim)
      (define-key erlang-mode-map (kbd "M-.") 'pel-erlang-find-definitions)
      (define-key erlang-mode-map (kbd "M-,") 'pel-erlang-unwind))

    ;; Bind Erlang-specific meta-selector commands
    (define-pel-simple-global-prefix pel:erlang-xref-settings (kbd "<f11> SPC e M-."))

    (define-key pel:erlang-xref-settings (kbd "M-.") 'pel-erlang-select-xref)
    (define-key pel:erlang-xref-settings (kbd "M-?") 'pel-erlang-show-xref)))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Forth Programming Language Support
;;   ----------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC f`` :
(when pel-use-forth
  (pel-setup-major-mode forth :no-ts
    at-init:
    ;; 1- Install required packages for Forth
    ;;    - Always install forth-mode when Forth is used.
    ;;    - There is no tree-sitter mode available yet AFAIK.
    (pel-ensure-package-elpa forth-mode from: melpa)
    (pel-autoload-file forth-mode for:
                       forth-mode
                       forth-block-mode
                       forth-interaction-mode)
    ;; 2- Associate files with Forth mode dispatcher
    ;;    Done by forth-mode elpa-based installation.
    ;;
    ;; 3- Speedbar support for Forth
    ;;    Done by forth-mode.el
    ;;
    ;; 4- Buffer keymap for Forth
    (define-pel-global-prefix pel:for-forth (kbd "<f11> SPC f"))
    (define-key pel:for-forth  "?"  'pel-forth-setup-info)
    (define-key pel:for-forth  "z"  'run-forth)

    ;; 5- Install optional packages for Forth

    when-buffer-opens:
    (when (boundp 'forth-smie-basic-indent)
      (setq-local forth-smie-basic-indent pel-forth-indent-width))
    (setq-local tab-width pel-forth-tab-width)))

;; ---------------------------------------------------------------------------
;;** FORTRAN Programming Languages Support
;;   -------------------------------------
;;*** FORTRAN (fixed format: Fortran-77 and similar)
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-F`` :
(when pel-use-fortran
  (pel-setup-major-mode fortran :no-ts
    features: fortran
    at-init:
    ;; 1- Fortran support is built-in.
    ;;    No installation required for classic mode.
    ;; 2- Associate files with Fortran mode dispatcher
    ;;    Already done in Emacs.
    ;; 3- Speedbar support for Fortran
    (when pel-use-speedbar
      (pel-add-speedbar-for ".f" ".F" ".for"))
    ;; 4- Define Buffer keymap for Fortran
    (define-pel-global-prefix pel:for-fortran (kbd "<f11> SPC M-F"))))

;;*** FORTRAN-90 (free-format: Fortran-90 and later)
;; - Function Keys - <f11> - Prefix ``<f11> SPC F`` :
(when pel-use-f90
  (pel-setup-major-mode f90 :no-ts
    features: f90
    at-init:
    ;; 1- Fortran 90 support is built-in.
    ;;    No installation required for classic mode.
    ;; 2- Associate files with Fortran-90 mode dispatcher
    ;;    Already done in Emacs.
    ;; 3- Speedbar support for Fortran-90
    (when pel-use-speedbar
      (pel-add-speedbar-for ".f90" ".f95" ".f03" ".f08"))
    ;; 4- Define Buffer keymap for Fortran-90
    (define-pel-global-prefix pel:for-f90 (kbd "<f11> SPC F")))

  ;; FYPP Support - activated once Fortran-90 is requested.
  ;; FYPP files are always intermixed with Fortran-90 files; they are used
  ;; together: there's no need to a specific pel-use-fypp user-option;
  ;; pel-use-f90 activates Fortran-90 and FYPP support.
  (pel-setup-major-mode fypp :no-ts
    features: pel-fypp
    at-init:
    (pel-set-auto-mode fypp-mode for: ".fypp")
    (when pel-use-speedbar
      (pel-add-speedbar-extension ".fypp"))))

;; ---------------------------------------------------------------------------
;;** Gleam Programming Language Support - BEAM Language Family
;;   ---------------------------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-G `` : Gleam
(when pel-use-gleam
  (pel-setup-major-mode gleam :ts-only
    at-init:
    ;; 1- Install required packages for Gleam
    ;;    - Always install `gleam-ts-mode' when Gleam is used.
    ;;      Originally Gleam Emacs support was provided by `gleam-mode'.
    ;;      The developers eventually dropped it for a new `gleam-ts-mode'.
    ;;      PEL was only supporting the first one, and it now only supports the other.
    (pel-install-github-files "gleam-lang/gleam-mode/master"
                              "gleam-ts-mode.el")
    (pel-autoload-file gleam-ts-mode for: gleam-ts-mode)

    ;; 2- Associate files with Gleam mode dispatcher
    (pel-set-auto-mode gleam-ts-mode for: ".gleam")

    ;; 3- Speedbar support for Gleam
    (when pel-use-speedbar (pel-add-speedbar-extension ".gleam"))

    ;; 4- Buffer keymap for Gleam
    (define-pel-global-prefix pel:for-gleam (kbd "<f11> SPC M-G"))
    (define-key pel:for-gleam "?"         'pel-gleam-setup-info)
    (define-key pel:for-gleam (kbd "M-s") 'pel-gleam-toggle-format-on-buffer-save)
    (define-key pel:for-gleam (kbd "M-t") 'pel-set-tab-width)))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Go Programming Language Support
;;   ------------------------------
;; - function Language Support Keys - <f11> - Prefix ``<f11> SPC g`` :
(when pel-use-go
  (pel-setup-major-mode go :same-for-ts
    ;; ----------------
    at-init:
    ;; 1- Install required packages for Go
    ;;    - Always install go-mode when Go is used.
    (pel-ensure-package-elpa go-mode from: melpa)
    (pel-autoload-file go-mode for: go-mode)

    ;;1.1- Install optional packages for Go
    ;; - goflymake package installation - either using flymake or flycheck
    (when pel-use-goflymake
      ;; goflymake is a mixed package:
      ;; - it has the Go source: 'goflymake/main.go' that Go will compile into
      ;;   the executable stored in a directory that should be on your PATH,
      ;; - the emacs lisp go-flymake.el and go-flycheck.el files.
      ;; To ensure the Emacs Lisp files are available to Emacs regardless of
      ;; the Go project or workspace used, both Emacs Lisp files are stored in
      ;; PEL utility directory.
      (pel-install-github-files "dougm/goflymake/master"
                                '("go-flycheck.el" "go-flymake.el")))

    ;; 2- Associate files with Go mode dispatcher
    (pel-set-auto-mode pel-go-mode for: ".go")
    (pel-set-auto-mode pel-go-dot-mod-mode for: "go.mod")

    ;; 3- Speedbar support for Go
    (when pel-use-speedbar
      (pel-add-speedbar-extension '(".go" "go.mod")))

    ;; 4- Buffer keymap for Go
    (define-pel-global-prefix pel:for-go (kbd "<f11> SPC g"))
    (define-key pel:for-go (kbd "M-s") 'pel-go-toggle-gofmt-on-buffer-save)
    (define-key pel:for-go "?"         'pel-go-setup-info)

    ;; ----------------
    after-feature-load:
    ;; The go-ts-mode really derives from prog-mode even though it updates
    ;; the dependency tree to make it look like a child of go-mode, but it
    ;; does not load go-mode.  Therefore the PEL hooking must be done for
    ;; both go-mode and go-ts-mode.
    (defun pel--go-mode-config ()
      "Setup the Go specific major mode."
      ;; ensure gofmt is executed before saving file if
      ;; configured to do so
      (when pel-go-run-gofmt-on-buffer-save
        (declare-function pel-go-gofmt-on-buffer-save "pel-go" ())
        (add-hook 'before-save-hook  #'pel-go-gofmt-on-buffer-save nil :local))
      ;; Set the display width of hard tabs used in Go source
      ;; as controlled by PEL user-option
      (setq-local tab-width pel-go-tab-width)
      (when (boundp 'go-ts-mode-indent-offset)
        (setq-local go-ts-mode-indent-offset pel-go-tab-width))
      ;; Hard tabs are not explicitly handled for Go, so set
      ;; `pel-tab-width-control-variables' explicitly from the value
      ;; identified by `pel-go-tie-indent-to-tab-width'
      (pel--set-indent-control-variables pel-go-tie-indent-to-tab-width)
      (when pel-use-goflymake
        ;; Activate flycheck or flymake if requested
        (cond
         ((eq pel-use-goflymake 'with-flycheck) (pel-require 'go-flycheck))
         ((eq pel-use-goflymake 'with-flymake)  (pel-require 'go-flymake))
         (t
          (error "Unsupported pel-use-goflymake value: %S"
                 pel-use-goflymake)))))
    (declare-function pel--go-mode-config "pel_keys")

    (pel-config-major-mode go-dot-mod pel:for-go :no-ts
      (pel--go-mode-config))
    (pel-config-major-mode go-mod pel:for-go :ts-only
      (pel--go-mode-config))

    ;; ----------------
    when-buffer-opens:
    ;; Set environment for Go programming using go-mode.
    (pel--go-mode-config)
    ;; [:todo 2025-05-08, by Pierre Rouleau: automate the activation of
    ;;         goflymake Go program by adjusting the GOPATH when flycheck
    ;;         with goflymake support is requested.]
    ))

;; ---------------------------------------------------------------------------
;;** Hamler Programming Language Support - BEAM Language Family
;;   ----------------------------------------------------------
;;
;; Note: as of May 2026, Hamler development seems stalled.
;;       For the moment PEL will not support it unless it starts back.
;;
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-H `` :
;; Programming Language Family: BEAM, Functional/ML/Haskell
;; Future: haml-mode
;;
;; (when pel-use-hamler
;;   (pel-install-github-files "hamler-lang/hamler-mode/master"
;;                             "hamler-mode.el")
;;   (pel-autoload-file hamler-mode for:
;;                      hamler-mode)
;;   (add-to-list 'auto-mode-alist '("\\.hm\\'" . hamler-mode))
;;   (when pel-use-speedbar
;;     (pel-add-speedbar-extension ".hm"))
;;
;;   (define-pel-global-prefix pel:for-hamler (kbd "<f11> SPC M-H"))
;;   (pel--lisp-languages-map-for pel:for-hamler)
;;
;;   ;; Activate HAMLER setup.
;;   (pel-config-major-mode hamler pel:for-hamler :no-ts))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Haskell Programming Language Support
;;   ------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC h`` :
(when pel-use-haskell
  (pel-setup-major-mode haskell :no-ts
    at-init:
    ;; the haskell-mode is part of Emacs
    (define-pel-global-prefix pel:for-haskell (kbd "<f11> SPC h"))
    (when pel-use-haskell-mode
      (pel-ensure-package-elpa haskell-mode from: melpa)
      (declare-function run-haskell "inf-haskell")
      (define-key pel:for-haskell "z" #'run-haskell))
    (when pel-use-speedbar
      (pel-add-speedbar-extension '(".hs"
                                    ".hsc"
                                    ".gs")))))

;; Using Intero to support Haskell programming language.
;; (add-hook 'haskell-mode-hook #'intero-mode)

;; ---------------------------------------------------------------------------
;;** Hy Programming Language Support -- Hy, A Lisp in Python
;;   -------------------------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC C-h`` : Hy
(when pel-use-hy
  (pel-setup-major-mode hy :no-ts
    at-init:
    (pel-ensure-package-elpa hy-mode from: melpa)
    (pel-autoload-file hy-mode for: hy-mode)

    (define-pel-global-prefix pel:for-hy (kbd "<f11> SPC C-h"))
    (pel--lisp-languages-map-for pel:for-hy)))

;; ---------------------------------------------------------------------------
;;** Janet Programming Language Support
;;   ----------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC T`` :
(when pel-use-janet
  (pel-setup-major-mode janet :no-ts
    at-init:
    ;; Installation
    (when pel-use-janet-mode
      ;; (pel-ensure-package-elpa janet-mode from: melpa)
      ;; Use my version of janet-mode: it's ahead of the MELPA available one.
      (pel-install-github-file "pierre-rouleau/janet-mode/master/"
                               "janet-mode.el")
      (pel-autoload-file janet-mode for:
                         janet-mode)
      (pel-set-auto-mode janet-mode for: ".janet" )
      (add-to-list 'interpreter-mode-alist '("janet" . janet-mode)))

    (when pel-use-ijanet
      (pel-install-github-file "SerialDev/ijanet-mode/master/"
                               "ijanet.el")
      (pel-autoload-file ijanet for:
                         ijanet))
    (when pel-use-inf-janet
      (pel-install-github-file "velkyel/inf-janet/master"
                               "inf-janet.el")
      (pel-autoload-file inf-janet for:
                         inf-janet-mode
                         inf-janet))
    ;; Speedbar support
    ;; TODO: add imenu support to allow detection of forms
    (when pel-use-speedbar
      (pel-add-speedbar-extension ".janet"))

    ;; Key Bindings
    (define-pel-global-prefix pel:for-janet (kbd "<f11> SPC T"))
    (pel--lisp-languages-map-for pel:for-janet)))

;; ---------------------------------------------------------------------------
;;** Java Programming Language Support
;;   ---------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC J`` :
(when pel-use-java
  ;; java-mode is implemented in the cc-mode.el
  (pel-setup-major-mode java :same-for-ts
    features: (cc-mode java-ts-mode)
    at-init:
    (define-pel-global-prefix pel:for-java  (kbd "<f11> SPC J"))
    (when pel-use-lsp-java
      (pel-ensure-package-elpa lsp-java from: melpa))

    ;; don't load lsp on cc-mode loaded; wait until user opens a Java file.
    (declare-function pel--java-setup-with-lsp "pel-java" ())
    when-buffer-opens:
    (when pel-use-lsp-java
      (add-hook 'java-mode-hook #'pel--java-setup-with-lsp)
      (add-hook 'java-ts-mode-hook #'pel--java-setup-with-lsp))))

;; ---------------------------------------------------------------------------
;;** Javascript Programming Language Support
;;   ---------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC i`` :
(when pel-use-js
  ;;    - js-mode and js-ts-mode are built-in Emacs
  ;;    - js2-mode  is an external package
  (declare-function pel-js-mode           "pel-js")
  (declare-function pel--js-ts-mode-fixer "pel-js")

  (defconst pel--js-files-regexp "\\.\\(?:[cm]js\\|js[mx]?\\|har\\)\\'"
    "File regexp for Javascript.")

  (when pel-use-speedbar
    (pel-add-speedbar-extension '(".js" ".jsx" ".mjs" ".har" ".cjs")))

  ;; PEL code deals with the language name extracted from the
  ;; LANG-ts-mode major mode name.  For Javascript, this is js.
  ;; That means that PEL code will use (treesit-ready-p 'js)
  ;; to detect if the Tree-Sitter is ready for JavaScript.
  ;; However, the js-ts-mode identifies, in `treesit-thing-settings'
  ;; the language name to be javascript.
  ;; Normally they will all be the same, but in this case they differ.
  ;; To allow PEL code to work we must associate js to javscript
  ;; in the `treesit-load-name-override-list'
  (when (boundp 'treesit-load-name-override-list)
    (add-to-list 'treesit-load-name-override-list
                 '(js "libtree-sitter-javascript" "tree_sitter_javascript")))

  (define-pel-global-prefix pel:for-js  (kbd "<f11> SPC i"))
  (define-key pel:for-js "?" 'pel-js-setup-info)

  ;; Optional js-comint REPL, independent of which JS major mode is selected.
  (when pel-use-js-comint
    (pel-ensure-package-elpa js-comint from: melpa)
    (define-key pel:for-js "z" 'js-comint-repl))

  ;; Force js2 dev-mode defvar before js2-mode loads.
  (when pel-js2-activates-development-mode
    (defvar js2-mode-dev-mode-p t))

  (cond
   ;; --- js3-mode (external classic mode) ---
   ((eq pel-use-js 'js3-mode)
    (pel-setup-major-mode js3 :no-ts
      key-prefix: pel:for-js
      features: js3-mode
      ;; ----------------
      at-init:
      ;; 1- Install js3-mode
      (pel-ensure-package-elpa js3-mode from: melpa)
      (pel-autoload-file js3-mode for: js3-mode)
      ;; 2- Associate files with js3-mode
      ( add-to-list 'auto-mode-alist (cons pel--js-files-regexp 'js3-mode))
      ;; ----------------
      when-buffer-opens:
      (when (boundp 'js3-indent-level)
        (setq-local js3-indent-level pel-js-indent-width))))

   ;; for all other modes
   (t
    ;; Install the js2-mode when it is required for it's major mode or for its
    ;; minor mode that can be used to augment the features of the js-mode or
    ;; js-ts-mode.  Note that using js2-mode you get no Tree-Sitter support.
    ;; But it's possible to use the js-mode or js-ts-mode with the
    ;; js2-minor-mode.
    (when (memq pel-use-js '(js2-mode
                             with-js2-minor
                             with-ts-js2-minor))
      (pel-ensure-package-elpa js2-mode from: melpa)
      (pel-autoload-file js2-mode for:
                         js2-mode
                         js2-minor-mode
                         js2-jsx-mode)

      (when pel-use-js2-closure
        (pel-ensure-package-elpa js2-closure from: melpa)
        (pel-autoload-file js2-closure for:
                           js2-closure-fix))
      (when pel-use-flow-js2-mode
        (pel-ensure-package-elpa flow-js2-mode from: melpa)
        ;; (pel-autoload-file js2-closure for:
        ;;                    js2-closure-fix)
        )
      (when pel-use-js2-refactor
        (pel-ensure-package-elpa js2-refactor from: melpa)
        (when (eq pel-use-js2-refactor 'with-discover)
          (pel-ensure-package-elpa discover-js2-refactor from: melpa)))
      (when pel-use-xref-js2
        (pel-ensure-package-elpa xref-js2 from: melpa))

      ;; Add js2 commands when the js2 major or minor mode is used
      (when pel-js2-activates-development-mode
        (define-pel-global-prefix pel:for-js2-debug  (kbd "<f11> SPC i d"))
        (define-key pel:for-js2-debug "." 'js2-node-name-at-point)
        (define-key pel:for-js2-debug "/" 'js2-find-node-at-point))
      (define-key pel:for-js "2" 'js2-minor-mode)
      (define-key pel:for-js "j" 'js2-print-json-path)
      (define-key pel:for-js (kbd "<right>") 'js2-forward-sws)
      (define-key pel:for-js (kbd "<left>") 'js2-backward-sws)
      (define-key pel:for-js (kbd "TAB") 'js2-indent-bounce)
      (define-key pel:for-js (kbd "<C-M-i>") 'js2-indent-bounce-backward)
      (when pel-use-flow-js2-mode
        (define-key pel:for-js (kbd "M-f") 'flow-js2-mode))
      (when pel-use-js2-refactor
        (define-key pel:for-js (kbd "M-r") 'js2-refactor-mode))
      ;; js2-display-error-list
      ;; js2-error-buffer-mode
      ;; js2-error-buffer-next
      ;; js2-error-buffer-prev and some more...

      ;; If the js2 major mode is requested, associate the mode to the files
      ;; and config the major mode.
      (when (eq pel-use-js 'js2-mode)
        (if (version< emacs-version "27.1")
            (progn
              (add-to-list 'auto-mode-alist
                           (cons pel--js-files-regexp 'js2-jsx-mode))
              (add-to-list 'interpreter-mode-alist '("node" . js2-jsx-mode)))
          (add-to-list 'auto-mode-alist (cons pel--js-files-regexp 'js2-mode))
          (declare-function js2-minor-mode "js2-mode")
          (add-hook 'js-mode-hook #'js2-minor-mode))
        (pel-eval-after-load js2-mode
          (pel-config-major-mode js2 pel:for-js :no-ts
            (when (and pel-use-js2-closure
                       (boundp 'js2-mode-map))
              (define-key js2-mode-map (kbd "C-c C-c") 'js2-closure-fix))))))

    ;; When using the built-in `js-mode' or `js-ts-mode', with or
    ;; without the `js2-minor-mode'
    (when (memq pel-use-js '(t
                             with-tree-sitter
                             with-js2-minor
                             with-ts-js2-minor))
      ;; Associate files with JavaScript mode dispatcher
      (add-to-list 'auto-mode-alist (cons pel--js-files-regexp 'pel-js-mode))
      (pel-autoload-file js for: js-mode js-ts-mode)
      (pel-eval-after-load js
        (pel-config-major-mode js pel:for-js :same-for-ts
          (when (boundp 'js-indent-level)
            (setq-local js-indent-level pel-js-indent-width))
          (when (boundp 'js-jsx-indent-level)
            (setq-local js-jsx-indent-level pel-js-indent-width))
          (setq-local tab-width pel-js-tab-width)
          (when (memq pel-use-js '(with-js2-minor
                                   with-ts-js2-minor))
            (when (fboundp 'js2-minor-mode)
              (js2-minor-mode))
            (when (boundp 'js-mode-map)
              (define-key js-mode-map (kbd "C-c C-c") 'js2-closure-fix)))))))))

;; ---------------------------------------------------------------------------
;;** Julia Programming Language Support
;;   ----------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC j`` :
(when pel-use-julia
  (pel-setup-major-mode julia :same-for-ts
    ;; ---------------
    at-init:
    (pel-ensure-package-elpa julia-mode from: melpa)
    (when pel-use-tree-sitter
      (pel-ensure-package-elpa julia-ts-mode from: melpa))
    (define-pel-global-prefix pel:for-julia (kbd "<f11> SPC j"))
    ;; For Julia, the julia-snail package uses julia-mode and
    ;; other required package.
    ;; Note that it also requires the vterm or eat package.
    (when pel-use-julia-snail
      (pel-ensure-package-elpa julia-snail from: melpa)
      (pel-autoload-file julia-snail for:
                         julia-snail
                         julia-snail-mode)
      (define-key pel:for-julia  "z" #'julia-snail))))

;; ---------------------------------------------------------------------------
;;** LFE Programming Language Support - BEAM Language Family Lisp
;;   ------------------------------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC C-l `` :
;; LFE := Lisp Flavoured Erlang
(when pel-use-lfe
  (pel-setup-major-mode lfe :no-ts
    at-init:
    (pel-ensure-package-elpa lfe-mode from: melpa)
    ;; the elpa-compliant package autoload handles all auto-loading.
    (when pel-use-speedbar
      (pel-add-speedbar-extension '(".lfe" ".lfes" ".lfesh")))

    (define-pel-global-prefix pel:for-lfe (kbd "<f11> SPC C-l"))
    (pel--lisp-languages-map-for pel:for-lfe)
    (define-key pel:for-lfe "[" 'lfe-insert-brackets)
    (define-key pel:for-lfe "z" 'run-lfe)
    (define-key pel:for-lfe (kbd "M-c") 'pel-lfe-eval-buffer)

    when-buffer-opens:
    ;; Setup the LFE major mode
    (when (pel-emacs-is-a-tty-p)
      (if (boundp 'lfe-mode-map)
          (define-key lfe-mode-map (kbd "M-[") nil)
        (display-warning 'pel-lfe
                         "The lfe-mode-map is not bound.
 Cannot disable the problematic M-[ key.
 Function keys starting with F5 will no work!"
                         :error))))

  ;; Setup the inferior-lfe-mode support
  (define-pel-global-prefix pel:for-inferior-lfe (kbd "<f11> SPC SPC C-l"))

  (declare-function pel--setup-for-inferior-lfe "pel-lfe")
  (pel-check-minor-modes-in pel-inferior-lfe-activates-minor-modes)
  (pel--mode-hook-maybe-call
   (function pel--setup-for-inferior-lfe)
   'inferior-lfe-mode 'inferior-lfe-mode-hook))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Lua Programming Language Support
;;   --------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC u`` :
(when pel-use-lua
  (pel-setup-major-mode lua :same-for-ts
    at-init:
    ;; 1- Install required packages for Lua
    ;;    - Always install lua-mode when Lua is used.
    (pel-ensure-package-elpa lua-mode from: melpa)
    ;;    - The lua-ts-mode is built-in Emacs.

    ;; 2- Associate files with Lua mode dispatcher
    (pel-set-auto-mode pel-lua-mode for: ".lua")

    ;; 3- Speedbar support for Lua
    (when pel-use-speedbar
      (pel-add-speedbar-extension ".lua"))

    ;; 4- Buffer keymap for Lua
    (define-pel-global-prefix pel:for-lua (kbd "<f11> SPC u"))
    (define-pel-global-prefix pel:lua-skel (kbd "<f11> SPC u <f12>"))
    (define-key pel:for-lua "?" 'pel-lua-setup-info)
    (when pel-use-tree-sitter
      (define-key pel:for-lua "z" 'pel-lua-repl))

    when-buffer-opens:
    ;; activate skeletons
    (pel--install-generic-skel pel:lua-skel 'pel-pkg-for-lua "lua")
    ;; Ensure consistency among indentation user-options
    (when (boundp 'lua-indent-level)
      (setq-local lua-indent-level pel-lua-indent-width))
    (when (boundp 'lua-ts-indent-offset)
      (setq-local lua-ts-indent-offset pel-lua-indent-width))))

;; ---------------------------------------------------------------------------
;;** M4 programming utilities
;; Function Keys - <f11> - Prefix ``<f11> SPC 4`` :
(when pel-use-m4
  ;; m4 is part of Emacs
  (pel-setup-major-mode m4 :no-ts
    at-init:
    (define-pel-global-prefix pel:for-m4     (kbd "<f11> SPC 4"))
    (when pel-use-speedbar
      (pel-add-speedbar-extension ".m4"))))

;; ---------------------------------------------------------------------------
;;** Modula2 Programming Language Support
;;   ------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC 2`` :
;; Emacs built-in support with PEL extensions
(when pel-use-modula-2
  ;; The mode is: m2-mode (with an alias named modula-2-mode)
  ;; The feature is: modula2.
  (pel-setup-major-mode modula-2 :no-ts
    features: modula2
    at-init:
    (define-pel-global-prefix pel:for-modula-2  (kbd "<f11> SPC 2"))
    ;; add the extension to the end because .mod clashes with Go
    (pel-set-auto-mode modula-2-mode for-end:
                       ".mod"
                       ".MOD"
                       ".m2" ; .m2 is used in modern compilers
                       )))

;; ---------------------------------------------------------------------------
;;** NetRexx Programming Language Support - a REXX language
;;   ------------------------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC N`` :
(when pel-use-netrexx
  (pel-setup-major-mode netrexx :no-ts
    at-init:
    ;; Download netrexx.el directly from GitHub as there is no official support
    ;; by either GNU Elpa or MELPA
    (pel-install-github-file "pierre-rouleau/netrexx-mode/master"
                             "netrexx-mode.el")
    (pel-autoload-file netrexx-mode for: netrexx-mode)
    ;; Set the file extension for NetRexx: ".nrx"
    (pel-set-auto-mode netrexx-mode for: ".nrx")

    ;; Set the mode specific key prefix
    (define-pel-global-prefix pel:for-netrexx (kbd "<f11> SPC N"))
    (define-key pel:for-netrexx (kbd "<down>") 'netrexx-next-method)
    (define-key pel:for-netrexx (kbd "<up>")   'netrexx-previous-method)
    (define-key pel:for-netrexx "=" 'netrexx-select-current-block)
    (define-key pel:for-netrexx "s" 'netrexx-sanitize-region)
    (define-key pel:for-netrexx ";" 'netrexx-insert-end-comment)
    (define-key pel:for-netrexx "e" 'netrexx-insert-end-comment-region)
    (define-key pel:for-netrexx "j" 'netrexx-insert-javadoc-for-method)))

;; ---------------------------------------------------------------------------
;;** Nim Programming Language Support
;;   --------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC n`` :
(when pel-use-nim
  (pel-setup-major-mode nim :no-ts
    ;; ----------------
    at-init:
    ;; 1- Install required packages for Nim
    ;;    - Always install nim-mode when Nim is used.
    (pel-ensure-package-elpa nim-mode from: melpa)

    ;; 2- Associate files with Nim mode dispatcher
    ;;   Not needed : there 's no nim-ts-mode yet.

    ;; 3- Speedbar support for Nim
    (when pel-use-speedbar
      (pel-add-speedbar-extension '(".nim"
                                    ".nims"
                                    ".nimble")))

    ;; 4- Buffer keymap for Nim
    (define-pel-global-prefix pel:for-nim (kbd "<f11> SPC n"))
    (define-pel-global-prefix pel:nim-skel (kbd "<f11> SPC n <f12>"))
    (define-key pel:for-nim "?" 'pel-nim-setup-info)

    ;; 5- Install optional packages for Nim

    ;; 6- Activate Nim Setup
    ;;    Schedule more configuration upon Nim feature loading
    ;;
    ;; ----------------
    after-feature-load:
    ;; [:todo 2026-05-09, by Pierre Rouleau: ideally the body of this macro
    ;;    would be specified inside a new marker of pel-setup-major-mode
    ;;    called after-feature-load-config-major: nimscript pel:for-nim :no-ts
    ;;    and placed inside a pel-config-major-mode macro placed after the one
    ;;    pel-setup-major-mode creates for the when-buffer-opens: forms. ]
    (pel-config-major-mode nimscript pel:for-nim :no-ts
      ;; activate skeletons
      (pel--install-generic-skel pel:nim-skel 'pel-pkg-for-nim "nim")
      ;; ensure consistent indentation control
      (when (boundp 'nimscript-indent-offset)
        (setq-local nimscript-indent-offset pel-nim-indent-width))
      (setq-local tab-width pel-nim-tab-width))

    ;; ----------------
    when-buffer-opens:
    ;; activate skeletons
    (pel--install-generic-skel pel:nim-skel 'pel-pkg-for-nim "nim")
    ;; ensure consistent indentation control
    (when (boundp 'nim-indent-offset)
      (setq-local nim-indent-offset pel-nim-indent-width))
    (setq-local tab-width pel-nim-tab-width)))

;; ---------------------------------------------------------------------------
;;** Objective-C Programming Language Support
;;   ----------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC C-o`` :
(when pel-use-objc
  ;; Objective-C support is builtin Emacs, provided by cc-mode.
  (pel-setup-major-mode objc :no-ts
    features: cc-mode
    ;; ----------------
    at-init:
    (define-pel-global-prefix pel:for-objc            (kbd "<f11> SPC C-o"))
    (define-pel-global-prefix pel:objc-setup          (kbd "<f11> SPC C-o <f4>"))
    (define-pel-global-prefix pel:objc-guess          (kbd "<f11> SPC C-o <f4> g"))
    (define-pel-global-prefix pel:for-objc-preproc    (kbd "<f11> SPC C-o #"))
    (define-pel-global-prefix pel:objc-search-replace (kbd "<f11> SPC C-o s"))
    (when pel-use-objc-font-lock
      (pel-install-github-file "pierre-rouleau/objc-font-lock/master/"
                               "objc-font-lock.el")
      (pel-autoload-file objc-font-lock for:
                         objc-font-lock-mode
                         objc-font-lock-global-mode)
      (define-key pel:for-objc (kbd "M-F") 'objc-font-lock-mode))
    (when pel-use-flycheck-objc-clang
      (pel-ensure-package-elpa flycheck-objc-clang from: melpa))

    (when pel-use-speedbar
      (pel-add-speedbar-extension '(".m" ".mm" ".M")))

    ;; ----------------
    after-feature-load:
    (pel--map-cc-for pel:for-objc
                     pel:objc-setup
                     pel:objc-guess
                     pel:for-objc-preproc
                     pel:objc-search-replace)

    ;; ----------------
    when-buffer-opens:
    ;; (define-key objc-mode-map (kbd "M-;") 'pel-c-comment-dwim)

    ;; [:todo 2025-04-27, by Pierre Rouleau: Activate skeletons]
    ;; activate skeletons
    ;; (define-pel-global-prefix pel:objc-skel (kbd "<f11> SPC C-o <f12>"))

    ;; Configure the CC Mode style for Objective-C from PEL custom variables
    ;; 1) set the style: it identifies everything
    (pel--set-cc-style 'objc-mode pel-objc-bracket-style pel-objc-newline-mode)
    ;; 2) apply modifications requested by PEL user options.
    ;;    set variables only available in a CC mode with PEL
    ;;     user-options unless the file-variable sets it.
    (unless (assoc 'c-basic-offset file-local-variables-alist)
      (pel-setq-local c-basic-offset pel-objc-indent-width))
    ;; 3) set fill-column to PEL specified Objective-C's default if specified
    (when pel-objc-fill-column
      (setq-local fill-column pel-objc-fill-column))
    ;; 4) Set default auto-newline mode as identified by PEL user option
    (c-toggle-auto-newline (pel-mode-toggle-arg pel-cc-auto-newline))
    ;; 5) Configure M-( to put parentheses after a function name.
    (set (make-local-variable 'parens-require-spaces) nil)
    ;; 6) activate mode specific sub-key prefixes in <f12> and <M-f12>
    (pel-local-set-f12-M-f12 'pel:for-objc-preproc "#")
    ;; 7) Install language-specific skeletons
    ;; [:todo 2025-04-27, by Pierre Rouleau: Add skeletons for Objective-C]
    ;; (pel--install-c-skel pel:c-skel)
    ;; 8) extra setup
    (pel--setup-for-cc)
    ;; [:todo 2025-04-30, by Pierre Rouleau: Check Objective-C indent width control]
    (setq-local pel-indentation-width-control-variables
                '(pel-objc-indent-width c-basic-offset))
    (setq-local pel-indentation-other-control-variables
                '(c-syntactic-indentation))
    ;; imenu support is already provided by objc-mode
    ;; 9) Activate Language server of choice
    (when (and pel-use-emacs-ccls-for-objc
               (fboundp 'lsp))
      (lsp))

    (when (and  pel-use-flycheck-objc-clang
                pel-use-flycheck)
      (when (fboundp 'flycheck-objc-clang-setup)
        (flycheck-objc-clang-setup)))))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Ocaml Programming Language Support
;;   ----------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC o`` :
(when pel-use-ocaml
  (pel-setup-major-mode tuareg :no-ts
    key-prefix: pel:for-ocaml
    features: tuareg
    at-init:
    ;; Note: the ocaml-mode is part of Emacs
    ;;       And all 3 next flags are turned on when `pel-use-ocaml' is on.
    (when pel-use-caml-mode (pel-ensure-package-elpa caml   from: melpa))
    (when pel-use-merlin    (pel-ensure-package-elpa merlin from: melpa))
    (when pel-use-tuareg    (pel-ensure-package-elpa tuareg from: melpa))

    (define-pel-global-prefix pel:for-ocaml (kbd "<f11> SPC o"))
    (when pel-use-speedbar
      (pel-add-speedbar-extension '(".ml"  ".mli")))))

;; ---------------------------------------------------------------------------
;;** Odin Programming Language Support
;;   ---------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC O`` :
(when pel-use-odin
  (pel-setup-major-mode odin :no-ts
    ;; ----------------
    at-init:
    (pel-install-github-files "pierre-rouleau/odin-mode/master"
                              '("odin-mode.el" "main.odin"))

    (pel-autoload-file odin-mode for: odin-mode)
    (when pel-use-flycheck-odin
      (pel-install-github-file "pierre-rouleau/flycheck-odin/master"
                               "flycheck-odin.el")
      (pel-autoload-file flycheck-odin for: flycheck-odin-setup))

    (define-pel-global-prefix pel:for-odin (kbd "<f11> SPC O"))
    (pel-set-auto-mode odin-mode for: ".odin" )

    ;; ----------------
    when-buffer-opens:
    (when pel-use-flycheck-odin
        (flycheck-odin-setup))))

;; ---------------------------------------------------------------------------
;;** Pascal Programming Language Support
;;   -----------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-p`` :
;; Emacs built-in support with PEL extensions
(when pel-use-pascal
  ;; The feature is: pascal.  The mode is: pascal-mode.
  (pel-setup-major-mode pascal :no-ts
    features: pascal
    at-init:
    (define-pel-global-prefix pel:for-pascal  (kbd "<f11> SPC M-p"))))

;; ---------------------------------------------------------------------------
;;** Perl Programming Language Support
;;   ---------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC P`` :
(when pel-use-perl
  ;; Perl file extension regex - used for auto-mode-alist and speedbar
  (defconst pel-perl-fext-regex
    "\\.\\([pP]\\([Llm]\\|erl\\|od\\)\\|al\\|pH\\)\\(\\.tdy\\)?\\'")

  (declare-function pel--perl-activate-file-search "pel-perl")
  (declare-function pel-perl-live-run              "pel-perl")
  ;; --
  ;; 1) Configure perl-mode (built-in Emacs).
  ;;    Always configured, even when cperl-mode is preferred,
  ;;    because a file-local variable may still explicitly request perl-mode.
  (defvar pel-perl-man-section)    ; prevent byte-compiler warning in Emacs 26
  (pel-setup-major-mode perl :no-ts
    ;; features: auto-derived as perl-mode (:no-ts + target perl)
    ;; ----------------
    at-init:
    ;; 2- Associate files with Perl mode
    ;;    perltidyrc files use conf-unix-mode regardless of selected Perl mode
    (pel-set-auto-mode conf-unix-mode for:
                       "/.perltidyrc"   ; the ~/.perltidyrc is often used
                       "perltidyrc"     ; or placed elsewhere as regular file.
                       )
    (let ((selected-perl-mode (if pel-perl-mode 'cperl-mode 'perl-mode)))
      (add-to-list 'auto-mode-alist (cons "\\.tdy\\'" selected-perl-mode))
      (add-to-list 'auto-mode-alist (cons pel-perl-fext-regex selected-perl-mode)))

    ;; 3- Speedbar support for Perl
    (when pel-use-speedbar
      (pel-add-speedbar-extension pel-perl-fext-regex))

    ;; 4- Buffer keymap for Perl
    ;;    Key prefixes are shared by both perl-mode and cperl-mode.
    (define-pel-global-prefix pel:for-perl   (kbd "<f11> SPC P"))
    (define-pel-global-prefix pel:perl-skel  (kbd "<f11> SPC P <f12>"))
    (define-pel-global-prefix pel:perl-setup (kbd "<f11> SPC P <f4>"))

    (define-key pel:for-perl (kbd "<up>")   'beginning-of-defun)
    (define-key pel:for-perl (kbd "<down>") 'end-of-defun)
    (define-key pel:for-perl "c"            'pel-perl-critic)

    ;; 5- Optional Perl REPL (applies regardless of perl-mode vs cperl-mode)
    (when pel-use-perl-repl
      (pel-install-github-file "pierre-rouleau/perl-repl-el/master"
                               "perl-repl.el")
      (pel-autoload "perl-repl" for: perl-repl)
      (define-key pel:for-perl "z" 'perl-repl))

    ;; ----------------
    when-buffer-opens:
    ;; Activate perl-mode buffer setup
    (pel--install-generic-skel pel:perl-skel
                               '(pel-pkg-generic-code-style
                                 pel-pkg-for-perl-general)
                               "perl")
    (pel--perl-activate-file-search)
    ;; For Perl, a single set of user-options are defined; use those explicitly.
    (pel-setq-local-unless-filevar tab-width
                                   pel-general-perl-indent-level)
    (pel-setq-local-unless-filevar indent-tabs-mode
                                   pel-perl-use-tabs)
    (when (boundp 'perl-indent-level)
      (pel-setq-local-unless-filevar perl-indent-level
                                     pel-general-perl-indent-level))
    (setq-local pel-perl-man-section "3pm"))

  ;; --
  ;; 2) Configure cperl-mode.
  ;;    Only when pel-perl-mode is set; cperl-mode is preferred over perl-mode.
  (when pel-perl-mode
    ;; Force cperl-mode even when a file-local variable explicitly requests perl-mode.
    (defalias 'perl-mode 'cperl-mode)
    ;; Remove all perl-mode entries from mode lists and replace with cperl-mode.
    (setq auto-mode-alist (rassq-delete-all 'perl-mode auto-mode-alist))
    (setq interpreter-mode-alist
          (rassq-delete-all 'perl-mode interpreter-mode-alist))
    (add-to-list 'interpreter-mode-alist '("\\(mini\\)?perl5?" . cperl-mode))

    (defvar pel-cperl-man-section) ; prevent byte-compiler warning in Emacs 26
    (pel-setup-major-mode cperl :no-ts
      ;; features: auto-derived as cperl-mode (:no-ts + target cperl)
      key-prefix: pel:for-perl
      ;; ----------------
      at-init:
      ;; 1- Optionally install upstream cperl-mode from HaraldJoerg/cperl-mode.
      ;;    Limitation: once HaraldJoerg files are installed in utils, the only
      ;;    way to revert to the built-in cperl-mode is to delete them manually.
      ;;    - cperl-mode.el from upstream branch: latest features/fixes not yet
      ;;      merged into Emacs distributed cperl-mode.
      ;;    - perl-tidy-ediff from master branch: not yet in official Emacs.
      (when (eq pel-perl-mode 'HaraldJoerg/cperl-mode)
        (pel-install-github-file "HaraldJoerg/cperl-mode/upstream" "cperl-mode.el")
        (pel-install-github-file "HaraldJoerg/cperl-mode/master" "perl-tidy-ediff.el")
        (pel-autoload-file perl-tidy-ediff for:
                           perl-tidy-ediff
                           perl-tidy-ediff-region
                           perl-tidy-ediff-sub)
        (define-key pel:for-perl "T"  'pel-perl-tidy-ediff)
        (define-key pel:for-perl "t"  'perl-tidy-ediff-sub))

      ;; 2- Optionally enhance iedit-mode for cperl-mode.
      (when pel-use-iedit
        (declare-function pel-iedit-enhance-cperl "pel-iedit-modes-support" ()))

      ;; 3- Optionally install Perl live-coding support.
      (when pel-use-perl-live-coding
        (pel-install-github-files "pierre-rouleau/perl-live/master"
                                  '("perl-live.el" "perl-live.pl"))
        (pel-autoload "perl-live" for: perl-live-eval
                      perl-live-eval-region
                      perl-live-eval-line
                      perl-live-eval-region-or-line
                      perl-live-eval-sexp
                      perl-live-run)
        (define-key pel:for-perl "l"  'pel-perl-live-run))

      ;; 4- cperl-mode specific key bindings
      (define-key pel:perl-setup "."        'pel-perl-show-source-directories)
      (define-key pel:perl-setup "?"        'pel-perl-show-status)
      (define-key pel:perl-setup "s"        'pel-perl-show-style)
      (define-key pel:perl-setup (kbd "C-i") 'pel-perl-set-style)

      (define-key pel:for-perl "H"          'cperl-perldoc-at-point)
      (define-key pel:for-perl "h"          'cperl-perldoc)
      (define-key pel:for-perl "|"          'cperl-lineup)

      ;; ----------------
      after-feature-load:
      ;; Install iedit enhancement hook after cperl-mode feature has loaded.
      (when pel-use-iedit
        (pel-soft-require-or-warn pel-iedit-modes-support
          (add-hook 'cperl-mode-hook #'pel-iedit-enhance-cperl)))

      ;; ----------------
      when-buffer-opens:
      ;; Activate cperl-mode buffer setup
      (pel--install-generic-skel pel:perl-skel
                                 '(pel-pkg-generic-code-style
                                   pel-pkg-for-perl-general)
                                 "perl")
      (pel--perl-activate-file-search)
      (pel-setq-local-unless-filevar tab-width
                                     pel-general-perl-indent-level)
      (pel-setq-local-unless-filevar indent-tabs-mode
                                     pel-cperl-use-tabs)
      (when (boundp 'cperl-indent-level)
        (pel-setq-local-unless-filevar cperl-indent-level
                                       pel-general-perl-indent-level))
      (setq-local pel-cperl-man-section "3pm")
      ;; Control whitespace display in cperl-mode
      (when pel-cperl-show-trailing-whitespace-normally
        (when (boundp 'cperl-invalid-face)
          (setq-local cperl-invalid-face nil))
        (setq-local show-trailing-whitespace t)))))

;; ---------------------------------------------------------------------------
;;** Pike Programming Language Support
;;   ---------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC C-p`` :
(when pel-use-pike
  ;; Pike support is built-in Emacs: it uses cc-mode
  (pel-setup-major-mode pike :no-ts
    features: cc-mode
    ;; ----------------
    at-init:
    (when pel-use-speedbar (pel-add-speedbar-extension '(".pike" ".pmod")))

    (define-pel-global-prefix pel:for-pike   (kbd "<f11> SPC C-p"))
    (define-pel-global-prefix pel:pike-setup (kbd "<f11> SPC C-p <f4>"))
    (define-pel-global-prefix pel:pike-guess (kbd "<f11> SPC C-p <f4> g"))
    (define-pel-global-prefix pel:for-pike-preproc (kbd "<f11> SPC C-p #"))
    (define-pel-global-prefix pel:pike-skel  (kbd "<f11> SPC C-p <f12>"))

    ;; ----------------
    after-feature-load:
    (pel--map-cc-for pel:for-pike
                     pel:pike-setup
                     pel:pike-guess
                     pel:for-pike-preproc)

    ;; ----------------
    when-buffer-opens:
    (when (boundp 'pike-mode-map)
      (define-key pike-mode-map (kbd "M-;") 'pel-c-comment-dwim))
    ;; activate skeletons
    (pel--install-generic-skel pel:pike-skel 'pel-pkg-for-pike "pike")

    ;; Configure the CC Mode style for Pike from PEL custom variables
    ;; 1) set the style: it identifies everything
    (pel--set-cc-style 'pike-mode pel-pike-bracket-style pel-pike-newline-mode)
    ;; 2) apply modifications requested by PEL user options.
    ;;    set variables only available in a CC mode with PEL
    ;;     user-options unless the file-variable sets it.
    (unless (assoc 'c-basic-offset file-local-variables-alist)
      (pel-setq-local c-basic-offset pel-pike-indent-width))
    ;; 3) set fill-column to PEL specified Pike's default if specified
    (when pel-pike-fill-column
      (setq-local fill-column pel-pike-fill-column))
    ;; 4) Set default auto-newline mode as identified by PEL user option
    (c-toggle-auto-newline (pel-mode-toggle-arg pel-cc-auto-newline))
    ;; 5) Configure M-( to put parentheses after a function name.
    (set (make-local-variable 'parens-require-spaces) nil)
    ;; 6) activate mode specific sub-key prefixes in <f12> and <M-f12>
    (pel-local-set-f12-M-f12 'pel:for-pike-preproc "#")
    ;; 7) Install language-specific skeletons
    ;; [:todo 2025-03-14, by Pierre Rouleau: Add skeletons for Pike]
    ;; (pel--install-c-skel pel:c-skel)
    ;; 8) extra setup
    (pel--setup-for-cc)
    (setq-local pel-indentation-width-control-variables
                '(pel-pike-indent-width c-basic-offset))
    (setq-local pel-indentation-other-control-variables
                '(c-syntactic-indentation))
    ;; - Add imenu support
    (declare-function pel-pike-set-imenu "pel-pike")
    (pel-pike-set-imenu)))

;; ---------------------------------------------------------------------------
;;** Python Programming Language Support
;;   -----------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC p`` :

;; ⚠️  I recommend that you stay away from the external package python-mode.el
;;    as much as possible.
;;    - Support for `pel-use-external-python-mode' was removed because once it
;;      is once it is loaded, it conflicts with Emacs built-in python.el.

(when pel-use-python
  (pel-setup-major-mode python :same-for-ts
    features: (python python-ts-mode)

    at-init:
    (when pel-use-elpy
      (pel-ensure-package-elpa elpy from: melpa))
    ;; TODO control start of elpy

    ;; Normally, (python-shell-prompt-detect) should evaluate to
    ;; (">>> " "... " "") for Python shell to work properly.
    ;; Under Windows, that is currently not the
    ;; case for my system (but also others as described by
    ;;  https://github.com/jorgenschaefer/elpy/issues/733)
    ;; I investigated and a work-around is to set python-shell-unbuffered to nil.
    ;; So I attempt to do this here to see if that works when launching emacs.
    ;;
    ;; There is another, remaining problem: the "native" python completion does
    ;; not work on Windows because of its lack of proper PTY (pseudo terminal).
    ;; Therefore, in Windows, "python" should be added to the list bound to
    ;; python-shell-completion-native-disabled-interpreters.
    ;;
    ;; The code below does both for Windows.
    (when pel-system-is-windows-p
      (defvar python-shell-unbuffered)
      (defvar python-shell-completion-native-disabled-interpreters)
      (setq python-shell-unbuffered nil)
      (if (boundp 'python-shell-completion-native-disabled-interpreters)
          (add-to-list
           'python-shell-completion-native-disabled-interpreters "python")
        (setq python-shell-completion-native-disabled-interpreters '("python"))))

    ;;
    (define-pel-global-prefix pel:for-python       (kbd "<f11> SPC p"))
    (define-pel-global-prefix pel:python-highlight (kbd "<f11> SPC p h"))
    (define-pel-global-prefix pel:python-skel      (kbd "<f11> SPC p <f12>"))
    (define-key pel:for-python    "."        'pel-find-thing-at-point)
    (define-key pel:for-python    "z"        'run-python)
    (define-key pel:for-python (kbd "M-p")  #'superword-mode)
    ;; activate skeletons
    ;;
    (when pel-use-plantuml
      (define-key pel:for-python    "u"      'pel-render-commented-plantuml))
    (define-key pel:python-highlight "("  #'show-paren-mode)
    (when pel-use-rainbow-delimiters
      (define-key pel:python-highlight ")" 'rainbow-delimiters-mode))

    ;; lpy-mode: lispy-style modal editing for Python.
    (when pel-use-lpy
      (pel-autoload-file pel-lispy for: pel-lpy-mode)
      (define-key pel:for-python (kbd "M-L") 'pel-lpy-mode)
      (define-key pel:for-python "1"         'lispy-describe-inline)
      (define-key pel:for-python "2"         'lispy-arglist-inline))

    when-buffer-opens:
    ;; Activate skeletons
    (pel--install-generic-skel pel:python-skel 'pel-pkg-for-python "python")
    (when (boundp 'python-indent-offset)
      (setq-local python-indent-offset pel-python-indent-width))
    (when (boundp 'py-indent-offset)
      (setq-local py-indent-offset pel-python-indent-width))
    (when (and pel-use-indent-tools
               (eq pel-indent-tools-key-bound 'python)
               (require 'indent-tools nil 'noerror)
               (boundp 'indent-tools-keymap-prefix))
      (when (boundp 'python-mode-map)
        (define-key python-mode-map indent-tools-keymap-prefix
                    'indent-tools-hydra/body))
      (when (boundp 'python-ts-mode-map)
        (define-key python-ts-mode-map indent-tools-keymap-prefix
                    'indent-tools-hydra/body)))))

;; (use-package jedi
;;   :ensure t
;;   :init
;;   (add-hook 'python-mode-hook #'jedi:setup)
;;   (add-hook 'python-mode-hook #'jedi:ac-setup))

;; NOTE: Jedi requires the installation of the backend server with
;; M-x jedi:install-server
;;
;; For this to work, virtualenv must be present!!
;; inside /usr/local/bin/virtualenv

;; ---------------------------------------------------------------------------
;;** Rebol programming language
;;   --------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC 9`` : Rebol
(when pel-use-rebol
  (pel-setup-major-mode rebol :no-ts
    at-init:
    ;; 1- Install required packages for Rebol
    (pel-install-file "https://www.rebol.com/tools/rebol.el" "rebol.el")
    (pel-autoload-file rebol for: rebol-mode)

    ;; 2- Associate files with Rebol mode
    (pel-set-auto-mode rebol-mode for: ".reb" )
    ;; the .r extension clashes with the R language .r, place it at the end.
    (pel-set-auto-mode rebol-mode for-end: ".r")

    ;; 3- Speedbar support for Rebol
    (when pel-use-speedbar
      (pel-add-speedbar-extension '(".r" ".reb")))

    ;; 4- Define Buffer keymap for Rebol
    (define-pel-global-prefix pel:for-rebol (kbd "<f11> SPC 9"))
    (define-key pel:for-rebol "?" 'pel-mode-setup-info)))

;; ---------------------------------------------------------------------------
;;** REXX Programming Language Support
;;   ---------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC R`` :
(when pel-use-rexx
  (pel-setup-major-mode rexx :no-ts
    at-init:
    ;; Download and byte-compile rexx-mode if not already present.
    ;; See home page: https://github.com/emacsattic/rexx-mode
    ;; Do it after compiling pel_keys.el, when pel-init load pel_keys.
    (pel-install-github-files "pierre-rouleau/rexx-mode/master"
                              '("rexx-mode.el"
                                "rexx-debug.el"))
    (pel-autoload-file rexx-mode for:
                       rexx-mode
                       rexx-goto-next-procedure
                       rexx-goto-previous-procedure)
    ;; set the file extensions
    (pel-set-auto-mode rexx-mode for:
                       ".rex"
                       ".rexx"
                       ".elx"
                       ".ncomm"
                       ".cpr")

    ;; Set the mode specific key prefix
    (define-pel-global-prefix pel:for-rexx (kbd "<f11> SPC R"))
    (define-key pel:for-rexx (kbd "<down>") 'rexx-goto-next-procedure)
    (define-key pel:for-rexx (kbd "<up>")   'rexx-goto-previous-procedure)))

;; ---------------------------------------------------------------------------
;;** Ruby Programming Language Support
;;   ---------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC U`` :
(when pel-use-ruby
  (pel-setup-major-mode ruby :same-for-ts
    at-init:
    ;; 1- Install required packages for Ruby
    ;;    - ruby-mode and ruby-ts-mode are built-in Emacs

    ;; 2- Associate files with Ruby mode dispatcher
    (add-to-list 'auto-mode-alist
                 (cons (purecopy (concat "\\(?:\\.\\(?:"
                                         "rbw?\\|ru\\|rake\\|thor\\|axlsx"
                                         "\\|jbuilder\\|rabl\\|gemspec\\|podspec"
                                         "\\)"
                                         "\\|/"
                                         "\\(?:Gem\\|Rake\\|Cap\\|Thor"
                                         "\\|Puppet\\|Berks\\|Brew\\|Fast"
                                         "\\|Vagrant\\|Guard\\|Pod\\)file"
                                         "\\)\\'"))
                       'pel-ruby-mode))

    ;; 3- Speedbar support for Ruby
    (when pel-use-speedbar
      (pel-add-speedbar-extension '(".rb"
                                    ".arb"
                                    ".erb"
                                    ".rake"
                                    ".rdoc")))

    ;; 4- Buffer keymap for Ruby
    (define-pel-global-prefix pel:for-ruby (kbd "<f11> SPC U"))
    (define-pel-global-prefix pel:ruby-skel (kbd "<f11> SPC U <f12>"))
    (define-key pel:for-ruby "?" 'pel-ruby-setup-info)

    when-buffer-opens:
    ;; 6- Activate Ruby setup.
    ;; activate skeletons
    (pel--install-generic-skel pel:ruby-skel 'pel-pkg-for-ruby "ruby")
    ;; Ensure consistency among indentation user-options
    (when (boundp 'ruby-indent-level)
      (setq-local ruby-indent-level pel-ruby-indent-width))))

;; ---------------------------------------------------------------------------
;;** Rust Programming Language Support
;;   ---------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC r`` :
(when pel-use-rust
  (pel-setup-major-mode rust :same-for-ts
    ;; ----------------
    at-init:
    ;; 1- Install required packages for Rust
    ;;      [:todo 2025-10-13, by Pierre Rouleau: better integrate rustic if
    ;;                         still needed, otherwise remove it from PEL.
    ;;                         Currently not integrated.]
    (when pel-use-rust-mode
      ;; Important rust-mode user-options:
      ;; - rust-format-on-save
      (pel-ensure-package-elpa rust-mode from: melpa)
      (pel-autoload-file rust-mode for: rust-mode))
    (when pel-use-rustic
      (pel-ensure-package-elpa rustic from: melpa)
      (pel-autoload-file rustic for: rustic))
    (when pel-use-cargo
      (pel-ensure-package-elpa cargo from: melpa)
      (pel-autoload-file cargo for: cargo-minor-mode))
    (when pel-use-emacs-racer
      (pel-ensure-package-elpa racer from: melpa)
      (pel-autoload-file racer for: racer-mode))
    ;; flycheck with rust-mode
    (when (and pel-use-rust-mode
               pel-use-flycheck-rust)
      (pel-ensure-package-elpa flycheck-rust from: melpa)
      (declare-function flycheck-rust-setup "flycheck-rust")
      (pel-eval-after-load flycheck
        (pel-soft-require-or-warn flycheck-rust)))

    ;; 2- Associate files with Rust major mode dispatcher
    (pel-set-auto-mode pel-rust-mode for: ".rs" )

    ;; 3- Speedbar support for Rust
    (when pel-use-speedbar (pel-add-speedbar-extension ".rs"))

    ;; 4- Rust buffer keymap
    (define-pel-global-prefix pel:for-rust (kbd "<f11> SPC r"))
    (define-key pel:for-rust "?" 'pel-rust-setup-info)
    (define-key pel:for-rust "c" 'rust-run)
    (define-key pel:for-rust "d" 'rust-dbg-wrap-or-unwrap)
    (define-key pel:for-rust "l" 'rust-run-clippy)

    ;; 5- Schedule major mode configuration
    ;; [:todo 2025-10-08, by Pierre Rouleau: check if the following is needed]
    ;; (when pel-use-cargo
    ;;   (cond
    ;;    ((boundp 'rust-mode-map)
    ;;     (define-key rust-mode-map
    ;;                 (kbd "TAB") 'company-indent-or-complete-common))
    ;;    ((boundp 'rust-ts-mode-map)
    ;;     (define-key rust-ts-mode-map
    ;;                 (kbd "TAB") 'company-indent-or-complete-common))
    ;;    (t (display-warning 'pel-use-rust
    ;;                        "Unbound rust-mode-map or rust-ts-mode-map!"
    ;;                        :error))))

    ;; - 6 Schedule minor mode configuration
    (when pel-use-cargo
      (add-hook 'rust-mode-hook #'cargo-minor-mode)
      (add-hook 'rust-ts-mode-hook #'cargo-minor-mode))
    (when pel-use-emacs-racer
      (add-hook 'rust-mode-hook #'racer-mode)
      (add-hook 'rust-ts-mode-hook #'racer-mode)
      (add-hook 'racer-mode-hook #'eldoc-mode)
      (when pel-use-company
        (add-hook 'racer-mode-hook #'company-mode)))

    ;; ----------------
    when-buffer-opens:
    (when (and pel-use-rust-mode
               pel-use-flycheck-rust)
      (flycheck-rust-setup))))

;; ---------------------------------------------------------------------------
;;** Seed7 Programming Language Support
;;   ---------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC 7`` :
(when pel-use-seed7
  (pel-setup-major-mode seed7 :no-ts
    at-init:
    (pel-install-github-files "pierre-rouleau/seed7-mode/master"
                              '("seed7-mode.el"
                                "tools/s7xref.sd7"))

    (pel-autoload-file seed7-mode for: seed7-mode)

    (pel-set-auto-mode seed7-mode for:
                       ".sd7"
                       ".s7i")

    (define-pel-global-prefix pel:for-seed7  (kbd "<f11> SPC 7"))
    (define-key pel:for-seed7 "c" 'seed7-compile)
    (define-key pel:for-seed7 (kbd "<up>")   'seed7-to-block-backward)
    (define-key pel:for-seed7 (kbd "<down>") 'seed7-to-block-forward)

    when-buffer-opens:
    (setq-local pel-indentation-width-control-variables 'seed7-indent-width)
    (setq-local pel-tab-width-control-variables         'seed7-indent-width)
    (when (boundp 'seed7-mode-map)
      (let ((map seed7-mode-map))
        (define-key map (kbd "<f6> <up>")    'seed7-beg-of-defun)
        (define-key map (kbd "<f6> <down>")  'seed7-end-of-defun)
        (define-key map (kbd "<f6> <right>") 'seed7-beg-of-next-defun)))))

;; ---------------------------------------------------------------------------
;;** Shen Programming Language Support
;;   ---------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC $`` :
(when pel-use-shen
  (pel-setup-major-mode shen :no-ts
    at-init:
    (pel-install-github-files "pierre-rouleau/shen-mode/master"
                              '("shen-mode.el"
                                "inf-shen.el"))
    (pel-autoload-file shen-mode for:
                       shen-mode
                       shen-mode-beginning-of-next-def
                       shen-mode-beginning-of-previous-def
                       shen-mode-to-name-of-next-def
                       shen-mode-to-name-of-previous-def)

    ;; Shen source code files
    (pel-set-auto-mode shen-mode for: ".shen")
    ;; KLambda: the minimal lisp-like intermediate language that Shen compiles
    ;; to before targeting a host runtime
    (pel-set-auto-mode lisp-mode for: ".kl")

    (define-pel-global-prefix pel:for-shen (kbd "<f11> SPC $"))

    (pel--lisp-languages-map-for pel:for-shen)

    ;; Override the Lisp defun searches with Shen define searches.
    (define-key pel:for-shen (kbd "<M-down>")
                'shen-mode-beginning-of-next-def)
    (define-key pel:for-shen (kbd "<M-up>")
                'shen-mode-beginning-of-previous-def)
    (define-key pel:for-shen (kbd "<C-M-down>")
                'shen-mode-to-name-of-next-def)
    (define-key pel:for-shen (kbd "<C-M-up>")
                'shen-mode-to-name-of-previous-def)

    after-feature-load:
    (condition-case err
        (load-library "inf-shen")
      (error
       (display-warning
        'pel-use-shen
        (format "Could not load inf-shen: %s" (error-message-string err))
        :warning)))


    when-buffer-opens:
    (setq-local imenu-case-fold-search nil)
    (setq-local imenu-generic-expression
                '(("Functions" "^[ \t]*(define[ \t\r\n]+\\([^ \t\r\n()]+\\)" 1)
                  ("Macros"    "^[ \t]*(defmacro[ \t\r\n]+\\([^ \t\r\n()]+\\)" 1)
                  ("Prolog"    "^[ \t]*(defprolog[ \t\r\n]+\\([^ \t\r\n()]+\\)" 1)
                  ("Grammars"  "^[ \t]*(defcc[ \t\r\n]+\\([^ \t\r\n()]+\\)" 1)
                  ("Datatypes" "^[ \t]*(datatype[ \t\r\n]+\\([^ \t\r\n()]+\\)" 1))))

  (declare-function pel--shen-reset-needed-p "pel-shen" ())
  (when (and pel-use-shen-elisp
             (not (pel--shen-reset-needed-p)))
    (pel-install-github-files "pierre-rouleau/shen-elisp/master"
                              '("shen-elisp-primitives.el"
                                "shen-elisp.el"
                                "shen-elisp-ffi.el"
                                "shen-elisp-overlays.el"
                                "shen-elisp-repl.el"
                                "shen-elisp-batch.el"))
    (pel-autoload-file shen-elisp-repl for: shen/repl)))

;; ---------------------------------------------------------------------------
;;** Smalltalk  Programming Language Support
;;   ---------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC :`` :
;; Experimental 🚧
(when pel-use-smalltalk
  (pel-setup-major-mode smalltalk :no-ts
    at-init:
    (pel-ensure-package-elpa smalltalk-mode from: gnu)
    (define-pel-global-prefix pel:for-smalltalk  (kbd "<f11> SPC :"))))

;; ---------------------------------------------------------------------------
;;** Swift  Programming Language Support
;;   -----------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC s`` :
;; Experimental 🚧
(when pel-use-swift
  (pel-setup-major-mode swift :no-ts
    at-init:
    (pel-ensure-package-elpa swift-mode from: melpa)
    (when pel-use-tree-sitter
      (pel-ensure-package-elpa swift-ts-mode from: melpa))

    (define-pel-global-prefix pel:for-swift  (kbd "<f11> SPC s"))))

;; ---------------------------------------------------------------------------
;;** Scheme Family Programming Language Support
;;   ------------------------------------------
;; IMPORTANT:
;; From Emacs implementation point of view Scheme is a language family that
;; includes the following Scheme dialects:
;;                                         - Chez Scheme
;;                                         - Chicken Scheme
;;                                         - Gambit Scheme
;;                                         - Gerbil Scheme
;;                                         - Guile Scheme
;;                                         - Racket Scheme
;;                                         - Scsh Scheme
;; When any of these languages are activated by their corresponding PEL user
;; option, then the pel-use-scheme user-option is also forced on by the logic
;; at the end of pel--option.el.  These activate the ability to activate other
;; packages that can be used with the Scheme dialects.
;;
;; The scheme-mode and its file associations are supported by Emacs. That also
;; supports the Scheme dialects.  If the PEL user-option for the Scheme
;; dialect is not activated but pel-use-scheme is activated, then only the
;; default support provided by Emacs is available for that dialect.
;;
;; To ensure that the explicit Scheme dialect mode is associated with the
;; files, then the logic for the Scheme dialects is done *after* the logic for
;; default Scheme.

(when pel-use-scheme
  (declare-function pel--set-scheme-repl "pel_keys")

  ;; Install requested Scheme Family options

  ;; Scheme Geiser IDE
  (when pel-use-geiser
    (pel-ensure-package-elpa geiser from: melpa)
    (pel-autoload-file geiser for:
                       geiser
                       geiser-mode)
    ;; Geiser extensions
    (when pel-use-macrostep-geiser
      ;; (pel-ensure-package-elpa macrostep-geiser from: melpa)
      ;; This has a bug for supporting Emacs prior to Emacs 27.  I submitted a
      ;; fix: https://github.com/nbfalcon/macrostep-geiser/pull/1
      ;; Using my implementation until author integrates my fix.
      ;; TODO: change to melpa above once my fix is integrated?
      (pel-install-github-file "pierre-rouleau/macrostep-geiser/master"
                               "macrostep-geiser.el")
      (pel-autoload-file macrostep-geiser for:
                         macrostep-geiser-setup)
      ;;
      (pel-eval-after-load geiser-mode
        (if (and (require 'macrostep-geiser nil 'noerror)
                 (fboundp 'macrostep-geiser-setup))
            (add-hook 'geiser-mode-hook #'macrostep-geiser-setup)
          (display-warning 'pel-use-macrostep-geiser
                           "Can't load macrostep-geiser" :error)))
      (pel-eval-after-load geiser-repl
        (if (and (require 'macrostep-geiser nil 'noerror)
                 (fboundp 'macrostep-geiser-setup))
            (add-hook 'geiser-repl-mode-hook #'macrostep-geiser-setup)
          (display-warning 'pel-use-macrostep-geiser
                           "Can't load macrostep-geiser" :error))))
    (when pel-use-ac-geiser
      (pel-ensure-package-elpa ac-geiser from: melpa)
      (declare-function ac-geiser-setup "ac-geiser")
      (add-hook 'geiser-mode-hook #'ac-geiser-setup)
      (add-hook 'geiser-repl-mode-hook #'ac-geiser-setup)
      (pel-eval-after-load auto-complete
        (if (and (require 'geiser nil 'noerror)
                 (fboundp 'geiser-repl-mode)
                 (boundp 'ac-modes))
            (add-to-list 'ac-modes (function geiser-repl-mode))
          (display-warning 'pel-use-ac-geiser
                           (format "\
Can't load ac-geiser: geiser-repl-mode: %S"
                                   (if (fboundp 'geiser-repl-mode)
                                       "bound"
                                     "not bound!"))
                           :error))))
    ;; Geiser Scheme implementation extensions
    (when pel-use-geiser-chez
      (pel-ensure-package-elpa geiser-chez from: melpa)
      (with-eval-after-load 'geiser-mode
        (pel-soft-require-or-warn geiser-chez)))

    (when pel-use-geiser-chibi
      (pel-ensure-package-elpa geiser-chibi from: melpa)
      (with-eval-after-load 'geiser-mode
        (pel-soft-require-or-warn geiser-chibi)))

    (when pel-use-geiser-chicken
      (pel-ensure-package-elpa geiser-chicken from: melpa)
      (with-eval-after-load 'geiser-mode
        (pel-soft-require-or-warn geiser-chicken)))

    (when pel-use-geiser-gambit
      (pel-ensure-package-elpa geiser-gambit from: melpa)
      (with-eval-after-load 'geiser-mode
        (pel-soft-require-or-warn geiser-gambit)))

    (when pel-use-geiser-guile
      (pel-ensure-package-elpa geiser-guile from: melpa)
      (with-eval-after-load 'geiser-mode
        (pel-soft-require-or-warn geiser-guile)))

    (when pel-use-geiser-mit
      (pel-ensure-package-elpa geiser-mit from: melpa)
      (with-eval-after-load 'geiser-mode
        (pel-soft-require-or-warn geiser-mit)))

    (when pel-use-geiser-racket
      (pel-ensure-package-elpa geiser-racket from: melpa)
      (with-eval-after-load 'geiser-mode
        (pel-soft-require-or-warn geiser-racket))))

  ;; - Quack Scheme Editing Package
  (when pel-use-quack
    ;; I have fixed byte-compiler warnings in quack in a fork of emacsmirror/quack
    ;; Since that repo is read-only I contacted the author and wait for his reply.
    ;; In the mean time, I use my fork.
    (pel-install-github-file "pierre-rouleau/quack/master" "quack.el")
    (pel-autoload-file quack for:
                       quack-kill-current-buffer
                       quack-uncomment-region
                       quack-backward-sexp
                       quack-browse-quack-web-page
                       quack-w3m-browse-url-other-window
                       quack-about
                       quack-dired-pltcollect
                       quack-find-file
                       quack-newline
                       quack-insert-closing-paren
                       quack-insert-closing-bracket
                       quack-insert-opening-paren
                       quack-insert-opening-bracket
                       quack-toggle-lambda
                       quack-tidy-buffer
                       quack-update-srfi-index
                       quack-view-srfi
                       quack-view-manual
                       quack-view-keyword-docs
                       quack-customize
                       quack-set-other-default-program
                       quack-pltfile-mode
                       quack-pltfile-raw
                       quack-pltfile-quit))

  ;; - Scheme Language Variants/Implementations
  ;; ------------------
  ;; - Function Keys - <f11> - Prefix ``<f11> SPC C-s C-s`` : Scheme
  (pel-setup-major-mode scheme :no-ts
    features: scheme
    at-init:
    (define-pel-global-prefix pel:for-scheme (kbd "<f11> SPC C-s C-s"))
    (pel--lisp-languages-map-for pel:for-scheme)

    ;; On macOS, support the Apple Sandbox Profile Language (SBPL) files
    ;; This was originally called Seatbelt.
    ;; It's best to not use Geiser to scan these files because Geiser will
    ;; pick up an implementation based on the content of the file; forms will
    ;; force one implementation, otehr forms will force others.

    (when pel-system-is-macos-p
      ;; Use a Scheme mode without Geiser (which would prompt for implementation)
      (pel-set-auto-mode pel-scheme-sbpl-mode for: ".sb")))

  ;; ------------------
  ;; - Function Keys - <f11> - Prefix ``<f11> SPC C-s C-z`` : Chez
  (when pel-use-chez
    (pel-setup-major-mode chez :no-ts
      at-init:
      (define-pel-global-prefix pel:for-chez (kbd "<f11> SPC C-s C-z"))
      (pel--lisp-languages-map-for pel:for-chez)
      (define-key pel:for-chez "z"         'pel-chez-repl)
      (define-key pel:for-chez (kbd "C-l") 'pel-clear-scheme-repl-buffer)))

  ;; ------------------
  ;; - Function Keys - <f11> - Prefix ``<f11> SPC C-s C-i`` : Chibi
  (when pel-use-chibi
    (pel-setup-major-mode chibi :no-ts
      at-init:
      (define-pel-global-prefix pel:for-chibi (kbd "<f11> SPC C-s C-i"))
      (pel--lisp-languages-map-for pel:for-chibi)
      (define-key pel:for-chibi "z"         'pel-chibi-repl)
      (define-key pel:for-chibi (kbd "C-l") 'pel-clear-scheme-repl-buffer)))

  ;; ------------------
  ;; - Function Keys - <f11> - Prefix ``<f11> SPC C-s C-k`` : Chicken
  (when pel-use-chicken
    (pel-setup-major-mode chicken :no-ts
      at-init:
      (define-pel-global-prefix pel:for-chicken (kbd "<f11> SPC C-s C-k"))
      (pel--lisp-languages-map-for pel:for-chicken)
      (define-key pel:for-chicken "z"         'pel-chicken-repl)
      (define-key pel:for-chicken (kbd "C-l") 'pel-clear-scheme-repl-buffer)))

  ;; ------------------
  ;; - Function Keys - <f11> - Prefix ``<f11> SPC C-s C-b`` : Gambit
  ;; Note: PEL ensures that pel-use-gambit is set when pel-use-gerbil is set.
  (when pel-use-gambit
    (pel-setup-major-mode gambit :no-ts
      at-init:
      (pel-install-github-file "pierre-rouleau/gambit/master/misc/" "gambit.el")
      (pel-autoload-file gambit for: gambit-mode gambit-inferior-mode)

      (define-pel-global-prefix pel:for-gambit (kbd "<f11> SPC C-s C-b"))
      (pel--lisp-languages-map-for pel:for-gambit)
      (define-key pel:for-gambit "z" 'pel-gambit-repl)
      (define-key pel:for-gambit (kbd "C-l") 'pel-clear-scheme-repl-buffer)

      when-buffer-opens:
      ;; Inside Gambit mode, ensure that the Scheme REPL is the Gambit REPL
      ;; unless Gerbil is also used; in that case it's done by Gerbil code below..
      (unless pel-use-gerbil
        (pel--set-scheme-repl pel-gambit-repl))))

  ;; ------------------
  ;; - Function Keys - <f11> - Prefix ``<f11> SPC C-s C-e`` : Gerbil
  ;; IMPORTANT: this code must be located AFTER the code that supports Gambit.
  (when pel-use-gerbil
    (pel-setup-major-mode gerbil :no-ts
      at-init:
      (pel-install-github-file "vyzo/gerbil/master/etc/" "gerbil-mode.el")
      (pel-autoload-file gerbil-mode for: gerbil-mode)
      ;; The pel--options code forces pel-use-gambit on when pel-use-gerbil
      ;; is on.
      (declare-function pel--gambit-inferior-mode-for-gerbil "pel-scheme")
      (add-hook 'inferior-scheme-mode-hook #'pel--gambit-inferior-mode-for-gerbil)
      ;; Gerbil files use the same file extension as Scheme: .ss
      ;; Use Emacs file variable to activate the Gerbil mode: place the following
      ;; text on the first line:  ;; -*- Gerbil -*-
      (when pel-use-speedbar
        (pel-add-speedbar-extension '("\\.ss\\'" "\\.pkg\\'")))

      (define-pel-global-prefix pel:for-gerbil (kbd "<f11> SPC C-s C-e"))
      (pel--lisp-languages-map-for pel:for-gerbil)
      (define-key pel:for-gerbil "z"         'pel-gerbil-repl)
      (define-key pel:for-gerbil (kbd "C-l") 'pel-clear-scheme-repl-buffer)

      when-buffer-opens:
      ;; Inside Gerbil mode, ensure that the Scheme REPL is the gerbil REPL.
      (pel--set-scheme-repl pel-gerbil-repl)
      ;; Visit identified TAGS files
      (pel-visit-tags pel-gerbil-base-tags)))

  ;; ------------------
  ;; - Function Keys - <f11> - Prefix ``<f11> SPC C-s C-b`` : Guile
  (when pel-use-guile
    (pel-setup-major-mode guile :no-ts
      at-init:
      (define-pel-global-prefix pel:for-guile (kbd "<f11> SPC C-s C-g"))
      (pel--lisp-languages-map-for pel:for-guile)
      (define-key pel:for-guile "z"         'pel-guile-repl)
      (define-key pel:for-guile (kbd "C-l") 'pel-clear-scheme-repl-buffer)))

  ;; ------------------
  ;; - Function Keys - <f11> - Prefix ``<f11> SPC C-s C-m`` : Mit-Scheme
  (when pel-use-mit-scheme
    (pel-setup-major-mode  mit-scheme :no-ts
      at-init:
      (define-pel-global-prefix pel:for-mit-scheme (kbd "<f11> SPC C-s C-m"))
      (pel--lisp-languages-map-for pel:for-mit-scheme)
      (define-key pel:for-mit-scheme "z"         'pel-mit-scheme-repl)
      (define-key pel:for-mit-scheme (kbd "C-l") 'pel-clear-scheme-repl-buffer)))

  ;; ------------------
  ;; - Function Keys - <f11> - Prefix ``<f11> SPC C-s C-r`` : Racket
  ;; IMPORTANT: This must be done *after* the processing of Scheme.  See note in
  ;; the Scheme section.
  (when pel-use-racket
    (pel-setup-major-mode racket :no-ts
      at-init:
      (pel-ensure-package-elpa racket-mode from: melpa)
      (pel-autoload-file racket-mode for: racket-mode)

      (define-pel-global-prefix pel:for-racket (kbd "<f11> SPC C-s C-r"))
      (pel--lisp-languages-map-for pel:for-racket)
      (define-key pel:for-racket "z"         'pel-racket-repl)
      (define-key pel:for-racket (kbd "C-l") 'pel-clear-scheme-repl-buffer)

      ;; The racket-mode is already supported via scheme-mode and the associations
      ;; are present in auto-mode-alist.  Remove them first to ensure proper support.
      (pel-delete-from-auto-mode-alist 'racket-mode)
      (eval-when-compile
        (defconst pel--racket-file-patterns
          '(".rkt"                      ; Standard Racket source file
            ".rktd"                     ; Racket Data file
            ".rktl"                     ; Racket Library/Load file
            ".zuo"                      ; Zuo Racket script files
            ".zuo.in")))
      (pel-set-auto-mode racket-mode for: pel--racket-file-patterns)
      ;; Activate Speedbar support
      (when pel-use-speedbar
        (pel-add-speedbar-for pel--racket-file-patterns))))

  ;; ------------------
  ;; - Function Keys - <f11> - Prefix ``<f11> SPC C-s C-h`` : Scsh
  (when pel-use-scsh
    (pel-setup-major-mode scsh :no-ts
      at-init:
      (define-pel-global-prefix pel:for-scsh (kbd "<f11> SPC C-s C-h"))
      (pel--lisp-languages-map-for pel:for-scsh)
      (define-key pel:for-scsh "z" 'pel-scsh-repl)
      (define-key pel:for-scsh (kbd "C-l") 'pel-clear-scheme-repl-buffer))))

;; ---------------------------------------------------------------------------
;;** Sh, Unix Shell Programming Support
;;   ----------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC Z`` :
;;   This is for shell programming support: editing shell script files.
;;   For shell/terminal commend line support, see below.
(when pel-use-sh
  ;; Shell support, the sh-mode is part of Emacs
  (pel-setup-major-mode sh :no-ts
    features: sh-script
    ;; ----------------
    at-init:
    (define-pel-global-prefix pel:for-sh (kbd "<f11> SPC Z"))
    (define-pel-global-prefix pel:sh-skel (kbd "<f11> SPC Z <f12>"))

    ;; [:todo 2026-02-19, by Pierre Rouleau: Update this logic to handle
    ;;                    Emacs > 29 where Emacs handle Flymake-Shellcheck
    ;;                    integration ]
    (cond
     ;; using flymake
     ((memq pel-use-shellcheck '(flymake-manual
                                 flymake-automatic))
      (pel-ensure-package-elpa flymake-shellcheck from: melpa)
      (when (eq pel-use-shellcheck 'flymake-automatic)
        (declare-function flymake-shellcheck-load "flymake-shellcheck")
        (add-hook 'sh-mode-hook #'flymake-shellcheck-load)))
     ;; using flycheck
     ;; - flycheck support is already extended by default.
     ;; - start it automatically if it was requested by user-option
     ((eq pel-use-shellcheck 'flycheck-automatic)
      (add-hook 'sh-mode-hook #'flycheck-mode)))

    ;; ----------------
    when-buffer-opens:
    (superword-mode 1)
    (define-key pel:for-sh "\"" 'pel-sh-double-quote-word)
    (define-key pel:for-sh "'"  'pel-sh-single-quote-word)
    (define-key pel:for-sh "`"  'pel-sh-backtick-quote-word)
    (define-key pel:for-sh "-"  'pel-toggle-accept-hyphen)
    (define-key pel:for-sh "t"  'pel-sh-add-sh-local)
    (define-key pel:for-sh (kbd "<down>")  'pel-sh-next-function)
    (define-key pel:for-sh (kbd "<up>")    'pel-sh-prev-function)
    ;; activate skeletons
    (pel--install-generic-skel pel:sh-skel 'pel-pkg-generic-code-style "sh")
    ;; Make M-<f12> same as <f12> for convenience.
    (pel-local-set-f12-M-f12 'pel:for-sh)))

;; ---------------------------------------------------------------------------
;;** SQL Programming Language Support
;;   --------------------------------
;;
;; Emacs has built-in support for SQL.
;; The following are extra packages that support SQL.

;;*** SQL - Emacs Lisp SQLite Support
(when pel-use-emacsql
  (pel-ensure-package-elpa emacsql from: melpa)
  (when pel-use-closql
    (pel-ensure-package-elpa closql from: melpa)))

;;*** SQL - Postgres support
(when pel-use-emacs-db
  (pel-ensure-package-elpa emacs-db from: melpa)
  (when pel-use-db-pg
    (pel-ensure-package-elpa db-pg from: melpa)))

(when pel-use-pg
  (pel-ensure-package-elpa pg from: melpa)
  (when pel-use-pgmacs
    (pel-quelpa-install
        (pgmacs :fetcher git
                :url "https://github.com/emarsden/pgmacs.git"))))

;; ---------------------------------------------------------------------------
;;** Tcl  Programming Language Support
;;   ---------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC t`` :
(when pel-use-tcl
  (pel-setup-major-mode tcl :no-ts
    features: tcl
    at-init:
    ;; 1- Install required packages for Tcl
    ;;   Not needed: tcl-mode is built in Emacs

    ;; 2- Associate files with Tcl mode dispatcher
    ;;   Not needed : there 's no tcl-ts-mode yet.

    ;; 3- Speedbar support for Tcl
    ;;    Already identified in speedbar.el

    ;; 4- Buffer keymap for Tcl
    (define-pel-global-prefix pel:for-tcl (kbd "<f11> SPC t"))
    (define-pel-global-prefix pel:tcl-skel (kbd "<f11> SPC t <f12>"))
    (define-key pel:for-tcl "?" 'pel-tcl-setup-info)

    ;; 5- Install optional packages for Tcl

    ;; 6- Activate Tcl Setup
    ;;    Schedule more configuration upon Tcl feature loading
    ;;
    (defvar pel-tcl-man-section)   ; prevent byte-compiler warning in Emacs 26
    when-buffer-opens:
    ;; activate skeletons
    (pel--install-generic-skel pel:tcl-skel 'pel-pkg-for-tcl "tcl")
    ;; Use the n section for tcl man pages
    (setq-local pel-tcl-man-section "n")
    ;; ensure consistency of indent control
    (when (boundp 'tcl-indent-level)
      (setq-local tcl-indent-level pel-tcl-indent-width))
    (when (boundp 'tcl-continued-indent-level)
      (setq-local tcl-continued-indent-level pel-tcl-indent-width))))

;; ---------------------------------------------------------------------------
;;** V Programming Language Support
;;   ------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC v`` :
;; Preliminary 🚧

(declare-function pel-v-cleanup-auto-mode-alist "pel-v")
(declare-function pel-v-or-verilog-mode         "pel-v")
(declare-function pel-v-cleanup-auto-mode-alist "pel-v")
(when pel-use-v
  ;; Common init setup for both implementations
  ;; V file name extension clashes with Verilog file names.
  ;; To allow both V and Verilog to coexist,
  ;;   use `pel-v-or-verilog-mode' for .v files.
  (pel-set-auto-mode pel-v-or-verilog-mode for: ".v")
  ;; The other file types are not ambiguous.
  (add-to-list 'auto-mode-alist (cons "\\.\\(vv\\|vsh\\)\\'"
                                      (if (eq pel-use-v 'v-mode)
                                          'v-mode
                                        'vlang-mode)))
  (run-at-time "3 sec" nil (function pel-v-cleanup-auto-mode-alist))

  (when pel-use-speedbar (pel-add-speedbar-extension '(".v" ".vv" ".vsh")))

  ;; The key prefix is the same for both
  (define-pel-global-prefix pel:for-v (kbd "<f11> SPC v"))
  (define-key pel:for-v "?"          'pel-v-setup-info)


  (cond
   ;; --- v-mode (recommended, from MELPA) ---
   ((eq pel-use-v 'v-mode)
    (pel-setup-major-mode v :no-ts
      at-init:
      (pel-ensure-package-elpa v-mode from: melpa)
      (pel-autoload-file v-mode for: v-mode)

      (define-key pel:for-v (kbd "C-f")  'v-format-buffer)
      (define-key pel:for-v (kbd "<f10>") 'v-menu)

      ;; Activate V setup
      when-buffer-opens:
      (pel-v-cleanup-auto-mode-alist)))

   ;; --- vlang-mode (experimental, font-lock only, from GitHub) ---
   ((eq pel-use-v 'vlang-mode)
    ;; Use the same pel-v-... user-options with vlang-mode
    (pel-setup-major-mode v :no-ts
      features: vlang-mode
      at-init:
      (pel-install-github-file "pierre-rouleau/vlang-mode/master"
                               "vlang-mode.el")
      (pel-autoload-file vlang-mode for: vlang-mode)

      ;; Activate V setup
      when-buffer-opens:
      (pel-v-cleanup-auto-mode-alist)))))

;; ---------------------------------------------------------------------------
;;** Verilog Programming Language Support
;;   ------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC V`` :

(when pel-use-verilog
  (pel-setup-major-mode verilog :same-for-ts
    at-init:
    (define-pel-global-prefix pel:for-verilog  (kbd "<f11> SPC V"))

    ;; Get the Emacs Lisp Tree sitter mode
    (when pel-use-tree-sitter
      (pel-ensure-package-elpa verilog-ts-mode from: melpa)
      ;; Once installed & loaded, use it to install its verilog grammar.
      (unless (pel-treesit-language-available-p 'systemverilog)
        (display-warning
         'pel_keys
         (format
          "\
Compatible Tree-Sitter grammar for systemverilog is not available.%s"
          (if (fboundp 'treesit-library-abi-version)
              (format "
\tABI version supported by Emacs       : [%s,%s]
\tCheck the version of systemverilog grammar available."
                      (treesit-library-abi-version :minimal)
                      (treesit-library-abi-version))
            ""))
         :warning)))
        ;; (when (fboundp 'verilog-ts-install-grammar)
        ;;   (message "Install SystemVerilog tree-sitter grammar...")
      ;;   (verilog-ts-install-grammar))

    ;; Install/use other external package when requested.
    (when pel-use-verilog-ext
      (pel-ensure-package-elpa verilog-ext from: melpa))
    (when pel-use-veri-kompass
      ;; Instead of using melpa, use my fork until my PR gets merged.
      ;; (pel-ensure-package-elpa veri-kompass from: melpa)
      (pel-install-gitlab-file "prouleau" "veri-kompass" "veri-kompass.el")
      (pel-autoload "veri-kompass" for: veri-kompass
                    veri-kompass-search-driver-at-point
                    veri-kompass-search-load-at-point
                    veri-kompass-follow-from-point
                    veri-kompass-mark-comments
                    veri-kompass-mark-code-blocks
                    veri-kompass-open-at-point
                    veri-kompass-unmark
                    veri-kompass-mark
                    veri-kompass-mark-and-jump
                    veri-kompass-go-backward
                    veri-kompass-go-up
                    veri-kompass-go-up-from-point))

    when-buffer-opens:
    ;; Activate PEL <f12> key management,
    ;; and minor modes required for Verilog files.
    ;; The verilog-ts-mode derives from verilog-mode and loads it.
    ;; Therefore we can schedule the hook when verilog-mode is loaded.
    ;; There are no reasons to use verilog-mode when the verilog-ts-mode
    ;; mode is available and working.  Therefore ensure that whenever
    ;; verilog-mode is requested, verilog-ts-mode is used.
    (when (and pel-use-verilog-ext
               (fboundp 'verilog-ext-mode))
      (verilog-ext-mode 1)
      (when (boundp 'verilog-ext-feature-list)
        (when (and (member 'template verilog-ext-feature-list)
                   pel-use-yasnippet
                   (fboundp 'yas-minor-mode))
          (yas-minor-mode 1)))
      (condition-case err
          (when (fboundp 'verilog-ext-mode-setup)
            (verilog-ext-mode-setup))
        (error (message
                "Some of verilog-ext features failed during loading.\n\
 Error: %s
 Check *Messages* buffer for more info.n\
  Fix the configuration or disable failing features!\n\
  See verilog-ext-feature-list user-option." err))))))

;; ---------------------------------------------------------------------------
;;** VHDL Programming Language Support
;;   ---------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC H`` :
;; Preliminary 🚧

(when pel-use-vhdl
  (pel-setup-major-mode vhdl :same-for-ts
    at-init:
    (when pel-use-tree-sitter
      (pel-ensure-package-elpa vhdl-ts-mode from: melpa))
    (pel-set-auto-mode vhdl-mode for: ".vhdl" ".vhd")
    (define-pel-global-prefix pel:for-vhdl  (kbd "<f11> SPC H"))))

;; ---------------------------------------------------------------------------
;;** Zig Programming Language Support
;;   --------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-z`` :

(when pel-use-zig
  (pel-setup-major-mode zig :same-for-ts
    at-init:
    ;; 1- Install required packages for Zig
    ;;    - Always install zig-mode when Zig is used.
    (pel-ensure-package-elpa zig-mode from: melpa)
    ;;    - Install zig-ts-mode when Zig and Tree-Sitter are supported
    (when pel-use-tree-sitter
      (pel-ensure-package-elpa zig-ts-mode from: melpa))

    ;; 2- Associate files with Zig mode dispatcher
    ;; 3- Speedbar support for Zig
    (eval-when-compile
      (defconst pel--zig-file-patterns
        '(".zig"
          ".zon")))
    (pel-set-auto-mode pel-zig-mode for: pel--zig-file-patterns)
    (when pel-use-speedbar
      (pel-add-speedbar-for pel--zig-file-patterns))

    ;; 4- Buffer keymap for Zig
    (define-pel-global-prefix pel:for-zig  (kbd "<f11> SPC M-z"))
    (define-key pel:for-zig "?" 'pel-zig-setup-info)

    when-buffer-opens:
    ;; 6- Activate Zig setup.
    (when (boundp 'zig-indent-offset)
      (setq-local zig-indent-offset pel-zig-indent-width))
    (when (boundp 'zig-ts-mode-indent-offset)
      (setq-local zig-ts-mode-indent-offset pel-zig-indent-width))))

;; ---------------------------------------------------------------------------
;;* All Terminal Buffer Modes Support - <f11> SPC *
;;  ===============================================
;;

;;** shell-mode Support
;;   ------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC z s`` :
;;   This is for shell/terminal support.  For editing shell script file see above.
(define-pel-global-prefix pel:for-shell     (kbd "<f11> SPC z s"))
(define-pel-global-prefix pel:for-shell-cfg (kbd "<f11> SPC z s <f4>"))

(pel-eval-after-load shell
  ;; TODO: pel-config-major-mode does not work properly with shell-mode
  ;;       so I'm putting the code manually until pel-config-major-mode
  ;;       is fixed.
  (defun pel--setup-for-shell ()
    "Activate PEL setup for shell-mode."
    (pel-local-set-f12-M-f12 'pel:for-shell)
    (define-key pel:for-shell-cfg "e" 'pel-comint-toggle-shell-echoes)
    (define-key pel:for-shell-cfg "?" 'pel-shell-show-cfg)

    (local-set-key (kbd "C-c M-o") 'pel-comint-clear-buffer-and-get-prompt)
    (define-key pel:for-shell "c" 'pel-comint-clear-buffer-and-get-prompt)
    (define-key pel:for-shell "r" 'shell-resync-dirs)
    (define-key pel:for-shell (kbd "<up>")   'pel-shell-previous-prompt)
    (define-key pel:for-shell (kbd "<down>") 'pel-shell-next-prompt)

    (pel-turn-on-local-minor-modes-in 'pel-shell-activates-minor-modes))
  (declare-function pel--setup-for-shell "pel_keys")

  (pel-check-minor-modes-in pel-shell-activates-minor-modes)
  (pel--mode-hook-maybe-call

   (function pel--setup-for-shell)
   'shell-mode 'shell-mode-hook))

;;** Telnet Support
;;   --------------
(pel-eval-after-load telnet
  (when (boundp 'telnet-mode-map)
    (define-key telnet-mode-map "\t" 'completion-at-point)))

;; ---------------------------------------------------------------------------
;;** term-mode
;;   ---------
;; - Function Keys - <f11> - Prefix ``<f11> SPC z t`` :
(define-pel-global-prefix pel:for-term (kbd "<f11> SPC z t"))
;; (define-pel-global-prefix pel:for-term-cfg (kbd "<f11> SPC z t <f4>"))

(pel-eval-after-load term
  ;; TODO: pel-config-major-mode does not work properly with term-mode
  ;;       so I'm putting the code manually until pel-config-major-mode
  ;;       is fixed.
  (defun pel--setup-for-term ()
    "Activate PEL setup for term-mode."
    (pel-local-set-f12-M-f12 'pel:for-term)
    ;; (define-key pel:for-term-cfg "?" 'pel-term-show-cfg)
    (define-key pel:for-term (kbd "<up>")   'pel-shell-previous-prompt)
    (define-key pel:for-term (kbd "<down>") 'pel-shell-next-prompt)

    (pel-turn-on-local-minor-modes-in 'pel-term-activates-minor-modes))
  (declare-function pel--setup-for-term "pel_keys")

  (pel-check-minor-modes-in pel-term-activates-minor-modes)
  (pel--mode-hook-maybe-call

   (function pel--setup-for-term)
   'term-mode 'term-mode-hook))

;; ---------------------------------------------------------------------------
;;** vterm-mode
;;   ----------
;; - Function Keys - <f11> - Prefix ``<f11> SPC z v`` :

(when pel-use-vterm
  (define-pel-global-prefix pel:for-vterm (kbd "<f11> SPC z v"))

  (when pel-vterm-supports-f12-keys
    (pel-eval-after-load vterm
      (defun pel--setup-for-vterm ()
        "Activate PEL setup for vterm-mode."
        (pel-local-set-f12-M-f12 'pel:for-vterm)

        (when pel-vterm-supports-f12-navkeys
          (define-key pel:for-vterm (kbd "<up>")   'pel-shell-previous-prompt)
          (define-key pel:for-vterm (kbd "<down>") 'pel-shell-next-prompt)))
      (declare-function pel--setup-for-vterm "pel_keys")

      (pel-check-minor-modes-in pel-term-activates-minor-modes)
      (pel--mode-hook-maybe-call

       (function pel--setup-for-vterm)
       'vterm-mode 'vterm-mode-hook))))

;; ---------------------------------------------------------------------------
;;* Data Files Support
;; ===================

;; csv-mode
(when pel-use-csv
  (pel-ensure-package-elpa csv-mode from: gnu))

(when pel-use-dbml-mode
  (pel-setup-major-mode dbml :no-ts
    ;; ----
    at-init:
    (pel-ensure-package-elpa dbml-mode from: melpa)
    (pel-set-auto-mode dbml-mode for: ".dbml")
    (when pel-use-speedbar
      (pel-add-speedbar-extension '(".dbml")))
    (define-pel-global-prefix pel:for-dbml (kbd "<f11> SPC M-d"))

    ;; [:todo 2026-10-28, by Pierre Rouleau: Add iMenu/Speedbar support]

    ;; ----
    when-buffer-opens:
    ;; dbml-mode does not define anything for indentation but derives
    ;; from prog-mode.  It uses a poor indentation mechanism without
    ;; electric behaviour based on `tab-to-tab-stop' and `tab-width'.
    ;; [:todo 2026-10-28, by Pierre Rouleau: Add a better indentation
    ;; mechanism to dbml-mode or a fork of it. That mode is too basic.]
    (pel-setq-local-unless-filevar tab-width pel-dbml-indent-width)

    ;; ----
    after-feature-load:
    ;; dbml-mode does not yet support comments: add comment
    ;; support inside it until it accepts my modifications.
    ;; Comments are like C++ style // comments.
    (add-hook 'dbml-mode-hook
              (lambda ()
                ;; Configure comment insertion commands (like M-;)
                (setq-local comment-start "// ")
                (setq-local comment-end "")

                ;; Tell the syntax engine how to visually parse the slashes
                ;; . : syntax class: punctuation
                ;;   : separator
                ;; 1 : flag: first character of a two-character comment-start sequence.
                ;; 2 : flag: second character of a two-character comment-start sequence.
                ;; 4 : flag: style B comment
                (modify-syntax-entry ?/ ". 124" (syntax-table))
                ;; it's a comment that ends at end of line.
                (modify-syntax-entry ?\n ">" (syntax-table))))))

;; ---------------------------------------------------------------------------
;;* Markup Language Support
;;  =======================

;;** AsciiDoc support
;;   ----------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-a`` : AsciiDoc
(when pel-use-asciidoc
  (pel-ensure-package-elpa adoc-mode from: melpa)
  (pel-autoload-file adoc-mode for: adoc-mode)

  (define-pel-global-prefix pel:for-asciidoc (kbd "<f11> SPC M-a"))

  ;; AsciiDoc files are either .adoc or .txt. For the .txt files, use .adoc.txt
  ;; which is unambiguous and allows .txt behaviour.
  (eval-when-compile
    (defconst pel--adoc-file-patterns
      '(".adoc"
        ".adoc.txt")))
  (pel-set-auto-mode adoc-mode for: pel--adoc-file-patterns)
  (when pel-use-speedbar
    (pel-add-speedbar-for pel--adoc-file-patterns))

  (pel-eval-after-load adoc-mode
    (pel-config-major-mode adoc pel:for-asciidoc :no-ts
      ;; Preliminary bindings - there's way too many - and not structured
      ;; enough.  It would probably be possible to combine some, like
      ;; constrained and un-constrained, if the command first checks text at
      ;; point for example.  That would free keys and could be reused
      ;; somewhere.  I'd need to know AsciiDoc better and do a better analysis
      ;; and documentation of the markup.
      ;; To-do: clean and document this.
      (define-key pel:for-asciidoc "i" 'tempo-template-adoc-emphasis)
      (define-key pel:for-asciidoc "b" 'tempo-template-adoc-strong)
      (define-key pel:for-asciidoc "`" 'tempo-template-adoc-monospace)
      (define-key pel:for-asciidoc "l" 'tempo-template-adoc-monospace-literal)
      (define-key pel:for-asciidoc "'" 'tempo-template-adoc-single-quote)
      (define-key pel:for-asciidoc "\"" 'tempo-template-adoc-double-quote)
      (define-key pel:for-asciidoc "[" 'tempo-template-adoc-attributed)
      (define-key pel:for-asciidoc "^" 'tempo-template-adoc-superscript)
      (define-key pel:for-asciidoc "s" 'tempo-template-adoc-subscript)
      (define-key pel:for-asciidoc "I" 'tempo-template-adoc-emphasis-uc)
      (define-key pel:for-asciidoc "B" 'tempo-template-adoc-strong-uc)
      (define-key pel:for-asciidoc "L" 'tempo-template-adoc-monospace-uc)
      (define-key pel:for-asciidoc "{" 'tempo-template-adoc-attributed-uc)
      (define-key pel:for-asciidoc (kbd "RET") 'tempo-template-adoc-line-break)
      (define-key pel:for-asciidoc (kbd "<next>") 'tempo-template-adoc-page-break)
      (define-key pel:for-asciidoc (kbd "M--") 'tempo-template-adoc-ruler-line)
      (define-key pel:for-asciidoc "cc" 'tempo-template-adoc-copyright)
      (define-key pel:for-asciidoc "ct" 'tempo-template-adoc-trademark)
      (define-key pel:for-asciidoc "cr" 'tempo-template-adoc-registered-trademark)
      (define-key pel:for-asciidoc "c-" 'tempo-template-adoc-dash)
      (define-key pel:for-asciidoc "c." 'tempo-template-adoc-ellipsis)
      (define-key pel:for-asciidoc "a." 'tempo-template-adoc-right-arrow)
      (define-key pel:for-asciidoc "a," 'tempo-template-adoc-left-arrow)
      (define-key pel:for-asciidoc "a]" 'tempo-template-adoc-right-double-arrow)
      (define-key pel:for-asciidoc "a[" 'tempo-template-adoc-left-double-arrow)
      (define-key pel:for-asciidoc "a&" 'tempo-template-adoc-entity-reference)
      (define-key pel:for-asciidoc "1" 'tempo-template-adoc-title-1)
      (define-key pel:for-asciidoc "2" 'tempo-template-adoc-title-2)
      (define-key pel:for-asciidoc "3" 'tempo-template-adoc-title-3)
      (define-key pel:for-asciidoc "4" 'tempo-template-adoc-title-4)
      (define-key pel:for-asciidoc "5" 'tempo-template-adoc-title-5)
      (define-key pel:for-asciidoc "0" 'tempo-template-adoc-block-title)
      (define-key pel:for-asciidoc "wl" 'tempo-template-adoc-literal-paragraph)
      (define-key pel:for-asciidoc "wt" 'tempo-template-adoc-paragraph-tip)
      (define-key pel:for-asciidoc "wn" 'tempo-template-adoc-paragraph-note)
      (define-key pel:for-asciidoc "wi" 'tempo-template-adoc-paragraph-important)
      (define-key pel:for-asciidoc "ww" 'tempo-template-adoc-paragraph-warning)
      (define-key pel:for-asciidoc "wc" 'tempo-template-adoc-paragraph-caution)
      (define-key pel:for-asciidoc "n;" 'tempo-template-adoc-delimited-block-comment)
      (define-key pel:for-asciidoc "np" 'tempo-template-adoc-delimited-block-passthrough)
      (define-key pel:for-asciidoc "nl" 'tempo-template-adoc-delimited-block-listing)
      (define-key pel:for-asciidoc "ni" 'tempo-template-adoc-delimited-block-literal)
      (define-key pel:for-asciidoc "nq" 'tempo-template-adoc-delimited-block-quote)
      (define-key pel:for-asciidoc "ne" 'tempo-template-adoc-delimited-block-example)
      (define-key pel:for-asciidoc "ns" 'tempo-template-adoc-delimited-block-sidebar)
      (define-key pel:for-asciidoc "no" 'tempo-template-adoc-delimited-block-open-block)
      (define-key pel:for-asciidoc "*1" 'tempo-template-adoc-bulleted-list-item-1)
      (define-key pel:for-asciidoc "*2" 'tempo-template-adoc-bulleted-list-item-2)
      (define-key pel:for-asciidoc "*3" 'tempo-template-adoc-bulleted-list-item-3)
      (define-key pel:for-asciidoc "*4" 'tempo-template-adoc-bulleted-list-item-4)
      (define-key pel:for-asciidoc "*5" 'tempo-template-adoc-bulleted-list-item-5)
      (define-key pel:for-asciidoc "#1" 'tempo-template-adoc-implicit-numbered-list-item-1)
      (define-key pel:for-asciidoc "#2" 'tempo-template-adoc-implicit-numbered-list-item-2)
      (define-key pel:for-asciidoc "#3" 'tempo-template-adoc-implicit-numbered-list-item-3)
      (define-key pel:for-asciidoc "#4" 'tempo-template-adoc-implicit-numbered-list-item-4)
      (define-key pel:for-asciidoc "#5" 'tempo-template-adoc-implicit-numbered-list-item-5)
      (define-key pel:for-asciidoc (kbd "M-l") 'tempo-template-adoc-labeled-list-item)
      (define-key pel:for-asciidoc (kbd "M-L") 'tempo-template-adoc-list-item-continuation)
      (define-key pel:for-asciidoc (kbd "M-t") 'tempo-template-adoc-example-table)
      (define-key pel:for-asciidoc "u" 'tempo-template-adoc-url)
      (define-key pel:for-asciidoc "U" 'tempo-template-adoc-url-caption)
      (define-key pel:for-asciidoc "m" 'tempo-template-adoc-email)
      (define-key pel:for-asciidoc "M" 'tempo-template-adoc-email-caption)
      (define-key pel:for-asciidoc "@" 'tempo-template-adoc-anchor)
      (define-key pel:for-asciidoc "!" 'tempo-template-adoc-anchor-default-syntax)
      (define-key pel:for-asciidoc "." 'tempo-template-adoc-xref)
      (define-key pel:for-asciidoc (kbd "M-.") 'tempo-template-adoc-xref-default-syntax)
      (define-key pel:for-asciidoc (kbd "M-i") 'tempo-template-adoc-image)
      ;; (define-key pel:for-asciidoc (kbd "M-;") 'tempo-template-adoc-comment)
      (define-key pel:for-asciidoc "p" 'tempo-template-adoc-pass)
      (define-key pel:for-asciidoc "+" 'tempo-template-adoc-asciimath)
      (define-key pel:for-asciidoc "x" 'tempo-template-adoc-latexmath)
      (define-key pel:for-asciidoc "P" 'tempo-template-adoc-pass-+++)
      (define-key pel:for-asciidoc (kbd "M-p") 'tempo-template-adoc-pass-$$))))

;; ---------------------------------------------------------------------------
;;** Creole Mode -- Not used: broken on dependency of dead orgstruct
;;   -----------
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-O`` : Creole
;; (when pel-use-creole-mode
;;
;;   (pel-install-github-file "nicferrier/creole-mode/master"
;;                            "creole-mode.el")
;;   (pel-autoload-file creole-mode for: creole-mode)
;;
;;   (define-pel-global-prefix pel:for-creole (kbd "<f11> SPC M-O"))
;;   (pel-set-auto-mode creole-mode for: ".creole")
;;   (pel-eval-after-load creole-mode
;;     (pel-config-major-mode creole pel:for-creole :no-ts)))

;; ---------------------------------------------------------------------------
;;** Outline Mode
;;   ------------
(define-pel-global-prefix pel:for-outline-mode (kbd "<f11> SPC M-l"))
(define-key pel: (kbd      "M-l")          'outline-minor-mode)
(define-key pel: (kbd      "M-L")          'outline-mode)

;; Activate the <f12> key binding for outline-mode
  (pel--mode-hook-maybe-call

   (lambda ()
     (pel-local-set-f12 'pel:for-outline-mode))
   'outline-mode 'outline-mode-hook)

(pel-eval-after-load outline

  (defvar outline-minor-mode-map)

  (defun pel--setup-outline-minor-mode ()
    "Add PEL <f2> key bindings for outline minor mode."

    (define-key outline-minor-mode-map (kbd "<f2> <f1>") 'pel-help-on-outline)
    (define-key outline-minor-mode-map (kbd "<f2> ?")    'pel-outline-print-vars)

    (define-key outline-minor-mode-map (kbd "<f2> a") 'outline-show-all)
    (define-key outline-minor-mode-map (kbd "<f2> k") 'outline-show-branches)
    (define-key outline-minor-mode-map (kbd "<f2> i") 'outline-show-children)
    (define-key outline-minor-mode-map (kbd "<f2> e") 'outline-show-entry)
    (define-key outline-minor-mode-map (kbd "<f2> s") 'outline-show-subtree)

    (define-key outline-minor-mode-map (kbd "<f2> t") 'outline-hide-body)
    (define-key outline-minor-mode-map (kbd "<f2> c") 'outline-hide-entry)
    (define-key outline-minor-mode-map (kbd "<f2> d") 'outline-hide-subtree)
    (define-key outline-minor-mode-map (kbd "<f2> l") 'outline-hide-leaves)
    (define-key outline-minor-mode-map (kbd "<f2> q") 'outline-hide-sublevels)
    (define-key outline-minor-mode-map (kbd "<f2> o") 'outline-hide-other)

    (define-key outline-minor-mode-map (kbd "<f2> b") 'outline-backward-same-level)
    (define-key outline-minor-mode-map (kbd "<f2> f") 'outline-forward-same-level)
    (define-key outline-minor-mode-map (kbd "<f2> p") 'outline-previous-visible-heading)
    (define-key outline-minor-mode-map (kbd "<f2> n") 'outline-next-visible-heading)
    (define-key outline-minor-mode-map (kbd "<f2> u") 'outline-up-heading)

    (define-key outline-minor-mode-map (kbd "<f2> .") 'outline-mark-subtree)
    (define-key outline-minor-mode-map (kbd "<f2> RET") 'outline-insert-heading)

    (define-key outline-minor-mode-map (kbd "<f2> v") 'outline-move-subtree-down)
    (define-key outline-minor-mode-map (kbd "<f2> ^") 'outline-move-subtree-up)
    (define-key outline-minor-mode-map (kbd "<f2> [") 'outline-promote)
    (define-key outline-minor-mode-map (kbd "<f2> ]") 'outline-demote))
  (declare-function pel--setup-outline-minor-mode "pel_keys")

  (add-hook 'outline-minor-mode-hook #'pel--setup-outline-minor-mode))

(when pel-use-outshine
  (pel-ensure-package-elpa outshine from: melpa))

;; ---------------------------------------------------------------------------
;;** Org-Mode Support
;;   ----------------

(when pel-use-org
  ;; prevent compiler warnings by declaring free variables defined
  ;; elsewhere or out of the top level of this file.
  (defvar org-modules)

  ;; Org mode from <f11>
  (define-pel-global-prefix pel:org         (kbd "<f11> M-o"))
  (define-pel-global-prefix pel:org-config  (kbd "<f11> M-o <f4>"))

  (define-pel-global-prefix pel:org-mode-setup (kbd "<f11> SPC M-o <f4>"))

  ;; Org mode major mode (F12 key)
  (define-pel-global-prefix pel:for-org-mode   (kbd "<f11> SPC M-o"))
  (define-pel-global-prefix pel:org-mode-help  (kbd "<f11> SPC M-o ?"))
  (define-pel-global-prefix pel:org-agenda     (kbd "<f11> SPC M-o a"))
  (define-pel-global-prefix pel:org-archive    (kbd "<f11> SPC M-o M-a"))
  (define-pel-global-prefix pel:org-list       (kbd "<f11> SPC M-o l"))
  (define-pel-global-prefix pel:org-preview    (kbd "<f11> SPC M-o v"))
  (define-pel-global-prefix pel:org-table      (kbd "<f11> SPC M-o t"))

  ;; Add Org mode support
  ;; Bind Org mode commands that can be used before Org mode is loaded.
  (define-key pel:org (kbd "M-o") 'orgtbl-mode)
  (define-key pel:org "a" 'org-agenda)
  (define-key pel:org "c" 'org-capture)

  (defvar pel-has-detected-org-file nil
    "Set to t once Emacs has detected opening of an Org file.")

  (add-hook 'org-after-refile-insert-hook 'pel--org-clean-archive-properties-on-refile)
  (add-hook 'org-mode-hook
            (lambda ()
              (unless pel-has-detected-org-file
                ;; Inform pel-org.el logic that an org file was opened.
                (setq pel-has-detected-org-file t)
                ;; Also activate key bindings that must only be present once at
                ;; least one org mode file has been opened.
                ;; At this time org is loaded.
                (define-key pel:org "b" 'org-switchb)
                (define-key pel:org-config "r" 'pel-org-set-refile-targets))))

  ;; Org-Mode activation, as suggested by
  ;; https://orgmode.org/manual/Activation.html#Activation :
  (pel-autoload-file org for:
                     org-mode
                     org-switchb)
  (pel-autoload-file org-indent for:
                     org-indent-mode)
  (pel-autoload-file org-capture for:
                     org-capture)

  ;; Preserve Org's own autoload when it exists.
  ;; Loading org.el also supplies org-store-link in the bundled Org
  ;; versions checked for Emacs 26.3 through 30.2.
  (unless (fboundp 'org-store-link)
    (autoload 'org-store-link "org" nil t))

  (defvar pel--org-agenda-startup-timer nil
    "One-shot timer for the deferred Agenda startup attempt.")
  (defvar pel--org-agenda-startup-attempted-p nil
    "Non-nil after startup or an explicit request attempted Agenda setup.")

  (declare-function pel-org-agenda "pel-org" (&optional arg keys restriction))
  ;; Guard the first request before org-agenda loads.
  (unless (featurep 'org-agenda)
    (defalias 'org-agenda #'pel-org-agenda))

  (declare-function pel-org-agenda-authorize  "pel-org" (&rest args))
  ;; Guard subsequent requests after the library replaces the shim.
  ;; Also handles an Agenda library loaded before this setup runs.
  (with-eval-after-load 'org-agenda
    (unless (advice-member-p #'pel-org-agenda-authorize 'org-agenda)
      (advice-add 'org-agenda :before #'pel-org-agenda-authorize)))

  (declare-function pel-org-agenda-startup  "pel-org" ())
  ;; Schedule one attempt.  The callback does not schedule another timer.
  (when (and (not noninteractive)
             (not pel--org-agenda-startup-attempted-p)
             (not (timerp pel--org-agenda-startup-timer))
             (or (eq pel-org-agenda-startup-policy 'single-owner)
                 (and (eq pel-org-agenda-startup-policy 'every-process)
                      pel-activate-appt-notification)))
    (setq pel--org-agenda-startup-timer
          (run-with-idle-timer 1 nil #'pel-org-agenda-startup)))

  (global-set-key (kbd "C-c a") 'org-agenda)

  (pel-eval-after-load org-agenda
    ;; Add local key bindings to the org-agenda-mode keymap
    (when (boundp 'org-agenda-mode-map)
      ;; Add org-agenda-undo because C-_ is used by PEL as a negative prefix
      ;; key and C-_ is normally used by Org mode as its remote undo.
      (define-key org-agenda-mode-map (kbd "C-M-_") 'org-agenda-undo)
      (define-key org-agenda-mode-map (kbd "C-S-_") 'org-agenda-undo)
      (define-key org-agenda-mode-map (kbd "<f12> <f3>")   'pel-customize-org-agenda)
      (define-key org-agenda-mode-map (kbd "<f12> <up>")   'org-agenda-todo-previousset)
      (define-key org-agenda-mode-map (kbd "<f12> <down>") 'org-agenda-todo-nextset)))

  (when (pel-emacs-is-a-tty-p)
    (pel-eval-after-load org-clock
      ;; When running inside a terminal, provide a notification handler
      ;; that works in terminal: use `pel-org-notify' unless the user
      ;; has already identified one in `org-show-notification-handler'.
      (when (and (boundp 'org-show-notification-handler)
                 (null org-show-notification-handler))
        (setq org-show-notification-handler 'pel-org-notify))))

  (pel-eval-after-load org
    ;; Enhance archiving if requested
    (when pel-org-archive-with-hierarchy
      ;; Keep task hierarchy in Org archives.
      (declare-function pel-org-enhance-archiving "pel-org")
      (pel-org-enhance-archiving))

    ;; schedule
    (pel-eval-after-load org-agenda
      ;; Activate org-habit commands via autoloading
      (pel-autoload-file org-habit for:
                         org-habit-toggle-habits)
      (add-to-list 'org-modules 'org-habit t)
      ;; Add a <f12><f1> key to open the org PDF from org-agenda-mode
      (when (boundp 'org-agenda-mode-map)
        (define-key org-agenda-mode-map (kbd "<f12> <f1>") 'pel-org-open-pdf)))

    (when (and pel-org-clock-auto-clockout-timer
               (boundp  'org-clock-auto-clockout-timer)
               (fboundp 'org-clock-auto-clockout-insinuate))
      (setq org-clock-auto-clockout-timer pel-org-clock-auto-clockout-timer)
      (org-clock-auto-clockout-insinuate))
    ;; Add global keys that are useful from everywhere but
    ;; only when an org-mode buffer has been opened.
    (global-set-key (kbd "C-c l") 'org-store-link)

    ;; Add easy-to use F12 key bindings for org commands.
    (define-key pel:for-org-mode (kbd "RET")   'org-insert-todo-heading-respect-content)
    (define-key pel:for-org-mode (kbd "M-RET") 'org-insert-todo-heading)
    (define-key pel:for-org-mode (kbd "TAB") 'org-indent-mode)
    (define-key pel:for-org-mode "c" 'org-lint)
    (define-key pel:for-org-mode "s" 'org-insert-structure-template)
    (define-key pel:for-org-mode "r" 'org-clock-report)
    (define-key pel:org-list     "*" 'org-list-make-subtree)
    (define-key pel:org-list     "r" 'org-list-repair)
    (define-key pel:org-preview  "v" 'org-toggle-include-images)
    (define-key pel:org-preview  "V" 'org-redisplay-inline-images)
    (define-key pel:org-archive  "r" 'pel-org-archive-restore)
    (define-key pel:org-table    (kbd "SPC") 'org-table-blank-field)
    (define-key pel:org-table    (kbd "RET") 'org-table-copy-down)
    (define-key pel:org-table    "i" 'org-table-import)
    (define-key pel:org-table    "t" 'org-table-header-line-mode)
    (define-key pel:org-table    "=" 'org-table-recalculate-buffer-tables)
    (define-key pel:org-table    "#" 'org-table-rotate-recalc-marks)
    (define-key pel:org-table    (kbd "M-t") 'org-table-transpose-table-at-point)
    (define-key pel:org-table    (kbd "M-=") 'org-table-iterate-buffer-tables)
    (when (version<= "9.8" (org-version))
      (define-key pel:org-preview "r" 'org-link-preview-region)
      (define-key pel:org-preview "c" 'org-link-preview-clear))
    ;; Agenda commands
    (define-key pel:org-agenda "a" 'org-agenda)
    (define-key pel:org-agenda "," 'org-cycle-agenda-files)
    ;;
    (define-key pel:for-org-mode "." 'org-store-link)
    (define-key pel:for-org-mode "C" 'org-capture)
    ;;
    (define-key pel:org-mode-help "e" 'org-entities-help)
    (define-key pel:org-mode-help "i" 'org-info)

    (defvar pel-org-electric-pairs '((?\* . ?\*)
                                     (?/ . ?/)
                                     (?= . ?=)
                                     (?\_ . ?\_)
                                     (?~ . ?~)
                                     (?+ . ?+))
      "Electric pairs for org-mode markup.")

    ;; Activate specialized C-a and C-e in Org-Mode.
    (pel-setq org-special-ctrl-a/e t)
    ;; Activate timestamp log for DONE tasks
    (pel-setq org-log-done 'time)
    ;; Use the todo states defined by the user.
    (pel-setq org-todo-keywords pel-org-todo-keywords)
    ;;
    (when pel-windmove-on-esc-cursor
      ;; Remove Esc down/up/left/right mapping to org-meta...
      ;; to allow the key bindings to be used for windmove operations.
      (when (boundp 'org-mode-map)
        (define-key org-mode-map (kbd "ESC <up>") nil)
        (define-key org-mode-map (kbd "ESC <down>") nil)
        (define-key org-mode-map (kbd "ESC <right>") nil)
        (define-key org-mode-map (kbd "ESC <left>") nil)
        (when (and (pel-emacs-is-a-tty-p)
                   pel-map-meta-left-right-to-Y-Z)
          ;; On a TTY:
          ;; map <M-left>  to the ANSI key sequence for M-Y: "\033Y"
          ;; map <M-right> to the ANSI key sequence for M-Z: "\033Z"
          (define-key org-mode-map (kbd "M-Y") 'org-metaleft)
          (define-key org-mode-map (kbd "M-Z") 'org-metaright))))

    (pel-config-major-mode org pel:for-org-mode :no-ts
      ;; Use the cleaner outline view mode.
      (if (fboundp 'org-indent-mode)
          (org-indent-mode 1)
        (display-warning 'pel-use-org
                         "Unbound org-indent-mode"
                         :error))
      (when (and pel-use-imenu+
                 (fboundp 'imenup-add-defs-to-menubar))
        (imenup-add-defs-to-menubar))
      ;; Activate Electric markup keys if requisted
      (when pel-org-use-electric-markup
        (defvar electric-pair-pairs)      ; defined in elec-pair
        (defvar electric-pair-text-pairs) ; defined in elec-pair
        (electric-pair-local-mode 1)
        (setq-local electric-pair-pairs
                    (append electric-pair-pairs pel-org-electric-pairs))
        (setq-local electric-pair-text-pairs electric-pair-pairs)))))

;; ---------------------------------------------------------------------------
;;** XML Support
;;   -----------
(when pel-use-osx-plist
  ;; Early support - no major mode - TODO: investigate enhancement.
  (pel-ensure-package-elpa osx-plist from: melpa))

;; ---------------------------------------------------------------------------
;;** YAML Support
;;   ------------

(when pel-use-yaml
  (define-pel-global-prefix pel:for-yaml (kbd "<f11> SPC M-y"))
  (pel-ensure-package-elpa yaml-mode from: melpa)
  (pel-autoload-file yaml-mode for: yaml-mode)
  ;; .yml and .yaml for YAML
  ;; .eyaml for encrypted (see hiera, puppet)
  ;; .raml for RESTful API Modeling Language
  (pel-set-auto-mode yaml-mode for:
                     ".yml"
                     ".yaml"
                     ".eyaml"
                     ".raml")
  (pel-eval-after-load yaml-mode
    (pel-config-major-mode yaml pel:for-yaml :no-ts)))

;;*** Common Workflow Language Support
;;    --------------------------------

(when pel-use-cwl
  (define-pel-global-prefix pel:for-cwl (kbd "<f11> SPC M-c"))
  (pel-ensure-package-elpa cwl-mode from: melpa)
  ;; .cwl files are associated with cwl-mode
  (pel-set-auto-mode cwl-mode for: ".cwl")
  (pel-eval-after-load cwl-mode
    (pel-config-major-mode cwl pel:for-cwl :no-ts)))

;; ---------------------------------------------------------------------------
;;** Markdown
;;   --------
;; Function Keys - <f11> - Prefix ``<f11> SPC M-m`` :
(when pel-use-markdown
  (define-pel-global-prefix pel:for-markdown (kbd "<f11> SPC M-m"))
  (define-pel-global-prefix pel:for-markdown-preview (kbd "<f11> SPC M-m M-p"))

  (when pel-use-edit-indirect
    (pel-ensure-package-elpa edit-indirect from: melpa))
  (when pel-use-grip-mode
    (pel-ensure-package-elpa grip-mode from: melpa)
    (define-key pel:for-markdown-preview "g" 'grip-mode))
  (when pel-use-markdown-mode
    (pel-ensure-package-elpa markdown-mode from: melpa))
  (when pel-use-impatient-showdown
    (pel-ensure-package-elpa impatient-showdown from: melpa)
    (define-key pel:for-markdown-preview "i" 'impatient-showdown-mode))
  (when pel-use-markdown-preview-eww
    (pel-ensure-package-elpa markdown-preview-eww from: melpa))
  (when pel-use-markdown-preview-mode
    (pel-ensure-package-elpa markdown-preview-mode from: melpa)
    (define-key pel:for-markdown-preview "p" 'markdown-preview-mode))
  (when pel-use-markdown-toc
    (pel-install-github-file "pierre-rouleau/markdown-toc/master" "markdown-toc.el")
    (pel-autoload-file markdown-toc for:
                       markdown-toc-version
                       markdown-toc-generate-toc
                       markdown-toc-generate-or-refresh-toc
                       markdown-toc-refresh-toc
                       markdown-toc-delete-toc
                       markdown-toc-follow-link-at-point
                       markdown-toc-mode)
    (define-pel-global-prefix pel:for-markdown-toc (kbd "<f11> SPC M-m M-t"))
    (define-key pel:for-markdown-toc (kbd "M-v") 'markdown-toc-version)
    (define-key pel:for-markdown-toc (kbd "M-t") 'markdown-toc-generate-toc)
    (define-key pel:for-markdown-toc (kbd "M-r") 'markdown-toc-generate-or-refresh-toc)
    (define-key pel:for-markdown-toc (kbd "M-R") 'markdown-toc-refresh-toc)
    (define-key pel:for-markdown-toc (kbd "M-d") 'markdown-toc-delete-toc)
    (define-key pel:for-markdown-toc (kbd "M-f") 'markdown-toc-follow-link-at-point))
  (when pel-use-vmd-mode
    (define-key pel:for-markdown-preview "v" 'vmd-mode)
    (pel-ensure-package-elpa vmd-mode from: melpa))
  (when pel-use-remark-mode
    (pel-ensure-package-elpa remark-mode from: melpa)
    (define-key pel:for-markdown-preview "r" 'remark-mode))

  (define-key pel:for-markdown (kbd "M--") 'pel-itemize-lines)
  (define-key pel:for-markdown "}" 'markdown-forward-block)
  (define-key pel:for-markdown "{" 'markdown-backward-block)
  (define-key pel:for-markdown (kbd "<right>") 'end-of-defun)
  (define-key pel:for-markdown (kbd "<down>")  'pel-beginning-of-next-defun)
  (define-key pel:for-markdown (kbd "<up>")   'beginning-of-defun)
  (define-key pel:for-markdown (kbd "<left>") 'beginning-of-defun)
  (define-key pel:for-markdown "b" 'markdown-insert-bold)
  (define-key pel:for-markdown "i" 'markdown-insert-italic)
  (define-key pel:for-markdown "c" 'markdown-insert-code)
  (define-key pel:for-markdown "C" 'markdown-insert-gfm-code-block)
  (define-key pel:for-markdown "f" 'markdown-insert-footnote)
  (define-key pel:for-markdown "F" 'markdown-insert-foldable-block)
  (define-key pel:for-markdown "k" 'markdown-insert-kbd)
  (define-key pel:for-markdown "p" 'markdown-insert-pre)
  (define-key pel:for-markdown "P" 'markdown-pre-region)
  (define-key pel:for-markdown "q" 'markdown-insert-blockquote)
  (define-key pel:for-markdown "Q" 'markdown-blockquote-region)
  (define-key pel:for-markdown "s" 'markdown-insert-strike-through)
  (define-key pel:for-markdown "t" 'markdown-insert-table)
  (define-key pel:for-markdown "u" 'markdown-insert-uri)
  (define-key pel:for-markdown "w" 'markdown-insert-wiki-link)
  (define-key pel:for-markdown "[" 'markdown-insert-gfm-checkbox)
  (define-key pel:for-markdown "l" 'markdown-insert-list-item)
  (define-key pel:for-markdown "L" 'markdown-insert-link)
  (define-key pel:for-markdown "." 'markdown-insert-link)
  (define-key pel:for-markdown "I" 'markdown-insert-image)
  (define-key pel:for-markdown "-" 'markdown-insert-hr)
  (define-key pel:for-markdown "h" 'markdown-insert-header-dwim)
  (define-key pel:for-markdown "H" 'markdown-insert-header-setext-dwim)
  (define-key pel:for-markdown (kbd "M-1") 'markdown-insert-header-setext-1)
  (define-key pel:for-markdown (kbd "M-2") 'markdown-insert-header-setext-2)
  (define-key pel:for-markdown "1" 'markdown-insert-header-atx-1)
  (define-key pel:for-markdown "2" 'markdown-insert-header-atx-2)
  (define-key pel:for-markdown "3" 'markdown-insert-header-atx-3)
  (define-key pel:for-markdown "4" 'markdown-insert-header-atx-4)
  (define-key pel:for-markdown "5" 'markdown-insert-header-atx-5)
  (define-key pel:for-markdown "6" 'markdown-insert-header-atx-6)
  (define-key pel:for-markdown-preview "l" 'markdown-live-preview-mode)

  (when pel-use-speedbar
    (pel-add-speedbar-for ".md"
                          ".markdown"
                          ".mkd"
                          ".mdown"
                          ".mkdn"
                          ".mdwn"))

  (pel-eval-after-load markdown-mode
      (pel-config-major-mode markdown pel:for-markdown :no-ts
        (when (eq pel-use-markdown-toc 'update-toc-on-save)
          (defun pel-markdown-toc-refresh ()
            "Update the table of content if present."
            (if (and (require 'markdown-toc nil 'noerror)
                     (fboundp 'markdown-toc--toc-already-present-p)
                     (fboundp 'markdown-toc-generate-toc))
                (when (markdown-toc--toc-already-present-p)
                  (markdown-toc-generate-toc t))
              (display-warning
               'pel-markdown-toc-refresh
               "Cannot refresh table of content - missing elements!"
               :error)))
          (declare-function pel-markdown-toc-refresh "pel_keys")
          ;; hook just for the markdown buffers
          (add-hook 'before-save-hook #'pel-markdown-toc-refresh nil :local)))))

;; ---------------------------------------------------------------------------
;;** reSTucturedText
;;   ---------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-r`` :

(when pel-use-rst
  ;; Nothing to install, rst-mode is built in Emacs

  (when pel-use-speedbar
    (pel-add-speedbar-for ".rst" ".stxt" ".rst.txt"))

  (define-pel-global-prefix pel:for-reST (kbd "<f11> SPC M-r"))
  (define-pel-global-prefix pel:rst-skel (kbd "<f11> SPC M-r <f12>"))

  ;; Add .stxt to the accepted file extensions for rst-mode
  ;; to the ones that are normally used: .rst and .rest
  ;; Also add .rst.txt to the accepted extensions for rst-mode.
  ;; This allows reStructuredText files to be rendered by tools
  ;; that can read normal text files.
  (pel-set-auto-mode rst-mode for:
                     ".stxt"
                     ".rst.txt")

  (define-key pel:for-reST (kbd "M--") 'pel-itemize-lines)
  (define-key pel:for-reST (kbd "M-t") 'pel-rst-table-dup-separator-lines)
  (define-key pel:for-reST "c" 'pel-rst-compile)
  (define-key pel:for-reST "." 'pel-rst-makelink)
  (define-key pel:for-reST "g" 'pel-rst-goto-ref-bookmark)
  (define-key pel:for-reST "s" 'pel-rst-set-ref-bookmark)
  ;;
  (define-key pel:for-reST "t" 'pel-rst-adorn-title)
  (define-key pel:for-reST "1" 'pel-rst-adorn-1)
  (define-key pel:for-reST "2" 'pel-rst-adorn-2)
  (define-key pel:for-reST "3" 'pel-rst-adorn-3)
  (define-key pel:for-reST "4" 'pel-rst-adorn-4)
  (define-key pel:for-reST "5" 'pel-rst-adorn-5)
  (define-key pel:for-reST "6" 'pel-rst-adorn-6)
  (define-key pel:for-reST "7" 'pel-rst-adorn-7)
  (define-key pel:for-reST "8" 'pel-rst-adorn-8)
  (define-key pel:for-reST "9" 'pel-rst-adorn-9)
  (define-key pel:for-reST "0" 'pel-rst-adorn-10)
  ;;
  (define-key pel:for-reST "=" 'pel-rst-adorn-same-level)
  (define-key pel:for-reST "+" 'pel-rst-adorn-increase-level)
  (define-key pel:for-reST "-" 'pel-rst-adorn-decrease-level)
  (define-key pel:for-reST "r" 'pel-rst-adorn-refresh)
  ;;
  (define-key pel:for-reST "n" 'rst-forward-section)
  (define-key pel:for-reST (kbd "<down>") 'rst-forward-section)
  (define-key pel:for-reST "p" 'rst-backward-section)
  (define-key pel:for-reST (kbd "<up>") 'rst-backward-section)
  ;;
  (define-key pel:for-reST "b" 'pel-rst-bold)
  (define-key pel:for-reST "i" 'pel-rst-italic)
  (define-key pel:for-reST "l" 'pel-rst-literal)
  (define-key pel:for-reST "`" 'pel-rst-interpreted)
  (define-key pel:for-reST "_" 'pel-rst-set-underscore-syntax)
  (define-key pel:for-reST (kbd "M-p") #'superword-mode)

  ;;
  (when pel-use-plantuml
    (define-key pel:for-reST  "u" 'pel-render-commented-plantuml))
  ;;
  (define-pel-global-prefix pel:rst-setup (kbd "<f11> SPC M-r <f4>"))
  (define-pel-global-prefix pel:rst-adorn-style (kbd "<f11> SPC M-r <f4> a"))
  (define-key pel:rst-adorn-style "?" 'pel-rst-adornment-style-info)
  (define-key pel:rst-adorn-style "d" 'pel-rst-adorn-default)
  (define-key pel:rst-adorn-style "s" 'pel-rst-adorn-Sphinx-Python)
  (define-key pel:rst-adorn-style "c" 'pel-rst-adorn-CRiSPer)

  (declare-function pel--install-rst-skel "pel-skels-rst")
  (declare-function pel-rst-set-adornment "pel-rst")
  (pel-eval-after-load rst
    (pel-config-major-mode rst pel:for-reST :no-ts
      (pel--install-rst-skel pel:rst-skel)
      (pel-rst-set-adornment 'pel-default nil 'quiet)
      (declare-function pel-rst-open-file-at-point "pel-rst")
      (declare-function pel-open-set-buffer-local-file-opener "pel-open")
      (pel-open-set-buffer-local-file-opener #'pel-rst-open-file-at-point)
      (when (and pel-use-imenu+
                 (fboundp 'imenup-add-defs-to-menubar))
        (imenup-add-defs-to-menubar)))))

;; ---------------------------------------------------------------------------
;;** draw Commands - <f11> D
;; - Function Keys - <f11> - Prefix ``<f11> D`` :

(define-pel-global-prefix pel:draw (kbd "<f11> D"))
(define-key pel:draw "a"  'artist-mode)       ; toggle artist-mode
(define-key pel:draw "p"  'picture-mode)      ; activate picture-mode
(when pel-use-syntree
  (pel-ensure-package-elpa syntree from: melpa)
  (define-key pel:draw "s"  'syntree-new))
(when pel-use-ascii-art-to-unicode
  (pel-ensure-package-elpa ascii-art-to-unicode from: gnu))
(when pel-use-uniline
  (pel-ensure-package-elpa uniline from: melpa)
  ;; for reason I don't yet understand uniline-mode does not autoload
  ;; properly with the MELPA installation, so I explicitly autoload it here:
  (pel-autoload-file uniline for: uniline-mode)
  ;; Add <f8> as the uniline key insert as <insert> is often not available
  ;; on various keyboards ans <f8> can be used in minor modes because PEL
  ;; reserves it for projectile only.
  (pel-eval-after-load uniline-core
    (when (and (boundp 'uniline-key-insert)
               (fboundp 'uniline--set-insert-key))
      (unless (member "<f8>" uniline-key-insert)
        (push "<f8>" uniline-key-insert)
        (uniline--set-insert-key 'uniline-key-insert uniline-key-insert))))
  (define-key pel:draw "u"  'uniline-mode))

;; ---------------------------------------------------------------------------
;;** Graphviz Dot
;;   ------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-g`` :
(when pel-use-graphviz-dot
  (pel-ensure-package-elpa graphviz-dot-mode from: melpa)
  (pel-autoload-file graphviz-dot-mode for: graphviz-dot-mode)

  ;; Global bindings for Graphviz-Dot
  (define-key pel:draw (kbd "M-g") 'graphviz-dot-mode)
  (define-key pel:draw "g"         'pel-render-commented-graphviz-dot)

  ;; Graphviz-Dot specific mode keys
  (define-pel-global-prefix pel:for-graphviz-dot (kbd "<f11> SPC M-g"))
  (define-key pel:for-graphviz-dot "c" 'compile)
  (define-key pel:for-graphviz-dot "p" 'graphviz-dot-preview)
  (define-key pel:for-graphviz-dot (kbd "TAB") 'graphviz-dot-indent-graph)

  (pel-eval-after-load graphviz-dot-mode
    (pel-config-major-mode graphviz-dot pel:for-graphviz-dot :no-ts)))

;; ---------------------------------------------------------------------------
;;** MscGen
;;   ------
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-M`` :
(when pel-use-mscgen
  (pel-install-github-file "thomsten/mscgen-mode/master"
                           "mscgen-mode.el")
  (pel-autoload-file mscgen-mode for:
                     mscgen-mode)
  ;; set the file extensions
  (eval-when-compile
      (defconst pel--mscgen-file-patterns
        '(".msc"
          ".msc.txt"
          ".mscgen"
          ".mscin")))
  (pel-set-auto-mode mscgen-mode for: pel--mscgen-file-patterns)
  ;; Add speedbar support
  (when pel-use-speedbar
    (pel-add-speedbar-for pel--mscgen-file-patterns))

  ;; Add Key bindings
  (define-pel-global-prefix pel:for-mscgen (kbd "<f11> SPC M-M"))
  (define-key pel:for-mscgen "c" 'mscgen-compile)
  (define-key pel:for-mscgen "l" 'mscgen-insert-label-at-point)

  (pel-eval-after-load mscgen-mode
    (pel-config-major-mode mscgen pel:for-mscgen :no-ts)))

;; ---------------------------------------------------------------------------
;;** PlantUML
;;   --------
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-u`` :
(when pel-use-plantuml

  (pel-ensure-package-elpa plantuml-mode from: melpa)
  (pel-autoload-file plantuml-mode for:
                     plantuml-mode
                     plantuml-download-jar
                     plantuml-set-exec-mode)
  (when pel-use-flycheck-plantuml
    (pel-ensure-package-elpa flycheck-plantuml from: melpa))

  ;; keys inside pel:draw (see below)
  (define-pel-global-prefix pel:plantuml (kbd "<f11> D u"))
  (define-key pel:plantuml "u"         'plantuml-mode)
  (define-key pel:plantuml (kbd "M-d") 'plantuml-download-jar)
  (define-key pel:plantuml (kbd "M-x") 'plantuml-set-exec-mode)
  (define-key pel:plantuml "p"         'pel-render-commented-plantuml)

  ;; keys for PlantUML mode buffer
  (define-pel-global-prefix pel:for-plantuml (kbd "<f11> SPC M-u"))
  (define-key pel:for-plantuml (kbd "M-d")  'plantuml-enable-debug)
  (define-key pel:for-plantuml (kbd "M-D")  'plantuml-disable-debug)
  (define-key pel:for-plantuml "o"          'plantuml-set-output-type)
  (define-key pel:for-plantuml "b"          'plantuml-preview-buffer)
  (define-key pel:for-plantuml "r"          'plantuml-preview-region)
  (define-key pel:for-plantuml "c"          'plantuml-preview-current-block)
  (define-key pel:for-plantuml "p"          'plantuml-preview)
  (define-key pel:for-plantuml "/"          'plantuml-complete-symbol)
  (define-key pel:for-plantuml (kbd "TAB")  'plantuml-indent-line)

  (pel-eval-after-load plantuml-mode
    (pel-config-major-mode plantuml pel:for-plantuml :no-ts
      ;; Configure plantuml default execution mode according to PEL's selection.
      (if (boundp 'plantuml-default-exec-mode)
          (setq plantuml-default-exec-mode (if (eq pel-use-plantuml 'server)
                                               'server
                                             'jar))
        (display-warning 'pel-use-plantuml
                         "Unbound plantuml-default-exec-mode!"
                         :error))
      (pel-eval-after-load flycheck
        (pel-soft-require-or-warn flycheck-plantuml
          (declare-function flycheck-plantuml-setup "flycheck-plantuml" ())
          (flycheck-plantuml-setup))))))

;; ---------------------------------------------------------------------------
;;** Testing Control Files - Cram Test Files
;;   ---------------------------------------
;; - Function Keys - <f11> - Prefix ``<f11> SPC C-t`` :
(when pel-use-cram-mode
  (define-pel-global-prefix pel:for-cram (kbd "<f11> SPC C-t"))
  (pel-install-file
   "https://gist.githubusercontent.com/mikeshulman/ab124d5db7aaa9330ff6457649b05f3a/raw/73026b4b9c8b74326186095dbb3ef7bdf9d4925b/cram-mode.el"
   "cram-mode.el")
  (pel-autoload-file cram-mode for: cram-mode)
  (pel-set-auto-mode cram-mode for: ".t" )
  (pel-eval-after-load cram-mode
    (pel-config-major-mode cram pel:for-cram :no-ts
      ;; Although Text start starts at the beginning of the line is a comment,
      ;; and it's no necessary to have a specific character, I prefer to make
      ;; it explicit when a line is a comment and I'll use #
      (setq-local comment-start "# "))))

;; ---------------------------------------------------------------------------
;;* Specification/Interface definition languages support
;;  ----------------------------------------------------
;;
;; Early support.  No PDF nor major-mode specific key additional bindings yet.

;; ------------
;;** ASN.1
;;   -----
(when pel-use-asn1
  (pel-ensure-package-elpa asn1-mode from: melpa))

;; ------------
;;** YANG
;;   ----
;; - Function Keys - <f11> - Prefix ``<f11> SPC M-Y`` :

(when pel-use-yang
  ;; Installation control
  (pel-ensure-package-elpa yang-mode from: melpa)

  (define-pel-global-prefix pel:for-yang (kbd "<f11> SPC M-Y"))

  (when pel-use-speedbar
    (pel-add-speedbar-extension ".yang"))

  (declare-function pel-yang-setup-support "pel-yang")
  (pel-eval-after-load yang-mode
    (pel-config-major-mode yang pel:for-yang :no-ts
      (pel-yang-setup-support))))


;; ---------------------------------------------------------------------------
;;* Copy commands - <f11> =
;; - Function Keys - <f11> - Prefix ``<f11> =`` :

(define-pel-global-prefix pel:copy (kbd "<f11> ="))
(define-key pel:copy "?"  'pel-ccp-info)
(define-key pel:copy " "  'pel-copy-whitespace-at-point)
(define-key pel:copy "("  'pel-copy-list-at-point)
(define-key pel:copy "."  'pel-copy-symbol-at-point)
(define-key pel:copy "a"  'pel-copy-line-start)
(define-key pel:copy "b"  'pel-copy-paragraph-start)
(define-key pel:copy "c"  'pel-copy-char-at-point)
(define-key pel:copy "e"  'pel-copy-line-end)
(define-key pel:copy "F"  'pel-copy-filename-at-point)
(define-key pel:copy "f"  'pel-copy-function-at-point)
(define-key pel:copy "H"  'pel-copy-paragraph-at-point)
(define-key pel:copy "h"  'pel-copy-paragraph-end)
(define-key pel:copy "l"  'pel-copy-marked-or-whole-line)
(define-key pel:copy "="  'pel-copy-marked-or-whole-line)
(define-key pel:copy "r" #'copy-rectangle-as-kill)
(define-key pel:copy "s"  'pel-copy-sentence-at-point)
(define-key pel:copy "u"  'pel-copy-url-at-point)
(define-key pel:copy "w"  'pel-copy-word-at-point)
(define-key pel:copy "x"  'pel-copy-sexp-at-point)
;;
(global-set-key (kbd "<f11> +") 'pel-copy-marked-or-whole-line)
(global-set-key (kbd "<f11> <kp-add>") 'pel-copy-marked-or-whole-line)
(global-set-key (kbd "M-w") 'pel-copy-marked-or-whole-line)
                                        ; replaces kill-ring-save

;; ---------------------------------------------------------------------------
;;* Kill & Delete Commands - <f11> -  and <f11> DEL
;; - Function Keys - <f11> - Prefix ``<f11> -`` : Kill commands
;; - Function Keys - <f11> - Prefix ``<f11> DEL`` : delete commands
(define-pel-global-prefix pel:kill   (kbd "<f11> -"))
(define-pel-global-prefix pel:delete (kbd "<f11> DEL"))

(define-key pel:delete (kbd "DEL") 'c-hungry-delete-backwards)

(define-key pel:kill   "-"  'pel-toggle-show-copy-cut-text)
(define-key pel:kill   " "  'pel-kill-whitespace-at-point)
(define-key pel:delete " "  'pel-delete-whitespace-at-point)
(define-key pel:kill   "?"  'pel-ccp-info)
(define-key pel:delete "?"  'pel-ccp-info)
(define-key pel:kill   "c"  'pel-kill-char-at-point)
;; DEL
(define-key pel:kill   "w"  'pel-kill-word-at-point)
(define-key pel:delete "w"  'pel-delete-word-at-point)
(define-key pel:kill   "q"  'pel-kill-word-part)
(define-key pel:delete "q"  'pel-delete-word-part)
(define-key pel:kill   "."  'pel-kill-symbol-at-point)
(define-key pel:delete "."  'pel-delete-symbol-at-point)
(define-key pel:kill   ","  'pel-kill-symbol-part)
(define-key pel:delete ","  'pel-delete-symbol-part)
(define-key pel:kill   "a"  'pel-kill-from-beginning-of-line)
(define-key pel:delete "a"  'pel-delete-from-beginning-of-line)
(define-key pel:kill   "e" #'kill-line) ; also C-k
(define-key pel:delete "e"  'pel-delete-line)
(define-key pel:kill   "s"  'pel-kill-sentence-at-point)
(define-key pel:delete "s"  'pel-delete-sentence-at-point)
(define-key pel:kill   "b" #'backward-kill-paragraph)
(define-key pel:delete "b"  'pel-backward-delete-paragraph)
(define-key pel:kill   "h" #'kill-paragraph)
(define-key pel:delete "h"  'pel-delete-paragraph)
(define-key pel:kill   "H"  'pel-kill-paragraph-at-point)
(define-key pel:delete "H"  'pel-delete-paragraph-at-point)
(define-key pel:kill   "x"  'pel-kill-sexp-at-point)
(define-key pel:delete "x"  'pel-delete-sexp-at-point)
(define-key pel:kill   "[" #'backward-kill-sexp)
(define-key pel:delete "["  'pel-backward-delete-sexp)
(define-key pel:kill   "]" #'kill-sexp)
(define-key pel:delete "]"  'pel-delete-sexp)
(define-key pel:kill   "("  'pel-kill-list-at-point)
(define-key pel:delete "("  'pel-delete-list-at-point)
(define-key pel:kill   "f"  'pel-kill-function-at-point)
(define-key pel:delete "f"  'pel-delete-function-at-point)
(define-key pel:kill   "F"  'pel-kill-filename-at-point)
(define-key pel:delete "F"  'pel-delete-filename-at-point)
(define-key pel:kill   "u"  'pel-kill-url-at-point)
(define-key pel:delete "u"  'pel-delete-url-at-point)
(define-key pel:kill   "r" #'kill-rectangle)
(define-key pel:delete "r"  'pel-delete-rectangle)
(define-key pel:kill   ";"  'pel-kill-all-comments)
(define-key pel:delete ";"  'pel-delete-all-comments)
(define-key pel:delete "6"  'delete-indentation)
(define-key pel:delete "7"  'pel-join-next-line)
(define-key pel:delete (kbd "M-SPC")  'pel-delete-all-empty-lines)

(define-key pel:delete "*" #'delete-duplicate-lines)
(define-key pel:kill   "l"  'pel-kill-or-delete-marked-or-whole-line)
(define-key pel:kill   (kbd "C-k")  'pel-clean-kill-ring)

(when pel-emacs-is-graphic-p
  (global-set-key (kbd "s-x") 'pel-kill-or-delete-marked-or-whole-line)
  (global-set-key (kbd "C-K") 'pel-delete-line))
(global-set-key (kbd "C-w")   'pel-kill-or-delete-marked-or-whole-line)
;; Note: also assigned via pel-kp-subtract
;; (global-set-key (kbd "C-M-y") 'pel-replace-with-kill)  ; future

(global-set-key "\C-\\"         'pel-kill-from-beginning-of-line)

;; - Kill beginning of line
;; ------------------------
;; Note: the following binding does NOT work in Terminal.
(global-set-key [(meta delete)] 'kill-line)

;; - Delete whitespace between point and next non-whitespace
;; ---------------------------------------------------------
(global-set-key [(control shift delete)] #'kill-word)
(global-set-key [(control delete)]        'pel-delete-to-next-visible)
;; - Delete next word(s) and whitespace following it
;; -------------------------------------------------
(global-set-key (kbd "M-D")               'pel-kill-word-and-whitespace)

;; ---------------------------------------------------------------------------
;;** popup-kill-ring
;;   -----------------
;; View all kill-ring deletions in a pop-up menu, when M-y is typed.
;; Activate the popup-kill-ring in graphic mode only
;; because it does not seem to work in terminal mode.
;; It uses the pos-tip package.
(when (and pel-use-popup-kill-ring
           pel-emacs-is-graphic-p)
  ;; Note: pos-tip, required by popup-kill-ring is installed
  ;;       when popup-kill-ring is installed.
  (pel-ensure-package-elpa popup-kill-ring from: melpa)
  (define-key pel: (kbd "M-y") 'popup-kill-ring))

;;** browse-kill-ring
;;   ----------------
(when pel-use-browse-kill-ring
  ;; (pel-ensure-package-elpa browse-kill-ring from: melpa)
  (pel-install-github-file "pierre-rouleau/browse-kill-ring/master"
                           "browse-kill-ring.el")
  (pel-autoload-file browse-kill-ring for: browse-kill-ring
                     browse-kill-ring-default-keybindings)
  (define-key pel:kill (kbd "C-b")  'browse-kill-ring))


;; ---------------------------------------------------------------------------
;;* auto-completion - <f11> c
;; - Function Keys - <f11> - Prefix ``<f11> c`` :
(define-pel-global-prefix pel:auto-completion (kbd "<f11> c"))

(when pel-use-auto-complete
  (pel-ensure-package-elpa auto-complete from: melpa)
  (pel-autoload-file auto-complete for:
                     auto-complete-mode
                     global-auto-complete-mode))

(when pel-use-company
  (pel-ensure-package-elpa company from: melpa)
  (pel-autoload-file company for:
                     company-mode
                     global-company-mode))

(when pel-use-corfu
  (pel-ensure-package-elpa corfu from: melpa)
  (when pel-use-corfu-terminal
    (pel-install-file
     "https://codeberg.org/akib/emacs-corfu-terminal/raw/branch/master/corfu-terminal.el"
     "corfu-terminal.el")
    (pel-autoload-file corfu-terminal for:
                       corfu-terminal-mode)))

(when pel-use-orderless
  (pel-ensure-package-elpa orderless from: melpa)
  (pel-soft-require-or-warn orderless))

(when pel-use-prescient
    (pel-ensure-package-elpa prescient from: melpa))
(when pel-use-corfu-prescient
    (pel-ensure-package-elpa corfu-prescient from: melpa))
(when pel-use-company-prescient
    (pel-ensure-package-elpa company-prescient from: melpa))
(when pel-use-ivy-prescient
    (pel-ensure-package-elpa ivy-prescient from: melpa))

(define-key pel:auto-completion "=" 'pel-select-auto-complete-tool)
(define-key pel:auto-completion "?" 'pel-completion-info)

(when (or pel-use-auto-complete pel-use-company pel-use-corfu)
  (define-key pel:auto-completion "c"  'pel-complete)
  ;; TODO: when no autocompletion is active,
  ;;       re-install the binding that was present
  ;;       at the moment it was turned-on.
  (global-set-key (kbd "M-l") 'pel-complete))
;; (pel-defer-run global-company-mode after-load: company)

(declare-function keymap-set "keymap") ; introduced in Emacs 29.1.  Prevent
                                       ; warning when compiling with earlier
                                       ; version but used only in code that
                                       ; can only run under Emacs 29 or later
                                       ; either explicitly controlled here or
                                       ; in pel--options.el.

(when pel-emacs-30-or-later-p
  (define-key pel:auto-completion   "p"  'completion-preview-mode)
  (define-key pel:auto-completion   "P"  'global-completion-preview-mode)
  (with-eval-after-load 'completion-preview
    ;; Bindings that take effect when the preview is shown:
    ;; - Cycle the completion candidate that the preview shows
    (when (boundp 'completion-preview-active-mode-map)
      (keymap-set completion-preview-active-mode-map "M-n" 'completion-preview-next-candidate)
      (keymap-set completion-preview-active-mode-map "M-p" 'completion-preview-prev-candidate))))

(when pel-use-marginalia
  (pel-install-github-file "minad/marginalia/master"
                           "marginalia.el")
  (pel-autoload-file marginalia for:
                     marginalia-mode
                     marginalia-cycle)
  (defun pel-marginalia-symbols ()
    "Describe marginalia symbols."
    (interactive)
    (if (bound-and-true-p marginalia-mode)
        (describe-symbol 'marginalia--symbol-class)
      (user-error "Activate marginalia-mode first!")))
  (declare-function pel-marginalia-symbols "pel_keys")
  (define-pel-global-prefix pel:marginalia (kbd "<f11> c m"))
  (define-key pel:marginalia "m"  'marginalia-mode)
  (define-key pel:marginalia "c"  'marginalia-cycle)
  (define-key pel:marginalia "s"  'pel-marginalia-symbols)

  (with-eval-after-load 'marginalia
    (keymap-set minibuffer-local-map     "M-A" 'marginalia-cycle)
    (keymap-set completion-list-mode-map "M-A" 'marginalia-cycle))

  (when (and (eq pel-use-marginalia 'use-from-start)
             (fboundp 'marginalia-mode))
    (marginalia-mode)))

;; ---------------------------------------------------------------------------
;;* mark commands - <f11> .
;; - Function Keys - <f11> - Prefix ``<f11> .`` :

(define-pel-global-prefix pel:mark (kbd "<f11> ."))
(define-key pel:mark       " "         'pel-push-mark-no-activate)
(define-key pel:mark       "`"         'pel-jump-to-mark)
(define-key pel:mark       "."        #'exchange-point-and-mark)
(define-key pel:mark       ","         'pel-exchange-point-and-mark-no-activate)
(define-key pel:mark       "?"         'pel-mark-ring-stats)
(define-key pel:mark (kbd  "DEL")      'pel-popoff-mark-ring)
(define-key pel:mark (kbd  "<up>")     'pel-mark-line-up)
(define-key pel:mark (kbd  "<down>")   'pel-mark-line-down)
(define-key pel:mark       "M"        #'transient-mark-mode)
(define-key pel:mark       "b"        #'mark-whole-buffer)
(define-key pel:mark       "g"        #'pop-global-mark)
(define-key pel:mark       "h"        #'mark-paragraph)
(define-key pel:mark       "p"        #'mark-page)
(define-key pel:mark       "r"         'pel-cua-rectangle-mark)
(define-key pel:mark       "s"        #'set-mark-command)
(define-key pel:mark       "w"        #'mark-word)
(define-key pel:mark       "x"        #'mark-sexp)
;;
(global-set-key (kbd "M-`")            'pel-jump-to-mark)
(global-set-key (kbd "M-S-<up>")       'pel-mark-line-up)
(global-set-key (kbd "M-S-<down>")     'pel-mark-line-down)

(when pel-use-expand-region
  (pel-ensure-package-elpa expand-region from: melpa)
  (pel-autoload-file expand-region for: er/expand-region)
  (define-key pel:mark     "="  'er/expand-region)
  (global-set-key   (kbd "M-=") 'er/expand-region))

;; ---------------------------------------------------------------------------
;;* CUA mode setup
;; Activate the ability to use cua-rectangle-mark-mode without using
;; the CUA re-binding of C-c, C-v, C-x and C-z.

;; TODO: Keep this? Create a (persistent?) Hydra for this?
;;       Fix the pel-cua-rectangle-mark??
(global-set-key (kbd "<f11> R") #'cua-rectangle-mark-mode)
(global-set-key (kbd "<f11> [")  'pel-cua-move-rectangle-left)
(global-set-key (kbd "<f11> ]")  'pel-cua-move-rectangle-right)
(when pel-with-cua-paste
  (global-set-key (kbd "C-v")  'pel-overwrite-yank))

;; ---------------------------------------------------------------------------
;;* comment commands - <f11> ;
;; - Function Keys - <f11> - Prefix ``<f11> ;`` :

(define-pel-global-prefix pel:comment (kbd "<f11> ;"))
;;
(define-key pel:comment "A"    'pel-toggle-comment-auto-fill-only-comments)
(define-key pel:comment "B"           #'comment-box)
(define-key pel:comment (kbd  "DEL")   'pel-delete-all-comments)
(define-key pel:comment "-"            'pel-kill-all-comments)
(define-key pel:comment "k"           #'comment-kill)
(define-key pel:comment "l"           #'comment-line)
(define-key pel:comment "b"            'pel-comment-start)
(define-key pel:comment "m"            'pel-comment-middle)
(define-key pel:comment "e"            'pel-comment-end)
(define-key pel:comment "s"            'pel-comment-style)
(define-key pel:comment "u"            'uncomment-region)
(define-key pel:comment "D"            'pel-toggle-all-docstrings)
(define-key pel:comment "\""           'pel-hide/show-all-docstrings)
(define-key pel:comment "d"            'pel-toggle-docstring)
(define-key pel:comment "'"            'pel-hide/show-docstring)
(define-key pel:comment "?"            'pel-comment-show-variables)

(when pel-use-hide-comnt
  ;; Download and byte-compile hide-comnt.el if its not present
  ;; Do it after compiling pel_keys.el, when pel-init load pel_keys.
  (pel-install-github-file "emacsmirror/hide-comnt/master" "hide-comnt.el")
  (pel-autoload-file hide-comnt for:
                     hide/show-comments
                     hide/show-comments-toggle)
  (define-key pel:comment ";" 'hide/show-comments-toggle)
  (define-key pel:comment ":" 'hide/show-comments))

;; ---------------------------------------------------------------------------
;;* Hide/Show commands - <f11> H
;; - Function Keys - <f11> - Prefix ``<f11> H`` :
(define-pel-global-prefix pel:hide-show (kbd "<f11> H"))

(define-key pel:hide-show "I" 'pel-toggle-hide-indent)

(when pel-use-hide-lines
  (pel-ensure-package-elpa hide-lines from: melpa)
  (define-key pel:hide-show "0"         'pel-selective-display-unhide)
  (define-key pel:hide-show "1"         'pel-selective-display-at-1)
  (define-key pel:hide-show "h"         'hide-lines)
  (define-key pel:hide-show (kbd "M-l") 'hide-lines-matching)
  (define-key pel:hide-show (kbd "M-L") 'hide-lines-not-matching)
  (define-key pel:hide-show "A"         'hide-lines-show-all)
  (define-key pel:hide-show "B"         'hide-blocks)
  (define-key pel:hide-show (kbd "M-b") 'hide-blocks-matching)
  (define-key pel:hide-show (kbd "M-B") 'hide-blocks-not-matching))

(when pel-use-origami
  (pel-install-github-files "pierre-rouleau/origami.el/master"
                            ;; download/compile origami-parsers first because
                            ;; it is required by origami.el.
                            '("origami-parsers.el"
                              "origami.el"))
  (pel-autoload-file origami for:
                     origami-mode
                     global-origami-mode)

  (when pel-use-lsp-origami
    (pel-ensure-package-elpa lsp-origami from:  melpa))

  ;; TODO: find why using M-o for origami-mode prevents the <f11> M-/ F1, F2 and F3
  ;;       keys from working work properly.
  (define-key pel:hide-show "o" 'origami-mode)
  (define-key pel:hide-show "O" 'global-origami-mode)
  (defun pel--activate-origami ()
    "Activate origami-mode key map bindings."
    (when (boundp 'origami-mode-map)
      (define-key origami-mode-map (kbd "M-/ M-o") 'origami-open-node)
      (define-key origami-mode-map (kbd "M-/ O")   'origami-open-node-recursively)
      (define-key origami-mode-map (kbd "M-/ M-s") 'origami-show-node)
      (define-key origami-mode-map (kbd "M-/ M-c") 'origami-close-node)
      (define-key origami-mode-map (kbd "M-/ C")   'origami-close-node-recursively)
      (define-key origami-mode-map (kbd "M-/ M-t") 'origami-toggle-node)
      (define-key origami-mode-map (kbd "M-/ M->") 'origami-forward-toggle-node)
      (define-key origami-mode-map (kbd "M-/ TAB")  'origami-recursively-toggle-node)
      (define-key origami-mode-map (kbd "M-/ M-O") 'origami-open-all-nodes)
      (define-key origami-mode-map (kbd "M-/ M-C") 'origami-close-all-nodes)
      (define-key origami-mode-map (kbd "M-/ M-T") 'origami-toggle-all-nodes)
      (define-key origami-mode-map (kbd "M-/ M-.") 'origami-show-only-node)
      (define-key origami-mode-map (kbd "M-/ M-p") 'origami-previous-fold)
      (define-key origami-mode-map (kbd "M-/ M-n") 'origami-next-fold)
      (define-key origami-mode-map (kbd "M-/ f")   'origami-forward-fold)
      (define-key origami-mode-map (kbd "M-/ M-f") 'origami-forward-fold-same-level)
      (define-key origami-mode-map (kbd "M-/ M-b") 'origami-backward-fold-same-level)
      (define-key origami-mode-map (kbd "M-/ M-u") 'origami-undo)
      (define-key origami-mode-map (kbd "M-/ M-U") 'origami-redo)
      (define-key origami-mode-map (kbd "M-/ R")   'origami-reset)
      (when pel-use-hippie-expand
        (define-key origami-mode-map (kbd "M-/ M-/") 'hippie-expand))
      (when pel-use-hide-comnt
        (define-key origami-mode-map (kbd "M-/ M-;") 'hide/show-comments-toggle))
      (define-key origami-mode-map (kbd "M-/ M-d")   'pel-toggle-docstring)
      (define-key origami-mode-map (kbd "M-/ M-D")   'pel-toggle-all-docstrings))
    (declare-function pel--activate-origami "pel_keys"))

  (add-hook 'origami-mode-hook #'pel--activate-origami))

(when pel-use-yafolding
  (pel-install-github-file "pierre-rouleau/yafolding.el/master"
                           "yafolding.el")
  (pel-autoload-file yafolding for:
                     yafolding-get-indent-level
                     yafolding-show-all
                     yafolding-hide-all
                     yafolding-toggle-all
                     yafolding-hide-element
                     yafolding-show-element
                     yafolding-toggle-element
                     yafolding-go-parent-element
                     yafolding-hide-parent-element))

;; ---------------------------------------------------------------------------
;;* Help /apropos/info commands - <f11> ?
;; - Function Keys - <f11> - Prefix ``<f11> ?`` :

;; pel:help prefix is defined at the beginning of the <f11> section to allow
;; insertion of help under that prefix, later when logic dictates that
;; appropriate functionality is available.
;;
;; To help keep track what keay are used, the list of key under the pel:help
;; prefix are shown below.
;;
;;   Used `pel:help' keys:  . ? A a b c d e f i k m p P s S w X

(define-key pel:help (kbd "TAB") 'pel-show-indent)
(define-key pel:help (kbd "M-c") 'pel-show-active-completion-mode)
(define-key pel:help "." 'pel-mark-ring-stats)
(define-key pel:help "m"  #'man)
(define-key pel:help "w"  #'woman)
(define-key pel:help "?"  'pel-show-major-mode)
(define-key pel:help "/"  'pel-mode-setup-info)
(define-key pel:help "$"  'pel-spell-show-use)
(define-key pel:help "f"  'which-function-mode)
(define-key pel:help "F"  'pel-show-function)
(define-key pel:help "S"  'pel-show-symbol)
(define-key pel:help "P"  'pel-help-pdfs-dir)
(define-key pel:help "p"  'pel-help-pdf-select)
(define-key pel:help "v"  'pel-version)

(global-set-key (kbd "<M-f8>")   #'man)
(global-set-key (kbd "<M-S-f8>") 'pel-man-at-point)
(global-set-key (kbd "<C-f8>") #'woman)

(pel-autoload-file pel-help for:
                   pel-show-kill-ring
                   pel-show-major-mode)

(when pel-use-ascii-table
  (pel-ensure-package-elpa ascii-table from: melpa)
  (pel-autoload-file ascii-table for: ascii-table)
  (define-key pel:help "A" 'ascii-table))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Help Apropos commands - <f11> ? a
;; - Function Keys - <f11> - Prefix ``<f11> ? a`` :

(define-pel-global-prefix pel:apropos (kbd "<f11> ? a"))
(define-key pel:apropos "a"  #'apropos)
(define-key pel:apropos "c"  #'apropos-command)
(define-key pel:apropos "d"  #'apropos-documentation)
(define-key pel:apropos "L"  #'apropos-library)
(define-key pel:apropos "l"  #'apropos-local-variable)
(define-key pel:apropos "o"  #'apropos-user-option)
(define-key pel:apropos "u"  #'apropos-value)
(define-key pel:apropos "v"  #'apropos-variable)

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Emacs Bug Db Browsing - <f11> ? b
;; - Function Keys - <f11> - Prefix ``<f11> ? b`` :

(when pel-use-debbugs
  (define-pel-global-prefix pel:emacs-bugs (kbd "<f11> ? b"))
  (pel-ensure-package-elpa debbugs from: gnu)
  (define-key pel:emacs-bugs "a" 'debbugs-gnu)
  (define-key pel:emacs-bugs "s" 'debbugs-gnu-search)
  (define-key pel:emacs-bugs "u" 'debbugs-gnu-usertags)
  (define-key pel:emacs-bugs "p" 'debbugs-gnu-patches)
  (define-key pel:emacs-bugs "b" 'debbugs-gnu-bugs)
  (define-key pel:emacs-bugs "t" 'debbugs-gnu-tagged)
  (define-key pel:emacs-bugs "A" 'debbugs-org)
  (define-key pel:emacs-bugs "S" 'debbugs-org-search)
  (define-key pel:emacs-bugs "P" 'debbugs-org-patches)
  (define-key pel:emacs-bugs "B" 'debbugs-org-bugs)
  (define-key pel:emacs-bugs "T" 'debbugs-org-tagged))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Help Info commands - <f11> ? i
;; - Function Keys - <f11> - Prefix ``<f11> ? i`` :

(define-pel-global-prefix pel:info (kbd "<f11> ? i"))
(define-key pel:info "a"  #'info-apropos)
(define-key pel:info "i"  #'info)
(define-key pel:info "m"  #'info-display-manual)

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Describe Commands - <f11> ? d
;; - Function Keys - <f11> - Prefix ``<f11> ? d`` :

(define-pel-global-prefix pel:describe (kbd "<f11> ? d"))
(define-key pel:describe "$"  'pel-spell-show-use)
(define-key pel:describe "a"  'pel-show-face-at-point)
(define-key pel:describe "c" #'list-colors-display)
(define-key pel:describe (kbd "M-c") #'list-coding-systems)
(define-key pel:describe (kbd "M-C")  'pel-list-coding-categories)
(when pel-emacs-28-or-later-p
  (define-key pel:describe "d" 'shortdoc)
  (define-key pel:describe (kbd "<f5>") 'describe-repeat-maps))
(define-key pel:describe "e"  'pel-show-buffer-file-encoding)
(define-key pel:describe "C" #'describe-coding-system)
(define-key pel:describe "F" #'list-faces-display)
(define-key pel:describe "f"  'pel-show-window-filename-or-buffer-name)
(define-key pel:describe "H" #'list-command-history)
(define-key pel:describe "i" #'list-input-methods)
(define-key pel:describe "k"  'pel-show-kill-ring)
(define-key pel:describe "l" #'what-line)
(define-key pel:describe "p" #'what-cursor-position)
(define-key pel:describe "P"  'pel-what-cursor-position)
(define-key pel:describe "s"  'pel-show-char-syntax)
(define-key pel:describe "w"  'pel-show-window-info)

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Emacs Information Commands - <f11> ? e
;; - Function Keys - <f11> - Prefix ``<f11> ? e`` :
;; Used keys:
;; B C M P
;; b c h i l m o p r s t u v x ? .
;; C-p
;; M-p M-S
;; <f2> <M-S-f9>

(unless pel-emacs-28-or-later-p
  ;; hierarchy.el was integrated in Emacs as of Emacs 28.1
  ;; PEL uses it, install the original package in utils on Emacs < 28
  ;; on: https://github.com/DamienCassou/hierarchy
  (pel-install-github-file "DamienCassou/hierarchy/refs/heads/master"
                           "hierarchy.el")
  (pel-autoload-file hierarchy for: hierarchy))

(define-pel-global-prefix pel:emacs (kbd "<f11> ? e"))
(define-key pel:emacs (kbd "C-p") #'list-processes)
(define-key pel:emacs (kbd "C-t") #'list-timers)
(define-key pel:emacs "B"  'pel-emacs-bug-info)
(define-key pel:emacs "b"  'pel-emacs-buffer-stats)
(define-key pel:emacs "c"  'pel-emacs-command-stats)
(define-key pel:emacs "C"  'pel-emacs-config-features)
(define-key pel:emacs "f"  'pel-hier-face)
(define-key pel:emacs "h"  'pel-hier-modes)
(define-key pel:emacs "i"  'pel-imenu-print-vars)
(define-key pel:emacs "o"  'pel-outline-print-vars)
(define-key pel:emacs "r"  'pel-open-emacs-refcard)
(define-key pel:emacs "s" #'list-load-path-shadows)
(define-key pel:emacs "t"  'pel-show-init-time)
(define-key pel:emacs "u" #'emacs-uptime)
(define-key pel:emacs "v" #'emacs-version)
(define-key pel:emacs "V"  'pel-emacs-version-info)
(define-key pel:emacs "x"  'pel-emacs-executable)
(define-key pel:emacs "?"  'pel-package-info)
(define-key pel:emacs "."  'pel-syntax-at-point)
(define-key pel:emacs (kbd "M-S") 'pel-setup-info)
(define-key pel:emacs (kbd "<f2>") 'pel-setup-info-dual-environment)

(global-set-key (kbd "<M-S-f9>")  'pel-show-init-time)
(define-key pel:emacs "l"  'pel-emacs-load-stats)
(define-key pel:emacs "m"  'pel-emacs-mem-stats)
(when pel-emacs-28-or-later-p
  (define-key pel:emacs "M"  'memory-report))
(define-key pel:emacs "p" 'pel-emacs-load-path)
(define-key pel:emacs "P" 'list-packages)
(define-key pel:emacs (kbd "M-p") 'pel-process-tree)

;; Profiling support: esup
(when (and pel-use-esup
           pel-emacs-is-graphic-p)
  (pel-ensure-package-elpa esup from: melpa)
  (pel-autoload-file esup for: esup)
  (define-key pel:emacs "P"  'esup))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Emacs analyze - <f11> ? e a
;; - Function Keys - <f11> - Prefix ``<f11> ? e a`` :

(define-pel-global-prefix pel:emacs-analyze (kbd "<f11> ? e a"))
(define-key pel:emacs-analyze "l" 'pel-show-lisp-control-variables)

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Information on Keys - <f11> ? k
;; - Function Keys - <f11> - Prefix ``<f11> ? k`` :

(define-pel-global-prefix pel:keys (kbd "<f11> ? k"))
(define-key pel:keys "#"  'pel-show-mac-numlock)
(define-key pel:keys "l" #'view-lossage)
(define-key pel:keys "m" #'describe-mode)

(when pel-use-free-keys
  (pel-ensure-package-elpa free-keys from: melpa)
  (pel-autoload-file free-keys for: free-keys)
  (define-key pel:keys "f" #'free-keys))

(when pel-use-bind-key
  (pel-ensure-package-elpa bind-key from: melpa)
  (pel-autoload-file bind-key for: describe-personal-keybindings)
  (define-key pel:keys "b" #'describe-personal-keybindings))

(when pel-use-which-key
  ;; List key completions: help show the f11 bindings.
  ;; When requested, delay a little to speed init time.
  ;; Note that "<f11> ? k k" will execute autoloaded
  ;; command which-key-show-major-mode which will force
  ;; loading and ensure the key mode if it's not already loaded.
  (unless pel-emacs-30-or-later-p
    ;; which-key is part of Emacs since Emacs 30
    (pel-ensure-package-elpa  which-key from: melpa))
  (pel-require-after-init which-key 1)
  (pel-autoload-file which-key for:
                     which-key-mode
                     which-key-show-major-mode)
  (define-key pel:keys  "K"  'which-key-mode)
  (define-key pel:keys  "k"  'which-key-show-major-mode)
  (pel-eval-after-load which-key
    (which-key-mode 1)))

(when (boundp 'pel-use-helm_descbinds)
  (setq pel-use-helm-descbinds pel-use-helm_descbinds)
  (display-warning 'pel_keys "\
PEL CUSTOMIZATION WARNING: Please rename pel-use-helm_descbinds \
to pel-use-helm-descbinds"
                   :warning))
(when pel-use-helm-descbinds
  (pel-ensure-package-elpa helm-descbinds from: melpa)
  (when (eq pel-use-helm-descbinds 'bind-to-F1-b)
    (global-set-key (kbd "C-h b") 'helm-descbinds))
  (define-key pel:keys "B" 'helm-descbinds-mode))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;*** Keycast and key logging - <f11? ? k a
;;    -----------------------
(when pel-use-keycast
  (pel-ensure-package-elpa keycast from: melpa)
  (define-pel-global-prefix pel:keycast (kbd "<f11> ? k a"))
  (pel-autoload-file keycast for:
                     keycast-mode-line-mode
                     keycast-header-line-mode
                     keycast-tab-bar-mode)
  (define-key pel:keycast "m" 'keycast-mode-line-mode)
  (define-key pel:keycast "h" 'keycast-header-line-mode)
  (define-key pel:keycast "t" 'keycast-tab-bar-mode)
  (when pel-emacs-is-graphic-p
    (pel-autoload-file keycast for: keycast-log-mode)
    (define-key pel:keycast "f" 'keycast-log-mode)))

;; [:todo 2025-09-19, by Pierre Rouleau:  fix command-log-mode does not seem to work]
(when pel-use-command-log-mode
  (define-pel-global-prefix pel:command-log (kbd "<f11> ? k c"))
  (pel-install-github-file "pierre-rouleau/command-log-mode/master"
                           "command-log-mode.el")
  (pel-autoload-file command-log-mode for:
                     command-log-mode
                     global-command-log-mode)
  (define-key pel:command-log "c" 'command-log-mode)
  (define-key pel:command-log "C" 'global-command-log-mode)
  (pel-eval-after-load command-log-mode
    (define-key pel:command-log "o" 'clm/open-command-log-buffer)
    (define-key pel:command-log "." 'clm/close-command-log-buffer)
    (define-key pel:command-log "/" 'clm/toggle-log-all)))

(when pel-use-interaction-log-mode
  (define-pel-global-prefix pel:interaction-log (kbd "<f11> ? k i"))
  (pel-ensure-package-elpa interaction-log from: melpa)
  (defun pel-interaction-log-buffer ()
    "Show interaction log buffer."
    (interactive)
    (when (boundp 'ilog-buffer-name)
      (display-buffer ilog-buffer-name)))
  (pel-autoload-file interaction-log for:
                     interaction-log-mode)
  (define-key pel:interaction-log "i" 'interaction-log-mode)
  (define-key pel:interaction-log "b" 'pel-interaction-log-buffer)
  (define-key pel:interaction-log "f" 'ilog-show-in-new-frame)
  (define-key pel:interaction-log "n" 'ilog-toggle-display-buffer-names)
  (define-key pel:interaction-log "v" 'ilog-toggle-view))

;; -----------------------------------------------------------------------------
;;* Spell Check - <f11> $
;; - Function Keys - <f11> - Prefix ``<f11> $`` :

;; Install popup for the terminal spell-check menu.
(when (pel-emacs-is-a-tty-p)
  (pel-ensure-package-elpa popup from: melpa)
  (autoload 'pel-spell-init "pel-spell"))

(define-pel-global-prefix pel:spell (kbd "<f11> $"))
;;
(autoload 'ispell-check-version "ispell")
(declare-function pel-spell-init-from-user-option "pel-spell")
(pel-eval-after-load ispell
  (pel-spell-init-from-user-option))

(define-key pel:spell "." #'ispell)
(define-key pel:spell ";" #'ispell-comments-and-strings)
(define-key pel:spell "?"  'pel-spell-show-use)
(define-key pel:spell "D"  'pel-spell-change-dictionary)
(define-key pel:spell "F" #'flyspell-mode)
(define-key pel:spell "K" #'ispell-kill-ispell)
(define-key pel:spell "P" #'flyspell-prog-mode)
(define-key pel:spell "b" #'ispell-buffer)
(define-key pel:spell "m" #'ispell-message)
(define-key pel:spell "r" #'ispell-region)
(define-key pel:spell "v" #'ispell-check-version)
(define-key pel:spell "$" 'flyspell-correct-word-before-point)
(define-key pel:spell (kbd "M-f") 'pel-spell-toggle-prevent-flyspell)

(defun pel-flyspell-auto-correct-previous-word (position)
  "Flyspell previous word from POSITION if flyspell mode is active.
See `flyspell-auto-correct-previous-word' for more info."
  (interactive "d")
  (if (and (fboundp 'flyspell-auto-correct-previous-word)
           (or (and (boundp 'flyspell-mode) flyspell-mode)
               (and (boundp 'flyspell-prog-mode) flyspell-prog-mode)))
      (flyspell-auto-correct-previous-word position)
    (user-error "Activate flyspell first!")))
(define-key pel: "\\"  'pel-flyspell-auto-correct-previous-word)

;;Activate Flyspell for modes identified by PEL customization
;;
(declare-function pel-spell-maybe-activate-flyspell "pel-spell")
(pel-add-hook-for 'pel-modes-activating-flyspell-mode
                  #'pel-spell-maybe-activate-flyspell)

(declare-function pel-spell-maybe-activate-flyspell-prog "pel-spell")
(pel-add-hook-for 'pel-modes-activating-flyspell-prog-mode
                  #'pel-spell-maybe-activate-flyspell-prog)

;; ---------------------------------------------------------------------------
;;* bookmark commands - <f11> '
;; - Function Keys - <f11> - Prefix ``<f11> '`` :

(define-pel-global-prefix pel:bookMark (kbd "<f11> '"))
(define-key pel:bookMark (kbd "M-?")  'pel-bookmark-info)
(define-key pel:bookMark (kbd "M-f")  'pel-bookmark-set-file)
(define-key pel:bookMark "b" #'bookmark-jump)
(define-key pel:bookMark "B" #'bookmark-jump-other-window)
(define-key pel:bookMark "d" #'bookmark-delete)
(define-key pel:bookMark "F" #'bookmark-insert)
(define-key pel:bookMark "f" #'bookmark-insert-location)
(define-key pel:bookMark "L" #'bookmark-load)
(define-key pel:bookMark "l" #'bookmark-bmenu-list)
(define-key pel:bookMark "m" #'bookmark-set)
(define-key pel:bookMark "M" #'bookmark-set-no-overwrite)
(define-key pel:bookMark "r" #'bookmark-rename)
(define-key pel:bookMark "s" #'bookmark-save)
(define-key pel:bookMark "w" #'bookmark-write)


;;** Visible Bookmark (bm.el)
;;    ------------------------
;; configure bm package to be loaded only on first use.
(when pel-use-bm
  (pel-ensure-package-elpa bm from: melpa)
  (pel-autoload-file bm for:
                     bm-next
                     bm-previous
                     bm-show-all
                     bm-toggle
                     bm-buffer-save
                     bm-buffer-restore)
  (global-set-key (kbd "<f2> <f2>")  'bm-next)
  (define-key pel:bookMark "'"  'bm-toggle) ; toggle visible bookmark
  (define-key pel:bookMark "?"  'bm-show-all)
  (define-key pel:bookMark "n"  'bm-next)
  (define-key pel:bookMark "p"  'bm-previous)

  ;; Ensure that bm restores bookmark when it loads.
  (defvar bm-restore-repository-on-load) ;  Prevent byte-compiler warnings
  (setq bm-restore-repository-on-load t)

  (pel-eval-after-load bm
    ;;  Prevent lint warnings using empty defvar
    ;; Allow cross-buffer 'next'
    (pel-setq bm-cycle-all-buffers t)

    ;; where to store persistent files
    (pel-setq bm-repository-file "~/.emacs.d/bm-repository")

    ;; save bookmarks
    (pel-setq-default bm-buffer-persistence t)

    ;; Loading the repository from file when on start up.
    (declare-function bm-repository-load "bm" (&optional file))
    (pel-defer-run bm-repository-load)

    ;; Saving bookmarks
    (add-hook 'kill-buffer-hook #'bm-buffer-save)

    ;; Saving the repository to file on exit.
    ;; kill-buffer-hook is not called when Emacs is killed, so we
    ;; must save all bookmarks first.
    (defun pel--activate-saving-bookmarks ()
      "Save all bookmarks."
      (when (and (fboundp 'bm-buffer-save-all)
                 (fboundp 'bm-repository-save))
        (bm-buffer-save-all)
        (bm-repository-save)))
    (declare-function pel--activate-saving-bookmarks "pel_keys")
    (add-hook 'kill-emacs-hook #'pel--activate-saving-bookmarks)

    ;; The `after-save-hook' is not necessary to use to achieve persistence,
    ;; but it makes the bookmark data in repository more in sync with the file
    ;; state.
    (add-hook 'after-save-hook #'bm-buffer-save)

    ;; Restoring bookmarks
    (add-hook 'find-file-hook    #'bm-buffer-restore)
    (add-hook 'after-revert-hook #'bm-buffer-restore)

    ;; The `after-revert-hook' is not necessary to use to achieve persistence,
    ;; but it makes the bookmark data in repository more in sync with the file
    ;; state. This hook might cause trouble when using packages
    ;; that automatically reverts the buffer (like vc after a check-in).
    ;; This can easily be avoided if the package provides a hook that is
    ;; called before the buffer is reverted (like `vc-before-checkin-hook').
    ;; Then new bookmarks can be saved before the buffer is reverted.
    ;; Make sure bookmarks is saved before check-in (and revert-buffer)
    (add-hook 'vc-before-checkin-hook #'bm-buffer-save)))

;; ---------------------------------------------------------------------------
;;* Indentation - <f11> tab
;; - Function Keys - <f11> - Prefix ``<f11> <tab>`` :

;; More powerful indent-rigidly: pel-indent-rigidly
;; ------------------------------------------------
;; the pel-indent-rigidly does the same as the original command
;; but also allow indenting the current line even if nothing is marked.
(global-set-key [remap indent-rigidly] 'pel-indent-rigidly)

;; Add indented line below
(global-set-key  (kbd "<M-RET>") 'pel-newline-and-indent-below)
(define-key pel: (kbd "<M-RET>") 'pel-toggle-newline-indent-align)
;; See ``<f11> t a ?`` to show the state.

(define-pel-global-prefix pel:indent (kbd "<f11> TAB"))
(define-key pel:indent "?"             'pel-show-indent)
(define-key pel:indent "e"            #'edit-tab-stops)
(define-key pel:indent "m"             'pel-toggle-indent-tabs-mode)
(define-key pel:indent "r"            #'indent-relative)
(define-key pel:indent "c"             'pel-indent-lines)
(define-key pel:indent "C"             'pel-unindent-lines)
(define-key pel:indent "w"             'pel-set-tab-width)
(define-key pel:indent (kbd "TAB")     'pel-indent-rigidly)
(define-key pel:indent (kbd "<RET>")   'pel-newline-and-indent-below)
(when pel-use-tbindent
  (pel-ensure-package-elpa tbindent from: melpa)
  (define-pel-global-prefix pel:indent-with (kbd "<f11> TAB i"))
  (define-key pel:indent-with "m" 'tbindent-mode))

(global-set-key (kbd "<C-M-i>") 'pel-unindent-lines)

;; -- dtrt-indent
(when pel-use-dtrt-indent
  (pel-ensure-package-elpa dtrt-indent from: melpa)

  ;; CAUTION: do NOT customize `dtrt-indent-global-mode' user-option: to
  ;; prevent adding a (dtrt-indent-global-mode ...) form into your
  ;; emacs-customization.el file: that would force the dtrt-indent.el file to
  ;; be loaded regardless of the setting!
  ;; - Ref: my bug report: https://github.com/jscheid/dtrt-indent/issues/95
  ;;
  ;; Defer global-mode activation until the first file is actually opened.
  ;; This avoids loading dtrt-indent during no-file startup.
  ;; Once the hook fires it removes itself; the global mode then handles
  ;; all subsequently created buffers automatically via after-change-major-mode-hook.
  (defun pel--enable-dtrt-indent-global-mode ()
    "Enable `dtrt-indent-global-mode' on first file visit, then self-remove."
    (remove-hook 'find-file-hook #'pel--enable-dtrt-indent-global-mode)
    (when (fboundp 'dtrt-indent-global-mode)
      (dtrt-indent-global-mode 1)
      (define-pel-global-prefix pel:indent-dtrt (kbd "<f11> TAB d"))
      (define-key pel:indent-dtrt "d" 'dtrt-indent-try-set-offset)
      (define-key pel:indent-dtrt "D" 'dtrt-indent-set)
      (define-key pel:indent-dtrt "u" 'dtrt-indent-undo)
      (define-key pel:indent-dtrt "?" 'dtrt-indent-diagnosis)))
  (declare-function pel--enable-dtrt-indent-global-mode "pel_keys")
  ;;
  (add-hook 'find-file-hook #'pel--enable-dtrt-indent-global-mode))

;; -- indent-bars
(when pel-use-indent-bars
  (pel-ensure-package-elpa indent-bars from: gnu)
  (define-pel-global-prefix pel:indent-bars (kbd "<f11> TAB b"))
  (define-key pel:indent-bars "b" 'indent-bars-mode)
  (define-key pel:indent-bars "r" 'indent-bars-reset)
  (define-key pel:indent-bars "s" 'indent-bars-reset-styles))

;; -- indent-tools
(when pel-use-indent-tools
  ;; Note: `indent-tools-hydra/body' is bound to <f7> TAB inside
  ;;       the pel__hydra.el: only when pel-use-hydra is active.
  ;; Use my fork: it fixes warnings.

  (pel-install-github-file "pierre-rouleau/indent-tools/master" "indent-tools.el")
  (pel-autoload-file indent-tools for: indent-tools-hydra/body))

;; -- smart-tabs
(when pel-use-smart-tabs
  ;; (pel-ensure-package-elpa smart-tabs-mode from: melpa)
  ;; Use my fork instead of the melpa registered project until the main
  ;; project integrates the fixes provided by many people.
  ;;
  ;; Install it inside utils and explicitly autoload it.
  (pel-install-github-file "pierre-rouleau/smarttabs/master"
                           "smart-tabs-mode.el")
  (pel-autoload-file smart-tabs-mode for:
                     smart-tabs-mode
                     smart-tabs-mode-enable
                     smart-tabs-advice
                     smart-tabs-insinuate)
  (define-key pel:indent (kbd "M-s") 'smart-tabs-mode))

;; -- smart-shift
(when pel-use-smart-shift
  (pel-ensure-package-elpa smart-shift from: melpa)
  (define-key pel:indent "s" 'smart-shift-mode)
  (define-key pel:indent "S" 'global-smart-shift-mode)

  (defun pel--setup-smart-shift ()
    "Set key bindings for smart-shift."
    (defvar smart-shift-mode-map)
    (let ((map smart-shift-mode-map))
      (when pel-smart-shift-keybinding
        (cond
         ((eq pel-smart-shift-keybinding 'control-cursor)
          (define-key map (kbd "C-c <C-left>") 'smart-shift-left)
          (define-key map (kbd "C-c <C-right>") 'smart-shift-right)
          (define-key map (kbd "C-c <C-up>") 'smart-shift-up)
          (define-key map (kbd "C-c <C-down>") 'smart-shift-down))
         ((eq pel-smart-shift-keybinding 'f9)
          (define-key map (kbd "<f9> <left>") 'smart-shift-left)
          (define-key map (kbd "<f9> <right>") 'smart-shift-right)
          (define-key map (kbd "<f9> <up>") 'smart-shift-up)
          (define-key map (kbd "<f9> <down>") 'smart-shift-down))))))
  (declare-function pel--setup-smart-shift "pel_keys")

  (add-hook 'smart-shift-mode-hook #'pel--setup-smart-shift))

;; ---------------------------------------------------------------------------
;;* Windows scroll commands - <f11> |
;; - Function Keys - <f11> - Prefix ``<f11> |`` :
;;
;; - Scrolling up & down without moving point
;; ------------------------------------------
;; - uses: pel-scroll
;;
;; Cursor-Keys:
;; - Implement a simple/fast single line scrolling that
;;   also support the dual window scroll lock.
;;   Assigned to multiple key-chords to make it easy to use
;;   in multiple situations:
;;   - Meta up/down

(global-set-key (kbd "<M-down>")   'pel-scroll-up)  ; scroll text up: toward small line number
(global-set-key (kbd "<M-up>")    'pel-scroll-down) ; scroll text down: toward large line number
;; and with the mouse in terminal mode
(when (pel-emacs-is-a-tty-p)
  ;; activate mouse-based scrolling
  (global-set-key (kbd "<mouse-4>") 'pel-scroll-down)
  (global-set-key (kbd "<mouse-5>") 'pel-scroll-up))

(define-pel-global-prefix pel:scroll (kbd "<f11> |"))
;;
(define-key pel:scroll "|"  'pel-toggle-scroll-sync)
(define-key pel:scroll "+"  'pel-add-window-to-scroll-sync)
(define-key pel:scroll "-"  'pel-remove-window-from-scroll-sync)
(define-key pel:scroll (kbd "<up>")   'pel-scroll-down-only-this)
(define-key pel:scroll (kbd "<down>") 'pel-scroll-up-only-this)
(define-key pel:scroll (kbd "<left>") 'pel-scroll-right)
(define-key pel:scroll (kbd "<right>") 'pel-scroll-left)
(define-key pel:scroll "{" 'pel-scroll-right)
(define-key pel:scroll "}" 'pel-scroll-left)
(define-key pel:scroll "a" #'scroll-all-mode)
(define-key pel:scroll "f" #'follow-mode)
(define-key pel:scroll "l" #'scroll-lock-mode)
(define-key pel:scroll "t"  'auto-revert-tail-mode)
(when pel-emacs-is-graphic-p
  (define-pel-global-prefix pel:scroll-bar (kbd "<f11> | B"))
  (define-key pel:scroll-bar "H"  'horizontal-scroll-bar-mode)
  (define-key pel:scroll-bar "h"  'toggle-horizontal-scroll-bar)
  (define-key pel:scroll-bar "V"  'scroll-bar-mode)
  (define-key pel:scroll-bar "v"  'toggle-scroll-bar))

(when pel-use-smooth-scrolling
  (pel-ensure-package-elpa smooth-scrolling from: melpa)
  (pel-autoload-file smooth-scrolling for: smooth-scrolling-mode)
  (define-key pel:scroll "s" 'smooth-scrolling-mode)
  (pel-eval-after-load smooth-scrolling
    (smooth-scrolling-mode 1))
  ;; activate smooth scrolling after startup
  (pel-require-after-init smooth-scrolling 2))

;; ---------------------------------------------------------------------------
;;* Abbreviations Commands - <f11> a
;; - Function Keys - <f11> - Prefix ``<f11> a`` :

(define-pel-global-prefix pel:abbrev (kbd "<f11> a"))

(defvar dabbrev-friend-buffer-function) ; prevent warning
(setq dabbrev-friend-buffer-function pel-dabbrev-friend-buffer-function)
(when pel-use-hippie-expand
  (global-set-key [remap dabbrev-expand] 'hippie-expand)
  (setq hippie-expand-try-functions-list pel-hippie-expand-try-functions))

;; Delay loading the abbreviation lists as this can slowdown Emacs startup
(defun pel--activate-abbrev-mode ()
  "Activate `abbrev-mode'."
  (define-key pel:abbrev "a" #'abbrev-mode)

  (pel-add-hook-for 'pel-modes-activating-abbrev-mode #'abbrev-mode)
  (when (bound-and-true-p pel--cached-abbrev-file-name)
    (setq abbrev-file-name pel--cached-abbrev-file-name)
    (quietly-read-abbrev-file nil))
  ;; If files were on the command line when Emacs started buffers may
  ;; have been opened before this function runs.  Make sure all opened
  ;; buffers that should have abbrev-mode active have it active.
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (memq major-mode pel-modes-activating-abbrev-mode)
        (abbrev-mode 1)))))
;;
(if (bound-and-true-p pel--cached-abbrev-file-name)
    ;; If PEL is informed to delay load the abbreviation file
    ;; do it silently 2 seconds of idle later.
    (run-at-time "2 sec" nil (function pel--activate-abbrev-mode))
  ;; Otherwise do it right away.
  (pel--activate-abbrev-mode))

;; Complete key map.
(define-key pel:abbrev "?"   'pel-abbrev-info)
(define-key pel:abbrev "X"   'pel-extract-abbrev-definitions)
(define-key pel:abbrev "e"  #'expand-abbrev)
(define-key pel:abbrev "E"  #'expand-region-abbrevs)
(define-key pel:abbrev "g"  #'add-global-abbrev)
(define-key pel:abbrev "G"  #'define-global-abbrev)
(define-key pel:abbrev "L"  #'define-mode-abbrev)
(define-key pel:abbrev "i"  #'insert-abbrevs)
(define-key pel:abbrev "l"  #'add-mode-abbrev)
(define-key pel:abbrev (kbd "M-l")  #'list-abbrevs)
(define-key pel:abbrev (kbd "M-e")  #'edit-abbrevs)
(define-key pel:abbrev "r"  #'read-abbrev-file)
(define-key pel:abbrev "s"  #'write-abbrev-file)
(define-key pel:abbrev "u"  #'unexpand-abbrev)
(define-key pel:abbrev "$"   'pel-ispell-word-then-abbrev)
(define-key pel: (kbd "M-$") 'pel-ispell-word-then-abbrev)
(define-key pel:abbrev "/"   'dabbrev-expand)
(define-key pel:abbrev "c"   'dabbrev-completion)

;; ---------------------------------------------------------------------------
;;* Buffer Commands - <f11> b
;; - Function Keys - <f11> - Prefix ``<f11> b`` :
;; Used keys:
;;   - [ ]
;;   C-c
;;   M-a M-p
;;   ?
;;   I K R S U V X
;;   a b c f h i k l n o p r s v x

(define-pel-global-prefix pel:buffer (kbd "<f11> b"))
(define-pel-global-prefix pel:text-to (kbd "<f11> b t"))

(define-key pel:buffer "B"  #'buffer-menu)
(define-key pel:buffer "m"  #'buffer-menu-open)
(define-key pel:buffer "-"  #'ruler-mode)
(define-key pel:buffer "="  #'diff-buffer-with-file)
(define-key pel:buffer (kbd "M-=")  #'ediff-current-file)
(define-key pel:buffer "a"   'pel-show-all-buffers)
(define-key pel:buffer "c"  #'clone-buffer)
(define-key pel:buffer "k"  #'kill-current-buffer)
(define-key pel:buffer "l"   'pel-switch-to-last-used-buffer)
(define-key pel:buffer "n"  #'next-buffer)
(define-key pel:buffer "?"   'pel-emacs-buffer-stats)
(when pel-use-org
  (define-key pel:buffer "o" 'org-switchb))
(define-key pel:buffer "p"  #'previous-buffer)
(define-key pel:buffer "r"  #'read-only-mode)
(define-key pel:buffer "s"   'bs-show)
(define-key pel:buffer "S"   'bs-customize)
(define-key pel:buffer "v"  #'view-mode)
(define-key pel:buffer "V"  #'view-buffer)
(define-key pel:buffer "R"  #'rename-buffer)
(define-key pel:buffer "U"  #'rename-uniquely)
(define-key pel:buffer (kbd "M-x") 'hexl-mode)
(define-key pel:buffer "."  'pel-bs-next)
(define-key pel:buffer ","  'pel-bs-previous)
(define-key pel:buffer "]"  'pel-smb-next)
(define-key pel:buffer "["  'pel-smb-previous)
(define-key pel:buffer "L"  'emacs-lock-mode)


(define-key pel:text-to "a"  #'append-to-buffer)
(define-key pel:text-to "p"  #'prepend-to-buffer)
(define-key pel:text-to "c"  #'copy-to-buffer)
(define-key pel:text-to "i"  #'insert-buffer)
(define-key pel:text-to "f"  #'append-to-file)

;; Add key bindings inside the Buffer Selection Mode.
(declare-function pel-bs-init "pel-buffer" ())
(add-hook 'bs-mode-hook #'pel-bs-init)

(when pel-use-popup-switcher
  (define-key pel:buffer "b" 'psw-switch-buffer))
;; Reserved            "h"  highlight prefix
;; Reserved            "I"  indirect buffer prefix
;; Reserved            "x"   (see declarations below with pel-use-nhexl-mode)
;; Reserved            "X"

(when pel-use-iflipb
  ;; All key bindings are inside the pel-∑buffer Hydra
  (pel-ensure-package-elpa iflipb from: melpa)
  (define-key pel:buffer (kbd "C-n")  'iflipb-next-buffer)
  (define-key pel:buffer (kbd "C-p")  'iflipb-previous-buffer)
  (global-set-key (kbd "C-x k")       'iflipb-kill-buffer))

(when pel-use-strace
  (pel-install-github-file "pierre-rouleau/strace-mode/master"
                           "strace-mode.el")
  (pel-autoload-file "strace-mode.el" for: strace-mode)
  (define-key pel:buffer (kbd "M-t")  'strace-mode))

(when pel-use-changelog
  (pel-eval-after-load add-log
    (defun pel-changelog-help (&optional open-github-page-p)
      "Open Changelog PDF"
      (interactive "P")
      (pel-help-open-pdf "changelog" open-github-page-p))

    (pel-config-major-mode change-log :no-f12-keys :no-ts
      (when (boundp 'change-log-mode-map)
        (let ((map change-log-mode-map))
          (define-key map (kbd "<f12> <f1>") 'pel-changelog-help))))))

(when pel-use-buffer-terminator
  (pel-ensure-package-elpa buffer-terminator from: melpa)
  ;; This is early support that relies on customization of buffer-terminator group.
  ;; [:todo 2026-09-30, by Pierre Rouleau: Add customization for buffer-terminator]
  )

;;** ibuffer-mode support
;;   --------------------
;;
;; - Add useful ibuffer filters
(pel-eval-after-load ibuffer
  (declare-function pel-map-ibuffer-mode-filters "pel-ibuffer" ())
  (if (require 'pel-ibuffer nil 'noerror)
      (pel-map-ibuffer-mode-filters)
    (display-warning
     'pel-ibuffer
     "pel-ibuffer.el not found; ibuffer filters not installed.")))

;; - Provide <f12> <f1>, <f12><f2> and <f12><f3> in ibuffer-mode
(define-pel-global-prefix pel:for-ibuffer (kbd "<f11> SPC SPC b"))
(define-key pel:for-ibuffer "a" 'ibuffer-auto-mode)
(define-key pel:for-ibuffer "c" 'ibuffer-filter-chosen-by-completion)
(define-key pel:for-ibuffer "d" 'ibuffer-filter-by-directory)
(defun pel--setup-for-ibuffer ()
  "Activate ibuffer setup, take local variables into account."
  (pel-local-set-f12-M-f12 'pel:for-ibuffer)
  ;; turn on any automatically assigned minor mode
  (pel-turn-on-local-minor-modes-in 'pel-ibuffer-activates-minor-modes)
  (pel-check-minor-modes-in pel-ibuffer-activates-minor-modes))
(declare-function pel--setup-for-ibuffer "pel_keys")

(pel--mode-hook-maybe-call

 (function pel--setup-for-ibuffer)
 'ibuffer-mode 'ibuffer-mode-hook)

(when pel-use-ibuffer-vc
  (pel-ensure-package-elpa ibuffer-vc from: melpa)
  (define-key pel:for-ibuffer "v" 'ibuffer-vc-set-filter-groups-by-vc-root))
(when pel-use-ibuffer-tramp
  (pel-install-github-file "pierre-rouleau/ibuffer-tramp/master"
                           "ibuffer-tramp.el")
  (pel-autoload-file  "ibuffer-tramp.el" for:
                      ibuffer-tramp-set-filter-groups-by-tramp-connection)
  (define-key pel:for-ibuffer "t" 'ibuffer-tramp-set-filter-groups-by-tramp-connection))

;; diff-mode support
;; Provide <f12> <f1>, <f12> <f2> and <f12><f3> keys for diff-mode
(define-pel-global-prefix pel:for-diff            (kbd "<f11> SPC SPC d"))
(define-pel-global-prefix pel:for-diff-mode       (kbd "<f11> SPC SPC d d"))
(define-pel-global-prefix pel:for-diff-mode-setup (kbd "<f11> SPC SPC d d <f4>"))
(define-key pel:for-diff-mode-setup "?" 'pel-diff-show-status)

(defun pel--setup-for-diff-mode ()
  "Activate `diff-mode setup', take local variables into account."
  (pel-local-set-f12-M-f12 'pel:for-diff-mode)
  (when (boundp 'diff-mode-map)
      (let ((map diff-mode-map))
        (define-key map (kbd "<f6> <down>") 'diff-file-next)
        (define-key map (kbd "<f6> <up>")   'diff-file-prev)
        (define-key map (kbd "<f6> o")      'pel-diff-hunk-files-occur)
        (define-key map (kbd "<f6> w")      'pel-diff-ignore-whitespace-in-hunks))))
(declare-function pel--setup-for-diff-mode "pel_keys")
(pel--mode-hook-maybe-call

 (function pel--setup-for-diff-mode)
 'diff-mode 'diff-mode-hook)

;; ediff-mode support
;; Provide <f12> <f1>, <f12> <f2> and <f12><f3> keys for ediff-mode
;; NOTE: the required code is inside the pel-diff.el file because
;;       the hook needs to be passed to the ediff-files function,
;;       which is a good thing: it helps speed up Emacs startup.

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Indirect buffer commands - <f11> b I
;; - Function Keys - <f11> - Prefix ``<f11> b I`` :

(define-pel-global-prefix pel:indirect-buffer (kbd "<f11> b I"))
(define-key pel:indirect-buffer "c"  #'clone-indirect-buffer)
(define-key pel:indirect-buffer "m"  #'make-indirect-buffer)
(define-key pel:indirect-buffer "w"  #'clone-indirect-buffer-other-window)

;; ---------------------------------------------------------------------------
;;* Browse commands - <f11> B
;; - Function Keys - <f11> - Prefix ``<f11> B`` :
;; pel:diff is defined later but used here.
(define-pel-global-prefix pel:diff (kbd "<f11> d"))

(when (or pel-use-neotree
          pel-use-ztree
          pel-use-treemacs
          pel-use-dir-treeview
          pel-use-rfc)
  (define-pel-global-prefix pel:browse (kbd "<f11> B"))

  (when pel-use-treemacs
    ;; Prevent byte-compiler warnings with forward declarations
    (defvar treemacs-mode-map)
    (declare-function lsp-treemacs-sync-mode "lsp-treemacs")

    (defun pel--setup-treemacs ()
      "Setup treemacs."
      (define-key treemacs-mode-map (kbd "M-?")
                  'treemacs-advanced-helpful-hydra)
      (when pel-use-lsp-treemacs
        (lsp-treemacs-sync-mode 1)))
    (declare-function pel--setup-treemacs "pel_keys")

    (pel-ensure-package-elpa treemacs from: melpa)
    (pel-autoload-file treemacs for: treemacs)
    (when pel-use-lsp-treemacs
      (pel-ensure-package-elpa lsp-treemacs from: melpa))

    (define-key pel:browse  "T" 'treemacs)
    (add-hook 'treemacs-mode-hook #'pel--setup-treemacs)
    ;; TODO: either drop the following or provide support for emacs-winum
    ;; (with-eval-after-load 'winum
    ;;   (when (boundp 'winum-keymap)
    ;;     (define-key winum-keymap (kbd "<f9>") 'treemacs-select-window)))
    )

  (when pel-use-dir-treeview
    (pel-ensure-package-elpa treeview from: melpa)
    (pel-ensure-package-elpa dir-treeview from: melpa)

    (define-key pel:browse  "D" 'dir-treeview)
    (define-key pel:browse  "d" 'dir-treeview-open))

  (when pel-use-neotree
    (define-pel-global-prefix pel:neotree (kbd "<f11> B N"))
    (pel-ensure-package-elpa neotree from: melpa)
    (pel-autoload-file neotree for:
                       neotree-dir
                       neotree-find
                       neotree-toggle)
    (define-key pel:neotree  "D" 'neotree-dir)
    (define-key pel:neotree  "F" 'neotree-find)
    (define-key pel:neotree  "N" 'neotree-toggle)

    (defvar neo-theme)                  ; prevent byte-compiler warning
    (pel-eval-after-load neotree
      ;; TODO: should we not have PEL customization for neo-theme instead?
      (if pel-emacs-is-graphic-p
          (when pel-neotree-font-in-graphics
            (setq neo-theme 'icons))
        (when pel-neotree-font-in-terminal
          (setq neo-theme 'arrow)))
      (define-key pel:neotree  "S" 'neotree-show)
      (define-key pel:neotree  "H" 'neotree-hide)))

  (when pel-use-ztree
    ;; The ztree package has 3 files: ztree.el, ztree-dir.el and ztree-diff.el
    ;; The ztree.el has no other code than requiring the other 2 files.
    ;; Therefore the code ensures the ztree is loaded for the commands,
    ;; which essentially gets both of these files loaded.
    (pel-ensure-package-elpa ztree from: melpa)
    (pel-autoload-file ztree for:
                       ztree-dir
                       ztree-diff)
    (define-key pel:browse "Z" 'ztree-dir)
    (define-key pel:diff "z" 'ztree-diff)

    ;; ztree uses variables instead of defcustom forms for its configuration
    ;; variables. PEL provides customization user-options instead, until ztree
    ;; code uses customization.
    (defvar ztree-dir-move-focus)       ; prevent byte-compiler warning
    (defvar ztree-dir-filter-list)
    (defvar ztree-dir-show-filtered-files)
    (pel-eval-after-load ztree-dir
      (setq ztree-dir-move-focus pel-ztree-dir-move-focus)
      (when pel-ztree-dir-filter-list
        (setq-default ztree-dir-filter-list
                      (append pel-ztree-dir-filter-list
                              ztree-dir-filter-list)))
      (setq-default ztree-dir-show-filtered-files
                    pel-ztree-dir-show-filtered-files)))

  (when pel-use-rfc
    (pel-ensure-package-elpa rfc-mode from: melpa)
    (define-key pel:browse  "r" 'rfc-mode-read)
    (define-key pel:browse  "R" 'rfc-mode-browse)))

;; ---------------------------------------------------------------------------
;;* Count Things - <f11> C
;; - Function Keys - <f11> - Prefix ``<f11> C`` :

(define-pel-global-prefix pel:count (kbd "<f11> C"))
(define-key pel:count "M" #'count-matches)
(define-key pel:count "P" #'count-lines-page)
(define-key pel:count "R" #'count-words-region)
(define-key pel:count "B" #'count-words)

;; ---------------------------------------------------------------------------
;;* Clipboard Commands - <f11> C-c
;; - Function Keys - <f11> - Prefix ``<f11> C-c :
(when pel-emacs-is-graphic-p
  (define-pel-global-prefix pel:clipboard (kbd "<f11> C-c"))
  (define-key pel:clipboard "c" #'clipboard-kill-ring-save)
  (define-key pel:clipboard "x" #'clipboard-kill-region)
  (define-key pel:clipboard "v" #'clipboard-yank))

;; ---------------------------------------------------------------------------
;;* Diff Commands - <f11> d
;; - Function Keys - <f11> - Prefix ``<f11> d`` :
(define-key pel:diff "f"  'diff)
(define-key pel:diff "b"  'diff-buffer-with-file)
(define-key pel:diff "k"  'diff-backup)
(define-key pel:diff "w"  'compare-windows)
(define-key pel:diff "2"  'pel-ediff-2files)
(define-key pel:diff "r"  'pel-ediff-revision)

(when pel-use-diffview-mode
  (pel-ensure-package-elpa diffview from: melpa)
  (define-key pel:diff "|"          'diffview-current)
  (define-key pel:diff (kbd "M-|")  'diffview-region))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** ediff Commands - <f11> d e
;; - Function Keys - <f11> - Prefix ``<f11> d e`` :
(define-pel-global-prefix pel:ediff (kbd "<f11> d e"))
(define-key pel:ediff "?"  'ediff-documentation)

(define-pel-global-prefix pel:ediff-buffer (kbd "<f11> d e b"))
(define-key pel:ediff-buffer "f"  'ediff-current-file)
(define-key pel:ediff-buffer "b"  'ediff-buffers)
(define-key pel:ediff-buffer "3"  'ediff-buffers3)

(define-pel-global-prefix pel:ediff-files (kbd "<f11> d e f"))
(define-key pel:ediff-files "k"  'ediff-backup)
(define-key pel:ediff-files "f"  'ediff-files)
(define-key pel:ediff-files "3"  'ediff-files3)
(define-key pel:ediff-files "r"  'ediff-revision)

(define-pel-global-prefix pel:ediff-dirs (kbd "<f11> d e d"))
(define-key pel:ediff-dirs "d"  'ediff-directories)
(define-key pel:ediff-dirs "3"  'ediff-directories3)
(define-key pel:ediff-dirs "r"  'edir-revisions)

(define-pel-global-prefix pel:ediff-windows (kbd "<f11> d e w"))
(define-key pel:ediff-windows "w"  'ediff-windows-wordwise)
(define-key pel:ediff-windows "l"  'ediff-windows-linewise)

(define-pel-global-prefix pel:ediff-regions (kbd "<f11> d e r"))
(define-key pel:ediff-regions "w"  'ediff-regions-wordwise)
(define-key pel:ediff-regions "l"  'ediff-regions-linewise)

(define-pel-global-prefix pel:ediff-patch (kbd "<f11> d e p"))
(define-key pel:ediff-patch "f"  'epatch)
(define-key pel:ediff-patch "b"  'epatch-buffer)

(define-pel-global-prefix pel:ediff-merge (kbd "<f11> d e m"))
(define-key pel:ediff-merge "f"  'ediff-merge)
(define-key pel:ediff-merge "F"  'ediff-merge-with-ancestor)
(define-key pel:ediff-merge "b"  'ediff-merge-buffers)
(define-key pel:ediff-merge "B"  'ediff-merge-buffers-with-ancestor)
(define-key pel:ediff-merge "d"  'edir-merge-revisions)
(define-key pel:ediff-merge "D"  'edir-merge-revisions-with-ancestor)
(define-key pel:ediff-merge "c"  'edirs-merge)
(define-key pel:ediff-merge "C"  'edirs-merge-with-ancestor)
(define-key pel:ediff-merge "r"  'ediff-merge-revisions)
(define-key pel:ediff-merge "R"  'ediff-merge-revisions-with-ancestor)

(define-pel-global-prefix pel:ediff-registry (kbd "<f11> d e R"))

(define-key pel:ediff-registry "R"  'eregistry)
(define-key pel:ediff-registry "s"  'ediff-show-registry)
(define-key pel:ediff-registry "f"  'ediff-toggle-multiframe)
(when pel-emacs-is-graphic-p
  (define-key pel:ediff-registry "t"  'ediff-toggle-use-tollbar))
(define-key pel:ediff-registry "v"  'ediff-revert-buffers-then-recompute-diffs)

(when pel-use-smerge
  (define-key pel:diff "s" 'smerge-start-session)

  (defun pel--smerge-setup ()
    "Activate PEL setup in smerge-mode when entering smerge-mode."
    (when (boundp 'smerge-mode-map)
      ;; Activate the special PEL key bindings under the <f6> key
      (let ((map smerge-mode-map))
        ;; TO-DO : define a prefix name that is available in the
        ;;        `smerge-mode-map' only to help describe the prefix in
        ;;        which-key display of prefix.
        ;; (define-prefix-command 'pel:for-smerge map)
        ;; (local-set-key (kbd "<f6> s") 'pel:for-smerge)

        (define-key map (kbd "<f6> s s")    'smerge-start-session)
        (define-key map (kbd "<f6> s n")    'smerge-next)
        (define-key map (kbd "<f6> s p")    'smerge-prev)

        (define-key map (kbd "<f6> s M-c")  'smerge-auto-combine)
        (define-key map (kbd "<f6> s C")    'smerge-combine-with-next)
        (define-key map (kbd "<f6> s >")    'smerge-diff-base-lower)
        (define-key map (kbd "<f6> s <")    'smerge-diff-base-upper)
        (define-key map (kbd "<f6> s =")    'smerge-diff-upper-lower)
        (define-key map (kbd "<f6> s e")    'smerge-ediff)

        (define-key map (kbd "<f6> s a")    'smerge-keep-all)
        (define-key map (kbd "<f6> s b")    'smerge-keep-base)
        (define-key map (kbd "<f6> s \C-m") 'smerge-keep-current)
        (define-key map (kbd "<f6> s l")    'smerge-keep-lower)
        (define-key map (kbd "<f6> s u")    'smerge-keep-upper)

        (define-key map (kbd "<f6> s M-k")  'smerge-kill-current)
        (define-key map (kbd "<f6> s M-C")  'smerge-makeup-conflict)
        (define-key map (kbd "<f6> s m")    'smerge-popup-context-menu)
        (define-key map (kbd "<f6> s R")    'smerge-refine)
        (define-key map (kbd "<f6> s r")    'smerge-resolve)
        (define-key map (kbd "<f6> s M-r")  'smerge-resolve-all)
        (define-key map (kbd "<f6> s M-s")  'smerge-swap))))
  (declare-function pel--smerge-setup "pel_keys" ())

  ;; Activate PEL smerge setup when smerge-mode starts on a buffer.
  (add-hook 'smerge-mode-hook #'pel--smerge-setup)

  (when (eq pel-use-smerge 'auto)
    ;; Following function originally taken from smerge-mode.el
    ;; and then modified for PEL key bindings.
    (defun sm-try-smerge ()
      "Activate smerge-mode automatically when file is diff3-annotated."
      (save-excursion
        (goto-char (point-min))
        (when (re-search-forward "^<<<<<<< " nil t)
          (smerge-mode 1))))
    (declare-function sm-try-smerge "pel_keys" ())
    (add-hook 'find-file-hook #'sm-try-smerge t)))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** patch Commands - <f11> d p
;; - Function Keys - <f11> - Prefix ``<f11> d p`` :
(define-pel-global-prefix pel:patch (kbd "<f11> d p"))
(define-key pel:patch "f"  'epatch)
(define-key pel:patch "b"  'epatch-buffer)

;; ---------------------------------------------------------------------------
;;* Face/Font Management - <f11> C-f
;; - Function Keys - <f11> - Prefix ``<f11> C-f`` :
;;

(define-pel-global-prefix pel:facefont (kbd "<f11> C-f"))
(define-key pel:facefont "h"  'pel-hier-face)
(define-key pel:facefont (kbd "C-f")  'pel-show-face-at-point)
(define-key pel:facefont "c" #'list-colors-display)
(define-key pel:facefont "f" #'list-faces-display)

(when pel-use-face-explorer
  (define-pel-global-prefix pel:face-explorer (kbd "<f11> C-f C-e"))
  (pel-ensure-package-elpa face-explorer from: melpa)
  (define-key pel:face-explorer (kbd "C-e") 'face-explorer-list-faces)
  (define-key pel:face-explorer (kbd "C-d") 'face-explorer-describe-face)
  (define-key pel:face-explorer (kbd "C-p") 'face-explorer-describe-face-prop)
  (define-key pel:face-explorer (kbd "C-f") 'face-explorer-list-display-features)
  (define-key pel:face-explorer "e" 'face-explorer-list-face-prop-examples)
  (define-key pel:face-explorer "E" 'face-explorer-list-overlay-examples)
  (when pel-emacs-is-graphic-p
    (define-key pel:face-explorer (kbd "C-t") 'face-explorer-tooltip-mode))
  (define-key pel:face-explorer (kbd "C-s") 'face-explorer-simulate-display-mode))
(when pel-use-faceup
  (pel-ensure-package-elpa faceup from: melpa))
(when pel-use-font-lock-profiler
  (pel-ensure-package-elpa font-lock-profiler from: melpa))
(when pel-use-font-lock-studio
  (pel-ensure-package-elpa font-lock-studio from: melpa)
  (define-key pel:facefont (kbd "C-s") 'font-lock-studio))

;; ---------------------------------------------------------------------------
;;* File Operations - <f11> f
;; - Function Keys - <f11> - Prefix ``<f11> f`` :

(defun pel-auto-revert-set-timer ()
  "Execute `auto-revert-set-timer' if the auto-revert  mode is active."
  (interactive)
  (declare-function auto-revert-set-timer "autorevert") ; prevent warning
  (defvar auto-revert-interval)                         ; prevent warning
  (if (fboundp 'auto-revert-set-timer)
      (progn
        (auto-revert-set-timer)
        (message
         "auto-revert-mode %d second timer set/cancelled"
         auto-revert-interval))
    (user-error
     "Activate auto-revert-mode before attempting to set/cancel its timer")))

(declare-function find-grep "grep")
(define-pel-global-prefix pel:file (kbd "<f11> f"))
(define-pel-global-prefix pel:file-help (kbd "<f11> f ?"))
(define-pel-global-prefix pel:file-cfg (kbd "<f11> f <f4>"))
(define-pel-global-prefix pel:find (kbd "<f11> f F"))
(define-pel-global-prefix pel2:file (kbd "<M-f11> M-f"))
;; Used keys in <f11> f:
;; . / ?
;; F I L O W
;; a d f g h i j l n o p r t u v w
;; M-. M-/ M-d M-l M-u M-x
(define-key pel:file  (kbd "M-d") 'pel-open-file-in-other-dir)
(define-key pel2:file (kbd "M-d") 'pel-open-file-in-other-dir)
(define-key pel2:file (kbd "M-f") 'pel-open-file-alternate)
(define-key pel:file "I" #'insert-file-literally)
(define-key pel:file "O" #'find-file-read-only-other-window)
(define-key pel:file "L" (if pel-use-counsel 'counsel-locate #'locate))
(define-key pel:file "W" #'append-to-file)
(define-key pel:file "\C-o"  'pel-open-buffer-file-in-os-app)
(define-key pel:file "f" #'find-file)
(define-key pel:file "s"  'pel-show-broken-symlinks)
(define-key pel:file "i" #'insert-file)
(define-key pel:file "o" #'find-file-other-window)
(define-key pel:file "n" #'find-name-dired)

(define-key pel:file "w" #'write-region)
(define-key pel:file (kbd "M-x") 'hexl-find-file)
(define-key pel:file (kbd "M-l") 'find-file-literally)

(define-key pel:file-help "?" 'pel-show-filemng-status)
(define-key pel:file-help "n" 'pel-show-filename-at-point)
(define-key pel:file-help "N" 'pel-show-filename-parts-at-point)
(when pel-system-is-linux-p
  (define-key pel:file-help "r" 'pel-show-rpm-providing-file))

(when pel-use-popup-switcher
  (define-key pel:file (kbd "M-f") 'pel-psw-navigate-files))
(unless pel-system-is-windows-p
  (pel-autoload-file pel-sudo-edit for: pel-edit-as-root)
  (define-key pel:file "R" 'pel-edit-as-root))
(when pel-use-counsel
  (define-key pel:file "c" 'counsel-fzf))

(define-key pel:file-cfg  "." 'pel-ffind-set-devtool-name)
(define-key pel:file-cfg  "?" 'pel-ffind-show-status)

(define-key pel:find "d" #'find-dired)
(define-key pel:find "g" #'find-grep)
(define-key pel:find "h" #'find-grep-dired)
(define-key pel:find "l" #'find-lisp-find-dired)
(define-key pel:find "n" #'find-name-dired)


;;** Open recent file
;; ------------------
(when pel-use-recentf
  (define-pel-global-prefix pel:recent-file (kbd "<f11> f M-r"))
  ;; recentf is built-in Emacs, but its not loaded by default.
  ;; It must be available soon to be able to work properly.
  ;; So don't defer it.
  ;; Its loading will impact init time by a small amount to load the
  ;; tree-widget but it's the price to pay to use the feature.
  (pel-autoload-file recentf for: recentf-mode)
  (pel-autoload-file pel-file-recent for:
                     pel-find-recent-file
                     pel-show-recentf-function
                     pel-select-recentf-function)
  (pel-eval-after-load recentf
    (recentf-mode 1)
    (define-key pel:recent-file (kbd "M-e") 'recentf-edit-list)
    (define-key pel:recent-file (kbd "M-r") 'pel-find-recent-file)
    (define-key pel:recent-file (kbd "M-?") 'pel-show-recentf-function)
    (define-key pel:recent-file (kbd "M-R") 'pel-select-recentf-function))
  (pel-require-at-load recentf))

;;** Open file at point
;; --------------------
(global-set-key (kbd "M-*") 'pel-open-at-point)
(define-key pel:file "."    'pel-open-at-point)
(define-key pel:file ";"    'pel-set-open-at-point-dir-home)
(define-key pel:file (kbd "M-.") 'pel-set-ido-use-fname-at-point)
(define-key pel:file (kbd "M-,") 'pel-set-ido-use-url-at-point)
(define-key pel:file "/"    'pel-browse-filename-at-point)
(define-key pel:file (kbd "M-/") 'browse-url-at-point)
(define-key pel:file (kbd "M-u") 'pel-open-url-at-point)
(global-set-key "\C-cj"    'webjump)
(define-key pel:file "j"   'webjump)
;; By default, `pel-open-at-point' searches file in the current project
;; if it does not find the file from its name.
(setq pel-filename-at-point-finders '(pel-generic-find-file))

;;** Revert
;; --------
(define-pel-global-prefix pel:file-revert (kbd "<f11> f r"))
(define-key pel:file-revert "a" #'auto-revert-mode)
(define-key pel:file-revert " "  'pel-auto-revert-set-timer) ; cancel/restart the timer
(define-key pel:file-revert "f" #'revert-buffer)
(define-key pel:file-revert "t" #'auto-revert-tail-mode)

;;** Navigating URL: goto-address-mode
;; -----------------------------------
;; PEL provides the ability to open URL with several commands listed above.
;; Emacs also provides the goto-address-mode, which is also included in the
;; binding PEL activates.
(define-key pel:file "u" 'goto-address-mode)
(define-key pel:file "U" 'goto-address-prog-mode)

;;** fzf : fast fuzzy find
;; -----------------------
(when pel-use-fzf
  (pel-install-github-file "pierre-rouleau/fzf.el/master" "fzf.el")
  (define-pel-global-prefix pel:file-fzf (kbd "<f11> M-z"))
  (pel-autoload-file fzf for:
                     fzf
                     fzf-directory
                     fzf-switch-buffer
                     fzf-git
                     fzf-git-files
                     fzf-git-grep
                     fzf-hg
                     fzf-hg-files
                     fzf-hg-grep
                     fzf-projectile
                     fzf-recentf
                     fzf-grep
                     fzf-grep-with-narrowing
                     fzf-grep-in-dir
                     fzf-grep-in-dir-with-narrowing
                     fzf-grep-dwim
                     fzf-grep-dwim-with-narrowing
                     fzf-find-in-buffer)
  (define-key pel:file     "z"          'fzf)
  (define-key pel:file-fzf (kbd "M-z")  'fzf)
  (define-key pel:file     "d"          'fzf-directory)
  (define-key pel:file-fzf (kbd "M-d")  'fzf-directory)
  (define-key pel:file     "g"          'fzf-git-files)
  (define-key pel:file     "G"          'fzf-git)
  (define-key pel:file     "h"          'fzf-hg-files)
  (define-key pel:file     "H"          'fzf-hg)
  ;;
  (when pel-use-projectile
    (define-key pel:file (kbd "<f8>") 'fzf-projectile))
  (when pel-use-recentf
    (defvar pel:recent-file)  ; prevent reference to free variable warning:
                              ; it's defined when pel-use-recentf is non-nil
    (define-key pel:recent-file (kbd "M-z") 'fzf-recentf))
  ;;
  (define-key pel:buffer   "z"         'fzf-switch-buffer))


(defun pel--augment-goto-addr-map ()
  "Add more key sequences to goto-addr key map."
  (if (boundp 'goto-address-highlight-keymap)
      (progn
        ;; Add 3 more key sequences active when point is on a URL button
        (define-key goto-address-highlight-keymap (kbd "C-c C-f") 'pel-open-url-at-point)
        (define-key goto-address-highlight-keymap (kbd "C-c C-n") 'pel-goto-next-url)
        (define-key goto-address-highlight-keymap (kbd "C-c C-p") 'pel-goto-previous-url))
    (error "The goto-address-highlight-keymap not defined!")))

;; activate the extra keys for goto-addr-mode
(pel--mode-hook-maybe-call
 (function pel--augment-goto-addr-map)
 'goto-address-mode 'goto-address-mode-hook)

;;* RPM and CPIO archive file support

(when (or pel-use-archive-rpm pel-use-rpm-spec)
  (defun pel-rpm-help (&optional open-github-page-p)
    (interactive "P")
    (pel-help-open-pdf "rpm" open-github-page-p))
  (defun pel-rpm-customize-pel (&optional other-window)
    "Open PEL customization for RPM"
    (interactive "P")
    (customize-group "pel-pkg-for-rpm" other-window)))

(when pel-use-archive-rpm
  ;; As soon as the archive-rpm package is installed it becomes possible to open
  ;; RPM or CPIO archive files and see their content, just as tarball or zip
  ;; files.
  (pel-ensure-package-elpa archive-rpm from: melpa)

  ;; - Function Keys - <f11> - Prefix ``<f11> SPC M-R`` : RPM archive-mode commands
  (define-pel-global-prefix pel:for-rpm  (kbd "<f11> SPC M-R"))
  (pel-eval-after-load archive-mode
    (when (boundp 'archive-mode-map)
      (define-key archive-mode-map (kbd "<f12> <f1>") 'pel-rpm-help)
      (define-key archive-mode-map (kbd "<f12> <f2>") 'pel-rpm-customize-pel)))

  ;; [:todo 2024-10-24, by Pierre Rouleau: Implement support for its F12 key.
  ;;    Currently there is no  'archive-mode-hook' defined in the
  ;;    implementation of archive-rpm. This prevents using
  ;;    the standard mechanism provided by pel-eval-after-load and
  ;;    pel-config-major-mode.
  ;; ]
  )

(when pel-use-rpm-spec
  (defun pel-rpm-spec-customize (&optional other-window)
    "Open rpm customization group."
    (interactive "P")
    (pel--customize-group "rpm-spec" other-window))

  (pel-install-github-file "pierre-rouleau/rpm-spec-mode/master"
                           "rpm-spec-mode.el")
  (pel-autoload "rpm-spec-mode" for: rpm-spec-mode)
  (pel-set-auto-mode rpm-spec-mode for: ".spec" )

  ;; TODO: Future: if we want to support all PEL features for rpm-spec mode
  ;;       including the ability to configure automatic minor mode activations
  ;;       then add the necessary user-options and un-comment the following
  ;;       and comment what follows it.
  ;; (define-pel-global-prefix pel:for-rpm-spec  (kbd "<f11> SPC M-S"))
  ;; (pel-config-major-mode rpm-spec pel:for-rpm-spec :no-ts
  ;;   (define-key pel:for-rpm-spec "l" 'pel-rpm-spec-lint))

  (pel-eval-after-load rpm-spec-mode
    (when (boundp 'rpm-spec-mode-map)
      (define-key rpm-spec-mode-map (kbd "<f12> <f1>") 'pel-rpm-help)
      (define-key rpm-spec-mode-map (kbd "<f12> <f2>") 'pel-rpm-customize-pel)
      (define-key rpm-spec-mode-map (kbd "<f12> <f3>") 'pel-rpm-spec-customize)
      (define-key rpm-spec-mode-map (kbd "<f12> b") 'pel-rpm-build)
      (define-key rpm-spec-mode-map (kbd "<f12> l") 'pel-rpm-spec-lint))))

;;* X.509 support: Major mode for viewing  certificates, CRLs, keys,
;; DH-parameters and ASN.1 using OpenSSL
(when pel-use-x509-modes
  (pel-ensure-package-elpa x509-mode from: melpa)
  (pel-autoload "x509-mode" for: x509-dwim x509-mode)
  ;; The following works only for direct files, not files inside a archive
  ;; container.  That's a limitation of the x509 mode code that should be
  ;; looked into. (TODO).
  (pel-set-auto-mode x509-dwim for: ".crt" ))

(when pel-use-emacs-ssh-file-modes
  ;; - Function Keys - <f11> - Prefix ``<f11> SPC 0`` : ssh-authorized-keys-mode
  ;; - Function Keys - <f11> - Prefix ``<f11> SPC 1`` : ssh-known-host-mode
  (define-pel-global-prefix pel:for-ssh-autorized-keys  (kbd "<f11> SPC 0"))
  (define-pel-global-prefix pel:for-ssh-known-hosts     (kbd "<f11> SPC 1"))
  (define-key pel:for-ssh-autorized-keys "=" 'ssh-abbreviated-keys-mode)
  (define-key pel:for-ssh-known-hosts    "=" 'ssh-abbreviated-keys-mode)

  (pel-install-github-file "pierre-rouleau/emacs-ssh-file-modes/master" "ssh-file-modes.el")
  (pel-autoload "ssh-file-modes" for: ssh-authorized-keys-mode
                ssh-known-hosts-mode
                ssh-abbreviated-keys-mode)
  (add-to-list 'auto-mode-alist
               '("/\\.ssh/authorized_keys2?\\'" . ssh-authorized-keys-mode))
  (add-to-list 'auto-mode-alist
               '("/\\.ssh/known_hosts\\'"       . ssh-known-hosts-mode))
  (add-to-list 'auto-mode-alist
               '("/ssh_known_hosts\\'"          . ssh-known-hosts-mode))

  (pel-eval-after-load ssh-file-modes
    (pel-config-major-mode ssh-authorized-keys pel:for-ssh-autorized-keys :no-ts)
    (pel-config-major-mode ssh-known-hosts     pel:for-ssh-known-hosts :no-ts)))

;;* SELinux support
(when pel-use-selinux-policy
  (pel-install-github-file   "pierre-rouleau/selinux-policy/master"
                             "selinux-policy.el")
  ;; .te : type enforcement files
  ;; .if : interface files
  ;; .fc : file context
  ;; .spt: scripts
  (add-to-list 'auto-mode-alist '("\\.\\(if\\|fc\\|te\\|spt\\)\\'" . selinuxpolicy-mode))
  (pel-autoload-file selinux-policy for: selinuxpolicy-mode))

(when pel-use-crontab
  (pel-install-github-file "emacs-pe/crontab-mode/master"
                           "crontab-mode.el")
  (add-to-list 'auto-mode-alist '("/crontab\\(\\.X*[[:alnum:]]+\\)?\\'"
                                  . crontab-mode))
  (pel-autoload-file crontab-mode for: crontab-mode))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Find File At Point (ffap) - <f11> f a
;; - Function Keys - <f11> - Prefix ``<f11> f a`` :

(when pel-use-ffap
  ;; ffap is built-in Emacs.  When requested by PEL customization provide key
  ;; bindings to the autoloaded commands.  ffap's default key bindings overlap
  ;; with several other Emacs key bindings, so PEL provides a user-option to
  ;; determine whether those will also be used (when pel-use-ffap is set to
  ;; 'ffap-bindings).

  (pel-autoload-file ffap for:
                     ffap
                     ffap-read-only
                     ffap-alternate-file
                     ffap-other-window
                     ffap-other-frame
                     ffap-read-only-other-window
                     ffap-read-only-other-frame
                     dired-at-point
                     ffap-dired-other-window
                     ffap-dired-other-frame
                     ffap-list-directory
                     ffap-menu
                     ffap-bindings)

  (define-pel-global-prefix pel:ffap (kbd "<f11> f a"))
  (define-key pel:ffap  "p"     #'ffap) ; find-file-at-point
  (define-key pel:ffap  "P"     #'ffap-read-only)
  (define-key pel:ffap  "v"     #'ffap-alternate-file)
  (define-key pel:ffap  "w"     #'ffap-other-window)
  (define-key pel:ffap  "f"     #'ffap-other-frame)
  (define-key pel:ffap  "W"     #'ffap-read-only-other-window)
  (define-key pel:ffap  "F"     #'ffap-read-only-other-frame)
  (define-key pel:ffap  "d"     #'dired-at-point)
  (define-key pel:ffap  "D"     #'ffap-dired-other-window)
  (define-key pel:ffap  (kbd "M-d") #'ffap-dired-other-frame)
  (define-key pel:ffap  "l"     #'ffap-list-directory)
  (define-key pel:ffap  "m"     #'ffap-menu)

  (defun pel--activate-ffap-bindings ()
    "Activate ffap standard key bindings."
    (ffap-bindings))
  (declare-function pel--activate-ffap-bindings "pel_keys")

  (when (eq pel-use-ffap 'ffap-bindings)
    (run-with-idle-timer 1 nil (function pel--activate-ffap-bindings))))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;* File Time Stamp Control (more Actions on File Save) - <f11> f t

(define-pel-global-prefix pel:time-stamp (kbd "<f11> f t"))

(define-key pel:time-stamp "t"         #'time-stamp)
(define-key pel:time-stamp "T"          'pel-toggle-update-time-stamp-on-save)
(define-key pel:time-stamp (kbd "M-T") #'time-stamp-toggle-active)
(define-key pel:time-stamp "?"          'pel-time-stamp-control-show-info)

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;* File variables - <f11> f v
;; - Function Keys - <f11> - Prefix ``<f11> f v`` :

(define-pel-global-prefix pel:filevar (kbd "<f11> f v"))
(define-key pel:filevar "l"  #'add-file-local-variable)
(define-key pel:filevar "="  #'add-file-local-variable-prop-line)
(define-key pel:filevar "-"  #'delete-file-local-variable-prop-line)
(define-key pel:filevar "c"  #'copy-dir-locals-to-file-locals-prop-line)

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;* Directory File variables - <f11> f v D
;; - Function Keys - <f11> - Prefix ``<f11> f v D`` :

(define-pel-global-prefix pel:dirvar (kbd "<f11> f v D"))
(define-key pel:dirvar "="  #'add-dir-local-variable)
(define-key pel:dirvar "-"  #'delete-dir-local-variable)
(define-key pel:dirvar "C"  #'copy-file-locals-to-dir-locals)

(when pel-use-log-support
  (when pel-use-logview
    (pel-ensure-package-elpa logview from: melpa))
  (when pel-use-log4j
    (pel-ensure-package-elpa log4j-mode from: melpa))
  (when pel-use-rails-log
    (pel-ensure-package-elpa rails-log-mode from: melpa))
  (when pel-use-syslog
    (pel-ensure-package-elpa syslog-mode from: melpa))
  (when pel-use-vlf
    (pel-ensure-package-elpa vlf from: melpa)))

;; ---------------------------------------------------------------------------
;;* Frame operations - <f11> F
;; - Function Keys - <f11> - Prefix ``<f11> F`` :

(define-pel-global-prefix pel:frame (kbd "<f11> F"))
(define-key pel:frame "?"   'pel-show-frame-count)
(define-key pel:frame "0"  #'delete-frame)
(define-key pel:frame "1"  #'delete-other-frames)
(define-key pel:frame "2"  #'make-frame-command)
(define-key pel:frame "b"  #'display-buffer-other-frame)
(define-key pel:frame "d"  #'dired-other-frame)
(define-key pel:frame "f"  #'find-file-other-frame)
(define-key pel:frame "n"   'pel-next-frame)
(define-key pel:frame "o"  #'other-frame)
(define-key pel:frame "O"  #'switch-to-buffer-other-frame)
(define-key pel:frame "p"   'pel-previous-frame)
(define-key pel:frame "r"  #'find-file-read-only-other-frame)
(when pel-emacs-is-graphic-p
  (pel-soft-require-or-warn menu-bar ; feature loaded in emacs -Q
    (define-key pel:frame "F" 'menu-set-font)))

;; ---------------------------------------------------------------------------
;;* Grep operations - <f11> g
;; - Function Keys - <f11> - Prefix ``<f11> g`` :

(define-pel-global-prefix pel:grep (kbd "<f11> g"))
(declare-function kill-grep "grep")
(define-key pel:grep      "f"         #'find-grep)
(define-key pel:grep      "g"         #'grep)
(define-key pel:grep      "k"         #'kill-grep)
(define-key pel:grep      "l"         #'lgrep)
(define-key pel:grep      "r"         #'rgrep)  ; execute recursive grep
(define-key pel:grep      "R"         #'zrgrep)
(define-key pel:grep      "1"          'first-error)

;;** wgrep
(when pel-use-wgrep
  ;; autoload wgrep-change-to-wgrep-mode in case its requested by ag-mode
  (autoload 'wgrep-change-to-wgrep-mode "wgrep" nil :interactive)
  (pel-ensure-package-elpa wgrep from: melpa)
  (pel-eval-after-load grep
    (when (boundp 'grep-mode-map)
      (define-key grep-mode-map  (kbd "C-x C-q") 'wgrep-change-to-wgrep-mode)))
  (pel-eval-after-load wgrep
    (when (boundp 'wgrep-mode-map)
      (define-key wgrep-mode-map (kbd "C-c C-c") 'wgrep-finish-edit)
      (define-key wgrep-mode-map (kbd "C-c C-s") 'wgrep-save-all-buffers))))

;;** ripgrep - a faster grep easier to use than grep.
;; 2 packages support ripgrep: rg.el and ripgrep.el
;; Install rg.el and install ripgrep.el if projectile is used.
(when  pel-use-ripgrep
  ;; rg.el
  (pel-ensure-package-elpa rg from: melpa)
  (pel-autoload-file rg for:
                     rg
                     rg-literal
                     rg-menu
                     rg-enable-default-bindings)
  (pel-eval-after-load rg
    (rg-enable-default-bindings))
  (define-key pel:grep  "t"     'rg-literal)
  (define-key pel:grep  "i"     'rg)
  (define-key pel:grep  "m"     'rg-menu)
  (global-set-key (kbd "C-c s") 'rg-menu)

  ;; rg support was added to Projectile v2.6, before only ripgrep was
  ;; supported.  rg is newer and better than ripgrep; install ripgrep only if
  ;; needed: when an old version of projectile is used.  Since this code was
  ;; written after the existence of Projectile 2.6, if Projectile is not yet
  ;; installed, that means a newer version will be installed.
  (when (and pel-use-projectile
             (boundp 'projectile-version)
             (version-list-< (version-to-list projectile-version) '(2 6)))
    (pel-ensure-package-elpa ripgrep from: melpa)
    (pel-autoload-file ripgrep for: ripgrep-regexp))
  ;; wgrep support
  (when pel-use-wgrep
    (pel-eval-after-load rg
      (when (boundp 'rg-mode-map)
        '(define-key rg-mode-map  (kbd "C-x C-q") 'wgrep-change-to-wgrep-mode)))))

;;** ag
;;   --

(when pel-use-ag
  (pel-ensure-package-elpa ag from: melpa)
  (pel-autoload-file ag for:
                     ag
                     ag-dired
                     ag/kill-process
                     ag-files
                     ag-regexp
                     ag-project
                     ag-project-files
                     ag-project-regexp
                     ag-dired-regexp
                     ag-project-dired-regexp
                     ag-kill-buffers
                     ag-kill-other-buffers)
  (define-pel-global-prefix pel:ag (kbd "<f11> g a"))
  (define-key pel:ag  "a"        'ag)
  (define-key pel:ag  "x"        'ag-regexp)
  (define-key pel:ag  "f"        'ag-files)

  (define-pel-global-prefix pel:ag-project   (kbd "<f11> g a p"))
  (define-key pel:ag-project "f" 'ag-project-files)
  (define-key pel:ag-project "p" 'ag-project)
  (define-key pel:ag-project "x" 'ag-project-regexp)

  (define-pel-global-prefix pel:ag-dired (kbd "<f11> g a d"))
  (define-key pel:ag-dired  "d"  'ag-dired)
  (define-key pel:ag-dired  "x"  'ag-dired-regexp)
  (define-key pel:ag-dired  "f"  'ag-project-dired-regexp)

  (define-pel-global-prefix pel:ag-kill (kbd "<f11> g a k"))
  (define-key pel:ag-kill  "a"   'ag-kill-buffers)
  (define-key pel:ag-kill  "o"   'ag-kill-other-buffers)
  (define-key pel:ag-kill  "p"   'ag/kill-process)
  ;; wgrep support
  (when pel-use-wgrep
    (pel-eval-after-load ag
      (when (boundp 'ag-mode-map)
        '(define-key ag-mode-map  (kbd "C-x C-q") 'wgrep-change-to-wgrep-mode)))))

;;** deadgrep
(when pel-use-deadgrep
  ;; Use my fork.  It supports ability to search in multiple directories,
  ;; a list associated to a 'Context Directory' identified inside the
  ;; `deadgrep-extra-searched-directories' user-option.
  (pel-install-github-file "pierre-rouleau/deadgrep/master" "deadgrep.el")
  (pel-autoload-file deadgrep for: deadgrep)
  ;; (pel-ensure-package-elpa deadgrep from: melpa)

  (define-key pel:grep  "d"     'deadgrep)
  (pel-eval-after-load deadgrep
    (when (boundp 'deadgrep-mode-map)
      (define-key deadgrep-mode-map (kbd "C-c C-p") 'deadgrep-edit-mode))
    (when (boundp 'deadgrep-edit-mode-map)
      (define-key deadgrep-edit-mode-map (kbd "C-x C-s") 'deadgrep-mode))))

(when pel-use-fzf
  (define-key pel:grep     "z"          'fzf-grep)
  (define-key pel:grep (kbd "M-z")      'fzf-grep-with-narrowing)
  (define-key pel:grep     "Z"          'fzf-grep-in-dir)
  (define-key pel:grep (kbd "M-Z")      'fzf-grep-in-dir-with-narrowing)
  (define-key pel:grep     "."          'fzf-grep-dwim)
  (define-key pel:grep (kbd "M-.")      'fzf-grep-dwim-with-narrowing)
  (define-key pel:grep     "G"          'fzf-git-grep)
  (define-key pel:grep     "H"          'fzf-hg-grep))

;; ---------------------------------------------------------------------------
;;* Highlight Commands - <f11> h
;; - Function Keys - <f11> - Prefix ``<f11> h`` :

(define-pel-global-prefix pel:highlight (kbd "<f11> h"))

;; Keys used in pel:highlight:
;; (  - . \ |
;; C F G H L R
;; a c f h i l p r s u w
;; M-c M-i

(when pel-use-auto-highlight-symbol
  (pel-ensure-package-elpa auto-highlight-symbol from: melpa)
  (pel-autoload-file auto-highlight-symbol for:
                     auto-highlight-symbol-mode
                     global-auto-highlight-symbol-mode)
  (define-key pel:highlight "a" 'auto-highlight-symbol-mode))

(when pel-use-rainbow-mode
  (pel-ensure-package-elpa rainbow-mode from: melpa)
  (pel-autoload-file rainbow-mode for: rainbow-mode)
  (define-key pel:highlight (kbd "M-r") 'rainbow-mode))

(defun pel-hi-lock-find-patterns ()
  "Execute `hi-lock-find-patterns' when `hi-lock-mode' is active."
  (interactive)
  (declare-function hi-lock-find-patterns "hi-lock")
  (if (fboundp 'hi-lock-find-patterns)
      (hi-lock-find-patterns)
    (user-error "Turn hi-lock-mode on first")))

(define-key pel:highlight      "0" #'hl-line-mode)
(define-key pel:highlight      "(" #'show-paren-mode)
(define-key pel:highlight      "."  #'highlight-symbol-at-point)         ; M-s h .
(define-key pel:highlight (kbd "M-c") #'highlight-changes-mode)
(define-key pel:highlight      "c"   'pel-set-highlight-color)
(define-key pel:highlight (kbd "<f4>") 'pel-customize-highlight)
(define-key pel:highlight      "F"  #'font-lock-mode)
(define-key pel:highlight      "f"   'pel-hi-lock-find-patterns)
(define-key pel:highlight (kbd "M-L") #'global-hi-lock-mode)
(define-key pel:highlight      "L"  #'hi-lock-mode)
(define-key pel:highlight      "l"  #'highlight-lines-matching-regexp)   ; M-s h l
(define-key pel:highlight      "p"  #'highlight-phrase)                  ; M-s h p
(when pel-use-rainbow-delimiters
  (define-key pel:highlight    ")" 'rainbow-delimiters-mode))
(define-key pel:highlight      "r"  #'highlight-regexp)                  ; M-s h r
(define-key pel:highlight      "s"   'pel-toggle-hl-line-sticky)
(define-key pel:highlight      "u"  #'unhighlight-regexp)                ; M-s h u
(define-key pel:highlight      "w"  #'hi-lock-write-interactive-patterns)
(define-key pel:highlight      "h" 'pel-highlight-line)
(define-key pel:highlight      "H" 'pel-remove-line-highlight)

(define-pel-global-prefix pel:highlight-info (kbd "<f11> h ?"))
(define-key pel:highlight-info "(" 'pel-show-paren-info)

;;
(when (and pel-emacs-27-or-later-p pel-use-beacon-mode)
  (pel-ensure-package-elpa beacon from: melpa)
  (pel-autoload-file beacon for:
                     beacon-mode)
  (when (eq pel-use-beacon-mode 'use-from-start)
    (beacon-mode 1))
  (define-key pel:highlight (kbd "M-b")  'beacon-mode)
  (define-key pel:highlight "b"          'beacon-blink))

;;
(when pel-use-highlight-indentation
  (pel-ensure-package-elpa highlight-indentation from: melpa)
  (pel-autoload-file highlight-indentation for:
                     highlight-indentation-mode
                     highlight-indentation-current-column-mode)
  (define-key pel:highlight (kbd "M-i") 'highlight-indentation-mode)
  (define-key pel:highlight (kbd "M-c") 'highlight-indentation-current-column-mode))
;;
(when pel-use-iedit
  (define-key pel:highlight "e" 'iedit-mode))

(when pel-use-vline
  ;; download and byte-compile vline if not already present
  ;; Do it after compiling pel_keys.el, when pel-init load pel_keys.
  (pel-install-github-file "emacsmirror/vline/master" "vline.el")
  (pel-autoload-file vline for: vline-mode)
  (define-key pel:highlight "|"  'vline-mode)
  (define-key pel:          "9"  'vline-mode))

(when (and (version< emacs-version "27.1")
           pel-use-fill-column-indicator)
  (pel-ensure-package-elpa fill-column-indicator from: melpa)
  (pel-autoload-file fill-column-indicator for: fci-mode)
  (define-key pel:highlight "\\" 'fci-mode)
  (define-key pel:          "8"  'fci-mode))
;; For Emacs 27.1 & later use the built-in display-fill-column-indicator-mode.
(unless (version< emacs-version "27.1")
  (define-key pel:highlight "\\" 'display-fill-column-indicator-mode)
  (define-key pel:          "8"  'display-fill-column-indicator-mode))

;; -----------------------------------------------------------------------------
;;* Insert Text Operations - <f11> i
;; - Function Keys - <f11> - Prefix ``<f11> i`` :

;; Used keys in <f11> i:
;; -
;;   D       L
;; c d f     l t
;; M-c M-f
;;     C-M-f
(define-pel-global-prefix pel:insert (kbd "<f11> i"))
(define-key pel:insert        "c"    'copyright)
(define-key pel:insert (kbd "M-c")   'copyright-update)

(define-key pel:insert        "."    'pel-insert-date-dot-time)
(define-key pel:insert        "d"    'pel-insert-date)
(define-key pel:insert        "D"    'pel-insert-date-wkd)
(define-key pel:insert (kbd "C-d")   'pel-insert-date-wkd-short)
(define-key pel:insert        "t"    'pel-insert-date-time)
(define-key pel:insert        "T"    'pel-insert-date-wkd-time)
(define-key pel:insert (kbd "C-t")   'pel-insert-date-wkd-time-short)

(define-key pel:insert (kbd "M-d")   'pel-insert-iso-date)
(define-key pel:insert (kbd "M-D")   'pel-insert-iso-date-wkd)
(define-key pel:insert (kbd "M-t")   'pel-insert-iso-date-time)
(define-key pel:insert (kbd "M-T")   'pel-insert-iso-date-wkd-time)

(define-key pel:insert        "f"    'pel-insert-filename)
(define-key pel:insert        "F"    'pel-insert-filename-and-line)
(define-key pel:insert (kbd "C-f")   'pel-insert-dirname)
(define-key pel:insert (kbd "M-f")   'pel-insert-filename-wtilde)
(define-key pel:insert (kbd "C-M-f") 'pel-insert-dirname-wtilde)

(define-key pel:insert        "l"    'pel-insert-line)
(define-key pel:insert        "n"    'pel-insert-todo-note)
(define-key pel:insert (kbd "<f4> d")  'pel-customize-insert-date-time)
(define-key pel:insert (kbd "<f4> n")  'pel-customize-todo-note)
(define-key pel:insert (kbd "<f4> f")  'pel-customize-insert-filename)

;;** lice
(when (or pel-use-lice
          (eq pel-c-skel-with-license t)
          (eq pel-c++-skel-with-license t)
          (eq pel-clisp-skel-with-license t)
          (eq pel-elisp-skel-with-license t)
          (eq pel-erlang-skel-with-license t))
  (pel-ensure-package-elpa lice from: melpa)
  (pel-autoload-file lice for: lice)
  (define-key pel:insert "L" 'lice)
  (define-key pel:f6 "L" 'lice))

;;** spdx
(when pel-use-spdx
  (pel-ensure-package-elpa spdx from: melpa)
  (define-key prog-mode-map (kbd "C-c i l") 'spdx-insert-spdx)
  (define-key pel:insert (kbd "M-l") 'spdx-insert-spdx)
  (define-key pel:f6 (kbd "M-l") 'spdx-insert-spdx))

;;** smart-dash
(when pel-use-smart-dash
  (define-key pel:insert "-" 'smart-dash-mode))

;;** smartparens
(when pel-use-smartparens
  (pel-ensure-package-elpa smartparens from: melpa)
  (define-pel-global-prefix pel:smartparens (kbd "<f11> ("))

  (define-key pel:smartparens "("         'smartparens-mode)
  (define-key pel:smartparens ")"         'smartparens-strict-mode)
  (define-key pel:smartparens (kbd "M-(") 'smartparens-global-mode)
  (define-key pel:smartparens (kbd "M-)") 'smartparens-global-strict-mode)
  (define-key pel:smartparens "?"         'sp-cheat-sheet)

  ;; Bindings recommended by smartparens author for navigation.  These mostly
  ;; match the behaviour of standard Emacs navigation command bindings.
  ;; However the author uses C-S- combination which is not available in
  ;; terminal mode.  PEL changes some of these bindings to ensure that all
  ;; bindings are available in terminal mode.
  ;;
  ;; sp-forward-sexp (&optional arg)                 ;; C-M-f
  ;; sp-backward-sexp (&optional arg)                ;; C-M-b
  ;; sp-down-sexp (&optional arg)                    ;; C-M-d
  ;; sp-backward-down-sexp (&optional arg)           ;; C-M-a --> C-M-z
  ;; sp-up-sexp (&optional arg)                      ;; C-M-e --> C-M-]
  ;; sp-backward-up-sexp (&optional arg)             ;; C-M-u
  ;; sp-next-sexp (&optional arg)                    ;; C-M-n
  ;; sp-previous-sexp (&optional arg)                ;; C-M-p
  ;; sp-beginning-of-sexp (&optional arg)            ;; C-S-d --> C-M-a
  ;; sp-end-of-sexp (&optional arg)                  ;; C-S-a --> C-M-e
  (declare-function pel-smartparens-augment "pel-smartparens")
  (with-eval-after-load 'smartparens
    ;; Augment functionality of smartparens with PEL support to display
    ;; string just copied or killed.
    (pel-smartparens-augment)

    ;; bind keys that are not autoloaded
    (define-key pel:smartparens (kbd "M-?") 'sp-describe-system)
    (define-key pel:smartparens "i"         'pel-smartparens-info)

    (defvar smartparens-mode-map)       ; quiet byte-compiler
    (declare-function sp-local-pair "smartparens")
    (unless (eq major-mode 'erlang-mode)
      (define-key smartparens-mode-map (kbd "C-M-a")      'sp-beginning-of-sexp)
      (define-key smartparens-mode-map (kbd "C-M-e")      'sp-end-of-sexp)
      (define-key smartparens-mode-map (kbd "C-M-n")      'sp-next-sexp)
      (define-key smartparens-mode-map (kbd "C-M-p")      'sp-previous-sexp)
      (define-key smartparens-mode-map (kbd "<M-f7> n")   'sp-next-sexp)
      (define-key smartparens-mode-map (kbd "<M-f7> p")   'sp-previous-sexp)
      (define-key smartparens-mode-map (kbd "<M-f7> T")   'sp-transpose-hybrid-sexp)
      (define-key smartparens-mode-map (kbd "<M-f7> }")   'sp-add-to-previous-sexp)
      (define-key smartparens-mode-map (kbd "<M-f7> M->") 'sp-slurp-hybrid-sexp))

    (when (eq major-mode 'erlang-mode)
      ;; Activate Erlang-specific support
      (declare-function pel-smartparens-setup-erlang "pel-smartparens")
      (pel-smartparens-setup-erlang)

      ;; and Erlang specific key bindings
      (define-key smartparens-mode-map [remap delete-forward-char] 'pel-sp-delete-char)
      (define-key smartparens-mode-map [remap backward-delete-char-untabify] 'pel-sp-backward-delete-char)
      (define-key smartparens-mode-map (kbd "<M-f7> n")   'pel-sp-next-sexp)
      (define-key smartparens-mode-map (kbd "<M-f7> p")   'pel-sp-previous-sexp)
      (define-key smartparens-mode-map (kbd "<M-f7> }")   'pel-sp-add-to-previous-sexp))

    (define-key smartparens-mode-map (kbd "<M-f7> M-n")   'sp-narrow-to-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> f")     'sp-forward-sexp)
    (define-key smartparens-mode-map (kbd "C-M-f")        'sp-forward-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> b")     'sp-backward-sexp)
    (define-key smartparens-mode-map (kbd "C-M-b")        'sp-backward-sexp)

    (define-key smartparens-mode-map (kbd "<M-f7> F")     'sp-forward-parallel-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> B")     'sp-backward-parallel-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> d")     'sp-down-sexp)
    (define-key smartparens-mode-map (kbd "C-M-d")        'sp-down-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> z")     'sp-backward-down-sexp)
    (define-key smartparens-mode-map (kbd "C-M-z")        'sp-backward-down-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> a")     'sp-beginning-of-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> e")     'sp-end-of-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> j")     'sp-beginning-of-next-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> k")     'sp-beginning-of-previous-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> N")     'sp-end-of-next-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> K")     'sp-end-of-previous-sexp)
    (define-key smartparens-mode-map (kbd "C-M-]")        'sp-up-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> ]")     'sp-up-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> u")     'sp-backward-up-sexp)
    (define-key smartparens-mode-map (kbd "C-M-u")        'sp-backward-up-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> SPC n") 'sp-skip-forward-to-symbol)
    (define-key smartparens-mode-map (kbd "<M-f7> SPC m") 'pel-sp-forward-symbol)
    (define-key smartparens-mode-map (kbd "<M-f7> SPC p") 'pel-sp-backward-symbol)
    (define-key smartparens-mode-map (kbd "<M-f7> SPC .") 'sp-forward-whitespace)
    (define-key smartparens-mode-map (kbd "<M-f7> SPC ,") 'sp-backward-whitespace)
    (define-key smartparens-mode-map (kbd "<M-f7> =")     'sp-copy-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> M-=")   'sp-backward-copy-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> c")     'sp-clone-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> t")     'sp-transpose-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> s")     'sp-push-hybrid-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> >")     'sp-forward-slurp-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> <")     'sp-backward-slurp-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> {")     'sp-add-to-next-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> /")     'sp-forward-barf-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> M-/")   'sp-backward-barf-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> r")     'sp-rewrap-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> w")     'sp-swap-enclosing-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> U")     'sp-unwrap-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> W")     'sp-backward-unwrap-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> C")     'sp-convolute-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> A")     'sp-absorb-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> E")     'sp-emit-sexp)
    ;; (define-key smartparens-mode-map (kbd "<M-f7> ")     'sp-extract-before-sexp)
    ;; (define-key smartparens-mode-map (kbd "<M-f7> ")     'sp-extract-after-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> |")     'sp-split-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> J")     'sp-join-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> <deletechar>")  'sp-change-inner)
    (define-key smartparens-mode-map (kbd "<M-f7> - n")   'sp-change-inner)
    (define-key smartparens-mode-map (kbd "<M-f7> - .")   'sp-change-enclosing)
    (define-key smartparens-mode-map (kbd "<M-f7> l l")   'sp-splice-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> l [")   'sp-splice-sexp-killing-backward)
    (define-key smartparens-mode-map (kbd "<M-f7> l ]")   'sp-splice-sexp-killing-forward)
    (define-key smartparens-mode-map (kbd "<M-f7> l o")   'sp-splice-sexp-killing-around)
    (define-key smartparens-mode-map (kbd "<M-f7> - ]")   'sp-kill-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> - [")   'sp-backward-kill-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> - }")   'sp-kill-hybrid-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> - l")   'sp-kill-whole-line)
    (define-key smartparens-mode-map (kbd "<M-f7> DEL -") 'sp-delete-region)
    (define-key smartparens-mode-map (kbd "<M-f7> - -")   'sp-kill-region)
    (define-key smartparens-mode-map (kbd "<M-f7> DEL n") 'sp-delete-char)
    (define-key smartparens-mode-map (kbd "<M-f7> DEL p") 'sp-backward-delete-char)
    (define-key smartparens-mode-map (kbd "<M-f7> DEL v") 'sp-backward-delete-word)
    (define-key smartparens-mode-map (kbd "<M-f7> DEL w") 'sp-delete-word)
    (define-key smartparens-mode-map (kbd "<M-f7> - v")   'sp-backward-kill-word)
    (define-key smartparens-mode-map (kbd "<M-f7> - w")   'sp-kill-word)
    (define-key smartparens-mode-map (kbd "<M-f7> DEL a") 'sp-backward-delete-symbol)
    (define-key smartparens-mode-map (kbd "<M-f7> DEL s") 'sp-delete-symbol)
    (define-key smartparens-mode-map (kbd "<M-f7> - a")   'sp-backward-kill-symbol)
    (define-key smartparens-mode-map (kbd "<M-f7> - s")   'sp-kill-symbol)
    (define-key smartparens-mode-map (kbd "<M-f7> . n")   'sp-select-next-thing)
    (define-key smartparens-mode-map (kbd "<M-f7> . p")   'sp-select-previous-thing)
    (define-key smartparens-mode-map (kbd "<M-f7> . N")   'sp-select-next-thing-exchange)
    (define-key smartparens-mode-map (kbd "<M-f7> . P")   'sp-select-previous-thing-exchange)
    (define-key smartparens-mode-map (kbd "<M-f7> . .")   'sp-mark-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> TAB")   'sp-indent-adjust-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> <C-M-i>") 'sp-dedent-adjust-sexp)
    (define-key smartparens-mode-map (kbd "<M-f7> M-w (")  'sp-wrap-round)
    (define-key smartparens-mode-map (kbd "<M-f7> M-w [")  'sp-wrap-square)
    (define-key smartparens-mode-map (kbd "<M-f7> M-w {")  'sp-wrap-curly)
    (define-key smartparens-mode-map (kbd "<M-f7> ;")      'sp-comment)
    (define-key smartparens-mode-map (kbd "<M-f7> h .")    'sp-show-enclosing-pair)
    (define-key smartparens-mode-map (kbd "<M-f7> h (")    'sp-highlight-current-sexp)))

;; -----------------------------------------------------------------------------
;;* Keyboard Macro Operations - <f11> k
;; - Function Keys - <f11> - Prefix ``<f11> k`` :

(define-pel-global-prefix pel:kbmacro (kbd "<f11> k"))
(define-key pel:kbmacro "k"   'pel-forget-recorded-keyboard-macro)
(define-key pel:kbmacro "i"  #'insert-kbd-macro)
(define-key pel:kbmacro "?"   'pel-kmacro-ring-show-status)

(when pel-use-centimacro
  ;; Until abo-abo integrates my pull-request that fixes the bugs
  ;; I'll support this package via my copy of the file from my fork
  ;; of the original project at https://github.com/abo-abo/centimacro
  (pel-install-github-file "pierre-rouleau/centimacro/master"
                           "centimacro.el")
  (pel-autoload-file centimacro for:
                     centi-assign
                     centi-summary
                     centi-restore-all)
  (global-set-key (kbd pel-centi-assign-key) 'centi-assign)
  (define-key pel:kbmacro (kbd "M-=")   'centi-assign)
  (define-key pel:kbmacro (kbd "M-?")   'centi-summary)
  (define-key pel:kbmacro (kbd "M-DEL") 'centi-restore-all)
  (pel-eval-after-load centimacro
    ;; Restore PEL's binding of <f5> to `repeat' despite centimacro's default
    ;; customization which binds <f5> to centi-assign.  PEL provides the
    ;; `pel-centi-assign-key' which identifies the key binding for the
    ;; `centi-assign' command.
    (global-set-key (kbd "<f5>") 'repeat)))

(when pel-use-elmacro
  (define-pel-global-prefix pel:elmacro (kbd "<f11> k l"))
  (pel-ensure-package-elpa elmacro from: melpa)
  (pel-autoload-file elmacro for: elmacro-mode)
  (define-key pel:elmacro "l" 'elmacro-mode)
  (pel-eval-after-load elmacro
    (define-key pel:elmacro "m" 'elmacro-show-last-macro)
    (define-key pel:elmacro "c" 'elmacro-show-last-commands)
    (define-key pel:elmacro (kbd "DEL") 'elmacro-clear-command-history)))

(when pel-use-emacros
  (define-pel-global-prefix pel:emacros (kbd "<f11> k e"))
  (pel-install-github-file "pierre-rouleau/emacros/master" "emacros.el")
  (pel-autoload-file emacros for:
                     emacros-load-macros
                     emacros-show-macros
                     emacros-show-macro-names
                     emacros-name-last-kbd-macro-add)
  (add-hook 'find-file-hook #'emacros-load-macros)
  (define-key pel:emacros "L" 'emacros-load-macros)
  (define-key pel:emacros "?" 'emacros-show-macros)
  (define-key pel:emacros "/" 'emacros-show-macro-names)
  (define-key pel:emacros "=" 'emacros-name-last-kbd-macro-add)
  (pel-eval-after-load emacros
    (global-set-key "\C-ce" 'emacros-execute-named-macro)
    (global-set-key "\C-cx" 'emacros-auto-execute-named-macro)
    (define-key pel:emacros "e" 'emacros-execute-named-macro)
    (define-key pel:emacros "R" 'emacros-refresh-macros)
    (define-key pel:emacros "r" 'emacros-rename-macro)
    (define-key pel:emacros "m" 'emacros-move-macro)
    (define-key pel:emacros (kbd "DEL") 'emacros-remove-macro)))

;; ---------------------------------------------------------------------------
;;* Line Control Commands - <f11> l
;; - Function Keys - <f11> - Prefix ``<f11> l`` :

(define-pel-global-prefix pel:linectrl (kbd "<f11> l"))
(define-key pel:linectrl (kbd "<up>")    'pel-lc-previous-logical-line)
(define-key pel:linectrl (kbd "<down>")  'pel-lc-next-logical-line)
(define-key pel:linectrl "c"             'pel-toggle-line-col-modes)
(define-key pel:linectrl "l"            (if (version< emacs-version "26.1")
                                            'linum-mode
                                          'display-line-numbers-mode))
(define-key pel:linectrl "t"            #'toggle-truncate-lines)
(define-key pel:linectrl "v"            #'visual-line-mode)
(when pel-use-atl-long-lines
  (pel-ensure-package-elpa atl-long-lines from: melpa)
  (define-key pel:linectrl "a"           'atl-long-lines-mode))

;; ---------------------------------------------------------------------------
;;* Multiple Cursors - <f11> m
;; - Function Keys - <f11> - Prefix ``<f11> m`` :

(when pel-use-multiple-cursors

  (define-pel-global-prefix pel:mcursors (kbd "<f11> m"))
  (define-pel-global-prefix pel:mcursors-insert (kbd "<f11> m i"))
  (pel-ensure-package-elpa multiple-cursors from: melpa)
  (pel-autoload-file multiple-cursors for:
                     mc/edit-lines
                     mc/mark-next-like-this
                     mc/mark-previous-like-this
                     mc/mark-all-like-this)
  ;; guessing from point
  (define-key pel:mcursors "m" 'mc/mark-all-like-this-dwim)
  (define-key pel:mcursors "M" 'multiple-cursors-mode)
  (define-key pel:mcursors (kbd "M-m") 'mc/mark-all-dwim)
  (define-key pel:mcursors "." 'mc/mark-more-like-this-extended)
  ;; lines
  (define-key pel:mcursors "l" 'mc/edit-lines)
  (define-key pel:mcursors (kbd "C-a") 'mc/edit-beginnings-of-lines)
  (define-key pel:mcursors (kbd "C-e") 'mc/edit-ends-of-lines)
  ;; all like this
  (define-key pel:mcursors "a" 'mc/mark-all-like-this)
  (define-key pel:mcursors (kbd "C-M-a") 'mc/mark-all-like-this-in-defun)
  (define-key pel:mcursors "?" 'mc/mark-all-in-region)
  ;; like this: next and previous, mark, unmark, skip & extended
  (define-key pel:mcursors "n" 'mc/mark-next-like-this)
  (define-key pel:mcursors "p" 'mc/mark-previous-like-this)
  (define-key pel:mcursors "N" 'mc/unmark-next-like-this)
  (define-key pel:mcursors "P" 'mc/unmark-previous-like-this)
  (define-key pel:mcursors (kbd "M-n") 'mc/skip-to-next-like-this)
  (define-key pel:mcursors (kbd "M-p") 'mc/skip-to-previous-like-this)
  ;; word
  (define-key pel:mcursors "w" 'mc/mark-next-word-like-this)
  (define-key pel:mcursors (kbd "M-w") 'mc/mark-next-like-this-word)
  (define-key pel:mcursors "W" 'mc/mark-previous-word-like-this)
  (define-key pel:mcursors (kbd "M-W") 'mc/mark-previous-like-this-word)
  (define-key pel:mcursors (kbd "C-w") 'mc/mark-all-words-like-this)
  (define-key pel:mcursors (kbd "C-M-w") 'mc/mark-all-words-like-this-in-defun)
  ;; symbol
  (define-key pel:mcursors "s" 'mc/mark-next-symbol-like-this)
  (define-key pel:mcursors (kbd "M-s") 'mc/mark-next-like-this-symbol)
  (define-key pel:mcursors "S" 'mc/mark-previous-symbol-like-this)
  (define-key pel:mcursors (kbd "M-S") 'mc/mark-previous-like-this-symbol)
  (define-key pel:mcursors (kbd "C-s") 'mc/mark-all-symbols-like-this)
  (define-key pel:mcursors (kbd "C-M-s") 'mc/mark-all-symbols-like-this-in-defun)
  ;; special
  (define-key pel:mcursors "c" 'set-rectangular-region-anchor)
  (define-key pel:mcursors "t" 'mc/mark-sgml-tag-pair)
  (define-key pel:mcursors "o" 'mc/sort-regions)
  (define-key pel:mcursors "O" 'mc/reverse-regions)
  (define-key pel:mcursors "|" 'mc/vertical-align-with-space)
  ;; insert
  (define-key pel:mcursors-insert "n" 'mc/insert-numbers)
  (define-key pel:mcursors-insert "l" 'mc/insert-letters)
  ;; TODO: put key in mc/keymap
  (autoload 'mc-hide-unmatched-lines-mode "mc-hide-unmatched-line-mode")
  (define-key pel:mcursors (kbd "M-/") 'mc-hide-unmatched-lines-mode)

  (when pel-use-iedit
    (define-key pel:mcursors "e" 'iedit-mode)))

;; ---------------------------------------------------------------------------
;;* Ordering (sorting) - <f11> o
;; - Function Keys - <f11> - Prefix ``<f11> o`` :

(define-pel-global-prefix pel:order (kbd "<f11> o"))
(define-key pel:order "l" #'sort-lines)
(define-key pel:order "p" #'sort-paragraphs)
(define-key pel:order "/" #'sort-pages )
(define-key pel:order "," #'sort-fields)
(define-key pel:order "n" #'sort-numeric-fields)
(define-key pel:order "c" #'sort-columns)
(define-key pel:order "x" #'sort-regexp-fields)
(define-key pel:order "r" #'reverse-region)
(define-key pel:order "F"  'pel-toggle-sort-fold-case)

(defun pel-toggle-sort-fold-case ()
  "Toggle the sort case sensitivity."
  (interactive)
  (message "Sort is now case %s."
           (if (pel-toggle 'sort-fold-case)
               "insensitive"
             "sensitive (the default)")))

;; ---------------------------------------------------------------------------
;;* Project Management - <f11> p
;; - Function Keys - <f11> - Prefix ``<f11> p`` :
;; See also: Projectile, above.

(define-pel-global-prefix pel:project (kbd "<f11> p"))

;; If the user wants to get the latest project.el from Gnu Elpa then install
;; it.  It will override Emacs project.el builtin.  That's a good way to get
;; the latest project.el when not using the latest version of Emacs ≥ 29.1.
;; You must, however, disable the other project.el[cn]
(when pel-use-project-from-elpa
  (unless (pel-in-fast-startup-p)
    (require 'package)
    (when (fboundp 'package-installed-p)
      (unless (package-installed-p 'project)
        (defvar package-install-upgrade-built-in)
        (let ((package-install-upgrade-built-in t))
          (package-install 'project))))))

(pel-eval-after-load project
  (when (boundp 'project-prefix-map)
    (define-key project-prefix-map (kbd "<f1>")   'pel-help-on-project)
    (define-key project-prefix-map (kbd "<f2>")   'pel-customize-pel-project)
    (define-key project-prefix-map (kbd "<f3>")   'pel-customize-project)
    (define-key project-prefix-map (kbd "<f4> d") 'project-forget-project)
    (define-key project-prefix-map (kbd "<f4> A") 'project-remember-projects-under)
    (if (or pel-emacs-31-or-later-p pel-use-project-from-elpa)
        (progn
          (define-key project-prefix-map (kbd "<f4> a") 'project-remember-project)
          (define-key project-prefix-map (kbd "C-f") 'project-root-find-file)
          (define-key project-prefix-map (kbd "M-d") 'project-find-matching-buffer)
          (define-key project-prefix-map (kbd "C-s") 'project-save-some-buffers))
      ;;
      ;; project-recompile became autoloaded in Emacs 31 (or project 0.12) only.
      (pel-autoload-file project for: project-recompile))
    (define-key project-prefix-map "C" 'project-recompile)
    (define-key project-prefix-map (kbd "M-d") 'project-forget-zombie-projects)
    (define-key project-prefix-map "O" 'project-prefix-or-any-command)
    (define-key project-prefix-map "S" 'project-search)))

(when pel-use-find-file-in-project
  ;; CAUTION: This package needs some work. Project.el and Projectile are MUCH
  ;; better!
  (pel-install-github-file "redguardtoo/find-file-in-project/master"
                           "find-file-in-project.el")
  (pel-autoload-file find-file-in-project for:
                     find-file-in-project-by-selected)
  (define-pel-global-prefix pel:ffip (kbd "<f11> p f"))
  (define-key pel:ffip "f" 'find-file-in-project-by-selected))

;; -----------------------------------------------------------------------------
;;* Register Commands - <f11> r
;; - Function Keys - <f11> - Prefix ``<f11> r`` :

(define-pel-global-prefix pel:register (kbd "<f11> r"))
(define-key pel:register "l"    #'list-registers)
(define-key pel:register "v"    #'view-register)
;;
(define-key pel:register " "     'pel-point-to-register)
(define-key pel:register "+"    #'increment-register)
(define-key pel:register "F"     'pel-filename-to-register)
(define-key pel:register "f"     'pel-frameset-to-register)
(define-key pel:register "k"     'pel-kmacro-to-register)
(define-key pel:register "n"     'pel-number-to-register)
(define-key pel:register "r"     'pel-copy-rectangle-to-register)
(define-key pel:register "s"     'pel-copy-to-register)
(define-key pel:register "w"     'pel-window-configuration-to-register)
;;
(define-key pel:register ","    #'prepend-to-register)
(define-key pel:register "."    #'append-to-register)
;;
(define-key pel:register "j"    #'jump-to-register)
(define-key pel:register "i"    #'insert-register)

;; -----------------------------------------------------------------------------
;;* Search/Replace Commands - <f11> s
;; - Function Keys - <f11> - Prefix ``<f11> s`` :
;; "S" reserved

(global-set-key (kbd "M-<f5>") 'pel-search-word-from-top)

(when pel-emacs-27-or-later-p
  ;; Emacs 27 introduces isearch-lazy-count which provides the match count
  ;; but only for isearch.
  (unless pel-use-anzu
    (setq-default isearch-lazy-count t
                  ;; more history entries than Emacs's default of 16
                  search-ring-max 200
                  regexp-search-ring-max 200))

  (when pel-emacs-28-or-later-p
    ;; Activate the very useful motion key bindings during isearch
    (when (boundp 'isearch-allow-motion)
      (setq-default isearch-allow-motion t))))

(define-pel-global-prefix pel:search-replace (kbd "<f11> s"))
(define-pel-global-prefix pel:search-replace-setup (kbd "<f11> s <f4>"))

(define-key pel:search-replace "."  'isearch-forward-symbol-at-point)
(define-key pel:search-replace "_"  'isearch-forward-symbol)
(define-key pel:search-replace "b" #'search-backward)
(define-key pel:search-replace "f" #'search-forward)
(define-key pel:search-replace "o" #'multi-occur)
(define-key pel:search-replace "O" #'multi-occur-in-matching-buffers)
(define-key pel:search-replace (kbd "M-o") 'pel-multi-occur-in-this-mode)
(define-key pel:search-replace "r" #'replace-string)
(define-key pel:search-replace "?"  'pel-show-search-status)
(define-key pel:search-replace " "  'pel-search-two-spaces)
(define-key pel:search-replace (kbd "RET") 'pel-search-empty-line)
(define-key pel:search-replace "," 'pel-isearch-in)
(when pel-use-fzf
  (define-key pel:search-replace "z" 'fzf-find-in-buffer))
(define-key pel:search-replace (kbd "M-%") 'pel-dirtree-find-replace)
(define-key pel:search-replace (kbd "M-u") 'pel-dirtree-replace-undo)
(define-key pel:search-replace "%"         'pel-dt-fr-changed-files-in-dired)
(define-key pel:search-replace-setup "b"   'pel-dt-fr-set-backup-suffix)
(define-key pel:search-replace-setup "c"   'pel-dt-fr-toggle-fixedcase)
(define-key pel:search-replace-setup "l"   'pel-dt-fr-toggle-literal)

(global-set-key (kbd "M-s m") 'pel-multi-occur-in-this-mode)
(global-set-key (kbd "M-s /") 'pel-multi-occur-in-all)


(define-pel-global-prefix pel:search-word (kbd "<f11> s w"))
(define-key pel:search-word "."   'pel-search-word-from-top)
(define-key pel:search-word "f"  #'word-search-forward)
(define-key pel:search-word "F"  #'word-search-forward-lax)
(define-key pel:search-word "b"  #'word-search-backward)
(define-key pel:search-word "B"  #'word-search-backward-lax)
(define-key pel:search-word "i"  #'isearch-forward-word)

(define-pel-global-prefix pel:search-mode (kbd "<f11> s m"))
(define-key pel:search-mode "?"   'pel-show-search-case-state)
(define-key pel:search-mode "f"   'pel-toggle-case-fold-search)
(define-key pel:search-mode "u"   'pel-toggle-search-upper-case)
(define-key pel:search-mode "l"  #'isearch-toggle-lax-whitespace)

;; --
;;** Search Tool Control

;; Search done by C-s:
;;  - ISearch and anzu
(when pel-use-anzu
  (pel-ensure-package-elpa anzu from: melpa)
  (pel-autoload-file anzu for: global-anzu-mode)
  (when (eq pel-initial-search-tool 'anzu)
    (pel-after-startup-do (global-anzu-mode +1))))
;;  - swiper
(when pel-use-swiper
  (pel-ensure-package-elpa swiper from: melpa)
  (pel-autoload-file swiper for: swiper)
  (when (eq pel-initial-search-tool 'swiper)
    (global-set-key "\C-s" 'swiper)))

(when pel-use-isearch-mb
  (pel-ensure-package-elpa isearch-mb from: gnu)
  (pel-autoload-file isearch-mb for: isearch-mb-mode)
  (when (eq pel-use-isearch-mb 'use-from-start)
    (isearch-mb-mode 1))
  (define-key pel:search-replace "i" 'isearch-mb-mode))

(when pel-use-cexp
  ;; download and byte-compile cexp if not already present
  ;; Do it after compiling pel_keys.el, when pel-init load pel_keys.
  (pel-install-github-files "TobiasZawada/cexp/master" '("cexp.el"
                                                         "cexp-test.el"))
  (pel-autoload-file cexp for: cexp-search-forward)
  (define-key pel:search-replace "c" 'cexp-search-forward))

(defun pel-number-of-available-search-tools ()
  "Return the number of available search tools."
  (let ((count 1))
    (dolist (option '(pel-use-anzu
                      pel-use-swiper))
      (when (eval option)
        (pel+= count 1)))
    count))

(when (> (pel-number-of-available-search-tools) 1)
  (pel-autoload-file pel-search for:
                     pel-select-search-tool)
  (define-key pel:search-replace "s" 'pel-select-search-tool)
  (define-key pel:help           "s" 'pel-show-search-status))

;; --
;;** Regular Expression Builder (part of Emacs).

;; Enhance the regular expression builder mode with useful key bound commands.
(declare-function pel-reb-enhance "pel-search" ())
(add-hook 'reb-mode-hook #'pel-reb-enhance)

(define-pel-global-prefix pel:regexp (kbd "<f11> s x"))
(define-key pel:regexp      " "   'pel-insert-regexp)
(define-key pel:regexp      "b"  #'re-search-backward)
(global-set-key      (kbd "M-R") #'re-search-backward)
(define-key pel:regexp      "f"  #'re-search-forward)
(define-key pel:regexp      "q"  #'query-replace-regexp)
(define-key pel:regexp      "r"  #'replace-regexp)
(define-key pel:regexp      "i"  #'isearch-query-replace-regexp)
(define-key pel:regexp      "B"  #'re-builder)
;; add it here because C-M-% cannot be typed in terminal mode
(define-key pel:regexp  (kbd "M-B")  'pel-reb-re-syntax)
(when pel-bind-keys-for-regexp
  (define-key global-map (kbd "C-c r") 'replace-regexp)
  (define-key global-map (kbd "C-c q") 'query-replace-regexp)
  (define-key global-map (kbd "C-c Q") 'isearch-query-replace-regexp))
;;

;; --
;;** Other Regular Expression support

(when pel-use-regex-tool
  (defun pel-select-regex-tool-backend ()
    "Select regexp-tool backend via customization."
    (interactive)
    (customize-option 'regex-tool-backend))

  (pel-ensure-package-elpa regex-tool from: melpa)
  (pel-autoload-file regex-tool for: regex-tool)
  (define-key pel:regexp "T" 'regex-tool)
  (pel-eval-after-load regex-tool
    (when (boundp 'regex-tool-mode-map)
      (define-key
        regex-tool-mode-map (kbd "C-c <f2>")
        'pel-select-regex-tool-backend))))

(when pel-use-pcre2el
  (pel-ensure-package-elpa pcre2el from: melpa)
  (pel-autoload-file pcre2el for:
                     rxt-mode
                     pcre-mode)
  (define-key pel:regexp "p" 'rxt-mode)
  (define-key pel:regexp "P" 'pcre-mode))

(when pel-use-visual-regexp
  (pel-ensure-package-elpa visual-regexp from: melpa)
  (pel-autoload-file visual-regexp for:
                     vr/replace
                     vr/query-replace
                     vr/mc-mark)
  (define-key pel:regexp "R" 'vr/replace)
  (define-key pel:regexp "Q" 'vr/query-replace)
  (when pel-use-multiple-cursors
    (define-key pel:regexp "M" 'vr/mc-mark))

  (pel-autoload-file pel-search-regexp for:
                     pel-select-search-regexp-engine
                     pel-replace-regexp
                     pel-query-replace-regexp)
  (define-key pel:search-replace "S" 'pel-select-search-regexp-engine)
  ;; replace some already bound keys
  (define-key pel:regexp "r" 'pel-replace-regexp)
  (define-key pel:regexp "q" 'pel-query-replace-regexp)
  (when pel-bind-keys-for-regexp
    (define-key global-map (kbd "C-c r") 'pel-replace-regexp)
    (define-key global-map (kbd "C-c q") 'pel-query-replace-regexp)
    (when pel-use-multiple-cursors
      (define-key global-map (kbd "C-c m") 'vr/mc-mark))))

(when pel-use-visual-regexp-steroids
  (pel-ensure-package-elpa visual-regexp-steroids from: melpa)
  (pel-autoload-file visual-regexp-steroids for:
                     vr/select-replace
                     vr/select-query-replace
                     vr/select-mc-mark
                     vr/isearch-forward
                     vr/isearch-backward)
  (define-key pel:regexp (kbd "M-r") 'vr/select-replace)
  (define-key pel:regexp (kbd "M-q") 'vr/select-query-replace)
  (define-key pel:regexp (kbd "M-m") 'vr/select-mc-mark)
  (define-key pel:regexp (kbd "C-s") 'vr/isearch-forward)
  (define-key pel:regexp (kbd "C-r") 'vr/isearch-backward))

;; Choices:
;; - Standard Emacs Search/Replace
;; - Visual Regexp
;; - Visual Regexp - emacs plain
;; - Visual Regexp - emacs
;; - Visual Regexp - pcre2el
;; - Visual Regexp - python

;; - - -
;; xr-lint
;; xr-pp
;; xr - Emacs regexp parser and analyzer

(when pel-use-xr
  (pel-ensure-package-elpa xr from: gnu)
  (pel-autoload-file xr for:
                     xr-pp
                     xr-lint)
  (pel-autoload-file pel-xr for:
                     pel-xr-at-point
                     pel-xr-regxp
                     pel-xr-lint
                     pel-xr-lint-at-point)
  (define-key pel:regexp "x" 'pel-xr-at-point)
  (define-key pel:regexp "X" 'pel-xr-regxp)
  (define-key pel:regexp "l" 'pel-xr-lint-at-point)
  (define-key pel:regexp "L" 'pel-xr-lint))

;; - - -
;;** relint

(when pel-use-relint
  ;; provide access to the command via search/regexp and elisp/analyze
  (define-pel-global-prefix pel:regxp-lint (kbd "<f11> s x M-l"))
  (define-pel-global-prefix pel:elisp-regxp-lint (kbd "<f11> SPC l a l"))

  (pel-ensure-package-elpa relint from: gnu)
  (pel-autoload-file relint for:
                     relint-current-buffer
                     relint-file
                     relint-directory)
  (define-key pel:regxp-lint "b" 'relint-current-buffer)
  (define-key pel:regxp-lint "f" 'relint-file)
  (define-key pel:regxp-lint "d" 'relint-directory)
  (define-key pel:elisp-regxp-lint "b" 'relint-current-buffer)
  (define-key pel:elisp-regxp-lint "f" 'relint-file)
  (define-key pel:elisp-regxp-lint "d" 'relint-directory))

;; -----------------------------------------------------------------------------
;;* Speedbar/SR-Speedbar Commands - <f11> M-s
;; - Function Keys - <f11> - Prefix ``<f11> M-s`` :

(when pel-use-speedbar
  ;; Install sr-speedbar from my GitHub depot instead of from Melpa,
  ;; because Melpa follows the older version in emacsmirror. I'm keeping
  ;; mine closer to what's available in the emacswiki.
  (pel-install-github-file "pierre-rouleau/sr-speedbar/master"
                           "sr-speedbar.el")
  (pel-autoload-file sr-speedbar for:
                     sr-speedbar-toggle
                     sr-speedbar-window-p)
  (define-pel-global-prefix pel:speedbar (kbd "<f11> M-s"))
  (define-key pel:speedbar "?"          'pel-speedbar-info)
  (define-key pel:speedbar (kbd "M-s")  'pel-open-close-speedbar)
  (define-key pel:speedbar (kbd "M-b")  'pel-sr-speedbar-toggle-select-behaviour)
  (define-key pel:speedbar (kbd "M-t")  'pel-toggle-to-speedbar)
  (define-key pel:speedbar (kbd "M-R")  'pel-speedbar-toggle-refresh)
  (define-key pel:speedbar (kbd "M-r")  'pel-speedbar-refresh)
  (define-key pel:speedbar (kbd "M-a")  'pel-speedbar-toggle-show-all-files)
  (define-key pel:speedbar (kbd "M-o")  'pel-speedbar-toggle-sorting)
  (define-key pel:speedbar (kbd "M-f")  'pel-speedbar-focus-current-file)
  ;; (define-key pel:speedbar "e"  #'speedbar-toggle-etags)
  (define-key pel:speedbar (kbd "M-i") 'pel-speedbar-toggle-images)


  (defun pel--sr-speedbar-setup()
    "Setup the sr-speedbar hooks."
    ;; Remove sr-speedbar hooks that switch back to the speedbar buffer
    (declare-function sr-speedbar-before-visiting-file-hook "sr-speedbar")
    (declare-function sr-speedbar-before-visiting-tag-hook  "sr-speedbar")
    (declare-function sr-speedbar-visiting-file-hook        "sr-speedbar")
    (declare-function sr-speedbar-visiting-tag-hook         "sr-speedbar")
    (remove-hook 'speedbar-before-visiting-file-hook #'sr-speedbar-before-visiting-file-hook)
    (remove-hook 'speedbar-before-visiting-tag-hook  #'sr-speedbar-before-visiting-tag-hook)
    (remove-hook 'speedbar-visiting-file-hook        #'sr-speedbar-visiting-file-hook)
    (remove-hook 'speedbar-visiting-tag-hook         #'sr-speedbar-visiting-tag-hook)
    ;; Instead add hooks to a command can controls the behaviour
    (declare-function pel-sr-speedbar-visiting-control "pel-speedbar" ())
    (add-hook 'speedbar-visiting-file-hook #'pel-sr-speedbar-visiting-control t)
    (add-hook 'speedbar-visiting-tag-hook  #'pel-sr-speedbar-visiting-control t))
  (declare-function pel--sr-speedbar-setup "pel_keys")

  (pel-eval-after-load sr-speedbar
    (advice-add 'sr-speedbar-open :after (function pel--sr-speedbar-setup)))

  ;; Note: when pel-use-projectile-speedbar is active
  ;;       then pel-use-speedbar is also active, as imposed by
  ;;       the end of pel--options.el.
  (when pel-use-projectile-speedbar
    (defvar projectile-command-map)     ; prevent compiler warning
    (pel-ensure-package-elpa projectile-speedbar from: melpa)
    (pel-autoload-file projectile-speedbar for:
                       projectile-speedbar-open-current-buffer-in-tree
                       projectile-speedbar-toggle)
    (pel-eval-after-load projectile
      (define-key projectile-command-map (kbd "M-s")
        'projectile-speedbar-open-current-buffer-in-tree))))

;; ---------------------------------------------------------------------------
;; - Function Keys - <f11> -        ``<f11> T`` : Directory Tree
;; The <f11> T key is assigned to ztree-dir when pel-use-ztree is t.
;; See the code above.

;; ---------------------------------------------------------------------------
;;* Text Control Commands - <f11> t
;; - Function Keys - <f11> - Prefix ``<f11> t`` :

(define-pel-global-prefix pel:text (kbd "<f11> t"))
(define-key pel:text "c"   'pel-capitalize-word-or-region)
(define-key pel:text "l"   'pel-downcase-word-or-region)
(define-key pel:text "u"   'pel-upcase-word-or-region)
(define-key pel:text "i"  #'toggle-input-method)
(define-key pel:text "I"  #'set-input-method)
(define-key pel:text "o"  #'overwrite-mode)
;; RESERVED          "O"  #'nhexl-overwrite-only-mode)
(define-key pel:text "p"  #'picture-mode)
(define-key pel:text "s"   'pel-screen-log-fix-rendering)
;;

;; TODO: investigate the following:
;; The following does not work.  I don't know why yet.
;; (defun pel-toggle-nhexl ()
;;   "Toggle buffer between normal text and nhexl/nibble mode."
;;   (interactive)
;;   (if (and (boundp 'nhexl-mode) nhexl-mode)
;;       (progn
;;         ;; Disabling (commented-out code) does not work.  Why?
;;         ;(nhexl-overwrite-only-mode nil)
;;         ;(nhexl-nibble-edit-mode)
;;         ;(nhexl-mode)
;;         (user-error "To deactivate nhexl modes,\
;;  issue the following 2 commands:\
;; \n M-x nhexl-mode\
;; \n M-x nhexl-nibble-edit-mode"))
;;     (progn
;;       (nhexl-mode t)
;;       (nhexl-nibble-edit-mode t)
;;       (message "Activating nhexl nibble mode"))))

(when pel-use-nhexl-mode
  (pel-ensure-package-elpa nhexl-mode from: gnu)
  (pel-autoload-file nhexl-mode for:
                     nhexl-mode
                     nhexl-nibble-edit-mode
                     nhexl-overwrite-only-mode)
  (define-key pel:text   "O"  #'nhexl-overwrite-only-mode)
  (define-key pel:buffer "x"  #'nhexl-mode)
  ;; Toggle nibble editing (mainly useful in nhexl mode,
  ;; but can also be used in normal mode to enter character
  ;; in hexadecimal easily)
  (define-key pel:buffer "X"  #'nhexl-nibble-edit-mode))

;; - Optimized keys for Case Conversion
;; ------------------------------------
;; Take advantage of the Shift key with Meta for these operations,
;; since the original Emacs commands break the visible region anyway
;; so we don't have to worry about stealing the Shift key when we want
;; to use one of the case conversion command.
(global-set-key (kbd "M-c")     'pel-downcase-word-or-region)
(global-set-key (kbd "M-C")     'pel-upcase-word-or-region)
(global-set-key (kbd "M-T")     'pel-capitalize-word-or-region)
;; Also extend the original functionality of the Emacs upcase-region and
;; downcase-region with the ability to work on single or consecutive letters.
(global-set-key (kbd "C-x C-u") 'pel-upcase-letter)
(global-set-key (kbd "C-x C-l") 'pel-downcase-letter)

;; The following does not work and I don;t know why
;; (defun pel-toggle-overwrite ()
;;   "Toggle the overwrite mode.  Support normal and nhexl modes."
;;   (interactive)
;;   (if (and (boundp 'nhexl-mode) nhexl-mode)
;;       (if nhexl-overwrite-only-mode
;;           (nhexl-overwrite-only-mode nil)
;;         (nhexl-overwrite-only-mode t))
;;     (progn
;;       (overwrite-mode)
;;       (message "Toggled overwrite in text mode".))))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;* Text Align - <f11> t a
;; - Function Keys - <f11> - Prefix ``<f11> t a``:

(define-pel-global-prefix pel:align (kbd "<f11> t a"))
(define-key pel:align "a"     #'align)
(define-key pel:align "c"     #'align-current)
(define-key pel: (kbd "M-a")  #'align-current)
(define-key pel:align "e"     #'align-entire)
(define-key pel:align "l"     #'align-newline-and-indent)
(define-key pel2: (kbd "M-a") #'align-regexp)
(define-key pel2: (kbd "M-A")  'pel-multi-align-regexp)
(define-key pel:align "r"     #'align-regexp)
(define-key pel:align "h"     #'align-highlight-rule)
(define-key pel:align "H"     #'align-unhighlight-rule)
(define-key pel:align "w"      'pel-align-words-vertically)
(define-key pel:align "?"      'pel-align-info)


;; - Alias for align-regexp: ar
;; ----------------------------
;; Use M-x ar to align a region with a regular expression.
(defalias 'ar #'align-regexp)

(defun pel--activate-align-on-return ()
  "Activate aligning on return."
  (defvar pel-newline-does-align) ;forward declare: prevent warnings.
  (setq pel-newline-does-align t))
(declare-function pel--activate-align-on-return "pel_keys")

(pel-add-hook-for 'pel-modes-activating-align-on-return
                  #'pel--activate-align-on-return)

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;* Enriched Text - <f11> t e
;; - Function Keys - <f11> - Prefix ``<f11> t e``:
(define-pel-global-prefix pel:enriched-text (kbd "<f11> t e"))

(define-key pel:enriched-text "e" #'enriched-mode)

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;* Text Fill - <f11> t f
;; - Function Keys - <f11> - Prefix ``<f11> t f``:
;;
(define-pel-global-prefix pel:fill (kbd "<f11> t f"))
(define-key pel:fill "?"    'pel-show-fill-columns)
(define-key pel:fill "c"   #'set-fill-column)
(define-key pel:fill "."   #'set-fill-prefix)
(define-key pel:fill "C"   #'auto-fill-mode)
(define-key pel:fill ";"    'pel-auto-fill-only-comments)
(define-key pel:fill "f"   #'refill-mode)
(define-key pel:fill "l"   #'lisp-fill-paragraph)
(define-key pel:fill "i"   #'fill-individual-paragraphs)
(define-key pel:fill "n"   #'fill-nonuniform-paragraphs)
(define-key pel:fill "p"   #'fill-paragraph)
(define-key pel:fill "r"   #'fill-region)
(define-key pel:fill "q"   #'fill-region-as-paragraph)

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;* Text Justification - <f11> t j
;; - Function Keys - <f11> - Prefix ``<f11> t j``:
;;
(define-pel-global-prefix pel:justification (kbd "<f11> t j"))
(define-key pel:justification "b" #'set-justification-full) ;'b' for "both-side"
(define-key pel:justification "c" #'set-justification-center)
(define-key pel:justification "l" #'set-justification-left)
(define-key pel:justification "u" #'set-justification-none) ; un-justify
(define-key pel:justification "r" #'set-justification-right)

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;* Text Word Modes - <f11> t m
;; - Function Keys - <f11> - Prefix ``<f11> t m``:
;;
(define-pel-global-prefix pel:textmodes (kbd "<f11> t m"))
(define-key pel:textmodes "'" #'electric-quote-local-mode)
(define-key pel:textmodes "?"  'pel-show-text-modes)
(define-key pel:textmodes "b" #'subword-mode)
(define-key pel:textmodes "d" #'delete-selection-mode)
(define-key pel:textmodes "g" #'glasses-mode)
(define-key pel:textmodes "p" #'superword-mode)
(define-key pel:textmodes "s"  'pel-toggle-sentence-end)
(define-key pel:textmodes "v" #'visible-mode)
(define-key pel:textmodes "w" #'whitespace-mode)
(define-key pel:textmodes "e" #'enriched-mode)
(define-key pel:textmodes "y" #'prettify-symbols-mode)

(defun pel--activate-superword-mode ()
    "Activate superword mode."
  (superword-mode 1))
(declare-function pel--activate-superword-mode "pel_keys")
(pel-add-hook-for 'pel-modes-activating-superword-mode
                  #'pel--activate-superword-mode)

(defun pel--activate-subword-mode ()
    "Activate subword mode."
  (subword-mode 1))
(declare-function pel--activate-subword-mode "pel_keys")
(pel-add-hook-for 'pel-modes-activating-subword-mode
                  #'pel--activate-subword-mode)

(defun pel--activate-glasses-mode ()
    "Activate glasses mode."
  (glasses-mode 1))
(declare-function pel--activate-glasses-mode "pel_keys")
(pel-add-hook-for 'pel-modes-activating-glasses-mode
                  #'pel--activate-glasses-mode)

(defun pel--activate-auto-fill-mode ()
    "Activate auto-fill mode."
  (auto-fill-mode 1))
(declare-function pel--activate-auto-fill-mode "pel_keys")
(pel-add-hook-for 'pel-modes-activating-auto-fill-mode
                  #'pel--activate-auto-fill-mode)

(defun pel--activate-whitespace-mode ()
    "Activate whitespace mode."
  (whitespace-mode 1))
(declare-function pel--activate-whitespace-mode "pel_keys")
(pel-add-hook-for 'pel-modes-activating-whitespace-mode
                  #'pel--activate-whitespace-mode)

(defun pel--activate-electric-quote-local-mode ()
    "Activate quote-local mode."
  (electric-quote-local-mode 1))
(declare-function pel--activate-electric-quote-local-mode "pel_keys")
(pel-add-hook-for 'pel-modes-activating-electric-quote-local-mode
                  #'pel--activate-electric-quote-local-mode)

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;* Text Transpose Commands - <f11> t t
;; Function Keys - <f11> - Prefix ``<f11> t t``:
;;
(define-pel-global-prefix pel:text-transpose (kbd "<f11> t t"))
(define-key pel:text-transpose "c"  #'transpose-chars)
(define-key pel:text-transpose "w"  #'transpose-words)
(define-key pel:text-transpose "l"  #'transpose-lines)
(define-key pel:text-transpose "s"  #'transpose-sentences)
(define-key pel:text-transpose "p"  #'transpose-paragraphs)
(define-key pel:text-transpose "x"  #'transpose-sexps)
(define-key pel:text-transpose "r"  #'transpose-regions)
(define-key pel:text-transpose "W"   'subword-transpose)
;; TODO: pel-transpose-functions, pel-transpose-classes,
;;       pel-transpose-statements, pel-transpose-clauses

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;* Text Whitespace Commands - <f11> t w
;; - Function Keys - <f11> - Prefix ``<f11> t w`` :
;;
(define-pel-global-prefix pel:text-whitespace (kbd "<f11> t w"))
(define-key pel:text-whitespace " "         #'untabify)
(define-key pel:text-whitespace (kbd "TAB") #'tabify)
(define-key pel:text-whitespace (kbd "RET")  'pel-delete-all-dual-consecutive-blank-lines)
(define-key pel:text-whitespace "I"          'pel-toggle-indent-tabs-mode)
(define-key pel:text-whitespace "."         #'cycle-spacing)
(define-key pel:text-whitespace "c"         #'whitespace-cleanup)
(define-key pel:text-whitespace "e"          'pel-toggle-indicate-empty-lines)
(define-key pel:text-whitespace "m"         #'whitespace-mode)
(define-key pel:text-whitespace "o"         #'whitespace-toggle-options)
(define-key pel:text-whitespace "T"        'pel-toggle-show-trailing-whitespace)
(define-key pel:text-whitespace "t"         #'delete-trailing-whitespace)
(define-key pel:text-whitespace (kbd "M-W") 'pel-toggle-delete-trailing-space-on-save)

;; ---------------------------------------------------------------------------
;;* Time-Tracking - <f11> T
;; - Function Keys - <f11> - Prefix ``<f11> T`` :
(define-pel-global-prefix pel:time (kbd "<f11> T"))
(when pel-use-timeclock
  (define-key pel:time "W"         'display-time-world)
  (define-key pel:time (kbd "M-d") 'timeclock-mode-line-display)
  ;; add standard key bindings.
  (define-key ctl-x-map "ti" 'timeclock-in)
  (define-key ctl-x-map "to" 'timeclock-out)
  (define-key ctl-x-map "tc" 'timeclock-change)
  (define-key ctl-x-map "tr" 'timeclock-reread-log)
  (define-key ctl-x-map "tu" 'timeclock-update-mode-line)
  (define-key ctl-x-map "tw" 'timeclock-when-to-leave-string)

  (when pel-use-timeclock-timelog
    (pel-install-github-file "pierre-rouleau/timelog/master" "timelog.el")
    (pel-autoload-file timelog for:
                       timelog-summarize-day
                       timelog-summarize-today
                       timelog-summarize-month
                       timelog-summarize-range
                       timelog-summarize-each-day-in-range
                       timelog-current-project
                       timelog-workday-elapsed
                       timelog-open-file)
    (define-key ctl-x-map "tld" 'timelog-summarize-day)
    (define-key ctl-x-map "tlt" 'timelog-summarize-today)
    (define-key ctl-x-map "tlm" 'timelog-summarize-month)
    (define-key ctl-x-map "tlr" 'timelog-summarize-range)
    (define-key ctl-x-map "tlD" 'timelog-summarize-each-day-in-range)
    (define-key ctl-x-map "tlp" 'timelog-current-project)
    (define-key ctl-x-map "tle" 'timelog-workday-elapsed)
    (define-key ctl-x-map "tlf" 'timelog-open-file)))

;; (when pel-use-chronometrist
;;   (pel-ensure-package-elpa chronometrist from: melpa-stable))

;; ---------------------
;;** Time Management tools
(when pel-use-tzc
  (pel-ensure-package-elpa tzc from: melpa))

;; ---------------------------------------------------------------------------
;;* Tree-Sitter operations - <f11> C-t
;; - Function Keys - <f11> - Prefix ``<f11> C-t`` :
(when pel-use-tree-sitter

  (define-pel-global-prefix pel:tree-sitter (kbd "<f11> C-t"))
  (define-key pel:tree-sitter (kbd "<f1>")  'pel-treesit-help)
  (define-key pel:tree-sitter (kbd "<f2>")  'pel-treesit-customize)
  (define-key pel:tree-sitter (kbd "<f3>")  'pel-treesit-emacs-customize)
  (define-key pel:tree-sitter (kbd "C-t")   'pel-treesit-toggle-mode)
  (define-key pel:tree-sitter "e"  'treesit-explore-mode)
  (define-key pel:tree-sitter "i"  'treesit-inspect-mode)
  (define-key pel:tree-sitter "?"  'pel-treesit-check-setup))

;; ---------------------------------------------------------------------------
;;* VCS Operations - <f11> v
;; - Function Keys - <f11> - Prefix ``<f11> v`` :
;;
(define-pel-global-prefix pel:vcs (kbd "<f11> v"))
(define-key pel:vcs "v"  'vc-dir)
(define-key pel:vcs "s"  'pel-vcs-switch-backend)
(define-key pel:vcs "l"  'pel-vcs-toggle-vc-log)

;; ----------------
;;** Git support
(if pel-use-magit
    ;; Magit includes magit-section, so if pel-use-magit is turned on
    ;; there's no point checking `pel-use-magit-section'.
    (progn
      (define-pel-global-prefix pel:vcs-magit (kbd "<f11> v g"))

      ;; Magit delays its key bindings after Emacs initialization to avoid adding
      ;; bindings to commands that already have one.  PEL circumvents this to add
      ;; one key binding under pel:vcs so that familiar Magit key bindings are
      ;; available while also providing a PEL VCS binding indicating that Magit is
      ;; available: it also delays it using the after-init-hook *and* appends to
      ;; ensure that this hook will be executed after Magit bind its keys.
      (defun pel--cfg-magit-keys ()
        "Delayed Magit configuration - add extra key bindings to Magit."
        (define-key pel:vcs-magit "s" 'magit-status))
      (declare-function pel--cfg-magit-keys "pel_keys" ())

      (pel-ensure-package-elpa magit from: melpa)
      (pel-autoload-file magit for:
                         magit
                         magit-status)
      (pel-defer-run pel--cfg-magit-keys)
      ;;
      (when pel-use-treemacs-magit
        (pel-ensure-package-elpa treemacs-magit from: melpa)))
  ;; `pel-use-magit' is off: check `pel-use-magit-section'
  (when pel-use-magit-section
    (pel-ensure-package-elpa magit-section from: melpa)))

(when pel-use-gitignore
  (pel-ensure-package-elpa git-modes from: melpa))

;; ----------------
;;** Mercurial Support
(when pel-use-monky
  (define-pel-global-prefix pel:vcs-monky (kbd "<f11> v m"))
  (pel-ensure-package-elpa monky from: melpa)
  (pel-autoload-file monky for: monky-status)
  (define-key pel:vcs-monky "s"  'monky-status)
  (define-key pel:vcs-monky "b"  'monky-blame-current-file))

(when pel-use-hgignore
  ;; Install & compile hgignore-mode if requested.  No key assignment;
  ;; the package installation will activate the file name association
  ;; and the auto-loading.
  (pel-ensure-package-elpa hgignore-mode from: melpa))

;; ----------------
;;** Perforce Support
;; [:todo 2022-03-22, by Pierre Rouleau: Complete Perforce support, delay
;; load, add <f11> and <f12> key support, ensure that both work together, document.]
(when pel-use-perforce
  (when (memq pel-use-perforce '(both vc-p4))
    (pel-install-file
     "https://swarm.workshop.perforce.com/downloads/guest/magnus_henoch/vc-p4/p4-lowlevel.el"
     "p4-lowlevel.el")
    (pel-install-file
     "https://swarm.workshop.perforce.com/downloads/guest/magnus_henoch/vc-p4/vc-p4.el"
     "vc-p4.el")
    (pel-soft-require-or-warn vc-p4))
  (when (memq pel-use-perforce '(both p4))
    (pel-ensure-package-elpa p4 from: melpa)
    (pel-soft-require-or-warn p4))
  (when (and (eq pel-use-perforce 'both)
             (boundp 'p4-do-find-file))
    (setq p4-do-find-file nil)))

;; ----------------
;;** Subversion Support
(when pel-use-dsvn
  (pel-ensure-package-elpa dsvn from: melpa))

(when pel-use-psvn
  (pel-install-file
   "https://raw.githubusercontent.com/pierre-rouleau/psvn/main/psvn.el"
   "psvn.el"))

;; PEL extends the vc package for subversion by dynamically adding the
;; the --verbose switch to `vc-svn-global-switches' when
;; `pel-vcs-svn-verbose-log' is turned on.  This is activated right after the
;; vc-svn package is loaded

(declare-function pel-vc-svn-init "pel-vc")
(pel-eval-after-load vc-svn
  (pel-vc-svn-init))

;; ----------------
;;** vc-dir-mode support
;; Provide <f12> <f1>, <f12><f2> and <f12><f3> in vc-dir-mode
;; TODO simplify this code
(define-pel-global-prefix pel:for-vc-dir (kbd "<f11> SPC SPC v"))
(defun pel--setup-for-vc-dir ()
  "Activate `vc-dir setup', take local variables into account."
  (pel-local-set-f12-M-f12 'pel:for-vc-dir)

  (when (boundp 'vc-dir-mode-map)
    (pel-autoload-file pel-vc for:
                       pel-vc-ignore-marked
                       pel-vc-dir-hide-state)
    (define-key vc-dir-mode-map "!" 'pel-vc-ignore-marked)
    (define-key vc-dir-mode-map "H" 'pel-vc-dir-hide-state)))

(declare-function pel--setup-for-vc-dir "pel_keys")
  (pel--mode-hook-maybe-call
   (function pel--setup-for-vc-dir)
   'vc-dir-mode 'vc-dir-mode-hook)

;; ---------------------------------------------------------------------------
;;* Mode Line Commands - <f11> M-d
;; - Function Keys - <f11> - Prefix ``<f11> M-d`` :
(define-pel-global-prefix pel:mode-line (kbd "<f11> M-d"))

(when pel-modeline-display-time
  (run-at-time "2 sec" nil (function display-time)))

(defun pel-toggle-time-display ()
  "Toggle display of time on the mode line."
  (interactive)
  (declare-function display-time-mode "time")
  (call-interactively (function display-time-mode)))

(define-key pel:mode-line "?"  'pel-modeline-describe)
(define-key pel:mode-line "f"  'which-function-mode)
(define-key pel:mode-line "t" #'pel-toggle-time-display)
(define-key pel:mode-line "c"  'column-number-mode)

(when pel-use-show-point-mode
  (pel-install-github-file "dmgerman/predictive/master"
                           "show-point-mode.el")
    (pel-autoload "show-point-mode" for: show-point-mode)
  (define-key pel:mode-line "p"  'show-point-mode))

;; mlscroll - Mode Line Scroll
(when pel-use-mlscroll
  (pel-install-github-file "jdtsmith/mlscroll/master"
                           "mlscroll.el")
  (pel-autoload "mlscroll" for: mlscroll-mode)
  (define-key pel:mode-line "s"  'mlscroll-mode)
  (when (and (eq pel-use-mlscroll 'use-from-start)
             (fboundp 'mlscroll-mode))
    (mlscroll-mode 1)))

;; ---------------------------------------------------------------------------
;;* Windows Operations - <f11> w
;; - Function Keys - <f11> - Prefix ``<f11> w`` :
;; Use the global local winner-mode, but don't use its key bindings;
;; use some in the '<f11> w' group:

;;
(define-pel-global-prefix pel:window       (kbd "<f11> w"))
;; Used:  #/ 0 = ?
;;         B           L     O
;;         b   d f h k l m n o p r s t v w   x
;; M-                              s     w

(define-key pel:window    "?"   'pel-show-window-info)
(define-key pel:window    "w"   'pel-close-other-window)
(define-key pel:window    "B"  #'switch-to-buffer-other-window)
(define-key pel:window    "0"  #'delete-windows-on)
(define-key pel:window    "O"   'pel-other-window-backward)
(define-key pel:window    "b"  #'display-buffer)
(define-key pel:window    "d" 'pel-toggle-window-dedicated)
(define-key pel:window    "f"  #'follow-mode)
(define-key pel:window    "h"   'pel-2-horizontal-windows)
(define-key pel:window    "v"   'pel-2-vertical-windows)
(define-key pel:window    "="  #'balance-windows)

;; reserved:
;; - d: dedicated windows
;; - k: ace-window
;; - o: ace-window
;; - m: ace-window
;; - x: ace-window
;; - n: winner
;; - p: winner
;; - r: windresize
;; - s: window size operations

(define-pel-global-prefix pel:window-in (kbd "<f11> w i"))
(define-key pel:window-in "f" 'tear-off-window)

(when pel-emacs-27-or-later-p
  ;; Emacs 27.1 introduced the Emacs Tab Line.  It was not available before.
  ;; Emacs 27.1 introduced the Emacs Tab Bar.  It was not available before.
  (define-key pel:window    "L"  'global-tab-line-mode)
  (define-key pel:window-in "t" 'tab-window-detach)

  (define-pel-global-prefix pel:tab (kbd "<M-f11> M-="))
  ;; (define-key pel:tab    "?"   'pel-show-tab-info)  ; future?

  (when pel-emacs-28-or-later-p
    (define-key pel:tab (kbd "M-,") 'other-tab-prefix)
    (define-key pel:tab (kbd "M-|") 'tab-bar-duplicate-tab))

  (define-key pel:tab (kbd "M-=")   'tab-bar-mode)
  (define-key pel:tab (kbd "M-\\")  'tab-new)
  (define-key pel:tab (kbd "M-]")   'tab-next)
  (define-key pel:tab (kbd "M-[")   'tab-previous)
  (define-key pel:tab (kbd "M-r")   'tab-recent)
  (define-key pel:tab (kbd "M-l")   'tab-last)

  ;; Select a tab by number
  (define-key pel2: (kbd "M-t") 'tab-select) ; use a numeric prefix with this
  ;; On macOS graphics Emacs:
  ;;  - Fn is mapped to Super (⌘): use s-1 ... s-9 to select tab
  (when (and pel-system-is-macos-p
             pel-emacs-is-graphic-p)
    (defvar tab-bar-select-tab-modifiers) ; prevent free variable warning
    (setq tab-bar-select-tab-modifiers '(super))
    ;; Create bindings similar to what macOS uses for tabs.
    (global-set-key (kbd "s-{") 'tab-bar-switch-to-prev-tab) ; on macOS, that's also C-<tab>
    (global-set-key (kbd "s-}") 'tab-bar-switch-to-next-tab) ; on macOS, that's also C-S-<tab>
    (global-set-key (kbd "s-t") 'tab-bar-new-tab)
    (when pel-emacs-28-or-later-p
      (global-set-key (kbd "s-T") 'tab-bar-duplicate-tab))
    (global-set-key (kbd "s-w") 'tab-bar-close-tab))

  (define-key pel:tab (kbd "M-b")   'switch-to-buffer-other-tab)
  (define-key pel:tab (kbd "M-f")   'find-file-other-tab)
  (define-key pel:tab (kbd "M-d")   'dired-other-tab)

  (define-key pel:tab (kbd "M-c")   'tab-close)
  (define-key pel:tab (kbd "M-C")   'tab-close-other)
  (define-key pel:tab (kbd "M-u")   'tab-undo)
  (define-key pel:tab (kbd "M-k")   'tab-bar-close-tab-by-name)
  (define-key pel:tab (kbd "M-s")   'tab-switch)
  (define-key pel:tab (kbd "M-a")   'tab-rename)
  (define-key pel:tab (kbd "M-m")   'tab-move)
  (define-key pel:tab (kbd "M-n")   'tab-bar-history-forward)
  (define-key pel:tab (kbd "M-p")   'tab-bar-history-back))

(when pel-use-transpose-frame
  (pel-ensure-package-elpa transpose-frame from: melpa)
  (pel-autoload-file transpose-frame for:
                     transpose-frame
                     flip-frame
                     flop-frame
                     rotate-frame
                     rotate-frame-clockwise
                     rotate-frame-anticlockwise)
  (define-pel-global-prefix pel:transpose-frame (kbd "<f11> w t"))
  (define-key pel:transpose-frame "t" 'transpose-frame)
  (define-key pel:transpose-frame "i" 'flip-frame)
  (define-key pel:transpose-frame "o" 'flop-frame)
  (define-key pel:transpose-frame "r" 'rotate-frame)
  (define-key pel:transpose-frame "c" 'rotate-frame-clockwise)
  (define-key pel:transpose-frame "a" 'rotate-frame-anticlockwise))

(define-pel-global-prefix pel:window-side (kbd "<f11> w \\"))
(define-key pel:window-side "8"            'pel-buf-in-side-win-top)
(define-key pel:window-side (kbd "<kp-8>") 'pel-buf-in-side-win-top)
(define-key pel:window-side "2"            'pel-buf-in-side-win-bottom)
(define-key pel:window-side (kbd "<kp-2>") 'pel-buf-in-side-win-bottom)
(define-key pel:window-side "4"            'pel-buf-in-side-win-left)
(define-key pel:window-side (kbd "<kp-4>") 'pel-buf-in-side-win-left)
(define-key pel:window-side "6"            'pel-buf-in-side-win-right)
(define-key pel:window-side (kbd "<kp-6>") 'pel-buf-in-side-win-right)
(define-key pel:window-side    "\\" #'window-toggle-side-windows)

(define-pel-global-prefix pel:window-root (kbd "<f11> w /"))
(define-key pel:window-root "8"            'pel-split-root-window-top)
(define-key pel:window-root (kbd "<kp-8>") 'pel-split-root-window-top)
(define-key pel:window-root "2"            'pel-split-root-window-bottom)
(define-key pel:window-root (kbd "<kp-2>") 'pel-split-root-window-bottom)
(define-key pel:window-root "4"            'pel-split-root-window-left)
(define-key pel:window-root (kbd "<kp-4>") 'pel-split-root-window-left)
(define-key pel:window-root "6"            'pel-split-root-window-right)
(define-key pel:window-root (kbd "<kp-6>") 'pel-split-root-window-right)

(define-pel-global-prefix pel:window-setup (kbd "<f11> w <f4>"))
(define-key pel:window-setup    "s"   'pel-toggle-split-window-keep-point)
(when pel-emacs-29-or-later-p
  (define-key pel:window-setup    "b"   'pel-toggle-switch-to-buffer-obey-display-actions))

;; --
(when pel-use-golden-ratio
  (pel-ensure-package-elpa golden-ratio from: melpa)
  (pel-autoload-file golden-ratio for:
                     golden-ratio-mode)
  (define-key pel:window  "G"  'golden-ratio-mode)
  (when (eq pel-use-golden-ratio 'use-from-start)
    (golden-ratio-mode 1)))
;; --
(when pel-use-ace-window
  (pel-ensure-package-elpa ace-window from: melpa)
  (pel-autoload-file ace-window for:
                     ace-window
                     ace-swap-window
                     ace-delete-window
                     ace-delete-other-windows
                     ace-window-display-mode)
  ;; move cursor to other window - 'C-x o' is normally mapped to
  ;; this function, but PEL remap it.
  (define-key pel:window  "o"  'pel-other-window)
  (define-key pel:window  "k"  'ace-delete-window)
  ;; old version of ace-window had ace-maximize-window
  ;; but newer version obsoleted that and now use ace-delete-other-windows
  ;; If you do not have it, upgrade ace-window.

  (define-key pel:mode-line "#" 'ace-window-display-mode)
  (define-key pel:window  "#"  'ace-window-display-mode)
  (define-key pel:window  "m"  'ace-delete-other-windows)
  (define-key pel:window  "x"  'ace-swap-window)

  ;; Replace other-window, bound to 'C-x o', to ace-window
  ;; and make the font larger - in graphics mode.
  ;; So `C-x o` shows a window number in top left corner, unless
  ;; there's only 2 windows and if with frames, in terminal mode,
  ;; the argument does not request it.
  (global-set-key [remap other-window] 'ace-window)

  (when pel-emacs-is-graphic-p
    (pel-eval-after-load ace-window
      (custom-set-faces
       '(aw-leading-char-face
         ((t (:inherit ace-jump-face-forward :height 3.0))))))))

;; --
(when pel-use-winum
  (pel-ensure-package-elpa winum from: melpa)
  (pel-autoload-file winum for:
                     winum-mode
                     winum-select-window-by-number
                     winum-select-window-0-or-10
                     winum-select-window-1
                     winum-select-window-2
                     winum-select-window-3
                     winum-select-window-4
                     winum-select-window-5
                     winum-select-window-6
                     winum-select-window-7
                     winum-select-window-8
                     winum-select-window-9)
  (define-key pel2:  (kbd "M-w")   'winum-mode)
  (define-key pel2:  (kbd "M-`")   'winum-select-window-by-number)
  (define-key pel2:  (kbd "M-0")   'winum-select-window-0-or-10)
  (define-key pel2:  (kbd "M-1")   'winum-select-window-1)
  (define-key pel2:  (kbd "M-2")   'winum-select-window-2)
  (define-key pel2:  (kbd "M-3")   'winum-select-window-3)
  (define-key pel2:  (kbd "M-4")   'winum-select-window-4)
  (define-key pel2:  (kbd "M-5")   'winum-select-window-5)
  (define-key pel2:  (kbd "M-6")   'winum-select-window-6)
  (define-key pel2:  (kbd "M-7")   'winum-select-window-7)
  (define-key pel2:  (kbd "M-8")   'winum-select-window-8)
  (define-key pel2:  (kbd "M-9")   'winum-select-window-9)

  (when (eq pel-use-winum 'use-from-start)
    (winum-mode 1)))
;; --
(when pel-use-window-purpose
  (pel-ensure-package-elpa window-purpose from: melpa)
  (pel-autoload-file window-purpose for:
                     purpose-mode
                     switch-buffer-without-purpose)
  (pel-autoload-file window-purpose-core for:
                     purpose-toggle-window-purpose-dedicated
                     purpose-toggle-window-buffer-dedicated)
  (pel-autoload-file window-purpose-layout for:
                     purpose-delete-non-dedicated-windows
                     purpose-load-window-layout
                     purpose-save-window-layout
                     purpose-load-window-layout-file
                     purpose-save-window-layout-file
                     purpose-reset-window-layout)
  (pel-autoload-file window-purpose-switch for:
                     purpose-switch-buffer-with-purpose)

  (define-pel-global-prefix pel:window-purpose (kbd "<f11> w P"))
  (define-key pel:window-purpose "?"   'pel-show-window-purpose-info)
  (define-key pel:window-purpose "P"   'purpose-mode)
  (define-key pel:window-purpose "C"   'pel-compile-window-purpose-user-options)
  (define-key pel:window-purpose "W"   'purpose-toggle-window-purpose-dedicated)
  (define-key pel:window-purpose "B"   'purpose-toggle-window-buffer-dedicated)
  (define-key pel:window-purpose "1"   'purpose-delete-non-dedicated-windows)

  (define-pel-global-prefix pel:window-purpose-switch (kbd "<f11> w P S"))
  (define-key pel:window-purpose-switch "B" 'purpose-switch-buffer-with-purpose)
  (define-key pel:window-purpose-switch "b" 'switch-buffer-without-purpose)

  (define-pel-global-prefix pel:window-purpose-layout (kbd "<f11> w P L"))
  (define-key pel:window-purpose-layout "L"   'purpose-load-window-layout)
  (define-key pel:window-purpose-layout "S"   'purpose-save-window-layout)
  (define-key pel:window-purpose-layout "l"   'purpose-load-window-layout-file)
  (define-key pel:window-purpose-layout "s"   'purpose-save-window-layout-file)
  (define-key pel:window-purpose-layout "r"   'purpose-reset-window-layout))

;; --
;; TODO: change to use a hook before the function split-window is called and
;;       remove the hook once it is executed if that's possible.
;; The winner package should ideally be loaded just before the first
;; call to any of the window split function is called, which is: when the
;; `split-window' from window.el is called.  To do that, we'd need to use a
;; hook.  For now, we just defer the loading with a timer so it does not get
;; loaded right when Emacs is starting.
;; I tried using advice to solve the problem but it failed.
;; I need a better understanding of the advice mechanism.

(when pel-use-winner
  ;; winner is built-in Emacs.
  (pel-require-after-init winner 1)
  (pel-autoload-file winner for:
                     winner-mode
                     winner-undo
                     winner-redo)
  (define-key pel:window    "n"  'winner-redo) ; next window arrangement
  (define-key pel:window    "p"  'winner-undo) ; previous window arrangement
  (defvar winner-dont-bind-my-keys)            ; prevent byte-compiler warning
  (pel-eval-after-load winner
    ;; winner-mode default bindings use the Shift cursor keys,
    ;; this conflict with org-mode, so use the '<f11> w' bindings
    ;; instead.
    (setq winner-dont-bind-my-keys t)
    ;; turn on the global minor mode
    (winner-mode t)))

(when pel-use-windresize
  ;; Use my fork instead of GNU official package: my fork fixes warnings.
  (pel-install-github-file "pierre-rouleau/windresize/master"
                           "windresize.el")
  (pel-autoload-file windresize for: windresize)
  (define-key pel:window "r" 'windresize))

(when pel-use-layout-restore
  (pel-install-file
   "https://www.emacswiki.org/emacs/download/layout-restore.el"
   "layout-restore.el")
  (pel-autoload-file layout-restore for:
                     layout-save-current)
  (define-pel-global-prefix pel:window-layout (kbd "<f11> w l"))
  (define-key pel:window-layout  "s"  'layout-save-current)
  (pel-eval-after-load layout-restore
    (define-key pel:window-layout  "r"  'layout-restore)
    (define-key pel:window-layout  "d"  'layout-delete-current)))

;; - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
;;** Window Size Operations - <f11> w s
;; - Function Keys - <f11> - Prefix ``<f11> w s`` :
;;

(defun pel--global-resize-window-on (prefix)
  "Bind window resize commands on PREFIX followed by cursor."
  (global-set-key (kbd (format "%s <kp-5>"    prefix)) #'balance-windows)
  (global-set-key (kbd (format "%s <M-up>"    prefix)) #'enlarge-window)
  (global-set-key (kbd (format "%s <M-down>"  prefix)) #'shrink-window)
  (global-set-key (kbd (format "%s <M-right>" prefix)) #'enlarge-window-horizontally)
  (global-set-key (kbd (format "%s <M-left>"  prefix)) #'shrink-window-horizontally))

(when pel-windmove-on-esc-cursor
  (pel--global-resize-window-on "ESC"))
(when pel-windmove-on-f1-cursor
  (pel--global-resize-window-on "<f1>"))

(define-pel-global-prefix pel:window-size (kbd "<f11> w s"))
(define-key pel:window-size "-" #'shrink-window-if-larger-than-buffer)
(define-key pel:window-size "=" #'balance-windows)
(define-key pel:window-size "V" #'enlarge-window)
(define-key pel:window-size "v" #'shrink-window)
(define-key pel:window-size "H" #'enlarge-window-horizontally)
(define-key pel:window-size "h" #'shrink-window-horizontally)
(define-key pel:window-size "s" 'pel-toggle-window-size-fixed)
(define-key pel:window-size "." #'fit-window-to-buffer)

;; -----------------------------------------------------------------------------
;;* Session Operations - <f11> S
;; - Function Keys - <f11> - Prefix ``<f11> S`` :
;;
;; Several package provide session management.  They are:
;; - desktop             - built-in
;;   - desktop-registry  - external
;;   - desktop+          - external
;; - easysession.el      - external
;;
;; desktop can be used alone or used with either desktop-registry or desktop+.
;; The most capable one is easysession.el., an external package.
;;
;; The following code control the auto-loading of the 3 modules and creation of
;; key bindings for these 3 packages: the key bindings are set according to what
;; package is used and loaded.  The key bindings are placed under a key prefix
;; selected to make it easy to load and save a session with the most capable
;; installed external package if any.
;;
;; The recommendation is to use easysession.el but if the desktop packages are
;; used, their commands are also bound to keys.
;;

(when (or pel-use-desktop pel-use-easysession)
  (define-pel-global-prefix pel:session (kbd "<f11> S"))

  (define-key pel:session "?" 'pel-session-show)
  (define-key pel:session "S" 'pel-session-save)
  (define-key pel:session "L" 'pel-session-load)

  (when pel-use-desktop
    (pel-autoload-file desktop for:
                       desktop-save
                       desktop-read
                       desktop-save-mode
                       desktop-change-dir
                       desktop-revert
                       desktop-clear)

    (when (eq pel-use-desktop 'with-desktop+)
      (define-pel-global-prefix pel:desktop (kbd "<f11> S D"))

      (define-key pel:desktop (kbd "M-s") 'desktop-save-mode)
      (define-key pel:desktop "S"         'desktop-save)
      (define-key pel:desktop "L"         'desktop-read)
      (define-key pel:desktop "C"         'desktop-clear)
      (define-key pel:desktop "D"         'desktop-change-dir)
      (define-key pel:desktop "R"         'desktop-revert))
    ;;
    ;; When Emacs runs in Terminal (TTY) mode, desktop does not restore the
    ;; window layout, because desktop-restoring-frameset-p returns nil in
    ;; terminal mode.  One way to add the functionality would be to advice that
    ;; function or to explicitly restore the frameset data via a hook.
    ;; That's what we do.
    (defvar desktop-saved-frameset)     ; prevent byte-compiler warning
    (defvar desktop-restore-reuses-frames)
    (defvar desktop-restore-in-current-display)

    (when (pel-emacs-is-a-tty-p)
      (defun pel--activate-frameset-restore ()
        "Activate frameset-restore."
        (frameset-restore
         desktop-saved-frameset
         :reuse-frames (eq desktop-restore-reuses-frames t)
         :cleanup-frames (not (eq desktop-restore-reuses-frames 'keep))
         :force-display desktop-restore-in-current-display
         :force-onscreen nil))
      (declare-function pel--activate-frameset-restore "pel_keys")
      (add-hook 'desktop-after-read-hook #'pel--activate-frameset-restore))

    (unless (eq pel-use-desktop 'with-desktop+)
      ;; desktop+ autoloaded logic advices of the desktop functions.
      ;; Since that autoloading might already be done if desktop+ is installed
      ;; these advices are already done even if the user does not want to use
      ;; desktop+ and they will prevent proper operation of desktop alone.
      ;; Remove these advices to allow proper access of the desktop.el
      ;; functions.
      ;; Compatible with feature+ version 0.1.1, package-version: 20170107.2132
      (when (fboundp 'desktop+--advice--desktop-save)
        (advice-remove 'desktop-save
                       #'desktop+--advice--desktop-save))
      (when (fboundp 'desktop+--advice--desktop-restore-frameset)
        (advice-remove 'desktop-restore-frameset
                       #'desktop+--advice--desktop-restore-frameset)))
    (cond
     ;; -- Using with-desktop-auto-save-mode
     ((eq pel-use-desktop 'with-desktop-automatic)
      (desktop-save-mode 1))
     ;; -- Using desktop-registry
     ((memq pel-use-desktop '(with-desktop-registry
                              with-desktop-registry-automatic))
      (when (eq pel-use-desktop 'with-desktop-registry-automatic)
        (desktop-save-mode 1))
      (define-pel-global-prefix pel:session-registry (kbd "<f11> S R"))
      (pel-ensure-package-elpa desktop-registry from: melpa)
      (pel-autoload-file desktop-registry for:
                         desktop-registry-change-desktop
                         desktop-registry-remove-desktop
                         desktop-registry-rename-desktop
                         desktop-registry-add-directory
                         desktop-registry-add-current-desktop
                         desktop-registry-list-desktops)
      (define-key pel:session-registry "l" 'desktop-registry-list-desktops)
      (define-key pel:session-registry "o" 'desktop-registry-change-desktop)
      (define-key pel:session-registry "d" 'desktop-registry-remove-desktop)
      (define-key pel:session-registry "R" 'desktop-registry-rename-desktop)
      (define-key pel:session-registry "a" 'desktop-registry-add-directory)
      (define-key pel:session-registry "A" 'desktop-registry-add-current-desktop))
     ;; -- Using desktop+
     ((eq pel-use-desktop 'with-desktop+)
      (define-pel-global-prefix pel:desktop+ (kbd "<f11> S +"))
      (pel-ensure-package-elpa desktop+ from: melpa)
      (pel-autoload-file desktop+ for:
                         desktop+-create
                         desktop+-load
                         desktop+-create-auto
                         desktop+-load-auto)
      (define-key pel:desktop+ "s" 'desktop+-create)
      (define-key pel:desktop+ "l" 'desktop+-load)
      (define-key pel:desktop+ "S" 'desktop+-create-auto)
      (define-key pel:desktop+ "L" 'desktop+-load-auto))))

  (when pel-use-easysession
    (pel-ensure-package-elpa easysession from: melpa)
    (define-pel-global-prefix pel:easysession (kbd "<f11> S E"))
    (define-pel-global-prefix pel:easysession-cfg (kbd "<f11> S E <f4>"))
    ;; (define-key pel:session "L" 'pel-easysession-load)
                                        ; Load session
    ;; (define-key pel:session "S" 'pel-easysession-save)
                                        ; Save session
    (define-key pel:easysession "R" 'easysession-rename)
    (define-key pel:easysession "U" 'easysession-unload)
    (define-key pel:easysession "D" 'easysession-delete)
    (define-key pel:easysession (kbd "M-s") 'pel-easysession-toggle-save-on-switch)
    (define-key pel:easysession (kbd "M-S") 'pel-easysession-toggle-save-on-exit)
    (define-key pel:easysession-cfg (kbd "M-e") 'easysession-edit)
    (define-key pel:easysession-cfg (kbd "M-r") 'easysession-reset)
    (when (daemonp)
      (define-key pel:easysession-cfg (kbd "M-c") 'easysession-save-session-and-close-frames))

    (when (and pel-easysession-autoload
               (not (daemonp)))
      ;; Only standalone Emacs processes honor the startup session request.
      ;; --> prevents an inherited PEL_SESSION from making ec load a session when it starts a daemon.
      ;; Auto-load session named by PEL_SESSION environment var.
      ;; Add the function at the very very end of the list (that's what 102 is for)
      (add-hook 'emacs-startup-hook 'pel-easysession-load-by-env  102))

    (when (listp pel-use-easysession)
      ;; When the setup requires activation of easysession extensions, configure
      ;; them when the library loads.
      (pel-eval-after-load easysession
        (declare-function pel-easysession-config "pel-session")
        (declare-function easysession-setup      "easysession")
        ;; The first element of the set is the delay time, pass remainder of
        ;; the list.
        (pel-easysession-config pel-use-easysession)
        (when (boundp 'easysession-setup-load-predicate)
          (setq easysession-setup-load-predicate #'ignore))
        (easysession-setup)))))

;; -----------------------------------------------------------------------------
;;* Process & Shells Execution - <f11> z
;; - Function Keys - <f11> - Prefix ``<f11> z`` :
;;   - These commands manage and launch REPL and shells.
;;
(define-pel-global-prefix pel:execute (kbd "<f11> z"))
(define-pel-global-prefix pel:repl    (kbd "<f11> z r"))
;; Used keys:
;; ? a e f i j l p r s t v x
;; L
;; M-g M-l

(declare-function eshell "eshell")

(define-key pel:execute    "?" #'list-processes)
(define-key pel:execute    "!" 'pel-shell-as-sudo)
;; Terminals
(define-key pel:execute    "a" #'ansi-term)
(define-key pel:execute    "e" #'eshell)
(define-key pel:execute    "s" 'pel-shell)
(define-key pel:execute    "t" #'term)
(define-key pel:execute    "l" #'ielm)
(when pel-term-use-shell-prompt-line-regexp

  (defun pel--activate-term-prompt ()
      "Activate terminal prompt."
    ;; [:todo 2025-09-17, by Pierre Rouleau: See term.el and possibly add more
    ;;                       logic in the hooked function.]
    (when (boundp 'term-prompt-regexp)
      (setq term-prompt-regexp pel-shell-prompt-line-regexp)))
  (declare-function pel--activate-term-prompt "pel_keys")
  (add-hook 'term-mode-hook #'pel--activate-term-prompt))

;; support for the extremely fast/nice libvterm-based vterm shell.
(when pel-use-vterm
  (pel-ensure-package-elpa vterm from: melpa)
  (pel-autoload-file vterm for: vterm)
  (define-key pel:execute "v" 'vterm))

;; Programming Language REPL.  Key used is the same as their f11 SPC key.
(when pel-use-common-lisp  (define-key pel:repl  "L" 'pel-cl-repl))
(when (and pel-use-perl
           pel-use-perl-repl)
                           (define-key pel:repl  "P" 'perl-repl))
(when pel-use-erlang       (define-key pel:repl  "e" 'erlang-shell))
(when pel-use-forth        (define-key pel:repl  "f" 'run-forth))
(when pel-use-haskell      (define-key pel:repl  "h" 'run-haskell))
(when (and pel-use-js
           pel-use-js-comint)
                           (define-key pel:repl  "i" 'js-comint-repl))
(when pel-use-julia        (define-key pel:repl  "j" 'julia-snail))
(when pel-use-python       (define-key pel:repl  "p" 'run-python))
(when (and pel-use-ocaml
           pel-use-tuareg)
                           (define-key pel:repl  "o" 'run-ocaml))
(when (and pel-use-lua
           pel-use-tree-sitter)
                          (define-key pel:repl  "u" 'pel-lua-repl))

(when (and pel-use-elixir
           pel-use-alchemist)
                           (define-key pel:repl  "x"  'alchemist-iex-run))

(when pel-use-arc          (define-key pel:repl (kbd "C-a") 'run-arc))
(when pel-use-lfe          (define-key pel:repl (kbd "C-l") 'run-lfe))
;; - Scheme dialects
(when pel-use-chez         (define-key pel:repl (kbd "C-z") 'pel-chez-repl))
(when pel-use-chibi        (define-key pel:repl (kbd "C-i") 'pel-chibi-repl))
(when pel-use-chicken      (define-key pel:repl (kbd "C-k") 'pel-chicken-repl))
(when pel-use-gambit       (define-key pel:repl (kbd "C-b") 'pel-gambit-repl))
(when pel-use-gerbil       (define-key pel:repl (kbd "C-e") 'pel-gerbil-repl))
(when pel-use-guile        (define-key pel:repl (kbd "C-g") 'pel-guile-repl))
(when pel-use-mit-scheme   (define-key pel:repl (kbd "C-m") 'pel-mit-scheme-repl))
(when pel-use-racket       (define-key pel:repl (kbd "C-r") 'pel-racket-repl))
(when pel-use-scsh         (define-key pel:repl (kbd "C-h") 'pel-scsh-repl))

;; ---------------------------------------------------------------------------
;;** emacs-eat
;; - Function Keys - <f11> - Prefix ``<f11> SPC z f`` : (f:= food ;-) ;
(when pel-use-emacs-eat
  (unless pel-emacs-29-or-later-p
    ;; eat requires compat for Emacs < 29
    (pel-ensure-package-elpa compat from: gnu))
  (pel-ensure-package-elpa eat from: nongnu)
  (pel-autoload-file eat for: eat)
  (define-pel-global-prefix pel:for-eat   (kbd "<f11> SPC z f"))
  (define-key pel:execute "f" 'eat)

  (pel-eval-after-load eat
    (defun pel--setup-for-eat ()
      "Activate PEL setup for eat-mode."
      (pel-local-set-f12-M-f12 'pel:for-eat)
      (define-key pel:for-eat (kbd "<up>")   'pel-shell-previous-prompt)
      (define-key pel:for-eat (kbd "<down>") 'pel-shell-next-prompt)
      (pel-turn-on-local-minor-modes-in 'pel-emacs-eat-activates-minor-modes)
      )
    (declare-function pel--setup-for-eat "pel_keys")

    (pel-check-minor-modes-in pel-emacs-eat-activates-minor-modes)
    (pel--mode-hook-maybe-call
     (function pel--setup-for-eat)
     'eat-mode 'eat-mode-hook)))

;; -----------------------------------------------------------------------------
;;* Xref Utilities - <f11> X
;; - Function Keys - <f11> - Prefix ``<f11> X`` :
;;
(define-pel-global-prefix pel:xref          (kbd "<f11> X"))
(define-pel-global-prefix pel:xref-backend  (kbd "<f11> X B"))

(define-key pel:xref "?" 'pel-xref-show-status)
(define-key pel:help "X" 'pel-xref-show-status) ; pel:help key

(define-key pel:xref "X"  'pel-etags-toggle-case-sensitivity)
(define-key pel:xref "a" #'xref-find-apropos)
(define-key pel:xref "c"  'pel-xref-find-custom-definition-at-line)
(define-key pel:xref "t"  'visit-tags-table)
(define-key pel:xref "s"  'tags-search)
(define-key pel:xref "n"  'tags-loop-continue)
(define-key pel:xref "l"  'list-tags)
(define-key pel:xref "f"  'next-file)
(define-key pel:xref "r"  'tags-query-replace)
(define-key pel:xref (kbd "M-r")  'xref-query-replace-in-results)
(define-key pel:xref "1"  'first-error)
(define-key pel:xref "F"  'pel-xref-select-front-end)

(define-key pel:xref-backend "T"  'xref-etags-mode)

;; See Customization section for the key binding of the function
;; `pel-xref-find-custom-definition-at-line' .

;; Installation of work around for Emacs bug 44494
;; https://debbugs.gnu.org/cgi/bugreport.cgi?bug=44494
(defun pel--load-pel-etags ()
  "Load pel-etags once."
  (unless (featurep 'pel-etags)
    (load "pel-etags" :noerror)))

(unless pel-emacs-30-or-later-p
  ;; The bug fix was incorporated in Emacs 30 stream
  (add-hook 'xref-etags-mode-hook #'pel--load-pel-etags))

;;** ggtags
(when pel-use-ggtags
  (pel-ensure-package-elpa ggtags from: melpa)
  (pel-autoload-file ggtags for: ggtags-mode)

  ;; Provide a key to quickly enable or disable ggtags-mode.
  (define-key pel:xref-backend "G" 'ggtags-mode)

  ;; ggtags has its own key map to which we need to add a key binding.
  (defun pel--ggtags-setup ()
    "Activate PEL extra key bindings for ggtags."
    (when (boundp 'ggtags-mode-map)
      (let ((map ggtags-mode-map))
        (define-key map (kbd "C-c M-.") 'ggtags-find-tag-regexp))))

  ;; Activate PEL ggtags setup when ggatgs-mode starts on a buffer.
  (declare-function pel--ggtags-setup "pel_keys") ; prevent compiler warning
  (add-hook 'ggtags-mode-hook #'pel--ggtags-setup)

  ;; Activate ggtags mode automatically on modes requested by user
  ;; customization
  (defun pel--activate-ggtags-mode ()
    "Activate ggtags mode."
    (ggtags-mode 1))
  (declare-function pel--activate-ggtags-mode "pel_keys")
  (pel-add-hook-for 'pel-modes-activating-ggtags
                    #'pel--activate-ggtags-mode))

;;** cscope
(when (or  pel-use-xcscope
           pel-use-helm-cscope)
  (define-pel-global-prefix pel:cscope (kbd "<f11> X C"))

  (when pel-use-xcscope
    (pel-ensure-package-elpa xcscope from: melpa)
    (pel-autoload-file xcscope for: cscope-minor-mode)
    (define-key pel:cscope "C" 'cscope-minor-mode)
    ;; schedule activation of cscope minor mode for selected ones
    (pel-add-hook-for 'pel-modes-activating-cscope #'cscope-minor-mode))
  (when pel-use-helm-cscope
    (pel-ensure-package-elpa helm-cscope from: melpa)
    (pel-autoload-file helm-cscope for: helm-cscope-mode)
    (define-key pel:cscope "H" 'pel-toggle-helm-cscope)
    (declare-function pel-activate-helm-cscope "pel-xref" ())
    (add-hook 'helm-cscope-mode-hook #'pel-activate-helm-cscope)
    (pel-add-hook-for 'pel-modes-activating-helm-cscope
                      #'pel-activate-helm-cscope)))


;;** dumb-jump
(when pel-use-dumb-jump
  ;; install dumb-jump only needed file in utils for speed.
  (pel-install-github-file "jacktasia/dumb-jump/master"
                           "dumb-jump.el")
  (pel-autoload-file dumb-jump for:
                     dumb-jump-mode
                     dumb-jump-go
                     dumb-jump-go-other-window
                     dumb-jump-go-prefer-external
                     dumb-jump-go-prefer-external-other-window
                     dumb-jump-go-prompt
                     dumb-jump-quick-look
                     dumb-jump-back
                     dumb-jump-xref-activate)
  (pel-autoload-file pel-xref for: pel-xref-toggle-dumb-jump-mode)

  (define-pel-global-prefix pel:dumb-jump (kbd "<f11> X D"))

  ;; `pel-xref-toggle-dumb-jump-mode' sets up the xref-backend-functions
  ;; to use dumb-jump as the backend for xref, and use its key bindings.
  (define-key pel:xref-backend "D" 'pel-xref-toggle-dumb-jump-mode)
  ;; schedule activation for requested major modes.
  (declare-function pel-xref-dumb-jump-activate-locally "pel-xref" ())
  (pel-add-hook-for 'pel-modes-activating-dumb-jump
                    #'pel-xref-dumb-jump-activate-locally)
  ;; The old dumb-jump functions are useful and bound in PEL; prevent getting
  ;; warned about them being obsolete!
  (pel-eval-after-load dumb-jump
    (when (boundp 'dumb-jump-disable-obsolete-warnings)
      (setq dumb-jump-disable-obsolete-warnings t))
    (define-key pel:dumb-jump "D" 'dumb-jump-mode)
    (define-key pel:dumb-jump "G" 'dumb-jump-go)
    (define-key pel:dumb-jump "O" 'dumb-jump-go-other-window)
    (define-key pel:dumb-jump "E" 'dumb-jump-go-prefer-external)
    (define-key pel:dumb-jump "X" 'dumb-jump-go-prefer-external-other-window)
    (define-key pel:dumb-jump "P" 'dumb-jump-go-prompt)
    (define-key pel:dumb-jump "B" 'dumb-jump-back)
    (define-key pel:dumb-jump "Q" 'dumb-jump-quick-look)))

;;** gxref
(when pel-use-gxref
  (pel-ensure-package-elpa gxref from: melpa)
  (pel-autoload-file gxref for: xref-show-xrefs-function)
  (define-key pel:xref-backend "g" 'pel-xref-toggle-gxref)
  (declare-function pel-xref-gxref-activate "pel-xref" ())
  (pel-add-hook-for 'pel-modes-activating-gxref #'pel-xref-gxref-activate))

;;** jtags
(when pel-use-jtags
  (pel-ensure-package-elpa jtags from: melpa))

;;** rtags
(when pel-use-rtags-xref
  (declare-function pel-xref-rtags-activate  "pel-xref")
  (pel-ensure-package-elpa rtags-xref from: melpa)
  (pel-autoload-file rtags-xref for: rtags-xref-enable)
  (define-key pel:xref-backend "R" 'pel-xref-toggle-rtags)
  (when (eq pel-use-rtags-xref 'use-from-start)
    (pel-xref-rtags-activate)))

;;** ivy-xref
(when pel-use-ivy-xref
  (pel-ensure-package-elpa ivy-xref from: melpa)
  (pel-autoload-file ivy-xref for: ivy-xref-show-xrefs))

;;** helm-xref
(when pel-use-helm-xref
  (pel-ensure-package-elpa helm-xref from: melpa)
  (if pel-emacs-27-or-later-p
      (pel-autoload-file helm-xref for:
                         helm-xref-show-xrefs-27
                         helm-xref-show-defs-27)
    (pel-autoload-file helm-xref for: helm-xref-show-xrefs)))

;; Activate xref front end 1 second after startup.
(declare-function pel-xref-set-front-end  "pel-xref")
(run-with-idle-timer
 1 nil
 (function pel-xref-set-front-end) 'select-from-customization)


;;** eopengrok
(when pel-use-eopengrok
  (pel-ensure-package-elpa eopengrok from: melpa)
  (pel-autoload-file eopengrok for:
                        eopengrok-mode
                        eopengrok-create-index
                        eopengrok-create-index-with-enable-projects
                        eopengrok-find-definition
                        eopengrok-find-file
                        eopengrok-find-reference
                        eopengrok-find-text
                        eopengrok-find-history
                        eopengrok-find-custom
                        eopengrok-resume)
  (define-pel-global-prefix pel:opengrok (kbd "<f11> X O"))
  (define-key pel:opengrok "i" 'eopengrok-create-index)
  (define-key pel:opengrok "I" 'eopengrok-create-index-with-enable-projects)
  (define-key pel:opengrok "d" 'eopengrok-find-definition)
  (define-key pel:opengrok "f" 'eopengrok-find-file)
  (define-key pel:opengrok "s" 'eopengrok-find-reference)
  (define-key pel:opengrok "t" 'eopengrok-find-text)
  (define-key pel:opengrok "h" 'eopengrok-find-history)
  (define-key pel:opengrok "c" 'eopengrok-find-custom)
  (define-key pel:opengrok "b" 'eopengrok-resume))

;; -----------------------------------------------------------------------------
;;* Underlining Commands - <f11> _
;; - Function Keys - <f11> - Prefix ``<f11> _`` :

(pel-autoload-file pel-comment-adorn for:
                   pel-commented-adorn-1
                   pel-commented-adorn-2
                   pel-commented-adorn-3
                   pel-commented-adorn-4
                   pel-commented-adorn-5
                   pel-commented-adorn-6
                   pel-commented-adorn-7
                   pel-commented-adorn-8
                   pel-commented-adorn-9
                   pel-commented-adorn-10)
(define-pel-global-prefix pel:underline (kbd "<f11> _"))
(define-key pel:underline "1" 'pel-commented-adorn-1)
(define-key pel:underline "2" 'pel-commented-adorn-2)
(define-key pel:underline "3" 'pel-commented-adorn-3)
(define-key pel:underline "4" 'pel-commented-adorn-4)
(define-key pel:underline "5" 'pel-commented-adorn-5)
(define-key pel:underline "6" 'pel-commented-adorn-6)
(define-key pel:underline "7" 'pel-commented-adorn-7)
(define-key pel:underline "8" 'pel-commented-adorn-8)
(define-key pel:underline "9" 'pel-commented-adorn-9)
(define-key pel:underline "0" 'pel-commented-adorn-10)

;; -----------------------------------------------------------------------------
;;* Key-Chord Mode - <f11> <f5> k
;;  ==============

(define-pel-global-prefix pel:mode-key-chord (kbd "<f11> M-k"))

(when pel-use-key-chord
  (defun pel--start-key-chord-mode ()
    "Activate key-chord mode if it can be loaded."
    (when (require 'key-chord nil 'noerror)
      (key-chord-mode 1)))
  (declare-function pel--start-key-chord-mode "pel_keys")

  (define-key pel:mode-key-chord  "?" 'pel-key-chord-describe)
  (define-key pel:help (kbd "M-k")    'pel-key-chord-describe)

  ;; The key-seq is only activated once key-chord is activated.
  ;; Both must be active for key-seq to be used.  When both are
  ;; set PEL gives priority to key-seq.
  (when pel-use-key-seq
    (pel-ensure-package-elpa key-seq from: melpa))

  (pel-ensure-package-elpa key-chord from: melpa)
  (pel-autoload-file key-chord for: key-chord-mode)
  (define-key pel:mode-key-chord "k" 'key-chord-mode)
  (pel-eval-after-load key-chord
    (when (and (require 'pel-key-chord nil 'noerror)
               (fboundp 'pel-activate-all-key-chords))
      (when pel-use-key-seq
        (require 'key-seq nil 'noerror))
      (pel-activate-all-key-chords)))

  (when (eq pel-use-key-chord 'use-from-start)
    (run-with-idle-timer 1 nil (function pel--start-key-chord-mode))))

;; ---------------------------------------------------------------------------
;;* Set Automatic Modes for specified file associations
;;  ---------------------------------------------------
;;
;; Activate the list identified by the `pel-auto-mode-alist' user option
(dolist (pattern-mode (reverse pel-auto-mode-alist))
  (let ((pattern (car pattern-mode))
        (mode    (cadr pattern-mode)))
    (if (fboundp mode)
        (add-to-list 'auto-mode-alist (cons pattern mode))
      (display-warning
       'pel-mode-association
       (format "Cannot associate file pattern %S to mode %S: %s is not bound!
      Please modify pel-auto-mode-alist.
      To edit the user option, type:   <f11> <f2> o pel-auto-mode-alist RET"
               pattern mode mode)
       :error))))

;; ---------------------------------------------------------------------------
;;* Activate global minor modes
;;  ---------------------------
;;
;; Once initialization is completed, activate the requested global minor
;; modes.

(defun pel--cfg-global-minor-modes ()
  "Activate global minor modes."
  (pel-check-minor-modes-in           pel-activates-global-minor-modes)
  (pel-turn-on-global-minor-modes-in 'pel-activates-global-minor-modes))

(pel-defer-run pel--cfg-global-minor-modes)

;; ---------------------------------------------------------------------------
;;* PEL Hydras Control
;;  ------------------

(when pel-use-hydra
  ;; PEL's code for Hydra control is located in the file pel__hydra.el.
  ;; The PEL Hydra code defines several Hydras, using the defhydra macro.
  ;; The defhydra macro is only available once the hydra package is installed.
  ;; Therefore, PEL's hydra code can't be byte-compiled until the hydra
  ;; package is installed.
  ;;
  ;; However, we want to be able to byte-compile all of PEL's code even when
  ;; some external packages are not installed.  After all the whole point of
  ;; PEL is to control installation of external package via customization and
  ;; ensure that we byte-compile everything to increase speed and catch as
  ;; many coding errors as possible.
  ;;
  ;; To resolve this problem, all PEL's hydra definition code that must be
  ;; executed during Emacs initialization is stored inside a separate file:
  ;; pel__hydra.el.  PEL's make file does not byte compile pel__hydra.el.  The
  ;; pel__hydra.el is byte compiled by the code here, when the user-option
  ;; `pel-use-hydra' is turned on, and after it installs and loads the hydra
  ;; package.
  ;;
  ;; This way, if the user does not want to use PEL's hydra facilities and
  ;; leaves `pel-use-hydra' turned off, the hydra package is not installed at
  ;; compilation nor at run time.  Later, if the user wants to use PEL's hydra
  ;; and turns `pel-use-hydra' on, then one of the following action will
  ;; install the hydra package, byte-compile PEL's hydra code and provide its
  ;; full functionality.  This will occur on one of the following actions:
  ;;
  ;; - PEL is built with make,
  ;; - Emacs is re-started,
  ;; - Within Emacs, the user issues a `pel-init' command.

  ;; The hydra external library is however not loaded immediately.
  ;; The pel__hydra file is also not loaded immediately.
  ;; Why?  To reduce Emacs initialization time.
  ;; How is it loaded then?  From PEL's perspective it is controlled by the
  ;; use of the ``<f7>`` key.  The ``<f7>`` key is the key prefix for all PEL
  ;; hydras.  But right after Emacs starts, PEL configures that key to execute
  ;; the special interactive function `pel--load-hydra' which loads
  ;; `pel__hydra' and unbinds itself.  The `pel__hydra' file loads the `hydra'
  ;; library and defines the PEL hydras which use the ``<f7>`` key as their
  ;; prefixes.
  ;;
  ;; This way the `hydra' library is loaded lazily: the first time the user
  ;; press a PEL hydra key or when another package requires the `hydra'
  ;; external library, whatever comes first.

  ;; --
  (defun pel--load-hydra (&optional dont-simulate)
    "Define the PEL Hydra key sequences.

This is available once: this function destroys itself!
The presence of this function indicates that the PEL Hydras
have not yet been loaded.

This call simulates a F7 prefix key unless DONT-SIMULATE is non-nil."
    (interactive)
    ;; remove the temporary global binding to f7
    (global-unset-key (kbd "<f7>"))
    (load-library "pel__hydra")
    (unless dont-simulate
      ;; simulate f7 again so the user sees what he expects
      (setq unread-command-events (listify-key-sequence (kbd "<f7>"))))
    ;; then get rid of this function.
    (fmakunbound 'pel--load-hydra))
  (declare-function pel--load-hydra "pel_keys")

  ;; Bind the Hydra activation key
  (global-set-key (kbd "<f7>") 'pel--load-hydra)

  ;; --
  ;; Install the hydra external package if it is not already installed.
  ;; Then provide some auto-loading.
  (pel-ensure-package-elpa hydra from: melpa)
  (pel-autoload-file hydra for: defhydra)

  ;; Byte-compile pel__hydra.el if needed
  ;; TODO: in fast startup mode the elpa packages are not activated until
  ;;       after processing of command line arguments, and is not done in batch mode.
  ;;       This unfortunately means that hydra is not available for batch-mode byte-compilation
  ;;       when PEL/Emacs is operating in fast startup mode.
  (unless (bound-and-true-p pel-running-in-fast-startup-p)
    (let* ((current-directory (file-name-directory load-file-name))
           (el-filename (expand-file-name "pel__hydra.el" current-directory)))
      (pel-byte-compile-if-needed el-filename))))

;; ---------------------------------------------------------------------------
;;* Optional Loading of User Extra Startup Code
;;  ===========================================
(when pel-user-extra-code-feature
  (if (symbolp pel-user-extra-code-feature)
      ;; load user's extra code; prevent errors from affecting startup.
      (condition-case err
          (require pel-user-extra-code-feature nil 'noerror)
        (error
         (display-warning
          'pel-user-extra-init
          (format "Error loading `%s': %s\nCheck the file providing this feature."
                  pel-user-extra-code-feature
                  (error-message-string err))
          :warning)))
    ;; pel-user-extra-code-feature is not a symbol; cannot load.
    (display-warning
     'pel-user-extra-init
     (format "The `pel-user-extra-code-feature' user-option must be a symbol
but its value is %S.  Please update your customization."
             pel-user-extra-code-feature)
     :warning)))

;; ---------------------------------------------------------------------------
(provide 'pel_keys)

;;; pel_keys.el ends here

; LocalWords:  EditorConfig
