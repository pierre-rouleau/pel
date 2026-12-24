;;; pel-shen.el --- Shen support utilities  -*- lexical-binding: t; -*-

;; Created   : Thursday, December 24 2026.
;; Author    : Pierre Rouleau <prouleau001@gmail.com>
;; Time-stamp: <2026-12-24 09:02:26 EST, updated by Pierre Rouleau>

;; This file is part of the PEL package.
;; This file is not part of GNU Emacs.

;; Copyright (C) 2026  Pierre Rouleau
;;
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

;;; --------------------------------------------------------------------------
;;; Commentary:
;;
;; Unfortunately support for shen-elisp started with the original shen-elisp
;; files, that where later renamed to comply with MELPA (even if the original
;; shen-elisp was hosted on MELPA, its file names where not named properly and
;; did not use the shen-elisp prefix.  The new shen-elisp project that I now
;; maintain supports Shen 43.9 and uses file names with the proper prefix.
;; PEL does not have logic to handle this change in file names.  The code here
;; detects the presence of the old files, warn the user and provides
;; instructions.
;;
;; The names of the old and new files are:
;;
;; ================== =====================
;; Old file name      New file name
;; ================== =====================
;; shen-elisp         shen-elisp
;; shen-primitives    shen-elisp-primitives
;; shen-overlays      shen-elisp-overlays
;; shen-repl          shen-elisp-repl
;; shen-elisp-ffi     shen-elisp-ffi
;; ================== ======================
;;

;;; --------------------------------------------------------------------------
;;; Dependencies:
;;
(require 'pel--options)    ; use: `pel-utils-dirname'
(require 'pel-elpa)        ; use: `pel-elpa-name'


;;; --------------------------------------------------------------------------
;;; Code:
;;

(defun pel--shen-reset-needed-p ()
  "Warn and return non-nil if a Shen Elisp reset is needed.

Check the standard and graphics utility directories.  Return nil
when this check finds no problem.  This function does not inspect
native compilation caches."
  (require 'pel-elpa)
  (let* ((custom-utils (expand-file-name pel-utils-dirname
                                         user-emacs-directory))
         (directories
          (delete-dups
           (mapcar #'directory-file-name
                   (list (expand-file-name "utils" user-emacs-directory)
                         (expand-file-name "utils-graphics"
                                           user-emacs-directory)
                         (pel-elpa-name custom-utils nil)
                         (pel-elpa-name custom-utils t)))))
         (legacy-bases '("shen-primitives" "shen-overlays" "shen-repl"))
         (shared-bases '("shen-elisp" "shen-elisp-ffi"))
         (case-fold-search nil)
         problems)
    (dolist (directory directories)
      (condition-case err
          (cond
           ((file-directory-p directory)
            ;; List the directory first so that a read error is not
            ;; mistaken for an empty installation.
            (let ((entries (directory-files directory nil nil t)))
              (dolist (base legacy-bases)
                (dolist (extension '(".el" ".elc"))
                  (let ((name (concat base extension)))
                    (when (member name entries)
                      (push (expand-file-name name directory) problems)))))
              (dolist (base shared-bases)
                (let ((source-name (concat base ".el"))
                      (byte-name (concat base ".elc")))
                  (when (and (member byte-name entries)
                             (not (member source-name entries)))
                    (push (format "Orphaned bytecode: %s"
                                  (expand-file-name byte-name directory))
                          problems))
                  (dolist (name (list source-name byte-name))
                    (when (member name entries)
                      (let ((path (expand-file-name name directory)))
                        (with-temp-buffer
                          (insert-file-contents-literally path)
                          (goto-char (point-min))
                          (let ((old (search-forward "shen-primitives" nil t)))
                            (goto-char (point-min))
                            (unless (and (not old)
                                         (search-forward
                                          "shen-elisp-primitives" nil t))
                              (push (format "Old or unrecognized file: %s" path)
                                    problems)))))))))))
           ((or (file-exists-p directory)
                (file-symlink-p directory))
            (push (format "Not an accessible directory: %s" directory)
                  problems)))
        (error
         (push (format "Cannot inspect %s: %s"
                       directory (error-message-string err))
               problems))))
    (when problems
      (display-warning
       'pel-use-shen-elisp
       (concat
        "Shen Elisp installation needs attention!\n"
        "An old Shen Elisp file remains.  Please delete:\n\n"
        (mapconcat (lambda (problem) (concat "  - " problem))
                   (nreverse problems) "\n")
        "\n\nIf a directory could not be inspected, fix that error and retry. "
        "Do not delete files based only on an inspection error.\n\n"
        "For an old or mixed installation:\n"
        "1. Back up local changes. Before removing sources, identify the "
        "corresponding native-compiled .eln files if any Emacs installation "
        "uses native compilation.\n"
        "2. Exit all Emacs instances. Remove only the Shen Elisp .el and "
        ".elc files from the affected utility directories. The base names "
        "are shen-primitives, shen-overlays, shen-repl, shen-elisp, "
        "shen-elisp-ffi, shen-elisp-primitives, shen-elisp-overlays, "
        "and shen-elisp-repl.\n"
        "3. Remove the corresponding .eln files from the native caches. "
        "Do not remove unrelated cache files. If you cannot identify an "
        ".eln file safely, investigate it before deleting it.\n"
        "4. Restart Emacs to install the new files.")
       :warning)
      t)))

;;; --------------------------------------------------------------------------
  (provide 'pel-shen)

;;; pel-shen.el ends here
