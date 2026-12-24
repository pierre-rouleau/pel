# Makefile --- GNU Make to build the PEL distributable package  -*- mode: makefile-gmake; -*-
#
# Copyright (C) 2020-2026 by Pierre Rouleau

# Author: Pierre Rouleau <prouleau001@gmail.com>
# Last Modified Time-stamp: <2026-12-24 08:56:17 EST, updated by Pierre Rouleau>
# Keywords: packaging, build-control

# This file is part of the PEL package
# This file is not part of GNU Emacs.

# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.

# -----------------------------------------------------------------------------
# Description:
# -----------

# To get a description on how to use this makefile, execute "make help".
#
# - Tested with macOS GNU Make version 3.81 as well as 4.4.1

# ----------------------------------------------------------------------------
# Technical Details - Make syntax notes
# -------------------------------------
#
# Macros
# - all macro names are in uppercase
#   - Operator used:
#   -  =   Recursive assignment, re-evaluated on each use: if has other
#          expansions these are done on each expansion and may therefore
#          change if the content of a variable used in the expression changes.
#   -  :=  Single time assignment.  Fixed, never changes.
#   -  ?=  Set variable only if it does not already have a value.
#

# -----------------------------------------------------------------------------
# Portable makefile
.POSIX:

# -----------------------------------------------------------------------------
# allow overriding the Emacs binary at the command line
EMACS ?= emacs

# Note: the above macro allows the following use of make with
# other Emacs binaries:
#
#    make clean
#    make EMACS=emacs-26.1 pel test
#    make clean
#    make EMACS=emacs-24.3 pel test

# -----------------------------------------------------------------------------
# Define the location of the normal Emacs initialization file.
# This is required for elisp-lint so that it can find the elisp-lint
# and its dependencies.  This can be changed on the command line.
# - Support GitHub CI/CD by checking if Make is running inside an environment
#   where GITHUB_WORKSPACE environment variable is defined.  If so use the
#   ci/init.el file for the build.
ifeq ($(GITHUB_WORKSPACE),)
	EMACS_INIT = "~/.emacs.d/init.el"
else
	EMACS_INIT = "$(GITHUB_WORKSPACE)/ci/init.el"
endif

# ----------------------------------------------------------------------------
# Detect OS platform
# ------------------
# On Windows $(OS) is always set to 'Windows_NT' (cmd.exe, PowerShell, Git Bash).
# On POSIX systems (Linux, macOS) $(OS) is unset or not 'Windows_NT'.
ifeq ($(OS),Windows_NT)
    ERT_TEST_CMD = powershell -NoProfile -ExecutionPolicy Bypass -File bin\ert-test.ps1
    ERT_TEST_DEP = bin/ert-test.ps1
else
    ERT_TEST_CMD = bin/ert-test
    ERT_TEST_DEP = bin/ert-test
endif

# ----------------------------------------------------------------------------
# Define Emacs capabilities - native compilation
# ----------------------------------------------

EMACS_NATIVE_COMP_AVAILABLE := $(shell $(EMACS) --batch --eval '(when \
                                                                  (and (fboundp (quote native-comp-available-p)) \
                                                                       (native-comp-available-p)) \
                                                                    (princ "yes"))')


# -----------------------------------------------------------------------------
# PEL Package Version - will increase this number on each release
#                       once PEL reaches a state where completion,
#                       Language Server (LSP/Eglot) and LLM features
#                       are broadly supported.
#                       In the meantime PEL is staying at 0.4.1
#                       unless someone requests package versions.
PEL_VERSION := 0.4.2

# NOTE: Also update the version numbers in the following files:
# - NEWS
# - pel--base.el
# - pel.el
# - pel-pkg.el
# - pel-manual.rst

# -----------------------------------------------------------------------------
# Identify Directories
# --------------------

# SRC_DIR   : where all PEL .el file are stored
SRC_DIR := .

# OUT_DIR   : where the pel archive tar file is stored
OUT_DIR := out

# PELPA_DIR : the local Elpa-compliant Emacs Package Archive directory
#             where PEL package tar file is installed and then used
#             to install PEL in user's Emacs.
PELPA_DIR := pelpa

# TMP_DIR   : where the directory holding files to create the PEL package tar
#             are stored
TMP_DIR := tmp-copies

# DEST_DIR  : where the PEL source code files are stored to create the tar file.
#             This directory has a name that includes PEL's version to comply
#             with Emacs management system.
DEST_DIR := $(TMP_DIR)/pel-$(PEL_VERSION)

# DEST_TEST_DIR : the directory where PEL test source code files located for
#                 the creation of PEL tar file, when it is created to include
#                 the PEL test files.
#                 Note that while PEL is distributed via its Git repository,
#                 these files do not need to be included in the PEL tar file.
DEST_TEST_DIR    := $(DEST_DIR)/test

# DEST_DOC_PDF_DIR : the directory where the PDF files that are included in
#                 PEL package tar file when these files are included.
#                 Note that while PEL is distributed via its Git repository,
#                 these files do not need to be included in the PEL tar file.
DEST_DOC_PDF_DIR := $(DEST_DIR)/doc/pdf


# Emacs Directory
# ---------------

PEL_EMACS_DIR     := $(HOME)/.emacs.d
PEL_ELPA_COMPLETE := $(PEL_EMACS_DIR)/elpa-complete
#
# The elpa-reduced directory holds the multi-directory packages
# and the files of all single-directory packages are stored into the pel-bundle
# pseudo package.
PEL_ELPA_REDUCED  := $(PEL_EMACS_DIR)/elpa-reduced

# Is Emacs using PEL Fast Startup Mode?
# "yes" when: elpa is a symlink pointing to elpa-reduced,
#             AND both elpa-complete and elpa-reduced directories exist.
PEL_FAST_STARTUP := $(shell \
  [ -L "$(PEL_EMACS_DIR)/elpa" ] \
  && readlink "$(PEL_EMACS_DIR)/elpa" | grep -q "elpa-reduced" \
  && [ -d "$(PEL_ELPA_COMPLETE)" ] \
  && [ -d "$(PEL_ELPA_REDUCED)" ] \
  && echo "yes" || echo "no")

# -----------------------------------------------------------------------------
# Identify package files
# ----------------------

# The Emacs Lisp files that must be byte-compiled to check their validity.
# IMPORTANT:
#    - The first files are: pel--base, pel--install, pel--sytax-macros,
#                           pel--indent, pel--key-macros, pel--macros
#                           and pel--options,
#    - This must exclude the file pel.el and pel_keys.el
#    - The last two must be pel_keys followed by pel.
#    - Also: pel__hydra.el must NOT be built by the Makefile.
#      Instead it is byte compiled by the logic inside the end of pel_keys.el
#    - The file names are selected to impose that order when files
#      are byte compiled by a process that select files alphabetically,
#      however the build order via this Makefile is controlled by the dependencies.
EL_FILES := pel--base.el \
		pel--install.el \
		pel--syntax-macros.el \
		pel--indent.el \
		pel--keys-macros.el \
		pel--macros.el \
		pel--process.el \
		pel--options.el \
		pel-abbrev.el \
		pel-ada.el \
		pel-align.el \
		pel-applescript.el \
		pel-as.el \
		pel-autocomplete.el \
		pel-autoload.el \
		pel-benchmark.el \
		pel-benchmark-macros.el \
		pel-bookmark.el \
		pel-browse.el \
		pel-buffer.el \
		pel-c-comment.el \
		pel-c-preproc.el \
		pel-c-utils.el \
		pel-c3.el \
		pel-cc-linux-kernel.el \
		pel-cc-navigate.el \
		pel-cc.el \
		pel-ccp.el \
		pel-check.el \
		pel-comint.el \
		pel-comment-adorn.el \
		pel-comment.el \
		pel-commonlisp.el \
		pel-comp.el \
		pel-compile.el \
		pel-completion.el \
		pel-cpp.el \
		pel-cua.el \
		pel-cursor.el \
		pel-custom.el \
		pel-d.el \
		pel-dart.el \
		pel-diff.el \
		pel-dtreplace.el \
		pel-elcode.el \
		pel-eldoc.el \
		pel-elisp-analyze.el \
		pel-elisp-eval.el \
		pel-elisp.el \
		pel-elixir.el \
		pel-elpa.el \
		pel-emacs-analyze.el \
		pel-emacs.el \
		pel-erlang.el \
		pel-erlang-setup.el \
		pel-ert.el \
		pel-etags.el \
		pel-face-ut.el \
		pel-ffind-inpath.el \
		pel-ffind.el \
		pel-file-recent.el \
		pel-file.el \
		pel-filedir.el \
		pel-filex.el \
		pel-fill.el \
		pel-fly.el \
		pel-font.el \
		pel-forth.el \
		pel-frame-control.el \
		pel-fs.el \
		pel-fypp.el \
		pel-gendep.el \
		pel-gleam.el \
		pel-go.el \
		pel-goto-addr.el \
		pel-graphviz-dot.el \
		pel-hash.el \
		pel-help.el \
		pel-hex.el \
		pel-hide-docstring.el \
		pel-hideshow.el \
		pel-hier-face.el \
		pel-hier-modes.el \
		pel-highlight.el \
		pel-ibuffer.el \
		pel-ido.el \
		pel-iedit-modes-support.el \
		pel-iedit.el \
		pel-imenu-dbg.el \
		pel-imenu-ido.el \
		pel-imenu.el \
		pel-indent.el \
		pel-ini.el \
		pel-itemize.el \
		pel-java.el \
		pel-js.el \
		pel-kbmacros.el \
		pel-key-chord.el \
		pel-lfe.el \
		pel-line-control.el \
		pel-lisp.el \
		pel-lispy.el \
		pel-list.el \
		pel-lsp.el \
		pel-lua.el \
		pel-make.el \
		pel-man.el \
		pel-mark.el \
		pel-modeline.el \
		pel-modes.el \
		pel-navigate.el \
		pel-net.el \
		pel-nim.el \
		pel-numkpad.el \
		pel-open.el \
		pel-org.el \
		pel-outline.el \
		pel-package.el \
		pel-pathmng.el \
		pel-perl.el \
		pel-pike.el \
		pel-plantuml.el \
		pel-pp.el\
		pel-process.el \
		pel-prompt.el \
		pel-psw.el \
		pel-python.el \
		pel-read.el \
		pel-regexp.el \
		pel-register.el \
		pel-rpm-spec.el \
		pel-rst.el \
		pel-ruby.el \
		pel-rust.el \
		pel-scheme.el \
		pel-screen.el \
		pel-scroll.el \
		pel-search-regexp.el \
		pel-search.el \
		pel-seed7.el \
		pel-seq.el \
		pel-server.el \
		pel-session.el \
		pel-setup-27.el \
		pel-setup-base.el \
		pel-setup.el \
		pel-sh.el \
		pel-shell.el \
		pel-shen.el \
		pel-skels-c.el \
		pel-skels-clisp.el \
		pel-skels-cpp.el \
		pel-skels-elisp.el \
		pel-skels-erlang.el \
		pel-skels-generic.el \
		pel-skels-rst.el \
		pel-skels.el \
		pel-smartparens.el \
		pel-speedbar.el \
		pel-spell-iedit.el \
		pel-spell.el \
		pel-sudo-edit.el \
		pel-syntax.el \
		pel-tcl.el \
		pel-tempo.el \
		pel-text-insert.el \
		pel-text-insert-base.el \
		pel-text-transform.el \
		pel-time.el \
		pel-timestamp.el \
		pel-treesit.el \
		pel-undo.el \
		pel-uuid.el \
		pel-v.el \
		pel-vc.el \
		pel-vcs.el \
		pel-whitespace.el \
		pel-window.el \
		pel-xr.el \
		pel-xref.el \
		pel-yang.el \
		pel-zig.el

EL_FILES2 := pel.el

# Files not byte compiled alone but still included in the package tar file
OTHER_EL_FILES := pel_keys.el pel-pkg.el pel-autoloads.el

# Miscellaneous files to take verbatim inside the package tar file
OTHER_FILES := README

# Emacs Regression Test files that uses ert, to test and include in tar file.
# - All test files are located inside the test sub-directory and have a name
#   that matches: pel-*test.el.
# - All ERT tests are performed by the bin/ert-test script.
# - When a test passes, bin/ert-test creates a file that has the same name
#   as the file with the .test-passed suffix added to the file name.
# - Those files are used as markers for make and prevent re-execution of
#   the tests that have already passed.

ALL_TEST_FILES := $(wildcard test/pel-*-test.el)
ALL_TEST_PASSED := $(ALL_TEST_FILES:.el=.el.test-passed)

# $(info DEBUG: ALL_TEST_FILES is [$(ALL_TEST_FILES)])
# $(info DEBUG: ALL_TEST_PASSED is [$(ALL_TEST_PASSED)])


# Documentation PDF files to copy verbatim into the doc/pdfs
PDF_FILES :=					\
	-CRiSP-Emacs.pdf			\
	-emacs-user-options.pdf			\
	-howto.pdf				\
	-index.pdf				\
	-legend.pdf				\
	-pel-key-maps.pdf			\
	-pel-pdf-Licence.pdf			\
	abbreviations.pdf			\
	align.pdf				\
	asciidoc.pdf				\
	auto-completion.pdf			\
	autosave-backup.pdf			\
	bookmarks.pdf				\
	buffers.pdf				\
	case-conversion.pdf			\
	changelog.pdf				\
	closing-suspending.pdf			\
	comments.pdf				\
	compilation-mode.pdf			\
	completion-input-availability.pdf	\
	completion-input.pdf			\
	counting.pdf				\
	cua.pdf					\
	cursor.pdf				\
	customize.pdf				\
	cut-paste.pdf				\
	cwl.pdf					\
	diff-merge.pdf				\
	display-buffer.pdf			\
	display-lines.pdf			\
	drawing.pdf				\
	eat-mode.pdf				\
	emacs-lisp-types.pdf			\
	enriched-text.pdf			\
	ert.pdf					\
	faces-fonts.pdf				\
	fast-startup.pdf			\
	file-mngt.pdf				\
	file-variables.pdf			\
	filling-justification.pdf		\
	frames.pdf				\
	gnu-screen.pdf				\
	graphviz-dot.pdf			\
	grep.pdf				\
	help.pdf				\
	hide-show-code.pdf			\
	highlight.pdf				\
	hooks.pdf				\
	ibuffer-mode.pdf			\
	imenu-speedbar-support.pdf		\
	indentation.pdf				\
	input-method.pdf			\
	inserting-text.pdf			\
	key-chords.pdf				\
	keyboard-macros.pdf			\
	keys-f11.pdf				\
	keys-f12.pdf				\
	keys-fn.pdf				\
	keys-mac-fn.pdf				\
	linux-mit-20-desktop-keys.pdf		\
	macOS-keys.pdf				\
	macOS-terminal-settings.pdf		\
	marking.pdf				\
	menus.pdf				\
	mode-dired.pdf				\
	mode-line.pdf				\
	mode-markdown.pdf			\
	mode-org-mode.pdf			\
	mode-rst.pdf				\
	modifier-keys.pdf			\
	mouse.pdf				\
	move-keys.pdf				\
	mscgen.pdf				\
	narrowing.pdf				\
	navigation.pdf				\
	numkeypad.pdf				\
	object-files.pdf			\
	outlines.pdf				\
	packages.pdf				\
	pel-environment-variables.pdf		\
	pel-naming-conventions.pdf		\
	pl-ada.pdf				\
	pl-applescript.pdf			\
	pl-arc.pdf				\
	pl-awk.pdf				\
	pl-c++.pdf				\
	pl-c.pdf				\
	pl-chez-scheme.pdf			\
	pl-chibi-scheme.pdf			\
	pl-chicken-scheme.pdf			\
	pl-clojure.pdf				\
	pl-cmake.pdf				\
	pl-common-lisp.pdf			\
	pl-d.pdf				\
	pl-eiffel.pdf				\
	pl-elixir.pdf				\
	pl-emacs-lisp.pdf			\
	pl-erlang.pdf				\
	pl-factor.pdf				\
	pl-forth.pdf				\
	pl-gambit-scheme.pdf			\
	pl-gerbil-scheme.pdf			\
	pl-gleam.pdf				\
	pl-go.pdf				\
	pl-guile-scheme.pdf			\
	pl-haskell.pdf				\
	pl-hy.pdf				\
	pl-janet.pdf				\
	pl-julia.pdf				\
	pl-lfe.pdf				\
	pl-lua.pdf				\
	pl-m4.pdf				\
	pl-make.pdf				\
	pl-modula2.pdf				\
	pl-netrexx.pdf				\
	pl-nim.pdf				\
	pl-nix.pdf				\
	pl-objc.pdf				\
	pl-ocaml.pdf				\
	pl-odin.pdf				\
	pl-pascal.pdf				\
	pl-perl.pdf				\
	pl-pike.pdf				\
	pl-python.pdf				\
	pl-racket.pdf				\
	pl-rexx.pdf				\
	pl-ruby.pdf				\
	pl-rust.pdf				\
	pl-scheme.pdf				\
	pl-seed7.pdf				\
	pl-sh.pdf				\
	pl-smalltalk.pdf			\
	pl-swift.pdf				\
	pl-tcl.pdf				\
	pl-tup.pdf				\
	pl-v.pdf				\
	pl-zig.pdf				\
	plantuml.pdf				\
	plm-lispy.pdf				\
	projectile.pdf				\
	rectangles.pdf				\
	recursive-edit.pdf			\
	registers.pdf				\
	rockylinux8-desktop-keys.pdf		\
	rpm-spec-file.pdf			\
	rpm.pdf					\
	scrolling.pdf				\
	search-replace.pdf			\
	sessions.pdf				\
	shell-mode.pdf				\
	shells-comparison.pdf			\
	shells.pdf				\
	smartparens.pdf				\
	sorting.pdf				\
	speedbar-and-modes.pdf			\
	speedbar.pdf				\
	spell-checking.pdf			\
	syntax-checking.pdf			\
	tab-bar.pdf				\
	templates.pdf				\
	term-mode.pdf				\
	text-modes.pdf				\
	themes.pdf				\
	time-tracking.pdf			\
	tmux.pdf				\
	tramp.pdf				\
	transpose.pdf				\
	treemacs.pdf				\
	treesit.pdf                             \
	ubuntu-16-04-desktop-keys.pdf		\
	undo-redo-repeat.pdf			\
	vcs-git.pdf				\
	vcs-mercurial.pdf			\
	vcs-subversion.pdf			\
	vterm-mode.pdf				\
	web.pdf					\
	whitespaces.pdf				\
	windows.pdf				\
	x509.pdf				\
	xref-backend.pdf			\
	xref-frontend.pdf			\
	xref-support.pdf			\
	xref.pdf				\
	yaml.pdf				\
	yang.pdf


# SRC_FILES include *all* Emacs Lisp source files that are part of PEL,
#           as well as the miscellaneous files that must be distributed
#           inside the PEL package tar file.
#           This excludes the test files, the Emacs Lisp files used to
#           build and install PEL (used by this Makefile) and the PDF
#           document files.
SRC_FILES := $(OTHER_EL_FILES) $(EL_FILES) $(EL_FILES2) $(OTHER_FILES)

# TARGET_SOURCE_FILES lists all Emacs Lisp source files that are part
#           of PEL as well as the miscellaneous files that must be
#           distributed inside the PEL package tar file.
#           The list of files are set to have the path where to store
#           the files to create the tar file.
TARGET_SOURCE_FILES := $(patsubst %,$(DEST_DIR)/%,$(SRC_FILES))

# TARGET_PDF_FILES lists the PDF doc files with a path identifying
#           where they should be stored when those files are included
#           in the PEL tar file.
#           Note: at the moment this is not used.
# TARGET_PDF_FILES := $(patsubst %,$(DEST_DOC_PDF_DIR)/%,$(PDF_FILES))



# ELC_FILES list the PEL .elc files
ELC_FILES := $(subst .el,.elc,$(EL_FILES))

# Same for ELC_FILES2
ELC_FILES2 := $(subst .el,.elc,$(EL_FILES2))

# PEL_TAR_FILE makes the name of the PEL tar file name (with PEL version)
PEL_TAR_FILE := pel-$(PEL_VERSION).tar


# BIN_EL_FILES  : Emacs Lisp utility scripts stored under bin/
# BIN_ELC_FILES : their byte-compiled counterparts
BIN_EL_FILES  := bin/pel-lint.el bin/pel-lint-declarations.el
BIN_ELC_FILES := $(subst .el,.elc,$(BIN_EL_FILES))

# ---------------------------------------------------------------------------
# Byte-compile the user's init.el and, when present, early-init.el after they
# have been validated and after PEL itself has been byte-compiled.
#
# WARNING: if you edit ~/.emacs.d/init.el or ~/.emacs.d/early-init.el
#          manually, run  make compile-init  to refresh the .elc files.
#          A stale .elc is harder to debug than a non-compiled init file.
#          Also note that your ~/.emacs.d/init.el should not require any
#          external packages, otherwise you will see warnings in the following
#          byte compilation.
#

# Convenience: force recompilation regardless of stamp age.
.PHONY: compile-init
compile-init:
	@rm -f build/.compile-user-init-stamp
	$(MAKE) build/.compile-user-init-stamp

ifeq ($(GITHUB_WORKSPACE),)
build/.compile-user-init-stamp: build/.check-init-stamp pel.elc
	@printf "Byte-compiling user init.el ...\n"
	@$(EMACS) --batch -Q \
	          --eval "(add-to-list 'load-path default-directory)" \
	          -f batch-byte-compile \
	          "$(PEL_EMACS_DIR)/init.el"
	@if [ -f "$(PEL_EMACS_DIR)/early-init.el" ]; then \
	    printf "Byte-compiling user early-init.el ...\n"; \
	    $(EMACS) --batch -Q \
	            -f batch-byte-compile \
	            "$(PEL_EMACS_DIR)/early-init.el"; \
	fi
	@touch $@
else
build/.compile-user-init-stamp: build/.check-init-stamp pel.elc
	@printf "CI build: skipping user init.el byte-compilation.\n"
	@touch $@
endif

# -----------------------------------------------------------------------------
# First rule, allows 'make' command to build everything that needs updating

.PHONY: all compile-only compile-only-pel first-build pel-top

# Target all (the default target):
# - First build the .elc files to check for errors, running tests
#   as soon as its dependencies have been compiled.
# - Compile pel_keys.el and pel.el at the end.

all: build/.check-init-stamp pel-top $(ALL_TEST_PASSED) pel_keys.elc pel.elc \
     build/.compile-user-init-stamp

# Build the required Unix Org Agenda ownership helper.
# Its flock/O_NOFOLLOW implementation does not support native Windows.
ifneq ($(OS),Windows_NT)
all: c-org-agenda-lock
endif

pel-top: build/.check-init-stamp $(ALL_TEST_PASSED) $(ELC_FILES)

# Target first-build:
# - Compile all .el files except pel_keys.el and pel.el
#   PEL files hold the logic to install external package and does not
#   need any other tool to help for external package installation.

first-build: build/.check-init-stamp $(ELC_FILES)

# Target compile-only:
# - Compile all .el files (including pel_keys.el and pel.el, done at the end).
compile-only: build/.check-init-stamp $(ELC_FILES) pel_keys.elc pel.elc \
              build/.compile-user-init-stamp

compile-only-pel: build/.check-init-stamp $(ELC_FILES) pel_keys.elc pel.elc
# -----------------------------------------------------------------------------
# Self-descriptive rule: make help prints the info.

.PHONY: help
help:
	@printf "\nBuild Emacs PEL for use and distribution.\n"
	@printf "\nStops on the first error (or compiler warning).\n"
	@printf " Checks if user init.el and, when present, early-init.el are valid\n"
	@printf "  for PEL, and if they use the latest versions.\n"
	@printf "\n"
	@printf "Currently building PEL version $(PEL_VERSION).\n"
	@printf "1) First byte-compile all Emacs Lisp files in required order.\n"
	@printf "   When Emacs supports native compilation: also native-compile files.\n"
	@printf "2) Then runs the regression tests.\n"
	@printf "3) Encapsulate all files for distribution into a compressed tar\n"
	@printf "   file that is copied into the local Emacs package archive, $(PEL_TAR_FILE)\n"
	@printf "   located in the $(OUT_DIR) directory.\n"
	@printf "4) Copy the PEL package tar file into a local package archive for testing.\n"
	@printf "\n"
	@printf "NOTE: - Issue all make commands from PEL root (where Makefile is located).\n"
	@printf "      - For faster build use parallel make: see 'make -j [N]' \n"
	@printf "Usage:\n"
	@printf " * make               - Same as 'make all': build everything as needed.\n"
	@printf " * make all           - Compile all files and run tests as soon as possible.\n"
	@printf " * make compile-only  - Compile all PEL Emacs Lisp and user init files. Do not run tests.\n"
	@printf " * make compile-only-pel  - Compile all PEL Emacs Lisp. Do not run tests.\n"
	@printf "                            Checks the version of init.el and early-init.el but does not compile them.\n"
	@printf "                            Use this if you have problem compiling init.el and early-init.el\n"
	@printf "                            without warnings.\n"
	@printf " * make pel           - Compile all files except pel.el. Do not run tests.\n"
	@printf " * make first-build   - First build done on a virgin system:\n"
	@printf "                         compile all files except pel_keys.el and pel.el.\n"
	@printf "                         No external file or package gets loaded.\n"
	@printf "                         No tests are executed.\n"
	@printf " * make check-init    - Check validity of user init.el and, if present, early-init.el.\n"
	@printf "                         Deletes the stamp to force a fresh check.\n"
	@printf " * make compile-init  - Force byte-recompilation of user init.el and, when present, early-init.el.\n"
	@printf "                        Run this after manually editing those files.\n"
	@printf " * make test          - Run the regression tests.\n"
	@printf " * make clean         - Remove $(PELPA_DIR),  all output files, all test tag files,\n"
	@printf "                        and remove $(PEL_TAR_FILE)\n"
	@printf " * make clean-build   - Make clean & make\n"
	@printf " * make clean-tar     - Remove the $(OUT_DIR)/$(PEL_TAR_FILE)\n"
	@printf " * make clean-mypelpa - Remove the directory $(PELPA_DIR)\n"
	@printf " * make clean-test    - Remove test tag file to allow running all tests again.\n"
	@printf "\n"
	@printf " * make benchmark     - Run implementation bechmark tests.\n"
	@printf " * make lint          - Run PEL specialized logic checkers (key-prefixes, mode fixer, autoloads).\n"
	@printf " * make lint-strict   - Check .el files with elisp-lint (it must be installed).\n"
	@printf " * make timeit        - Check startup time of Emacs with and without packages.\n"
	@printf " * make stats         - Load all PEL files & compute PEL statistics.  Also installs\n"
	@printf "                        missing files/packages specified by pel-use.. user-options.\n"
	@printf "\n"
	@printf " ** Install Emacs launcher scripts:\n"
	@printf " * make install-launchers"
	@printf "\n"
	@printf " ** Tools for using Emacs:\n"
	@printf " * make c-lses        - Build lses: a C program that prints info on Emacs daemons.\n"
	@printf " * make c-org-agenda-lock - Build org-agenda-lock: C program keeps track of Org Agenda uses.\n"
	@printf "\n"
	@printf "\n"
	@printf " ** Emacs Update Helper:\n"
	@printf " * make build-after-emacs-update - Recompile ALL installed elisp files.\n"
	@printf "                                   Do this after updating Emacs!\n"
	@printf "\n"
	@printf " ** Package Management commands (experimental):\n"
	@printf " * make all-dirs      - create all output and temporary directories.\n"
	@printf " * make pkg           - Build the tar file inside directory: $(OUT_DIR).\n"
	@printf " * make mypelpa       - Copy the tar file into a local package archive.\n"
	@printf " * make local-pkg     - build local PEL melpa archive: make pkg mypelpa.\n"
	@printf " ** LIMITATIONS:\n"
	@printf "  - To build a package, the package version number must be updated\n"
	@printf "    inside several files:\n"
	@printf "    - Makefile\n"
	@printf "    - pel.el\n"
	@printf "    - pel-pkg.el\n"
	@printf "  Note: building a PEL package is not needed to use PEL.\n"
	@printf "        This is for experimental use only.\n"
	@printf "\n"

# -----------------------------------------------------------------------------
# Make Script checking (debugging) facilities
# Use them to see the expanded values

.PHONY: check
check: 	check-version \
	check-src-dir \
	check-dest-dir \
	check-dest-test-dir \
	check-doc-pdf \
	check-target \
	check-elc-files

check-version:
	@echo PEL_VERSION = $(PEL_VERSION)

check-src-dir:
	@echo SRC_DIR = $(SRC_DIR)

check-dest-dir:
	@echo DEST_DIR = $(DEST_DIR)

check-dest-test-dir:
	@echo DEST_TEST_DIR = $(DEST_TEST_DIR)

check-doc-pdf:
	@echo DEST_DOC_PDF_DIR = $(DEST_DOC_PDF_DIR)

check-target:
	@echo TARGET_SOURCE_FILES = "( $(TARGET_SOURCE_FILES) )"

check-elc-files:
	@echo ELC_FILES = "( $(ELC_FILES) )"

# ---------------------------------------------------------------------------
# Ensure validity of user init/early-init files
# ---------------------------------------------
# Before any byte or native compilation, verify that the user's
# ~/.emacs.d/init.el and (when present) ~/.emacs.d/early-init.el carry the
# version numbers expected by this release of PEL.  An incompatible init file
# is caught early rather than producing a confusing build or runtime failure.
#
# The check is performed by build/check-init-versions-for-pel.el, a standalone Elisp
# script that scans files as plain text (no package activation required).
#
# Skipped automatically in GitHub CI (GITHUB_WORKSPACE is set) because CI
# uses ci/init.el, which has its own separate compatibility guarantee.
#
# Non-phony stamp target for the user init-file version check.
# The check runs (at most once) whenever the checker script or the PEL template
# files change.  All compilation and test targets depend on this file, so GNU Make
# guarantees the check completes before any parallel job that depends on it.
#
# NOTE: changes to the *user's* ~/.emacs.d/init.el or early-init.el are outside
#       the repository and therefore do not automatically invalidate this stamp.
#       Run  make check-init  to force a fresh check after updating
#       those files manually.

ifeq ($(GITHUB_WORKSPACE),)
build/.check-init-stamp: build/check-init-versions-for-pel.el \
                          example/init/early-init.el \
                          example/init/init.el
	@$(EMACS) --batch -Q \
	          --eval "(setenv \"PEL_EXAMPLE_DIR\"  \"example/init\")" \
	          --eval "(setenv \"PEL_USER_EMACS_D\" (expand-file-name \"$(PEL_EMACS_DIR)\"))" \
	          -l "build/check-init-versions-for-pel.el"
	@touch $@
else
build/.check-init-stamp: build/check-init-versions-for-pel.el \
                          example/init/early-init.el \
                          example/init/init.el
	@printf "CI build detected (GITHUB_WORKSPACE set): skipping user init file version check.\n"
	@touch $@
endif

# Convenience alias: force a fresh check regardless of stamp age.
.PHONY: check-init
check-init:
	@rm -f build/.check-init-stamp
	$(MAKE) build/.check-init-stamp

# -----------------------------------------------------------------------------
# Creating the target directories when they don't exist.

all-dirs:	$(OUT_DIR) \
		$(PELPA-DIR) \
		$(TMP_DIR) \
		$(DEST_DIR) \
		$(DEST_TEST_DIR) \
		$(DEST_DOC_PDF_DIR)

$(OUT_DIR):
	mkdir -p $@

$(PELPA_DIR):
	mkdir -p $@
	@echo "(1)" > $@/archive-contents

$(TMP_DIR):
	mkdir -p $@

$(DEST_DIR):
	mkdir -p $@

$(DEST_TEST_DIR):
	mkdir -p $@

$(DEST_DOC_PDF_DIR):
	mkdir -p $@

# -----------------------------------------------------------------------------
# Rules to copy files to DEST_DIR directory to build the Emacs package tar file

$(DEST_DIR)/%.el: $(SRC_DIR)/%.el
				cp $< $@

$(DEST_DIR)/README: $(SRC_DIR)/README
				cp $< $@

# While PEL is distributed through its Git repo, there's no need to store the
# test files and the PDF documentation files inside PEL's package tar file.
# If PEL gets distributed through MELPA, then it's possible that we'd like
# these files to be stored inside the tar file.  If so, then un-comment the
# following lines.
#
# $(DEST_TEST_DIR)/%.el:     $(SRC_DIR)/test/%.el
# 				cp $< $@
#
# $(DEST_DOC_PDF_DIR)/%.pdf: $(SRC_DIR)/doc/pdf/%.pdf
# 				cp $< $@

# -----------------------------------------------------------------------------
# Emacs Lisp file dependencies
# ----------------------------
#
# The dependencies are not required to identify what file to byte-compile
# from scratch: the file in order is sufficient.  The dependencies are required
# to identify minimal byte-compilations when files are modified after their first
# byte-compilation but also on the very first compilation: it alters the order of
# byte-compilation for the pel- files.

# Note: pel--options.el lazily requires some other pel files but they are NOT
#       included in the dependency as it would create a circular make dependency.
bin/pel-lint.elc:         pel--base.elc
bin/pel-lint-declarations.elc:  pel-elcode.elc
pel--base.elc:            pel-comp.elc
pel--install.elc:         pel--base.elc pel--indent.elc pel--options.elc pel--macros.elc
pel--keys-macros.elc:     pel--base.elc pel--macros.elc pel--options.elc pel-prompt.elc pel-browse.elc
pel--options.elc:         pel--base.elc
pel--process.elc:         pel--options.elc
pel-abbrev.elc:           pel--base.elc
pel-ada.elc:              pel--base.elc pel--options.elc pel-indent.elc pel-modes.elc
pel-align.elc:            pel-hash.elc pel--base.elc
pel-applescript.elc:      pel--base.elc pel--options.elc pel-read.elc pel-compile.elc
pel-as.elc:               pel--base.elc pel--options.elc pel-prompt.elc pel-d.elc pel-tcl.elc pel-lua.elc pel-nim.elc pel-perl.elc pel-pike.elc pel-python.elc pel-ruby.elc pel-seed7.elc
pel-autocomplete.elc:     pel--base.elc pel--macros.elc pel--options.elc pel-prompt.elc
pel-autoload.elc:         pel--options.elc
pel-benchmark.elc:        pel--base.elc pel-window.elc pel-setup.elc
pel-bookmark.elc:         pel--base.elc
pel-browse.elc:           pel--base.elc pel--options.elc
pel-buffer.elc:           pel--base.elc pel-list.elc
pel-c-comment.elc:        pel--base.elc pel--options.elc pel-comment.elc
pel-c-preproc.elc:        pel--macros.elc pel-syntax.elc
pel-c-utils.elc:          pel--base.elc pel--syntax-macros.elc
pel-c3.elc:               pel--base.elc pel-indent.elc pel-modes.elc pel-prompt.elc pel-compile.elc
pel-cc-linux-kernel.elc:  pel--options.elc
pel-cc-navigate.elc:      pel--syntax-macros.elc
pel-cc.elc:               pel--base.elc pel--options.elc pel-ffind.elc
pel-ccp.elc:              pel--base.elc pel--options.elc pel-navigate.elc
pel-check.elc:            pel--base.elc pel--options.elc
pel-comint.elc:           pel--base.elc
pel-comment-adorn.elc:    pel-rst.elc pel-comment.elc pel-mark.elc pel-compile.elc
pel-comment.elc:          pel--base.elc pel-ccp.elc pel-prompt.elc
pel-commonlisp.elc:       pel--base.elc pel--options.elc pel-browse.elc pel-prompt.elc pel-window.elc pel-compile.elc
pel-compile.elc:          pel--base.elc pel--options.elc pel-custom.elc
pel-completion.elc:       pel--base.elc pel--macros.elc pel--options.elc pel-prompt.elc pel-seq.elc pel-ido.elc
pel-cpp.elc:              pel--base.elc
pel-cursor.elc:           pel--options.elc
pel-custom.elc:           pel--base.elc
pel-d.elc:                pel--base.elc pel--options.elc pel-ccp.elc
pel-dart.elc:             pel--base.elc pel--options.elc pel-indent.elc pel-modes.elc
pel-diff.elc:             pel--base.elc pel-window.elc pel--install.elc pel--keys-macros.el
pel-dtreplace.elc:        pel--base.elc pel--options.elc
pel-elcode.elc:           pel--base.elc pel-elisp.elc
pel-eldoc.elc:            pel--base.elc
pel-elisp-analyze.elc:    pel-lisp.elc
pel-elisp.elc:            pel--base.elc pel--options.elc pel-prompt.elc pel-navigate.elc
pel-elixir.elc:           pel--base.elc pel--options.elc pel-indent.elc pel-modes.elc
pel-elpa.elc:             pel-filedir.elc
pel-emacs-analyze.elc:    pel--base.elc
pel-emacs.elc:            pel--base.elc pel--options.elc pel-prompt.elc pel-setup-base.elc
pel-erlang.elc:           pel--base.elc pel--options.elc pel-ffind.elc pel-fs.elc pel-indent.elc pel-modes.elc pel-syntax.elc pel-xref.elc pel-comment.elc pel-erlang-setup.elc
pel-erlang-setup.elc:     pel--options.elc pel-fs.elc
pel-face-ut.elc:          pel--base.elc
pel-ffind.elc:            pel--base.elc pel--options.elc
pel-ffind-inpath.elc:     pel--base.elc
pel-file-recent.elc:      pel--options.elc pel-prompt.elc
pel-file.elc:             pel--base.elc pel-prompt.elc pel-read.elc pel-window.elc pel-filex.elc
pel-filedir.elc:          pel--base.elc
pel-filex.elc:            pel--base.elc
pel-fill.elc:             pel--base.elc
pel-fly.elc:              pel--base.elc pel--options.elc
pel-forth.elc:            pel--base.elc pel--options.elc pel-indent.elc pel-modes.elc
pel-frame-control.elc:    pel--base.elc
pel-gendep.elc:           pel--base.elc
pel-gleam.elc:            pel--base.elc pel--options.elc pel-indent.elc pel-modes.elc
pel-go.elc:               pel--base.elc pel--options.elc pel-indent.elc pel-modes.elc
pel-graphviz-dot.elc:     pel--base.elc pel-ccp.elc
pel-help.elc:             pel--base.elc pel-modes.elc
pel-hide-docstring.elc:   pel--base.elc pel-navigate.elc pel-face-ut.elc
pel-hideshow.elc:         pel--base.elc
pel-hier-face.elc:        pel--base.elc pel--install.elc
pel-hier-modes.elc:       pel--install.elc
pel-highlight.elc:        pel--base.elc pel--options.elc pel-prompt.elc
pel-ido.elc:              pel-prompt.elc
pel-iedit.elc:            pel--options.elc
pel-imenu-dbg.elc:        pel--base.elc
pel-imenu-ido.elc:        pel--base.elc pel--options.elc pel-prompt.elc pel-completion.elc
pel-imenu.elc:            pel--base.elc pel--options.elc
pel-indent.elc:           pel--base.elc pel--indent.elc pel--options.elc pel-ccp.elc pel-mark.elc
pel-ini.elc:              pel--install.elc
pel-js.elc:               pel--base.elc pel--options.elc pel-indent.elc pel-modes.elc
pel-kbmacros.elc:         pel--options.elc pel-list.elc
pel-key-chord.elc:        pel--base.elc pel--options.elc
pel-lfe.elc:              pel--base.elc pel--install.elc pel-comment.elc
pel-lisp.elc:             pel--base.elc
pel-lispy.elc:            pel--base.elc pel--install.elc pel--options.elc
pel-list.elc:             pel--base.elc pel--install.elc
pel-lsp.elc:              pel--base.elc
pel-lua.elc:              pel--base.elc pel--options.elc pel-ccp.elc pel-indent.elc pel-modes.elc
pel-make.elc:             pel--base.elc pel-syntax.elc
pel-man.elc:              pel--base.elc
pel-mark.elc:             pel--base.elc
pel-modeline.elc:         pel--base.elc
pel-modes.elc:            pel--base.elc pel--options.elc pel-indent.elc
pel-navigate.elc:         pel--base.elc pel-scroll.elc
pel-nim.elc:              pel--base.elc pel--options.elc pel-ccp.elc pel-indent.elc pel-modes.elc
pel-numkpad.elc:          pel--base.elc pel-scroll.elc pel-ccp.elc pel-navigate.elc
pel-open.elc:             pel--base.elc pel--options.elc pel-prompt.elc pel-ido.elc pel-ffind.elc pel-rst.elc pel-file.elc
pel-org.elc:              pel--base.elc pel--keys-macros.elc
pel-outline.elc:          pel--base.elc
pel-package.elc:          pel--base.elc pel--options.elc pel-navigate.elc pel-elpa.elc
pel-pathmng.elc:          pel--base.elc pel-window.elc
pel-perl.elc:             pel--base.elc pel--options.elc pel-ccp.elc pel-ffind.elc pel-file.elc
pel-pike.elc:             pel--base.elc pel--options.elc pel-ccp.elc
pel-plantuml.elc:         pel--base.elc
pel-pp.elc:               pel--base.elc
pel-prompt.elc:           pel--base.elc pel--options.elc pel-text-transform.elc
pel-python.elc:           pel--base.elc pel--options.elc pel-ccp.elc
pel-read.elc:             pel-navigate.elc
pel-register.elc:         pel--base.elc
pel-rst.elc:              pel--base.elc pel--options.elc pel-whitespace.elc pel-ccp.elc pel--macros.elc pel-bookmark.elc pel-file.elc
pel-ruby.elc:             pel--base.elc pel--options.elc pel-ccp.elc pel-indent.elc pel-modes.elc
pel-rust.elc:             pel--base.elc pel--options.elc pel-indent.elc pel-modes.elc
pel-server.elc:           pel--options.elc
pel-session.elc:          pel--base.elc pel--options.elc pel-prompt.elc
pel-scheme.elc:           pel--base.elc pel-comint.elc pel-window.elc
pel-screen.elc:           pel--options.elc pel-whitespace.elc
pel-scroll.elc:           pel-window.elc
pel-search-regexp.elc:    pel--options.elc
pel-search.elc:           pel--base.elc pel--options.elc pel--macros.elc pel-prompt.elc pel-read.elc pel-search-regexp.elc pel-text-transform.elc pel-window.elc pel--syntax-macros.elc
pel-seed7.elc:            pel--base.elc pel--options.elc pel-ccp.elc
pel-seq.elc:              pel--install.elc
pel-setup-27.elc:         pel--options.elc pel-elpa.elc pel-setup-base.elc
pel-setup-base.elc:       pel--base.elc pel--options.elc pel-ccp.elc pel-custom.elc pel-elpa.elc pel-package.elc
pel-setup.elc:            pel--base.elc pel--options.elc pel-custom.elc pel-list.elc pel-package.elc pel-elpa.elc pel-setup-base.elc pel-setup-27.elc
pel-sh.elc:               pel--base.elc
pel-shell.elc:            pel--options.elc
pel-shen.elc:             pel--options.elc pel-elpa.elc
pel-skels-c.elc:          pel--base.elc pel--options.elc pel--macros.elc pel-prompt.elc pel-list.elc pel-skels.elc pel-tempo.elc pel-text-insert.elc pel-uuid.elc
pel-skels-clisp.elc:      pel--options.elc pel-text-insert.elc pel-prompt.elc pel-tempo.elc pel-skels.elc
pel-skels-cpp.elc:        pel--base.elc pel--options.elc pel-prompt.elc pel-text-insert.elc pel-uuid.elc pel-tempo.elc pel-skels.elc pel-skels-c.elc
pel-skels-elisp.elc:      pel--base.elc pel--options.elc pel-prompt.elc pel-skels.elc pel-tempo.elc pel-text-insert.elc
pel-skels-erlang.elc:     pel--base.elc pel--options.elc pel--macros.elc pel-list.elc pel-tempo.elc pel-prompt.elc pel-skels.elc
pel-skels-generic.elc:    pel--base.elc pel--options.elc pel--macros.elc pel-prompt.elc pel-skels.elc pel-tempo.elc pel-text-insert-base.elc
pel-skels-rst.elc:        pel-prompt.elc pel-skels.elc pel-tempo.elc pel-text-insert.elc
pel-skels.elc:            pel--base.elc pel--options.elc pel-prompt.elc
pel-smartparens.elc:      pel--base.elc pel-syntax.elc
pel-speedbar.elc:         pel--base.elc pel--macros.elc pel--options.elc
pel-spell.elc:            pel--base.elc pel--macros.elc pel--options.elc pel-prompt.elc pel--process.elc
pel-syntax.elc:           pel--base.elc pel--options.elc pel--syntax-macros.elc pel--macros.elc
pel-tcl.elc:              pel--base.elc pel--options.elc pel-ccp.elc pel-indent.elc pel-modes.elc
pel-tempo.elc:            pel--keys-macros.elc pel-prompt.elc
pel-text-insert.elc:      pel--base.elc pel--macros.elc pel-window.elc pel--syntax-macros.elc pel-text-insert-base.elc
pel-text-insert-base.elc: pel--base.elc pel--macros.elc
pel-text-transform.elc:   pel--base.elc pel--options.elc
pel-time.elc:             pel--base.elc
pel-timestamp.elc:        pel--base.elc pel--options.elc
pel-treesit.elc:          pel--base.elc pel--keys-macros.elc pel-prompt.elc
pel-undo.elc:             pel--options.elc
pel-v.elc:                pel--base.elc pel--options.elc pel-indent.elc pel-modes.elc
pel-vc.elc:               pel--options.elc
pel-vcs.elc:              pel--base.elc pel-filedir.elc pel-prompt.elc
pel-whitespace.elc:       pel--base.elc pel--options.elc
pel-window.elc:           pel--base.elc pel--options.elc pel-prompt.elc
pel-xr.elc:               pel--base.elc pel-read.elc
pel-xref.elc:             pel--base.elc pel--install.elc pel--options.elc pel-prompt.elc pel-read.elc pel-text-transform.elc pel-pathmng.elc
pel-yang.elc:             pel--base.elc
pel-zig.elc:              pel--base.elc pel--options.elc pel-indent.elc pel-modes.elc
pel__hydra.elc:           pel--base.elc pel--options.elc pel--keys-macros.elc pel-buffer.elc pel-frame-control.elc pel-hideshow.elc pel-pp.elc pel-scroll.elc pel-window.elc
# Note that pel__hydra.el is byte-compiled by the code of pel_keys.el
# when pel_keys is loading. Therefore, if pel__hydra.el is modified
# then pel_keys.el must also be built.  The pel_keys.elc therefore
# depend on the source of pel__hydra: pel__hydra.el , *not* its .elc file!
# The | pel-top ensures tests always complete before pel_keys.elc compiles,
# without affecting timestamp-based staleness checks.
# This ensures tests are all done before pel_keys.elc is built in parallel builds.
pel_keys.elc:             pel_keys.el pel__hydra.el $(ELC_FILES)

TEST_CC_FILES := test/test-files/test-c.c \
                 test/test-files/test-c.h \
                 test/test-files/test-cpp.h  \
                 test/test-files/test-cpp-2.h  \
                 test/test-files/test-objective-c.h \
                 test/test-files/test-objective-c-2.h \
                 test/test-files/test-objective-c-3.h \
                 test/test-files/test-objective-c.m

# Test code dependency:
test/pel--base-test.el.test-passed:             pel--base.elc pel--options.elc
test/pel--macros-test.el.test-passed:           pel--macros.elc
test/pel--indent-test.el.test-passed:           pel--indent.elc
test/pel--install-test.el.test-passed:          pel--install.elc
test/pel--syntax-macros-test.el.test-passed:    pel--syntax-macros.elc
test/pel-abbrev-test.el.test-passed:            pel-abbrev.elc pel--base.elc
test/pel-align-test.el.test-passed:             pel-align.elc
test/pel-as-test.el.test-passed:                pel-as.elc
test/pel-autocomplete-test.el.test-passed:      pel-autocomplete.elc
test/pel-buffer-file-name-test.el.test-passed:  pel-c3.elc pel-ffind.elc pel-org.elc pel-uuid.elc
test/pel-c-utils-test.el.test-passed:           pel-c-utils.elc
test/pel-c-comment-test.el.test-passed:         pel-c-comment.elc
test/pel-c-preproc-test.el.test-passed:         pel-c-preproc.elc
test/pel-cc-navigate-test.el.test-passed:       pel-cc-navigate.elc
test/pel-cc-test.el.test-passed:                pel--options.elc pel-cc.elc $(TEST_CC_FILES)
test/pel-ccp-test.el.test-passed:               pel-ccp.elc
test/pel-comment-adorn-test.el.test-passed:     pel-comment-adorn.elc
test/pel-dtreplace-test.el.test-passed:         pel-dtreplace.elc
test/pel-elcode-test.el.test-passed:            pel-elcode.elc pel--base.elc
test/pel-elisp-eval-test.el.test-passed:        pel-elisp-eval.elc pel-ert.elc
test/pel-elpa-test.el.test-passed:              pel-elpa.elc pel-filedir.elc
test/pel-erlang-activation-test.el.test-passed: pel--install.elc pel_keys.elc
test/pel-erlang-test.el.test-passed:            pel-erlang.elc pel-ert.elc
test/pel-ert-test.el.test-passed:               pel-ert.elc
test/pel-fast-startup-init-test.el.test-passed: pel-setup.elc
test/pel-ffind-inpath-test.el.test-passed:      pel-ffind-inpath.elc
test/pel-ffind-test.el.test-passed:             pel-ffind.elc
test/pel-ffind-project-rootdir-test.el.test-passed: pel-ffind.elc pel--options.elc
test/pel-file-test.el.test-passed:              pel-file.elc pel-ert.elc
test/pel-file-open-test.el.test-passed:         pel-file.elc
test/pel-fill-test.el.test-passed:              pel-fill.elc pel--base.elc
test/pel-filedir-test.el.test-passed:           pel-filedir.elc pel--base.elc
test/pel-fs-test.el.test-passed:                pel-fs.elc
test/pel-hash-test.el.test-passed:              pel-hash.elc
test/pel-hex-test.el.test-passed:               pel-hex.elc
test/pel-highlight-test.el.test-passed:         pel-highlight.elc
test/pel-list-test.el.test-passed:              pel-list.elc
test/pel-mark-test.el.test-passed:              pel-mark.elc pel--base.elc
test/pel-open-test.el.test-passed:              pel--base.elc pel-open.elc
test/pel-org-test.el.test-passed:               pel-org.elc
test/pel-package-test.el.test-passed:           pel-package.elc pel--base.elc pel--options.elc
test/pel-prompt-test.el.test-passed:            pel-prompt.elc
test/pel-read-test.el.test-passed:              pel-read.elc
test/pel-rst-test.el.test-passed:               pel-rst.elc pel--base.elc doc/pel-manual.rst
test/pel-seq-test.el.test-passed:               pel-seq.elc
test/pel-skel-c-test.el.test-passed:            pel--options.elc
test/pel-skel-clisp-test.el.test-passed:        pel--options.elc
test/pel-skel-erlang-test.el.test-passed:       pel--options.elc
test/pel-skel-rst-test.el.test-passed:          pel--options.elc
test/pel-skels-elisp-test.el.test-passed:       pel--options.elc
test/pel-skels-generic-test.el.test-passed:     pel--options.elc
test/pel-text-insert-test.el.test-passed:       pel-text-insert.elc
test/pel-syntax-test.el.test-passed:            pel-syntax.elc
test/pel-text-transform-test.el.test-passed:    pel-text-transform.elc
test/pel-timestamp-test.el.test-passed:         pel-timestamp.elc pel--base.elc

# When Emacs does not support native compilation, skip the pel-comp-test
ifeq ($(EMACS_NATIVE_COMP_AVAILABLE), yes)
test/pel-comp-test.el.test-passed:              pel-comp.elc
else
test/pel-comp-test.el.test-passed: test/pel-comp-test.el pel-comp.elc
	@printf "  SKIP  test/pel-comp-test.el (native compilation not available in this Emacs)\n"
	@touch $@
endif

# -----------------------------------------------------------------------------
# RULES:  to byte-compile the Emacs-Lisp source code files

# Byte-compile all PEL files in a bare-bones Emacs (emacs -Q), one file at
# a time.  Byte-compile all files except pel_keys.el, which is the key
# bindings with use-package forms.
# Compiling pel_keys.el would cause installation of external packages.

# Single .el file byte-compile to .elc rule
.SUFFIXES: .el .elc

ifeq ($(EMACS_NATIVE_COMP_AVAILABLE), yes)
.el.elc:
	$(EMACS) -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<
	$(EMACS) -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' -f batch-native-compile $<
else
.el.elc:
	$(EMACS) -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<
endif

# Target to byte-compile all Emacs Lisp files inside one Emacs Session.
# Compile all without any init configuration.
# Compile pel_keys.el last, *with* init.el so it can find the external packages.
# Note that pel_keys.el is a *canned* init.el that is byte-compiled to increase
# its speed as much as possible and also checking as much as possible.
#
# The compilation order is:
# - Byte compile all PEL files identified by $(EL_FILES) : this excludes pel_keys.el and pel.el
# - While doing this, run the ERT test as soon as the required PEL files are byte compiled.
# - When all EL_FILES are byte compiled and the ERT tests have run and succeeded, then:
#   - byte compile pel_keys.el
#   - byte compile pel.el
.PHONY:	pel

pel: build/.check-init-stamp $(ELC_FILES) pel_keys.elc

pel.elc: pel.el pel_keys.elc


ifeq ($(EMACS_NATIVE_COMP_AVAILABLE), yes)
bin/pel-lint-declarations.elc: bin/pel-lint-declarations.el pel-elcode.elc
	$(EMACS) -Q --batch -L . -L bin \
	         --eval '(setq byte-compile-error-on-warn t)' \
	         -l pel-elcode \
	         -f batch-byte-compile $<
	$(EMACS) -Q --batch -L . -L bin \
	         --eval '(setq byte-compile-error-on-warn t)' \
	         -l pel-elcode \
	         -f batch-native-compile $<
else
bin/pel-lint-declarations.elc: bin/pel-lint-declarations.el pel-elcode.elc
	$(EMACS) -Q --batch -L . -L bin \
	         --eval '(setq byte-compile-error-on-warn t)' \
	         -l pel-elcode \
	         -f batch-byte-compile $<
endif

# Pattern rule: byte-compile (and native-compile when available) scripts in bin/.
# -L bin is added so that (provide 'pel-lint) / (require 'pel-lint) resolve
# correctly during compilation.
ifeq ($(EMACS_NATIVE_COMP_AVAILABLE), yes)
bin/%.elc: bin/%.el
	$(EMACS) -Q --batch -L . -L bin \
	         --eval '(setq byte-compile-error-on-warn t)' \
	         -f batch-byte-compile $<
	$(EMACS) -Q --batch -L . -L bin \
	         --eval '(setq byte-compile-error-on-warn t)' \
	         -f batch-native-compile $<
else
bin/%.elc: bin/%.el
	$(EMACS) -Q --batch -L . -L bin \
	         --eval '(setq byte-compile-error-on-warn t)' \
	         -f batch-byte-compile $<
endif

# compile-bin: convenience target to compile all bin/ utility scripts.
.PHONY: compile-bin
compile-bin: $(BIN_ELC_FILES)

# ----------------------------------------------------------------------------
# RULES: to execute ERT tests

#  Pattern Rule: How to create a .el.test-passed file from a .el file
test/pel-%-test.el.test-passed: test/pel-%-test.el $(ERT_TEST_DEP)
	$(ERT_TEST_CMD) $<


.PHONY:	test clean-test

test:	build/.check-init-stamp $(ALL_TEST_PASSED)

# The rm -f option prevents complaints from rm when the file is not present.
clean-test:
	-rm -f test/*.test-passed

# ----------------------------------------------------------------------------
# stats: display PEL package statistics

.PHONY:	stats

# In PEL fast-startup mode 'emacs-startup-hook' never fires in
# --batch, so package-initialize is never called and individual
# packages (e.g. flycheck) are not on load-path.
# To prevent an Emacs crash and allow this test while also preventing
# pel-locate-elpa from detecting and reporting an invalid PEL state:
# - issue an Emacs command with the EMACS_TEST_VERBOSE environment variable set
#   to prevent pel-locate-elpa from reporting an inconsistency in PEL environment
#   by letting it know that a test is underway.
#   - Note that in normal mode, the variable is not set to allow pel-locate-elpa
#     to perform the check; in normal mode `make stats` does not modify the
#     environment so the pel-locate-elpa check is valid.
# - inject an --eval BEFORE -l init.el that loads 'package',
#   temporarily points package-user-dir at elpa-reduced (as fast
#   startup uses), and calls package-initialize.

stats:
ifeq ($(PEL_FAST_STARTUP),yes)
	@EMACS_TEST_VERBOSE=0 $(EMACS) --batch -L . \
	  --eval "(progn \
	            (require (quote package)) \
	            (setq package-user-dir \"$(PEL_ELPA_REDUCED)\") \
	            (package-initialize))" \
	  -l "$(EMACS_INIT)" -l pel-package.el -f pel-package-info-all
	@printf "NOTE:    This almost represents what PEL uses in terms of packages in fast startup.\n"
	@printf "         There are minor differences to load-path size, loaded\n"
	@printf "         files and features due to the way Emacs is started for\n"
	@printf "         this test.\n"
	@printf "         The Emacs init-time shown here does not represent the fast startup time,\n"
	@printf "         it's the batch mode startup with differences in package initialization.\n"
	@printf "    -->  To see what Emacs really uses in fast startup mode, and its real startup time,\n"
	@printf "         execute the pel-package-info command inside Emacs.\n"

else
	@$(EMACS) --batch -L . \
	  -l "$(EMACS_INIT)" -l pel-package.el -f pel-package-info-all
	@printf "NOTE:    The Emacs init-time shown here is the Emacs batch mode\n"
	@printf "         start time, much faster than the interactive start-up time.\n"
	@printf "     --> To see what Emacs really uses in normal mode,\n"
	@printf "         execute the pel-package-info command inside Emacs.\n"
endif

# ----------------------------------------------------------------------------
# Startup time measurement
# ------------------------

.PHONY:	timeit
timeit:
	@printf "***** Running Emacs startup time measurement tests\n"
	@printf "** Report Configuration settings.\n"
	$(EMACS) --batch -L . -l $(EMACS_INIT) -l pel-package.el -f pel-package-info-message
	@printf "\n"
	@printf "** Time measurement:\n"
	time -p $(EMACS) -nw -Q -e kill-emacs
	time -p $(EMACS) -nw -q -e kill-emacs
	time -p $(EMACS) -nw -e kill-emacs

# ----------------------------------------------------------------------------
# Target to control file linting with the elisp-lint package.
# This requires access to a load-path that can find elisp-lint as well
# as all the tools it uses and all packages used by PEL.
# This is why the Emacs init file is loaded.
.PHONY: lint validate-key-prefixes validate-declarations

validate-key-prefixes:  bin/pel-lint.elc
	$(EMACS) -Q --batch -l bin/pel-lint.el --eval "(pel-lint-main)"

validate-declarations: pel-elcode.elc bin/pel-lint-declarations.elc
	$(EMACS) -Q --batch -L . -l bin/pel-lint-declarations.el --eval "(pel-lint-declarations-main)"

lint: validate-key-prefixes

lint-strict: lint
	$(EMACS) -Q --batch -L . -l $(EMACS_INIT) -l elisp-lint.el -f elisp-lint-files-batch \
			 --no-package-format --no-package-lint --no-fill-column $(EL_FILES) pel_keys.el
	$(EMACS) -Q --batch -L . -l $(EMACS_INIT) -l elisp-lint.el -f elisp-lint-files-batch \
			 --no-package-lint --no-fill-column pel.el

# ----------------------------------------------------------------------------
# Implementations Benchmarks
# --------------------------

# Direct dependencies of the benchmark suite.
benchmark/pel-b-basic.elc: pel--base.elc pel-benchmark-macros.elc

.PHONY: benchmark

benchmark: benchmark/pel-b-basic.elc
	$(EMACS) -Q --batch -L . -L benchmark \
	  --eval "(require 'pel-b-basic)" \
	  -f pel-b-basic-run

# ----------------------------------------------------------------------------
# Tools : lses written in C
# -------------------------
#
# The c/lses/lses.c file is a single file C program.
# It can be compiled and linked by GNU Make by issuing the command `make lses`
# from within its directory; that's a feature of GNU Make.

LSES_SUBDIR = c/lses

.PHONY:	c-lses

c-lses:
	$(MAKE) -C "$(LSES_SUBDIR)" lses

# ----------------------------------------------------------------------------
# Tools : org-agenda-lock written in C
# ------------------------------------
#
# The c/org-agenda-lock/org-agenda-lock.c file is a single file C program.
# It can be compiled and linked by GNU Make by issuing the command `make
# org-agenda-lock` from within its directory; that's a feature of GNU Make.

ORG-AGENDA-LOCK_SUBDIR = c/org-agenda-lock

.PHONY:	c-org-agenda-lock

c-org-agenda-lock:
	$(MAKE) -C "$(ORG-AGENDA-LOCK_SUBDIR)" org-agenda-lock

# ----------------------------------------------------------------------------
# Install Emacs launcher scripts
# ------------------------------
#
# - Create symlinks in ~/bin to the PEL scripts e, ge, ec,
#   is-emacs-daemon-running and is-pel-in-fast-startup.
# - Build lses from C source and create a symlink to the compiled executable.


.PHONY:	install-launchers

install-launchers:
	bin/setup/install-emacs-launcher-scripts.sh

# -----------------------------------------------------------------------------
# Dependency rule to create the directory used for creating a Tar file and
# copy files into proper locations inside that directory tree.

.PHONY: a-copy
a-copy: $(OUT_DIR) \
	$(DEST_DIR) \
	$(TARGET_SOURCE_FILES)

# -----------------------------------------------------------------------------
# Distribution tar package file creation rule

.PHONY:	pkg local-pkg

# * Implementation Note:
#   * on macOS: tar may include several files that have names that start with "./._".
#
#    According to https://unix.stackexchange.com/questions/282055/a-lot-of-files-inside-a-tar
#    and https://unix.stackexchange.com/questions/9665/create-tar-archive-of-a-directory-except-for-hidden-files
#    there is two ways to prevent inclusion of these hidden files in macOS:
#    - 1) use the --disable-copyfile tar option, available in later versions of macOS tar
#    - 2) set the environment variable COPYFILE_DISABLE=1 for when tar is run (via a target export)
#    Apparently it's also possible to build the tar file while no Finder is opened for the
#    directories that contain the files that tar includes.  I find this last method dangerous
#    since I don't know how to easily detect if Finder is opened on the particular directories.
#    So I tested method 1 and 2 while Finder was opened on the directory.  And it worked.
#    I selected option 2, since it is compatible with older versions of macOS tar and is also
#    likely not going to affect tar running on other OS.

# Note: Remove the TMP_DIR tree after creating the tarball file,
#       as it's no longer needed.  If we leave it there Emacs will include
#       these files in a ELisp cross reference search.
#       The rm -f option prevents complaints from rm when the file is not present.
pkg:  all a-copy
	@printf "***** Create the PEL package TAR file\n"
	-rm -f $(OUT_DIR)/$(PEL_TAR_FILE)
	COPYFILE_DISABLE=1  tar -C $(TMP_DIR) -cvf $(OUT_DIR)/$(PEL_TAR_FILE) pel-$(PEL_VERSION)/
	-rm -rf $(TMP_DIR)
	ls -l $(OUT_DIR)/$(PEL_TAR_FILE)

# Target local-pkg

local-pkg: pkg mypelpa

# -----------------------------------------------------------------------------
# Installation of package Tar inside the local package archive

# The command will only succeed if the version of the new PEL package has a
# version newer than the version already inside the archive.
# If you want to replace the package with the same version you have to edit
# archive-contents file and remove the entry for PEL inside it.

mypelpa: $(PELPA_DIR)
	$(EMACS) --batch -L . -l $(EMACS_INIT) -l install-pel.el -f upload-pel-to-local-archive

# -----------------------------------------------------------------------------
# Cleanup rules

# Remove the tar file from the local Emacs archive, without complaining
# if it is not present.
# The rm -f option prevents complaints from rm when the file is not present.

.PHONY: clean-tar clean-mypelpa clean clean-build

clean-tar:
	-rm -f $(OUT_DIR)/$(PEL_TAR_FILE)

clean-mypelpa:
	-rm -rf $(PELPA_DIR)

clean: clean-tar clean-mypelpa clean-test
	-rm *.elc
	-rm -f $(BIN_ELC_FILES)
	-rm -rf $(OUT_DIR)
	-rm -rf $(TMP_DIR)
	-rm -f build/.check-init-stamp
	-rm -f build/.compile-user-init-stamp

clean-build: clean all

# ----------------------------------------------------------------------------
# Byte-Compile all el files after an update of emacs

.PHONY: build-after-emacs-update

build-after-emacs-update: clean all
	@printf "\n******************************************************************\n"
	@printf "**** Recompiling all .el file\n"
	@printf "* Emacs init:\n"
	$(EMACS) -Q --batch -f batch-byte-compile $(EMACS_INIT)
	@printf "\n******************************************************************\n"
	@printf "* Emacs package files:\n"
	$(EMACS) -Q --batch -L . -l $(EMACS_INIT) -f package-recompile-all
	@printf "\n******************************************************************\n"
	@printf "* PEL utils files:\n"
	$(EMACS) -Q --batch -L . -l $(EMACS_INIT) -f pel-rebuild-utils

# -----------------------------------------------------------------------------
