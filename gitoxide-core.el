;;; gitoxide-core.el --- Raw bindings to the gitoxide dynamic module -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; Author: Daniel Nagy <https://github.com/nagy>
;; Maintainer: Daniel Nagy <danielnagy@posteo.de>
;; URL: https://github.com/nagy/emacs-gitoxide
;; SPDX-License-Identifier: AGPL-3.0-or-later
;;
;; This file is NOT part of GNU Emacs.
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Loads the compiled gitoxide dynamic module and exposes its
;; `gitoxide-core-*' functions to Lisp.  The `gitoxide' package builds the
;; `cl-defstruct' types and the `map.el' and `seq.el' methods on top of
;; these raw bindings.
;;
;; The module is built by the project's Nix flake:
;;
;;     nix build .#gitoxide-module
;;
;; The installed package carries that store path.  When hacking on the
;; Rust side, point `gitoxide-core-module-file' or GITOXIDE_MODULE_FILE at
;; a fresh build.

;;; Code:

(defgroup gitoxide nil
  "Read git repositories through gitoxide."
  :group 'tools
  :prefix "gitoxide-")

(defcustom gitoxide-core-module-file "@GITOXIDE_MODULE@"
  "File name of the compiled gitoxide dynamic module.
The installed package sets this to the module built by its flake.  The
GITOXIDE_MODULE_FILE environment variable takes precedence, which is the
convenient way to run an uninstalled module while hacking on the Rust side."
  :type '(choice (const :tag "Locate automatically" nil) file)
  :group 'gitoxide)

(defun gitoxide-core--locate-module ()
  "Return the dynamic module file to load, or nil when none is configured."
  (or (let ((from-env (getenv "GITOXIDE_MODULE_FILE")))
        (and from-env (not (string-empty-p from-env)) from-env))
      (and (stringp gitoxide-core-module-file)
           (not (string-empty-p gitoxide-core-module-file))
           (not (string-prefix-p "@" gitoxide-core-module-file))
           gitoxide-core-module-file)
      (locate-file "libgitoxide_module.so" load-path)
      (when-let* ((library (locate-library "gitoxide-core"))
                  (directory (file-name-directory library)))
        (let ((debug (expand-file-name "target/debug/libgitoxide_module.so" directory))
              (release (expand-file-name "target/release/libgitoxide_module.so" directory)))
          (or (and (file-exists-p debug) debug)
              (and (file-exists-p release) release))))))

(defun gitoxide-core--ensure-module ()
  "Load the gitoxide dynamic module unless it is already loaded."
  (unless (featurep 'gitoxide-core-module)
    (let ((file (gitoxide-core--locate-module)))
      (unless (and file (file-exists-p file))
        (error "Gitoxide dynamic module not found: %s"
               (or file "no path configured")))
      (module-load (expand-file-name file)))))

(gitoxide-core--ensure-module)

(provide 'gitoxide-core)
;;; gitoxide-core.el ends here
