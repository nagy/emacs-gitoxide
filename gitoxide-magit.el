;;; gitoxide-magit.el --- Use gitoxide for read-only Magit Git calls -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; Author: Daniel Nagy <https://github.com/nagy>
;; Maintainer: Daniel Nagy <danielnagy@posteo.de>
;; URL: https://github.com/nagy/emacs-gitoxide
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

;; An optional global minor mode that intercepts selected synchronous
;; read-only Git calls made by Magit and serves them through the gitoxide
;; dynamic module.  Unsupported calls and all failures fall back to the
;; original `magit-process-git' implementation.

;;; Code:

(require 'cl-lib)
(require 'gitoxide)

(declare-function gitoxide-core-log "ext:gitoxide-core"
                  (repo format rev max-count no-walk decorate-full use-mailmap))
(declare-function gitoxide-core-short-id "ext:gitoxide-core" (repo spec))
(declare-function gitoxide-core-try-rev-parse "ext:gitoxide-core" (repo spec))
(declare-function gitoxide-core-config-list "ext:gitoxide-core"
                  (repo overrides))
(declare-function gitoxide-core-config-get-all-scoped "ext:gitoxide-core"
                  (repo key scope overrides))
(declare-function gitoxide-core-config-get-bool "ext:gitoxide-core"
                  (repo key scope overrides))
(declare-function gitoxide-core-symbolic-ref "ext:gitoxide-core"
                  (repo ref))
(declare-function gitoxide-core-rev-parse-verify-ref "ext:gitoxide-core"
                  (repo spec abbrev))
(declare-function gitoxide-core-merge-base-is-ancestor "ext:gitoxide-core"
                  (repo ancestor descendant))
(declare-function gitoxide-core-ls-files-error-unmatch "ext:gitoxide-core"
                  (repo path cwd))
(declare-function gitoxide-core-describe-long-tags "ext:gitoxide-core"
                  (repo rev))
(declare-function gitoxide-core-worktree-list-porcelain "ext:gitoxide-core"
                  (repo))
(declare-function gitoxide-core-reflog-stash "ext:gitoxide-core"
                  (repo))
(declare-function gitoxide-core-describe-contains "ext:gitoxide-core"
                  (repo rev))
(declare-function gitoxide-core-name-rev "ext:gitoxide-core"
                  (repo rev refs anchored))
(declare-function gitoxide-core-branch-related "ext:gitoxide-core"
                  (repo relation rev))
(declare-function gitoxide-core-repository-state-token "ext:gitoxide-core"
                  (repo))
(declare-function gitoxide-core-repository-reload "ext:gitoxide-core" (repo))
(declare-function gitoxide-repository-bare "gitoxide" (repository))
(declare-function magit-process-git "magit-process"
                  (destination &rest args))
(declare-function magit-process-git-arguments "magit-git" (args &optional async))
(declare-function magit--process-coding-system "magit-process" nil)

(defgroup gitoxide-magit nil
  "Use gitoxide for selected read-only Magit Git calls."
  :group 'gitoxide
  :prefix "gitoxide-magit-")

(defcustom gitoxide-magit-cache-size 256
  "Maximum number of memoized command results.
Set to 0 to disable command memoization."
  :type 'natnum
  :group 'gitoxide-magit)

(defvar gitoxide-magit--repositories (make-hash-table :test 'equal)
  "Cache of module repository handles keyed by directory.")

(defvar gitoxide-magit--command-cache (make-hash-table :test 'equal)
  "Memoized successful command results keyed by dependencies.")

(defvar gitoxide-magit--cache-order nil
  "Insertion order of keys in `gitoxide-magit--command-cache'.")

(defvar gitoxide-magit--cache-hits 0
  "Number of command cache hits.")

(defvar gitoxide-magit--cache-misses 0
  "Number of command cache misses.")

(defvar gitoxide-magit--refresh-tokens (make-hash-table :test 'eq :weakness 'key)
  "State tokens memoized per Magit refresh cache object.")

(defvar gitoxide-magit--prepared-refreshes (make-hash-table :test 'eq :weakness 'key)
  "Repositories already reloaded for a Magit refresh cache object.")

(defconst gitoxide-magit--unsafe-environment-variables
  '("GIT_DIR"
    "GIT_WORK_TREE"
    "GIT_COMMON_DIR"
    "GIT_INDEX_FILE"
    "GIT_OBJECT_DIRECTORY"
    "GIT_ALTERNATE_OBJECT_DIRECTORIES"
    "GIT_NAMESPACE"
    "GIT_CEILING_DIRECTORIES"
    "GIT_DISCOVERY_ACROSS_FILESYSTEM"
    "GIT_CONFIG"
    "GIT_CONFIG_PARAMETERS"
    "GIT_SHALLOW_FILE"
    "GIT_REPLACE_REF_BASE"
    "GIT_NO_REPLACE_OBJECTS")
  "Environment variables that can change Git discovery or config.")

(defvar gitoxide-magit--reload-repository nil
  "Non-nil when the next cached repository lookup must reload its handle.")

(defvar gitoxide-magit-mode)

(defconst gitoxide-magit--safe-config-overrides
  '((core.preloadindex . "true")
    (log.showsignature . "false")
    (color.ui . "false")
    (color.diff . "false")
    (diff.noprefix . "false")
    (i18n.logoutputencoding . "UTF-8"))
  "Command-line config overrides known not to change read output.")

(defun gitoxide-magit--known-overrides-p (overrides)
  "Return non-nil when OVERRIDES are harmless known config values."
  (cl-every
   (lambda (override)
     (if (string-match "\\`\\([^=]+\\)=\\(.*\\)\\'" override)
         (let ((key (downcase (match-string 1 override)))
               (value (match-string 2 override)))
           (equal (cdr (assoc (intern key) gitoxide-magit--safe-config-overrides))
                  value))
       nil))
   overrides))

(defun gitoxide-magit--split-global-arguments (args)
  "Split global ARGS into (COMMAND REST OVERRIDES), or nil."
  (let ((rest args)
        (overrides nil)
        (ok t))
    (while (and rest ok (string-prefix-p "-" (car rest)))
      (pcase (car rest)
        ((or "--no-pager" "--literal-pathspecs")
         (setq rest (cdr rest)))
        ("-c"
         (let ((value (cadr rest)))
           (if (and (stringp value) (string-match-p "=" value))
               (setq overrides (cons value overrides)
                     rest (cddr rest))
             (setq ok nil))))
        (_ (setq ok nil))))
    (when (and ok rest)
      (list (car rest) (cdr rest) (nreverse overrides)))))

(defun gitoxide-magit--environment-entry-key (entry)
  "Return ENTRY's environment variable name."
  (if (string-match "\\`\\([^=]+\\)=" entry)
      (match-string 1 entry)
    entry))

(defun gitoxide-magit--unsafe-environment-p ()
  "Return non-nil when the process environment could change Git output."
  (or (cl-some
       (lambda (entry)
         (member (gitoxide-magit--environment-entry-key entry)
                 gitoxide-magit--unsafe-environment-variables))
       process-environment)
      (and (boundp 'magit-git-environment)
           (cl-some
            (lambda (entry)
              (not (equal (gitoxide-magit--environment-entry-key entry)
                          "INSIDE_EMACS")))
            magit-git-environment))))

(defun gitoxide-magit-clear-cache ()
  "Clear memoized command results and reset cache statistics."
  (interactive)
  (clrhash gitoxide-magit--command-cache)
  (setq gitoxide-magit--cache-order nil
        gitoxide-magit--cache-hits 0
        gitoxide-magit--cache-misses 0)
  (clrhash gitoxide-magit--refresh-tokens)
  (clrhash gitoxide-magit--prepared-refreshes))

(defun gitoxide-magit--cache-trim ()
  "Trim the command cache to `gitoxide-magit-cache-size'."
  (if (<= gitoxide-magit-cache-size 0)
      (progn
        (clrhash gitoxide-magit--command-cache)
        (setq gitoxide-magit--cache-order nil))
    (while (and (> (hash-table-count gitoxide-magit--command-cache)
                   gitoxide-magit-cache-size)
                (car gitoxide-magit--cache-order))
      (remhash (car gitoxide-magit--cache-order)
               gitoxide-magit--command-cache)
      (setq gitoxide-magit--cache-order
            (cdr gitoxide-magit--cache-order)))))

(defun gitoxide-magit-cache-stats ()
  "Return a plist describing the command cache."
  (list :entries (hash-table-count gitoxide-magit--command-cache)
        :limit gitoxide-magit-cache-size
        :hits gitoxide-magit--cache-hits
        :misses gitoxide-magit--cache-misses))

(defun gitoxide-magit--cache-get (key)
  "Return the cached result for KEY, or nil."
  (gitoxide-magit--cache-trim)
  (when (> gitoxide-magit-cache-size 0)
    (gethash key gitoxide-magit--command-cache)))

(defun gitoxide-magit--cache-put (key value)
  "Store KEY VALUE in the command cache."
  (when (> gitoxide-magit-cache-size 0)
    (unless (gethash key gitoxide-magit--command-cache)
      (while (and (>= (hash-table-count gitoxide-magit--command-cache)
                      gitoxide-magit-cache-size)
                  (car gitoxide-magit--cache-order))
        (remhash (car gitoxide-magit--cache-order)
                 gitoxide-magit--command-cache)
        (setq gitoxide-magit--cache-order
              (cdr gitoxide-magit--cache-order)))
      (setq gitoxide-magit--cache-order
            (append gitoxide-magit--cache-order (list key))))
    (puthash key value gitoxide-magit--command-cache)))

(defun gitoxide-magit--run-cached (key-function handler)
  "Run KEY-FUNCTION for a cache key, then memoize HANDLER results.
Memoize successful results and results marked trusted."
  (if (<= gitoxide-magit-cache-size 0)
      (progn
        (when (> (hash-table-count gitoxide-magit--command-cache) 0)
          (gitoxide-magit--cache-trim))
        (funcall handler))
    (let ((key (condition-case nil
                   (funcall key-function)
                 (error nil))))
      (if (not key)
          (funcall handler)
        (if-let* ((cached (gitoxide-magit--cache-get key)))
            (progn
              (cl-incf gitoxide-magit--cache-hits)
              cached)
          (cl-incf gitoxide-magit--cache-misses)
          (let ((result (funcall handler)))
            (when (and result
                       (or (and (eql (plist-get result :status) 0)
                                (string-empty-p (or (plist-get result :stderr) "")))
                           (eq (plist-get result :trusted) t)))
              (gitoxide-magit--cache-put key result))
            result))))))

(defun gitoxide-magit--uncacheable-argument-p (argument)
  "Return non-nil when ARGUMENT depends on reflogs or a pseudo ref."
  (and (stringp argument)
       (let ((case-fold-search nil))
         (or (string-match-p "@{" argument)
             (and (string-match-p "\\`[A-Z][A-Z0-9_]*\\'" argument)
                  (not (equal argument "HEAD")))))))

(defun gitoxide-magit--refresh-key ()
  "Return the current Magit refresh cache object, if any."
  (and (boundp 'magit--refresh-cache)
       (consp magit--refresh-cache)
       magit--refresh-cache))

(defun gitoxide-magit--state-token ()
  "Return the repository state token for the current refresh."
  (let* ((directory (expand-file-name default-directory))
         (refresh (gitoxide-magit--refresh-key))
         (cached (and refresh (gethash refresh gitoxide-magit--refresh-tokens))))
    (if (and cached (equal (car cached) directory))
        (cdr cached)
      (let ((token
             (gitoxide-core-repository-state-token
              (gitoxide-repository--handle (gitoxide-magit--repository)))))
        (when refresh
          (puthash refresh (cons directory token) gitoxide-magit--refresh-tokens))
        token))))

(defun gitoxide-magit--command-cache-key (effective-args)
  "Return a dependency key for EFFECTIVE-ARGS, or nil."
  (when (and (> gitoxide-magit-cache-size 0)
             (gitoxide-magit--refresh-key)
             (not (cl-some #'gitoxide-magit--uncacheable-argument-p
                           effective-args)))
    (list (expand-file-name default-directory)
          effective-args
          (gitoxide-magit--state-token))))

(defun gitoxide-magit--cache-handler (effective-args handler)
  "Return a memoizing wrapper for EFFECTIVE-ARGS and HANDLER."
  (lambda ()
    (let ((gitoxide-magit--reload-repository t))
      (gitoxide-magit--run-cached
       (lambda ()
         (gitoxide-magit--command-cache-key effective-args))
       handler))))

(defun gitoxide-magit--repository ()
  "Return a fresh `gitoxide-repository' for `default-directory'."
  (let* ((directory (expand-file-name default-directory))
         (handle (gethash directory gitoxide-magit--repositories))
         (fresh nil)
         (refresh (gitoxide-magit--refresh-key))
         (needs-reload nil))
    (unless handle
      (setq handle (gitoxide-repository--handle
                    (gitoxide-discover directory))
            fresh t)
      (puthash directory handle gitoxide-magit--repositories))
    (if refresh
        (unless (equal (gethash refresh gitoxide-magit--prepared-refreshes)
                       directory)
          (when (and (not fresh) gitoxide-magit--reload-repository)
            (setq needs-reload t))
          (when needs-reload
            (gitoxide-core-repository-reload handle))
          (puthash refresh directory gitoxide-magit--prepared-refreshes))
      (when (and (not fresh) gitoxide-magit--reload-repository)
        (gitoxide-core-repository-reload handle)))
    (when gitoxide-magit--reload-repository
      (setq gitoxide-magit--reload-repository nil))
    (gitoxide--repository-from-handle handle)))

(defun gitoxide-magit--ok (stdout)
  "Return a successful module result with STDOUT."
  (list :status 0 :stdout stdout :stderr ""))

(defun gitoxide-magit--module-result (result)
  "Convert module RESULT triple to a result plist, or nil to fall back."
  (pcase result
    (`(-1 "" "") nil)
    (`(,status ,stdout ,stderr)
     (when (and (integerp status)
                (>= status 0)
                (stringp stdout)
                (stringp stderr))
       (append (list :status status :stdout stdout :stderr stderr)
               (when (or (/= status 0)
                         (not (string-empty-p stderr)))
                 '(:trusted t)))))))

(defun gitoxide-magit--config-get-all (key scope overrides)
  "Return config --get-all output for KEY.
SCOPE is `all', `local' or `global'; OVERRIDES are command-line config values."
  (let* ((repository (gitoxide-magit--repository))
         (handle (gitoxide-repository--handle repository)))
    (gitoxide-magit--module-result
     (gitoxide-core-config-get-all-scoped
      handle key (symbol-name scope)
      (mapconcat #'identity overrides "\0")))))

(defun gitoxide-magit--config-bool (key scope overrides)
  "Return `config --bool --include KEY' result for SCOPE and OVERRIDES."
  (let* ((repository (gitoxide-magit--repository))
         (handle (gitoxide-repository--handle repository)))
    (gitoxide-magit--module-result
     (gitoxide-core-config-get-bool
      handle key (symbol-name scope)
      (mapconcat #'identity overrides "\0")))))

(defun gitoxide-magit--config-list (overrides)
  "Return `config --list -z' output for OVERRIDES."
  (gitoxide-core-config-list
   (gitoxide-repository--handle (gitoxide-magit--repository))
   (mapconcat #'identity overrides "\0")))

(defun gitoxide-magit--symbolic-ref (reference)
  "Return `symbolic-ref REFERENCE' result through the module."
  (let* ((repository (gitoxide-magit--repository))
         (handle (gitoxide-repository--handle repository)))
    (gitoxide-magit--module-result
     (gitoxide-core-symbolic-ref handle reference))))

(defun gitoxide-magit--rev-parse-verify-ref (spec abbrev)
  "Return `rev-parse --verify' ref result for SPEC.
ABBREV selects `--abbrev-ref' over `--symbolic-full-name'."
  (let* ((repository (gitoxide-magit--repository))
         (handle (gitoxide-repository--handle repository)))
    (gitoxide-magit--module-result
     (gitoxide-core-rev-parse-verify-ref handle spec abbrev))))

(defun gitoxide-magit--merge-base-is-ancestor (ancestor descendant)
  "Return `merge-base --is-ancestor ANCESTOR DESCENDANT' result, or nil."
  (let* ((repository (gitoxide-magit--repository))
         (handle (gitoxide-repository--handle repository))
         (status (gitoxide-core-merge-base-is-ancestor
                  handle ancestor descendant)))
    (when (and (integerp status) (memq status '(0 1)))
      (list :status status :stdout "" :stderr "" :trusted t))))

(defun gitoxide-magit--ls-files-error-unmatch (path)
  "Return `ls-files --error-unmatch -- PATH' result, or nil."
  (let* ((repository (gitoxide-magit--repository))
         (handle (gitoxide-repository--handle repository)))
    (gitoxide-magit--module-result
     (gitoxide-core-ls-files-error-unmatch
      handle path (expand-file-name default-directory)))))

(defun gitoxide-magit--describe-long-tags (rev)
  "Return `describe --long --tags [REV]' result, or nil."
  (let* ((repository (gitoxide-magit--repository))
         (handle (gitoxide-repository--handle repository)))
    (gitoxide-magit--module-result
     (gitoxide-core-describe-long-tags handle rev))))

(defun gitoxide-magit--worktree-list-porcelain ()
  "Return `worktree list --porcelain -z' output, or nil."
  (let* ((repository (gitoxide-magit--repository))
         (handle (gitoxide-repository--handle repository)))
    (when-let* ((output (gitoxide-core-worktree-list-porcelain handle)))
      (gitoxide-magit--ok output))))

(defun gitoxide-magit--reflog-stash ()
  "Return the Magit stash reflog output, or nil."
  (let* ((repository (gitoxide-magit--repository))
         (handle (gitoxide-repository--handle repository)))
    (when-let* ((output (gitoxide-core-reflog-stash handle)))
      (gitoxide-magit--ok output))))


(defun gitoxide-magit--workdir ()
  "Return the current repository's worktree path, or nil."
  (gitoxide-repository-workdir (gitoxide-magit--repository)))

(defun gitoxide-magit--cdup ()
  "Return `rev-parse --show-cdup' output, or nil when unsupported."
  (let* ((workdir (gitoxide-magit--workdir))
         (root (and workdir (file-name-as-directory (file-truename workdir))))
         (here (file-name-as-directory (file-truename default-directory))))
    (when (and root here (string-prefix-p root here))
      (let ((relative (substring here (length root))))
        (concat
         (mapconcat (lambda (_part) "../")
                    (split-string relative "/" t)
                    "")
         "\n")))))

(defun gitoxide-magit--rev-parse-spec (spec)
  "Return `rev-parse' output for SPEC, or nil on failure."
  (let ((repository (gitoxide-magit--repository)))
    (concat (gitoxide-repository-rev-parse repository spec) "\n")))

(defun gitoxide-magit--rev-parse-result (spec short)
  "Return a result plist for `rev-parse' SPEC, abbreviating when SHORT.
Serve unresolved revisions as trusted failures."
  (let* ((handle (gitoxide-repository--handle (gitoxide-magit--repository)))
         (oid (gitoxide-core-try-rev-parse handle spec)))
    (if oid
        (gitoxide-magit--ok
         (concat (if short (gitoxide-core-short-id handle oid) oid) "\n"))
      (list :status 128 :stdout ""
            :stderr "fatal: Needed a single revision\n" :trusted t))))

(defun gitoxide-magit--symbolic-ref-short-head ()
  "Return `symbolic-ref --short HEAD' output, or nil on failure."
  (let ((name (gitoxide-repository-head-name (gitoxide-magit--repository))))
    (when (and (stringp name) (string-prefix-p "refs/heads/" name))
      (concat (substring name (length "refs/heads/")) "\n"))))

(defun gitoxide-magit--cat-file-type (spec)
  "Return `cat-file -t' output for SPEC, or nil on failure."
  (let* ((repository (gitoxide-magit--repository))
         (oid (gitoxide-repository-rev-parse repository spec))
         (kind (gitoxide-core-object-kind
                (gitoxide-repository--handle repository) oid)))
    (when kind (concat kind "\n"))))

(defun gitoxide-magit--rev-list-parents (spec)
  "Return `rev-list -1 --parents' output for SPEC."
  (let* ((commit (gitoxide-repository-commit (gitoxide-magit--repository) spec))
         (oid (gitoxide-commit-id commit))
         (parents (gitoxide-commit-parent-ids commit)))
    (concat (mapconcat #'identity (cons oid parents) " ") "\n")))

(defun gitoxide-magit--for-each-ref-pattern-p (pattern)
  "Return non-nil when PATTERN is a supported simple ref pattern."
  (and (stringp pattern)
       (string-prefix-p "refs/" pattern)
       (not (seq-some (lambda (char) (memq char '(?* ?? ?\[ ?\\))) pattern))))

(defun gitoxide-magit--for-each-ref-match-p (name pattern)
  "Return non-nil when ref NAME matches simple PATTERN."
  (or (equal name pattern)
      (string-prefix-p
       (if (string-suffix-p "/" pattern) pattern (concat pattern "/"))
       name)))

(defun gitoxide-magit--version-digit-p (char)
  "Return non-nil when CHAR is an ASCII digit."
  (and (>= char ?0) (<= char ?9)))

(defun gitoxide-magit--version-char-class (char)
  "Return Git's version sort character class for CHAR."
  (cond ((= char ?0) 2)
        ((gitoxide-magit--version-digit-p char) 1)
        (t 0)))

(defun gitoxide-magit--version-compare (left right)
  "Compare LEFT and RIGHT like Git's `version:refname' sort."
  (let* ((left-length (length left))
         (right-length (length right))
         (left-index 1)
         (right-index 1)
         (left-char (if (< 0 left-length) (aref left 0) 0))
         (right-char (if (< 0 right-length) (aref right 0) 0))
         (state (gitoxide-magit--version-char-class left-char)))
    (while (and (= left-char right-char) (/= left-char 0))
      (setq state (aref [0 3 9 0 3 3 0 6 6 0 6 9] state)
            left-char (if (< left-index left-length)
                          (aref left left-index) 0)
            right-char (if (< right-index right-length)
                           (aref right right-index) 0)
            left-index (1+ left-index)
            right-index (1+ right-index)
            state (+ state (gitoxide-magit--version-char-class left-char))))
    (if (= left-char right-char)
        0
      (let* ((diff (- left-char right-char))
             (result
              (aref [2 2 2
                     2 3 2
                     2 2 2
                     2 -1 -1
                     1 3 3
                     1 3 3
                     2 2 2
                     2 2 2
                     2 2 2
                     2 1 1
                     -1 2 2
                     -1 2 2]
                    (+ (* state 3)
                       (gitoxide-magit--version-char-class right-char)))))
        (cond
         ((= result 2) diff)
         ((= result 3)
          (catch 'version-compare-done
            (while (and (< left-index left-length)
                        (gitoxide-magit--version-digit-p
                         (aref left left-index)))
              (setq left-index (1+ left-index))
              (unless (and (< right-index right-length)
                           (gitoxide-magit--version-digit-p
                            (aref right right-index)))
                (throw 'version-compare-done 1))
              (setq right-index (1+ right-index)))
            (if (and (< right-index right-length)
                     (gitoxide-magit--version-digit-p
                      (aref right right-index)))
                -1
              diff)))
         (t result))))))

(defun gitoxide-magit--for-each-ref-lessp (left right sort-order)
  "Return non-nil when ref name LEFT sorts before RIGHT.
SORT-ORDER is nil or a version sort direction."
  (let ((cmp (if sort-order
                 (gitoxide-magit--version-compare left right)
               (cond ((string< left right) -1)
                     ((string< right left) 1)
                     (t 0)))))
    (cond
     ((zerop cmp) (string< left right))
     ((eq sort-order 'version-desc) (> cmp 0))
     (t (< cmp 0)))))

(defun gitoxide-magit--for-each-ref-refs ()
  "Return `for-each-ref' refs as an alist of NAME and REF."
  (mapcar (lambda (ref)
            (cons (gitoxide-ref-name ref) ref))
          (seq-into (gitoxide-repository-refs
                     (gitoxide-magit--repository) "refs/")
                    'list)))

(defun gitoxide-magit--for-each-ref-truncate (items count)
  "Return ITEMS truncated to COUNT when COUNT is positive."
  (if (and (integerp count) (> count 0))
      (seq-take items count)
    items))

(defun gitoxide-magit--parse-for-each-ref-args (args)
  "Parse supported `for-each-ref' ARGS, returning a plist or nil."
  (let ((format nil)
        (seen-format nil)
        (count nil)
        (seen-count nil)
        (sort-order nil)
        (seen-sort nil)
        (pattern nil)
        (valid t))
    (dolist (arg args)
      (cond
       ((string-match "\\`--count=\\([0-9]+\\)\\'" arg)
        (if seen-count
            (setq valid nil)
          (setq seen-count t
                count (string-to-number (match-string 1 arg)))))
       ((string-prefix-p "--count=" arg)
        (setq valid nil))
       ((member arg '("--sort=version:refname"
                      "--sort=-version:refname"))
        (if seen-sort
            (setq valid nil)
          (setq seen-sort t
                sort-order (if (string-prefix-p "--sort=-" arg)
                               'version-desc
                             'version-asc))))
       ((string-prefix-p "--sort=" arg)
        (setq valid nil))
       ((string-prefix-p "--format=" arg)
        (if seen-format
            (setq valid nil)
          (setq seen-format t
                format
                (pcase arg
                  ("--format=%(refname)" 'refname)
                  ("--format=%(symref)%(refname:short)" 'symref-short)
                  (_ 'invalid)))))
       ((and (not (string-prefix-p "-" arg))
             (not pattern))
        (if (gitoxide-magit--for-each-ref-pattern-p arg)
            (setq pattern arg)
          (setq valid nil)))
       (t (setq valid nil))))
    (when (and valid pattern (not (eq format 'invalid)))
      (list :format format :pattern pattern :count count
            :sort sort-order))))

(defun gitoxide-magit--for-each-ref-refname
    (pattern &optional count sort-order)
  "Return `for-each-ref --format=%(refname)' output for PATTERN.
Limit output to COUNT refs and sort by SORT-ORDER."
  (let ((names
         (gitoxide-magit--for-each-ref-truncate
          (sort
           (seq-keep (lambda (entry)
                       (let ((name (car entry)))
                         (and (gitoxide-magit--for-each-ref-match-p
                               name pattern)
                              name)))
                     (gitoxide-magit--for-each-ref-refs))
           (lambda (left right)
             (gitoxide-magit--for-each-ref-lessp
              left right sort-order)))
          count)))
    (if names
        (concat (mapconcat #'identity names "\n") "\n")
      "")))

(defun gitoxide-magit--for-each-ref-resolve-symref (name refs seen)
  "Resolve symbolic ref NAME through REFS, or return nil when broken.
SEEN prevents following cycles."
  (unless (member name seen)
    (when-let* ((entry (assoc name refs))
                (ref (cdr entry)))
      (if-let* ((target (gitoxide-ref-symbolic-target ref)))
          (gitoxide-magit--for-each-ref-resolve-symref
           target refs (cons name seen))
        name))))

(defun gitoxide-magit--for-each-ref-default (pattern count sort-order)
  "Return default `for-each-ref' output for PATTERN limited by COUNT.
Sort by SORT-ORDER."
  (let* ((repository (gitoxide-magit--repository))
         (handle (gitoxide-repository--handle repository))
         (refs (gitoxide-magit--for-each-ref-refs))
         (entries nil))
    (dolist (entry refs)
      (let ((name (car entry))
            (ref (cdr entry)))
        (when (gitoxide-magit--for-each-ref-match-p name pattern)
          (let* ((resolved (if (gitoxide-ref-symbolic-target ref)
                               (gitoxide-magit--for-each-ref-resolve-symref
                                name refs nil)
                             name))
                 (target (and resolved (assoc resolved refs)))
                 (id (and target (gitoxide-ref-id (cdr target)))))
            (when id
              (push (cons name id) entries))))))
    (let ((entries
           (gitoxide-magit--for-each-ref-truncate
            (sort entries
                  (lambda (left right)
                    (gitoxide-magit--for-each-ref-lessp
                     (car left) (car right) sort-order)))
            count)))
      (if entries
          (concat
           (mapconcat
            (lambda (entry)
              (let* ((name (car entry))
                     (id (cdr entry))
                     (kind (gitoxide-core-object-kind handle id)))
                (concat id " " kind "\t" name)))
            entries "\n")
           "\n")
        ""))))

(defun gitoxide-magit--for-each-ref-short-candidates (name)
  "Return short-name candidates for ref NAME, most specific first."
  (let ((candidates nil))
    (when (and (string-prefix-p "refs/remotes/" name)
               (string-suffix-p "/HEAD" name))
      (let ((middle (substring name (length "refs/remotes/")
                               (- (length name) (length "/HEAD")))))
        (unless (string-empty-p middle)
          (push middle candidates))))
    (when (string-prefix-p "refs/heads/" name)
      (push (substring name (length "refs/heads/")) candidates))
    (when (string-prefix-p "refs/tags/" name)
      (push (substring name (length "refs/tags/")) candidates))
    (when (string-prefix-p "refs/remotes/" name)
      (push (substring name (length "refs/remotes/")) candidates))
    (when (string-prefix-p "refs/" name)
      (push (substring name (length "refs/")) candidates))
    (push name candidates)
    (nreverse candidates)))

(defun gitoxide-magit--for-each-ref-candidate-unique-p
    (candidate name all-names)
  "Return non-nil when CANDIDATE uniquely denotes ref NAME in ALL-NAMES."
  (let ((matches nil))
    (dolist (full (list candidate
                         (concat "refs/" candidate)
                         (concat "refs/tags/" candidate)
                         (concat "refs/heads/" candidate)
                         (concat "refs/remotes/" candidate)
                         (concat "refs/remotes/" candidate "/HEAD")))
      (when (and (gethash full all-names)
                 (not (member full matches)))
        (push full matches)))
    (equal matches (list name))))

(defun gitoxide-magit--for-each-ref-short-name (name all-names)
  "Return Git's `%(refname:short)' for NAME given ALL-NAMES."
  (or (seq-find (lambda (candidate)
                  (gitoxide-magit--for-each-ref-candidate-unique-p
                   candidate name all-names))
                (gitoxide-magit--for-each-ref-short-candidates name))
      name))

(defun gitoxide-magit--for-each-ref-symref-short
    (pattern &optional count sort-order)
  "Return `for-each-ref --format=%(symref)%(refname:short)' output for PATTERN.
Limit output to COUNT refs and sort by SORT-ORDER."
  (let* ((refs (gitoxide-magit--for-each-ref-refs))
         (all-names (make-hash-table :test 'equal)))
    (dolist (entry refs)
      (puthash (car entry) t all-names))
    (let ((entries
           (gitoxide-magit--for-each-ref-truncate
            (sort
             (seq-keep
              (lambda (entry)
                (let ((name (car entry))
                      (ref (cdr entry)))
                  (when (gitoxide-magit--for-each-ref-match-p name pattern)
                    (if (gitoxide-ref-symbolic-target ref)
                        (when-let* ((target
                                     (gitoxide-magit--for-each-ref-resolve-symref
                                      name refs nil)))
                          (cons name
                                (concat
                                 target
                                 (gitoxide-magit--for-each-ref-short-name
                                  name all-names))))
                      (cons name
                            (gitoxide-magit--for-each-ref-short-name
                             name all-names))))))
              refs)
             (lambda (left right)
               (gitoxide-magit--for-each-ref-lessp
                (car left) (car right) sort-order)))
            count)))
      (if entries
          (concat (mapconcat #'cdr entries "\n") "\n")
        ""))))

(defun gitoxide-magit--parse-log-args (args)
  "Parse supported log ARGS, returning a plist or nil."
  (let ((rest args)
        (format nil)
        (revision nil)
        (max-count nil)
        (no-walk nil)
        (decorate-full nil)
        (use-mailmap nil)
        (ok t))
    (while (and rest ok)
      (let ((argument (car rest)))
        (cond
          ((equal argument "--")
           (when (cdr rest) (setq ok nil))
           (setq rest nil))
          ((equal argument "--no-walk")
           (setq no-walk t rest (cdr rest)))
          ((equal argument "--decorate=full")
           (setq decorate-full t rest (cdr rest)))
          ((equal argument "--use-mailmap")
           (setq use-mailmap t rest (cdr rest)))
          ((equal argument "--no-prefix")
           (setq rest (cdr rest)))
          ((and (stringp argument) (string-prefix-p "--format=" argument))
           (if format
               (setq ok nil)
             (setq format (substring argument (length "--format="))
                   rest (cdr rest))))
          ((equal argument "--format")
           (if (or format (not (stringp (cadr rest))))
               (setq ok nil)
             (setq format (cadr rest) rest (cddr rest))))
          ((and (stringp argument)
                (string-match "\\`--max-count=\\([0-9]+\\)\\'" argument))
           (setq max-count (string-to-number (match-string 1 argument))
                 rest (cdr rest)))
          ((equal argument "--max-count")
           (if (not (and (stringp (cadr rest))
                         (string-match-p "\\`[0-9]+\\'" (cadr rest))))
               (setq ok nil)
             (setq max-count (string-to-number (cadr rest))
                   rest (cddr rest))))
          ((and (stringp argument)
                (string-match "\\`-n\\([0-9]+\\)\\'" argument))
           (setq max-count (string-to-number (match-string 1 argument))
                 rest (cdr rest)))
          ((equal argument "-n")
           (if (not (and (stringp (cadr rest))
                         (string-match-p "\\`[0-9]+\\'" (cadr rest))))
               (setq ok nil)
             (setq max-count (string-to-number (cadr rest))
                   rest (cddr rest))))
          ((and (stringp argument) (string-prefix-p "-" argument))
           (setq ok nil))
          ((stringp argument)
           (if revision
               (setq ok nil)
             (setq revision argument
                   rest (cdr rest))))
          (t (setq ok nil)))))
    (when (and ok format)
      (list :format format
            :revision revision
            :max-count max-count
            :no-walk no-walk
            :decorate-full decorate-full
            :use-mailmap use-mailmap))))

(defun gitoxide-magit--log (args)
  "Return log output for ARGS, or nil when unsupported."
  (when-let* ((parsed (gitoxide-magit--parse-log-args args))
              (repository (gitoxide-magit--repository)))
    (gitoxide-core-log
     (gitoxide-repository--handle repository)
     (plist-get parsed :format)
     (plist-get parsed :revision)
     (plist-get parsed :max-count)
     (plist-get parsed :no-walk)
     (plist-get parsed :decorate-full)
     (plist-get parsed :use-mailmap))))


(defun gitoxide-magit--branch-related (relation rev)
  "Return branch listing for RELATION and REV, or nil when unsupported."
  (gitoxide-core-branch-related
   (gitoxide-repository--handle (gitoxide-magit--repository))
   relation rev))

(defun gitoxide-magit--describe-contains (rev)
  "Return result plist for `describe --contains REV', or nil when unsupported."
  (pcase (gitoxide-core-describe-contains
          (gitoxide-repository--handle (gitoxide-magit--repository))
          rev)
    (`(0 ,stdout "") (gitoxide-magit--ok stdout))
    (`(,status ,stdout ,stderr)
     (list :status status :stdout stdout :stderr stderr :trusted t))))

(defun gitoxide-magit--name-rev (rev refs anchored)
  "Return result plist for `name-rev' of REV with REFS and ANCHORED."
  (pcase (gitoxide-core-name-rev
          (gitoxide-repository--handle (gitoxide-magit--repository))
          rev refs anchored)
    (`(0 ,stdout "") (gitoxide-magit--ok stdout))
    (`(,status ,stdout ,stderr)
     (list :status status :stdout stdout :stderr stderr :trusted t))))

(defun gitoxide-magit--parse-name-rev-args (args)
  "Parse supported Magit `name-rev' ARGS, returning a plist or nil."
  (let ((name-only nil)
        (no-undefined nil)
        (pattern nil)
        (excludes nil)
        (rev nil)
        (ok t))
    (while (and args ok)
      (let ((argument (car args)))
        (cond
         ((equal argument "--name-only")
          (if name-only (setq ok nil) (setq name-only t)))
         ((equal argument "--no-undefined")
          (if no-undefined (setq ok nil) (setq no-undefined t)))
         ((and (stringp argument)
               (string-prefix-p "--refs=" argument))
          (if pattern
              (setq ok nil)
            (setq pattern (substring argument (length "--refs=")))))
         ((and (stringp argument)
               (string-prefix-p "--exclude=" argument))
          (push (substring argument (length "--exclude=")) excludes))
         ((and (stringp argument)
               (not (string-prefix-p "-" argument)))
          (if rev (setq ok nil) (setq rev argument)))
         (t (setq ok nil))))
      (setq args (cdr args)))
    (when (and ok name-only no-undefined rev)
      (setq excludes (nreverse excludes))
      (cond
       ((null pattern)
        (when (null excludes)
          (list :rev rev :refs nil :anchored nil)))
       ((not (string-prefix-p "refs/" pattern))
        nil)
       ((null excludes)
        (list :rev rev :refs pattern :anchored nil))
       ((and (= (length excludes) 2)
             (member "*/HEAD" excludes)
             (member (concat "*/" pattern) excludes))
        (list :rev rev :refs pattern :anchored t))
       (t nil)))))

(defun gitoxide-magit--match (effective-args)
  "Return a handler for EFFECTIVE-ARGS, or nil to fall back.
Log unmatched command shapes before falling back."
  (when-let* ((split (gitoxide-magit--split-global-arguments effective-args))
              (command (car split))
              (rest (cadr split)))
    (when (gitoxide-magit--known-overrides-p (caddr split))
      (when-let* ((handler
                   (pcase (cons command rest)
                     ;; Implemented read-only commands.
                     (`("log" . ,log-args)
                      (lambda ()
                        (when-let* ((output (gitoxide-magit--log log-args)))
                          (gitoxide-magit--ok output))))
                     (`("describe" "--contains" ,rev)
                      (when (and (stringp rev) (not (string-prefix-p "-" rev)))
                        (lambda ()
                          (gitoxide-magit--describe-contains rev))))
                     ('("describe" "--long" "--tags")
                      (lambda ()
                        (gitoxide-magit--describe-long-tags nil)))
                     (`("describe" "--long" "--tags" ,rev)
                      (when (and (stringp rev) (not (string-prefix-p "-" rev)))
                        (lambda ()
                          (gitoxide-magit--describe-long-tags rev))))
                     (`("name-rev" . ,name-rev-args)
                      (when-let* ((parsed
                                   (gitoxide-magit--parse-name-rev-args
                                    name-rev-args)))
                        (lambda ()
                          (gitoxide-magit--name-rev
                           (plist-get parsed :rev)
                           (plist-get parsed :refs)
                           (plist-get parsed :anchored)))))
                     (`("branch" "--merged" ,rev)
                      (when (and (stringp rev) (not (string-prefix-p "-" rev)))
                        (lambda ()
                          (when-let* ((output
                                       (gitoxide-magit--branch-related
                                        "merged" rev)))
                            (gitoxide-magit--ok output)))))
                     (`("branch" "--contains" ,rev)
                      (when (and (stringp rev) (not (string-prefix-p "-" rev)))
                        (lambda ()
                          (when-let* ((output
                                       (gitoxide-magit--branch-related
                                        "contains" rev)))
                            (gitoxide-magit--ok output)))))
                     ('("rev-parse" "--show-toplevel")
                      (lambda ()
                        (when-let* ((workdir (gitoxide-magit--workdir)))
                          (gitoxide-magit--ok (concat workdir "\n")))))
                     ('("rev-parse" "--show-cdup")
                      (lambda ()
                        (when-let* ((cdup (gitoxide-magit--cdup)))
                          (gitoxide-magit--ok cdup))))
                     ('("rev-parse" "--is-bare-repository")
                      (lambda ()
                        (gitoxide-magit--ok
                         (if (gitoxide-repository-bare
                              (gitoxide-magit--repository))
                             "true\n"
                           "false\n"))))
                     (`("rev-parse" "--short" ,spec)
                      (when (and (stringp spec)
                                 (not (string-prefix-p "-" spec)))
                        (lambda ()
                          (gitoxide-magit--rev-parse-result spec t))))
                     (`("rev-parse" "--verify" "--abbrev-ref" ,spec)
                      (when (and (stringp spec)
                                 (not (string-prefix-p "-" spec)))
                        (lambda ()
                          (gitoxide-magit--rev-parse-verify-ref spec t))))
                     (`("rev-parse" "--verify" "--symbolic-full-name" ,spec)
                      (when (and (stringp spec)
                                 (not (string-prefix-p "-" spec)))
                        (lambda ()
                          (gitoxide-magit--rev-parse-verify-ref spec nil))))
                     (`("rev-parse" "--verify" ,spec)
                      (when (and (stringp spec)
                                 (not (string-prefix-p "-" spec)))
                        (lambda ()
                          (gitoxide-magit--rev-parse-result spec nil))))
                     (`("rev-parse" ,spec)
                      (when (and (stringp spec)
                                 (not (string-prefix-p "-" spec)))
                        (lambda ()
                          (gitoxide-magit--ok
                           (gitoxide-magit--rev-parse-spec spec)))))
                     ('("symbolic-ref" "--short" "HEAD")
                      (lambda ()
                        (when-let* ((output
                                     (gitoxide-magit--symbolic-ref-short-head)))
                          (gitoxide-magit--ok output))))
                     (`("symbolic-ref" ,reference)
                      (when (and (stringp reference)
                                 (not (string-prefix-p "-" reference)))
                        (lambda ()
                          (gitoxide-magit--symbolic-ref reference))))
                     (`("merge-base" "--is-ancestor" ,ancestor ,descendant)
                      (when (and (stringp ancestor)
                                 (stringp descendant)
                                 (not (string-prefix-p "-" ancestor))
                                 (not (string-prefix-p "-" descendant)))
                        (lambda ()
                          (gitoxide-magit--merge-base-is-ancestor
                           ancestor descendant))))
                     (`("ls-files" "--error-unmatch" "--" ,path)
                      (when (and (stringp path)
                                 (member "--literal-pathspecs" effective-args))
                        (lambda ()
                          (gitoxide-magit--ls-files-error-unmatch path))))
                     (`("cat-file" "-t" ,spec)
                      (when (and (stringp spec)
                                 (not (string-prefix-p "-" spec)))
                        (lambda ()
                          (gitoxide-magit--ok
                           (gitoxide-magit--cat-file-type spec)))))
                     (`("rev-list" "-1" "--parents" ,spec)
                      (when (and (stringp spec)
                                 (not (string-prefix-p "-" spec)))
                        (lambda ()
                          (unless (gitoxide-repository-shallow
                                   (gitoxide-magit--repository))
                            (gitoxide-magit--ok
                             (gitoxide-magit--rev-list-parents spec))))))
                     (`("for-each-ref" . ,args)
                      (if-let* ((parsed
                                 (gitoxide-magit--parse-for-each-ref-args
                                  args)))
                          (lambda ()
                            (let ((pattern (plist-get parsed :pattern))
                                  (count (plist-get parsed :count))
                                  (sort-order (plist-get parsed :sort)))
                              (gitoxide-magit--ok
                               (pcase (plist-get parsed :format)
                                 ('refname
                                  (gitoxide-magit--for-each-ref-refname
                                   pattern count sort-order))
                                 ('symref-short
                                  (gitoxide-magit--for-each-ref-symref-short
                                   pattern count sort-order))
                                 (_
                                  (gitoxide-magit--for-each-ref-default
                                   pattern count sort-order))))))
                        (message "gitoxide-magit: external fallback for %S"
                                 (cons command rest))
                        nil))
                     ('("config" "--list" "-z")
                      (lambda ()
                        (gitoxide-magit--ok
                         (gitoxide-magit--config-list (caddr split)))))
                     (`("config" "--local" "-z" "--get-all" "--include" ,key)
                      (when (stringp key)
                        (lambda ()
                          (gitoxide-magit--config-get-all
                           key 'local (caddr split)))))
                     (`("config" "--global" "-z" "--get-all" "--include" ,key)
                      (when (stringp key)
                        (lambda ()
                          (gitoxide-magit--config-get-all
                           key 'global (caddr split)))))
                     (`("config" "-z" "--get-all" "--include" ,key)
                      (when (stringp key)
                        (lambda ()
                          (gitoxide-magit--config-get-all
                           key 'all (caddr split)))))
                     (`("config" "--bool" "--include" ,key)
                      (when (stringp key)
                        (lambda ()
                          (gitoxide-magit--config-bool
                           key 'all (caddr split)))))
                     ('("worktree" "list" "--porcelain" "-z")
                      (lambda ()
                        (gitoxide-magit--worktree-list-porcelain)))
                     ('("reflog" "--format=%gd%x00%aN%x00%at%x00%gs" "refs/stash")
                      (lambda ()
                        (gitoxide-magit--reflog-stash)))
                     ;; Allow list: known external fallbacks served silently.
                     ('("diff" "--ita-visible-in-index" "--cached"
                               "--no-ext-diff" "--ignore-submodules=none"
                               "--no-prefix" "--")
                      nil)
                     ('("diff" "--ita-visible-in-index" "--no-ext-diff"
                               "--ignore-submodules=none" "--no-prefix" "--")
                      nil)
                     (`("show" "--ita-visible-in-index" "-p" "--format="
                               "--no-prefix" "--numstat" "--stat"
                               "--no-ext-diff" ,rev "--")
                      (when (stringp rev) nil))
                     ('("status" "-z") nil)
                     (`("status" "-z" ,path)
                      (if (and (stringp path)
                               (not (string-prefix-p "-" path)))
                          nil
                        (message "gitoxide-magit: external fallback for %S"
                                 (cons command rest))
                        nil))
                     ('("status" "-z" "--porcelain"
                                "--untracked-files=normal" "--")
                      nil)
                     ('("update-index" "--refresh") nil)
                     ;; Fallthrough logs unknown shapes for implementation or allow-listing.
                     (_
                      (message "gitoxide-magit: external fallback for %S"
                               (cons command rest))
                      nil))))
        (gitoxide-magit--cache-handler effective-args handler)))))

(defun gitoxide-magit--supported-destination-p (destination)
  "Return non-nil when DESTINATION is supported by the adapter."
  (or (null destination)
      (eq destination t)
      (and (consp destination)
           (null (cddr destination))
           (eq (car destination) t)
           (let ((stderr (cadr destination)))
             (or (null stderr) (stringp stderr))))))

(defun gitoxide-magit--insert-output (output)
  "Insert module OUTPUT into the current buffer as process output."
  (insert (decode-coding-string
           output
           (car (magit--process-coding-system)))))

(defun gitoxide-magit--write-output (destination stdout stderr)
  "Write to DESTINATION STDOUT and STDERR.  Return non-nil on success."
  (cond
   ((null destination) t)
   ((eq destination t)
    (gitoxide-magit--insert-output stdout)
    (unless (string-empty-p stderr)
      (gitoxide-magit--insert-output stderr))
    t)
   ((and (consp destination) (eq (car destination) t))
    (gitoxide-magit--insert-output stdout)
    (when-let* ((stderr-file (cadr destination)))
      (let ((coding-system-for-write 'no-conversion))
        (write-region stderr nil stderr-file nil 'quiet)))
    t)
   (t nil)))

(defun gitoxide-magit--describe-contains-shape-p (effective-args)
  "Return non-nil when EFFECTIVE-ARGS are `describe --contains REV'."
  (when-let* ((split (gitoxide-magit--split-global-arguments effective-args))
              (command (car split))
              (rest (cadr split)))
    (and (gitoxide-magit--known-overrides-p (caddr split))
         (equal command "describe")
         (equal (length rest) 2)
         (equal (car rest) "--contains")
         (stringp (cadr rest))
         (not (string-prefix-p "-" (cadr rest))))))

(defun gitoxide-magit--capture-external-result (function args)
  "Call FUNCTION with ARGS and return unibyte status, stdout and stderr."
  (let ((buffer (generate-new-buffer " *gitoxide-magit-capture*"))
        (stderr-file (make-temp-file "gitoxide-magit-stderr-")))
    (delete-file stderr-file)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (set-buffer-multibyte nil))
          (let ((status
                 (cl-letf (((symbol-function 'magit--process-coding-system)
                            (lambda () '(no-conversion . no-conversion))))
                   (apply function (list buffer stderr-file) args))))
            (list :status status
                  :stdout (with-current-buffer buffer
                            (buffer-substring-no-properties
                             (point-min) (point-max)))
                  :stderr (if (file-exists-p stderr-file)
                              (with-temp-buffer
                                (set-buffer-multibyte nil)
                                (insert-file-contents-literally stderr-file)
                                (buffer-substring-no-properties
                                 (point-min) (point-max)))
                            ""))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (when (file-exists-p stderr-file)
        (delete-file stderr-file)))))

(defun gitoxide-magit--fallback (function destination args effective)
  "Run external Git via FUNCTION for DESTINATION and ARGS.
Memoize negative `describe --contains' results for EFFECTIVE."
  (if (not (and effective
                (gitoxide-magit--describe-contains-shape-p effective)
                (gitoxide-magit--supported-destination-p destination)))
      (apply function destination args)
    (let ((key (condition-case nil
                   (gitoxide-magit--command-cache-key effective)
                 (error nil))))
      (if (not key)
          (apply function destination args)
        (if-let* ((cached (gitoxide-magit--cache-get key)))
            (progn
              (cl-incf gitoxide-magit--cache-hits)
              (gitoxide-magit--write-output
               destination
               (or (plist-get cached :stdout) "")
               (or (plist-get cached :stderr) ""))
              (plist-get cached :status))
          (let* ((result (gitoxide-magit--capture-external-result
                          function args))
                 (status (plist-get result :status))
                 (stderr (or (plist-get result :stderr) "")))
            (when (and (integerp status)
                       (or (not (zerop status))
                           (not (string-empty-p stderr))))
              (setq result (append result '(:trusted t)))
              (gitoxide-magit--cache-put key result))
            (gitoxide-magit--write-output
             destination
             (or (plist-get result :stdout) "")
             (or (plist-get result :stderr) ""))
            status))))))

(defun gitoxide-magit--outside-repository-p ()
  "Return non-nil when no repository can be discovered above `default-directory'."
  (condition-case nil
      (progn
        (gitoxide-discover default-directory)
        nil)
    (error t)))

(defun gitoxide-magit--usable-p ()
  "Return non-nil when the interceptor can run for this call."
  (and gitoxide-magit-mode
       (not (file-remote-p default-directory))
       (not (gitoxide-magit--unsafe-environment-p))
       (featurep 'gitoxide-core)
       (fboundp 'gitoxide-core-log)
       (fboundp 'magit-process-git-arguments)))

(defun gitoxide-magit--around-process-git (function destination &rest args)
  "Intercept read-only Magit Git calls around FUNCTION.
DESTINATION and ARGS are those of `magit-process-git'.  Fall back to
FUNCTION whenever the call is unsupported or the module fails."
  (if (not (and (gitoxide-magit--usable-p)
                (gitoxide-magit--supported-destination-p destination)))
      (apply function destination args)
    (let* ((effective
            (condition-case nil
                (magit-process-git-arguments args)
              (error nil)))
           (handler (and effective (gitoxide-magit--match effective))))
      (if (not handler)
          (gitoxide-magit--fallback function destination args effective)
        (let ((result
               (condition-case error
                   (funcall handler)
                 (error
                  (unless (gitoxide-magit--outside-repository-p)
                    (message "gitoxide-magit fallback for %S: %S"
                             effective error))
                  nil))))
          (if (not result)
              (gitoxide-magit--fallback function destination args effective)
            (let ((status (plist-get result :status))
                  (stdout (or (plist-get result :stdout) ""))
                  (stderr (or (plist-get result :stderr) "")))
              (if (or (not (integerp status))
                      (and (not (eq (plist-get result :trusted) t))
                           (or (not (zerop status))
                               (not (string-empty-p stderr)))))
                  (gitoxide-magit--fallback
                   function destination args effective)
                (if (gitoxide-magit--write-output destination stdout stderr)
                    status
                  (apply function destination args))))))))))

;;;###autoload
(define-minor-mode gitoxide-magit-mode
  "Use gitoxide for selected read-only Magit Git calls.
When enabled, supported synchronous read-only calls to
`magit-process-git' are served by the gitoxide module.  Everything
else falls back to Magit's normal Git subprocess."
  :global t
  :group 'gitoxide-magit
  (if gitoxide-magit-mode
      (progn
        (advice-add 'magit-process-git :around
                    #'gitoxide-magit--around-process-git)
        (gitoxide-magit-clear-cache)
        (clrhash gitoxide-magit--repositories))
    (advice-remove 'magit-process-git
                   #'gitoxide-magit--around-process-git)
    (gitoxide-magit-clear-cache)
    (clrhash gitoxide-magit--repositories)))

(provide 'gitoxide-magit)
;;; gitoxide-magit.el ends here
