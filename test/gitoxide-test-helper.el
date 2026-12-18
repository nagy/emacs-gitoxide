;;; gitoxide-test-helper.el --- Shared fixtures for gitoxide tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Shared Git repository fixture for the gitoxide ERT suites.

;;; Code:

(require 'gitoxide)
(require 'subr-x)

(defvar gitoxide-test--date nil
  "Git author and committer date for the current fixture operation.")

(defun gitoxide-test--git (directory &rest args)
  "Run git in DIRECTORY with ARGS and return its output."
  (let* ((process-environment
          (append
           (list "GIT_CONFIG_GLOBAL=/dev/null"
                 "GIT_CONFIG_NOSYSTEM=1"
                 "GIT_TERMINAL_PROMPT=0")
           (when gitoxide-test--date
             (list (concat "GIT_AUTHOR_DATE=" gitoxide-test--date)
                   (concat "GIT_COMMITTER_DATE=" gitoxide-test--date)))
           process-environment))
         (default-directory directory))
    (with-temp-buffer
      (let ((status (apply #'call-process "git" nil t nil args)))
        (unless (zerop status)
          (error "Git %S failed with status %s: %s"
                 args status (buffer-string)))
        (buffer-string)))))

(defun gitoxide-test--git-line (directory &rest args)
  "Run git in DIRECTORY with ARGS and return its trimmed output."
  (string-trim (apply #'gitoxide-test--git directory args)))

(defun gitoxide-test--write-file (file content &optional mode)
  "Write FILE with CONTENT, creating parents, and set MODE when non-nil."
  (make-directory (file-name-directory file) t)
  (write-region content nil file nil 'quiet)
  (when mode
    (set-file-modes file mode)))

(defun gitoxide-test--make-repo ()
  "Create a small repository and return a fixture plist.
The repository has three linear commits on `main', a `feature' branch, an
annotated tag `v1' and a lightweight tag `light'."
  (let* ((root (make-temp-file "gitoxide-test-" t))
         (dir (expand-file-name "repo" root)))
    (make-directory dir)
    (gitoxide-test--git dir "init" "-b" "main")
    (gitoxide-test--git dir "config" "user.name" "Test User")
    (gitoxide-test--git dir "config" "user.email" "test@example.com")
    (gitoxide-test--write-file (expand-file-name "alpha.txt" dir) "alpha\n")
    (gitoxide-test--write-file (expand-file-name "dir/beta.txt" dir) "beta\n")
    (gitoxide-test--write-file (expand-file-name "run.sh" dir)
                               "#!/bin/sh\necho hi\n" #o755)
    (gitoxide-test--git dir "add" ".")
    (let ((gitoxide-test--date "1700000000 +0000"))
      (gitoxide-test--git dir "commit" "-m" "initial\n\nbody line\n"))
    (let ((c1 (gitoxide-test--git-line dir "rev-parse" "HEAD")))
      (gitoxide-test--git dir "branch" "feature")
      (gitoxide-test--write-file (expand-file-name "alpha.txt" dir) "alpha two\n")
      (gitoxide-test--write-file (expand-file-name "gamma.txt" dir) "gamma\n")
      (gitoxide-test--git dir "add" ".")
      (let ((gitoxide-test--date "1700000100 +0000"))
        (gitoxide-test--git dir "commit" "-m" "second\n"))
      (let ((c2 (gitoxide-test--git-line dir "rev-parse" "HEAD")))
        (let ((gitoxide-test--date "1700000100 +0000"))
          (gitoxide-test--git dir "tag" "-a" "v1" "-m" "release v1"))
        (let ((tag-oid (gitoxide-test--git-line dir "rev-parse" "v1")))
          (gitoxide-test--git dir "tag" "light" c1)
          (gitoxide-test--write-file (expand-file-name "dir/beta.txt" dir)
                                     "beta three\n")
          (gitoxide-test--git dir "add" ".")
          (let ((gitoxide-test--date "1700000200 +0000"))
            (gitoxide-test--git dir "commit" "-m" "third\n"))
          (let ((c3 (gitoxide-test--git-line dir "rev-parse" "HEAD")))
            (list :root root
                  :dir dir
                  :commits (list c1 c2 c3)
                  :head c3
                  :tag-oid tag-oid)))))))

(defun gitoxide-test--add-merge (fixture)
  "Add a feature commit and a merge commit to FIXTURE.
Return a plist with :merge, :feature and :first-parent commit ids."
  (let* ((dir (plist-get fixture :dir))
         (first-parent (plist-get fixture :head)))
    (gitoxide-test--git dir "checkout" "feature")
    (gitoxide-test--write-file (expand-file-name "feature.txt" dir)
                               "feature\n")
    (gitoxide-test--git dir "add" ".")
    (let ((gitoxide-test--date "1700000300 +0000"))
      (gitoxide-test--git dir "commit" "-m" "feature\n"))
    (let ((feature (gitoxide-test--git-line dir "rev-parse" "HEAD")))
      (gitoxide-test--git dir "checkout" "main")
      (let ((gitoxide-test--date "1700000400 +0000"))
        (gitoxide-test--git dir "merge" "--no-ff" "feature"
                            "-m" "merge feature\n"))
      (let ((merge (gitoxide-test--git-line dir "rev-parse" "HEAD")))
        (list :merge merge
              :feature feature
              :first-parent first-parent)))))

(defun gitoxide-test--make-raw-name-repo ()
  "Create a one-commit repository with a non-UTF-8 filename.
Return a plist with :root, :dir, :head and :name."
  (let* ((root (make-temp-file "gitoxide-raw-test-" t))
         (dir (expand-file-name "repo" root))
         (name (concat "bad" (unibyte-string #xff) ".txt")))
    (make-directory dir)
    (gitoxide-test--git dir "init" "-b" "main")
    (gitoxide-test--git dir "config" "user.name" "Test User")
    (gitoxide-test--git dir "config" "user.email" "test@example.com")
    (gitoxide-test--write-file (expand-file-name name dir) "raw\n")
    (gitoxide-test--git dir "add" ".")
    (let ((gitoxide-test--date "1700000000 +0000"))
      (gitoxide-test--git dir "commit" "-m" "raw\n"))
    (list :root root
          :dir dir
          :head (gitoxide-test--git-line dir "rev-parse" "HEAD")
          :name name)))

(defmacro gitoxide-test-with-repo (fixture &rest body)
  "Bind FIXTURE to a fresh test repository and run BODY.
Delete the repository afterwards."
  (declare (indent 1))
  (let ((value (make-symbol "fixture")))
    `(let ((,value (gitoxide-test--make-repo)))
       (unwind-protect
           (let ((,fixture ,value))
             ,@body)
         (delete-directory (plist-get ,value :root) t)))))

(provide 'gitoxide-test-helper)
;;; gitoxide-test-helper.el ends here
