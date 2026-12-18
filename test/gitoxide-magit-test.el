;;; gitoxide-magit-test.el --- Tests for the Magit gitoxide adapter -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests for the optional Magit adapter: matcher, handlers, fallback
;; and mode toggle.  Magit itself is stubbed when unavailable so the
;; package test suite does not depend on Magit.

;;; Code:

(require 'ert)
(require 'gitoxide-magit)
(require 'gitoxide-test-helper)

(unless (require 'magit-process nil t)
  (unless (fboundp 'magit-process-git)
    (fset 'magit-process-git
          (lambda (destination &rest args)
            (list :external destination args))))
  (unless (fboundp 'magit-process-git-arguments)
    (fset 'magit-process-git-arguments
          (lambda (args &optional _async)
            (flatten-tree args))))
  (unless (fboundp 'magit--process-coding-system)
    (fset 'magit--process-coding-system
          (lambda ()
            '(utf-8-unix . utf-8-unix))))
  (provide 'magit-process))

(defun gitoxide-magit-test--invoke (args)
  "Return module output plist for ARGS, or nil when unmatched."
  (let ((handler (gitoxide-magit--match args))
        (refresh-key (list (cons 0 0))))
    (when handler
      (cl-letf (((symbol-function 'gitoxide-magit--refresh-key)
                 (lambda () refresh-key)))
        (funcall handler)))))

(defun gitoxide-magit-test--git-bytes (directory &rest args)
  "Run git in DIRECTORY with ARGS and return unibyte stdout."
  (let ((default-directory directory)
        (process-environment
         (append
          (list "GIT_CONFIG_GLOBAL=/dev/null"
                "GIT_CONFIG_NOSYSTEM=1"
                "GIT_TERMINAL_PROMPT=0")
          process-environment)))
    (with-temp-buffer
      (let ((status (apply #'call-process "git" nil t nil args)))
        (should (zerop status))
        (buffer-substring-no-properties (point-min) (point-max))))))

(defun gitoxide-magit-test--git-env-bytes (directory &rest args)
  "Run git in DIRECTORY with ARGS using the current environment."
  (let ((default-directory directory))
    (with-temp-buffer
      (let ((status (apply #'call-process "git" nil t nil args)))
        (should (zerop status))
        (buffer-substring-no-properties (point-min) (point-max))))))

(ert-deftest gitoxide-magit-test-match-and-handlers ()
  "Match supported read-only shapes and compare output with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (head (plist-get fixture :head))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false"
                      "-c" "color.diff=false"
                      "-c" "diff.noPrefix=false")))
      (clrhash gitoxide-magit--repositories)
      (let ((result (gitoxide-magit-test--invoke
                     '("--no-pager" "rev-parse" "HEAD"))))
        (should result)
        (should (equal (plist-get result :stdout) (concat head "\n"))))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals '("rev-parse" "--show-toplevel")))))
        (should result)
        (should (equal (plist-get result :stdout)
                       (gitoxide-magit-test--git-bytes
                        dir "rev-parse" "--show-toplevel"))))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals '("rev-parse" "--show-cdup")))))
        (should result)
        (should (equal (plist-get result :stdout) "\n")))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals '("rev-parse" "--is-bare-repository")))))
        (should result)
        (should (equal (plist-get result :stdout) "false\n")))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals '("rev-parse" "--short" "HEAD")))))
        (should result)
        (should (equal (plist-get result :stdout)
                       (gitoxide-magit-test--git-bytes
                        dir "rev-parse" "--short" "HEAD"))))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals (list "rev-parse" "--verify" "HEAD")))))
        (should result)
        (should (equal (plist-get result :stdout) (concat head "\n"))))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals '("rev-parse" "HEAD^{commit}")))))
        (should result)
        (should (equal (plist-get result :stdout) (concat head "\n"))))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals '("symbolic-ref" "--short" "HEAD")))))
        (should result)
        (should (equal (plist-get result :stdout) "main\n")))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals '("cat-file" "-t" "HEAD")))))
        (should result)
        (should (equal (plist-get result :stdout) "commit\n")))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals '("rev-list" "-1" "--parents" "HEAD")))))
        (should result)
        (should (equal (plist-get result :stdout)
                       (gitoxide-magit-test--git-bytes
                        dir "rev-list" "-1" "--parents" "HEAD"))))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals
                             '("for-each-ref"
                               "--format=%(refname)"
                               "refs/tags")))))
        (should result)
        (should (equal (plist-get result :stdout)
                       (gitoxide-magit-test--git-bytes
                        dir "for-each-ref" "--format=%(refname)"
                        "refs/tags"))))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals
                             '("for-each-ref"
                               "--format=%(refname)"
                               "refs/tags/v")))))
        (should result)
        (should (equal (plist-get result :stdout) "")))
      (should-not (gitoxide-magit-test--invoke
                   (append globals
                           '("for-each-ref"
                             "--format=%(refname)"
                             "--sort=refname"))))
      (gitoxide-test--git dir "checkout" "-q" "-b" "other")
      (let ((result (gitoxide-magit-test--invoke
                     (append globals '("symbolic-ref" "--short" "HEAD")))))
        (should result)
        (should (equal (plist-get result :stdout) "other\n"))))))

(ert-deftest gitoxide-magit-test-log-shapes ()
  "Compare supported log format shapes byte-for-byte with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (head (plist-get fixture :head))
           (default-directory dir)
           (globals '("--no-pager"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false"
                      "-c" "color.diff=false"
                      "-c" "diff.noPrefix=false"))
           (status-format
            "%h%x0c%D%x0c%x0c%aN%x0c%at%x0c%x0c%s"))
      (clrhash gitoxide-magit--repositories)
      (let ((args `("log" ,(concat "--format=" status-format)
                    "--decorate=full" "-n10" "--use-mailmap"
                    "--no-prefix" "--")))
        (let ((result (gitoxide-magit-test--invoke (append globals args))))
          (should result)
          (should (equal (plist-get result :stdout)
                         (gitoxide-magit-test--git-bytes
                          dir "log" (concat "--format=" status-format)
                          "--decorate=full" "-n10" "--use-mailmap"
                          "--no-prefix" "--")))))
      (let ((format "%h %s"))
        (let ((result (gitoxide-magit-test--invoke
                       (append globals
                               (list "log" (concat "--format=" format)
                                     "--max-count=2" "--use-mailmap"
                                     "--no-prefix" "HEAD" "--")))))
          (should result)
          (should (equal (plist-get result :stdout)
                         (gitoxide-magit-test--git-bytes
                          dir "log" (concat "--format=" format)
                          "--max-count=2" "--use-mailmap"
                          "--no-prefix" "HEAD" "--")))))
      (let ((format "Author:     %aN <%aE>\nAuthorDate: %ad\nCommit:     %cN <%cE>\nCommitDate: %cd\n"))
        (let ((result (gitoxide-magit-test--invoke
                       (append globals
                               (list "log" "--no-walk"
                                     (concat "--format=" format)
                                     (concat head "^{commit}") "--")))))
          (should result)
          (should (equal (plist-get result :stdout)
                         (gitoxide-magit-test--git-bytes
                          dir "log" "--no-walk"
                          (concat "--format=" format)
                          (concat head "^{commit}") "--")))))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals
                             (list "log" "--no-walk" "--format=%B"
                                   (concat head "^{commit}") "--")))))
        (should result)
        (should (equal (plist-get result :stdout)
                       (gitoxide-magit-test--git-bytes
                        dir "log" "--no-walk" "--format=%B"
                        (concat head "^{commit}") "--"))))
      (let ((result (gitoxide-magit-test--invoke
                     (append globals '("log" "--format=" "--")))))
        (should result)
        (should (equal (plist-get result :stdout) "")))
      (should-not (gitoxide-magit-test--invoke
                   (append globals '("log" "--graph" "--format=%h"))))
      (should-not (gitoxide-magit-test--invoke
                   (append globals '("log" "--format=%s" "--" "a.txt"))))
      (should-not (gitoxide-magit-test--invoke
                   (append globals '("status" "--porcelain")))))))

(ert-deftest gitoxide-magit-test-branch-related ()
  "Compare branch --merged and --contains output with Git."
  (gitoxide-test-with-repo fixture
    (let* ((root (plist-get fixture :root))
           (dir (plist-get fixture :dir))
           (first (nth 0 (plist-get fixture :commits)))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false"
                      "-c" "color.diff=false"
                      "-c" "diff.noPrefix=false")))
      (clrhash gitoxide-magit--repositories)
      (dolist (args (list '("branch" "--merged" "HEAD")
                          '("branch" "--contains" "HEAD")
                          (list "branch" "--contains" first)
                          (list "branch" "--merged" first)))
        (let ((result (gitoxide-magit-test--invoke
                       (append globals args))))
          (should result)
          (should (equal (plist-get result :stdout)
                         (apply #'gitoxide-magit-test--git-bytes dir args)))))
      (gitoxide-test--git dir "checkout" "-q" "feature")
      (let ((args '("branch" "--contains" "HEAD")))
        (let ((result (gitoxide-magit-test--invoke
                       (append globals args))))
          (should result)
          (should (equal (plist-get result :stdout)
                         (apply #'gitoxide-magit-test--git-bytes dir args)))))
      (gitoxide-test--git dir "checkout" "-q" "--detach" "HEAD")
      (should-not (gitoxide-magit-test--invoke
                   (append globals '("branch" "--merged" "HEAD"))))
      (gitoxide-test--git dir "checkout" "-q" "main")
      (gitoxide-test--git dir "config" "branch.sort" "-refname")
      (should-not (gitoxide-magit-test--invoke
                   (append globals '("branch" "--merged" "HEAD"))))
      (gitoxide-test--git dir "config" "--unset" "branch.sort")
      (let ((linked (expand-file-name "linked" root)))
        (gitoxide-test--git dir "worktree" "add" "-q" "-b" "other" linked)
        (should-not (gitoxide-magit-test--invoke
                     (append globals '("branch" "--merged" "HEAD"))))
        (gitoxide-test--git dir "worktree" "remove" "--force" linked))
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/alias"
                          "refs/heads/main")
      (should-not (gitoxide-magit-test--invoke
                   (append globals '("branch" "--merged" "HEAD"))))
      (gitoxide-test--git dir "update-ref" "-d" "refs/heads/alias")
      (gitoxide-test--git dir "config" "color.ui" "always")
      (should-not (gitoxide-magit-test--invoke
                   (append globals '("branch" "--merged" "HEAD"))))
      (gitoxide-test--git dir "config" "--unset" "color.ui")
      (should-not (gitoxide-magit-test--invoke
                   (append globals '("branch" "-a" "--merged" "HEAD"))))
      (should-not (gitoxide-magit-test--invoke
                   (append globals '("branch" "--no-merged" "HEAD"))))
      (should-not (gitoxide-magit-test--invoke
                   (append globals '("branch" "--merged" "--all")))))))

(ert-deftest gitoxide-magit-test-branch-cache ()
  "Cache branch relation reads and invalidate them when refs change."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (default-directory dir)
           (globals '("--no-pager"
                      "-c" "core.preloadIndex=true"))
           (args (append globals '("branch" "--contains" "HEAD"))))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (let ((first (gitoxide-magit-test--invoke args)))
        (should first)
        (should (= 0 (plist-get (gitoxide-magit-cache-stats) :hits)))
        (should (= 1 (plist-get (gitoxide-magit-cache-stats) :misses))))
      (let ((second (gitoxide-magit-test--invoke args)))
        (should second)
        (should (= 1 (plist-get (gitoxide-magit-cache-stats) :hits))))
      (gitoxide-test--git dir "branch" "head-alias")
      (let ((third (gitoxide-magit-test--invoke args)))
        (should third)
        (should (equal (plist-get third :stdout)
                       (apply #'gitoxide-magit-test--git-bytes dir
                              '("branch" "--contains" "HEAD"))))
        (should (= 1 (plist-get (gitoxide-magit-cache-stats) :hits)))
        (should (= 2 (plist-get (gitoxide-magit-cache-stats) :misses))))
      (gitoxide-magit-test--invoke args)
      (should (= 2 (plist-get (gitoxide-magit-cache-stats) :hits))))))

(ert-deftest gitoxide-magit-test-fallback-and-mode ()
  "Check unsupported calls fall back and the mode toggles advice."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (default-directory dir)
           (fallback (lambda (&rest args) (list :fallback args)))
           (workdir (gitoxide-magit-test--git-bytes
                     dir "rev-parse" "--show-toplevel")))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-mode 1)
      (unwind-protect
          (progn
            (should (advice-member-p #'gitoxide-magit--around-process-git
                                     'magit-process-git))
            (should (equal (gitoxide-magit--around-process-git
                            fallback nil "log" "--graph" "--format=%h")
                           '(:fallback (nil "log" "--graph" "--format=%h"))))
            (should (equal (gitoxide-magit--around-process-git
                            fallback '(:file "out") "rev-parse" "HEAD")
                           '(:fallback ((:file "out") "rev-parse" "HEAD"))))
            (with-temp-buffer
              (should (zerop (gitoxide-magit--around-process-git
                              fallback t "rev-parse" "--show-toplevel")))
              (should (equal (buffer-string) workdir)))
            (let ((stderr-file (make-temp-file "gitoxide-magit-stderr-")))
              (delete-file stderr-file)
              (with-temp-buffer
                (should (zerop (gitoxide-magit--around-process-git
                                fallback (list t stderr-file)
                                "rev-parse" "--show-toplevel")))
                (should (equal (buffer-string) workdir)))
              (should (file-exists-p stderr-file))
              (delete-file stderr-file))
            (let ((process-environment
                   (cons "GIT_DIR=/tmp/not-a-git-dir" process-environment)))
              (should-not (gitoxide-magit--usable-p))
              (should (equal (gitoxide-magit--around-process-git
                              fallback nil "rev-parse" "HEAD")
                             '(:fallback (nil "rev-parse" "HEAD")))))
            (write-region "Proper <proper@example.com> Test <test@example.com>\n"
                          nil (expand-file-name ".mailmap" dir) nil 'quiet)
            (should (equal (gitoxide-magit--around-process-git
                            fallback nil "log" "--format=%aN" "HEAD" "--")
                           '(:fallback (nil "log" "--format=%aN" "HEAD" "--")))))
        (gitoxide-magit-mode -1))
      (should-not (advice-member-p #'gitoxide-magit--around-process-git
                                   'magit-process-git)))))

(ert-deftest gitoxide-magit-test-config-list ()
  "Compare supported config --list output with Git and reload edits."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false"))
           (args (append globals '("config" "--list" "-z")))
           (expected (lambda ()
                       (apply #'gitoxide-magit-test--git-env-bytes
                              dir args))))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (let ((result (gitoxide-magit-test--invoke args)))
        (should result)
        (should (equal (plist-get result :stdout) (funcall expected))))
      (let ((result (gitoxide-magit-test--invoke args)))
        (should result)
        (should (= 1 (plist-get (gitoxide-magit-cache-stats) :hits))))
      (write-region "\n[Foo.Bar]\nKey = V\n" nil
                    (expand-file-name ".git/config" dir) t 'quiet)
      (let ((result (gitoxide-magit-test--invoke args)))
        (should result)
        (should (equal (plist-get result :stdout) (funcall expected)))
        (should (= 1 (plist-get (gitoxide-magit-cache-stats) :hits))))
      (let ((extra (expand-file-name ".git/extra.config" dir)))
        (write-region "[extra]\nkey = value\n" nil extra nil 'quiet)
        (write-region "\n[include]\npath = extra.config\n" nil
                      (expand-file-name ".git/config" dir) t 'quiet)
        (should-error (gitoxide-magit-test--invoke args))))))

(ert-deftest gitoxide-magit-test-command-cache ()
  "Cache successful results and invalidate on repository state changes."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (default-directory dir)
           (globals '("--no-pager"
                      "-c" "core.preloadIndex=true"))
           (args (append globals '("symbolic-ref" "--short" "HEAD"))))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (let ((first (gitoxide-magit-test--invoke args)))
        (should first)
        (should (equal (plist-get first :stdout) "main\n"))
        (should (= 0 (plist-get (gitoxide-magit-cache-stats) :hits)))
        (should (= 1 (plist-get (gitoxide-magit-cache-stats) :misses))))
      (let ((second (gitoxide-magit-test--invoke args)))
        (should second)
        (should (equal (plist-get second :stdout) "main\n"))
        (should (= 1 (plist-get (gitoxide-magit-cache-stats) :hits))))
      (let ((log-args (append globals
                              '("log" "--format=%h %s"
                                "--max-count=2" "--use-mailmap"
                                "--no-prefix" "HEAD" "--"))))
        (should (gitoxide-magit-test--invoke log-args))
        (should (gitoxide-magit-test--invoke log-args))
        (should (= 2 (plist-get (gitoxide-magit-cache-stats) :hits))))
      (gitoxide-test--git dir "checkout" "-q" "-b" "cached-branch")
      (let ((third (gitoxide-magit-test--invoke args)))
        (should third)
        (should (equal (plist-get third :stdout) "cached-branch\n"))
        (should (= 2 (plist-get (gitoxide-magit-cache-stats) :hits)))
        (should (= 3 (plist-get (gitoxide-magit-cache-stats) :misses))))
      (let ((gitoxide-magit-cache-size 1))
        (gitoxide-magit--cache-trim)
        (should (<= (plist-get (gitoxide-magit-cache-stats) :entries) 1)))
      (let ((gitoxide-magit-cache-size 0))
        (gitoxide-magit-test--invoke args)
        (should (= 0 (plist-get (gitoxide-magit-cache-stats) :entries))))
      (dolist (argument '("FETCH_HEAD" "HEAD@{1}" "main@{upstream}"))
        (should (gitoxide-magit--uncacheable-argument-p argument)))
      (dolist (argument '("HEAD" "HEAD~1" "HEAD^{commit}" "main"))
        (should-not (gitoxide-magit--uncacheable-argument-p argument))))))

(provide 'gitoxide-magit-test)
;;; gitoxide-magit-test.el ends here
