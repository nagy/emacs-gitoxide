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

(defun gitoxide-magit-test--git-result (directory &rest args)
  "Run git in DIRECTORY with ARGS and return status, stdout and stderr."
  (let ((default-directory directory)
        (stderr-file (make-temp-file "gitoxide-magit-test-stderr-"))
        (process-environment
         (append
          (list "GIT_CONFIG_GLOBAL=/dev/null"
                "GIT_CONFIG_NOSYSTEM=1"
                "GIT_TERMINAL_PROMPT=0")
          process-environment)))
    (delete-file stderr-file)
    (unwind-protect
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (let ((status (apply #'call-process "git" nil
                               (list t stderr-file) nil args)))
            (list :status status
                  :stdout (buffer-substring-no-properties
                           (point-min) (point-max))
                  :stderr (if (file-exists-p stderr-file)
                              (with-temp-buffer
                                (set-buffer-multibyte nil)
                                (insert-file-contents-literally stderr-file)
                                (buffer-substring-no-properties
                                 (point-min) (point-max)))
                            ""))))
      (when (file-exists-p stderr-file)
        (delete-file stderr-file)))))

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

(ert-deftest gitoxide-magit-test-unmatched-command-logs ()
  "Log unmatched command shapes before external fallback."
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push (apply #'format format-string arguments) messages))))
      (should-not (gitoxide-magit--match '("status" "--porcelain"))))
    (should (= 1 (length messages)))
    (should (string-match-p "status" (car messages)))))

(ert-deftest gitoxide-magit-test-dispatch-error-logs ()
  "Log dispatch errors before external fallback."
  (let ((messages nil)
        (fallback (lambda (&rest args) (list :fallback args))))
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push (apply #'format format-string arguments) messages)))
              ((symbol-function 'magit-process-git-arguments)
               (lambda (args &optional _async) (flatten-tree args)))
              ((symbol-function 'gitoxide-magit--match)
               (lambda (_) (lambda () (error "Boom"))))
              ((symbol-function 'gitoxide-magit--usable-p)
               (lambda () t))
              ((symbol-function 'gitoxide-magit--supported-destination-p)
               #'null))
      (should (equal
               (gitoxide-magit--around-process-git
                fallback nil "rev-parse" "HEAD")
               '(:fallback (nil "rev-parse" "HEAD")))))
    (should (= 1 (length messages)))
    (should (string-match-p "Boom" (car messages)))))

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
      (gitoxide-test--git dir "update-ref" "refs/chart/cache/custom" head)
      (gitoxide-test--git dir "update-ref" "refs/bugs/custom" head)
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

(ert-deftest gitoxide-magit-test-log-ranges ()
  "Serve two-dot revision ranges in logs through the module."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (default-directory dir)
           (globals '("--no-pager"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false"
                      "-c" "color.diff=false"
                      "-c" "diff.noPrefix=false")))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (gitoxide-test--git dir "checkout" "-q" "feature")
      (gitoxide-test--write-file (expand-file-name "feature-side.txt" dir)
                                 "feature side\n")
      (gitoxide-test--git dir "add" ".")
      (let ((gitoxide-test--date "1700000300 +0000"))
        (gitoxide-test--git dir "commit" "-m" "feature side\n"))
      (let ((feature (gitoxide-test--git-line dir "rev-parse" "HEAD")))
        (gitoxide-test--git dir "checkout" "-q" "main")
        (gitoxide-test--git dir "config" "remote.origin.url" ".")
        (gitoxide-test--git dir "config" "remote.origin.fetch"
                            "+refs/heads/*:refs/remotes/origin/*")
        (gitoxide-test--git dir "update-ref" "refs/remotes/origin/main"
                            feature)
        (gitoxide-test--git dir "config" "branch.main.remote" "origin")
        (gitoxide-test--git dir "config" "branch.main.merge"
                            "refs/heads/main")
        (dolist (rev '("feature..main" "main..feature"
                       "..@{upstream}" "@{upstream}.."))
          (let ((args (append globals (list "log" "--format=%h %s"
                                           rev "--"))))
            (let ((result (gitoxide-magit-test--invoke args)))
              (should result)
              (should (equal (plist-get result :stdout)
                             (gitoxide-magit-test--git-bytes
                              dir "log" "--format=%h %s" rev "--"))))))))))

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

(ert-deftest gitoxide-magit-test-describe-contains ()
  "Compare describe --contains output with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (commits (plist-get fixture :commits))
           (c1 (nth 0 commits))
           (c2 (nth 1 commits))
           (c3 (nth 2 commits))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false"
                      "-c" "color.diff=false"
                      "-c" "diff.noPrefix=false")))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (dolist (rev (list c1 c2 c3 "HEAD"))
        (let* ((args (append globals (list "describe" "--contains" rev)))
               (expected (gitoxide-magit-test--git-result
                          dir "describe" "--contains" rev))
               (result (gitoxide-magit-test--invoke args)))
          (should result)
          (should (eql (plist-get result :status)
                       (plist-get expected :status)))
          (should (equal (plist-get result :stdout)
                         (plist-get expected :stdout)))
          (if (zerop (plist-get expected :status))
              (should (string-empty-p (plist-get result :stderr)))
            (should (eq (plist-get result :trusted) t))
            (should (equal (plist-get result :stderr)
                           (plist-get expected :stderr))))))
      (gitoxide-test--git dir "tag" "ORIG_HEAD" c2)
      (write-region (concat c1 "\n") nil
                    (expand-file-name ".git/ORIG_HEAD" dir) nil 'quiet)
      (let* ((args (append globals (list "describe" "--contains" c2)))
             (expected (gitoxide-magit-test--git-result
                        dir "describe" "--contains" c2))
             (result (gitoxide-magit-test--invoke args)))
        (should result)
        (should (equal (plist-get result :stdout)
                       (plist-get expected :stdout)))
        (should (string-prefix-p "tags/ORIG_HEAD"
                                 (plist-get result :stdout)))))))

(ert-deftest gitoxide-magit-test-name-rev ()
  "Compare name-rev output with Git across Magit shapes."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (commits (plist-get fixture :commits))
           (c1 (nth 0 commits))
           (c2 (nth 1 commits))
           (c3 (nth 2 commits))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false"
                      "-c" "color.diff=false"
                      "-c" "diff.noPrefix=false")))
      (gitoxide-test--git dir "update-ref" "refs/remotes/origin/main" c2)
      (gitoxide-test--git dir "symbolic-ref" "refs/remotes/origin/HEAD"
                          "refs/remotes/origin/main")
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (dolist (case (list
                     (list nil nil c1)
                     (list nil nil (substring c2 0 7))
                     (list "refs/heads/*" t c1)
                     (list "refs/heads/*" t (substring c2 0 7))
                     (list "refs/heads/*" nil c1)
                     (list "refs/heads/*" t c3)
                     (list "refs/tags/*" t c1)
                     (list "refs/tags/*" t (substring c2 0 7))
                     (list "refs/tags/*" t c3)
                     (list "refs/tags/*" t "v1")
                     (list nil nil "v1")
                     (list "refs/remotes/*" t c1)
                     (list "refs/remotes/*" t c2)
                     (list "refs/heads/feature" t c1)
                     (list "refs/tags/v1" t c2)))
        (pcase-let* ((`(,pattern ,anchored ,rev) case)
                     (options
                      (append
                       (when pattern (list (concat "--refs=" pattern)))
                       (when (and pattern anchored)
                         (list "--exclude=*/HEAD"
                               (concat "--exclude=*/" pattern)))
                       (list rev)))
                     (git-args (append '("name-rev" "--name-only"
                                         "--no-undefined")
                                       options))
                     (args (append globals git-args))
                     (expected (apply #'gitoxide-magit-test--git-result
                                      dir git-args))
                     (result (gitoxide-magit-test--invoke args)))
          (should result)
          (should (eql (plist-get result :status)
                       (plist-get expected :status)))
          (should (equal (plist-get result :stdout)
                         (plist-get expected :stdout)))
          (if (zerop (plist-get expected :status))
              (should (string-empty-p (plist-get result :stderr)))
            (should (eq (plist-get result :trusted) t))
            (should (equal (plist-get result :stderr)
                           (plist-get expected :stderr))))))
      (gitoxide-test--git dir "update-ref" "refs/remotes/origin/v1"
                          (plist-get fixture :tag-oid))
      (should-error
       (gitoxide-magit-test--invoke
        (append globals '("name-rev" "--name-only" "--no-undefined"
                          "v1")))))))

(ert-deftest gitoxide-magit-test-describe-unsupported ()
  "Reject grafts, ambiguous revisions and top-level ref collisions."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (commits (plist-get fixture :commits))
           (c1 (nth 0 commits))
           (c2 (nth 1 commits))
           (head (plist-get fixture :head))
           (default-directory dir))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (let ((grafts (expand-file-name ".git/info/grafts" dir)))
        (make-directory (file-name-directory grafts) t)
        (write-region (concat head "\n") nil grafts nil 'quiet)
        (should-error (gitoxide-magit-test--invoke
                       (list "describe" "--contains" c1)))
        (delete-file grafts))
      (gitoxide-test--git dir "branch" "ambig" c2)
      (gitoxide-test--git dir "tag" "ambig" c2)
      (should-error (gitoxide-magit-test--invoke
                     (list "describe" "--contains" "ambig")))
      (should-error (gitoxide-magit-test--invoke
                     (list "describe" "--contains" "ambig~1")))
      (gitoxide-test--git dir "update-ref" "refs/foo" c1)
      (gitoxide-test--git dir "tag" "foo" head)
      (make-directory (expand-file-name ".git/tags" dir) t)
      (write-region (concat head "\n") nil
                    (expand-file-name ".git/tags/foo" dir) nil 'quiet)
      (let* ((expected (gitoxide-magit-test--git-result
                        dir "describe" "--contains" head))
             (result (gitoxide-magit-test--invoke
                      (list "describe" "--contains" head))))
        (should result)
        (should (equal (plist-get result :stdout)
                       (plist-get expected :stdout)))
        (should (equal (plist-get result :stdout)
                       "refs/tags/foo\n"))))))

(ert-deftest gitoxide-magit-test-describe-merge ()
  "Compare describe --contains paths across a merge."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (commits (plist-get fixture :commits))
           (default-directory dir)
           (globals '("--no-pager"
                      "-c" "core.preloadIndex=true")))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (let* ((merge-info (gitoxide-test--add-merge fixture))
             (merge (plist-get merge-info :merge))
             (feature (plist-get merge-info :feature)))
        (gitoxide-test--git dir "tag" "mtag" merge)
        (dolist (rev (append commits (list feature merge)))
          (let* ((args (append globals (list "describe" "--contains" rev)))
                 (expected (gitoxide-magit-test--git-result
                            dir "describe" "--contains" rev))
                 (result (gitoxide-magit-test--invoke args)))
            (should result)
            (should (equal (plist-get result :stdout)
                           (plist-get expected :stdout)))))))))

(ert-deftest gitoxide-magit-test-describe-cache ()
  "Cache module and fallback failures for describe --contains."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (head (plist-get fixture :head))
           (default-directory dir)
           (args (list "describe" "--contains" head)))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (should (gitoxide-magit-test--invoke args))
      (should (= 1 (plist-get (gitoxide-magit-cache-stats) :misses)))
      (should (eq (plist-get (gitoxide-magit-test--invoke args) :trusted) t))
      (should (= 1 (plist-get (gitoxide-magit-cache-stats) :hits)))
      (gitoxide-test--git dir "tag" "next" head)
      (let ((result (gitoxide-magit-test--invoke args)))
        (should result)
        (should (= 0 (plist-get result :status)))
        (should (equal (plist-get result :stdout) "next\n")))
      (should (= 1 (plist-get (gitoxide-magit-cache-stats) :hits)))
      (should (= 2 (plist-get (gitoxide-magit-cache-stats) :misses))))))

(ert-deftest gitoxide-magit-test-describe-fallback ()
  "Serve trusted failures and cache external describe failures."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (head (plist-get fixture :head))
           (default-directory dir)
           (refresh-key (list (cons 0 0))))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (gitoxide-magit-mode 1)
      (unwind-protect
          (cl-letf (((symbol-function 'gitoxide-magit--refresh-key)
                     (lambda () refresh-key)))
            (let* ((fallback-called nil)
                   (stderr-file (make-temp-file
                                 "gitoxide-magit-test-stderr-"))
                   (fallback (lambda (&rest call)
                               (setq fallback-called t)
                               (list :fallback call))))
              (delete-file stderr-file)
              (unwind-protect
                  (with-temp-buffer
                    (should (= 128 (gitoxide-magit--around-process-git
                                    fallback (list t stderr-file)
                                    "describe" "--contains" head)))
                    (should (equal (buffer-string) ""))
                    (should (equal
                             (with-temp-buffer
                               (set-buffer-multibyte nil)
                               (insert-file-contents-literally stderr-file)
                               (buffer-string))
                             (format "fatal: cannot describe '%s'\n" head)))
                    (should-not fallback-called))
                (when (file-exists-p stderr-file)
                  (delete-file stderr-file))))
            (gitoxide-magit-clear-cache)
            (let* ((module-calls 0)
                   (external-calls 0)
                   (external
                    (lambda (destination &rest git-args)
                      (setq external-calls (1+ external-calls))
                      (apply #'process-file "git" nil destination nil
                             git-args))))
              (cl-letf (((symbol-function 'gitoxide-core-describe-contains)
                         (lambda (&rest _)
                           (setq module-calls (1+ module-calls))
                           (error "Unsupported"))))
                (should (= 128 (gitoxide-magit--around-process-git
                                external nil "describe" "--contains" head)))
                (should (= 1 module-calls))
                (should (= 1 external-calls))
                (should (= 1 (plist-get (gitoxide-magit-cache-stats) :entries)))
                (should (= 128 (gitoxide-magit--around-process-git
                                external nil "describe" "--contains" head)))
                (should (= 1 module-calls))
                (should (= 1 external-calls))
                (should (= 1 (plist-get (gitoxide-magit-cache-stats) :hits)))))
            (gitoxide-magit-clear-cache)
            (let* ((c3 (nth 2 (plist-get fixture :commits)))
                   (grafts (expand-file-name ".git/info/grafts" dir))
                   (external
                    (lambda (destination &rest git-args)
                      (apply #'process-file "git" nil destination nil
                             git-args))))
              (gitoxide-test--git dir "commit" "--allow-empty"
                                  "-m" "fourth")
              (let ((c4 (gitoxide-test--git-line dir "rev-parse" "HEAD")))
                (gitoxide-test--git dir "tag" "v2" c4)
                (make-directory (file-name-directory grafts) t)
                (write-region (concat c4 "\n") nil grafts nil 'quiet))
              (cl-letf (((symbol-function 'gitoxide-core-describe-contains)
                         (lambda (&rest _) (error "Unsupported"))))
                (let ((stderr-file (make-temp-file
                                    "gitoxide-magit-test-stderr-")))
                  (delete-file stderr-file)
                  (unwind-protect
                      (with-temp-buffer
                        (should (= 128
                                   (gitoxide-magit--around-process-git
                                    external (list t stderr-file)
                                    "describe" "--contains" c3)))
                        (with-temp-buffer
                          (set-buffer-multibyte nil)
                          (insert-file-contents-literally stderr-file)
                          (should (string-match-p
                                   "info/grafts is deprecated"
                                   (buffer-string)))
                          (should (string-match-p
                                   "fatal: cannot describe"
                                   (buffer-string)))))
                    (when (file-exists-p stderr-file)
                      (delete-file stderr-file)))))
              (delete-file grafts)
              (setq refresh-key (list (cons 0 0)))
              (with-temp-buffer
                (should (zerop (gitoxide-magit--around-process-git
                                external t
                                "describe" "--contains" c3)))
                (should (equal (buffer-string) "v2~1\n"))))
            (gitoxide-test--git dir "branch" "ambig"
                                (nth 1 (plist-get fixture :commits)))
            (gitoxide-test--git dir "tag" "ambig"
                                (nth 1 (plist-get fixture :commits)))
            (gitoxide-magit-clear-cache)
            (let* ((expected (gitoxide-magit-test--git-result
                              dir "describe" "--contains" "ambig"))
                   (stderr-file (make-temp-file
                                 "gitoxide-magit-test-stderr-"))
                   (external
                    (lambda (destination &rest git-args)
                      (apply #'process-file "git" nil destination nil
                             git-args))))
              (delete-file stderr-file)
              (unwind-protect
                  (with-temp-buffer
                    (should (eql (plist-get expected :status)
                                 (gitoxide-magit--around-process-git
                                  external (list t stderr-file)
                                  "describe" "--contains" "ambig")))
                    (should (equal (buffer-string)
                                   (plist-get expected :stdout)))
                    (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (insert-file-contents-literally stderr-file)
                      (should (equal (buffer-string)
                                     (plist-get expected :stderr)))))
                (when (file-exists-p stderr-file)
                  (delete-file stderr-file))))
            (gitoxide-magit-clear-cache)
            (let* ((seen nil)
                   (external
                    (lambda (_destination &rest _git-args)
                      (setq seen (list (eql fill-column 123)
                                       (equal (getenv "GITOXIDE_MAGIT_LOCAL")
                                              "yes")))
                      1)))
              (cl-letf (((symbol-function 'gitoxide-core-describe-contains)
                         (lambda (&rest _) (error "Unsupported"))))
                (with-temp-buffer
                  (setq-local fill-column 123)
                  (setq-local process-environment
                              (cons "GITOXIDE_MAGIT_LOCAL=yes"
                                    process-environment))
                  (should (= 1 (gitoxide-magit--around-process-git
                                external nil
                                "describe" "--contains" head)))
                  (should (equal seen '(t t))))))
            (gitoxide-magit-clear-cache)
            (let* ((calls 0)
                   (external (lambda (&rest _git-args)
                               (setq calls (1+ calls))
                               "Terminated")))
              (cl-letf (((symbol-function 'gitoxide-core-describe-contains)
                         (lambda (&rest _) (error "Unsupported"))))
                (should (equal (gitoxide-magit--around-process-git
                                external nil
                                "describe" "--contains" head)
                               "Terminated"))
                (should (= calls 1)))))
        (gitoxide-magit-mode -1)))))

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
            (let ((process-environment
                   (append '("GIT_CONFIG_SYSTEM=/tmp/system-gitconfig"
                             "GIT_CONFIG_NOSYSTEM=1"
                             "GIT_CONFIG_GLOBAL=/tmp/global-gitconfig"
                             "GIT_CONFIG_COUNT=1"
                             "GIT_CONFIG_KEY_0=log.showSignature"
                             "GIT_CONFIG_VALUE_0=false")
                           process-environment)))
              (should-not (gitoxide-magit--unsafe-environment-p))
              (should (gitoxide-magit--usable-p)))
            (let ((process-environment
                   (cons "GIT_CONFIG_PARAMETERS='log.showSignature=false'"
                         process-environment)))
              (should (gitoxide-magit--unsafe-environment-p))
              (should-not (gitoxide-magit--usable-p)))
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
        (let ((result (gitoxide-magit-test--invoke args)))
          (should result)
          (should (equal (plist-get result :stdout) (funcall expected))))))))

(ert-deftest gitoxide-magit-test-rev-parse-failures ()
  "Serve trusted negative rev-parse --verify and --short results."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true")))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (dolist (args (list (append globals '("rev-parse" "--verify"
                                             "refs/tags/missing"))
                          (append globals '("rev-parse" "--verify"
                                             "0070-0071^{commit}"))
                          (append globals '("rev-parse" "--short"
                                             "refs/tags/missing"))))
        (let* ((expected (apply #'gitoxide-magit-test--git-result
                                dir args))
               (result (gitoxide-magit-test--invoke args)))
          (should result)
          (should (eql (plist-get result :status)
                       (plist-get expected :status)))
          (should (equal (plist-get result :stdout)
                         (plist-get expected :stdout)))
          (should (equal (plist-get result :stderr)
                         (plist-get expected :stderr)))
          (should (eq (plist-get result :trusted) t)))))))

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
