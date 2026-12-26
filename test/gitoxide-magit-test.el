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

(defun gitoxide-magit-test--git-env-result (directory &rest args)
  "Run git in DIRECTORY with ARGS using the current environment.
Return status, stdout and stderr."
  (let ((default-directory directory)
        (stderr-file (make-temp-file "gitoxide-magit-test-stderr-")))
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

(defun gitoxide-magit-test--batch-eval (expression)
  "Evaluate EXPRESSION in a fresh Emacs batch process and return its value.
The module reads the process environment it was started with, not Emacs's
`process-environment', so environment-sensitive queries need a child Emacs."
  (let* ((emacs (expand-file-name invocation-name invocation-directory))
         (libraries (delq nil (list (locate-library "gitoxide-magit")
                                    (locate-library "gitoxide-core"))))
         (directories
          (delete-dups (mapcar #'file-name-directory libraries)))
         (arguments
          (append (list "--batch" "-Q")
                  (mapcan (lambda (directory)
                            (list "-L" directory))
                          directories)
                  (list "--eval"
                        (format "(let ((value %s)) (prin1 value))"
                                expression)))))
    (with-temp-buffer
      (let ((status (apply #'call-process emacs nil t nil arguments)))
        (unless (zerop status)
          (error "Batch Emacs failed with status %s: %s"
                 status (buffer-string)))
        (goto-char (point-min))
        (read (current-buffer))))))

(defun gitoxide-magit-test--assert-result (result expected)
  "Assert module RESULT matches external Git EXPECTED."
  (should result)
  (should (eql (plist-get result :status)
               (plist-get expected :status)))
  (should (equal (plist-get result :stdout)
                 (plist-get expected :stdout)))
  (should (equal (plist-get result :stderr)
                 (plist-get expected :stderr))))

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

(ert-deftest gitoxide-magit-test-for-each-ref-symref-short ()
  "Compare for-each-ref symref short format output with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (head (plist-get fixture :head))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false")))
      (gitoxide-test--git dir "update-ref" "refs/remotes/origin/main" head)
      (gitoxide-test--git dir "symbolic-ref" "refs/remotes/origin/HEAD"
                          "refs/remotes/origin/main")
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/alias"
                          "refs/heads/main")
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/chain"
                          "refs/heads/alias")
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/dangling"
                          "refs/heads/missing")
      (gitoxide-test--git dir "branch" "origin/main")
      (gitoxide-test--git dir "branch" "upstream")
      (gitoxide-test--git dir "update-ref" "refs/remotes/upstream/main" head)
      (gitoxide-test--git dir "symbolic-ref" "refs/remotes/upstream/HEAD"
                          "refs/remotes/upstream/main")
      (gitoxide-test--git dir "branch" "stash")
      (gitoxide-test--git dir "branch" "foo/bar")
      (gitoxide-test--git dir "tag" "foo/bar")
      (gitoxide-test--git dir "tag" "main")
      (gitoxide-test--git dir "tag" "feature")
      (gitoxide-test--git dir "update-ref" "refs/heads/nested/topic" head)
      (gitoxide-test--git dir "update-ref" "refs/stash" head)
      (gitoxide-test--git dir "update-ref" "refs/foo/bar" head)
      (gitoxide-test--git dir "update-ref" "refs/notes/commits" head)
      (clrhash gitoxide-magit--repositories)
      (dolist (pattern '("refs/heads" "refs/remotes" "refs/tags"
                         "refs/remotes/origin/HEAD" "refs/stash"
                         "refs/foo/bar" "refs/notes/commits"))
        (let* ((args (append globals
                             (list "for-each-ref"
                                   "--format=%(symref)%(refname:short)"
                                   pattern)))
               (expected (apply #'gitoxide-magit-test--git-bytes
                                dir args))
               (result (gitoxide-magit-test--invoke args)))
          (should result)
          (should (equal (plist-get result :stdout) expected))))
      (should-not (gitoxide-magit-test--invoke
                   (append globals
                           '("for-each-ref"
                             "--format=%(symref)%(refname:short)"
                             "--sort=refname")))))))

(ert-deftest gitoxide-magit-test-for-each-ref-count ()
  "Compare for-each-ref --count output for supported formats with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (head (plist-get fixture :head))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false")))
      (gitoxide-test--git dir "update-ref" "refs/bugs/b1" head)
      (gitoxide-test--git dir "update-ref" "refs/bugs/b2" head)
      (gitoxide-test--git dir "update-ref" "refs/bugs/b3" head)
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/alias"
                          "refs/heads/main")
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/dangling"
                          "refs/heads/missing")
      (clrhash gitoxide-magit--repositories)
      (dolist (args
               '(("for-each-ref" "--count=1" "refs/bugs")
                 ("for-each-ref" "--count=2" "refs/bugs")
                 ("for-each-ref" "--count=0" "refs/bugs")
                 ("for-each-ref" "--count=2" "refs/heads")
                 ("for-each-ref" "--count=2"
                   "--format=%(refname)" "refs/bugs")
                 ("for-each-ref" "--format=%(refname)"
                   "--count=2" "refs/bugs")
                 ("for-each-ref" "--count=1"
                   "--format=%(symref)%(refname:short)" "refs/heads")
                 ("for-each-ref" "--format=%(symref)%(refname:short)"
                   "--count=2" "refs/heads")))
        (let* ((full (append globals args))
               (expected (apply #'gitoxide-magit-test--git-bytes
                                dir full))
               (result (gitoxide-magit-test--invoke full)))
          (should result)
          (should (equal (plist-get result :stdout) expected))))
      (should-not (gitoxide-magit-test--invoke
                   (append globals
                           '("for-each-ref" "--count=-1" "refs/bugs"))))
      (should-not (gitoxide-magit-test--invoke
                   (append globals
                           '("for-each-ref" "--count=x" "refs/bugs")))))))

(ert-deftest gitoxide-magit-test-for-each-ref-sort-version ()
  "Compare version-sorted for-each-ref output with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false")))
      (dolist (tag '("v1.0.0" "v1.0.0-rc1" "v1.0.0-rc2" "v1.0.0-alpha"
                     "v1.0.2" "v1.0.10" "v1.1" "v2" "v1.01" "v1.1.0"))
        (gitoxide-test--git dir "tag" tag))
      (clrhash gitoxide-magit--repositories)
      (dolist (args
               '(("for-each-ref"
                  "--format=%(symref)%(refname:short)"
                  "--sort=-version:refname" "refs/tags")
                 ("for-each-ref"
                  "--format=%(symref)%(refname:short)"
                  "--sort=version:refname" "refs/tags")
                 ("for-each-ref" "--format=%(refname)"
                  "--sort=-version:refname" "refs/tags")
                 ("for-each-ref" "--sort=-version:refname" "refs/tags")
                 ("for-each-ref" "--sort=-version:refname"
                  "--count=3" "refs/tags")))
        (let* ((full (append globals args))
               (expected (apply #'gitoxide-magit-test--git-bytes
                                dir full))
               (result (gitoxide-magit-test--invoke full)))
          (should result)
          (should (equal (plist-get result :stdout) expected)))))))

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
              ((symbol-function 'gitoxide-magit--outside-repository-p)
               (lambda () nil))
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

(ert-deftest gitoxide-magit-test-log-mailmap ()
  "Map log identities through .mailmap, mailmap.file and mailmap.blob."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (default-directory dir)
           (globals '("--no-pager"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false"
                      "-c" "color.diff=false"
                      "-c" "diff.noPrefix=false"))
           (format "%an|%ae|%aN|%aE|%cn|%ce|%cN|%cE")
           (log-args (lambda (extra)
                       (append globals
                               (delq nil (list "log"
                                               (concat "--format=" format)
                                               extra "--")))))
           (check-log (lambda (extra)
                        (let* ((args (funcall log-args extra))
                               (result (gitoxide-magit-test--invoke args)))
                          (should result)
                          (should (equal (plist-get result :stdout)
                                         (apply #'gitoxide-magit-test--git-bytes
                                                dir args)))))))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (let ((gitoxide-test--date "1700000300 +0000"))
        (gitoxide-test--git dir "-c" "user.name=Other Name"
                            "-c" "user.email=Other@Example.Com"
                            "commit" "--allow-empty" "-m" "other\n"))
      (write-region
       (concat "Canonical User <canonical@example.com> Test User <test@example.com>\n"
               "Mapped Other <other@example.com>\n")
       nil (expand-file-name ".mailmap" dir) nil 'quiet)
      (dolist (extra '(nil "--use-mailmap"))
        (funcall check-log extra))
      (delete-file (expand-file-name ".mailmap" dir))
      (write-region
       "Root Map <root@example.com> Test User <test@example.com>\n"
       nil (expand-file-name "root.map" dir) nil 'quiet)
      (gitoxide-test--git dir "config" "mailmap.file" "root.map")
      (funcall check-log nil)
      (write-region
       "Updated Map <updated@example.com> Test User <test@example.com>\n"
       nil (expand-file-name "root.map" dir) nil 'quiet)
      (funcall check-log nil)
      (gitoxide-test--git dir "config" "mailmap.file"
                          (expand-file-name "root.map" dir))
      (funcall check-log nil)
      (gitoxide-test--git dir "config" "--unset" "mailmap.file")
      (write-region
       "Blob Map <blob@example.com> Test User <test@example.com>\n"
       nil (expand-file-name "blob.map" dir) nil 'quiet)
      (let ((blob (gitoxide-test--git-line dir "hash-object" "-w" "blob.map")))
        (gitoxide-test--git dir "config" "mailmap.blob" blob)
        (funcall check-log nil))
      (let ((args (funcall log-args nil)))
        (gitoxide-magit-clear-cache)
        (gitoxide-test--git dir "config" "mailmap.blob" "HEAD")
        (should-error (gitoxide-magit-test--invoke args))
        (gitoxide-test--git dir "config" "mailmap.blob" "missing")
        (should-error (gitoxide-magit-test--invoke args))
        (gitoxide-test--git dir "config" "--unset" "mailmap.blob")
        (gitoxide-test--git dir "config" "mailmap.file" "missing.map")
        (should-error (gitoxide-magit-test--invoke args))))))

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

(ert-deftest gitoxide-magit-test-mode-without-magit-process ()
  "Enable the mode without requiring Magit's process library."
  (let ((original-require (symbol-function 'require)))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest args)
                 (if (eq feature 'magit-process)
                     (error "Unexpected require of magit-process")
                   (apply original-require feature args)))))
      (gitoxide-magit-mode 1)
      (unwind-protect
          (should (advice-member-p #'gitoxide-magit--around-process-git
                                   'magit-process-git))
        (gitoxide-magit-mode -1))))
  (should-not (advice-member-p #'gitoxide-magit--around-process-git
                               'magit-process-git)))

(ert-deftest gitoxide-magit-test-outside-repository-fallback ()
  "Fall back silently outside a Git repository."
  (let* ((dir (make-temp-file "gitoxide-magit-outside-" t))
         (default-directory (file-name-as-directory dir))
         (fallback (lambda (&rest args) (list :fallback args)))
         (messages nil))
    (unwind-protect
        (progn
          (clrhash gitoxide-magit--repositories)
          (cl-letf (((symbol-function 'message)
                     (lambda (format-string &rest arguments)
                       (push (apply #'format format-string arguments)
                             messages)))
                    ((symbol-function 'gitoxide-magit--usable-p)
                     (lambda () t)))
            (should (equal
                     (gitoxide-magit--around-process-git
                      fallback nil "rev-parse" "--show-toplevel")
                     '(:fallback (nil "rev-parse" "--show-toplevel")))))
          (should-not messages))
      (delete-directory dir t))))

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
            (write-region
             "Proper <proper@example.com> Test User <test@example.com>\n"
             nil (expand-file-name ".mailmap" dir) nil 'quiet)
            (with-temp-buffer
              (should (zerop (gitoxide-magit--around-process-git
                              fallback t "log" "--format=%aN" "HEAD" "--")))
              (should (equal (buffer-string) "Proper\nProper\nProper\n"))))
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

(ert-deftest gitoxide-magit-test-config-get-all ()
  "Compare config --get-all --include output with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false"
                      "-c" "color.diff=false"
                      "-c" "diff.noPrefix=false")))
      (gitoxide-test--git dir "config" "remote.origin.url" "first")
      (gitoxide-test--git dir "config" "--add" "remote.origin.url" "second")
      (gitoxide-test--git dir "config" "branch.dev.remote" "origin")
      (gitoxide-test--git dir "config" "status.showUntrackedFiles" "all")
      (let ((extra (expand-file-name ".git/extra.config" dir)))
        (write-region "[branch \"inc\"]\n remote = upstream\n"
                      nil extra nil 'quiet)
        (write-region "\n[include]\n path = extra.config\n"
                      nil (expand-file-name ".git/config" dir) t 'quiet))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (let ((queries
             (list
              '("config" "--local" "-z" "--get-all" "--include"
                "remote.origin.url")
              '("config" "--local" "-z" "--get-all" "--include"
                "remote.nil.url")
              '("config" "--local" "-z" "--get-all" "--include"
                "branch.dev.remote")
              '("config" "--local" "-z" "--get-all" "--include"
                "branch.master.remote")
              '("config" "-z" "--get-all" "--include"
                "status.showUntrackedFiles")
              '("config" "--local" "-z" "--get-all" "--include"
                "branch.inc.remote")
              '("config" "--local" "-z" "--get-all" "--include"
                "log.showSignature")
              '("config" "-z" "--get-all" "--include"
                "log.showSignature")
              '("config" "-z" "--get-all" "--include"
                "branch.dev.remote"))))
        (dolist (query queries)
          (let* ((args (append globals query))
                 (expected (apply #'gitoxide-magit-test--git-result dir args))
                 (result (gitoxide-magit-test--invoke args)))
            (gitoxide-magit-test--assert-result result expected)
            (when (eql (plist-get expected :status) 1)
              (should (eq (plist-get result :trusted) t)))))
      (let* ((key (propertize "remote.origin.url" 'face 'bold))
             (args (append globals
                           (list "config" "--local" "-z" "--get-all"
                                 "--include" key)))
             (expected (apply #'gitoxide-magit-test--git-result
                              dir (append globals
                                          '("config" "--local" "-z" "--get-all"
                                            "--include" "remote.origin.url"))))
             (result (gitoxide-magit-test--invoke args)))
        (gitoxide-magit-test--assert-result result expected))
      (let* ((args (append globals
                           '("config" "--local" "-z" "--get-all"
                             "--include" "remote.nil.url")))
             (before (plist-get (gitoxide-magit-cache-stats) :hits)))
        (should (gitoxide-magit-test--invoke args))
        (should (> (plist-get (gitoxide-magit-cache-stats) :hits) before)))
      (dolist (key '("bad key.val" "foo.123"))
        (should-not (gitoxide-magit-test--invoke
                     (append globals
                             (list "config" "-z" "--get-all"
                                   "--include" key)))))
      (let* ((args (append globals
                           '("config" "--local" "-z" "--get-all"
                             "--include" "foo..bar")))
             (expected (apply #'gitoxide-magit-test--git-result dir args))
             (result (gitoxide-magit-test--invoke args)))
        (gitoxide-magit-test--assert-result result expected))))))

(ert-deftest gitoxide-magit-test-config-bool ()
  "Compare config --bool --include queries with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"
                      "-c" "color.ui=false")))
      (gitoxide-test--git dir "config" "extensions.worktreeConfig" "true")
      (gitoxide-test--git dir "config" "test.bool" "yes")
      (write-region
       "\n[test]\n\timplicit\n\tinvalid = nope\n\tmulti = true\n\tmulti = false\n"
       nil (expand-file-name ".git/config" dir) t 'quiet)
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (dolist (query
               (list
                '("config" "--bool" "--include"
                  "extensions.worktreeConfig")
                '("config" "--bool" "--include" "test.bool")
                '("config" "--bool" "--include" "test.implicit")
                '("config" "--bool" "--include" "test.multi")
                '("config" "--bool" "--include" "test.missing")
                '("config" "--bool" "--include" "test.invalid")
                '("config" "--bool" "--include" "log.showSignature")))
        (let* ((args (append globals query))
               (expected (apply #'gitoxide-magit-test--git-result dir args))
               (result (gitoxide-magit-test--invoke args)))
          (gitoxide-magit-test--assert-result result expected)
          (when (or (/= (plist-get expected :status) 0)
                    (not (string-empty-p (plist-get expected :stderr))))
            (should (eq (plist-get result :trusted) t))))))))

(ert-deftest gitoxide-magit-test-config-global ()
  "Compare config --global --get-all --include with Git."
  (gitoxide-test-with-repo fixture
    (let* ((root (plist-get fixture :root))
           (dir (plist-get fixture :dir))
           (default-directory dir)
           (global-config (expand-file-name "global.config" root))
           (included-config (expand-file-name "included.config" root))
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"
                      "-c" "log.showSignature=false"))
           (process-environment
            (append (list (concat "GIT_CONFIG_GLOBAL=" global-config)
                          "GIT_CONFIG_NOSYSTEM=1"
                          "GIT_TERMINAL_PROMPT=0")
                    process-environment)))
      (write-region
       "[branch \"main\"]\n\trebase = interactive\n\tpushRemote = origin\n"
       nil global-config nil 'quiet)
      (write-region "[include]\n\tpath = included.config\n"
                    nil global-config t 'quiet)
      (write-region "[branch \"main\"]\n\trebase = included\n"
                    nil included-config nil 'quiet)
      (gitoxide-test--git dir "config" "branch.main.rebase" "local")
      (let* ((queries
              (list
               '("config" "--global" "-z" "--get-all" "--include"
                 "branch.main.rebase")
               '("config" "--global" "-z" "--get-all" "--include"
                 "branch.main.pushRemote")
               '("config" "--global" "-z" "--get-all" "--include"
                 "pull.rebase")))
             (args (mapcar (lambda (query) (append globals query))
                           queries))
             (expression
              (format
               "(progn (require 'gitoxide-magit)\n (let ((default-directory %S))\n (prin1 (mapcar (lambda (args)\n (funcall (gitoxide-magit--match args)))\n '%S))))"
               dir args))
             (results (gitoxide-magit-test--batch-eval expression)))
        (dolist (pair (cl-mapcar #'cons results args))
          (let ((expected
                 (apply #'gitoxide-magit-test--git-env-result
                        dir (cdr pair))))
            (gitoxide-magit-test--assert-result (car pair) expected)
            (when (eql (plist-get expected :status) 1)
              (should (eq (plist-get (car pair) :trusted) t)))))))))

(ert-deftest gitoxide-magit-test-symbolic-ref-full ()
  "Compare symbolic-ref output and failures with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (head (plist-get fixture :head))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true")))
      (gitoxide-test--git dir "update-ref" "refs/remotes/origin/main" head)
      (gitoxide-test--git dir "symbolic-ref" "refs/remotes/origin/HEAD"
                          "refs/remotes/origin/main")
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (gitoxide-test--git dir "symbolic-ref" "refs/remotes/origin/dangling"
                          "refs/remotes/origin/missing")
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/alias"
                          "refs/heads/main")
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/alias2"
                          "refs/heads/alias")
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/b1"
                          "refs/heads/missing")
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/b2"
                          "refs/heads/b1")
      (dolist (reference '("refs/remotes/origin/HEAD"
                           "refs/remotes/origin/dangling"
                           "refs/remotes/upstream/HEAD"
                           "refs/heads/main"
                           "refs/heads/alias"
                           "refs/heads/alias2"
                           "refs/heads/b2"))
        (let* ((args (append globals (list "symbolic-ref" reference)))
               (expected (apply #'gitoxide-magit-test--git-result dir args))
               (result (gitoxide-magit-test--invoke args)))
          (gitoxide-magit-test--assert-result result expected)
          (when (/= (plist-get expected :status) 0)
            (should (eq (plist-get result :trusted) t)))))
      (should-not (gitoxide-magit-test--invoke
                   (append globals '("symbolic-ref" "bad..name")))))))

(ert-deftest gitoxide-magit-test-rev-parse-verify-ref ()
  "Compare rev-parse --verify ref modes with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (head (plist-get fixture :head))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true")))
      (gitoxide-test--git dir "config" "remote.origin.url" ".")
      (gitoxide-test--git dir "config" "remote.origin.fetch"
                          "+refs/heads/*:refs/remotes/origin/*")
      (gitoxide-test--git dir "update-ref" "refs/remotes/origin/main" head)
      (gitoxide-test--git dir "config" "branch.main.remote" "origin")
      (gitoxide-test--git dir "config" "branch.main.merge"
                          "refs/heads/main")
      (gitoxide-test--git dir "symbolic-ref" "refs/remotes/origin/HEAD"
                          "refs/remotes/origin/main")
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/alias"
                          "refs/heads/main")
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/alias2"
                          "refs/heads/alias")
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/b1"
                          "refs/heads/missing")
      (gitoxide-test--git dir "symbolic-ref" "refs/heads/b2"
                          "refs/heads/b1")
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (dolist (query (list
                      '("rev-parse" "--verify" "--abbrev-ref"
                        "main@{upstream}")
                      '("rev-parse" "--verify" "--abbrev-ref" "HEAD")
                      '("rev-parse" "--verify" "--abbrev-ref" "main")
                      '("rev-parse" "--verify" "--abbrev-ref" "v1")
                      '("rev-parse" "--verify" "--symbolic-full-name"
                        "main@{upstream}")
                      '("rev-parse" "--verify" "--symbolic-full-name"
                        "HEAD")
                      '("rev-parse" "--verify" "--symbolic-full-name"
                        "main")
                      '("rev-parse" "--verify" "--symbolic-full-name"
                        "refs/tags/v1")
                      '("rev-parse" "--verify" "--symbolic-full-name"
                        "refs/remotes/origin/HEAD")
                      '("rev-parse" "--verify" "--abbrev-ref"
                        "refs/remotes/origin/HEAD")
                      '("rev-parse" "--verify" "--symbolic-full-name"
                        "refs/heads/alias2")
                      '("rev-parse" "--verify" "--abbrev-ref"
                        "refs/heads/alias2")
                      '("rev-parse" "--verify" "--symbolic-full-name"
                        "Head")
                      '("rev-parse" "--verify" "--abbrev-ref" "missing")))
        (let* ((args (append globals query))
               (expected (apply #'gitoxide-magit-test--git-result dir args))
               (result (gitoxide-magit-test--invoke args)))
          (gitoxide-magit-test--assert-result result expected)
          (when (/= (plist-get expected :status) 0)
            (should (eq (plist-get result :trusted) t)))))
      (gitoxide-test--git dir "branch" "no-upstream")
      (should-not (gitoxide-magit-test--invoke
                   (append globals
                           '("rev-parse" "--verify" "--abbrev-ref"
                             "no-upstream@{upstream}"))))
      (should-not (gitoxide-magit-test--invoke
                   (append globals
                           '("rev-parse" "--verify" "--symbolic-full-name"
                             "HEAD~0"))))
      (should-not (gitoxide-magit-test--invoke
                   (append globals
                           '("rev-parse" "--verify" "--symbolic-full-name"
                             "refs/heads/b2"))))
      (gitoxide-test--git dir "checkout" "-q" "--detach" "HEAD")
      (dolist (flag '("--abbrev-ref" "--symbolic-full-name"))
        (let* ((args (append globals
                             (list "rev-parse" "--verify" flag "HEAD")))
               (expected (apply #'gitoxide-magit-test--git-result dir args))
               (result (gitoxide-magit-test--invoke args)))
          (gitoxide-magit-test--assert-result result expected))))))

(ert-deftest gitoxide-magit-test-merge-base-is-ancestor ()
  "Compare merge-base --is-ancestor statuses with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true")))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (dolist (pair '( ("feature" "HEAD") ("HEAD" "feature")
                       ("HEAD" "HEAD") ("v1" "HEAD")))
        (let* ((args (append globals
                             (list "merge-base" "--is-ancestor"
                                   (car pair) (cadr pair))))
               (expected (apply #'gitoxide-magit-test--git-result dir args))
               (result (gitoxide-magit-test--invoke args)))
          (gitoxide-magit-test--assert-result result expected)
          (should (eq (plist-get result :trusted) t))))
      (should-not (gitoxide-magit-test--invoke
                   (append globals
                           '("merge-base" "--is-ancestor" "missing" "HEAD")))))))

(ert-deftest gitoxide-magit-test-ls-files-error-unmatch ()
  "Compare ls-files --error-unmatch output and errors with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (alpha (expand-file-name "alpha.txt" dir))
           (notes (expand-file-name "notes.txt" dir))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true")))
      (write-region "new\n" nil notes nil 'quiet)
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (dolist (path (list alpha notes "notes.txt" "alpha.txt"))
        (let* ((args (append globals
                             (list "ls-files" "--error-unmatch" "--" path)))
               (expected (apply #'gitoxide-magit-test--git-result dir args))
               (result (gitoxide-magit-test--invoke args)))
          (gitoxide-magit-test--assert-result result expected)
          (when (/= (plist-get expected :status) 0)
            (should (eq (plist-get result :trusted) t)))))
      (let ((args (append globals
                          (list "ls-files" "--error-unmatch" "--" notes))))
        (gitoxide-test--git dir "add" "notes.txt")
        (let ((result (gitoxide-magit-test--invoke args)))
          (should (= (plist-get result :status) 0))
          (should (equal (plist-get result :stdout) "notes.txt\n"))))
      (let ((subdir (expand-file-name "dir" dir)))
        (dolist (path (list alpha "beta.txt"))
          (let* ((args (append globals
                               (list "ls-files" "--error-unmatch" "--" path)))
                 (default-directory subdir)
                 (expected (apply #'gitoxide-magit-test--git-result
                                  subdir args))
                 (result (gitoxide-magit-test--invoke args)))
            (gitoxide-magit-test--assert-result result expected))))
      (let ((tab-name "tab\tname.txt")
            (utf8-name (unibyte-string ?c ?a ?f #xc3 #xa9 ?. ?t ?x ?t)))
        (write-region "tab\n" nil (expand-file-name tab-name dir) nil 'quiet)
        (write-region "utf8\n" nil (expand-file-name utf8-name dir) nil 'quiet)
        (gitoxide-test--git dir "add" ".")
        (make-symbolic-link "dir" (expand-file-name "link" dir))
        (dolist (path (list "link/beta.txt"
                            (expand-file-name "link/beta.txt" dir)
                            "alpha.txt/"))
          (let* ((args (append globals
                               (list "ls-files" "--error-unmatch" "--" path)))
                 (expected (apply #'gitoxide-magit-test--git-result dir args))
                 (result (gitoxide-magit-test--invoke args)))
            (gitoxide-magit-test--assert-result result expected)))
        (dolist (path (list tab-name utf8-name))
          (let* ((args (append globals
                               (list "ls-files" "--error-unmatch" "--" path)))
                 (expected (apply #'gitoxide-magit-test--git-result dir args))
                 (result (gitoxide-magit-test--invoke args)))
            (gitoxide-magit-test--assert-result result expected)))
        (gitoxide-test--git dir "config" "core.quotePath" "false")
        (let* ((args (append globals
                             (list "ls-files" "--error-unmatch" "--"
                                   utf8-name)))
               (expected (apply #'gitoxide-magit-test--git-result dir args))
               (result (gitoxide-magit-test--invoke args)))
          (gitoxide-magit-test--assert-result result expected))
        (gitoxide-test--git dir "config" "--unset" "core.quotePath")
        (should-not (gitoxide-magit-test--invoke
                     '("ls-files" "--error-unmatch" "--" "*.txt")))
        (should-not (gitoxide-magit-test--invoke
                     (append globals '("ls-files" "--error-unmatch" "--"
                                       "dir/"))))))))

(ert-deftest gitoxide-magit-test-describe-long-tags ()
  "Compare describe --long --tags output with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (c1 (nth 0 (plist-get fixture :commits)))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true")))
      (let ((gitoxide-test--date "1700000050 +0000"))
        (gitoxide-test--git dir "tag" "-a" "volder" "-m" "older"
                            (nth 1 (plist-get fixture :commits))))
      (gitoxide-test--git dir "tag" "v1-light"
                          (nth 1 (plist-get fixture :commits)))
      (gitoxide-test--git dir "tag" "atag" c1)
      (gitoxide-test--git dir "tag" "ztag" c1)
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (dolist (query (list
                      '("describe" "--long" "--tags")
                      '("describe" "--long" "--tags" "main")
                      (list "describe" "--long" "--tags" c1)))
        (let* ((args (append globals query))
               (expected (apply #'gitoxide-magit-test--git-result dir args))
               (result (gitoxide-magit-test--invoke args)))
          (gitoxide-magit-test--assert-result result expected)
          (when (/= (plist-get expected :status) 0)
            (should (eq (plist-get result :trusted) t)))))
      (gitoxide-test--git dir "tag" "-d" "v1" "light" "volder" "v1-light"
                          "atag" "ztag")
      (let* ((args (append globals '("describe" "--long" "--tags")))
             (expected (apply #'gitoxide-magit-test--git-result dir args))
             (result (gitoxide-magit-test--invoke args)))
        (gitoxide-magit-test--assert-result result expected)
        (should (eq (plist-get result :trusted) t))))))

(ert-deftest gitoxide-magit-test-worktree-list ()
  "Compare worktree list --porcelain -z output with Git."
  (gitoxide-test-with-repo fixture
    (let* ((root (plist-get fixture :root))
           (dir (plist-get fixture :dir))
           (linked (expand-file-name "linked" root))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"))
           (args (append globals '("worktree" "list" "--porcelain" "-z"))))
      (gitoxide-test--git dir "worktree" "add" "-q" "-b" "other" linked)
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (let* ((expected (apply #'gitoxide-magit-test--git-bytes dir args))
             (result (gitoxide-magit-test--invoke args)))
        (should result)
        (should (equal (plist-get result :stdout) expected)))
      (gitoxide-test--git dir "worktree" "lock" "--reason" "busy" linked)
      (let* ((expected (apply #'gitoxide-magit-test--git-bytes dir args))
             (result (gitoxide-magit-test--invoke args)))
        (should result)
        (should (equal (plist-get result :stdout) expected)))
      (gitoxide-test--git linked "checkout" "-q" "--detach" "HEAD")
      (let* ((expected (apply #'gitoxide-magit-test--git-bytes dir args))
             (result (gitoxide-magit-test--invoke args)))
        (should result)
        (should (equal (plist-get result :stdout) expected)))
      (let ((linked2 (expand-file-name "linked2" root)))
        (gitoxide-test--git dir "worktree" "add" "-q" "-b" "other2" linked2)
        (let* ((expected (apply #'gitoxide-magit-test--git-bytes dir args))
               (result (gitoxide-magit-test--invoke args)))
          (should result)
          (should (equal (plist-get result :stdout) expected))))
      (let ((bare (expand-file-name "bare" root))
            (empty (expand-file-name "empty" root)))
        (make-directory bare)
        (make-directory empty)
        (gitoxide-test--git bare "init" "-q" "--bare")
        (gitoxide-test--git empty "init" "-q" "-b" "main")
        (dolist (directory (list bare empty))
          (let ((default-directory directory))
            (clrhash gitoxide-magit--repositories)
            (let* ((expected (apply #'gitoxide-magit-test--git-bytes
                                    directory args))
                   (result (gitoxide-magit-test--invoke args)))
              (should result)
              (should (equal (plist-get result :stdout) expected)))))))))

(ert-deftest gitoxide-magit-test-reflog-stash ()
  "Compare stash reflog output with Git."
  (gitoxide-test-with-repo fixture
    (let* ((dir (plist-get fixture :dir))
           (default-directory dir)
           (globals '("--no-pager" "--literal-pathspecs"
                      "-c" "core.preloadIndex=true"))
           (args (append globals
                         '("reflog"
                           "--format=%gd%x00%aN%x00%at%x00%gs"
                           "refs/stash"))))
      (clrhash gitoxide-magit--repositories)
      (gitoxide-magit-clear-cache)
      (should-not (gitoxide-magit-test--invoke args))
      (gitoxide-test--write-file (expand-file-name "alpha.txt" dir)
                                 "changed\n")
      (gitoxide-test--git dir "stash" "push" "-q" "-m" "stash one")
      (let* ((expected (apply #'gitoxide-magit-test--git-bytes dir args))
             (result (gitoxide-magit-test--invoke args)))
        (should result)
        (should (equal (plist-get result :stdout) expected)))
      (gitoxide-test--write-file (expand-file-name "alpha.txt" dir)
                                 "changed twice\n")
      (gitoxide-test--git dir "stash" "push" "-q" "-m" "stash two")
      (let* ((expected (apply #'gitoxide-magit-test--git-bytes dir args))
             (result (gitoxide-magit-test--invoke args)))
        (should result)
        (should (equal (plist-get result :stdout) expected)))
      (write-region "Proper <proper@example.com> Test <test@example.com>\n"
                    nil (expand-file-name ".mailmap" dir) nil 'quiet)
      (should-not (gitoxide-magit-test--invoke args)))))

(ert-deftest gitoxide-magit-test-allowlist ()
  "Serve known unsupported shapes silently through external fallback."
  (dolist (args (list
                 '("diff" "--ita-visible-in-index" "--cached"
                   "--no-ext-diff" "--ignore-submodules=none" "--no-prefix" "--")
                 '("diff" "--ita-visible-in-index" "--no-ext-diff"
                   "--ignore-submodules=none" "--no-prefix" "--")
                 '("show" "--ita-visible-in-index" "-p" "--format="
                   "--no-prefix" "--numstat" "--stat" "--no-ext-diff"
                   "master^{commit}" "--")
                 '("status" "-z")
                 '("status" "-z" "emacs/nagy-exwm.el")
                 '("status" "-z" "--porcelain" "--untracked-files=normal" "--")
                 '("update-index" "--refresh")))
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (push (apply #'format format-string arguments) messages))))
        (should-not (gitoxide-magit--match args)))
      (should-not messages))))

(provide 'gitoxide-magit-test)
;;; gitoxide-magit-test.el ends here
