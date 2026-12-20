;;;; HOME=$(mktemp -d) sbcl --noinform --non-interactive --load tests/test-git-core.lisp
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix/git-core)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.git-core-test
  (:use #:cl #:generix.git #:generix.test-helpers))
(in-package #:generix.git-core-test)

(defmacro check (name form) `(run-check ,name ,form))

(defun write-text-file (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out)))

(defun read-text-file (path)
  (with-open-file (in path :external-format :utf-8)
    (let ((buf (make-string (file-length in))))
      (read-sequence buf in)
      buf)))

(defun git-must (dir &rest args)
  (multiple-value-bind (out err code)
      (git-run dir args)
    (unless (zerop code)
      (error "git ~{~A~^ ~} failed (~D): ~A" args code err))
    out))

(with-checks ("generix/git-core")

  ;;; 1. Ref validation (option injection & illegal ref sequences)
  (check "git-valid-ref-p accepts clean branch names"
         (and (git-valid-ref-p "main")
              (git-valid-ref-p "feat/git-workbench-phase0")
              (git-valid-ref-p "release/v1.2.3")))
  (check "git-valid-ref-p rejects option injection and illegal patterns"
         (and (not (git-valid-ref-p ""))
              (not (git-valid-ref-p "-f"))
              (not (git-valid-ref-p "--upload-pack=evil"))
              (not (git-valid-ref-p "a..b"))
              (not (git-valid-ref-p "HEAD@{1}"))
              (not (git-valid-ref-p "foo.lock"))
              (not (git-valid-ref-p "bad branch"))
              (not (git-valid-ref-p "/leading"))))

  ;;; 2. Intraline word-diff
  (multiple-value-bind (dr ar)
      (compute-intraline-diff "(defun compute-ramp (base-rgba)"
                              "(defun compute-bevel-ramp (base-rgba)")
    (check "compute-intraline-diff pinpoints changed token"
           (and (= 1 (length dr))
                (= 1 (length ar))
                (string= "compute-ramp" (subseq "(defun compute-ramp (base-rgba)" (caar dr) (cdar dr)))
                (string= "compute-bevel-ramp" (subseq "(defun compute-bevel-ramp (base-rgba)" (caar ar) (cdar ar))))))

  (multiple-value-bind (dr ar)
      (compute-intraline-diff "identical line" "identical line")
    (check "compute-intraline-diff returns NIL/NIL on identical lines"
           (and (null dr) (null ar))))

  (multiple-value-bind (dr ar)
      (compute-intraline-diff "alpha beta gamma" "12345 67890 !@#$%")
    (check "compute-intraline-diff suppresses noise when lines share < 20%"
           (and (null dr) (null ar))))

  ;;; 3. Unified diff parser (multi-file, binary, rename, no-newline)
  (let* ((sample (concatenate 'string
                   "diff --git a/src/foo.lisp b/src/foo.lisp" (string #\Newline)
                   "index 1111111..2222222 100644" (string #\Newline)
                   "--- a/src/foo.lisp" (string #\Newline)
                   "+++ b/src/foo.lisp" (string #\Newline)
                   "@@ -1,4 +1,5 @@ (defun greet)" (string #\Newline)
                   " (defun greet (name)" (string #\Newline)
                   "-  (format t \"Hello ~A\" name))" (string #\Newline)
                   "+  (format t \"Hello, ~A!\" name)" (string #\Newline)
                   "+  :ok)" (string #\Newline)
                   "\\ No newline at end of file" (string #\Newline)
                   "diff --git a/assets/icon.png b/assets/icon.png" (string #\Newline)
                   "Binary files a/assets/icon.png and b/assets/icon.png differ" (string #\Newline)))
         (files (parse-unified-diff sample)))
    (check "parse-unified-diff parses multi-file diff with binary file"
           (and (= 2 (length files))
                (string= "src/foo.lisp" (file-diff-new-path (first files)))
                (eq :lisp (file-diff-language (first files)))
                (= 2 (file-diff-added-count (first files)))
                (= 1 (file-diff-deleted-count (first files)))
                (file-diff-binary-p (second files))
                (eq :binary (file-diff-status (second files)))))
    (let* ((h (first (file-diff-hunks (first files))))
           (lines (git-hunk-lines h)))
      (check "parse-unified-diff tracks line numbers, intraline ranges, and no-newline"
             (and (= 4 (length lines))
                  (= 1 (diff-line-old-no (svref lines 0)))
                  (= 1 (diff-line-new-no (svref lines 0)))
                  (= 2 (diff-line-old-no (svref lines 1)))
                  (null (diff-line-new-no (svref lines 1)))
                  (not (null (diff-line-word-ranges (svref lines 1))))
                  (not (null (diff-line-word-ranges (svref lines 2))))
                  (diff-line-no-newline-p (svref lines 3))))))

  ;;; 4. Lisp enclosing-symbol outline resolver
  (let ((src #("(in-package #:demo)"
               ""
               "(defun alpha-fn (x)"
               "  (+ x 1))"
               ""
               "(defmethod beta-method ((self foo))"
               "  (let ((y 2))"
               "    (* y 3)))")))
    (check "resolve-lisp-enclosing-symbol finds DEFUN and DEFMETHOD"
           (and (string= "(defun alpha-fn)" (resolve-lisp-enclosing-symbol src 4))
                (string= "(defmethod beta-method)" (resolve-lisp-enclosing-symbol src 8)))))

  ;;; 5. Real temporary Git repository: status, worktrees, branches, commits, stashes, reflog,
  ;;;    async runner, AND partial line-range staging / unstaging / discarding!
  (with-temp-dir (dir "git-core-test-" :in "build/")
    (let* ((repo-dir (merge-pathnames "repo/" dir))
           (wt-dir (merge-pathnames "repo-wt-feat/" dir)))
      (ensure-directories-exist repo-dir)
      (git-must repo-dir "init" "-b" "main")
      (git-must repo-dir "config" "user.name" "Generix Test")
      (git-must repo-dir "config" "user.email" "test@generix.local")
      (git-must repo-dir "config" "commit.gpgsign" "false")

      ;; Commit 1: initial Lisp file
      (write-text-file (merge-pathnames "demo.lisp" repo-dir)
                       (format nil "(in-package #:cl-user)~%~%(defun calc (x)~%  (let ((a 1)~%        (b 2)~%        (c 3))~%    (+ x a b c)))~%"))
      (git-must repo-dir "add" "demo.lisp")
      (git-must repo-dir "commit" "-m" "Initial commit")

      ;; Check repo discovery & status
      (multiple-value-bind (root common-dir) (git-repo-root-for-path (merge-pathnames "demo.lisp" repo-dir))
        (check "git-repo-root-for-path resolves repo from nested file"
               (and (stringp root) (stringp common-dir) (plusp (length root)))))

      ;; Create untracked + modified files
      (write-text-file (merge-pathnames "notes.txt" repo-dir) "untracked note\n")
      (write-text-file (merge-pathnames "demo.lisp" repo-dir)
                       (format nil "(in-package #:cl-user)~%~%(defun calc (x)~%  (let ((a 10)~%        (b 20)~%        (c 30))~%    (+ x a b c)))~%"))

      (multiple-value-bind (repo files err) (git-status repo-dir)
        (check "git-status parses branch, modified, and untracked files"
               (and (null err)
                    (typep repo 'git-repo)
                    (string= "main" (git-repo-branch repo))
                    (= 2 (length files))
                    (some (lambda (f) (and (string= "demo.lisp" (git-file-path f))
                                           (git-file-unstaged-p f)
                                           (not (git-file-staged-p f))))
                          files)
                    (some (lambda (f) (and (string= "notes.txt" (git-file-path f))
                                           (git-file-untracked-p f)))
                          files))))

      ;; Diff with automatic Lisp outline annotation!
      (multiple-value-bind (diffs err trunc) (git-diff-file repo-dir "demo.lisp")
        (check "git-diff-file parses hunk and resolves Lisp enclosing defun"
               (and (null err) (not trunc) (= 1 (length diffs))
                    (= 1 (length (file-diff-hunks (first diffs))))
                    (string= "(defun calc)" (git-hunk-context-symbol (first (file-diff-hunks (first diffs)))))))

        ;; PARTIAL LINE-RANGE STAGE: stage ONLY the change to `a` (del line 1 & add line 4 in hunk)
        (let* ((hunk (first (file-diff-hunks (first diffs))))
               (lines (git-hunk-lines hunk))
               (del-a (position-if (lambda (dl) (and (eq :del (diff-line-kind dl))
                                                     (search "(a 1)" (diff-line-text dl))))
                                   lines))
               (add-a (position-if (lambda (dl) (and (eq :add (diff-line-kind dl))
                                                     (search "(a 10)" (diff-line-text dl))))
                                   lines))
               (patch (synthesize-hunk-patch hunk :selected-indices (list del-a add-a) :mode :stage)))
          (multiple-value-bind (ok apply-err) (git-apply-patch repo-dir patch :cached-p t)
            (let ((staged-content (git-must repo-dir "show" ":demo.lisp")))
              (check "synthesize-hunk-patch :stage stages ONLY selected lines into index"
                     (and ok (null apply-err)
                          (search "(a 10)" staged-content)
                          (search "(b 2)" staged-content)
                          (not (search "(b 20)" staged-content))))))))

      ;; PARTIAL LINE-RANGE UNSTAGE: stage all of demo.lisp, then unstage ONLY `b`
      (git-must repo-dir "add" "demo.lisp")
      (multiple-value-bind (sdiffs err) (git-diff-file repo-dir "demo.lisp" :staged-p t)
        (declare (ignore err))
        (let* ((hunk (first (file-diff-hunks (first sdiffs))))
               (lines (git-hunk-lines hunk))
               (del-b (position-if (lambda (dl) (and (eq :del (diff-line-kind dl))
                                                     (search "(b 2)" (diff-line-text dl))))
                                   lines))
               (add-b (position-if (lambda (dl) (and (eq :add (diff-line-kind dl))
                                                     (search "(b 20)" (diff-line-text dl))))
                                   lines))
               (patch (synthesize-hunk-patch hunk :selected-indices (list del-b add-b) :mode :unstage)))
          (multiple-value-bind (ok apply-err) (git-apply-patch repo-dir patch :cached-p t :reverse-p t)
            (let ((staged-content (git-must repo-dir "show" ":demo.lisp")))
              (check "synthesize-hunk-patch :unstage unstages ONLY selected lines from index"
                     (and ok (null apply-err)
                          (search "(a 10)" staged-content)
                          (search "(b 2)" staged-content)
                          (not (search "(b 20)" staged-content))
                          (search "(c 30)" staged-content)))))))

      ;; PARTIAL LINE-RANGE DISCARD: reset index, then discard ONLY `c` from worktree
      (git-must repo-dir "reset" "HEAD" "demo.lisp")
      (multiple-value-bind (udiffs err) (git-diff-file repo-dir "demo.lisp")
        (declare (ignore err))
        (let* ((hunk (first (file-diff-hunks (first udiffs))))
               (lines (git-hunk-lines hunk))
               (del-c (position-if (lambda (dl) (and (eq :del (diff-line-kind dl))
                                                     (search "(c 3)" (diff-line-text dl))))
                                   lines))
               (add-c (position-if (lambda (dl) (and (eq :add (diff-line-kind dl))
                                                     (search "(c 30)" (diff-line-text dl))))
                                   lines))
               (patch (synthesize-hunk-patch hunk :selected-indices (list del-c add-c) :mode :discard)))
          (multiple-value-bind (ok apply-err) (git-apply-patch repo-dir patch :reverse-p t)
            (let ((disk-content (read-text-file (merge-pathnames "demo.lisp" repo-dir))))
              (check "synthesize-hunk-patch :discard reverts ONLY selected lines in worktree"
                     (and ok (null apply-err)
                          (search "(a 10)" disk-content)
                          (search "(b 20)" disk-content)
                          (search "(c 3)" disk-content)
                          (not (search "(c 30)" disk-content))))))))

      ;; Stash, commits, reflog, branches, linked worktree
      (git-must repo-dir "stash" "push" "-m" "wip calc")
      (multiple-value-bind (stashes err) (git-list-stashes repo-dir)
        (check "git-list-stashes lists saved stash"
               (and (null err) (= 1 (length stashes))
                    (search "wip calc" (git-stash-message (first stashes))))))
      (git-must repo-dir "stash" "pop")

      (git-must repo-dir "worktree" "add" "-b" "feat/wt-test"
                (sb-ext:native-namestring wt-dir) "main")
      (write-text-file (merge-pathnames "extra.lisp" wt-dir) "(defun extra () 42)\n")
      (git-must wt-dir "add" "extra.lisp")
      (git-must wt-dir "commit" "-m" "Add extra in worktree")

      (multiple-value-bind (wts err) (git-list-worktrees repo-dir)
        (check "git-list-worktrees lists main and linked worktree with ahead count"
               (and (null err) (= 2 (length wts))
                    (some (lambda (w) (and (string= "main" (git-wt-branch w)) (git-wt-main-p w))) wts)
                    (some (lambda (w) (and (string= "feat/wt-test" (git-wt-branch w)) (= 1 (git-wt-ahead w)))) wts))))

      (multiple-value-bind (branches err) (git-list-branches repo-dir)
        (check "git-list-branches lists local branches and marks current"
               (and (null err) (= 2 (length branches))
                    (some (lambda (b) (and (string= "main" (git-branch-name b)) (git-branch-current-p b))) branches)
                    (some (lambda (b) (string= "feat/wt-test" (git-branch-name b))) branches))))

      (multiple-value-bind (commits err) (git-list-commits wt-dir :limit 10)
        (check "git-list-commits parses commit log with parents and subject"
               (and (null err) (= 2 (length commits))
                    (string= "Add extra in worktree" (git-commit-subject (first commits)))
                    (= 1 (length (git-commit-parents (first commits))))))
        (multiple-value-bind (cdiffs cerr) (git-diff-commit wt-dir (git-commit-sha (first commits)))
          (check "git-diff-commit parses commit diff"
                 (and (null cerr) (= 1 (length cdiffs))
                      (string= "extra.lisp" (file-diff-new-path (first cdiffs)))))))

      (multiple-value-bind (reflog err) (git-list-reflog repo-dir :limit 10)
        (check "git-list-reflog parses HEAD reflog entries"
               (and (null err) (plusp (length reflog))
                    (uiop:string-prefix-p "HEAD@{" (git-reflog-selector (first reflog))))))

      ;; Async channel execution test
      (let* ((ch (generix.async:make-async-channel))
             (thr (git-run-async repo-dir '("rev-parse" "--abbrev-ref" "HEAD") ch :branch :seq 7)))
        (sb-thread:join-thread thr)
        (let* ((msgs (generix.async:channel-drain ch))
               (msg (first msgs)))
          (check "git-run-async posts tagged seq reply to async channel"
                 (and (= 1 (length msgs))
                      (eq :branch (first msg))
                      (= 7 (second msg))
                      (string= "main" (string-trim '(#\Newline #\Return) (third msg)))
                      (null (fourth msg))))))

      ;; Clean up linked worktree before temp dir removal
      (git-must repo-dir "worktree" "remove" "--force" (sb-ext:native-namestring wt-dir))))

  ;;; 6. Agentic serialization & sensitive-file redaction
  (let* ((secret-diff (concatenate 'string
                        "diff --git a/.env b/.env" (string #\Newline)
                        "--- a/.env" (string #\Newline)
                        "+++ b/.env" (string #\Newline)
                        "@@ -1,1 +1,1 @@" (string #\Newline)
                        "-API_TOKEN=old" (string #\Newline)
                        "+API_TOKEN=supersecret123" (string #\Newline)))
         (fd (first (parse-unified-diff secret-diff)))
         (hunk (first (file-diff-hunks fd)))
         (pkt-fd (generix.agentic:serialize-for-agent fd :detail-level :full))
         (pkt-h (generix.agentic:serialize-for-agent hunk :detail-level :full)))
    (check "serialize-for-agent redacts sensitive .env diff contents"
           (and (null (generix.agentic:packet-body pkt-fd))
                (null (generix.agentic:packet-body pkt-h))
                (not (search "supersecret123" (generix.agentic:packet-markdown pkt-fd)))
                (not (search "supersecret123" (generix.agentic:packet-markdown pkt-h))))))

  ;;; 7. Exported docstring audit for generix.git
  (let ((missing nil)
        (pkg (find-package :generix.git)))
    (do-external-symbols (sym pkg)
      (let ((doc (or (and (fboundp sym) (documentation sym 'function))
                     (and (find-class sym nil) (documentation (find-class sym) t))
                     (documentation sym 'variable)
                     (documentation sym 'type))))
        (unless (and doc (plusp (length doc)))
          (push (symbol-name sym) missing))))
    (check (format nil "All exported generix.git symbols have docstrings (missing: ~S)" missing)
           (null missing))))
