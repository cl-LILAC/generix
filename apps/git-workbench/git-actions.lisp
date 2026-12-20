;;;; Package, mutating Git operations, multi-repo MRU persistence, passive
;;;; Agent-Bus worktree ownership/train queries, and cross-desktop presentation
;;;; helpers for generix/git-workbench.
;;;;
;;;; NOTE: Never modifies apps/agent-bus/merge-master.lisp; reads agent-bus
;;;; state passively through public symbols when loaded.

(defpackage #:generix.git-workbench
  (:nicknames #:gx-git-wb)
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme #:generix.git)
  (:local-nicknames (#:async #:generix.async)
                    (#:ed #:generix.editor)
                    (#:wb #:generix.workbench)
                    (#:win #:generix.windows)
                    (#:session #:generix.session)
                    (#:agent #:generix.agentic))
  (:export
   ;; Multi-repo MRU & passive Agent-Bus queries
   #:*git-repos-store-path*
   #:load-recent-repos
   #:record-recent-repo
   #:discover-known-repos
   #:worktree-active-agent
   #:worktree-train-status
   #:worktree-file-overlaps
   #:git-auth-error-p
   ;; Bounded mutating Git operations
   #:git-stage-file
   #:git-unstage-file
   #:git-stage-all
   #:git-unstage-all
   #:git-discard-file
   #:git-stage-hunk
   #:git-unstage-hunk
   #:git-discard-hunk
   #:git-commit-changes
   #:git-checkout-branch
   #:git-create-branch
   #:git-delete-branch
   #:git-fetch
   #:git-pull
   #:git-push
   #:git-stash-push
   #:git-stash-apply
   #:git-stash-drop
   #:git-add-worktree
   ;; Phase 2: History surgery, rebase, reset, conflicts & cross-branch diff
   #:git-cherry-pick
   #:git-revert-commit
   #:git-fixup-commit
   #:git-rebase-onto
   #:git-rebase-control
   #:git-reset-to
   #:git-rebase-todo-op
   #:git-resolve-conflict
   #:git-diff-refs
   ;; Cross-desktop presentation helpers
   #:splice-git-object
   #:inspect-git-object
   #:send-git-object-to-agent
   #:open-git-file-in-editor
   #:open-glish-in-repo
   ;; Shared Git Workbench view & applications
   #:ui-git-workbench
   #:make-git-workbench-view
   #:git-view-repo-root
   #:git-view-active-panel
   #:git-view-select-panel
   #:git-view-set-repo
   #:git-view-refresh
   #:git-view-poll
   #:git-view-rail-badge
   #:git-view-read-only-agent-p
   #:git-view-agent-owner
   #:git-view-diff-widget
   #:git-view-transient-bar
   #:git-view-undo-stack
   #:git-view-open-transient
   #:git-view-commit-editor-open-p
   #:git-view-open-commit-editor
   #:git-view-close-commit-editor
   #:git-workbench-app
   #:git-workbench
   #:open-git-workbench))

(in-package #:generix.git-workbench)

;;; ---------------------------------------------------------------------------
;;; 1. Multi-Repo MRU Persistence
;;; ---------------------------------------------------------------------------

(defvar *git-repos-store-path* nil
  "Optional override pathname for persisted recent Git repository roots.
When NIL, defaults to ~/.local/share/generix/git-repos.sexp.")

(defvar *git-repos-lock* (sb-thread:make-mutex :name "Generix git repos MRU"))

(defun %repos-store-file ()
  (or *git-repos-store-path*
      (merge-pathnames ".local/share/generix/git-repos.sexp" (user-homedir-pathname))))

(defun %normalize-dir-string (path)
  (when path
    (let ((s (cond ((pathnamep path) (sb-ext:native-namestring path))
                   ((stringp path) path)
                   (t nil))))
      (when (and s (plusp (length s)))
        (let ((trimmed (string-right-trim "/" s)))
          (if (zerop (length trimmed)) "/" trimmed))))))

(defun load-recent-repos ()
  "Load the persisted list of recent Git repository root paths safely without eval."
  (sb-thread:with-mutex (*git-repos-lock*)
    (let ((path (%repos-store-file)))
      (handler-case
          (when (probe-file path)
            (with-open-file (in path :external-format :utf-8)
              (when (<= (file-length in) 262144)
                (with-standard-io-syntax
                  (let ((*read-eval* nil)
                        (*readtable* (copy-readtable nil)))
                    (set-macro-character #\# (lambda (&rest args)
                                               (declare (ignore args))
                                               (error "Disallowed reader macro")))
                    (let ((data (read in nil nil)))
                      (when (listp data)
                        (loop for item in data
                              when (and (stringp item) (plusp (length item)))
                                collect (%normalize-dir-string item)))))))))
        (error () nil)))))

(defun %save-recent-repos (repos)
  (let* ((path (namestring (%repos-store-file)))
         (clean (loop for r in repos repeat 24 collect r)))
    (ensure-directories-exist path)
    (multiple-value-bind (fd tmp)
        (sb-posix:mkstemp (concatenate 'string path ".XXXXXX"))
      (unwind-protect
           (with-open-stream (out (sb-sys:make-fd-stream fd :output t :auto-close t :external-format :utf-8))
             (with-standard-io-syntax (write clean :stream out))
             (terpri out)
             (finish-output out)
             (sb-posix:fsync fd)
             (sb-posix:rename tmp path))
        (ignore-errors (sb-posix:unlink tmp))))
    clean))

(defun record-recent-repo (repo-path)
  "Record REPO-PATH at the front of the persisted Git Workbench MRU list."
  (let ((norm (%normalize-dir-string repo-path)))
    (when norm
      (sb-thread:with-mutex (*git-repos-lock*)
        (let* ((existing (handler-case
                             (let ((path (%repos-store-file)))
                               (when (probe-file path)
                                 (with-open-file (in path :external-format :utf-8)
                                   (with-standard-io-syntax
                                     (let ((*read-eval* nil))
                                       (let ((d (read in nil nil)))
                                         (when (listp d) (remove-if-not #'stringp d))))))))
                           (error () nil)))
               (updated (cons norm (remove norm existing :test #'string=))))
          (ignore-errors (%save-recent-repos updated))
          updated)))))

(defun %bus-watched-repos ()
  "Read GENERIX.AGENT-BUS:*WATCHED-REPOS* passively when generix/agent-bus is loaded."
  (let* ((pkg (find-package :generix.agent-bus))
         (sym (and pkg (find-symbol "*WATCHED-REPOS*" pkg))))
    (when (and sym (boundp sym) (listp (symbol-value sym)))
      (remove nil (mapcar #'%normalize-dir-string (symbol-value sym))))))

(defun discover-known-repos (&optional wb-app current-repo)
  "Aggregate deduplicated Git repository roots from CURRENT-REPO, Workbench
workspace root, active Editor buffer, Agent Bus watched repos, and persisted MRU."
  (let ((candidates nil)
        (seen (make-hash-table :test #'equal))
        (out nil))
    (flet ((add-raw (p)
             (let ((s (%normalize-dir-string p)))
               (when (and s (plusp (length s)))
                 (push s candidates)))))
      (when current-repo (add-raw current-repo))
      (when wb-app
        (ignore-errors
          (let* ((view (wb::workbench-code wb-app))
                 (buf (and view (ed:editor-current-buffer view)))
                 (bp (and buf (ed:buffer-pathname buf))))
            (when bp
              (multiple-value-bind (root) (git-repo-root-for-path bp)
                (when root (add-raw root))))))
        (ignore-errors
          (let ((ws (wb:workbench-workspace-root)))
            (when ws
              (multiple-value-bind (root) (git-repo-root-for-path ws)
                (when root (add-raw root)))))))
      (dolist (r (%bus-watched-repos)) (add-raw r))
      (dolist (r (load-recent-repos)) (add-raw r))
      ;; Fallback to Generix checkout itself when nothing else is recorded
      (let ((asd-dir (ignore-errors (asdf:system-source-directory :generix))))
        (when asd-dir
          (multiple-value-bind (root) (git-repo-root-for-path asd-dir)
            (when root (add-raw root))))))
    (dolist (r (nreverse candidates) (nreverse out))
      (when (and (not (gethash r seen))
                 (uiop:directory-exists-p (uiop:ensure-directory-pathname r)))
        (setf (gethash r seen) t)
        (push r out)))))

;;; ---------------------------------------------------------------------------
;;; 2. Passive Agent-Bus Worktree Ownership & Merge Train Lookup
;;; ---------------------------------------------------------------------------

(defun worktree-active-agent (wt-path)
  "Passively query GENERIX.AGENT-BUS for an agent actively :WORKING in WT-PATH.
Returns (VALUES AGENT-NAME HARNESS STATE AGENT-OBJECT) or NIL when none is working
or when generix/agent-bus is not loaded."
  (let* ((norm (%normalize-dir-string wt-path))
         (pkg (and norm (find-package :generix.agent-bus)))
         (list-fn (and pkg (find-symbol "BUS-LIST-AGENTS" pkg)))
         (wt-fn (and pkg (find-symbol "AGENT-WORKTREE" pkg)))
         (cwd-fn (and pkg (find-symbol "AGENT-CWD" pkg)))
         (state-fn (and pkg (find-symbol "AGENT-STATE" pkg)))
         (name-fn (and pkg (find-symbol "AGENT-NAME" pkg)))
         (harness-fn (and pkg (find-symbol "AGENT-HARNESS" pkg))))
    (when (and list-fn (fboundp list-fn) state-fn name-fn)
      (handler-case
          (dolist (a (funcall list-fn))
            (let* ((st (funcall state-fn a))
                   (awt (%normalize-dir-string (and wt-fn (funcall wt-fn a))))
                   (acwd (%normalize-dir-string (and cwd-fn (funcall cwd-fn a)))))
              (when (and (eq st :working)
                         (or (and awt (string= awt norm))
                             (and acwd (string= acwd norm))))
                (return-from worktree-active-agent
                  (values (funcall name-fn a)
                          (and harness-fn (funcall harness-fn a))
                          st a)))))
        (error () nil)))))

(defun worktree-train-status (repo-path wt-path)
  "Passively query GENERIX.AGENT-BUS:MERGE-QUEUE-LIST for a merge train entry
matching WT-PATH in REPO-PATH. Returns (VALUES STATUS-KEYWORD ENTRY) or NIL."
  (let* ((norm (%normalize-dir-string wt-path))
         (pkg (and norm (find-package :generix.agent-bus)))
         (q-fn (and pkg (find-symbol "MERGE-QUEUE-LIST" pkg)))
         (wt-fn (and pkg (find-symbol "TRAIN-ENTRY-WORKTREE" pkg)))
         (st-fn (and pkg (find-symbol "TRAIN-ENTRY-STATUS" pkg))))
    (when (and q-fn (fboundp q-fn) wt-fn st-fn)
      (handler-case
          (dolist (entry (funcall q-fn repo-path))
            (let ((ewt (%normalize-dir-string (funcall wt-fn entry))))
              (when (and ewt (string= ewt norm))
                (return-from worktree-train-status
                  (values (funcall st-fn entry) entry)))))
        (error () nil)))))

(defun worktree-file-overlaps (repo-path &optional current-branch)
  "Passively query GENERIX.AGENT-BUS for files touched by multiple worktrees in REPO-PATH.
Returns a hash table mapping relative PATH -> list of OTHER branch/worktree names,
or an empty hash table when generix/agent-bus is not loaded."
  (let* ((result (make-hash-table :test #'equal))
         (pkg (find-package :generix.agent-bus))
         (scan-fn (and pkg (find-symbol "SCAN-REPO-WORKTREES" pkg)))
         (ov-fn (and pkg (find-symbol "COMPUTE-WORKTREE-OVERLAPS" pkg)))
         (file-fn (and pkg (find-symbol "OVERLAP-FILE" pkg)))
         (wts-fn (and pkg (find-symbol "OVERLAP-WORKTREES" pkg))))
    (when (and repo-path scan-fn ov-fn file-fn wts-fn (fboundp scan-fn) (fboundp ov-fn))
      (handler-case
          (let* ((trees (funcall scan-fn repo-path))
                 (overlaps (funcall ov-fn trees)))
            (dolist (ov overlaps)
              (let* ((path (funcall file-fn ov))
                     (owners (funcall wts-fn ov))
                     (others (if current-branch
                                 (remove current-branch owners :test #'string=)
                                 owners)))
                (when others
                  (setf (gethash path result) others)))))
        (error () nil)))
    result))

;;; ---------------------------------------------------------------------------
;;; 3. Hardened Mutating Git Operations
;;; ---------------------------------------------------------------------------

(defun git-auth-error-p (err-text)
  "Return T when ERR-TEXT indicates a non-interactive Git authentication failure."
  (and (stringp err-text)
       (some (lambda (needle) (search needle err-text :test #'char-equal))
             '("Permission denied (publickey)"
               "could not read Username"
               "Authentication failed"
               "terminal prompts disabled"
               "Host key verification failed"
               "Could not read from remote repository"
               "Invalid username or token"))))

(defun %git-mutate (dir args &key input (timeout *git-default-timeout*) success-message)
  (multiple-value-bind (out err code)
      (git-run dir args :input input :timeout timeout)
    (declare (ignore code))
    (if err
        (values nil err (git-auth-error-p err))
        (values t (or success-message (string-trim '(#\Newline #\Return #\Space) out)) nil))))

(defun git-stage-file (dir path)
  "Stage PATH in DIR with `git add -- PATH`. Returns (VALUES OK-P MESSAGE AUTH-ERR-P)."
  (%git-mutate dir (list "add" "--" path)
               :success-message (format nil "Staged ~A" path)))

(defun git-unstage-file (dir path)
  "Unstage PATH in DIR, handling both normal HEAD and unborn initial commits.
Returns (VALUES OK-P MESSAGE AUTH-ERR-P)."
  (multiple-value-bind (head-out head-err) (git-run dir '("rev-parse" "--verify" "HEAD"))
    (declare (ignore head-out))
    (if head-err
        (%git-mutate dir (list "rm" "--cached" "--" path)
                     :success-message (format nil "Unstaged ~A" path))
        (%git-mutate dir (list "reset" "HEAD" "--" path)
                     :success-message (format nil "Unstaged ~A" path)))))

(defun git-stage-all (dir)
  "Stage all modified, deleted, and untracked files in DIR (`git add -A`)."
  (%git-mutate dir '("add" "-A") :success-message "Staged all changes"))

(defun git-unstage-all (dir)
  "Unstage all staged changes in DIR (`git reset HEAD`)."
  (multiple-value-bind (head-out head-err) (git-run dir '("rev-parse" "--verify" "HEAD"))
    (declare (ignore head-out))
    (if head-err
        (%git-mutate dir '("rm" "-r" "--cached" ".") :success-message "Unstaged all files")
        (%git-mutate dir '("reset" "HEAD") :success-message "Unstaged all changes"))))

(defun git-discard-file (dir file-status)
  "Discard unstaged working-tree changes for FILE-STATUS (tracked or untracked) in DIR.
Untracked files are verified to lie strictly within the repository root before removal."
  (check-type file-status git-file-status)
  (let ((path (git-file-path file-status)))
    (if (git-file-untracked-p file-status)
        (handler-case
            (multiple-value-bind (root) (git-repo-root-for-path dir)
              (unless root (return-from git-discard-file (values nil "Not a Git repository" nil)))
              (let* ((root-dir (truename (uiop:ensure-directory-pathname root)))
                     (target (merge-pathnames path root-dir))
                     (native (sb-ext:native-namestring target))
                     (st (sb-posix:lstat native)))
                (unless (and (uiop:subpathp target root-dir)
                             (not (search ".." path))
                             (sb-posix:s-isreg (sb-posix:stat-mode st)))
                  (return-from git-discard-file
                    (values nil (format nil "Refusing to remove non-regular or outside path: ~A" path) nil)))
                (sb-posix:unlink native)
                (values t (format nil "Removed untracked ~A" path) nil)))
          (error (c) (values nil (princ-to-string c) nil)))
        (%git-mutate dir (list "checkout" "--" path)
                     :success-message (format nil "Discarded changes in ~A" path)))))

(defun git-stage-hunk (dir hunk &optional selected-indices)
  "Stage HUNK (or SELECTED-INDICES within HUNK) into DIR's index."
  (let ((patch (synthesize-hunk-patch hunk :selected-indices selected-indices :mode :stage)))
    (unless patch
      (return-from git-stage-hunk (values nil "No changed lines selected to stage" nil)))
    (multiple-value-bind (ok err) (git-apply-patch dir patch :cached-p t)
      (if ok
          (values t (if selected-indices "Staged selected lines" "Staged hunk") nil)
          (values nil err nil)))))

(defun git-unstage-hunk (dir hunk &optional selected-indices)
  "Unstage HUNK (or SELECTED-INDICES within HUNK) from DIR's index."
  (let ((patch (synthesize-hunk-patch hunk :selected-indices selected-indices :mode :unstage)))
    (unless patch
      (return-from git-unstage-hunk (values nil "No changed lines selected to unstage" nil)))
    (multiple-value-bind (ok err) (git-apply-patch dir patch :cached-p t :reverse-p t)
      (if ok
          (values t (if selected-indices "Unstaged selected lines" "Unstaged hunk") nil)
          (values nil err nil)))))

(defun git-discard-hunk (dir hunk &optional selected-indices)
  "Discard HUNK (or SELECTED-INDICES within HUNK) from DIR's working tree."
  (let ((patch (synthesize-hunk-patch hunk :selected-indices selected-indices :mode :discard)))
    (unless patch
      (return-from git-discard-hunk (values nil "No changed lines selected to discard" nil)))
    (multiple-value-bind (ok err) (git-apply-patch dir patch :reverse-p t)
      (if ok
          (values t (if selected-indices "Discarded selected lines" "Discarded hunk") nil)
          (values nil err nil)))))

(defun git-commit-changes (dir message &key amend-p)
  "Create a commit (or amend HEAD when AMEND-P is true) in DIR using MESSAGE via stdin."
  (let ((clean (string-trim '(#\Space #\Tab #\Newline #\Return) (or message ""))))
    (when (zerop (length clean))
      (return-from git-commit-changes (values nil "Commit message cannot be empty" nil)))
    (%git-mutate dir (append (list "commit") (when amend-p (list "--amend")) (list "-F" "-"))
                 :input (concatenate 'string clean (string #\Newline))
                 :timeout 30
                 :success-message (if amend-p "Amended HEAD commit" "Committed staged changes"))))

(defun git-checkout-branch (dir branch)
  "Switch HEAD in DIR to BRANCH after validating ref safety."
  (unless (git-valid-ref-p branch)
    (return-from git-checkout-branch (values nil (format nil "Invalid branch name: ~S" branch) nil)))
  (%git-mutate dir (list "checkout" branch)
               :success-message (format nil "Checked out ~A" branch)))

(defun git-create-branch (dir branch &optional start-point)
  "Create and check out BRANCH in DIR (optionally starting at START-POINT)."
  (unless (git-valid-ref-p branch)
    (return-from git-create-branch (values nil (format nil "Invalid branch name: ~S" branch) nil)))
  (when (and start-point (not (git-valid-ref-p start-point)))
    (return-from git-create-branch (values nil (format nil "Invalid start ref: ~S" start-point) nil)))
  (%git-mutate dir (append (list "checkout" "-b" branch) (when start-point (list start-point)))
               :success-message (format nil "Created and checked out ~A" branch)))

(defun git-delete-branch (dir branch &key force-p)
  "Delete local BRANCH in DIR (`-d`, or `-D` when FORCE-P is true)."
  (unless (git-valid-ref-p branch)
    (return-from git-delete-branch (values nil (format nil "Invalid branch name: ~S" branch) nil)))
  (%git-mutate dir (list "branch" (if force-p "-D" "-d") branch)
               :success-message (format nil "Deleted branch ~A" branch)))

(defun git-fetch (dir &key (prune-p t) flags)
  "Fetch all remotes in DIR (pruning by default), forwarding optional allowlisted FLAGS."
  (let ((extra (remove-if-not (lambda (f) (member f '("--prune" "--tags" "--all") :test #'string=)) flags)))
    (%git-mutate dir (remove-duplicates
                      (append '("fetch" "--all") (when prune-p '("--prune")) extra)
                      :test #'string= :from-end t)
                 :timeout 45 :success-message "Fetched remotes")))

(defun git-pull (dir &key flags)
  "Pull the current branch's upstream in DIR, forwarding allowlisted FLAGS (`--rebase`, `--autostash`, `--ff-only`)."
  (let ((extra (remove-if-not (lambda (f) (member f '("--rebase" "--autostash" "--ff-only") :test #'string=)) flags)))
    (%git-mutate dir (cons "pull" extra) :timeout 60 :success-message "Pulled from upstream")))

(defun git-push (dir &key flags)
  "Push the current branch to its configured remote in DIR, forwarding allowlisted FLAGS
(`--force-with-lease`, `--set-upstream`, `--tags`, `--no-verify`)."
  (let ((extra (remove-if-not (lambda (f)
                                (member f '("--force-with-lease" "--set-upstream" "--tags" "--no-verify")
                                        :test #'string=))
                              flags)))
    (%git-mutate dir (cons "push" extra) :timeout 60 :success-message "Pushed to remote")))

(defun git-stash-push (dir &optional message &key include-untracked-p)
  "Stash working tree and index changes in DIR with optional MESSAGE and INCLUDE-UNTRACKED-P."
  (let ((clean (and (stringp message) (string-trim '(#\Space #\Tab #\Newline #\Return) message))))
    (%git-mutate dir (append '("stash" "push")
                             (when include-untracked-p '("--include-untracked"))
                             (when (and clean (plusp (length clean))) (list "-m" clean)))
                 :success-message "Saved changes to stash")))

(defun git-stash-apply (dir ref &key pop-p)
  "Apply (or pop when POP-P is true) stash REF in DIR."
  (unless (and (stringp ref) (uiop:string-prefix-p "stash@{" ref))
    (return-from git-stash-apply (values nil (format nil "Invalid stash ref: ~S" ref) nil)))
  (%git-mutate dir (list "stash" (if pop-p "pop" "apply") ref)
               :success-message (format nil "~A ~A" (if pop-p "Popped" "Applied") ref)))

(defun git-stash-drop (dir ref)
  "Drop stash REF in DIR."
  (unless (and (stringp ref) (uiop:string-prefix-p "stash@{" ref))
    (return-from git-stash-drop (values nil (format nil "Invalid stash ref: ~S" ref) nil)))
  (%git-mutate dir (list "stash" "drop" ref)
               :success-message (format nil "Dropped ~A" ref)))

(defun git-add-worktree (dir new-path branch &optional base-ref)
  "Create a linked Git worktree at NEW-PATH on new branch BRANCH from BASE-REF (default HEAD)."
  (unless (git-valid-ref-p branch)
    (return-from git-add-worktree (values nil (format nil "Invalid branch name: ~S" branch) nil)))
  (when (and base-ref (not (git-valid-ref-p base-ref)))
    (return-from git-add-worktree (values nil (format nil "Invalid base ref: ~S" base-ref) nil)))
  (let ((target (%normalize-dir-string new-path)))
    (unless (and target (plusp (length target)) (char/= #\- (char target 0)))
      (return-from git-add-worktree (values nil "Invalid worktree path" nil)))
    (%git-mutate dir (append (list "worktree" "add" "-b" branch target)
                             (when base-ref (list base-ref)))
                 :timeout 30
                 :success-message (format nil "Created worktree ~A (~A)" target branch))))

;;; ---------------------------------------------------------------------------
;;; 3b. Phase 2: History Surgery, Rebase, Reset, Conflicts & Cross-Branch Diff
;;; ---------------------------------------------------------------------------

(defun git-cherry-pick (dir sha)
  "Cherry-pick commit SHA onto HEAD in DIR."
  (unless (git-valid-ref-p sha)
    (return-from git-cherry-pick (values nil (format nil "Invalid commit ref: ~S" sha) nil)))
  (%git-mutate dir (list "cherry-pick" sha)
               :timeout 45
               :success-message (format nil "Cherry-picked ~A" (subseq sha 0 (min 7 (length sha))))))

(defun git-revert-commit (dir sha)
  "Create a non-interactive revert commit for SHA in DIR (`git revert --no-edit`)."
  (unless (git-valid-ref-p sha)
    (return-from git-revert-commit (values nil (format nil "Invalid commit ref: ~S" sha) nil)))
  (%git-mutate dir (list "revert" "--no-edit" sha)
               :timeout 45
               :success-message (format nil "Reverted ~A" (subseq sha 0 (min 7 (length sha))))))

(defun git-fixup-commit (dir sha)
  "Create a `fixup!` commit targeting SHA from currently staged changes in DIR."
  (unless (git-valid-ref-p sha)
    (return-from git-fixup-commit (values nil (format nil "Invalid commit ref: ~S" sha) nil)))
  (%git-mutate dir (list "commit" "--fixup" sha)
               :timeout 30
               :success-message (format nil "Created fixup! for ~A" (subseq sha 0 (min 7 (length sha))))))

(defun git-rebase-onto (dir upstream &key autostash-p)
  "Rebase current branch in DIR onto UPSTREAM (with optional --autostash)."
  (unless (git-valid-ref-p upstream)
    (return-from git-rebase-onto (values nil (format nil "Invalid upstream ref: ~S" upstream) nil)))
  (%git-mutate dir (append '("rebase") (when autostash-p '("--autostash")) (list upstream))
               :timeout 90
               :success-message (format nil "Rebased onto ~A" upstream)))

(defun git-rebase-control (dir action)
  "Control an in-progress rebase in DIR: ACTION is :CONTINUE, :SKIP, or :ABORT."
  (check-type action (member :continue :skip :abort))
  (let ((flag (ecase action (:continue "--continue") (:skip "--skip") (:abort "--abort"))))
    (%git-mutate dir (list "rebase" flag)
                 :timeout 60
                 :success-message (format nil "Rebase ~(~A~) complete" action))))

(defun git-reset-to (dir ref &key (mode :mixed))
  "Reset HEAD in DIR to REF with MODE (:SOFT, :MIXED, or :HARD)."
  (check-type mode (member :soft :mixed :hard))
  (unless (git-valid-ref-p ref)
    (return-from git-reset-to (values nil (format nil "Invalid reset ref: ~S" ref) nil)))
  (let ((flag (ecase mode (:soft "--soft") (:mixed "--mixed") (:hard "--hard"))))
    (%git-mutate dir (list "reset" flag ref)
                 :timeout 30
                 :success-message (format nil "Reset (~(~A~)) to ~A" mode (subseq ref 0 (min 12 (length ref)))))))

(defun git-resolve-conflict (dir path strategy)
  "Resolve a conflicted file PATH in DIR using STRATEGY (:OURS, :THEIRS, or :MARK-RESOLVED)."
  (check-type strategy (member :ours :theirs :mark-resolved))
  (ecase strategy
    (:ours
     (multiple-value-bind (ok msg) (%git-mutate dir (list "checkout" "--ours" "--" path))
       (if ok
           (git-stage-file dir path)
           (values nil msg nil))))
    (:theirs
     (multiple-value-bind (ok msg) (%git-mutate dir (list "checkout" "--theirs" "--" path))
       (if ok
           (git-stage-file dir path)
           (values nil msg nil))))
    (:mark-resolved
     (git-stage-file dir path))))

(defun git-diff-refs (dir ref-a ref-b &key path (context 3) (annotate-lisp-p t))
  "Compute and parse unified diff between REF-A and REF-B in DIR (optionally filtered to PATH).
Useful for cross-worktree/cross-branch overlap diffing. Returns (VALUES FILE-DIFFS ERR TRUNCATED-P)."
  (unless (and (git-valid-ref-p ref-a) (git-valid-ref-p ref-b))
    (return-from git-diff-refs (values nil "Invalid Git refs for diff" nil)))
  (multiple-value-bind (root) (git-repo-root-for-path dir)
    (unless root (return-from git-diff-refs (values nil "Not a Git repository" nil)))
    (let ((args (append (list "diff" "--no-ext-diff" "--no-color"
                              (format nil "-U~D" (max 0 context))
                              (format nil "~A...~A" ref-a ref-b))
                        (when path (list "--" path)))))
      (multiple-value-bind (out err code truncated)
          (git-run root args :output-limit *git-diff-output-limit*)
        (declare (ignore code))
        (when err (return-from git-diff-refs (values nil err truncated)))
        (let ((diffs (parse-unified-diff out :staged-p nil :truncated-p truncated)))
          (when annotate-lisp-p
            (annotate-diff-with-lisp-outlines diffs :repo-root root))
          (values diffs nil truncated))))))

(defun %write-temp-file (prefix content &key executable-p)
  (let ((base (sb-ext:native-namestring
               (merge-pathnames prefix (uiop:temporary-directory)))))
    (multiple-value-bind (fd path) (sb-posix:mkstemp (concatenate 'string base "XXXXXX"))
      (with-open-stream (out (sb-sys:make-fd-stream fd :output t :auto-close t :external-format :utf-8))
        (write-string content out)
        (finish-output out))
      (when executable-p
        (sb-posix:chmod path #o700))
      path)))

(defun %sh-single-quote (s)
  (with-output-to-string (out)
    (write-char #\' out)
    (loop for ch across s do
      (if (char= ch #\')
          (write-string "'\\''" out)
          (write-char ch out)))
    (write-char #\' out)))

(defun git-rebase-todo-op (dir target-sha op &key new-message)
  "Perform non-interactive LazyGit-style commit surgery on TARGET-SHA in DIR.
OP is one of :SQUASH, :FIXUP, :DROP, :REWORD, :MOVE-UP (newer), or :MOVE-DOWN (older).
Uses pure-Lisp todo rewriting with temporary GIT_SEQUENCE_EDITOR (and GIT_EDITOR for :REWORD)."
  (check-type op (member :squash :fixup :drop :reword :move-up :move-down))
  (unless (git-valid-ref-p target-sha)
    (return-from git-rebase-todo-op (values nil (format nil "Invalid commit SHA: ~S" target-sha) nil)))
  (when (and (eq op :reword)
             (or (null new-message)
                 (zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return) new-message)))))
    (return-from git-rebase-todo-op (values nil "Reword requires a non-empty message" nil)))
  ;; Read linear first-parent history from HEAD (up to 64 commits)
  (multiple-value-bind (out err)
      (git-run dir '("rev-list" "--first-parent" "-n64" "HEAD"))
    (when err (return-from git-rebase-todo-op (values nil err nil)))
    (let* ((shas (remove "" (uiop:split-string out :separator '(#\Newline #\Return)) :test #'equal))
           (pos (position target-sha shas :test #'string=)))
      (unless pos
        (return-from git-rebase-todo-op
          (values nil "Target commit is not in the recent linear HEAD history" nil)))
      (when (and (member op '(:squash :fixup :move-down)) (>= (1+ pos) (length shas)))
        (return-from git-rebase-todo-op
          (values nil (format nil "Cannot ~(~A~) the root commit" op) nil)))
      (when (and (eq op :move-up) (zerop pos))
        (return-from git-rebase-todo-op
          (values nil "Commit is already at HEAD (cannot move up)" nil)))
      (let* ((base-idx (ecase op
                         ((:squash :fixup :move-down) (+ pos 2))
                         ((:drop :reword :move-up) (+ pos 1))))
             (use-root-p (>= base-idx (length shas)))
             (base-sha (unless use-root-p (nth base-idx shas)))
             ;; Chronological oldest-first slice of commits to replay
             (slice (nreverse (subseq shas 0 (min base-idx (length shas)))))
             (entries (coerce (loop for s in slice collect (list "pick" s)) 'simple-vector))
             (n (length entries))
             (k (position target-sha entries :key #'second :test #'string=)))
        (ecase op
          (:drop      (setf (first (svref entries k)) "drop"))
          (:fixup     (setf (first (svref entries k)) "fixup"))
          (:squash    (setf (first (svref entries k)) "squash"))
          (:reword    (setf (first (svref entries k)) "reword"))
          (:move-up   (rotatef (svref entries k) (svref entries (1+ k))))
          (:move-down (rotatef (svref entries k) (svref entries (1- k)))))
        (let ((todo-text (with-output-to-string (s)
                           (dotimes (i n)
                             (destructuring-bind (verb sha) (svref entries i)
                               (format s "~A ~A~%" verb sha)))))
              (todo-file nil) (seq-script nil) (msg-file nil) (ed-script nil))
          (unwind-protect
               (progn
                 (setf todo-file (%write-temp-file "gx-git-todo-" todo-text)
                       seq-script (%write-temp-file "gx-git-seq-"
                                                    (format nil "#!/bin/sh~%cp ~A \"$1\"~%"
                                                            (%sh-single-quote todo-file))
                                                    :executable-p t))
                 (when (or (eq op :reword) (and (eq op :squash) new-message))
                   (setf msg-file (%write-temp-file "gx-git-msg-"
                                                    (concatenate 'string
                                                                 (string-trim '(#\Newline #\Return) new-message)
                                                                 (string #\Newline)))
                         ed-script (%write-temp-file "gx-git-ed-"
                                                     (format nil "#!/bin/sh~%cp ~A \"$1\"~%"
                                                             (%sh-single-quote msg-file))
                                                     :executable-p t)))
                 (let ((env (append (list (cons "GIT_SEQUENCE_EDITOR" seq-script))
                                    (when ed-script (list (cons "GIT_EDITOR" ed-script)))))
                       (args (if use-root-p
                                 '("rebase" "-i" "--root")
                                 (list "rebase" "-i" base-sha))))
                   (multiple-value-bind (rout rerr rcode)
                       (git-run dir args :timeout 90 :extra-env env)
                     (declare (ignore rout rcode))
                     (if rerr
                         (values nil rerr nil)
                         (values t (format nil "~A ~A complete"
                                           (string-capitalize (symbol-name op))
                                           (subseq target-sha 0 (min 7 (length target-sha))))
                                 nil)))))
            (dolist (f (list todo-file seq-script msg-file ed-script))
              (when f (ignore-errors (sb-posix:unlink f))))))))))

;;; ---------------------------------------------------------------------------
;;; 4. Cross-Desktop Presentation, Editor, Agentic & Shell Handoffs
;;; ---------------------------------------------------------------------------

(defun splice-git-object (obj)
  "Splice live Git presentation OBJ into the Listener (or open Workbench REPL)."
  (when obj
    (multiple-value-bind (ptype label) (present-object obj)
      (declare (ignore ptype))
      (let ((s (and (boundp 'session:*active-session*) session:*active-session*)))
        (when s
          (let ((lwin (ignore-errors (invoke-command 'open-listener nil))))
            (when lwin
              (generix.apps:listener-app-splice-object
               (win:native-window-app lwin) obj (or label "git-object"))
              (setf (win:native-window-dirty-p lwin) t)
              (ui-play-sound :click)
              lwin)))))))

(defun inspect-git-object (obj &optional wb-app)
  "Inspect Git presentation OBJ in Workbench's Inspector drawer or the desktop Object Inspector."
  (when obj
    (let ((fn (find-symbol "INSPECT-VALUE" :generix.workbench)))
      (cond
        ((and wb-app fn (fboundp fn))
         (funcall fn wb-app obj)
         t)
        ((and (boundp 'session:*active-session*) session:*active-session*)
         (ignore-errors (invoke-command 'open-inspector nil))
         (ignore-errors (invoke-command 'inspect-anything obj))
         t)
        (t nil)))))

(defun send-git-object-to-agent (obj)
  "Present Git object OBJ to the active agent target via GENERIX.AGENTIC:PRESENT-TO-AGENT.
Returns (VALUES OK-P STATUS-TEXT)."
  (unless obj
    (return-from send-git-object-to-agent (values nil "Nothing selected to send")))
  (handler-case
      (progn
        (agent:present-to-agent obj)
        (ui-play-sound :eval)
        (multiple-value-bind (pt lbl) (present-object obj)
          (declare (ignore pt))
          (values t (format nil "Sent ~A to Agent Desk" (or lbl "object")))))
    (error (c)
      (values nil (format nil "Agent dispatch failed: ~A" c)))))

(defun open-git-file-in-editor (repo-root rel-path &optional (line 1) wb-app)
  "Open REL-PATH (resolved under REPO-ROOT) at LINE in Workbench Editor or edit-source."
  (when (and repo-root rel-path (plusp (length rel-path)))
    (let* ((full (if (char= #\/ (char rel-path 0))
                     (pathname rel-path)
                     (merge-pathnames rel-path (uiop:ensure-directory-pathname repo-root))))
           (found (probe-file full)))
      (unless found
        (return-from open-git-file-in-editor
          (values nil (format nil "File not on disk: ~A" rel-path))))
      (handler-case
          (cond
            (wb-app
             (wb:open-file-at-line wb-app found (max 1 (or line 1)))
             (ui-play-sound :click)
             (values t (format nil "Opened ~A:~D" rel-path (max 1 (or line 1)))))
            ((and (boundp 'session:*active-session*) session:*active-session*)
             (let ((wbwin (ignore-errors (invoke-command 'open-workbench nil))))
               (if (and wbwin (win:native-window-live-p wbwin))
                   (progn
                     (wb:open-file-at-line (win:native-window-app wbwin) found (max 1 (or line 1)))
                     (values t (format nil "Opened ~A:~D in Workbench" rel-path (max 1 (or line 1)))))
                   (progn
                     (invoke-command 'edit-source found)
                     (values t (format nil "Opened ~A" rel-path))))))
            (t (values nil "No active editor session")))
        (error (c) (values nil (princ-to-string c)))))))

(defun open-glish-in-repo (repo-root &optional wb-app)
  "Open glish (Workbench Lisp shell) or the presentation Shell at REPO-ROOT for interactive auth."
  (let ((dir (%normalize-dir-string repo-root)))
    (cond
      (wb-app
       (wb:select-mode wb-app :lisp-shell)
       (values t (format nil "Switched to glish (cd ~A)" dir)))
      ((and (boundp 'session:*active-session*) session:*active-session*)
       (let ((swin (ignore-errors (invoke-command 'open-shell nil))))
         (when (and swin (win:native-window-live-p swin))
           (setf (generix.shell:shell-app-cwd (win:native-window-app swin)) dir
                 (win:native-window-dirty-p swin) t)
           (values t (format nil "Opened Shell in ~A" dir)))))
      (t (values nil "No active session to open glish")))))
