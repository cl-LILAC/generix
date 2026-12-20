;;;; Typed Git domain model, Genera presentation types, pointer-action hints,
;;;; and redacted/budgeted Agentic context packet serializers.

(in-package #:generix.git)

;;; ---------------------------------------------------------------------------
;;; 1. Domain Classes & Presentation Types
;;; ---------------------------------------------------------------------------

(defclass git-repo ()
  ((root :initarg :root :initform "" :accessor git-repo-root
         :documentation "Absolute native path to the checkout's working tree root.")
   (common-dir :initarg :common-dir :initform nil :accessor git-repo-common-dir
               :documentation "Absolute path to the shared .git common directory across worktrees.")
   (head-ref :initarg :head-ref :initform nil :accessor git-repo-head-ref
             :documentation "Symbolic HEAD reference or detached description.")
   (head-sha :initarg :head-sha :initform nil :accessor git-repo-head-sha
             :documentation "Full 40-character HEAD commit SHA, or NIL for unborn HEAD.")
   (branch :initarg :branch :initform "(detached)" :accessor git-repo-branch
           :documentation "Short current branch name, or (detached)/(initial).")
   (upstream :initarg :upstream :initform nil :accessor git-repo-upstream
             :documentation "Configured upstream tracking ref (e.g. origin/main), or NIL.")
   (ahead :initarg :ahead :initform 0 :accessor git-repo-ahead
          :documentation "Commits ahead of upstream.")
   (behind :initarg :behind :initform 0 :accessor git-repo-behind
           :documentation "Commits behind upstream.")
   (operation-in-progress :initarg :operation-in-progress :initform nil
                          :accessor git-repo-operation-in-progress
                          :documentation "Keyword naming an in-progress Git sequencer (:rebase, :merge, :cherry-pick, :revert, :bisect) or NIL."))
  (:documentation "A Git repository checkout with current HEAD, upstream divergence, and state."))

(define-presentation-type git-repo (presentation-object)
  "A Git repository checkout.")

(defclass git-worktree ()
  ((repo :initarg :repo :initform "" :accessor git-wt-repo
         :documentation "Canonical repository root or common-dir key owning this worktree.")
   (path :initarg :path :initform "" :accessor git-wt-path
         :documentation "Absolute path to the worktree directory.")
   (branch :initarg :branch :initform "(detached)" :accessor git-wt-branch
           :documentation "Short branch name checked out in this worktree.")
   (head-sha :initarg :head-sha :initform nil :accessor git-wt-head-sha
             :documentation "Full HEAD commit SHA of this worktree.")
   (main-p :initarg :main-p :initform nil :accessor git-wt-main-p
           :documentation "True when this worktree is checked out on main/master.")
   (detached-p :initarg :detached-p :initform nil :accessor git-wt-detached-p
               :documentation "True when HEAD is detached in this worktree.")
   (ahead :initarg :ahead :initform 0 :accessor git-wt-ahead
          :documentation "Commits ahead of base branch.")
   (behind :initarg :behind :initform 0 :accessor git-wt-behind
           :documentation "Commits behind base branch.")
   (dirty-count :initarg :dirty-count :initform 0 :accessor git-wt-dirty-count
                :documentation "Number of dirty or untracked files in this worktree.")
   (prunable-p :initarg :prunable-p :initform nil :accessor git-wt-prunable-p
               :documentation "True when Git marks this worktree as prunable.")
   (locked-p :initarg :locked-p :initform nil :accessor git-wt-locked-p
             :documentation "True when Git marks this worktree as locked."))
  (:documentation "A Git working tree linked to a repository."))

(define-presentation-type git-worktree (presentation-object)
  "A Git worktree checkout.")

(defclass git-branch ()
  ((repo :initarg :repo :initform "" :accessor git-branch-repo
         :documentation "Repository root owning this branch.")
   (name :initarg :name :initform "" :accessor git-branch-name
         :documentation "Short branch name (or remote/branch for remote branches).")
   (upstream :initarg :upstream :initform nil :accessor git-branch-upstream
             :documentation "Upstream tracking ref name, or NIL.")
   (sha :initarg :sha :initform "" :accessor git-branch-sha
        :documentation "Tip commit SHA of this branch.")
   (subject :initarg :subject :initform "" :accessor git-branch-subject
            :documentation "Subject line of the branch's tip commit.")
   (ahead :initarg :ahead :initform 0 :accessor git-branch-ahead
          :documentation "Commits ahead of upstream.")
   (behind :initarg :behind :initform 0 :accessor git-branch-behind
           :documentation "Commits behind upstream.")
   (current-p :initarg :current-p :initform nil :accessor git-branch-current-p
              :documentation "True when this branch is currently checked out.")
   (remote-p :initarg :remote-p :initform nil :accessor git-branch-remote-p
             :documentation "True when this is a remote-tracking branch.")
   (worktree-path :initarg :worktree-path :initform nil :accessor git-branch-worktree-path
                  :documentation "Path of the worktree where this branch is checked out, or NIL."))
  (:documentation "A local or remote-tracking Git branch."))

(define-presentation-type git-branch (presentation-object)
  "A local or remote Git branch.")

(defclass git-commit ()
  ((repo :initarg :repo :initform "" :accessor git-commit-repo
         :documentation "Repository root containing this commit.")
   (sha :initarg :sha :initform "" :accessor git-commit-sha
        :documentation "Full 40-character commit SHA.")
   (short-sha :initarg :short-sha :initform "" :accessor git-commit-short-sha
              :documentation "Abbreviated commit SHA.")
   (parents :initarg :parents :initform nil :accessor git-commit-parents
            :documentation "List of parent commit SHAs.")
   (author :initarg :author :initform "" :accessor git-commit-author
           :documentation "Commit author display name.")
   (email :initarg :email :initform "" :accessor git-commit-email
          :documentation "Commit author email address.")
   (timestamp :initarg :timestamp :initform 0 :accessor git-commit-timestamp
              :documentation "Commit author Unix timestamp in seconds.")
   (subject :initarg :subject :initform "" :accessor git-commit-subject
            :documentation "First line of the commit message.")
   (body :initarg :body :initform "" :accessor git-commit-body
         :documentation "Remaining commit message body lines.")
   (refs :initarg :refs :initform nil :accessor git-commit-refs
         :documentation "List of ref decoration strings pointing at this commit."))
  (:documentation "A Git commit object with metadata and parent references."))

(define-presentation-type git-commit (presentation-object)
  "A Git commit.")

(defclass git-file-status ()
  ((repo :initarg :repo :initform "" :accessor git-file-repo
         :documentation "Repository/worktree root containing this file.")
   (path :initarg :path :initform "" :accessor git-file-path
         :documentation "Repository-relative path of the file.")
   (old-path :initarg :old-path :initform nil :accessor git-file-old-path
             :documentation "Previous repository-relative path when renamed or copied.")
   (index-code :initarg :index-code :initform #\Space :accessor git-file-index-code
               :documentation "Single-character staged/index status code (M, A, D, R, C, U, ?, Space).")
   (worktree-code :initarg :worktree-code :initform #\Space :accessor git-file-worktree-code
                  :documentation "Single-character unstaged/worktree status code (M, D, U, ?, Space).")
   (staged-p :initarg :staged-p :initform nil :accessor git-file-staged-p
             :documentation "True when this file has staged changes in the index.")
   (unstaged-p :initarg :unstaged-p :initform nil :accessor git-file-unstaged-p
               :documentation "True when this file has unstaged working-tree changes.")
   (untracked-p :initarg :untracked-p :initform nil :accessor git-file-untracked-p
                :documentation "True when this file is untracked.")
   (conflicted-p :initarg :conflicted-p :initform nil :accessor git-file-conflicted-p
                 :documentation "True when this file has unresolved merge conflicts.")
   (renamed-p :initarg :renamed-p :initform nil :accessor git-file-renamed-p
              :documentation "True when this file represents a rename or copy."))
  (:documentation "Status of a single path in a Git working tree and index."))

(define-presentation-type git-file-status (presentation-object)
  "A changed, untracked, or conflicted file in a Git worktree.")

(defclass git-stash ()
  ((repo :initarg :repo :initform "" :accessor git-stash-repo
         :documentation "Repository root owning this stash entry.")
   (index :initarg :index :initform 0 :accessor git-stash-index
          :documentation "Zero-based stash stack index.")
   (ref :initarg :ref :initform "stash@{0}" :accessor git-stash-ref
        :documentation "Git stash ref selector (e.g. stash@{0}).")
   (sha :initarg :sha :initform "" :accessor git-stash-sha
        :documentation "Commit SHA of the stash entry.")
   (message :initarg :message :initform "" :accessor git-stash-message
            :documentation "Stash summary message.")
   (timestamp :initarg :timestamp :initform 0 :accessor git-stash-timestamp
              :documentation "Unix timestamp when the stash was created."))
  (:documentation "A saved Git stash entry."))

(define-presentation-type git-stash (presentation-object)
  "A Git stash entry.")

(defclass git-reflog-entry ()
  ((sha :initarg :sha :initform "" :accessor git-reflog-sha
        :documentation "Full commit SHA targeted by this reflog entry.")
   (short-sha :initarg :short-sha :initform "" :accessor git-reflog-short-sha
              :documentation "Abbreviated commit SHA for this reflog entry.")
   (selector :initarg :selector :initform "HEAD@{0}" :accessor git-reflog-selector
             :documentation "Reflog selector string such as HEAD@{1}.")
   (subject :initarg :subject :initform "" :accessor git-reflog-subject
            :documentation "Reflog action description.")
   (timestamp :initarg :timestamp :initform 0 :accessor git-reflog-timestamp
              :documentation "Unix timestamp of the reflog event."))
  (:documentation "A single entry in a Git repository's HEAD reflog."))

(define-presentation-type git-reflog-entry (presentation-object)
  "A Git reflog entry.")

;;; ---------------------------------------------------------------------------
;;; 2. Diff Data Structures
;;; ---------------------------------------------------------------------------

(defstruct (git-diff-line (:conc-name diff-line-))
  "One line inside a parsed unified diff hunk.
KIND is :CTX, :ADD, or :DEL. WORD-RANGES is an optional list of (START . END)
character column pairs marking intraline changes within TEXT."
  (kind :ctx :type keyword)
  (text "" :type string)
  (old-no nil :type (or null fixnum))
  (new-no nil :type (or null fixnum))
  (word-ranges nil :type list)
  (no-newline-p nil :type boolean))

(setf (documentation 'make-git-diff-line 'function)
      "Construct a GIT-DIFF-LINE structure describing one line inside a diff hunk."
      (documentation 'diff-line-kind 'function)
      "Return the diff line kind keyword (:CTX, :ADD, or :DEL)."
      (documentation 'diff-line-text 'function)
      "Return the line text without its leading unified-diff sign character."
      (documentation 'diff-line-old-no 'function)
      "Return the 1-based line number in the old file, or NIL for added lines."
      (documentation 'diff-line-new-no 'function)
      "Return the 1-based line number in the new file, or NIL for deleted lines."
      (documentation 'diff-line-word-ranges 'function)
      "Return a list of (START . END) intraline diff character ranges in TEXT."
      (documentation 'diff-line-no-newline-p 'function)
      "Return T when this line lacked a trailing newline in the source diff.")

(defclass git-hunk ()
  ((file :initarg :file :initform nil :accessor git-hunk-file
         :documentation "Owning GIT-FILE-DIFF object.")
   (old-start :initarg :old-start :initform 0 :accessor git-hunk-old-start
              :documentation "1-based starting line number in the old file.")
   (old-count :initarg :old-count :initform 0 :accessor git-hunk-old-count
              :documentation "Number of old-file lines covered by this hunk.")
   (new-start :initarg :new-start :initform 0 :accessor git-hunk-new-start
              :documentation "1-based starting line number in the new file.")
   (new-count :initarg :new-count :initform 0 :accessor git-hunk-new-count
              :documentation "Number of new-file lines covered by this hunk.")
   (header :initarg :header :initform "" :accessor git-hunk-header
           :documentation "Raw trailing context text from the @@ hunk header.")
   (context-symbol :initarg :context-symbol :initform nil :accessor git-hunk-context-symbol
                   :documentation "Resolved enclosing definition name (e.g. Lisp DEFUN/DEFMETHOD).")
   (lines :initarg :lines :initform #() :accessor git-hunk-lines
          :documentation "Simple vector of GIT-DIFF-LINE structures in this hunk.")
   (staged-p :initarg :staged-p :initform nil :accessor git-hunk-staged-p
             :documentation "True when this hunk belongs to a staged (index) diff.")
   (collapsed-p :initarg :collapsed-p :initform nil :accessor git-hunk-collapsed-p
                :documentation "True when this hunk is visually folded in a diff view.")
   (added-count :initarg :added-count :initform 0 :accessor git-hunk-added-count
                :documentation "Number of :ADD lines in this hunk.")
   (deleted-count :initarg :deleted-count :initform 0 :accessor git-hunk-deleted-count
                  :documentation "Number of :DEL lines in this hunk."))
  (:documentation "A contiguous unified diff hunk with parsed lines and optional Lisp symbol context."))

(define-presentation-type git-hunk (presentation-object)
  "A unified diff hunk.")

(defclass git-file-diff ()
  ((old-path :initarg :old-path :initform nil :accessor file-diff-old-path
             :documentation "Repository-relative path before the change, or NIL for new files.")
   (new-path :initarg :new-path :initform nil :accessor file-diff-new-path
             :documentation "Repository-relative path after the change, or NIL for deleted files.")
   (status :initarg :status :initform :modified :accessor file-diff-status
           :documentation "File change kind (:modified, :added, :deleted, :renamed, :copied, :binary).")
   (binary-p :initarg :binary-p :initform nil :accessor file-diff-binary-p
             :documentation "True when Git reported this file as binary.")
   (mode-change :initarg :mode-change :initform nil :accessor file-diff-mode-change
                :documentation "Optional file mode transition description string.")
   (header-lines :initarg :header-lines :initform nil :accessor file-diff-header-lines
                 :documentation "Original raw diff header lines preceding the first hunk.")
   (hunks :initarg :hunks :initform nil :accessor file-diff-hunks
          :documentation "Ordered list of GIT-HUNK objects for this file.")
   (staged-p :initarg :staged-p :initform nil :accessor file-diff-staged-p
             :documentation "True when this file diff represents staged index changes.")
   (truncated-p :initarg :truncated-p :initform nil :accessor file-diff-truncated-p
                :documentation "True when diff output hit the capture size or line limit.")
   (language :initarg :language :initform :plain :accessor file-diff-language
             :documentation "Detected generix.syntax language keyword for this file.")
   (added-count :initarg :added-count :initform 0 :accessor file-diff-added-count
                :documentation "Total added lines across all hunks of this file.")
   (deleted-count :initarg :deleted-count :initform 0 :accessor file-diff-deleted-count
                  :documentation "Total deleted lines across all hunks of this file."))
  (:documentation "Parsed unified diff for a single file, containing its hunks and metadata."))

(define-presentation-type git-file-diff (presentation-object)
  "A parsed file diff.")

;; Propagate slot docstrings onto their reader generic functions so
;; (documentation 'accessor 'function) and audit-exported-docstrings see them.
(eval-when (:load-toplevel :execute)
  (dolist (cls-name '(git-repo git-worktree git-branch git-commit
                      git-file-status git-stash git-reflog-entry
                      git-hunk git-file-diff))
    (let ((cls (find-class cls-name nil)))
      (when cls
        (dolist (slot (sb-mop:class-direct-slots cls))
          (let ((doc (documentation slot t)))
            (when doc
              (dolist (reader (sb-mop:slot-definition-readers slot))
                (unless (documentation reader 'function)
                  (setf (documentation reader 'function) doc))))))))))

;;; ---------------------------------------------------------------------------
;;; 3. Presentation & Pointer-Action Methods
;;; ---------------------------------------------------------------------------

(defun %short-sha (sha)
  (if (and (stringp sha) (> (length sha) 7))
      (subseq sha 0 7)
      (or sha "")))

(defun %file-diff-display-path (fd)
  (or (file-diff-new-path fd) (file-diff-old-path fd) "(unknown)"))

(defmethod present-object ((r git-repo))
  (values 'git-repo
          (format nil "~A [~A~@[ +~D/-~D~]]"
                  (git-repo-root r) (git-repo-branch r)
                  (when (or (plusp (git-repo-ahead r)) (plusp (git-repo-behind r)))
                    (git-repo-ahead r))
                  (when (or (plusp (git-repo-ahead r)) (plusp (git-repo-behind r)))
                    (git-repo-behind r)))))

(defmethod present-object ((w git-worktree))
  (values 'git-worktree
          (format nil "~A (~A) +~D/-~D"
                  (git-wt-branch w) (git-wt-path w) (git-wt-ahead w) (git-wt-behind w))))

(defmethod present-object ((b git-branch))
  (values 'git-branch
          (format nil "~A ~A" (git-branch-name b) (%short-sha (git-branch-sha b)))))

(defmethod present-object ((c git-commit))
  (values 'git-commit
          (format nil "~A ~A" (if (plusp (length (git-commit-short-sha c)))
                                  (git-commit-short-sha c)
                                  (%short-sha (git-commit-sha c)))
                  (git-commit-subject c))))

(defmethod present-object ((f git-file-status))
  (values 'git-file-status
          (format nil "~C~C ~A" (git-file-index-code f) (git-file-worktree-code f) (git-file-path f))))

(defmethod present-object ((s git-stash))
  (values 'git-stash (format nil "~A ~A" (git-stash-ref s) (git-stash-message s))))

(defmethod present-object ((e git-reflog-entry))
  (values 'git-reflog-entry (format nil "~A ~A ~A" (git-reflog-selector e) (git-reflog-short-sha e) (git-reflog-subject e))))

(defmethod present-object ((h git-hunk))
  (let* ((fd (git-hunk-file h))
         (path (if fd (%file-diff-display-path fd) "(diff)")))
    (values 'git-hunk
            (format nil "~A @@ -~D,~D +~D,~D @@~@[ ~A~]"
                    path (git-hunk-old-start h) (git-hunk-old-count h)
                    (git-hunk-new-start h) (git-hunk-new-count h)
                    (or (git-hunk-context-symbol h)
                        (and (plusp (length (git-hunk-header h))) (git-hunk-header h)))))))

(defmethod present-object ((fd git-file-diff))
  (values 'git-file-diff
          (format nil "~A (+~D / -~D)"
                  (%file-diff-display-path fd)
                  (file-diff-added-count fd)
                  (file-diff-deleted-count fd))))

(defmethod theme:describe-pointer-actions ((h git-hunk))
  (multiple-value-bind (pt lbl) (present-object h)
    (declare (ignore pt))
    (values lbl "Fold / Select Hunk" "Splice Hunk into REPL" "Stage / Send to Agent")))

(defmethod theme:describe-pointer-actions ((fd git-file-diff))
  (multiple-value-bind (pt lbl) (present-object fd)
    (declare (ignore pt))
    (values lbl "Inspect File Diff" "Splice Diff into REPL" "Stage / Open in Editor")))

(defmethod theme:describe-pointer-actions ((c git-commit))
  (multiple-value-bind (pt lbl) (present-object c)
    (declare (ignore pt))
    (values lbl "View Commit Diff" "Splice Commit into REPL" "Inspect / Send to Agent")))

(defmethod theme:describe-pointer-actions ((w git-worktree))
  (multiple-value-bind (pt lbl) (present-object w)
    (declare (ignore pt))
    (values lbl "Switch Worktree" "Splice Worktree into REPL" "Inspect / Send to Agent")))

;;; ---------------------------------------------------------------------------
;;; 4. Redacted & Budgeted Agentic Serializers
;;; ---------------------------------------------------------------------------

(defun %sensitive-git-path-p (path)
  (and (stringp path) (plusp (length path))
       (generix.agentic::sensitive-file-p path)))

(defun %format-hunk-body (hunk max-lines)
  (let* ((lines (git-hunk-lines hunk))
         (total (length lines))
         (limit (min total max-lines)))
    (values
     (with-output-to-string (out)
       (format out "@@ -~D,~D +~D,~D @@~@[ ~A~]~%"
               (git-hunk-old-start hunk) (git-hunk-old-count hunk)
               (git-hunk-new-start hunk) (git-hunk-new-count hunk)
               (or (git-hunk-context-symbol hunk)
                   (and (plusp (length (git-hunk-header hunk))) (git-hunk-header hunk))))
       (dotimes (i limit)
         (let ((ln (svref lines i)))
           (write-char (ecase (diff-line-kind ln) (:add #\+) (:del #\-) (:ctx #\Space)) out)
           (write-string (diff-line-text ln) out)
           (write-char #\Newline out))))
     (> total limit))))

(defmethod agent:serialize-for-agent ((r git-repo) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet
   :git-repo (git-repo-root r)
   :fields (agent:context-fields
            "Branch" (git-repo-branch r)
            "HEAD" (and (git-repo-head-sha r) (%short-sha (git-repo-head-sha r)))
            "Upstream" (git-repo-upstream r)
            "Divergence" (format nil "+~D / -~D" (git-repo-ahead r) (git-repo-behind r))
            "Operation" (and (git-repo-operation-in-progress r)
                             (string-downcase (symbol-name (git-repo-operation-in-progress r)))))))

(defmethod agent:serialize-for-agent ((w git-worktree) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet
   :git-worktree (format nil "~A (~A)" (git-wt-branch w) (git-wt-path w))
   :fields (agent:context-fields
            "Path" (git-wt-path w)
            "Branch" (git-wt-branch w)
            "HEAD" (and (git-wt-head-sha w) (%short-sha (git-wt-head-sha w)))
            "Ahead/Behind" (format nil "+~D / -~D" (git-wt-ahead w) (git-wt-behind w))
            "Dirty files" (git-wt-dirty-count w)
            "Main" (when (git-wt-main-p w) "yes")
            "Detached" (when (git-wt-detached-p w) "yes"))))

(defmethod agent:serialize-for-agent ((b git-branch) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet
   :git-branch (git-branch-name b)
   :fields (agent:context-fields
            "SHA" (%short-sha (git-branch-sha b))
            "Upstream" (git-branch-upstream b)
            "Ahead/Behind" (format nil "+~D / -~D" (git-branch-ahead b) (git-branch-behind b))
            "Current" (when (git-branch-current-p b) "yes")
            "Remote" (when (git-branch-remote-p b) "yes")
            "Worktree" (git-branch-worktree-path b)
            "Subject" (git-branch-subject b))))

(defmethod agent:serialize-for-agent ((c git-commit) &key (detail-level :standard))
  (let ((body (when (and (not (eq detail-level :brief))
                         (plusp (length (git-commit-body c))))
                (git-commit-body c))))
    (agent:make-context-packet
     :git-commit (format nil "~A ~A" (%short-sha (git-commit-sha c)) (git-commit-subject c))
     :fields (agent:context-fields
              "SHA" (git-commit-sha c)
              "Author" (format nil "~A <~A>" (git-commit-author c) (git-commit-email c))
              "Parents" (when (git-commit-parents c)
                          (format nil "~{~A~^ ~}" (mapcar #'%short-sha (git-commit-parents c))))
              "Refs" (when (git-commit-refs c)
                       (format nil "~{~A~^, ~}" (git-commit-refs c))))
     :body body :language "text")))

(defmethod agent:serialize-for-agent ((f git-file-status) &key (detail-level :standard))
  (declare (ignore detail-level))
  (let ((sensitive (%sensitive-git-path-p (git-file-path f))))
    (agent:make-context-packet
     :git-file-status (git-file-path f)
     :fields (agent:context-fields
              "Repo" (git-file-repo f)
              "Status" (format nil "~C~C" (git-file-index-code f) (git-file-worktree-code f))
              "Old path" (git-file-old-path f)
              "Staged" (when (git-file-staged-p f) "yes")
              "Unstaged" (when (git-file-unstaged-p f) "yes")
              "Untracked" (when (git-file-untracked-p f) "yes")
              "Conflicted" (when (git-file-conflicted-p f) "yes")
              "Policy" (when sensitive "contents withheld by sensitive-file policy")))))

(defmethod agent:serialize-for-agent ((h git-hunk) &key (detail-level :standard))
  (let* ((fd (git-hunk-file h))
         (path (if fd (%file-diff-display-path fd) ""))
         (sensitive (or (%sensitive-git-path-p path)
                        (and fd (%sensitive-git-path-p (file-diff-old-path fd))))))
    (if sensitive
        (agent:make-context-packet
         :git-hunk (format nil "~A @@ -~D,~D +~D,~D @@"
                           path (git-hunk-old-start h) (git-hunk-old-count h)
                           (git-hunk-new-start h) (git-hunk-new-count h))
         :fields (agent:context-fields
                  "File" path
                  "Changes" (format nil "+~D / -~D" (git-hunk-added-count h) (git-hunk-deleted-count h))
                  "Contents" "[redacted by sensitive-file policy]"))
        (multiple-value-bind (body trunc)
            (%format-hunk-body h (ecase detail-level (:brief 12) (:standard 64) (:full 240)))
          (agent:make-context-packet
           :git-hunk (format nil "~A @@ -~D,~D +~D,~D @@"
                             path (git-hunk-old-start h) (git-hunk-old-count h)
                             (git-hunk-new-start h) (git-hunk-new-count h))
           :fields (agent:context-fields
                    "File" path
                    "Symbol" (git-hunk-context-symbol h)
                    "Staged" (if (git-hunk-staged-p h) "yes" "no")
                    "Changes" (format nil "+~D / -~D" (git-hunk-added-count h) (git-hunk-deleted-count h)))
           :body body :language "diff" :truncated-p trunc)))))

(defmethod agent:serialize-for-agent ((fd git-file-diff) &key (detail-level :standard))
  (let* ((path (%file-diff-display-path fd))
         (sensitive (or (%sensitive-git-path-p path)
                        (%sensitive-git-path-p (file-diff-old-path fd)))))
    (if sensitive
        (agent:make-context-packet
         :git-file-diff path
         :fields (agent:context-fields
                  "Status" (string-downcase (symbol-name (file-diff-status fd)))
                  "Changes" (format nil "+~D / -~D" (file-diff-added-count fd) (file-diff-deleted-count fd))
                  "Contents" "[redacted by sensitive-file policy]"))
        (let* ((max-lines (ecase detail-level (:brief 16) (:standard 80) (:full 300)))
               (emitted 0)
               (trunc (file-diff-truncated-p fd))
               (body (unless (file-diff-binary-p fd)
                       (with-output-to-string (out)
                         (dolist (h (file-diff-hunks fd))
                           (when (>= emitted max-lines) (setf trunc t) (return))
                           (multiple-value-bind (chunk cut) (%format-hunk-body h (- max-lines emitted))
                             (write-string chunk out)
                             (incf emitted (min (length (git-hunk-lines h)) (- max-lines emitted)))
                             (when cut (setf trunc t))))))))
          (agent:make-context-packet
           :git-file-diff path
           :fields (agent:context-fields
                    "Status" (string-downcase (symbol-name (file-diff-status fd)))
                    "Hunks" (length (file-diff-hunks fd))
                    "Changes" (format nil "+~D / -~D" (file-diff-added-count fd) (file-diff-deleted-count fd))
                    "Binary" (when (file-diff-binary-p fd) "yes"))
           :body body :language "diff" :truncated-p trunc)))))

(defmethod agent:serialize-for-agent ((s git-stash) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet
   :git-stash (git-stash-ref s)
   :fields (agent:context-fields
            "SHA" (%short-sha (git-stash-sha s))
            "Message" (git-stash-message s))))

;;; ---------------------------------------------------------------------------
;;; 5. UI-DIFF-VIEW Coercion Adapter
;;; ---------------------------------------------------------------------------

(defmethod generix.ui:ui-diff-coerce-file ((fd git-file-diff))
  (list :path (or (file-diff-new-path fd) (file-diff-old-path fd) "(unknown)")
        :old-path (file-diff-old-path fd)
        :status (file-diff-status fd)
        :language (file-diff-language fd)
        :staged-p (file-diff-staged-p fd)
        :binary-p (file-diff-binary-p fd)
        :truncated-p (file-diff-truncated-p fd)
        :added (file-diff-added-count fd)
        :deleted (file-diff-deleted-count fd)
        :object fd
        :ptype 'git-file-diff
        :hunks (loop for h in (file-diff-hunks fd)
                     collect (list :old-start (git-hunk-old-start h)
                                   :old-count (git-hunk-old-count h)
                                   :new-start (git-hunk-new-start h)
                                   :new-count (git-hunk-new-count h)
                                   :header (git-hunk-header h)
                                   :context (git-hunk-context-symbol h)
                                   :added (git-hunk-added-count h)
                                   :deleted (git-hunk-deleted-count h)
                                   :collapsed-p (git-hunk-collapsed-p h)
                                   :object h
                                   :ptype 'git-hunk
                                   :lines (loop for dl across (git-hunk-lines h)
                                                collect (list (diff-line-kind dl)
                                                              (diff-line-text dl)
                                                              (diff-line-old-no dl)
                                                              (diff-line-new-no dl)
                                                              (diff-line-word-ranges dl)))))))
