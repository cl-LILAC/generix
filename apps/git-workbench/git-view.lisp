;;;; Shared, reusable Interactive Git & Diff Workbench widget (UI-GIT-WORKBENCH).
;;;; Hostable both inside Super-Workbench (:git mode) and as a standalone window.
;;;;
;;;; Layout (LazyGit spatial navigator + Magit live diff stage):
;;;;   - Top Header: Repo switcher, Branch/A-B badge, Agent Read-Only Owner pill,
;;;;                 Fetch/Pull/Push/Commit/Refresh/Agent/DETACH buttons.
;;;;   - Inline Confirm Banner (Tier 1/2 guards, quick 1-line `c` commit, new branch/wt)
;;;;   - Collapsible Inline Repo Switcher (`R`) & Auth-Error Fallback Strip
;;;;   - Horizontal Split (~34% Navigator / ~66% Diff & Detail Stage):
;;;;       Left:  5-panel segmented bar (1 WT · 2 Files · 3 Br · 4 Log · 5 Stash),
;;;;              panel deck with middle-click REPL splicing tables, and pinned
;;;;              compact Worktrees bar at bottom.
;;;;       Right: Context bar, collapsible inline Evil `ui-editor-view` commit
;;;;              buffer (`C` / Amend), and Phase 0 0-B `ui-diff-view`.
;;;;   - Bottom Status Bar: LED + feedback + keybinding legend.
;;;;
;;;; Zero steady-state idle allocation: GIT-VIEW-POLL drains an empty async
;;;; channel at 0 B and UI-RENDER paints only cached strings/widgets.

(in-package #:generix.git-workbench)

;;; ---------------------------------------------------------------------------
;;; 1. Presentation-Aware Subclasses (Middle-Click REPL Splicing)
;;; ---------------------------------------------------------------------------

(defclass git-presentation-table (ui-table)
  ()
  (:documentation "UI-TABLE subclass whose middle-click splices the clicked Git presentation object into the REPL."))

(defmethod ui-handle-pointer :around ((tbl git-presentation-table) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 274))
    (let* ((root (ui-root-of tbl))
           (hit (and root (ui-hit-test root x y)))
           (obj (and hit (ui-object hit))))
      (when (and obj (not (eq obj tbl)))
        (splice-git-object obj)
        (return-from ui-handle-pointer t))))
  (call-next-method))

(defclass git-diff-presentation-view (ui-diff-view)
  ()
  (:documentation "UI-DIFF-VIEW subclass whose middle-click splices the hovered git-hunk or git-file-diff into the REPL."))

(defmethod ui-handle-pointer :around ((dv git-diff-presentation-view) phase x y button mods)
  (declare (ignore x y mods))
  (when (and (eq phase :press) (= button 274))
    (let ((obj (and (ui-object-bound-p dv) (ui-object dv))))
      (when (and obj (not (eq obj dv)))
        (splice-git-object obj)
        (return-from ui-handle-pointer t))))
  (call-next-method))

;;; ---------------------------------------------------------------------------
;;; 2. Helper Formatting & Synthetic Untracked File Preview
;;; ---------------------------------------------------------------------------

(defparameter +panel-order+ '(:worktrees :files :branches :log :stashes)
  "Ordered Navigator panel keywords matching hotkeys 1..5.")

(defun %basename (path)
  (let* ((s (string-right-trim "/" (or path "")))
         (slash (position #\/ s :from-end t)))
    (cond
      ((and slash (< (1+ slash) (length s))) (subseq s (1+ slash)))
      ((plusp (length s)) s)
      (t "-"))))

(defun %short-sha-str (sha)
  (if (and (stringp sha) (> (length sha) 7)) (subseq sha 0 7) (or sha "-")))

(defun %file-section-rank (f)
  (cond
    ((git-file-conflicted-p f) 0)
    ((and (git-file-staged-p f) (git-file-unstaged-p f)) 1)
    ((git-file-staged-p f) 2)
    ((git-file-unstaged-p f) 3)
    ((git-file-untracked-p f) 4)
    (t 5)))

(defun %file-section-tag (f)
  (cond
    ((git-file-conflicted-p f) "CONFLICT")
    ((and (git-file-staged-p f) (git-file-unstaged-p f)) "STG+MOD")
    ((git-file-staged-p f) "STAGED")
    ((git-file-unstaged-p f) "UNSTAGED")
    ((git-file-untracked-p f) "UNTRACK")
    (t "CLEAN")))

(defun %file-xy-str (f)
  (format nil "~C~C" (git-file-index-code f) (git-file-worktree-code f)))

(defun %ab-str (ahead behind)
  (cond
    ((and (zerop ahead) (zerop behind)) "0/0")
    (t (format nil "+~D/-~D" ahead behind))))

(defun %make-untracked-file-diff (repo-root rel-path)
  "Build a bounded synthetic added-file GIT-FILE-DIFF for an untracked file so it
previews cleanly with syntax highlighting inside UI-DIFF-VIEW."
  (let* ((full (merge-pathnames rel-path (uiop:ensure-directory-pathname repo-root)))
         (native (sb-ext:native-namestring full)))
    (handler-case
        (let ((st (sb-posix:lstat native)))
          (unless (sb-posix:s-isreg (sb-posix:stat-mode st))
            (return-from %make-untracked-file-diff
              (list (make-instance 'git-file-diff :new-path rel-path :status :added :binary-p t))))
          (let* ((limit (* 256 1024))
                 (bytes (with-open-file (in full :element-type '(unsigned-byte 8))
                          (let* ((len (min limit (file-length in)))
                                 (buf (make-array len :element-type '(unsigned-byte 8)))
                                 (n (read-sequence buf in)))
                            (values (subseq buf 0 n) (> (file-length in) limit))))))
            (multiple-value-bind (octets trunc-p) bytes
              (if (find 0 octets)
                  (list (make-instance 'git-file-diff :new-path rel-path :status :binary :binary-p t))
                  (let* ((text (sb-ext:octets-to-string octets :external-format '(:utf-8 :replacement #\?)))
                         (raw-lines (loop with len = (length text) and start = 0
                                          while (< start len)
                                          for nl = (position #\Newline text :start start)
                                          for end = (or nl len)
                                          for clean = (if (and (> end start) (char= #\Return (char text (1- end))))
                                                          (1- end) end)
                                          collect (subseq text start clean)
                                          do (setf start (if nl (1+ nl) len))))
                         (line-vec (make-array (length raw-lines)))
                         (fd (make-instance 'git-file-diff
                                            :old-path nil :new-path rel-path
                                            :status :added :truncated-p trunc-p
                                            :language (generix.syntax:detect-language rel-path)
                                            :added-count (length raw-lines)
                                            :deleted-count 0))
                         (hunk (make-instance 'git-hunk
                                              :file fd
                                              :old-start 0 :old-count 0
                                              :new-start 1 :new-count (length raw-lines)
                                              :header "(untracked new file)"
                                              :added-count (length raw-lines)
                                              :deleted-count 0)))
                    (loop for txt in raw-lines for i from 0 do
                      (setf (svref line-vec i)
                            (make-git-diff-line :kind :add :text txt :old-no nil :new-no (1+ i))))
                    (setf (git-hunk-lines hunk) line-vec
                          (file-diff-hunks fd) (list hunk))
                    (list fd))))))
      (error () nil))))

;;; ---------------------------------------------------------------------------
;;; 3. UI-GIT-WORKBENCH Widget Class
;;; ---------------------------------------------------------------------------

(defclass ui-git-workbench (ui-vstack)
  ((repo-root :initarg :repo-root :initform nil :reader git-view-repo-root
              :documentation "Canonical path of the active Git worktree/repository root.")
   (wb-app :initarg :wb-app :initform nil :accessor %gv-wb-app)
   (on-detach :initarg :on-detach :initform nil :accessor %gv-on-detach)
   (active-panel :initform :files :reader git-view-active-panel
                 :documentation "Currently active left-navigator panel keyword (:worktrees :files :branches :log :stashes).")
   ;; Cached repository snapshot
   (repo-info :initform nil :accessor %gv-repo-info)
   (files :initform nil :accessor %gv-files)
   (worktrees :initform nil :accessor %gv-worktrees)
   (branches :initform nil :accessor %gv-branches)
   (commits :initform nil :accessor %gv-commits)
   (stashes :initform nil :accessor %gv-stashes)
   (include-remotes-p :initform nil :accessor %gv-include-remotes-p)
   (preview-staged-p :initform nil :accessor %gv-preview-staged-p)
   (selected-file :initform nil :accessor %gv-selected-file)
   (selected-commit :initform nil :accessor %gv-selected-commit)
   (selected-stash :initform nil :accessor %gv-selected-stash)
   (current-diffs :initform nil :accessor %gv-current-diffs)
   ;; Passive agent ownership / read-only protection
   (agent-owner :initform nil :reader git-view-agent-owner
                :documentation "Name of the Agent Bus agent actively :WORKING in the current worktree, or NIL.")
   (agent-harness :initform nil :accessor %gv-agent-harness)
   (read-only-override-p :initform nil :accessor %gv-ro-override-p)
   ;; Async inbox & coalescing sequence numbers
   (inbox :initform (async:make-async-channel) :reader %gv-inbox)
   (refresh-seq :initform 0 :accessor %gv-refresh-seq)
   (diff-seq :initform 0 :accessor %gv-diff-seq)
   (busy-count :initform 0 :accessor %gv-busy-count)
   (rail-badge :initform nil :reader git-view-rail-badge
               :documentation "Cached short Workbench rail badge string (e.g. \"3M\" or \"!1\") or NIL (0 B read).")
   ;; Inline commit editor state
   (commit-editor-open-p :initform nil :reader git-view-commit-editor-open-p
                         :documentation "True when the inline multi-line Evil commit editor pane is open.")
   (commit-amend-p :initform nil :accessor %gv-commit-amend-p)
   ;; Widget references
   (repo-btn :accessor %gv-repo-btn)
   (branch-badge :accessor %gv-branch-badge)
   (ab-badge :accessor %gv-ab-badge)
   (op-badge :accessor %gv-op-badge)
   (agent-badge :accessor %gv-agent-badge)
   (unlock-btn :accessor %gv-unlock-btn)
   (confirm-banner :accessor %gv-confirm-banner)
   (repo-switcher-box :accessor %gv-repo-switcher-box)
   (repo-switcher-tbl :accessor %gv-repo-switcher-tbl)
   (auth-strip :accessor %gv-auth-strip)
   (auth-label :accessor %gv-auth-label)
   (nav-seg :accessor %gv-nav-seg)
   (nav-deck :accessor %gv-nav-deck)
   (wt-table :accessor %gv-wt-table)
   (files-table :accessor %gv-files-table)
   (branches-table :accessor %gv-branches-table)
   (remotes-btn :accessor %gv-remotes-btn)
   (log-table :accessor %gv-log-table)
   (stashes-table :accessor %gv-stashes-table)
   (mini-wt-label :accessor %gv-mini-wt-label)
   (mini-wt-strip :accessor %gv-mini-wt-strip)
   (stage-title :accessor %gv-stage-title)
   (stage-toggle-btn :accessor %gv-stage-toggle-btn)
   (commit-box :accessor %gv-commit-box)
   (commit-amend-btn :accessor %gv-commit-amend-btn)
   (commit-editor :accessor %gv-commit-editor)
   (diff-widget :reader git-view-diff-widget
                :documentation "Embedded phase-0 UI-DIFF-VIEW widget displaying the active diff.")
   (status-led :accessor %gv-status-led)
   (status-label :accessor %gv-status-label))
  (:default-initargs :id :git-workbench-view :padding 4 :gap 4 :weight 1 :focusable-p t)
  (:documentation "Reusable LazyGit x Magit interactive Git & Diff Workbench view widget,
hostable in Super-Workbench :GIT mode or as a standalone Generix window."))

(eval-when (:load-toplevel :execute)
  (let ((cls (find-class 'ui-git-workbench nil)))
    (when cls
      (dolist (slot (sb-mop:class-direct-slots cls))
        (let ((doc (documentation slot t)))
          (when doc
            (dolist (reader (sb-mop:slot-definition-readers slot))
              (unless (documentation reader 'function)
                (setf (documentation reader 'function) doc)))))))))

(defun git-view-read-only-agent-p (view)
  "Return T when VIEW's current worktree is actively owned by a :WORKING agent
and the user has not explicitly unlocked mutations."
  (and (not (null (git-view-agent-owner view)))
       (not (%gv-ro-override-p view))))

(defun %gv-set-status (view text &optional (led :ok))
  (setf (ui-label-text (%gv-status-label view)) (or text "")
        (led-state (%gv-status-led view)) led)
  (ui-invalidate (%gv-status-label view))
  (ui-invalidate (%gv-status-led view)))

(defun %gv-update-agent-chrome (view)
  (let ((owner (git-view-agent-owner view))
        (ro (git-view-read-only-agent-p view)))
    (cond
      ((and owner ro)
       (setf (ui-badge-caption (%gv-agent-badge view))
             (format nil "AGENT: ~A · READ-ONLY" owner)
             (ui-badge-color-role (%gv-agent-badge view)) :warn
             (ui-visible-p (%gv-agent-badge view)) t
             (ui-label-text (%gv-unlock-btn view)) "Unlock"
             (ui-visible-p (%gv-unlock-btn view)) t))
      (owner
       (setf (ui-badge-caption (%gv-agent-badge view))
             (format nil "AGENT: ~A · UNLOCKED" owner)
             (ui-badge-color-role (%gv-agent-badge view)) :err
             (ui-visible-p (%gv-agent-badge view)) t
             (ui-label-text (%gv-unlock-btn view)) "Re-lock"
             (ui-visible-p (%gv-unlock-btn view)) t))
      (t
       (setf (ui-visible-p (%gv-agent-badge view)) nil
             (ui-visible-p (%gv-unlock-btn view)) nil)))
    (ui-invalidate view :layout t)))

(defun %gv-guard-agent-write (view action-name thunk)
  "If an agent is :WORKING in this worktree and read-only mode is active, require
an explicit Tier-2 typed OVERRIDE confirmation before running THUNK."
  (if (git-view-read-only-agent-p view)
      (progn
        (%gv-set-status view
                        (format nil "Blocked ~A: agent ~A is working here (read-only)."
                                action-name (git-view-agent-owner view))
                        :warn)
        (banner-open (%gv-confirm-banner view)
                     (format nil "Agent ~A is :working in this worktree. Type OVERRIDE to unlock & ~A:"
                             (git-view-agent-owner view) action-name)
                     :input-p t :initial-text "" :confirm-label "Unlock"
                     :on-confirm (lambda (txt)
                                   (if (string-equal (string-trim '(#\Space #\Tab) txt) "OVERRIDE")
                                       (progn
                                         (setf (%gv-ro-override-p view) t)
                                         (%gv-update-agent-chrome view)
                                         (funcall thunk))
                                       (%gv-set-status view "Cancelled: worktree remains read-only." :warn)))))
      (funcall thunk)))

;;; ---------------------------------------------------------------------------
;;; 4. Async Snapshot Refresh & Diff Preview Pipeline
;;; ---------------------------------------------------------------------------

(defun %gv-compute-rail-badge (files)
  (let ((conflicts 0) (dirty 0))
    (dolist (f files)
      (if (git-file-conflicted-p f)
          (incf conflicts)
          (incf dirty)))
    (cond
      ((plusp conflicts) (format nil "!~D" conflicts))
      ((plusp dirty) (format nil "~DM" dirty))
      (t nil))))

(defun %gv-collect-snapshot (repo-dir include-remotes-p)
  "Worker-thread snapshot collector: gathers status, worktrees, branches, log,
stashes, and passive agent ownership in one bounded pass."
  (multiple-value-bind (repo files st-err) (git-status repo-dir)
    (when st-err
      (return-from %gv-collect-snapshot (list :error st-err)))
    (let ((root (git-repo-root repo)))
      (multiple-value-bind (wts) (git-list-worktrees root :measure-p t)
        (multiple-value-bind (brs) (git-list-branches root :include-remotes-p include-remotes-p)
          (multiple-value-bind (cms) (git-list-commits root :limit 80)
            (multiple-value-bind (sts) (git-list-stashes root)
              (multiple-value-bind (ag-name ag-harness) (worktree-active-agent root)
                ;; Attach passive train status map for worktrees
                (let ((train-map (make-hash-table :test #'equal)))
                  (dolist (wt wts)
                    (multiple-value-bind (tst) (worktree-train-status root (git-wt-path wt))
                      (when tst (setf (gethash (git-wt-path wt) train-map) tst))))
                  (list :ok repo files wts brs cms sts ag-name ag-harness train-map))))))))))

(defun %gv-apply-snapshot (view payload)
  (if (eq (first payload) :error)
      (progn
        (%gv-set-status view (second payload) :err)
        (setf (slot-value view 'rail-badge) nil))
      (destructuring-bind (_ok repo files wts brs cms sts ag-name ag-harness train-map) payload
        (declare (ignore _ok))
        (let* ((sorted-files (sort (copy-list files)
                                   (lambda (a b)
                                     (let ((ra (%file-section-rank a))
                                           (rb (%file-section-rank b)))
                                       (if (= ra rb)
                                           (string< (git-file-path a) (git-file-path b))
                                           (< ra rb))))))
               (root (git-repo-root repo))
               (br (git-repo-branch repo))
               (op (git-repo-operation-in-progress repo)))
          (setf (slot-value view 'repo-root) root
                (%gv-repo-info view) repo
                (%gv-files view) sorted-files
                (%gv-worktrees view) wts
                (%gv-branches view) brs
                (%gv-commits view) cms
                (%gv-stashes view) sts
                (slot-value view 'agent-owner) ag-name
                (%gv-agent-harness view) ag-harness
                (slot-value view 'rail-badge) (%gv-compute-rail-badge sorted-files))
          ;; Header badges
          (setf (ui-label-text (%gv-repo-btn view)) (format nil "REPO: ~A v" (%basename root))
                (ui-badge-caption (%gv-branch-badge view)) br
                (ui-badge-caption (%gv-ab-badge view)) (%ab-str (git-repo-ahead repo) (git-repo-behind repo)))
          (if op
              (setf (ui-badge-caption (%gv-op-badge view)) (string-upcase (symbol-name op))
                    (ui-visible-p (%gv-op-badge view)) t)
              (setf (ui-visible-p (%gv-op-badge view)) nil))
          (%gv-update-agent-chrome view)

          ;; Populate Worktrees table + Pinned Mini-Bar
          (setf (ui-rows (%gv-wt-table view))
                (loop for wt in wts
                      for wt-ag = (nth-value 0 (worktree-active-agent (git-wt-path wt)))
                      for tr = (gethash (git-wt-path wt) train-map)
                      for tag = (cond
                                  ((and wt-ag tr) (format nil "~A · ~A" wt-ag (string-upcase (symbol-name tr))))
                                  (wt-ag (format nil "AGENT:~A" wt-ag))
                                  (tr (string-upcase (symbol-name tr)))
                                  ((git-wt-main-p wt) "MAIN")
                                  (t ""))
                      collect (list wt
                                    (if (string= (git-wt-path wt) root)
                                        (format nil "* ~A" (git-wt-branch wt))
                                        (git-wt-branch wt))
                                    (%ab-str (git-wt-ahead wt) (git-wt-behind wt))
                                    (if (plusp (git-wt-dirty-count wt))
                                        (format nil "~DM" (git-wt-dirty-count wt))
                                        "clean")
                                    tag)))
          (setf (ui-label-text (%gv-mini-wt-label view))
                (format nil "WT (~D): ~A  [~A]" (length wts) br (%basename root)))

          ;; Populate Files table
          (setf (ui-rows (%gv-files-table view))
                (loop for f in sorted-files
                      collect (list f
                                    (%file-xy-str f)
                                    (%file-section-tag f)
                                    (if (git-file-old-path f)
                                        (format nil "~A -> ~A" (git-file-old-path f) (git-file-path f))
                                        (git-file-path f)))))

          ;; Populate Branches table
          (setf (ui-rows (%gv-branches-table view))
                (loop for b in brs
                      collect (list b
                                    (if (git-branch-current-p b) "*" " ")
                                    (git-branch-name b)
                                    (%ab-str (git-branch-ahead b) (git-branch-behind b))
                                    (%short-sha-str (git-branch-sha b))
                                    (git-branch-subject b))))

          ;; Populate Commits table
          (setf (ui-rows (%gv-log-table view))
                (loop for c in cms
                      collect (list c
                                    (git-commit-short-sha c)
                                    (if (git-commit-refs c)
                                        (format nil "[~{~A~^,~}] ~A" (git-commit-refs c) (git-commit-subject c))
                                        (git-commit-subject c))
                                    (git-commit-author c))))

          ;; Populate Stashes table
          (setf (ui-rows (%gv-stashes-table view))
                (loop for s in sts
                      collect (list s (git-stash-ref s) (git-stash-message s))))

          ;; Update panel badge counts in status
          (%gv-set-status view
                          (format nil "~A · ~D file~:P · ~D worktree~:P~@[ · READ-ONLY (~A)~]"
                                  br (length sorted-files) (length wts)
                                  (when (git-view-read-only-agent-p view) ag-name))
                          (if (git-view-read-only-agent-p view) :warn :ok))

          ;; Keep or pick initial preview target
          (%gv-refresh-current-preview view :sync-p t)
          (ui-invalidate view :layout t)))))

(defun %gv-apply-diff-result (view title staged-p diffs err)
  (setf (%gv-current-diffs view) diffs)
  (setf (ui-label-text (%gv-stage-title view)) (or title "Diff Stage"))
  (let ((f (%gv-selected-file view)))
    (if (and (eq (git-view-active-panel view) :files)
             f (git-file-staged-p f) (git-file-unstaged-p f))
        (setf (ui-label-text (%gv-stage-toggle-btn view))
              (if staged-p "Showing: STAGED" "Showing: UNSTAGED")
              (ui-visible-p (%gv-stage-toggle-btn view)) t)
        (setf (ui-visible-p (%gv-stage-toggle-btn view)) nil)))
  (cond
    (err
     (setf (diff-view-empty-text (git-view-diff-widget view)) err
           (diff-view-files (git-view-diff-widget view)) nil))
    ((null diffs)
     (setf (diff-view-empty-text (git-view-diff-widget view))
           (if staged-p "No staged diff for selection." "Working tree clean — no diff.")
           (diff-view-files (git-view-diff-widget view)) nil))
    (t
     (setf (diff-view-files (git-view-diff-widget view)) diffs)))
  (ui-invalidate view :layout t))

(defun %gv-request-file-preview (view file-status &key sync-p)
  (let ((root (git-view-repo-root view)))
    (setf (%gv-selected-file view) file-status)
    (unless (and root file-status)
      (%gv-apply-diff-result view "Diff Stage" nil nil nil)
      (return-from %gv-request-file-preview nil))
    ;; Choose staged vs unstaged automatically unless both exist
    (let* ((both-p (and (git-file-staged-p file-status) (git-file-unstaged-p file-status)))
           (staged-p (if both-p
                         (%gv-preview-staged-p view)
                         (git-file-staged-p file-status)))
           (path (git-file-path file-status))
           (title (format nil "~A  [~A]" path (if (git-file-untracked-p file-status)
                                                  "UNTRACKED"
                                                  (if staged-p "STAGED" "UNSTAGED"))))
           (seq (incf (%gv-diff-seq view))))
      (setf (%gv-preview-staged-p view) staged-p)
      (flet ((compute ()
               (if (git-file-untracked-p file-status)
                   (values (%make-untracked-file-diff root path) nil)
                   (multiple-value-bind (diffs err) (git-diff-file root path :staged-p staged-p)
                     (values diffs err)))))
        (if sync-p
            (multiple-value-bind (diffs err) (compute)
              (%gv-apply-diff-result view title staged-p diffs err))
            (progn
              (incf (%gv-busy-count view))
              (async:submit-async-job
               (lambda ()
                 (multiple-value-bind (diffs err) (compute)
                   (async:channel-post (%gv-inbox view) (list :diff seq title staged-p diffs err))))
               :name "git-wb diff")))))))

(defun %gv-request-commit-preview (view commit &key sync-p)
  (let ((root (git-view-repo-root view)))
    (setf (%gv-selected-commit view) commit)
    (unless (and root commit)
      (%gv-apply-diff-result view "Commit Diff" nil nil nil)
      (return-from %gv-request-commit-preview nil))
    (let ((sha (git-commit-sha commit))
          (title (format nil "~A  ~A" (git-commit-short-sha commit) (git-commit-subject commit)))
          (seq (incf (%gv-diff-seq view))))
      (if sync-p
          (multiple-value-bind (diffs err) (git-diff-commit root sha)
            (%gv-apply-diff-result view title nil diffs err))
          (progn
            (incf (%gv-busy-count view))
            (async:submit-async-job
             (lambda ()
               (multiple-value-bind (diffs err) (git-diff-commit root sha)
                 (async:channel-post (%gv-inbox view) (list :diff seq title nil diffs err))))
             :name "git-wb commit-diff"))))))

(defun %gv-request-stash-preview (view stash &key sync-p)
  (let ((root (git-view-repo-root view)))
    (setf (%gv-selected-stash view) stash)
    (unless (and root stash)
      (%gv-apply-diff-result view "Stash Diff" nil nil nil)
      (return-from %gv-request-stash-preview nil))
    (let ((ref (git-stash-ref stash))
          (title (format nil "~A  ~A" (git-stash-ref stash) (git-stash-message stash)))
          (seq (incf (%gv-diff-seq view))))
      (flet ((compute ()
               (multiple-value-bind (out err)
                   (git-run root (list "stash" "show" "-p" "--no-ext-diff" "--no-color" ref)
                            :output-limit *git-diff-output-limit*)
                 (if err
                     (values nil err)
                     (values (parse-unified-diff out) nil)))))
        (if sync-p
            (multiple-value-bind (diffs err) (compute)
              (%gv-apply-diff-result view title nil diffs err))
            (progn
              (incf (%gv-busy-count view))
              (async:submit-async-job
               (lambda ()
                 (multiple-value-bind (diffs err) (compute)
                   (async:channel-post (%gv-inbox view) (list :diff seq title nil diffs err))))
               :name "git-wb stash-diff")))))))

(defun %gv-refresh-current-preview (view &key sync-p)
  (case (git-view-active-panel view)
    (:files
     (let* ((files (%gv-files view))
            (prev (%gv-selected-file view))
            (match (and prev (find (git-file-path prev) files :key #'git-file-path :test #'string=)))
            (pick (or match (first files))))
       (%gv-request-file-preview view pick :sync-p sync-p)))
    (:log
     (let* ((cms (%gv-commits view))
            (prev (%gv-selected-commit view))
            (match (and prev (find (git-commit-sha prev) cms :key #'git-commit-sha :test #'string=)))
            (pick (or match (first cms))))
       (%gv-request-commit-preview view pick :sync-p sync-p)))
    (:stashes
     (let* ((sts (%gv-stashes view))
            (pick (or (ui-value (%gv-stashes-table view)) (first sts))))
       (%gv-request-stash-preview view pick :sync-p sync-p)))
    (otherwise
     ;; Worktrees / Branches: preview first dirty file if any, else HEAD commit diff
     (cond
       ((%gv-files view)
        (%gv-request-file-preview view (first (%gv-files view)) :sync-p sync-p))
       ((%gv-commits view)
        (%gv-request-commit-preview view (first (%gv-commits view)) :sync-p sync-p))
       (t
        (%gv-apply-diff-result view "Diff Stage" nil nil nil))))))

(defun git-view-refresh (view &key sync-p)
  "Refresh Git status, worktrees, branches, commits, and stashes for VIEW.
Runs asynchronously on a worker thread unless SYNC-P is true."
  (let ((root (git-view-repo-root view)))
    (unless root
      (%gv-set-status view "No Git repository selected. Press R to choose one." :warn)
      (return-from git-view-refresh nil))
    (let ((seq (incf (%gv-refresh-seq view)))
          (remotes (%gv-include-remotes-p view)))
      (if sync-p
          (%gv-apply-snapshot view (%gv-collect-snapshot root remotes))
          (progn
            (incf (%gv-busy-count view))
            (%gv-set-status view (format nil "Refreshing ~A..." (%basename root)) :warn)
            (async:submit-async-job
             (lambda ()
               (async:channel-post (%gv-inbox view)
                                   (list :snapshot seq (%gv-collect-snapshot root remotes))))
             :name "git-wb refresh")))))
  view)

(defun git-view-set-repo (view repo-path &key sync-p)
  "Switch VIEW to REPO-PATH (resolving its Git root), clear read-only override,
record it in the persisted MRU list, and refresh."
  (multiple-value-bind (root) (git-repo-root-for-path repo-path)
    (unless root
      (%gv-set-status view (format nil "Not a Git repository: ~A" repo-path) :err)
      (return-from git-view-set-repo nil))
    (setf (slot-value view 'repo-root) root
          (%gv-ro-override-p view) nil
          (%gv-selected-file view) nil
          (%gv-selected-commit view) nil
          (%gv-selected-stash view) nil
          (ui-visible-p (%gv-repo-switcher-box view)) nil
          (ui-visible-p (%gv-auth-strip view)) nil)
    (record-recent-repo root)
    (git-view-refresh view :sync-p sync-p)
    root))

(defun git-view-select-panel (view panel)
  "Switch VIEW's left navigator to PANEL (:WORKTREES :FILES :BRANCHES :LOG :STASHES)."
  (let ((idx (position panel +panel-order+)))
    (when idx
      (setf (slot-value view 'active-panel) panel
            (ui-value (%gv-nav-seg view)) panel
            (ui-selected-index (%gv-nav-deck view)) idx
            (ui-visible-p (%gv-mini-wt-strip view)) (not (eq panel :worktrees)))
      (%gv-refresh-current-preview view :sync-p nil)
      (ui-invalidate view :layout t)
      panel)))

(defun git-view-poll (view)
  "Drain completed async Git results for VIEW on the compositor thread.
Allocates strictly 0 B when no async replies are pending."
  (let ((msgs (async:channel-drain (%gv-inbox view))))
    (when msgs
      (dolist (msg msgs)
        (ecase (first msg)
          (:snapshot
           (setf (%gv-busy-count view) (max 0 (1- (%gv-busy-count view))))
           (when (= (second msg) (%gv-refresh-seq view))
             (%gv-apply-snapshot view (third msg))))
          (:diff
           (setf (%gv-busy-count view) (max 0 (1- (%gv-busy-count view))))
           (when (= (second msg) (%gv-diff-seq view))
             (%gv-apply-diff-result view (third msg) (fourth msg) (fifth msg) (sixth msg))))
          (:op-done
           (setf (%gv-busy-count view) (max 0 (1- (%gv-busy-count view))))
           (destructuring-bind (_tag ok text auth-err-p refresh-p) msg
             (declare (ignore _tag))
             (cond
               (ok
                (setf (ui-visible-p (%gv-auth-strip view)) nil)
                (%gv-set-status view text :ok)
                (ui-play-sound :click)
                (when refresh-p (git-view-refresh view)))
               (t
                (%gv-set-status view text :err)
                (when auth-err-p
                  (setf (ui-label-text (%gv-auth-label view))
                        (format nil "Auth failed: ~A" (subseq text 0 (min 96 (length text))))
                        (ui-visible-p (%gv-auth-strip view)) t))
                (ui-invalidate view :layout t)))))))
      t)))

;;; ---------------------------------------------------------------------------
;;; 5. Mutating Actions, Inline Commit Editor & Repo Switcher
;;; ---------------------------------------------------------------------------

(defun %gv-run-mutation (view action-name op-thunk &key (refresh-p t) sync-p)
  (%gv-guard-agent-write
   view action-name
   (lambda ()
     (if sync-p
         (multiple-value-bind (ok text auth-err-p) (funcall op-thunk)
           (if ok
               (progn
                 (setf (ui-visible-p (%gv-auth-strip view)) nil)
                 (%gv-set-status view text :ok)
                 (when refresh-p (git-view-refresh view :sync-p t)))
               (progn
                 (%gv-set-status view text :err)
                 (when auth-err-p
                   (setf (ui-label-text (%gv-auth-label view)) text
                         (ui-visible-p (%gv-auth-strip view)) t)))))
         (progn
           (incf (%gv-busy-count view))
           (%gv-set-status view (format nil "Running ~A..." action-name) :warn)
           (async:submit-async-job
            (lambda ()
              (multiple-value-bind (ok text auth-err-p) (funcall op-thunk)
                (async:channel-post (%gv-inbox view)
                                    (list :op-done ok text auth-err-p refresh-p))))
            :name (format nil "git-wb ~A" action-name)))))))

(defun %gv-selected-object (view)
  (case (git-view-active-panel view)
    (:worktrees (ui-value (%gv-wt-table view)))
    (:files (or (ui-value (%gv-files-table view)) (%gv-selected-file view)))
    (:branches (ui-value (%gv-branches-table view)))
    (:log (or (ui-value (%gv-log-table view)) (%gv-selected-commit view)))
    (:stashes (or (ui-value (%gv-stashes-table view)) (%gv-selected-stash view)))))

(defun %gv-toggle-stage-selected-file (view &key sync-p)
  (let ((f (or (ui-value (%gv-files-table view)) (%gv-selected-file view)))
        (root (git-view-repo-root view)))
    (when (and f root)
      (if (and (git-file-staged-p f) (not (git-file-unstaged-p f)))
          (%gv-run-mutation view "unstage file"
                            (lambda () (git-unstage-file root (git-file-path f)))
                            :sync-p sync-p)
          (%gv-run-mutation view "stage file"
                            (lambda () (git-stage-file root (git-file-path f)))
                            :sync-p sync-p)))))

(defun %gv-discard-selected-file (view)
  (let ((f (or (ui-value (%gv-files-table view)) (%gv-selected-file view)))
        (root (git-view-repo-root view)))
    (when (and f root (or (git-file-unstaged-p f) (git-file-untracked-p f)))
      (%gv-guard-agent-write
       view "discard file"
       (lambda ()
         (banner-open (%gv-confirm-banner view)
                      (format nil "Discard ~A (~A)? This cannot be undone."
                              (git-file-path f)
                              (if (git-file-untracked-p f) "delete untracked file" "revert unstaged edits"))
                      :confirm-label "Discard"
                      :on-confirm (lambda (txt)
                                    (declare (ignore txt))
                                    (%gv-run-mutation view "discard file"
                                                      (lambda () (git-discard-file root f))))))))))

(defun %gv-open-quick-commit (view)
  (let ((root (git-view-repo-root view)))
    (when root
      (%gv-guard-agent-write
       view "commit"
       (lambda ()
         (banner-open (%gv-confirm-banner view)
                      "Quick Commit message (staged changes):"
                      :input-p t :initial-text "" :confirm-label "Commit"
                      :on-confirm (lambda (msg)
                                    (%gv-run-mutation view "commit"
                                                      (lambda () (git-commit-changes root msg))))))))))

(defun git-view-open-commit-editor (view &key amend-p)
  "Open the inline multi-line Evil commit editor pane above the live staged diff."
  (let ((root (git-view-repo-root view)))
    (unless root (return-from git-view-open-commit-editor nil))
    (%gv-guard-agent-write
     view (if amend-p "amend commit" "commit")
     (lambda ()
       (let* ((seed (if amend-p
                        (or (git-run root '("log" "-1" "--pretty=%B")) "")
                        ""))
              (buf (ed:make-editor-buffer :name "*COMMIT_EDITMSG*" :text seed :syntax :plain)))
         (setf (slot-value view 'commit-editor-open-p) t
               (%gv-commit-amend-p view) (not (null amend-p))
               (ed:editor-view-buffer (%gv-commit-editor view)) buf
               (ui-button-latched-p (%gv-commit-amend-btn view)) (not (null amend-p))
               (ui-visible-p (%gv-commit-box view)) t)
         ;; Preview full staged diff below the commit editor so user reviews while writing
         (multiple-value-bind (sdiffs err) (git-diff-worktree root :staged-p t)
           (%gv-apply-diff-result view "Staged Changes to Commit" t sdiffs err))
         (let ((r (ui-root-of view)))
           (when r (ui-focus r (%gv-commit-editor view))))
         (ui-invalidate view :layout t)
         t)))))

(defun git-view-close-commit-editor (view)
  "Close the inline multi-line commit editor pane in VIEW."
  (when (git-view-commit-editor-open-p view)
    (setf (slot-value view 'commit-editor-open-p) nil
          (%gv-commit-amend-p view) nil
          (ui-visible-p (%gv-commit-box view)) nil)
    (%gv-refresh-current-preview view :sync-p nil)
    (let ((r (ui-root-of view)))
      (when r (ui-focus r view)))
    (ui-invalidate view :layout t))
  view)

(defun %gv-submit-commit-editor (view)
  (let* ((root (git-view-repo-root view))
         (buf (ed:editor-view-buffer (%gv-commit-editor view)))
         (msg (ed:buffer-text buf))
         (amend (%gv-commit-amend-p view)))
    (when root
      (git-view-close-commit-editor view)
      (%gv-run-mutation view (if amend "amend" "commit")
                        (lambda () (git-commit-changes root msg :amend-p amend))))))

(defun %gv-toggle-repo-switcher (view)
  (let* ((box (%gv-repo-switcher-box view))
         (show (not (ui-visible-p box))))
    (when show
      (let ((repos (discover-known-repos (%gv-wb-app view) (git-view-repo-root view))))
        (setf (ui-rows (%gv-repo-switcher-tbl view))
              (loop for r in repos
                    collect (list r (%basename r) r)))))
    (setf (ui-visible-p box) show)
    (ui-invalidate view :layout t)))

(defun %gv-prompt-new-branch (view)
  (let ((root (git-view-repo-root view)))
    (when root
      (%gv-guard-agent-write
       view "create branch"
       (lambda ()
         (banner-open (%gv-confirm-banner view)
                      "New branch name:"
                      :input-p t :initial-text "feat/" :confirm-label "Create"
                      :on-confirm (lambda (name)
                                    (%gv-run-mutation view "create branch"
                                                      (lambda ()
                                                        (git-create-branch root (string-trim '(#\Space #\Tab) name)))))))))))

(defun %gv-prompt-delete-branch (view)
  (let ((br (ui-value (%gv-branches-table view)))
        (root (git-view-repo-root view)))
    (when (and br root (not (git-branch-current-p br)) (not (git-branch-remote-p br)))
      (%gv-guard-agent-write
       view "delete branch"
       (lambda ()
         (banner-open (%gv-confirm-banner view)
                      (format nil "Delete local branch ~A (`git branch -d`)?" (git-branch-name br))
                      :confirm-label "Delete"
                      :on-confirm (lambda (txt)
                                    (declare (ignore txt))
                                    (%gv-run-mutation view "delete branch"
                                                      (lambda () (git-delete-branch root (git-branch-name br)))))))))))

(defun %gv-prompt-new-worktree (view)
  (let ((root (git-view-repo-root view)))
    (when root
      (banner-open (%gv-confirm-banner view)
                   "New worktree slug (creates ../<repo>-wt-<slug> on feat/<slug>):"
                   :input-p t :initial-text "" :confirm-label "Create WT"
                   :on-confirm (lambda (slug)
                                 (let* ((clean (string-trim '(#\Space #\Tab) slug))
                                        (parent (uiop:pathname-parent-directory-pathname
                                                 (uiop:ensure-directory-pathname root)))
                                        (target (sb-ext:native-namestring
                                                 (merge-pathnames (format nil "~A-wt-~A" (%basename root) clean)
                                                                  parent)))
                                        (br (format nil "feat/~A" clean)))
                                   (when (plusp (length clean))
                                     (%gv-run-mutation view "create worktree"
                                                       (lambda () (git-add-worktree root target br))))))))))

(defun %gv-prompt-stash-save (view)
  (let ((root (git-view-repo-root view)))
    (when root
      (%gv-guard-agent-write
       view "stash save"
       (lambda ()
         (banner-open (%gv-confirm-banner view)
                      "Stash message (optional):"
                      :input-p t :initial-text "" :confirm-label "Stash"
                      :on-confirm (lambda (msg)
                                    (%gv-run-mutation view "stash push"
                                                      (lambda () (git-stash-push root msg))))))))))

(defun %gv-prompt-stash-drop (view)
  (let ((st (ui-value (%gv-stashes-table view)))
        (root (git-view-repo-root view)))
    (when (and st root)
      (%gv-guard-agent-write
       view "drop stash"
       (lambda ()
         (banner-open (%gv-confirm-banner view)
                      (format nil "Drop ~A (~A)? This cannot be undone."
                              (git-stash-ref st) (git-stash-message st))
                      :confirm-label "Drop"
                      :on-confirm (lambda (txt)
                                    (declare (ignore txt))
                                    (%gv-run-mutation view "drop stash"
                                                      (lambda () (git-stash-drop root (git-stash-ref st)))))))))))

;;; ---------------------------------------------------------------------------
;;; 6. Widget Construction (MAKE-GIT-WORKBENCH-VIEW)
;;; ---------------------------------------------------------------------------

(defun make-git-workbench-view (&key repo-path wb-app on-detach (auto-refresh-p t) sync-p)
  "Construct a shared UI-GIT-WORKBENCH widget optionally bound to REPO-PATH and WB-APP."
  (let ((view (make-instance 'ui-git-workbench :wb-app wb-app :on-detach on-detach)))
    (let* (;; Header controls
           (repo-btn (ui-btn "REPO: -" (lambda () (%gv-toggle-repo-switcher view))
                             :id :git-repo-btn :hint "Switch Git repository (R)"))
           (br-badge (make-instance 'ui-badge :id :git-branch-badge :caption "—"
                                    :surface :sunken-well :color-role :kw :hint "Active branch"))
           (ab-badge (make-instance 'ui-badge :id :git-ab-badge :caption "0/0"
                                    :surface :sunken-well :color-role :muted :hint "Ahead / Behind upstream"))
           (op-badge (make-instance 'ui-badge :id :git-op-badge :caption ""
                                    :surface :pill :color-role :warn :visible-p nil
                                    :hint "Git sequencer operation in progress"))
           (ag-badge (make-instance 'ui-badge :id :git-agent-badge :caption ""
                                    :surface :pill :color-role :warn :visible-p nil
                                    :hint "Active AI agent working in this worktree"))
           (unlock-btn (ui-btn "Unlock"
                               (lambda ()
                                 (if (git-view-read-only-agent-p view)
                                     (%gv-guard-agent-write view "unlock worktree" (lambda () nil))
                                     (progn
                                       (setf (%gv-ro-override-p view) nil)
                                       (%gv-update-agent-chrome view)
                                       (%gv-set-status view "Worktree re-locked to read-only." :warn))))
                               :id :git-unlock-btn :visible-p nil
                               :hint "Toggle read-only protection on agent-owned worktree"))
           (header-bar
             (ui-toolbar :id :git-header-bar :raised-p t :gap 4
               repo-btn br-badge ab-badge op-badge ag-badge unlock-btn
               (ui-lbl "" :weight 1)
               (ui-btn "Fetch" (lambda () (%gv-run-mutation view "fetch" (lambda () (git-fetch (git-view-repo-root view)))))
                       :id :git-btn-fetch :hint "Fetch remotes (F)")
               (ui-btn "Pull" (lambda () (%gv-run-mutation view "pull" (lambda () (git-pull (git-view-repo-root view)))))
                       :id :git-btn-pull :hint "Pull from upstream")
               (ui-btn "Push" (lambda () (%gv-run-mutation view "push" (lambda () (git-push (git-view-repo-root view)))))
                       :id :git-btn-push :hint "Push to remote (P)")
               (ui-btn "Commit" (lambda () (git-view-open-commit-editor view))
                       :id :git-btn-commit :primary t :hint "Open inline Commit Editor (C) or quick commit (c)")
               (ui-btn "Refresh" (lambda () (git-view-refresh view))
                       :id :git-btn-refresh :hint "Refresh repo state (g)")
               (ui-btn "->Agent"
                       (lambda ()
                         (multiple-value-bind (ok msg)
                             (send-git-object-to-agent (or (%gv-selected-object view) (%gv-repo-info view)))
                           (%gv-set-status view msg (if ok :ok :err))))
                       :id :git-btn-agent :hint "Send selected Git object to active Agent target")
               (when on-detach
                 (ui-btn "DETACH" on-detach :id :git-btn-detach
                         :hint "Open Git Workbench in its own standalone window"))))

           ;; Inline Confirm Banner
           (confirm (make-instance 'ui-confirm-banner :id :git-confirm-banner))

           ;; Collapsible Inline Repo Switcher
           (repo-tbl (make-instance 'git-presentation-table :id :git-repo-switcher-tbl
                                    :headers '("Repo" "Path") :column-weights '(2 5) :fit-viewport-p t
                                    :action (lambda (n)
                                              (let ((p (ui-value n)))
                                                (when (stringp p) (git-view-set-repo view p))))))
           (repo-box (ui-col :id :git-repo-switcher-box :padding 4 :gap 4 :visible-p nil
                       (ui-row :padding 0 :gap 6
                         (ui-lbl "Switch Repository" :font :ui-bold :weight 1)
                         (ui-btn "Close" (lambda () (setf (ui-visible-p (%gv-repo-switcher-box view)) nil)
                                           (ui-invalidate view :layout t))))
                       (ui-scroll repo-tbl :min-h 96 :weight 0)))

           ;; Auth Error Fallback Strip
           (auth-lbl (ui-lbl "" :id :git-auth-label :font :mono-small :color-role :err :weight 1))
           (auth-strip (ui-toolbar :id :git-auth-strip :raised-p t :gap 6 :visible-p nil
                         auth-lbl
                         (ui-btn "Open glish in repo"
                                 (lambda ()
                                   (multiple-value-bind (ok msg)
                                       (open-glish-in-repo (git-view-repo-root view) (%gv-wb-app view))
                                     (%gv-set-status view msg (if ok :ok :warn))))
                                 :id :git-btn-auth-glish :primary t)
                         (ui-btn "Dismiss"
                                 (lambda ()
                                   (setf (ui-visible-p (%gv-auth-strip view)) nil)
                                   (ui-invalidate view :layout t)))))

           ;; Left Navigator Panels (1..5)
           (nav-seg (make-instance 'ui-segmented-bar :id :git-nav-seg
                                   :options '((:worktrees . "1 WT")
                                              (:files . "2 Files")
                                              (:branches . "3 Br")
                                              (:log . "4 Log")
                                              (:stashes . "5 Stash"))
                                   :value :files
                                   :on-change (lambda (n val) (declare (ignore n)) (git-view-select-panel view val))))

           (wt-tbl (make-instance 'git-presentation-table :id :git-wt-table
                                  :headers '("Branch" "A/B" "Dirty" "Agent / Train")
                                  :column-weights '(3 2 1 3) :fit-viewport-p t
                                  :action (lambda (n)
                                            (let ((wt (ui-value n)))
                                              (when (typep wt 'git-worktree)
                                                (git-view-set-repo view (git-wt-path wt)))))))
           (wt-page (ui-col :id :git-page-wt :gap 4 :padding 2 :weight 1
                      (ui-toolbar :raised-p t :gap 4
                        (ui-btn "Switch" (lambda ()
                                           (let ((wt (ui-value wt-tbl)))
                                             (when wt (git-view-set-repo view (git-wt-path wt)))))
                                :primary t :hint "Switch Git Workbench to selected worktree")
                        (ui-btn "+ Worktree" (lambda () (%gv-prompt-new-worktree view))
                                :hint "Create linked worktree (feat/<slug>)")
                        (ui-btn "Inspect" (lambda () (inspect-git-object (ui-value wt-tbl) (%gv-wb-app view)))))
                      (ui-scroll wt-tbl :weight 1)))

           (files-tbl (make-instance 'git-presentation-table :id :git-files-table
                                     :headers '("XY" "State" "Path")
                                     :column-weights '(1 2 6) :fit-viewport-p t
                                     :action (lambda (n)
                                               (let ((f (ui-value n)))
                                                 (when (typep f 'git-file-status)
                                                   (%gv-request-file-preview view f))))))
           (files-page (ui-col :id :git-page-files :gap 4 :padding 2 :weight 1
                         (ui-toolbar :raised-p t :gap 4
                           (ui-btn "Stage" (lambda () (%gv-toggle-stage-selected-file view))
                                   :id :git-btn-stage-file :primary t :hint "Toggle stage/unstage selected file (Space)")
                           (ui-btn "All" (lambda () (%gv-run-mutation view "stage all"
                                                                      (lambda () (git-stage-all (git-view-repo-root view)))))
                                   :hint "Stage all changes (a)")
                           (ui-btn "Discard" (lambda () (%gv-discard-selected-file view))
                                   :hint "Discard unstaged changes in selected file (x)")
                           (ui-btn "Open" (lambda ()
                                            (let ((f (or (ui-value files-tbl) (%gv-selected-file view))))
                                              (when f
                                                (multiple-value-bind (ok msg)
                                                    (open-git-file-in-editor (git-view-repo-root view)
                                                                             (git-file-path f) 1 (%gv-wb-app view))
                                                  (%gv-set-status view msg (if ok :ok :err))))))))
                         (ui-scroll files-tbl :weight 1)))

           (br-tbl (make-instance 'git-presentation-table :id :git-branches-table
                                  :headers '("*" "Branch" "A/B" "SHA" "Subject")
                                  :column-weights '(1 3 2 2 4) :fit-viewport-p t))
           (rem-btn (ui-btn "Remotes"
                            (lambda ()
                              (setf (%gv-include-remotes-p view) (not (%gv-include-remotes-p view))
                                    (ui-button-latched-p (%gv-remotes-btn view)) (%gv-include-remotes-p view))
                              (git-view-refresh view))
                            :id :git-btn-remotes :hint "Toggle remote-tracking branches"))
           (br-page (ui-col :id :git-page-branches :gap 4 :padding 2 :weight 1
                      (ui-toolbar :raised-p t :gap 4
                        (ui-btn "Checkout" (lambda ()
                                             (let ((b (ui-value br-tbl)))
                                               (when b
                                                 (%gv-run-mutation view "checkout"
                                                                   (lambda () (git-checkout-branch (git-view-repo-root view)
                                                                                                   (git-branch-name b)))))))
                                :primary t)
                        (ui-btn "+ New" (lambda () (%gv-prompt-new-branch view)) :hint "Create branch (b)")
                        (ui-btn "Del" (lambda () (%gv-prompt-delete-branch view)) :hint "Delete local branch")
                        rem-btn)
                      (ui-scroll br-tbl :weight 1)))

           (log-tbl (make-instance 'git-presentation-table :id :git-log-table
                                   :headers '("SHA" "Subject" "Author")
                                   :column-weights '(2 6 3) :fit-viewport-p t
                                   :action (lambda (n)
                                             (let ((c (ui-value n)))
                                               (when (typep c 'git-commit)
                                                 (%gv-request-commit-preview view c))))))
           (log-page (ui-col :id :git-page-log :gap 4 :padding 2 :weight 1
                       (ui-toolbar :raised-p t :gap 4
                         (ui-btn "Diff" (lambda ()
                                          (let ((c (ui-value log-tbl)))
                                            (when c (%gv-request-commit-preview view c))))
                                 :primary t)
                         (ui-btn "Inspect" (lambda () (inspect-git-object (ui-value log-tbl) (%gv-wb-app view))))
                         (ui-btn "->Agent" (lambda ()
                                             (multiple-value-bind (ok msg)
                                                 (send-git-object-to-agent (ui-value log-tbl))
                                               (%gv-set-status view msg (if ok :ok :err))))))
                       (ui-scroll log-tbl :weight 1)))

           (st-tbl (make-instance 'git-presentation-table :id :git-stashes-table
                                  :headers '("Ref" "Message")
                                  :column-weights '(2 6) :fit-viewport-p t
                                  :action (lambda (n)
                                            (let ((s (ui-value n)))
                                              (when (typep s 'git-stash)
                                                (%gv-request-stash-preview view s))))))
           (st-page (ui-col :id :git-page-stashes :gap 4 :padding 2 :weight 1
                      (ui-toolbar :raised-p t :gap 4
                        (ui-btn "+ Save" (lambda () (%gv-prompt-stash-save view)) :primary t)
                        (ui-btn "Apply" (lambda ()
                                          (let ((s (ui-value st-tbl)))
                                            (when s
                                              (%gv-run-mutation view "apply stash"
                                                                (lambda () (git-stash-apply (git-view-repo-root view)
                                                                                            (git-stash-ref s))))))))
                        (ui-btn "Pop" (lambda ()
                                        (let ((s (ui-value st-tbl)))
                                          (when s
                                            (%gv-run-mutation view "pop stash"
                                                              (lambda () (git-stash-apply (git-view-repo-root view)
                                                                                          (git-stash-ref s) :pop-p t)))))))
                        (ui-btn "Drop" (lambda () (%gv-prompt-stash-drop view))))
                      (ui-scroll st-tbl :weight 1)))

           (nav-deck (make-instance 'ui-deck :id :git-nav-deck :selected-index 1 :weight 1
                                    :children (list wt-page files-page br-page log-page st-page)))

           ;; Pinned compact Worktrees mini-bar at bottom of Navigator
           (mini-wt-lbl (ui-lbl "WT: -" :id :git-mini-wt-lbl :font :mono-small :color-role :kw :weight 1))
           (mini-wt-strip (ui-toolbar :id :git-mini-wt-strip :raised-p t :gap 4
                            mini-wt-lbl
                            (ui-btn "WTs" (lambda () (git-view-select-panel view :worktrees))
                                    :hint "Jump to Worktrees panel (1)")))

           (left-pane (ui-col :id :git-nav-pane :padding 0 :gap 4 :min-w 240
                        nav-seg nav-deck mini-wt-strip))

           ;; Right Diff & Detail Stage
           (stage-title (ui-lbl "Diff Stage" :id :git-stage-title :font :ui-bold :weight 1))
           (stage-tog (ui-btn "Showing: UNSTAGED"
                              (lambda ()
                                (setf (%gv-preview-staged-p view) (not (%gv-preview-staged-p view)))
                                (%gv-request-file-preview view (%gv-selected-file view)))
                              :id :git-stage-toggle :visible-p nil
                              :hint "Toggle between Staged and Unstaged diff for this file"))
           (stage-bar (ui-toolbar :id :git-stage-bar :raised-p t :gap 4
                        stage-title stage-tog
                        (ui-btn "Open"
                                (lambda ()
                                  (let ((f (%gv-selected-file view)))
                                    (when f
                                      (multiple-value-bind (ok msg)
                                          (open-git-file-in-editor (git-view-repo-root view)
                                                                   (git-file-path f) 1 (%gv-wb-app view))
                                        (%gv-set-status view msg (if ok :ok :err))))))
                                :hint "Open file in Workbench Editor (Enter)")
                        (ui-btn "Inspect"
                                (lambda ()
                                  (inspect-git-object
                                   (or (first (%gv-current-diffs view)) (%gv-selected-object view))
                                   (%gv-wb-app view))))))

           ;; Collapsible Inline Multi-Line Commit Editor
           (commit-amend-btn (ui-btn "Amend"
                                     (lambda ()
                                       (setf (%gv-commit-amend-p view) (not (%gv-commit-amend-p view))
                                             (ui-button-latched-p (%gv-commit-amend-btn view))
                                             (%gv-commit-amend-p view)))
                                     :id :git-commit-amend-btn :hint "Amend HEAD commit"))
           (commit-ed (make-instance 'ed:ui-editor-view
                                     :id :git-commit-editor
                                     :read-only-p nil :min-h 110 :weight 0
                                     :on-save (lambda (buf)
                                                (declare (ignore buf))
                                                (%gv-submit-commit-editor view))))
           (commit-box (ui-col :id :git-commit-box :padding 4 :gap 4 :visible-p nil
                         (ui-toolbar :raised-p t :gap 4
                           (ui-lbl "COMMIT MESSAGE  (Evil · Ctrl+S/:w commit · Esc cancel)"
                                   :font :mono-small :color-role :kw :weight 1)
                           commit-amend-btn
                           (ui-btn "Commit" (lambda () (%gv-submit-commit-editor view))
                                   :id :git-commit-submit-btn :primary t)
                           (ui-btn "Cancel" (lambda () (git-view-close-commit-editor view))
                                   :id :git-commit-cancel-btn))
                         commit-ed))

           ;; Phase 0 0-B Diff Widget
           (diff-w (make-instance 'git-diff-presentation-view
                                  :id :git-diff-widget
                                  :empty-text "Select a file, commit, or stash to inspect its diff."
                                  :on-activate (lambda (dv obj path line)
                                                 (declare (ignore dv obj))
                                                 (multiple-value-bind (ok msg)
                                                     (open-git-file-in-editor (git-view-repo-root view)
                                                                              path line (%gv-wb-app view))
                                                   (%gv-set-status view msg (if ok :ok :err))))
                                  :on-stage (lambda (dv hunk lines file)
                                              (declare (ignore dv file))
                                              (when (typep hunk 'git-hunk)
                                                (%gv-run-mutation view "stage hunk"
                                                                  (lambda () (git-stage-hunk (git-view-repo-root view)
                                                                                             hunk lines)))))
                                  :on-unstage (lambda (dv hunk lines file)
                                                (declare (ignore dv file))
                                                (when (typep hunk 'git-hunk)
                                                  (%gv-run-mutation view "unstage hunk"
                                                                    (lambda () (git-unstage-hunk (git-view-repo-root view)
                                                                                                 hunk lines)))))
                                  :on-discard (lambda (dv hunk lines file)
                                                (declare (ignore dv file))
                                                (when (typep hunk 'git-hunk)
                                                  (%gv-guard-agent-write
                                                   view "discard hunk"
                                                   (lambda ()
                                                     (banner-open (%gv-confirm-banner view)
                                                                  (if lines
                                                                      (format nil "Discard ~D selected diff line~:P? Cannot be undone."
                                                                              (length lines))
                                                                      "Discard entire hunk from working tree? Cannot be undone.")
                                                                  :confirm-label "Discard"
                                                                  :on-confirm (lambda (txt)
                                                                                (declare (ignore txt))
                                                                                (%gv-run-mutation
                                                                                 view "discard hunk"
                                                                                 (lambda ()
                                                                                   (git-discard-hunk
                                                                                    (git-view-repo-root view)
                                                                                    hunk lines)))))))))))

           (right-pane (ui-col :id :git-stage-pane :padding 0 :gap 4 :min-w 340
                         stage-bar commit-box diff-w))

           (main-split (make-instance 'ui-split-pane :id :git-main-split
                                      :orientation :horizontal :ratio 0.34 :preserve-ratio-p t
                                      :weight 1
                                      :children (list left-pane right-pane)))

           ;; Bottom Status Bar
           (st-led (make-instance 'ui-status-led :id :git-status-led :state :ok :shape :circle))
           (st-lbl (ui-lbl "Git Workbench ready." :id :git-status-lbl :font :mono-small :weight 1))
           (st-hint (ui-lbl "1-5:Panels  Space:Stage  c/C:Commit  P/F:Push/Fetch  R:Repo  g:Refresh"
                            :font :mono-small :color-role :muted))
           (status-bar (ui-status-bar :id :git-status-bar :gap 6 st-led st-lbl st-hint)))

      (setf (%gv-repo-btn view) repo-btn
            (%gv-branch-badge view) br-badge
            (%gv-ab-badge view) ab-badge
            (%gv-op-badge view) op-badge
            (%gv-agent-badge view) ag-badge
            (%gv-unlock-btn view) unlock-btn
            (%gv-confirm-banner view) confirm
            (%gv-repo-switcher-box view) repo-box
            (%gv-repo-switcher-tbl view) repo-tbl
            (%gv-auth-strip view) auth-strip
            (%gv-auth-label view) auth-lbl
            (%gv-nav-seg view) nav-seg
            (%gv-nav-deck view) nav-deck
            (%gv-wt-table view) wt-tbl
            (%gv-files-table view) files-tbl
            (%gv-branches-table view) br-tbl
            (%gv-remotes-btn view) rem-btn
            (%gv-log-table view) log-tbl
            (%gv-stashes-table view) st-tbl
            (%gv-mini-wt-label view) mini-wt-lbl
            (%gv-mini-wt-strip view) mini-wt-strip
            (%gv-stage-title view) stage-title
            (%gv-stage-toggle-btn view) stage-tog
            (%gv-commit-box view) commit-box
            (%gv-commit-amend-btn view) commit-amend-btn
            (%gv-commit-editor view) commit-ed
            (slot-value view 'diff-widget) diff-w
            (%gv-status-led view) st-led
            (%gv-status-label view) st-lbl)

      (ui-rebuild-children view
                           (list header-bar confirm repo-box auth-strip main-split status-bar))

      ;; Initial repo discovery & load
      (let ((initial (or repo-path (first (discover-known-repos wb-app nil)))))
        (when initial
          (if auto-refresh-p
              (git-view-set-repo view initial :sync-p sync-p)
              (multiple-value-bind (root) (git-repo-root-for-path initial)
                (when root (setf (slot-value view 'repo-root) root)))))))
    view))

;;; ---------------------------------------------------------------------------
;;; 7. Keyboard Dispatch (LazyGit 1-5, Space, c/C, P/F, b, R, g, Esc)
;;; ---------------------------------------------------------------------------

(defun %gv-handle-key-command (view ks mods)
  "Handle Git Workbench top-level keyboard shortcuts when no text input is active."
  (let* ((root (ui-root-of view))
         (focused (and root (ui-focused-node root)))
         (in-text (or (typep focused 'ui-text-input)
                      (and (git-view-commit-editor-open-p view)
                           (eq focused (%gv-commit-editor view)))))
         (ctrl-p (logbitp 2 mods))
         (alt-p (logbitp 3 mods)))
    (when (or ctrl-p alt-p) (return-from %gv-handle-key-command nil))
    ;; Esc closes commit editor or repo switcher
    (when (= ks #xff1b)
      (cond
        ((git-view-commit-editor-open-p view)
         (git-view-close-commit-editor view)
         (return-from %gv-handle-key-command t))
        ((ui-visible-p (%gv-repo-switcher-box view))
         (setf (ui-visible-p (%gv-repo-switcher-box view)) nil)
         (ui-invalidate view :layout t)
         (return-from %gv-handle-key-command t))))
    (when in-text (return-from %gv-handle-key-command nil))
    ;; When diff widget itself is focused, let diff-specific keys (v, s, u, x, n, p, Tab) pass to it first
    (let ((in-diff (eq focused (git-view-diff-widget view))))
      (cond
        ((<= #x31 ks #x35) ; 1..5 switch navigator panel
         (git-view-select-panel view (nth (- ks #x31) +panel-order+))
         t)
        ((and (not in-diff) (= ks #x20)) ; Space -> stage/unstage file or checkout branch
         (case (git-view-active-panel view)
           (:files (%gv-toggle-stage-selected-file view) t)
           (:branches
            (let ((b (ui-value (%gv-branches-table view))))
              (when b
                (%gv-run-mutation view "checkout"
                                  (lambda () (git-checkout-branch (git-view-repo-root view)
                                                                  (git-branch-name b))))
                t)))
           (otherwise nil)))
        ((= ks #x63) ; c -> fast 1-line quick commit bar
         (%gv-open-quick-commit view) t)
        ((= ks #x43) ; C -> full inline Evil commit editor
         (git-view-open-commit-editor view) t)
        ((= ks #x50) ; P -> Push
         (%gv-run-mutation view "push" (lambda () (git-push (git-view-repo-root view)))) t)
        ((= ks #x46) ; F -> Fetch
         (%gv-run-mutation view "fetch" (lambda () (git-fetch (git-view-repo-root view)))) t)
        ((and (not in-diff) (= ks #x67)) ; g -> refresh
         (git-view-refresh view) t)
        ((= ks #x52) ; R -> repo switcher
         (%gv-toggle-repo-switcher view) t)
        ((and (not in-diff) (= ks #x62)) ; b -> new branch
         (%gv-prompt-new-branch view) t)
        ((and (not in-diff) (= ks #x61) (eq (git-view-active-panel view) :files)) ; a -> stage all
         (%gv-run-mutation view "stage all" (lambda () (git-stage-all (git-view-repo-root view)))) t)
        ((and (not in-diff) (= ks #x78) (eq (git-view-active-panel view) :files)) ; x -> discard file
         (%gv-discard-selected-file view) t)
        ((and (not in-diff) (= ks #x6c)) ; l -> focus diff stage
         (when root (ui-focus root (git-view-diff-widget view))) t)
        ((and in-diff (= ks #x68)) ; h -> return focus from diff stage to navigator
         (when root (ui-focus root view)) t)
        (t nil)))))

(defmethod ui-handle-key ((view ui-git-workbench) kc ks mods state)
  (declare (ignore kc))
  (if (and (= state 1) (%gv-handle-key-command view ks mods))
      t
      (call-next-method)))
