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

(defvar *git-table-key-nav-p* nil
  "Bound to T while keyboard navigation moves selection in repo switcher / browser tables.")

(defclass git-switcher-table (git-presentation-table)
  ()
  (:documentation "Repo switcher table that distinguishes mouse click / Enter activation from keyboard selection movement."))

(defmethod ui-handle-key :around ((tbl git-switcher-table) kc ks mods state)
  (let ((*git-table-key-nav-p* t))
    (call-next-method)))

(defclass git-browse-table (ui-table)
  ((on-parent :initarg :on-parent :initform nil :accessor %browse-table-on-parent))
  (:documentation "Directory browser table supporting arrow/j/k selection, Enter/click descend, and Backspace parent navigation."))

(defmethod ui-handle-key :around ((tbl git-browse-table) kc ks mods state)
  (when (and (= state 1) (= ks #xff08) (zerop (logand mods #x4c))
             (%browse-table-on-parent tbl))
    (funcall (%browse-table-on-parent tbl))
    (return-from ui-handle-key t))
  (let ((*git-table-key-nav-p* t))
    (call-next-method)))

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

(defparameter +git-empty-state-message+
  "No Git repository selected. Press R or click REPO to open or browse a repo."
  "Status and empty-view prompt shown when no Git repository is active.")

(defun %parent-dir-string (dir)
  (let* ((norm (%normalize-dir-string dir))
         (slash (and norm (position #\/ norm :from-end t))))
    (cond
      ((or (null norm) (string= norm "/")) "/")
      ((or (null slash) (zerop slash)) "/")
      (t (subseq norm 0 slash)))))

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
   (pinned-p :initarg :pinned-p :initform nil :accessor git-view-pinned-p
             :documentation "True when the user explicitly pinned a repository; NIL auto-follows active context.")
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
   (file-overlaps :initform (make-hash-table :test #'equal) :accessor %gv-file-overlaps)
   (undo-stack :initform nil :accessor git-view-undo-stack
               :documentation "Per-view ledger of (PRE-HEAD-SHA BRANCH LABEL) tuples for Reflog Undo (z).")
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
   ;; Inline commit / reword editor state
   (commit-editor-open-p :initform nil :reader git-view-commit-editor-open-p
                         :documentation "True when the inline multi-line Evil commit editor pane is open.")
   (commit-amend-p :initform nil :accessor %gv-commit-amend-p)
   (reword-sha :initform nil :accessor %gv-reword-sha)
   ;; Inline folder browser state
   (browse-dir :initform nil :accessor %gv-browse-dir)
   ;; Widget references
   (repo-btn :accessor %gv-repo-btn)
   (pin-btn :accessor %gv-pin-btn)
   (branch-badge :accessor %gv-branch-badge)
   (ab-badge :accessor %gv-ab-badge)
   (op-badge :accessor %gv-op-badge)
   (agent-badge :accessor %gv-agent-badge)
   (unlock-btn :accessor %gv-unlock-btn)
   (confirm-banner :accessor %gv-confirm-banner)
   (repo-switcher-box :accessor %gv-repo-switcher-box)
   (repo-switcher-tbl :accessor %gv-repo-switcher-tbl)
   (switcher-unpin-btn :accessor %gv-switcher-unpin-btn)
   (repo-path-input :accessor %gv-repo-path-input)
   (repo-feedback-lbl :accessor %gv-repo-feedback-lbl)
   (browse-toggle-btn :accessor %gv-browse-toggle-btn)
   (browse-box :accessor %gv-browse-box)
   (browse-path-lbl :accessor %gv-browse-path-lbl)
   (browse-select-btn :accessor %gv-browse-select-btn)
   (browse-tbl :accessor %gv-browse-tbl)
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
   (sbs-btn :accessor %gv-sbs-btn)
   (overlap-btn :accessor %gv-overlap-btn)
   (conflict-bar :accessor %gv-conflict-bar)
   (commit-box :accessor %gv-commit-box)
   (commit-amend-btn :accessor %gv-commit-amend-btn)
   (commit-editor :accessor %gv-commit-editor)
   (diff-widget :reader git-view-diff-widget
                :documentation "Embedded UI-DIFF-VIEW widget displaying the active unified or side-by-side diff.")
   (transient-bar :reader git-view-transient-bar
                  :documentation "Embedded Magit-style UI-TRANSIENT-BAR docked above the status strip.")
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

(defun %gv-update-pin-chrome (view)
  (let ((pinned (not (null (git-view-pinned-p view)))))
    (setf (ui-label-text (%gv-pin-btn view)) (if pinned "PINNED" "AUTO")
          (ui-button-latched-p (%gv-pin-btn view)) pinned
          (ui-visible-p (%gv-switcher-unpin-btn view)) pinned)
    (ui-invalidate (%gv-pin-btn view))
    (ui-invalidate (%gv-switcher-unpin-btn view))))

(defun %gv-apply-empty-state (view)
  "Render a clear empty state in VIEW when no Git repository is active."
  (setf (ui-label-text (%gv-repo-btn view)) "REPO: (none)"
        (ui-badge-caption (%gv-branch-badge view)) "-"
        (ui-badge-caption (%gv-ab-badge view)) "0/0"
        (ui-visible-p (%gv-op-badge view)) nil
        (ui-visible-p (%gv-agent-badge view)) nil
        (ui-visible-p (%gv-unlock-btn view)) nil
        (ui-label-text (%gv-stage-title view)) "No Git Repository"
        (ui-visible-p (%gv-stage-toggle-btn view)) nil
        (ui-visible-p (%gv-conflict-bar view)) nil
        (ui-visible-p (%gv-overlap-btn view)) nil
        (diff-view-empty-text (git-view-diff-widget view)) +git-empty-state-message+
        (diff-view-files (git-view-diff-widget view)) nil
        (slot-value view 'rail-badge) nil)
  (%gv-update-pin-chrome view)
  (%gv-set-status view +git-empty-state-message+ :warn)
  (ui-invalidate view :layout t)
  view)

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
                ;; Attach passive train status map & file overlap radar
                (let ((train-map (make-hash-table :test #'equal))
                      (overlaps (worktree-file-overlaps root (git-repo-branch repo))))
                  (dolist (wt wts)
                    (multiple-value-bind (tst) (worktree-train-status root (git-wt-path wt))
                      (when tst (setf (gethash (git-wt-path wt) train-map) tst))))
                  (list :ok repo files wts brs cms sts ag-name ag-harness train-map overlaps))))))))))

(defun %gv-apply-snapshot (view payload)
  (if (eq (first payload) :error)
      (progn
        (%gv-set-status view (second payload) :err)
        (setf (slot-value view 'rail-badge) nil))
      (destructuring-bind (_ok repo files wts brs cms sts ag-name ag-harness train-map overlaps) payload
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
                (%gv-file-overlaps view) overlaps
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

          ;; Populate Files table (with passive overlap badges when another worktree touches the same path)
          (setf (ui-rows (%gv-files-table view))
                (loop for f in sorted-files
                      for ov = (gethash (git-file-path f) overlaps)
                      for tag = (if ov
                                    (format nil "~A !~A" (%file-section-tag f) (first ov))
                                    (%file-section-tag f))
                      collect (list f
                                    (%file-xy-str f)
                                    tag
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
        (setf (ui-visible-p (%gv-stage-toggle-btn view)) nil))
    ;; Conflict resolution bar when viewing a conflicted file
    (setf (ui-visible-p (%gv-conflict-bar view))
          (and (eq (git-view-active-panel view) :files) f (git-file-conflicted-p f) t))
    ;; Cross-worktree overlap diff button when another worktree touches this file
    (let ((ov (and (eq (git-view-active-panel view) :files) f
                   (gethash (git-file-path f) (%gv-file-overlaps view)))))
      (if ov
          (setf (ui-label-text (%gv-overlap-btn view))
                (format nil "Diff vs ~A" (first ov))
                (ui-visible-p (%gv-overlap-btn view)) t)
          (setf (ui-visible-p (%gv-overlap-btn view)) nil))))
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
      (%gv-apply-empty-state view)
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

(defun git-view-set-repo (view repo-path &key sync-p (pin-p nil pin-supplied-p))
  "Switch VIEW to REPO-PATH (resolving its Git root), clear read-only override,
record it in the persisted MRU list, and refresh. When PIN-P is supplied, updates
VIEW's pinned auto-follow state accordingly."
  (multiple-value-bind (root) (git-repo-root-for-path (or (expand-user-path repo-path) repo-path))
    (unless root
      (%gv-set-status view (format nil "Not a Git repository: ~A" repo-path) :err)
      (return-from git-view-set-repo nil))
    (setf (slot-value view 'repo-root) root
          (%gv-ro-override-p view) nil
          (%gv-selected-file view) nil
          (%gv-selected-commit view) nil
          (%gv-selected-stash view) nil
          (ui-visible-p (%gv-repo-switcher-box view)) nil
          (ui-visible-p (%gv-browse-box view)) nil
          (ui-button-latched-p (%gv-browse-toggle-btn view)) nil
          (ui-visible-p (%gv-repo-feedback-lbl view)) nil
          (ui-visible-p (%gv-auth-strip view)) nil)
    (when pin-supplied-p
      (setf (git-view-pinned-p view) (not (null pin-p))))
    (%gv-update-pin-chrome view)
    (record-recent-repo root)
    (git-view-refresh view :sync-p sync-p)
    root))

(defun git-view-unpin (view &key sync-p)
  "Unpin VIEW back to auto-follow mode and immediately resolve the active context's Git repo."
  (setf (git-view-pinned-p view) nil)
  (%gv-update-pin-chrome view)
  (when (git-view-repo-switcher-open-p view)
    (git-view-close-repo-switcher view))
  (multiple-value-bind (active src) (resolve-active-context-repo (%gv-wb-app view))
    (declare (ignore src))
    (let ((cur (git-view-repo-root view)))
      (cond
        ((and active (not (and cur (string= cur active))))
         (git-view-set-repo view active :pin-p nil :sync-p sync-p))
        (active
         (%gv-set-status view (format nil "Auto-follow enabled (~A)." (%basename active)) :ok)
         active)
        ((null cur)
         (%gv-apply-empty-state view)
         nil)
        (t
         (%gv-set-status view "Auto-follow enabled." :ok)
         cur)))))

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

(defun %gv-record-undo (view action-name)
  "Snapshot current HEAD SHA onto VIEW's reflog undo stack before a HEAD-mutating action."
  (let* ((repo (%gv-repo-info view))
         (sha (and repo (git-repo-head-sha repo)))
         (br (and repo (git-repo-branch repo))))
    (when (and sha (plusp (length sha)))
      (push (list sha br action-name) (git-view-undo-stack view))
      (let ((tail (nthcdr 31 (git-view-undo-stack view))))
        (when tail (setf (cdr tail) nil))))))

(defun %gv-run-mutation (view action-name op-thunk &key (refresh-p t) sync-p record-undo-p)
  (%gv-guard-agent-write
   view action-name
   (lambda ()
     (when record-undo-p (%gv-record-undo view action-name))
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

(defun %gv-trigger-undo (view)
  "Preview the previous HEAD from VIEW's undo stack (or Git reflog) and confirm reset --mixed."
  (let ((root (git-view-repo-root view)))
    (when root
      (%gv-guard-agent-write
       view "undo"
       (lambda ()
         (let* ((top (first (git-view-undo-stack view)))
                (target-sha (first top))
                (label (third top)))
           (unless target-sha
             (multiple-value-bind (entries) (git-list-reflog root :limit 4)
               (let ((prev (second entries)))
                 (when prev
                   (setf target-sha (git-reflog-sha prev)
                         label (format nil "~A ~A" (git-reflog-selector prev) (git-reflog-subject prev)))))))
           (if (null target-sha)
               (%gv-set-status view "Nothing to undo in reflog." :warn)
               (banner-open (%gv-confirm-banner view)
                            (format nil "Undo ~A -> reset HEAD (--mixed) to ~A?"
                                    (or label "last change") (%short-sha-str target-sha))
                            :confirm-label "Undo"
                            :on-confirm (lambda (txt)
                                          (declare (ignore txt))
                                          (when top (pop (git-view-undo-stack view)))
                                          (%gv-run-mutation view "reflog undo"
                                                            (lambda () (git-reset-to root target-sha :mode :mixed))))))))))))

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

(defun git-view-open-commit-editor (view &key amend-p reword-sha)
  "Open the inline multi-line Evil commit editor pane above the live diff.
When REWORD-SHA is provided, submitting rewords that commit via interactive rebase."
  (let ((root (git-view-repo-root view)))
    (unless root (return-from git-view-open-commit-editor nil))
    (%gv-guard-agent-write
     view (cond (reword-sha "reword commit") (amend-p "amend commit") (t "commit"))
     (lambda ()
       (let* ((seed (cond
                      (reword-sha (or (git-run root (list "log" "-1" "--pretty=%B" reword-sha)) ""))
                      (amend-p (or (git-run root '("log" "-1" "--pretty=%B")) ""))
                      (t "")))
              (buf (ed:make-editor-buffer :name "*COMMIT_EDITMSG*" :text seed :syntax :plain)))
         (setf (slot-value view 'commit-editor-open-p) t
               (%gv-commit-amend-p view) (and (not reword-sha) (not (null amend-p)))
               (%gv-reword-sha view) reword-sha
               (ed:editor-view-buffer (%gv-commit-editor view)) buf
               (ui-button-latched-p (%gv-commit-amend-btn view)) (and (not reword-sha) (not (null amend-p)))
               (ui-visible-p (%gv-commit-amend-btn view)) (null reword-sha)
               (ui-visible-p (%gv-commit-box view)) t)
         ;; Preview target commit diff or staged diff below the commit editor
         (if reword-sha
             (multiple-value-bind (cdiffs err) (git-diff-commit root reword-sha)
               (%gv-apply-diff-result view (format nil "Reword ~A" (%short-sha-str reword-sha)) nil cdiffs err))
             (multiple-value-bind (sdiffs err) (git-diff-worktree root :staged-p t)
               (%gv-apply-diff-result view "Staged Changes to Commit" t sdiffs err)))
         (let ((r (ui-root-of view)))
           (when r (ui-focus r (%gv-commit-editor view))))
         (ui-invalidate view :layout t)
         t)))))

(defun git-view-close-commit-editor (view)
  "Close the inline multi-line commit editor pane in VIEW."
  (when (git-view-commit-editor-open-p view)
    (setf (slot-value view 'commit-editor-open-p) nil
          (%gv-commit-amend-p view) nil
          (%gv-reword-sha view) nil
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
         (amend (%gv-commit-amend-p view))
         (reword (%gv-reword-sha view)))
    (when root
      (git-view-close-commit-editor view)
      (if reword
          (%gv-run-mutation view "reword commit"
                            (lambda () (git-rebase-todo-op root reword :reword :new-message msg))
                            :record-undo-p t)
          (%gv-run-mutation view (if amend "amend" "commit")
                            (lambda () (git-commit-changes root msg :amend-p amend))
                            :record-undo-p t)))))

;;; ---------------------------------------------------------------------------
;;; 5b. Phase 2: Commit Surgery & Magit Transient Menus
;;; ---------------------------------------------------------------------------

(defun %gv-log-surgery (view op)
  (let ((c (or (ui-value (%gv-log-table view)) (%gv-selected-commit view)))
        (root (git-view-repo-root view)))
    (when (and c root)
      (let ((sha (git-commit-sha c))
            (short (git-commit-short-sha c))
            (subj (git-commit-subject c)))
        (ecase op
          (:reword
           (git-view-open-commit-editor view :reword-sha sha))
          (:drop
           (%gv-guard-agent-write
            view "drop commit"
            (lambda ()
              (banner-open (%gv-confirm-banner view)
                           (format nil "Drop commit ~A (~A)?" short subj)
                           :confirm-label "Drop"
                           :on-confirm (lambda (txt)
                                         (declare (ignore txt))
                                         (%gv-run-mutation view "drop commit"
                                                           (lambda () (git-rebase-todo-op root sha :drop))
                                                           :record-undo-p t))))))
          ((:squash :fixup :move-up :move-down)
           (%gv-run-mutation view (format nil "~(~A~) commit" op)
                             (lambda () (git-rebase-todo-op root sha op))
                             :record-undo-p t))
          (:cherry-pick
           (%gv-run-mutation view "cherry-pick"
                             (lambda () (git-cherry-pick root sha))
                             :record-undo-p t))
          (:revert
           (%gv-run-mutation view "revert commit"
                             (lambda () (git-revert-commit root sha))
                             :record-undo-p t)))))))

(defun %gv-diff-selected-overlap (view)
  (let* ((f (%gv-selected-file view))
         (root (git-view-repo-root view))
         (ov (and f (gethash (git-file-path f) (%gv-file-overlaps view))))
         (other (first ov)))
    (when (and f root other)
      (multiple-value-bind (diffs err)
          (git-diff-refs root "HEAD" other :path (git-file-path f))
        (%gv-apply-diff-result view
                               (format nil "~A  [HEAD vs ~A]" (git-file-path f) other)
                               nil diffs err)))))

(defun %gv-sync-sbs-button (view)
  (let ((sbs-p (eq :side-by-side (diff-view-mode (git-view-diff-widget view)))))
    (setf (ui-label-text (%gv-sbs-btn view)) (if sbs-p "Split" "Unified")
          (ui-button-latched-p (%gv-sbs-btn view)) sbs-p)
    (ui-invalidate (%gv-sbs-btn view))))

(defun git-view-open-transient (view kind)
  "Open VIEW's docked Magit-style UI-TRANSIENT-BAR for verb KIND
(:REBASE, :PUSH, :FETCH, :BRANCH, :RESET, :STASH, or :WORKTREE)."
  (let ((bar (git-view-transient-bar view))
        (root (git-view-repo-root view))
        (focus-back (lambda ()
                      (let ((r (ui-root-of view)))
                        (when r (ui-focus r view))))))
    (unless root (return-from git-view-open-transient nil))
    (ecase kind
      (:rebase
       (transient-open
        bar "Rebase"
        (list (list :key "-a" :flag "--autostash" :label "Autostash" :value t))
        (list (list :key "u" :label "Onto main"
                    :fn (lambda (fl)
                          (%gv-run-mutation view "rebase main"
                                            (lambda () (git-rebase-onto root "main"
                                                                        :autostash-p (member "--autostash" fl :test #'string=)))
                                            :record-undo-p t)))
              (list :key "c" :label "Continue"
                    :fn (lambda (fl) (declare (ignore fl))
                          (%gv-run-mutation view "rebase continue" (lambda () (git-rebase-control root :continue)))))
              (list :key "s" :label "Skip"
                    :fn (lambda (fl) (declare (ignore fl))
                          (%gv-run-mutation view "rebase skip" (lambda () (git-rebase-control root :skip)))))
              (list :key "a" :label "Abort" :danger-p t
                    :fn (lambda (fl) (declare (ignore fl))
                          (%gv-run-mutation view "rebase abort" (lambda () (git-rebase-control root :abort))))))
        :on-close focus-back))
      (:push
       (transient-open
        bar "Push"
        (list (list :key "-u" :flag "--set-upstream" :label "Set upstream")
              (list :key "-t" :flag "--tags" :label "Tags")
              (list :key "-f" :flag "--force-with-lease" :label "Force-with-lease" :danger-p t))
        (list (list :key "p" :label "Push"
                    :fn (lambda (fl)
                          (if (member "--force-with-lease" fl :test #'string=)
                              (%gv-guard-agent-write
                               view "force push"
                               (lambda ()
                                 (let ((br (if (%gv-repo-info view) (git-repo-branch (%gv-repo-info view)) "HEAD")))
                                   (banner-open (%gv-confirm-banner view)
                                                (format nil "Force push (--force-with-lease) ~A? Type ~A to confirm:" br br)
                                                :input-p t :initial-text "" :confirm-label "Force Push"
                                                :on-confirm (lambda (txt)
                                                              (if (string= (string-trim '(#\Space #\Tab) txt) br)
                                                                  (%gv-run-mutation view "force push"
                                                                                    (lambda () (git-push root :flags fl)))
                                                                  (%gv-set-status view "Force push cancelled." :warn)))))))
                              (%gv-run-mutation view "push" (lambda () (git-push root :flags fl)))))))
        :on-close focus-back))
      (:fetch
       (transient-open
        bar "Fetch & Pull"
        (list (list :key "-p" :flag "--prune" :label "Prune" :value t)
              (list :key "-r" :flag "--rebase" :label "Pull --rebase")
              (list :key "-a" :flag "--autostash" :label "Autostash"))
        (list (list :key "f" :label "Fetch all"
                    :fn (lambda (fl)
                          (%gv-run-mutation view "fetch"
                                            (lambda () (git-fetch root :prune-p (member "--prune" fl :test #'string=) :flags fl)))))
              (list :key "p" :label "Pull"
                    :fn (lambda (fl)
                          (%gv-run-mutation view "pull" (lambda () (git-pull root :flags fl)) :record-undo-p t))))
        :on-close focus-back))
      (:branch
       (transient-open
        bar "Branch"
        (list (list :key "-f" :flag "-D" :label "Force delete (-D)" :danger-p t))
        (list (list :key "c" :label "Create & checkout"
                    :fn (lambda (fl) (declare (ignore fl)) (%gv-prompt-new-branch view)))
              (list :key "b" :label "Checkout selected"
                    :fn (lambda (fl) (declare (ignore fl))
                          (let ((b (ui-value (%gv-branches-table view))))
                            (when b
                              (%gv-run-mutation view "checkout"
                                                (lambda () (git-checkout-branch root (git-branch-name b)))
                                                :record-undo-p t)))))
              (list :key "d" :label "Delete selected" :danger-p t
                    :fn (lambda (fl)
                          (let ((b (ui-value (%gv-branches-table view)))
                                (force-p (not (null (member "-D" fl :test #'string=)))))
                            (when (and b (not (git-branch-current-p b)) (not (git-branch-remote-p b)))
                              (%gv-guard-agent-write
                               view "delete branch"
                               (lambda ()
                                 (let ((bn (git-branch-name b)))
                                   (banner-open (%gv-confirm-banner view)
                                                (if force-p
                                                    (format nil "FORCE delete unmerged branch ~A (-D)? Type ~A to confirm:" bn bn)
                                                    (format nil "Delete local branch ~A (-d)?" bn))
                                                :input-p force-p :initial-text "" :confirm-label "Delete"
                                                :on-confirm (lambda (txt)
                                                              (if (or (not force-p)
                                                                      (string= (string-trim '(#\Space #\Tab) txt) bn))
                                                                  (%gv-run-mutation view "delete branch"
                                                                                    (lambda () (git-delete-branch root bn :force-p force-p)))
                                                                  (%gv-set-status view "Branch delete cancelled." :warn))))))))))))
        :on-close focus-back))
      (:reset
       (let* ((c (or (ui-value (%gv-log-table view)) (%gv-selected-commit view) (first (%gv-commits view))))
              (target (if c (git-commit-sha c) "HEAD"))
              (short (%short-sha-str target)))
         (transient-open
          bar (format nil "Reset -> ~A" short)
          nil
          (list (list :key "s" :label "Soft (keep staged)"
                      :fn (lambda (fl) (declare (ignore fl))
                            (%gv-run-mutation view "reset --soft"
                                              (lambda () (git-reset-to root target :mode :soft))
                                              :record-undo-p t)))
                (list :key "m" :label "Mixed (keep worktree)"
                      :fn (lambda (fl) (declare (ignore fl))
                            (%gv-run-mutation view "reset --mixed"
                                              (lambda () (git-reset-to root target :mode :mixed))
                                              :record-undo-p t)))
                (list :key "h" :label "Hard (DISCARD ALL)" :danger-p t
                      :fn (lambda (fl) (declare (ignore fl))
                            (%gv-guard-agent-write
                             view "reset --hard"
                             (lambda ()
                               (banner-open (%gv-confirm-banner view)
                                            (format nil "HARD reset to ~A (~D dirty file~:P will be LOST). Type RESET to confirm:"
                                                    short (length (%gv-files view)))
                                            :input-p t :initial-text "" :confirm-label "Hard Reset"
                                            :on-confirm (lambda (txt)
                                                          (if (string-equal (string-trim '(#\Space #\Tab) txt) "RESET")
                                                              (%gv-run-mutation view "reset --hard"
                                                                                (lambda () (git-reset-to root target :mode :hard))
                                                                                :record-undo-p t)
                                                              (%gv-set-status view "Hard reset cancelled." :warn)))))))))
          :on-close focus-back)))
      (:stash
       (transient-open
        bar "Stash"
        (list (list :key "-u" :flag "--include-untracked" :label "Include untracked"))
        (list (list :key "z" :label "Push stash"
                    :fn (lambda (fl)
                          (let ((untr (not (null (member "--include-untracked" fl :test #'string=)))))
                            (%gv-guard-agent-write
                             view "stash push"
                             (lambda ()
                               (banner-open (%gv-confirm-banner view)
                                            "Stash message (optional):"
                                            :input-p t :initial-text "" :confirm-label "Stash"
                                            :on-confirm (lambda (msg)
                                                          (%gv-run-mutation view "stash push"
                                                                            (lambda () (git-stash-push root msg :include-untracked-p untr))))))))))
              (list :key "a" :label "Apply"
                    :fn (lambda (fl) (declare (ignore fl))
                          (let ((s (or (ui-value (%gv-stashes-table view)) (first (%gv-stashes view)))))
                            (when s (%gv-run-mutation view "apply stash" (lambda () (git-stash-apply root (git-stash-ref s))))))))
              (list :key "p" :label "Pop"
                    :fn (lambda (fl) (declare (ignore fl))
                          (let ((s (or (ui-value (%gv-stashes-table view)) (first (%gv-stashes view)))))
                            (when s (%gv-run-mutation view "pop stash" (lambda () (git-stash-apply root (git-stash-ref s) :pop-p t)))))))
              (list :key "d" :label "Drop" :danger-p t
                    :fn (lambda (fl) (declare (ignore fl)) (%gv-prompt-stash-drop view))))
        :on-close focus-back))
      (:worktree
       (transient-open
        bar "Worktree"
        nil
        (list (list :key "a" :label "Add worktree"
                    :fn (lambda (fl) (declare (ignore fl)) (%gv-prompt-new-worktree view)))
              (list :key "s" :label "Switch selected"
                    :fn (lambda (fl) (declare (ignore fl))
                          (let ((wt (ui-value (%gv-wt-table view))))
                            (when wt (git-view-set-repo view (git-wt-path wt) :pin-p t)))))
              (list :key "o" :label "Diff overlapping file"
                    :fn (lambda (fl) (declare (ignore fl)) (%gv-diff-selected-overlap view))))
        :on-close focus-back)))))

(defun %gv-set-switcher-feedback (view text &optional (role :err))
  (let ((lbl (%gv-repo-feedback-lbl view)))
    (setf (ui-label-text lbl) (or text "")
          (label-color-role lbl) role
          (ui-visible-p lbl) (and (stringp text) (plusp (length text))))
    (%gv-set-status view (or text "") (if (eq role :err) :err :warn))
    (ui-invalidate view :layout t)))

(defun %gv-clear-switcher-feedback (view)
  (let ((lbl (%gv-repo-feedback-lbl view)))
    (setf (ui-label-text lbl) ""
          (ui-visible-p lbl) nil)))

(defun git-view-repo-switcher-open-p (view)
  "Return T when VIEW's inline Repo Switcher panel is currently visible."
  (not (null (ui-visible-p (%gv-repo-switcher-box view)))))

(defun git-view-open-repo-switcher (view)
  "Open VIEW's inline Repo Switcher panel, rescan known repositories, and focus the path input."
  (invalidate-repos-scan-cache)
  (let* ((cur (git-view-repo-root view))
         (entries (discover-known-repo-entries (%gv-wb-app view) cur))
         (inp (%gv-repo-path-input view))
         (seed (or cur "")))
    (setf (ui-rows (%gv-repo-switcher-tbl view))
          (loop for (r . tag) in entries
                for label = (if (and cur (string= r cur))
                                (format nil "* ~A" (%basename r))
                                (%basename r))
                collect (list r tag label r)))
    (%gv-clear-switcher-feedback view)
    (%gv-update-pin-chrome view)
    (setf (ui-value inp) seed
          (ui-visible-p (%gv-repo-switcher-box view)) t)
    (let ((r (ui-root-of view)))
      (when r
        (ui-text-set-caret inp 0 nil)
        (ui-text-set-caret inp (length seed) t)
        (ui-focus r inp)))
    (ui-invalidate view :layout t)
    t))

(defun git-view-close-repo-switcher (view)
  "Close VIEW's inline Repo Switcher (and folder browser) and return focus to VIEW."
  (setf (ui-visible-p (%gv-repo-switcher-box view)) nil
        (ui-visible-p (%gv-browse-box view)) nil
        (ui-button-latched-p (%gv-browse-toggle-btn view)) nil)
  (%gv-clear-switcher-feedback view)
  (let ((r (ui-root-of view)))
    (when r (ui-focus r view)))
  (ui-invalidate view :layout t)
  view)

(defun %gv-toggle-repo-switcher (view)
  (if (git-view-repo-switcher-open-p view)
      (git-view-close-repo-switcher view)
      (git-view-open-repo-switcher view)))

(defun git-view-open-path (view raw-path &key sync-p)
  "Expand RAW-PATH (supporting leading ~/), validate it exists and lies inside a Git
repository, and pin/switch VIEW to it. On failure, displays clear inline feedback
inside the Repo Switcher and returns NIL."
  (let ((expanded (expand-user-path raw-path)))
    (unless expanded
      (%gv-set-switcher-feedback view "Enter a directory path (e.g. ~/Repos/my-repo) or use BROWSE." :warn)
      (return-from git-view-open-path nil))
    (unless (%existing-path-p expanded)
      (%gv-set-switcher-feedback view (format nil "Path does not exist: ~A" expanded) :err)
      (return-from git-view-open-path nil))
    (multiple-value-bind (root) (git-repo-root-for-path expanded)
      (unless root
        (%gv-set-switcher-feedback view (format nil "Not inside a Git repository: ~A" expanded) :err)
        (return-from git-view-open-path nil))
      (let ((switched (git-view-set-repo view root :pin-p t :sync-p sync-p)))
        (when switched
          (let ((r (ui-root-of view)))
            (when r (ui-focus r view))))
        switched))))

(defun %gv-default-browse-dir (view)
  (let ((typed (expand-user-path (ui-value (%gv-repo-path-input view)))))
    (or (and typed (%existing-dir-p typed) typed)
        (and (%gv-browse-dir view) (%existing-dir-p (%gv-browse-dir view)) (%gv-browse-dir view))
        (and (git-view-repo-root view) (%existing-dir-p (git-view-repo-root view)) (git-view-repo-root view))
        (find-if #'%existing-dir-p (%effective-scan-roots))
        (%normalize-dir-string (user-homedir-pathname))
        "/")))

(defun git-view-browse-dir (view &optional dir-path)
  "Open or navigate VIEW's inline BROWSE folder navigator to DIR-PATH.
Lists immediate non-hidden subdirectories with a [git] badge on folders containing .git.
Returns (VALUES NORMALIZED-DIR ROWS) or NIL if DIR-PATH is not an existing directory."
  (let ((target (if dir-path (expand-user-path dir-path) (%gv-default-browse-dir view))))
    (unless (and target (%existing-dir-p target))
      (%gv-set-switcher-feedback view (format nil "Directory does not exist: ~A" (or dir-path "")) :err)
      (return-from git-view-browse-dir nil))
    (let* ((children (%list-child-dirs target :follow-symlinks-p t))
           (rows (append (unless (string= target "/")
                           (list (list (list :parent (%parent-dir-string target)) "UP" "..")))
                         (loop for (name full git-p) in children
                               collect (list (list :dir full git-p)
                                             (if git-p "[git]" "dir")
                                             (format nil "~A/" name)))))
           (here-git-p (or (%dir-has-git-p target)
                           (not (null (git-repo-root-for-path target))))))
      (%gv-clear-switcher-feedback view)
      (setf (%gv-browse-dir view) target
            (ui-label-text (%gv-browse-path-lbl view)) (if here-git-p
                                                           (format nil "~A  [git]" target)
                                                           target)
            (ui-rows (%gv-browse-tbl view)) rows
            (ui-value (%gv-repo-path-input view)) target
            (ui-visible-p (%gv-browse-box view)) t
            (ui-button-latched-p (%gv-browse-toggle-btn view)) t)
      (ui-invalidate view :layout t)
      (values target rows))))

(defun %gv-browse-parent (view)
  (let ((cur (or (%gv-browse-dir view) (%gv-default-browse-dir view))))
    (git-view-browse-dir view (%parent-dir-string cur))))

(defun %gv-browse-select-here (view &key sync-p)
  (let ((cur (or (%gv-browse-dir view) (%gv-default-browse-dir view))))
    (git-view-open-path view cur :sync-p sync-p)))

(defun %gv-browse-activate-entry (view entry)
  (when (and (consp entry) (second entry))
    (case (first entry)
      (:parent (git-view-browse-dir view (second entry)))
      (:dir (git-view-browse-dir view (second entry))))))

(defun %gv-toggle-browse (view)
  (let ((show (not (ui-visible-p (%gv-browse-box view)))))
    (if show
        (git-view-browse-dir view nil)
        (progn
          (setf (ui-visible-p (%gv-browse-box view)) nil
                (ui-button-latched-p (%gv-browse-toggle-btn view)) nil)
          (ui-invalidate view :layout t)))))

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
           (repo-btn (ui-btn "REPO: (none)" (lambda () (%gv-toggle-repo-switcher view))
                             :id :git-repo-btn :hint "Switch or browse Git repository (R)"))
           (pin-btn (ui-btn "AUTO"
                            (lambda ()
                              (if (git-view-pinned-p view)
                                  (git-view-unpin view)
                                  (if (git-view-repo-root view)
                                      (progn
                                        (setf (git-view-pinned-p view) t)
                                        (%gv-update-pin-chrome view)
                                        (%gv-set-status view
                                                        (format nil "Pinned to ~A." (%basename (git-view-repo-root view)))
                                                        :ok))
                                      (git-view-open-repo-switcher view))))
                            :id :git-pin-btn
                            :hint "AUTO follows active Side2/glish/Editor repo; click to pin or unpin"))
           (br-badge (make-instance 'ui-badge :id :git-branch-badge :caption "-"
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
               repo-btn pin-btn br-badge ab-badge op-badge ag-badge unlock-btn
               (ui-lbl "" :weight 1)
               (ui-btn "Fetch" (lambda () (git-view-open-transient view :fetch))
                       :id :git-btn-fetch :hint "Open Fetch & Pull transient (F)")
               (ui-btn "Push" (lambda () (git-view-open-transient view :push))
                       :id :git-btn-push :hint "Open Push transient (P)")
               (ui-btn "Rebase" (lambda () (git-view-open-transient view :rebase))
                       :id :git-btn-rebase :hint "Open Rebase transient (r)")
               (ui-btn "Undo" (lambda () (%gv-trigger-undo view))
                       :id :git-btn-undo :hint "Undo last HEAD change via reflog (z)")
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

           ;; Collapsible Inline Repo Switcher + Direct Path Input + Inline Folder Browser
           (switcher-unpin-btn (ui-btn "AUTO / UNPIN"
                                       (lambda () (git-view-unpin view))
                                       :id :git-switcher-unpin-btn :visible-p nil
                                       :hint "Unpin and auto-follow the active context repository"))
           (browse-toggle-btn (ui-btn "BROWSE"
                                      (lambda () (%gv-toggle-browse view))
                                      :id :git-switcher-browse-btn
                                      :hint "Browse directories to locate a Git repository"))
           (repo-path-input (make-instance 'ui-text-input :id :git-repo-path-input :weight 1
                                           :action (lambda (n)
                                                     (git-view-open-path view (ui-value n)))))
           (repo-feedback-lbl (ui-lbl "" :id :git-repo-feedback-lbl :font :mono-small
                                      :color-role :err :visible-p nil))
           (repo-tbl (make-instance 'git-switcher-table :id :git-repo-switcher-tbl
                                    :headers '("Source" "Repo" "Path")
                                    :column-weights '(2 3 6) :fit-viewport-p t
                                    :action (lambda (n)
                                              (let ((p (ui-value n)))
                                                (when (stringp p)
                                                  (if *git-table-key-nav-p*
                                                      (setf (ui-value (%gv-repo-path-input view)) p)
                                                      (progn
                                                        (git-view-set-repo view p :pin-p t)
                                                        (let ((r (ui-root-of view)))
                                                          (when r (ui-focus r view))))))))
                                    :on-row-activate (lambda (tbl obj col)
                                                       (declare (ignore tbl col))
                                                       (when (stringp obj)
                                                         (git-view-set-repo view obj :pin-p t)
                                                         (let ((r (ui-root-of view)))
                                                           (when r (ui-focus r view)))))))
           (browse-path-lbl (ui-lbl "" :id :git-browse-path-lbl :font :mono-small
                                    :color-role :kw :weight 1))
           (browse-select-btn (ui-btn "SELECT HERE"
                                      (lambda () (%gv-browse-select-here view))
                                      :id :git-browse-select-btn :primary t
                                      :hint "Open the currently browsed directory as a Git repository"))
           (browse-tbl (make-instance 'git-browse-table :id :git-browse-tbl
                                      :headers '("Type" "Folder")
                                      :column-weights '(1 6) :fit-viewport-p t
                                      :on-parent (lambda () (%gv-browse-parent view))
                                      :action (lambda (n)
                                                (let ((entry (ui-value n)))
                                                  (when (and (consp entry) (stringp (second entry)))
                                                    (if *git-table-key-nav-p*
                                                        (setf (ui-value (%gv-repo-path-input view)) (second entry))
                                                        (%gv-browse-activate-entry view entry)))))
                                      :on-row-activate (lambda (tbl entry col)
                                                         (declare (ignore tbl col))
                                                         (%gv-browse-activate-entry view entry))))
           (browse-box (ui-col :id :git-repo-browse-box :padding 2 :gap 4 :visible-p nil
                         (ui-toolbar :raised-p t :gap 4
                           (ui-btn ".." (lambda () (%gv-browse-parent view))
                                   :id :git-browse-up-btn :hint "Go to parent directory (Backspace)")
                           browse-path-lbl
                           browse-select-btn)
                         (ui-scroll browse-tbl :min-h 110 :weight 0)))
           (repo-box (ui-col :id :git-repo-switcher-box :padding 4 :gap 4 :visible-p nil
                       (ui-row :padding 0 :gap 6
                         (ui-lbl "Switch Repository" :font :ui-bold :weight 1)
                         switcher-unpin-btn
                         browse-toggle-btn
                         (ui-btn "Close" (lambda () (git-view-close-repo-switcher view))))
                       (ui-row :padding 0 :gap 6
                         (ui-lbl "Path:" :font :mono-small :color-role :muted)
                         repo-path-input
                         (ui-btn "OPEN" (lambda () (git-view-open-path view (ui-value repo-path-input)))
                                 :id :git-repo-open-btn :primary t
                                 :hint "Open the typed/pasted directory path (Enter)"))
                       repo-feedback-lbl
                       (ui-scroll repo-tbl :min-h 96 :weight 0)
                       browse-box))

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
                                                (git-view-set-repo view (git-wt-path wt) :pin-p t))))))
           (wt-page (ui-col :id :git-page-wt :gap 4 :padding 2 :weight 1
                      (ui-toolbar :raised-p t :gap 4
                        (ui-btn "Switch" (lambda ()
                                           (let ((wt (ui-value wt-tbl)))
                                             (when wt (git-view-set-repo view (git-wt-path wt) :pin-p t))))
                                :primary t :hint "Switch Git Workbench to selected worktree")
                        (ui-btn "+ Worktree" (lambda () (%gv-prompt-new-worktree view))
                                :hint "Create linked worktree (feat/<slug>)")
                        (ui-btn "Inspect" (lambda () (inspect-git-object (ui-value wt-tbl) (%gv-wb-app view)))))
                      (ui-scroll wt-tbl :weight 1)))

           (files-tbl (make-instance 'git-presentation-table :id :git-files-table
                                     :headers '("XY" "State" "Path")
                                     :column-weights '(1 3 5) :fit-viewport-p t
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
                       (ui-toolbar :raised-p t :gap 3
                         (ui-btn "Squash" (lambda () (%gv-log-surgery view :squash)) :hint "Squash into parent (s)")
                         (ui-btn "Fixup" (lambda () (%gv-log-surgery view :fixup)) :hint "Fixup into parent (f)")
                         (ui-btn "Reword" (lambda () (%gv-log-surgery view :reword)) :hint "Reword commit message (w)")
                         (ui-btn "Drop" (lambda () (%gv-log-surgery view :drop)) :hint "Drop commit (d)")
                         (ui-btn "Pick" (lambda () (%gv-log-surgery view :cherry-pick)) :hint "Cherry-pick onto HEAD (y)")
                         (ui-btn "Revert" (lambda () (%gv-log-surgery view :revert)) :hint "Revert commit (V)"))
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
           (sbs-btn (ui-btn "Unified"
                            (lambda ()
                              (diff-view-toggle-mode (git-view-diff-widget view))
                              (%gv-sync-sbs-button view))
                            :id :git-sbs-btn
                            :hint "Toggle Unified vs Side-by-Side diff (D)"))
           (overlap-btn (ui-btn "Diff vs Overlap"
                                (lambda () (%gv-diff-selected-overlap view))
                                :id :git-overlap-btn :visible-p nil
                                :hint "Diff this overlapping file against the colliding worktree branch"))
           (stage-bar (ui-toolbar :id :git-stage-bar :raised-p t :gap 4
                        stage-title stage-tog overlap-btn sbs-btn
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

           ;; Conflict Quick-Action Bar (visible only on conflicted files)
           (conflict-bar (ui-toolbar :id :git-conflict-bar :raised-p t :gap 4 :visible-p nil
                           (ui-lbl "MERGE CONFLICT:" :font :ui-bold :color-role :err)
                           (ui-btn "Use Ours"
                                   (lambda ()
                                     (let ((f (%gv-selected-file view)))
                                       (when f
                                         (%gv-run-mutation view "resolve ours"
                                                           (lambda () (git-resolve-conflict (git-view-repo-root view)
                                                                                            (git-file-path f) :ours))))))
                                   :primary t)
                           (ui-btn "Use Theirs"
                                   (lambda ()
                                     (let ((f (%gv-selected-file view)))
                                       (when f
                                         (%gv-run-mutation view "resolve theirs"
                                                           (lambda () (git-resolve-conflict (git-view-repo-root view)
                                                                                            (git-file-path f) :theirs)))))))
                           (ui-btn "Mark Resolved"
                                   (lambda ()
                                     (let ((f (%gv-selected-file view)))
                                       (when f
                                         (%gv-run-mutation view "mark resolved"
                                                           (lambda () (git-resolve-conflict (git-view-repo-root view)
                                                                                            (git-file-path f) :mark-resolved)))))))))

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
                         stage-bar conflict-bar commit-box diff-w))

           (main-split (make-instance 'ui-split-pane :id :git-main-split
                                      :orientation :horizontal :ratio 0.34 :preserve-ratio-p t
                                      :weight 1
                                      :children (list left-pane right-pane)))

           ;; Magit-style Docked Transient Command Bar
           (transient-bar (make-instance 'ui-transient-bar :id :git-transient-bar))

           ;; Bottom Status Bar
           (st-led (make-instance 'ui-status-led :id :git-status-led :state :ok :shape :circle))
           (st-lbl (ui-lbl "Git Workbench ready." :id :git-status-lbl :font :mono-small :weight 1))
           (st-hint (ui-lbl "1-5:Panels  Space:Stage  c/C:Commit  D:Split  r/P/F/b/X/Z/w:Transients  z:Undo"
                            :font :mono-small :color-role :muted))
           (status-bar (ui-status-bar :id :git-status-bar :gap 6 st-led st-lbl st-hint)))

      (setf (%gv-repo-btn view) repo-btn
            (%gv-pin-btn view) pin-btn
            (%gv-branch-badge view) br-badge
            (%gv-ab-badge view) ab-badge
            (%gv-op-badge view) op-badge
            (%gv-agent-badge view) ag-badge
            (%gv-unlock-btn view) unlock-btn
            (%gv-confirm-banner view) confirm
            (%gv-repo-switcher-box view) repo-box
            (%gv-repo-switcher-tbl view) repo-tbl
            (%gv-switcher-unpin-btn view) switcher-unpin-btn
            (%gv-repo-path-input view) repo-path-input
            (%gv-repo-feedback-lbl view) repo-feedback-lbl
            (%gv-browse-toggle-btn view) browse-toggle-btn
            (%gv-browse-box view) browse-box
            (%gv-browse-path-lbl view) browse-path-lbl
            (%gv-browse-select-btn view) browse-select-btn
            (%gv-browse-tbl view) browse-tbl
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
            (%gv-sbs-btn view) sbs-btn
            (%gv-overlap-btn view) overlap-btn
            (%gv-conflict-bar view) conflict-bar
            (%gv-commit-box view) commit-box
            (%gv-commit-amend-btn view) commit-amend-btn
            (%gv-commit-editor view) commit-ed
            (slot-value view 'diff-widget) diff-w
            (slot-value view 'transient-bar) transient-bar
            (%gv-status-led view) st-led
            (%gv-status-label view) st-lbl)

      (ui-rebuild-children view
                           (list header-bar confirm repo-box auth-strip main-split transient-bar status-bar))

      ;; Initial repo discovery & load (or explicit empty state)
      (let ((initial (or repo-path (resolve-active-context-repo wb-app))))
        (if initial
            (if auto-refresh-p
                (unless (git-view-set-repo view initial :sync-p sync-p)
                  (%gv-apply-empty-state view))
                (multiple-value-bind (root) (git-repo-root-for-path initial)
                  (if root
                      (progn
                        (setf (slot-value view 'repo-root) root)
                        (%gv-update-pin-chrome view))
                      (%gv-apply-empty-state view))))
            (%gv-apply-empty-state view))))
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
    (when alt-p (return-from %gv-handle-key-command nil))
    ;; Ctrl+K / Ctrl+J move commit up/down when in :log panel
    (when (and ctrl-p (not in-text) (eq (git-view-active-panel view) :log))
      (cond
        ((= ks #x6b) (%gv-log-surgery view :move-up) (return-from %gv-handle-key-command t))
        ((= ks #x6a) (%gv-log-surgery view :move-down) (return-from %gv-handle-key-command t))))
    (when ctrl-p (return-from %gv-handle-key-command nil))
    ;; If transient bar is open, let it consume keys first
    (when (transient-open-p (git-view-transient-bar view))
      (return-from %gv-handle-key-command
        (ui-handle-key (git-view-transient-bar view) 0 ks mods 1)))
    ;; Esc closes commit editor or repo switcher
    (when (= ks #xff1b)
      (cond
        ((git-view-commit-editor-open-p view)
         (git-view-close-commit-editor view)
         (return-from %gv-handle-key-command t))
        ((git-view-repo-switcher-open-p view)
         (git-view-close-repo-switcher view)
         (return-from %gv-handle-key-command t))))
    (when in-text (return-from %gv-handle-key-command nil))
    ;; When diff widget itself is focused, let diff-specific keys (v, s, u, x, n, p, Tab) pass to it first
    (let ((in-diff (eq focused (git-view-diff-widget view)))
          (in-log (eq (git-view-active-panel view) :log)))
      (cond
        ((<= #x31 ks #x35) ; 1..5 switch navigator panel
         (git-view-select-panel view (nth (- ks #x31) +panel-order+))
         t)
        ((= ks #x44) ; D -> toggle Unified vs Side-by-Side
         (diff-view-toggle-mode (git-view-diff-widget view))
         (%gv-sync-sbs-button view)
         t)
        ((and (not in-diff) (= ks #x20)) ; Space -> stage/unstage file or checkout branch
         (case (git-view-active-panel view)
           (:files (%gv-toggle-stage-selected-file view) t)
           (:branches
            (let ((b (ui-value (%gv-branches-table view))))
              (when b
                (%gv-run-mutation view "checkout"
                                  (lambda () (git-checkout-branch (git-view-repo-root view)
                                                                  (git-branch-name b)))
                                  :record-undo-p t)
                t)))
           (otherwise nil)))
        ;; Commit Log LazyGit surgery keys
        ((and (not in-diff) in-log (= ks #x73)) (%gv-log-surgery view :squash) t)      ; s
        ((and (not in-diff) in-log (= ks #x66)) (%gv-log-surgery view :fixup) t)       ; f
        ((and (not in-diff) in-log (= ks #x77)) (%gv-log-surgery view :reword) t)      ; w
        ((and (not in-diff) in-log (= ks #x64)) (%gv-log-surgery view :drop) t)        ; d
        ((and (not in-diff) in-log (= ks #x79)) (%gv-log-surgery view :cherry-pick) t) ; y
        ((and (not in-diff) in-log (= ks #x56)) (%gv-log-surgery view :revert) t)      ; V
        ;; Commits & Reflog Undo
        ((= ks #x63) (%gv-open-quick-commit view) t)                                   ; c
        ((= ks #x43) (git-view-open-commit-editor view) t)                             ; C
        ((= ks #x7a) (%gv-trigger-undo view) t)                                        ; z
        ;; Magit Transient Menus
        ((= ks #x72) (git-view-open-transient view :rebase) t)                         ; r
        ((= ks #x50) (git-view-open-transient view :push) t)                           ; P
        ((= ks #x46) (git-view-open-transient view :fetch) t)                          ; F
        ((and (not in-diff) (= ks #x62)) (git-view-open-transient view :branch) t)     ; b
        ((= ks #x58) (git-view-open-transient view :reset) t)                          ; X
        ((= ks #x5a) (git-view-open-transient view :stash) t)                          ; Z
        ((and (not in-diff) (not in-log) (= ks #x77)) (git-view-open-transient view :worktree) t) ; w
        ;; Refresh & Repo Switcher
        ((and (not in-diff) (= ks #x67)) (git-view-refresh view) t)                    ; g
        ((= ks #x52) (%gv-toggle-repo-switcher view) t)                                ; R
        ;; Files panel quick actions
        ((and (not in-diff) (= ks #x61) (eq (git-view-active-panel view) :files))
         (%gv-run-mutation view "stage all" (lambda () (git-stage-all (git-view-repo-root view)))) t)
        ((and (not in-diff) (= ks #x78) (eq (git-view-active-panel view) :files))
         (%gv-discard-selected-file view) t)
        ((and (not in-diff) (= ks #x6c))
         (when root (ui-focus root (git-view-diff-widget view))) t)
        ((and in-diff (= ks #x68))
         (when root (ui-focus root view)) t)
        (t nil)))))

(defmethod ui-handle-key ((view ui-git-workbench) kc ks mods state)
  (declare (ignore kc))
  (if (and (= state 1) (%gv-handle-key-command view ks mods))
      t
      (call-next-method)))
