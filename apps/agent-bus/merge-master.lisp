;;;; Worktree snapshots and persistent, repository-scoped merge trains.
(in-package #:generix.agent-bus)

(define-bus-record worktree-info "A Git checkout and its changes since the merge base."
    (w (format nil "~A  +~D / -~D  ~A" (wt-branch w) (wt-ahead w) (wt-behind w) (wt-path w)))
  (:repo wt-repo) (:path wt-path) (:branch wt-branch) (:head-sha wt-head-sha)
  (:main-p wt-main-p) (:ahead wt-ahead 0) (:behind wt-behind 0)
  (:dirty-count wt-dirty-count 0) (:touched-files wt-touched-files))

(define-bus-record worktree-overlap "A path touched in multiple worktrees."
    (o (format nil "~A  ~{~A~^, ~}" (overlap-file o) (overlap-worktrees o)))
  (:file overlap-file) (:worktrees overlap-worktrees))

(define-bus-record merge-train-entry "A branch waiting for integration on main."
    (e (format nil "~A  ~(~A~)" (train-entry-branch e) (train-entry-status e)))
  (:id train-entry-id) (:repo train-entry-repo) (:worktree train-entry-worktree)
  (:branch train-entry-branch) (:agent-id train-entry-agent-id)
  (:status train-entry-status :queued) (:ahead train-entry-ahead 0) (:behind train-entry-behind 0)
  (:overlaps train-entry-overlaps) (:gate-command train-entry-gate-command)
  (:note train-entry-note "") (:enqueued-ut train-entry-enqueued-ut (get-universal-time)))

(defvar *watched-repos*
  (let ((root (asdf:system-source-directory "generix")))
    (when (and root (probe-file (merge-pathnames ".git" root))) (list (directory-key root)))))
(defvar *demo-trees* nil)
(defvar *demo-queue* nil)
(defparameter *demo-root* "/demo/generix")
(defparameter *train-statuses* '(:queued :active :rebasing :testing :ready :merged :blocked :held))

(defun repo-key (path)
  ;; Resolve aliases and linked worktrees to the same train lock.
  (let ((key (directory-key path)))
    (or (ignore-errors (git-location key)) key)))

(defun git-command (dir &rest args)
  "Return stdout and NIL, or NIL and a diagnostic. Git never receives shell source."
  (multiple-value-bind (out err status truncated err-truncated)
      (generix.async:run-bounded-command
       (list* "env" "GIT_TERMINAL_PROMPT=0" "GIT_EDITOR=true" "LC_ALL=C"
              "git" "--no-optional-locks" "-C" dir args)
       :timeout (if (member (first args) '("rebase" "merge") :test #'equal) 90 10)
       :output-limit (* 8 1024 1024) :error-limit 65536)
    (cond ((or truncated err-truncated) (values nil "Git output exceeded its limit"))
          ((zerop status) (values out nil))
          (t (values nil (format nil "git ~A exited ~D~%~A~A" (first args) status err out))))))

(defun git! (dir &rest args)
  (multiple-value-bind (out problem) (apply #'git-command dir args)
    (if problem (error "~A" problem) (string-right-trim '(#\Return #\Newline) out))))

(defun nul-fields (text)
  (remove "" (uiop:split-string text :separator (list (code-char 0))) :test #'equal))

(defun dirty-files (dir)
  ;; Disable rename folding so every record has one XY prefix and one pathname.
  (mapcar (lambda (line) (subseq line 3))
          (nul-fields (git! dir "status" "--porcelain=v1" "-z" "--no-renames" "--untracked-files=all"))))

(defun checkout-records (repo)
  (let ((rows nil) (current nil))
    (dolist (field (nul-fields (git! repo "worktree" "list" "--porcelain" "-z")) (nreverse rows))
      (cond ((uiop:string-prefix-p "worktree " field)
             (setf current (make-instance 'worktree-info :repo repo :path (subseq field 9)
                                                         :branch "(detached)"))
             (push current rows))
            ((uiop:string-prefix-p "HEAD " field) (setf (wt-head-sha current) (subseq field 5)))
            ((uiop:string-prefix-p "branch refs/heads/" field)
             (setf (wt-branch current) (subseq field 18)
                   (wt-main-p current) (equal "main" (wt-branch current))))
            ((or (equal field "bare") (uiop:string-prefix-p "prunable" field)) (pop rows))))))

(defun measure-tree (w base)
  (let* ((path (wt-path w)) (dirty (dirty-files path))
         (range (when (and base (not (wt-main-p w))) (concatenate 'string base "...HEAD")))
         (committed (when range (nul-fields (git! path "diff" "--no-renames" "--name-only" "-z" range "--")))))
    (when range
      (let ((counts (git! path "rev-list" "--left-right" "--count" range)))
        (multiple-value-bind (behind pos) (parse-integer counts :junk-allowed t)
          (setf (wt-behind w) behind (wt-ahead w) (parse-integer counts :start pos)))))
    (setf (wt-dirty-count w) (length dirty)
          (wt-touched-files w) (sort (remove-duplicates (append committed dirty) :test #'equal) #'string<))
    w))

(defun scan-repo-worktrees (repo-path)
  (let ((repo (repo-key repo-path)))
    (when (and *demo-trees* (equal repo *demo-root*)) (return-from scan-repo-worktrees (copy-list *demo-trees*)))
    (let* ((trees (checkout-records repo))
           (base (or (git-command repo "rev-parse" "--verify" "refs/heads/main")
                     (and trees (wt-head-sha (first trees))))))
      (when base (setf base (string-right-trim '(#\Newline #\Return) base)))
      (loop for w in trees when (uiop:directory-exists-p (uiop:parse-native-namestring (wt-path w)))
            collect (measure-tree w (unless (and base (every (lambda (c) (char= c #\0)) base)) base))))))

(defun compute-worktree-overlaps (worktrees)
  (let ((owners (object)))
    (dolist (tree worktrees)
      (let ((label (if (equal "(detached)" (wt-branch tree)) (wt-path tree) (wt-branch tree))))
        (dolist (file (wt-touched-files tree))
          (pushnew label (gethash file owners) :test #'equal))))
    (sort (loop for file being the hash-keys of owners using (hash-value names)
                when (rest names) collect (make-instance 'worktree-overlap :file file
                                                          :worktrees (sort names #'string<)))
          #'string< :key #'overlap-file)))

;;; Only the short read/modify/rename transactions hold the queue mutex.
;;; The companion lock file survives a rename. Other Generix processes see
;;; new inodes on their next read, including claims made in another image.
(defvar *train-lock* (sb-thread:make-mutex :name "Merge train store"))
(defvar *cached-store* nil)
(defvar *queue* nil)
(defvar *operating* (object))

(defun store-file ()
  (namestring (or *merge-train-store-path*
                  (merge-pathnames ".local/share/generix/merge-trains.sexp" (user-homedir-pathname)))))

(defun store-version (path)
  (let ((stat (when (probe-file path) (sb-posix:stat path))))
    (list path (when stat (sb-posix:stat-ino stat)) (when stat (sb-posix:stat-mtime stat))
          (when stat (sb-posix:stat-size stat)))))

(defun load-trains (path)
  (let ((version (store-version path)))
    (unless (equal version *cached-store*)
      (let ((data (when (second version)
                    (with-open-file (in path :external-format :utf-8)
                      (with-standard-io-syntax
                        (let ((*read-eval* nil)) (read in)))))))
        (setf *queue*
              (loop for fields in data
                    do (unless (and (nonempty (getf fields :id)) (nonempty (getf fields :repo))
                                    (nonempty (getf fields :branch)) (nonempty (getf fields :worktree))
                                    (member (getf fields :status) *train-statuses*))
                         (error "Invalid merge train in ~A" path))
                    collect (apply #'make-instance 'merge-train-entry fields))
              *cached-store* version)))))

(defun save-trains (path)
  (multiple-value-bind (fd tmp) (sb-posix:mkstemp (concatenate 'string path ".XXXXXX"))
    (unwind-protect
         (with-open-stream (out (sb-sys:make-fd-stream fd :output t :auto-close t :external-format :utf-8))
           (with-standard-io-syntax (write (mapcar #'record-fields *queue*) :stream out))
           (terpri out)
           (finish-output out)
           (sb-posix:fsync fd)
           (sb-posix:rename tmp path)
           (setf *cached-store* (store-version path)))
      (ignore-errors (sb-posix:unlink tmp)))))

(defun demo-target-p (target)
  (and *demo-trees* (or (equal target *demo-root*)
                        (find target *demo-queue* :key #'train-entry-id :test #'equal))))

(defun change-trains (target fn)
  (sb-thread:with-mutex (*train-lock*)
    (when (demo-target-p target)
      (let ((*queue* *demo-queue*))
        (return-from change-trains (multiple-value-prog1 (funcall fn) (setf *demo-queue* *queue*)))))
    (let ((path (store-file)))
      (ensure-directories-exist path)
      (let ((fd (sb-posix:open (concatenate 'string path ".lock")
                               (logior sb-posix:o-creat sb-posix:o-rdwr sb-posix:o-nofollow) #o600))
            (complete nil))
        (unwind-protect
             (progn
               (sb-posix:lockf fd sb-posix:f-lock 0)
               (load-trains path)
               (let ((before (mapcar #'record-fields *queue*)))
                 (multiple-value-prog1 (funcall fn)
                   (unless (equal before (mapcar #'record-fields *queue*)) (save-trains path))
                   (setf complete t))))
          (unless complete (setf *cached-store* nil))
          (sb-posix:close fd))))))

(defun entries-for (repo)
  (if repo (remove-if-not (lambda (e) (equal (train-entry-repo e) repo)) *queue*) (copy-list *queue*)))

(defun merge-queue-list (&optional repo-path)
  (let ((repo (and repo-path (repo-key repo-path))))
    (sb-thread:with-mutex (*train-lock*)
      (if (and *demo-trees* (equal repo *demo-root*))
          (copy-list *demo-queue*)
          (progn (load-trains (store-file))
                 (append (entries-for repo) (unless repo (copy-list *demo-queue*))))))))

(defun entry-by-id (id)
  (find id *queue* :key #'train-entry-id :test #'equal))

(defun active-p (entry)
  (member (train-entry-status entry) '(:active :rebasing :testing)))

(defun occupied-p (repo &optional except)
  (some (lambda (e) (and (not (eq e except)) (equal (train-entry-repo e) repo) (active-p e))) *queue*))

(defun merge-event (entry message)
  (bus-post-event :merge (train-entry-branch entry) message :detail (train-entry-worktree entry))
  entry)

(defun set-entry-status (e status &optional note)
  (setf (train-entry-status e) status)
  (when note (setf (train-entry-note e) note))
  (merge-event e (or note (string-capitalize status))))

(defun merge-queue-enqueue (repo-path worktree-path branch &key agent-id gate-command note)
  (unless (and (nonempty branch) (not (char= #\- (char branch 0))) (not (equal branch "main")))
    (error "Select a feature branch"))
  (let ((repo (repo-key repo-path)) (tree (directory-key worktree-path)))
    (change-trains repo
     (lambda ()
       (or (find-if (lambda (e) (and (equal tree (train-entry-worktree e))
                                     (equal branch (train-entry-branch e))
                                     (not (eq :merged (train-entry-status e)))))
                    (entries-for repo))
           (let ((entry (make-instance 'merge-train-entry
                          :id (format nil "~D-~D-~8,'0X" (get-universal-time) (sb-posix:getpid) (random #x100000000))
                          :repo repo :worktree tree :branch branch :agent-id agent-id
                          :gate-command gate-command :note (or note ""))))
             (setf *queue* (nconc *queue* (list entry)))
             (merge-event entry "Queued")))))))

(defun merge-queue-remove (entry-id)
  (change-trains entry-id
   (lambda ()
     (let ((entry (entry-by-id entry-id)))
       (when (and entry (not (active-p entry)) (not (gethash entry-id *operating*)))
         (setf *queue* (remove entry *queue*))
         (merge-event entry "Removed") t)))))

(defun move-entry (id delta)
  (change-trains id
   (lambda ()
     (let ((entry (entry-by-id id)))
       (when entry
         (let* ((group (entries-for (train-entry-repo entry)))
                (index (+ delta (position entry group))))
           (when (< -1 index (length group))
             (rotatef (nth (position entry *queue*) *queue*)
                      (nth (position (nth index group) *queue*) *queue*))
             t)))))))

(defun merge-queue-promote (entry-id) (move-entry entry-id -1))
(defun merge-queue-demote (entry-id) (move-entry entry-id 1))

(defun merge-queue-toggle-hold (entry-id)
  (change-trains entry-id
   (lambda ()
     (let ((e (entry-by-id entry-id)))
       (when (and e (not (active-p e)) (not (eq (train-entry-status e) :merged)))
         (set-entry-status e (if (eq (train-entry-status e) :held) :queued :held)))))))

(defun merge-queue-claim-next (repo-path &key agent-id)
  (let ((repo (repo-key repo-path)))
    (change-trains repo
     (lambda ()
       (unless (occupied-p repo)
         (let ((entry (find :queued (entries-for repo) :key #'train-entry-status)))
           (when entry
             (when agent-id (setf (train-entry-agent-id entry) agent-id))
             (set-entry-status entry :active))))))))

(defun merge-queue-release (entry-id &key (status :queued) note)
  (unless (member status *train-statuses*) (error "Unknown train status"))
  (change-trains entry-id
   (lambda ()
     (let ((entry (entry-by-id entry-id)))
       (when (and entry (not (gethash entry-id *operating*))
                  (not (and (member status '(:active :testing :rebasing))
                            (occupied-p (train-entry-repo entry) entry))))
         (set-entry-status entry status note))))))

(defun merge-queue-refresh-repo (repo-path)
  (let* ((repo (repo-key repo-path)) (trees (scan-repo-worktrees repo))
         (overlaps (compute-worktree-overlaps trees)))
    (unless (and *demo-trees* (equal repo *demo-root*))
      (sb-thread:with-mutex (*registry-lock*)
        (maphash (lambda (id agent)
                   (declare (ignore id))
                   (let ((tree (find (agent-worktree agent) trees :key #'wt-path :test #'equal)))
                     (when tree (setf (agent-dirty-count agent) (wt-dirty-count tree))))) *agents*))
      (when (merge-queue-list repo)
        (change-trains repo
         (lambda ()
           (dolist (entry (entries-for repo))
             (let ((tree (find (train-entry-worktree entry) trees :key #'wt-path :test #'equal)))
               (when tree
                 (setf (train-entry-ahead entry) (wt-ahead tree)
                       (train-entry-behind entry) (wt-behind tree)
                       (train-entry-overlaps entry)
                       (loop for o in overlaps when (member (overlap-file o) (wt-touched-files tree) :test #'equal)
                             collect (overlap-file o))))))))))
    (values trees overlaps (merge-queue-list repo))))

;;; Reserve the repository before running Git. Never hold a queue or registry
;;; mutex across a Git command. Gate commands are reviewable metadata only.
(defun verify-entry (entry)
  (let* ((repo (train-entry-repo entry)) (tree (train-entry-worktree entry))
         (branch (train-entry-branch entry))
         (checkout (find tree (checkout-records repo) :test #'equal :key #'wt-path)))
    (unless (and checkout (not (wt-main-p checkout)) (equal branch (wt-branch checkout))
                 (equal (git! tree "symbolic-ref" "--short" "HEAD") branch))
      (error "Expected ~A checked out in ~A" branch tree))
    (when (dirty-files tree) (error "Uncommitted changes in ~A" tree))
    (git! repo "rev-parse" "--verify" "refs/heads/main")))

(defun operation-in-progress-p (tree)
  (let ((dir (git! tree "rev-parse" "--absolute-git-dir")))
    (some (lambda (name) (ignore-errors (sb-posix:lstat (format nil "~A/~A" dir name))))
          '("rebase-merge" "rebase-apply" "MERGE_HEAD" "CHERRY_PICK_HEAD" "REVERT_HEAD" "sequencer"))))

(defun rebase-checkout (entry)
  (let ((tree (train-entry-worktree entry)))
    (when (operation-in-progress-p tree) (error "Git operation already in progress in ~A" tree))
    (multiple-value-bind (out problem) (git-command tree "rebase" "main")
      (declare (ignore out))
      (when problem
        (let ((conflicts (ignore-errors (git! tree "diff" "--name-only" "--diff-filter=U")))
              (abort-error nil))
          (when (operation-in-progress-p tree)
            (setf abort-error (nth-value 1 (git-command tree "rebase" "--abort"))))
          (error "~A~@[~%Conflicting paths~%~A~]~@[~%Abort failed~%~A~]"
                 problem (nonempty conflicts) abort-error))))
    (format nil "Rebased ~A onto main" (train-entry-branch entry))))

(defun merge-checkout (entry)
  (let* ((repo (train-entry-repo entry)) (branch (train-entry-branch entry))
         (ref (concatenate 'string "refs/heads/" branch)))
    (unless (equal "refs/heads/main" (git! repo "symbolic-ref" "HEAD"))
      (error "The integration checkout must be on main"))
    (when (or (operation-in-progress-p repo) (operation-in-progress-p (train-entry-worktree entry)))
      (error "Another Git operation is in progress"))
    (when (dirty-files repo) (error "Uncommitted changes in ~A" repo))
    (unless (git-command repo "merge-base" "--is-ancestor" "HEAD" ref)
      (error "Cannot fast-forward main to ~A. Rebase it first." branch))
    (git! repo "merge" "--ff-only" ref)
    (format nil "Fast-forwarded main to ~A" branch)))

(defun reserve-operation (id rebase)
  (let ((entry (entry-by-id id)))
    (unless entry (error "Unknown merge train entry ~A" id))
    (unless (member (train-entry-status entry) '(:queued :active :ready :blocked))
      (error "Entry is ~(~A~)" (train-entry-status entry)))
    (when (or (gethash id *operating*) (occupied-p (train-entry-repo entry) entry))
      (error "Another merger owns this repository"))
    (set-entry-status entry (if rebase :rebasing :active))))

(defun run-entry-operation (id operation)
  (when (demo-target-p id)
    (return-from run-entry-operation (values nil "Demo checkouts cannot modify Git repositories")))
  (let ((rebase (eq operation :rebase)) (reserved nil))
    (unwind-protect
         (handler-case
             (let ((entry (change-trains id
                            (lambda ()
                              (let ((e (reserve-operation id rebase)))
                                (setf reserved t (gethash id *operating*) t)
                                e)))))
               (multiple-value-bind (ok message)
                   (handler-case
                       (progn (verify-entry entry)
                              (values t (if rebase (rebase-checkout entry) (merge-checkout entry))))
                     (error (e) (values nil (princ-to-string e))))
                 (change-trains id
                   (lambda ()
                     (let ((current (entry-by-id id)))
                       (when (and ok rebase) (setf (train-entry-behind current) 0))
                       (set-entry-status current (cond ((not ok) :blocked) (rebase :ready) (t :merged))
                                         message))))
                 (values ok message)))
           (error (e) (values nil (princ-to-string e))))
      (when reserved (sb-thread:with-mutex (*train-lock*) (remhash id *operating*))))))

(defun merge-queue-rebase-entry (entry-id) (run-entry-operation entry-id :rebase))
(defun merge-queue-merge-entry (entry-id) (run-entry-operation entry-id :merge))

;;; The MCP surface can coordinate a train but cannot run Git mutations or
;;; execute arbitrary gate text. Integration is an explicit local operation.
(defun merge-tool (name description fields handler)
  (register-bus-tool name description (apply #'schema fields) handler :namespace "merge"))

(merge-tool "merge_scan_worktrees" "List checkout paths, branch divergence and changed files."
  '(("repo" "string" t))
  (lambda (a)
    (object "worktrees" (map 'vector #'record-json (scan-repo-worktrees (gethash "repo" a))))))

(merge-tool "merge_overlaps" "Find paths touched by more than one checkout."
  '(("repo" "string" t))
  (lambda (a)
    (object "overlaps" (map 'vector #'record-json
                             (compute-worktree-overlaps (scan-repo-worktrees (gethash "repo" a)))))))

(merge-tool "merge_queue_status" "Read all trains or one repository's train."
  '(("repo" "string"))
  (lambda (a) (object "queue" (map 'vector #'record-json (merge-queue-list (gethash "repo" a))))))

(merge-tool "merge_queue_enqueue" "Queue a feature checkout. Gate text is stored without execution."
  '(("repo" "string" t) ("worktree" "string" t) ("branch" "string" t)
    ("agent_id" "string") ("gate_command" "string") ("note" "string"))
  (lambda (a)
    (record-json (merge-queue-enqueue (gethash "repo" a) (gethash "worktree" a) (gethash "branch" a)
                                      :agent-id (gethash "agent_id" a) :gate-command (gethash "gate_command" a)
                                      :note (gethash "note" a)))))

(merge-tool "merge_queue_claim" "Claim the next queued branch if the repository is free."
  '(("repo" "string" t) ("agent_id" "string"))
  (lambda (a)
    (object "entry" (record-json (merge-queue-claim-next (gethash "repo" a) :agent-id (gethash "agent_id" a))))))

(merge-tool "merge_queue_release" "Release an entry with an optional status and note."
  '(("entry_id" "string" t) ("status" "string") ("note" "string"))
  (lambda (a)
    (object "entry" (record-json
                     (merge-queue-release (gethash "entry_id" a)
                       :status (choice (gethash "status" a "queued") *train-statuses*) :note (gethash "note" a))))))

(merge-tool "merge_queue_reorder" "Promote, demote, toggle hold or remove an entry."
  '(("entry_id" "string" t) ("action" "string" t))
  (lambda (a)
    (let ((id (gethash "entry_id" a)))
      (object "changed"
              (boolean-value
               (ecase (choice (gethash "action" a) '(:promote :demote :hold :remove))
                 (:promote (merge-queue-promote id)) (:demote (merge-queue-demote id))
                 (:hold (merge-queue-toggle-hold id)) (:remove (merge-queue-remove id))))))))

(defun make-demo-agent-bus-state ()
  "Seed an in-memory preview. No real checkouts, commands or train writes."
  (let ((trees (list (make-instance 'worktree-info :repo *demo-root* :path *demo-root*
                                   :branch "main" :main-p t :head-sha "ad9807f")))
        (queue nil))
    (loop for (name harness state branch sha ahead behind dirty files status note) in
            '(("Atlas" :codex :working "feat/audio" "6a41bda" 5 0 0
               ("Makefile" "apps/mixer.lisp") :active "Running audio tests")
              ("Violet" :claude :waiting "feat/displays" "d33b69c" 3 1 2
               ("Makefile" "lisp/session.lisp") :queued "Waiting for audio")
              ("Cedar" :agy :blocked "fix/focus" "bed6191" 2 4 1
               ("lisp/session.lisp" "tests/focus.lisp") :blocked "Resolve focus conflict")
              ("Iris" :opencode :idle "docs/guide" "4e682ff" 1 0 0
               ("README.md") :held "Review requested"))
          for i from 1 for id = (format nil "demo-~D" i) for path = (format nil "/demo/tree-~D" i)
          for a = (bus-register-agent id :name name :harness harness :state state :repo *demo-root*
                                      :cwd path :worktree path :branch branch :detail note)
          do (setf (agent-dirty-count a) dirty)
             (push (make-instance 'worktree-info :repo *demo-root* :path path :branch branch :head-sha sha
                                  :ahead ahead :behind behind :dirty-count dirty :touched-files files) trees)
             (push (make-instance 'merge-train-entry :id id :repo *demo-root* :worktree path
                                  :branch branch :agent-id id :ahead ahead :behind behind
                                  :status status :note note :gate-command "make test"
                                  :overlaps (remove-if-not (lambda (f) (member f '("Makefile" "lisp/session.lisp")
                                                                             :test #'equal)) files))
                   queue)
             (bus-post-event :merge branch note))
    (setf *demo-trees* (nreverse trees) *demo-queue* (nreverse queue))
    (pushnew *demo-root* *watched-repos* :test #'equal)
    (bus-post-event :tool-call "mcp" "merge_scan_worktrees")
    (bus-post-event :system "Generix" "Demo train loaded")
    (values *demo-trees* (compute-worktree-overlaps *demo-trees*) *demo-queue*)))
