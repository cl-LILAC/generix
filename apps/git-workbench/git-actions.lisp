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
   ;; Multi-repo MRU, context discovery & passive Agent-Bus queries
   #:*git-repos-store-path*
   #:*git-repos-scan-roots*
   #:expand-user-path
   #:load-recent-repos
   #:record-recent-repo
   #:scan-repos-directories
   #:invalidate-repos-scan-cache
   #:resolve-active-context-repo
   #:discover-known-repo-entries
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
   #:git-view-pinned-p
   #:git-view-unpin
   #:git-view-repo-switcher-open-p
   #:git-view-open-repo-switcher
   #:git-view-close-repo-switcher
   #:git-view-open-path
   #:git-view-browse-dir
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
;;; 1. Multi-Repo MRU Persistence, ~/Repos Bounded Scan & Context Discovery
;;; ---------------------------------------------------------------------------

(defvar *git-repos-store-path* nil
  "Optional override pathname for persisted recent Git repository roots.
When NIL, defaults to ~/.local/share/generix/git-repos.sexp.")

(defvar *git-repos-scan-roots* nil
  "Optional override list of directory pathnames/strings scanned for Git repos.
When NIL, defaults to (list ~/Repos).")

(defvar *git-repos-lock* (sb-thread:make-mutex :name "Generix git repos MRU"))
(defvar *repos-scan-cache* nil)
(defvar *repos-scan-cache-key* nil)

;; Internal hooks allowing deterministic context-priority unit tests without live daemons.
(defvar *context-side2-cwd-fn* nil)
(defvar *context-glish-cwd-fn* nil)
(defvar *context-editor-path-fn* nil)
(defvar *context-workspace-root-fn* nil)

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

(defun expand-user-path (path)
  "Expand a leading ~ or ~/ in PATH against USER-HOMEDIR-PATHNAME and trim whitespace.
Returns a normalized path string, or NIL when PATH is empty or not a string/pathname."
  (let* ((raw (cond ((pathnamep path) (sb-ext:native-namestring path))
                    ((stringp path) path)
                    (t nil)))
         (trimmed (and raw (string-trim '(#\Space #\Tab #\Newline #\Return) raw))))
    (when (and trimmed (plusp (length trimmed)))
      (let ((home (%normalize-dir-string (user-homedir-pathname))))
        (cond
          ((and home (string= trimmed "~")) home)
          ((and home (uiop:string-prefix-p "~/" trimmed))
           (%normalize-dir-string (concatenate 'string home (subseq trimmed 1))))
          (t (%normalize-dir-string trimmed)))))))

(defun %path-join (dir name)
  (if (string= dir "/")
      (concatenate 'string "/" name)
      (concatenate 'string dir "/" name)))

(defun %existing-path-p (path-str)
  (and (stringp path-str) (plusp (length path-str))
       (not (null (ignore-errors (sb-posix:stat path-str))))))

(defun %existing-dir-p (path-str)
  (and (stringp path-str) (plusp (length path-str))
       (let ((st (ignore-errors (sb-posix:stat path-str))))
         (and st (sb-posix:s-isdir (sb-posix:stat-mode st))))))

(defun %dir-has-git-p (dir-str)
  (and (stringp dir-str) (plusp (length dir-str))
       (not (null (ignore-errors (sb-posix:lstat (%path-join dir-str ".git")))))))

(defun %list-child-dirs (dir-str &key follow-symlinks-p)
  "Return sorted list of (NAME FULL-PATH GIT-P) for non-hidden subdirectories of DIR-STR."
  (let ((entries nil)
        (dp (ignore-errors (sb-posix:opendir dir-str))))
    (when (and dp (not (sb-alien:null-alien dp)))
      (unwind-protect
           (loop for dirent = (ignore-errors (sb-posix:readdir dp))
                 until (or (null dirent) (sb-alien:null-alien dirent))
                 do (let ((name (sb-posix:dirent-name dirent)))
                      (when (and (stringp name)
                                 (plusp (length name))
                                 (char/= #\. (char name 0)))
                        (let* ((full (%path-join dir-str name))
                               (st (ignore-errors
                                     (if follow-symlinks-p
                                         (sb-posix:stat full)
                                         (sb-posix:lstat full)))))
                          (when (and st (sb-posix:s-isdir (sb-posix:stat-mode st)))
                            (push (list name full (%dir-has-git-p full)) entries))))))
        (ignore-errors (sb-posix:closedir dp))))
    (sort entries #'string-lessp :key #'first)))

(defun %effective-scan-roots ()
  (let ((raw (or *git-repos-scan-roots*
                 (list (merge-pathnames "Repos/" (user-homedir-pathname))))))
    (remove nil (mapcar #'expand-user-path raw))))

(defun invalidate-repos-scan-cache ()
  "Invalidate the cached bounded ~/Repos scan so the next discovery rescans disk."
  (sb-thread:with-mutex (*git-repos-lock*)
    (setf *repos-scan-cache* nil
          *repos-scan-cache-key* nil))
  nil)

(defun scan-repos-directories (&key force-refresh-p (max-depth 2) (max-results 64))
  "Perform a bounded, cached scan of ~/Repos (or *GIT-REPOS-SCAN-ROOTS*) up to MAX-DEPTH.
Skips .git and hidden directories (starting with '.'). Returns normalized repo root strings."
  (let* ((roots (%effective-scan-roots))
         (cache-key (list roots max-depth max-results)))
    (sb-thread:with-mutex (*git-repos-lock*)
      (when (and (not force-refresh-p)
                 *repos-scan-cache-key*
                 (equal *repos-scan-cache-key* cache-key))
        (return-from scan-repos-directories (copy-list *repos-scan-cache*))))
    (let ((found nil)
          (seen (make-hash-table :test #'equal))
          (visited-dirs 0)
          (max-dirs 512))
      (labels ((record (dir)
                 (unless (or (gethash dir seen) (>= (length found) max-results))
                   (setf (gethash dir seen) t)
                   (push dir found)))
               (walk (dir depth)
                 (when (or (>= (length found) max-results)
                           (>= visited-dirs max-dirs)
                           (> depth max-depth))
                   (return-from walk nil))
                 (incf visited-dirs)
                 (when (and (plusp depth) (%dir-has-git-p dir))
                   (record dir)
                   ;; Do not descend inside an already-discovered Git repository.
                   (return-from walk nil))
                 (when (< depth max-depth)
                   (dolist (child (%list-child-dirs dir :follow-symlinks-p nil))
                     (when (or (>= (length found) max-results)
                               (>= visited-dirs max-dirs))
                       (return))
                     (destructuring-bind (name full git-p) child
                       (declare (ignore name))
                       (if git-p
                           (record full)
                           (walk full (1+ depth))))))))
        (dolist (root roots)
          (when (%existing-dir-p root)
            (if (%dir-has-git-p root)
                (record root)
                (walk root 0)))))
      (let ((result (nreverse found)))
        (sb-thread:with-mutex (*git-repos-lock*)
          (setf *repos-scan-cache* result
                *repos-scan-cache-key* cache-key))
        (copy-list result)))))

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
         (clean (loop for r in repos
                      repeat 24
                      collect (coerce r '(simple-array character (*))))))
    (ensure-directories-exist path)
    (multiple-value-bind (fd tmp)
        (sb-posix:mkstemp (concatenate 'string path ".XXXXXX"))
      (unwind-protect
           (with-open-stream (out (sb-sys:make-fd-stream fd :output t :auto-close t :external-format :utf-8))
             (with-standard-io-syntax
               (let ((*print-readably* nil))
                 (write clean :stream out)))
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

(defun %safe-pkg-call (pkg-designator sym-name &rest args)
  (let* ((pkg (find-package pkg-designator))
         (sym (and pkg (find-symbol sym-name pkg))))
    (when (and sym (fboundp sym))
      (ignore-errors (apply sym args)))))

(defun %safe-pkg-val (pkg-designator sym-name)
  (let* ((pkg (find-package pkg-designator))
         (sym (and pkg (find-symbol sym-name pkg))))
    (when (and sym (boundp sym))
      (symbol-value sym))))

(defun %active-side2-cwd (wb-app)
  "Safely query the active Side2 viewed terminal/pane CWD via GENERIX.SIDE2-UI / GENERIX.SIDE2."
  (when *context-side2-cwd-fn*
    (return-from %active-side2-cwd (funcall *context-side2-cwd-fn* wb-app)))
  (let* ((mounted (%safe-pkg-val :generix.side2-ui "*MOUNTED-CONTROLS*"))
         (app-root (and wb-app (ignore-errors (ui-app-root wb-app))))
         (mc (or (when (listp mounted)
                   (or (when app-root
                         (dolist (v mounted)
                           (when (eq (ignore-errors (ui-root-of v)) app-root)
                             (return (%safe-pkg-call :generix.side2-ui "EMBEDDED-CONTROL" v)))))
                       (when (first mounted)
                         (%safe-pkg-call :generix.side2-ui "EMBEDDED-CONTROL" (first mounted)))))
                 (let* ((sess (and (boundp 'session:*active-session*) session:*active-session*))
                        (swin (and sess (%safe-pkg-call :generix.session "SESSION-SIDE2-WIN" sess))))
                   (when (and swin (ignore-errors (win:native-window-live-p swin)))
                     (ignore-errors (win:native-window-app swin)))))))
    (let ((cwd (and mc
                    (let ((ctx (%safe-pkg-call :generix.side2-ui "SIDE2-CURRENT-MARGINALIA-CONTEXT" mc)))
                      (and (listp ctx) (getf ctx :cwd))))))
      (when (and (stringp cwd) (plusp (length cwd)))
        (return-from %active-side2-cwd cwd)))
    ;; Fallback: inspect first live Side2 daemon's active space -> tab -> pane CWD.
    (let* ((daemons (%safe-pkg-call :generix.side2 "SIDE2-DAEMONS"))
           (d (and (listp daemons) (first daemons)))
           (sp (and d (or (%safe-pkg-call :generix.side2 "SIDE2-DAEMON-ACTIVE-SPACE" d)
                          (first (%safe-pkg-call :generix.side2 "SIDE2-DAEMON-SPACES" d)))))
           (tab (and sp (or (%safe-pkg-call :generix.side2 "SIDE2-SPACE-ACTIVE-TAB" sp)
                            (first (%safe-pkg-call :generix.side2 "SIDE2-SPACE-TABS" sp)))))
           (pane (and tab (or (%safe-pkg-call :generix.side2 "SIDE2-TAB-ACTIVE-PANE" tab)
                              (first (%safe-pkg-call :generix.side2 "SIDE2-TAB-PANES" tab)))))
           (pcwd (and pane (%safe-pkg-call :generix.side2 "SIDE2-PANE-CWD" pane)))
           (scwd (and sp (%safe-pkg-call :generix.side2 "SIDE2-SPACE-CWD" sp))))
      (cond
        ((and (stringp pcwd) (plusp (length pcwd))) pcwd)
        ((and (stringp scwd) (plusp (length scwd))) scwd)
        (t nil)))))

(defun %active-glish-cwd (wb-app)
  "Safely query the active glish terminal tab CWD from WB-APP."
  (when *context-glish-cwd-fn*
    (return-from %active-glish-cwd (funcall *context-glish-cwd-fn* wb-app)))
  (when wb-app
    (let* ((tv (%safe-pkg-call :generix.workbench "ACTIVE-TERMINAL-VIEW" wb-app :lisp-shell))
           (cwd (and tv (%safe-pkg-call :generix.terminal "TERMINAL-CWD" tv))))
      (when (and (stringp cwd) (plusp (length cwd)))
        cwd))))

(defun %active-editor-path (wb-app)
  "Safely query the active Editor buffer pathname from WB-APP."
  (when *context-editor-path-fn*
    (return-from %active-editor-path (funcall *context-editor-path-fn* wb-app)))
  (when wb-app
    (let* ((view (%safe-pkg-call :generix.workbench "WORKBENCH-CODE" wb-app))
           (buf (and view (or (ignore-errors (ed:editor-current-buffer view))
                              (%safe-pkg-call :generix.workbench "CODE-BUFFER" view))))
           (bp (and buf (ignore-errors (ed:buffer-pathname buf)))))
      bp)))

(defun %active-workspace-root ()
  "Safely query the active Workbench workspace root."
  (when *context-workspace-root-fn*
    (return-from %active-workspace-root (funcall *context-workspace-root-fn*)))
  (%safe-pkg-call :generix.workbench "WORKBENCH-WORKSPACE-ROOT"))

(defun %resolve-git-root (path)
  (let ((expanded (expand-user-path path)))
    (when (and expanded (%existing-path-p expanded))
      (multiple-value-bind (root) (git-repo-root-for-path expanded)
        (when (and root (plusp (length root)))
          (%normalize-dir-string root))))))

(defun resolve-active-context-repo (&optional wb-app)
  "Resolve the active context's Git repository root in strict priority order:
  1. Active Side2 viewed terminal/pane CWD (:side2)
  2. Active glish terminal tab CWD (:glish)
  3. Active Editor buffer pathname (:editor)
  4. Workbench workspace root (:workspace)
  5. Most recent valid repo from ~/.local/share/generix/git-repos.sexp (:recent)
  6. First valid repo from cached ~/Repos scan at depth <= 2 (:repos)
Returns (VALUES REPO-ROOT SOURCE-KEYWORD) or (VALUES NIL NIL)."
  (let ((s2 (%resolve-git-root (%active-side2-cwd wb-app))))
    (when s2 (return-from resolve-active-context-repo (values s2 :side2))))
  (let ((gl (%resolve-git-root (%active-glish-cwd wb-app))))
    (when gl (return-from resolve-active-context-repo (values gl :glish))))
  (let ((edp (%resolve-git-root (%active-editor-path wb-app))))
    (when edp (return-from resolve-active-context-repo (values edp :editor))))
  (let ((ws (%resolve-git-root (%active-workspace-root))))
    (when ws (return-from resolve-active-context-repo (values ws :workspace))))
  (dolist (r (load-recent-repos))
    (let ((root (%resolve-git-root r)))
      (when root (return-from resolve-active-context-repo (values root :recent)))))
  (dolist (r (scan-repos-directories))
    (let ((root (%resolve-git-root r)))
      (when root (return-from resolve-active-context-repo (values root :repos)))))
  (values nil nil))

(defun discover-known-repo-entries (&optional wb-app current-repo)
  "Aggregate deduplicated (REPO-ROOT . SOURCE-TAG) pairs from active Side2,
glish, Editor, Workbench workspace root, Agent Bus, persisted MRU, and cached
~/Repos scan (depth <= 2). SOURCE-TAG is a crisp ASCII tag such as \"[side2]\",
\"[glish]\", \"[editor]\", \"[workspace]\", \"[recent]\", or \"[repos]\"."
  (let ((seen (make-hash-table :test #'equal))
        (out nil))
    (flet ((add-entry (root tag)
             (let ((norm (%normalize-dir-string root)))
               (when (and norm (plusp (length norm))
                          (not (gethash norm seen))
                          (%existing-dir-p norm))
                 (setf (gethash norm seen) t)
                 (push (cons norm tag) out)))))
      (let ((s2 (%resolve-git-root (%active-side2-cwd wb-app))))
        (when s2 (add-entry s2 "[side2]")))
      (let ((gl (%resolve-git-root (%active-glish-cwd wb-app))))
        (when gl (add-entry gl "[glish]")))
      (let ((edp (%resolve-git-root (%active-editor-path wb-app))))
        (when edp (add-entry edp "[editor]")))
      (let ((ws (%resolve-git-root (%active-workspace-root))))
        (when ws (add-entry ws "[workspace]")))
      (dolist (r (%bus-watched-repos))
        (add-entry r "[bus]"))
      (dolist (r (load-recent-repos))
        (add-entry r "[recent]"))
      (dolist (r (scan-repos-directories))
        (add-entry r "[repos]"))
      (when current-repo
        (add-entry current-repo "[current]")))
    (nreverse out)))

(defun discover-known-repos (&optional wb-app current-repo)
  "Aggregate deduplicated Git repository roots from active Side2, glish, Editor,
Workbench workspace root, Agent Bus watched repos, persisted MRU, and cached
~/Repos scan (depth <= 2)."
  (mapcar #'car (discover-known-repo-entries wb-app current-repo)))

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
