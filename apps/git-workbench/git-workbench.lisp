;;;; Dual-hosted Interactive Git & Diff Workbench:
;;;;   1. Super-Workbench :GIT mode (order 15, right below Editor; Ctrl+Alt+G,
;;;;      lazy host mount, cached 0-B rail badge, DETACH button).
;;;;   2. Standalone `git-workbench` application (Super+G / Meta-Run / DETACH)
;;;;      wrapping the exact same UI-GIT-WORKBENCH widget.

(in-package #:generix.git-workbench)

;;; ---------------------------------------------------------------------------
;;; 1. Standalone Application (`git-workbench-app`)
;;; ---------------------------------------------------------------------------

(defvar *standalone-git-window* nil)
(defvar *initial-git-repo* nil)
(defvar *active-standalone-apps* nil)

(defclass git-workbench-app (ui-window-app)
  ((view :accessor git-app-view
         :documentation "Shared UI-GIT-WORKBENCH widget hosted by this standalone window.")
   (closed-p :initform nil :accessor %git-app-closed-p))
  (:default-initargs :title "Generix Git Workbench")
  (:documentation "Standalone window hosting Generix's Interactive Git & Diff Workbench."))

(defmethod initialize-instance :after ((app git-workbench-app) &key repo-path (auto-refresh-p t) sync-p)
  (let* ((target (or repo-path *initial-git-repo*))
         (view (make-git-workbench-view :repo-path target
                                        :auto-refresh-p auto-refresh-p
                                        :sync-p sync-p)))
    (setf (git-app-view app) view)
    (ui-rebuild-children (ui-app-root app) (list view))
    (ui-focus (ui-app-root app) view)
    (pushnew app *active-standalone-apps*)
    (session:register-session-poller :git-workbench '%poll-standalone-git-apps)))

(defmethod win:app-window-closing :after ((app git-workbench-app) window)
  (setf (%git-app-closed-p app) t
        *active-standalone-apps* (remove app *active-standalone-apps*))
  (when (eq window *standalone-git-window*)
    (setf *standalone-git-window* nil)))

(defun %poll-standalone-git-apps ()
  "Session poller draining async Git channels for open standalone Git Workbench windows (0 B when idle)."
  (let ((changed nil))
    (dolist (app *active-standalone-apps*)
      (unless (%git-app-closed-p app)
        (when (git-view-poll (git-app-view app))
          (setf changed t))))
    changed))

(define-application git-workbench
    (:title "Git Workbench" :default-activity :dev)
  "Interactive LazyGit x Magit Git & Diff Workbench with worktree awareness and Lisp presentations."
  (make-instance 'git-workbench-app))

(defun open-git-workbench (&key repo-path)
  "Open or focus the standalone Generix Git Workbench window, optionally targeting REPO-PATH."
  (unless (and (boundp 'session:*active-session*) session:*active-session*)
    (return-from open-git-workbench nil))
  (let* ((*initial-git-repo* repo-path)
         (nw (session:open-session-tool 'git-workbench :existing *standalone-git-window*)))
    (when (win:native-window-live-p nw)
      (setf *standalone-git-window* nw)
      (let* ((app (win:native-window-app nw))
             (view (and (typep app 'git-workbench-app) (git-app-view app))))
        (when (and view repo-path)
          (git-view-set-repo view repo-path)))
      nw)))

(define-command open-git-workbench-cmd ((target presentation-object))
    (:keybinding "Super+g")
  "Open or focus the standalone Interactive Git & Diff Workbench."
  (let ((path (cond
                ((typep target 'git-repo) (git-repo-root target))
                ((typep target 'git-worktree) (git-wt-path target))
                ((typep target 'pathname) (sb-ext:native-namestring target))
                ((stringp target) target)
                (t nil))))
    (open-git-workbench :repo-path path)))

;;; ---------------------------------------------------------------------------
;;; 2. Super-Workbench `:git` Mode (Lazy Host + DETACH + 0-B Rail Badge)
;;; ---------------------------------------------------------------------------

(defvar *wb-git-hosts* (make-hash-table :test #'eq :weakness :key)
  "Weak map WORKBENCH-APP -> GIT-WORKBENCH-HOST.")

(defclass git-workbench-host (ui-vstack)
  ((wb-app :initarg :wb-app :reader %git-host-wb-app)
   (view :initform nil :accessor %git-host-view))
  (:default-initargs :id :git-workbench-host :weight 1 :gap 0 :padding 0)
  (:documentation "Lightweight lazy host container for Super-Workbench :GIT mode.
Defers constructing UI-GIT-WORKBENCH until :GIT is entered or laid out."))

(defun %git-host-detach (host)
  (let* ((v (%git-host-view host))
         (root (and v (git-view-repo-root v))))
    (open-git-workbench :repo-path root)))

(defun %ensure-git-host-mounted (host &key (auto-refresh-p t) sync-p)
  (when host
    (or (%git-host-view host)
        (let* ((app (%git-host-wb-app host))
               (initial (resolve-active-context-repo app))
               (v (make-git-workbench-view :repo-path initial
                                           :wb-app app
                                           :on-detach (lambda () (%git-host-detach host))
                                           :auto-refresh-p auto-refresh-p
                                           :sync-p sync-p)))
          (setf (%git-host-view host) v)
          (ui-attach host v)
          v))))

(defmethod ui-layout :before ((host git-workbench-host) x y w h)
  (declare (ignore x y w h))
  (%ensure-git-host-mounted host :auto-refresh-p nil))

(defun %build-git-workbench-header (app)
  (ui-row :padding 4 :gap 8
    (ui-lbl "Interactive Git & Diff Workbench" :font :ui-bold :weight 1)
    (ui-btn "DETACH"
            (lambda ()
              (let ((host (gethash app *wb-git-hosts*)))
                (if host (%git-host-detach host) (open-git-workbench))))
            :id :git-wb-detach
            :hint "Open Git Workbench in its own standalone window (Super+G)")))

(defun %build-git-workbench-body (app)
  (let ((host (make-instance 'git-workbench-host :wb-app app)))
    (setf (gethash app *wb-git-hosts*) host)
    host))

(defun %enter-git-workbench-mode (app)
  (let* ((host (gethash app *wb-git-hosts*))
         (view (and host (%ensure-git-host-mounted host :auto-refresh-p nil))))
    (when view
      (let* ((cur (git-view-repo-root view))
             (active (unless (git-view-pinned-p view)
                       (resolve-active-context-repo app))))
        (cond
          ((and (not (git-view-pinned-p view))
                active
                (not (and cur (string= cur active))))
           (git-view-set-repo view active))
          ((git-view-repo-root view)
           (git-view-refresh view))
          (t
           (%gv-apply-empty-state view))))
      (let ((r (ui-root-of view)))
        (when r (ui-focus r view)))))
  nil)

(defun %git-workbench-badge-cb (app)
  "Return cached rail badge string or NIL with strictly 0 B allocation."
  (let* ((host (gethash app *wb-git-hosts*))
         (view (and host (%git-host-view host))))
    (and view (git-view-rail-badge view))))

(defun %git-workbench-poll-cb (app)
  "Drain async Git Workbench results for APP with strictly 0 B allocation when idle."
  (let* ((host (gethash app *wb-git-hosts*))
         (view (and host (%git-host-view host))))
    (when view
      (git-view-poll view)))
  nil)

(define-command open-workbench-git ((target presentation-object)) ()
  "Open the Interactive Git & Diff Workbench mode inside Super-Workbench."
  (generix.workbench::open-mode target :git))

(wb:define-workbench-mode :git
  :label "Git"
  :order 15
  :key-chord "Ctrl+Alt+G"
  :icon :epoch
  :badge-fn #'%git-workbench-badge-cb
  :description "Ctrl+Alt+G · LazyGit x Magit Interactive Git & Diff Workbench"
  :header-builder #'%build-git-workbench-header
  :body-builder   #'%build-git-workbench-body
  :on-enter       #'%enter-git-workbench-mode
  :poll-fn        #'%git-workbench-poll-cb)

;; Register Super+g on :global-wm only if unbound so user overrides stay intact.
(eval-when (:load-toplevel :execute)
  (let ((km (find-keymap :global-wm)))
    (when (and km (null (lookup-key km #x40 #x67)))
      (bind-key km #x40 #x67 'open-git-workbench-cmd nil))))
