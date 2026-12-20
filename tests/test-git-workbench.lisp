;;;; HOME=$(mktemp -d) sbcl --noinform --non-interactive --load tests/test-git-workbench.lisp
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix/git-workbench)
(asdf:load-system :generix/agent-bus)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.git-workbench-test
  (:use #:cl #:generix.protocol #:generix.theme #:generix.canvas #:generix.ui
        #:generix.git #:generix.git-workbench #:generix.test-helpers))
(in-package #:generix.git-workbench-test)

(defmacro check (name form) `(run-check ,name ,form))

(defun write-text-file (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out)))

(defun git-must (dir &rest args)
  (multiple-value-bind (out err code) (git-run dir args)
    (unless (zerop code)
      (error "git ~{~A~^ ~} failed (~D): ~A" args code err))
    out))

(defun canvas-to-rgba-octets (canvas)
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (sap (canvas-sap canvas))
         (n (* 4 w h))
         (out (make-array n :element-type '(unsigned-byte 8))))
    (loop for off from 0 below n by 4 do
      (setf (aref out (+ off 0)) (sb-sys:sap-ref-8 sap (+ off 2))
            (aref out (+ off 1)) (sb-sys:sap-ref-8 sap (+ off 1))
            (aref out (+ off 2)) (sb-sys:sap-ref-8 sap (+ off 0))
            (aref out (+ off 3)) 255))
    out))

(defun drain-view-until-idle (view &optional (timeout-sec 3.0))
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout-sec internal-time-units-per-second)))))
    (loop
      (git-view-poll view)
      (when (and (zerop (generix.git-workbench::%gv-busy-count view))
                 (null (generix.async:channel-drain (generix.git-workbench::%gv-inbox view))))
        (return t))
      (when (>= (get-internal-real-time) deadline)
        (return nil))
      (sleep 0.01))))

(with-checks ("generix/git-workbench Phase 1")

  ;;; 1. Workbench :git mode & standalone application registration
  (let ((mode (generix.workbench:find-workbench-mode :git))
        (app-desc (find-application 'git-workbench))
        (km (find-keymap :global-wm)))
    (check ":git Workbench mode registered at order 15 with Ctrl+Alt+G"
           (and mode
                (= 15 (generix.workbench:extension-order mode))
                (string= "Ctrl+Alt+G" (generix.workbench::extension-key-chord mode))
                (string= "Git" (generix.workbench:extension-label mode))))
    (check "Standalone git-workbench application registered"
           (not (null app-desc)))
    (check "Super+g bound on :global-wm to open-git-workbench-cmd"
           (and km (eq 'generix.git-workbench::open-git-workbench-cmd
                       (lookup-key km #x40 #x67)))))

  ;;; 2. Auth error classification
  (check "git-auth-error-p identifies SSH and HTTPS auth failures"
         (and (git-auth-error-p "Permission denied (publickey).")
              (git-auth-error-p "fatal: could not read Username for 'https://github.com': terminal prompts disabled")
              (not (git-auth-error-p "nothing to commit, working tree clean"))))

  ;;; 3. Full interactive workflow on a real temporary Git repository
  (with-temp-dir (dir "git-wb-test-" :in "build/")
    (let* ((repo-dir (merge-pathnames "demo-repo/" dir))
           (wt-dir (merge-pathnames "demo-repo-wt-ui/" dir))
           (*git-repos-store-path* (merge-pathnames "git-repos.sexp" dir))
           (canvas (make-rgba-canvas 1280 800)))
      (ensure-directories-exist repo-dir)
      (git-must repo-dir "init" "-b" "main")
      (git-must repo-dir "config" "user.name" "Generix Hacker")
      (git-must repo-dir "config" "user.email" "hacker@generix.local")
      (git-must repo-dir "config" "commit.gpgsign" "false")

      ;; Initial commit
      (write-text-file (merge-pathnames "core.lisp" repo-dir)
                       (format nil "(in-package #:demo)~%~%(defun render-frame (theme)~%  (let ((bg #x1A2128FF)~%        (fg #xE3E8F2FF))~%    (list bg fg theme)))~%"))
      (git-must repo-dir "add" "core.lisp")
      (git-must repo-dir "commit" "-m" "Initial core renderer")

      ;; Create dirty modified file + untracked file + linked worktree
      (write-text-file (merge-pathnames "core.lisp" repo-dir)
                       (format nil "(in-package #:demo)~%~%(defun render-frame (theme)~%  (let ((bg #x16222AFF)~%        (fg #xF0F4FAFF)~%        (accent #x7ED0E6FF))~%    (list bg fg accent theme)))~%"))
      (write-text-file (merge-pathnames "new-feature.lisp" repo-dir)
                       (format nil "(in-package #:demo)~%~%(defun hello-git ()~%  \"Hello from Git Workbench\")~%"))

      ;; Create linked worktree using git-add-worktree
      (multiple-value-bind (ok msg) (git-add-worktree repo-dir wt-dir "feat/ui")
        (check "git-add-worktree creates linked worktree on feat/ui"
               (and ok (stringp msg) (uiop:directory-exists-p wt-dir))))

      ;; Build shared ui-git-workbench widget synchronously
      (let* ((view (make-git-workbench-view :repo-path repo-dir :sync-p t))
             (root (make-instance 'ui-root :children (list view))))
        (unwind-protect
             (progn
               (ensure-fonts-loaded)
               (ui-measure root 1280 800)
               (ui-layout root 0 0 1280 800)
               (ui-focus root view)

               ;; Snapshot checks
               (check "ui-git-workbench loads repo, files, worktrees, and rail badge"
                      (and (stringp (git-view-repo-root view))
                           (= 2 (length (generix.git-workbench::%gv-files view)))
                           (= 2 (length (generix.git-workbench::%gv-worktrees view)))
                           (string= "2M" (git-view-rail-badge view))))

               ;; Multi-repo MRU persistence
               (check "record-recent-repo persists repo root safely to *git-repos-store-path*"
                      (member (git-view-repo-root view) (load-recent-repos) :test #'string=))

               ;; Panel switching via keys 1..5
               (ui-handle-key view 0 #x31 0 1) ; 1 -> :worktrees
               (let ((p1 (git-view-active-panel view))
                     (mini-hidden (not (ui-visible-p (generix.git-workbench::%gv-mini-wt-strip view)))))
                 (ui-handle-key view 0 #x34 0 1) ; 4 -> :log
                 (let ((p4 (git-view-active-panel view)))
                   (ui-handle-key view 0 #x32 0 1) ; 2 -> :files
                   (let ((p2 (git-view-active-panel view))
                         (mini-shown (ui-visible-p (generix.git-workbench::%gv-mini-wt-strip view))))
                     (check "Keys 1..5 switch navigator panels and toggle pinned mini worktree bar"
                            (and (eq p1 :worktrees) mini-hidden
                                 (eq p4 :log)
                                 (eq p2 :files) mini-shown)))))
               (drain-view-until-idle view)

               ;; Untracked file preview generates synthetic highlighted diff
               (let ((untracked (find-if #'git-file-untracked-p (generix.git-workbench::%gv-files view))))
                 (generix.git-workbench::%gv-request-file-preview view untracked :sync-p t)
                 (ui-render root canvas (find-theme :motif-crimson) root)
                 (check "Untracked file renders synthetic syntax-highlighted diff in ui-diff-view"
                        (> (diff-view-row-count (git-view-diff-widget view)) 4)))

               ;; Switch preview back to core.lisp for dark-mode visual screenshot
               (let ((mod (find "core.lisp" (generix.git-workbench::%gv-files view)
                                :key #'git-file-path :test #'string=)))
                 (generix.git-workbench::%gv-request-file-preview view mod :sync-p t))

               ;; Register an active :working agent in agent-bus for THIS worktree!
               (generix.agent-bus:bus-register-agent "test-atlas"
                                                     :name "Atlas"
                                                     :harness :claude
                                                     :state :working
                                                     :worktree (git-view-repo-root view)
                                                     :branch "main")
               (git-view-refresh view :sync-p t)
               (check "Passive Agent-Bus lookup sets default read-only mode on agent-owned worktree"
                      (and (git-view-read-only-agent-p view)
                           (string= "Atlas" (git-view-agent-owner view))
                           (ui-visible-p (generix.git-workbench::%gv-agent-badge view))))

               ;; Capture dark-mode visual screenshot (Motif Crimson, showing Agent Read-Only pill + diff!)
               (let ((dark-th (find-theme :motif-crimson)))
                 (ui-measure root 1280 800)
                 (ui-layout root 0 0 1280 800)
                 (canvas-clear canvas (theme-backdrop-base dark-th))
                 (ui-render root canvas dark-th root)
                 (write-rgba-png (merge-pathnames "../build/git-workbench-dark-demo.png" *load-truename*)
                                 (canvas-to-rgba-octets canvas) 1280 800))

               ;; Attempt mutation while agent is working -> MUST be blocked & open Tier-2 confirm banner!
               (ui-handle-key view 0 #x61 0 1) ; `a` stage all
               (let ((banner (generix.git-workbench::%gv-confirm-banner view)))
                 (check "Mutation on agent-owned worktree is blocked and prompts for OVERRIDE"
                        (and (ui-visible-p banner)
                             (git-view-read-only-agent-p view)
                             (not (some #'git-file-staged-p (generix.git-workbench::%gv-files view)))))
                 ;; Wrong text keeps it locked
                 (setf (ui-value (banner-input banner)) "nope")
                 (generix.ui::banner-trigger-confirm banner)
                 (check "Wrong confirmation text keeps worktree read-only"
                        (git-view-read-only-agent-p view))
                 ;; Typing OVERRIDE unlocks and stages all
                 (ui-handle-key view 0 #x61 0 1)
                 (setf (ui-value (banner-input banner)) "OVERRIDE")
                 (generix.ui::banner-trigger-confirm banner)
                 (drain-view-until-idle view)
                 (check "Typing OVERRIDE unlocks mutations and completes stage-all"
                        (and (not (git-view-read-only-agent-p view))
                             (every #'git-file-staged-p (generix.git-workbench::%gv-files view)))))

               ;; Clean up test agent registration
               (generix.agent-bus:bus-unregister-agent "test-atlas")
               (git-view-refresh view :sync-p t)

               ;; Inline multi-line Evil commit editor (`C`) + light theme visual capture!
               (ui-handle-key view 0 #x43 0 1) ; C -> open inline commit editor
               (check "Pressing C opens inline Evil commit editor above staged diff"
                      (and (git-view-commit-editor-open-p view)
                           (ui-visible-p (generix.git-workbench::%gv-commit-box view))))
               (let ((buf (generix.editor:editor-view-buffer
                           (generix.git-workbench::%gv-commit-editor view))))
                 (generix.editor:buffer-insert-text
                  buf (format nil "feat: add accent token to render-frame~%~%Verified in Git Workbench Phase 1.")))

               ;; Capture light-mode screenshot (Chroma Lithograph Warm Stone with inline commit editor!)
               (let ((light-th (or (find-theme :litho-stone) (find-theme :motif-parchment))))
                 (ui-measure root 1280 800)
                 (ui-layout root 0 0 1280 800)
                 (canvas-clear canvas (theme-backdrop-base light-th))
                 (ui-render root canvas light-th root)
                 (write-rgba-png (merge-pathnames "../build/git-workbench-light-demo.png" *load-truename*)
                                 (canvas-to-rgba-octets canvas) 1280 800))

               ;; Submit commit from inline editor
               (generix.git-workbench::%gv-submit-commit-editor view)
               (drain-view-until-idle view)
               (check "Submitting inline commit editor creates commit and clears working tree"
                      (and (not (git-view-commit-editor-open-p view))
                           (null (generix.git-workbench::%gv-files view))
                           (null (git-view-rail-badge view))
                           (= 2 (length (generix.git-workbench::%gv-commits view)))
                           (string= "feat: add accent token to render-frame"
                                    (git-commit-subject (first (generix.git-workbench::%gv-commits view))))))

               ;; Branch create/checkout/delete + Stash push/pop
               (multiple-value-bind (ok) (git-create-branch repo-dir "feat/topic")
                 (check "git-create-branch creates and checks out feat/topic" ok))
               (multiple-value-bind (ok) (git-checkout-branch repo-dir "main")
                 (check "git-checkout-branch switches back to main" ok))
               (multiple-value-bind (ok) (git-delete-branch repo-dir "feat/topic")
                 (check "git-delete-branch deletes merged branch" ok))

               ;; Strict 0 B steady-state idle gates (4,096 polls + 4,096 badge reads + 4,096 renders!)
               (let ((th (find-theme :motif-crimson)))
                 (ui-measure root 1280 800)
                 (ui-layout root 0 0 1280 800)
                 (dotimes (i 8) (ui-render root canvas th root))
                 (sb-ext:gc :full t)
                 (sb-impl::run-pending-finalizers)
                 (sb-ext:gc :full t)
                 (let ((b0 (sb-ext:get-bytes-consed)))
                   (dotimes (i 4096)
                     (git-view-poll view)
                     (git-view-rail-badge view))
                   (let ((poll-delta (- (sb-ext:get-bytes-consed) b0)))
                     (check (format nil "4,096 idle git-view-poll + rail-badge calls allocate 0 B (got ~D B)" poll-delta)
                            (zerop poll-delta))))
                 (sb-ext:gc :full t)
                 (let ((b0 (sb-ext:get-bytes-consed)))
                   (dotimes (i 4096)
                     (ui-render root canvas th root))
                   (let ((render-delta (- (sb-ext:get-bytes-consed) b0)))
                     (check (format nil "4,096 steady-state ui-git-workbench renders allocate 0 B (got ~D B)" render-delta)
                            (zerop render-delta))))))
          (ignore-errors (generix.agent-bus:bus-unregister-agent "test-atlas"))
          (ignore-errors (git-must repo-dir "worktree" "remove" "--force" (sb-ext:native-namestring wt-dir)))
          (destroy-rgba-canvas canvas)))))

  ;;; 4. Exported docstring audit for generix.git-workbench
  (let ((missing nil)
        (pkg (find-package :generix.git-workbench)))
    (do-external-symbols (sym pkg)
      (let ((doc (or (and (fboundp sym) (documentation sym 'function))
                     (and (find-class sym nil) (documentation (find-class sym) t))
                     (let ((a (find-application sym)))
                       (and a (application-documentation a)))
                     (documentation sym 'variable)
                     (documentation sym 'type))))
        (unless (and doc (plusp (length doc)))
          (push (symbol-name sym) missing))))
    (check (format nil "All exported generix.git-workbench symbols have docstrings (missing: ~S)" missing)
           (null missing))))
