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

  ;;; 4. Git Picker, Bounded ~/Repos Scan, Context Priority, Auto-Follow vs Pinned,
  ;;;    Direct Path Open, Inline Browse Navigator & Empty-State UX
  (with-temp-dir (dir "git-picker-test-")
    (labels ((init-repo (path &optional (file "README.md"))
               (ensure-directories-exist path)
               (git-must path "init" "-b" "main")
               (git-must path "config" "user.name" "Generix Hacker")
               (git-must path "config" "user.email" "hacker@generix.local")
               (git-must path "config" "commit.gpgsign" "false")
               (write-text-file (merge-pathnames file path) "hello\n")
               (git-must path "add" file)
               (git-must path "commit" "-m" "init")
               (string-right-trim "/" (sb-ext:native-namestring (truename path)))))
      (let* ((scan-root (merge-pathnames "Repos/" dir))
             (non-git-dir (merge-pathnames "plain-folder/" dir))
             (r-d1 (init-repo (merge-pathnames "repo-d1/" scan-root)))
             (r-d2 (init-repo (merge-pathnames "org/repo-d2/" scan-root)))
             (r-d3 (init-repo (merge-pathnames "org/sub/repo-d3/" scan-root)))
             (r-hid (init-repo (merge-pathnames ".hidden/repo-hid/" scan-root)))
             (r-nested (init-repo (merge-pathnames "repo-d1/nested-repo/" scan-root)))
             (r-wt-path (merge-pathnames "org/repo-wt/" scan-root))
             (r-side2 (init-repo (merge-pathnames "ctx/side2-repo/" dir)))
             (r-glish (init-repo (merge-pathnames "ctx/glish-repo/" dir)))
             (r-editor (init-repo (merge-pathnames "ctx/editor-repo/" dir) "src/app.lisp"))
             (r-ws (init-repo (merge-pathnames "ctx/ws-repo/" dir)))
             (r-recent (init-repo (merge-pathnames "ctx/recent-repo/" dir)))
             (r-wt nil)
             (*git-repos-store-path* (merge-pathnames "git-repos.sexp" dir))
             (*git-repos-scan-roots* (list scan-root))
             (canvas (make-rgba-canvas 1280 800)))
        (ensure-directories-exist non-git-dir)
        (git-must (merge-pathnames "repo-d1/" scan-root)
                  "worktree" "add" "-b" "feat/wt-scan" (sb-ext:native-namestring r-wt-path))
        (setf r-wt (string-right-trim "/" (sb-ext:native-namestring (truename r-wt-path))))
        (unwind-protect
             (progn
               ;; 4a. expand-user-path
               (let ((home (string-right-trim "/" (sb-ext:native-namestring (user-homedir-pathname)))))
                 (check "expand-user-path expands ~ and ~/ and trims whitespace"
                        (and (string= home (expand-user-path " ~ "))
                             (string= (concatenate 'string home "/Repos/foo")
                                      (expand-user-path "  ~/Repos/foo/  "))
                             (null (expand-user-path "   "))
                             (null (expand-user-path nil)))))

               ;; 4b. Bounded cached ~/Repos scan (depth <= 2, skips hidden & nested, invalidatable)
               (invalidate-repos-scan-cache)
               (let ((scanned (scan-repos-directories)))
                 (check "Bounded ~/Repos scan finds depth 1, depth 2, and worktree repos; skips depth 3, hidden, and nested"
                        (and (member r-d1 scanned :test #'string=)
                             (member r-d2 scanned :test #'string=)
                             (member r-wt scanned :test #'string=)
                             (not (member r-d3 scanned :test #'string=))
                             (not (member r-hid scanned :test #'string=))
                             (not (member r-nested scanned :test #'string=)))))
               (let ((r-late (init-repo (merge-pathnames "repo-late/" scan-root))))
                 (let ((cached (scan-repos-directories)))
                   (invalidate-repos-scan-cache)
                   (let ((fresh (scan-repos-directories)))
                     (check "scan-repos-directories caches results until invalidate-repos-scan-cache"
                            (and (not (member r-late cached :test #'string=))
                                 (member r-late fresh :test #'string=))))))

               ;; 4c. Active context discovery priority (Side2 > glish > editor > workspace > recent > ~/Repos > NIL)
               (record-recent-repo r-recent)
               (let ((cur-side2 r-side2)
                     (cur-glish r-glish)
                     (cur-editor (sb-ext:native-namestring (merge-pathnames "ctx/editor-repo/src/app.lisp" dir)))
                     (cur-ws r-ws)
                     (non-git-str (string-right-trim "/" (sb-ext:native-namestring (truename non-git-dir)))))
                 (let ((generix.git-workbench::*context-side2-cwd-fn* (lambda (wb) (declare (ignore wb)) cur-side2))
                       (generix.git-workbench::*context-glish-cwd-fn* (lambda (wb) (declare (ignore wb)) cur-glish))
                       (generix.git-workbench::*context-editor-path-fn* (lambda (wb) (declare (ignore wb)) cur-editor))
                       (generix.git-workbench::*context-workspace-root-fn* (lambda () cur-ws)))
                   (multiple-value-bind (p1 s1) (resolve-active-context-repo nil)
                     (setf cur-side2 non-git-str)
                     (multiple-value-bind (p2 s2) (resolve-active-context-repo nil)
                       (setf cur-glish nil)
                       (multiple-value-bind (p3 s3) (resolve-active-context-repo nil)
                         (setf cur-editor nil)
                         (multiple-value-bind (p4 s4) (resolve-active-context-repo nil)
                           (setf cur-ws non-git-str)
                           (multiple-value-bind (p5 s5) (resolve-active-context-repo nil)
                             (let ((*git-repos-store-path* (merge-pathnames "empty-recent.sexp" dir)))
                               (multiple-value-bind (p6 s6) (resolve-active-context-repo nil)
                                 (let ((*git-repos-scan-roots* (list non-git-dir)))
                                   (invalidate-repos-scan-cache)
                                   (multiple-value-bind (p7 s7) (resolve-active-context-repo nil)
                                     (check "Context discovery follows strict priority: side2 > glish > editor > workspace > recent > repos > nil"
                                            (and (string= p1 r-side2) (eq s1 :side2)
                                                 (string= p2 r-glish) (eq s2 :glish)
                                                 (string= p3 r-editor) (eq s3 :editor)
                                                 (string= p4 r-ws) (eq s4 :workspace)
                                                 (string= p5 r-recent) (eq s5 :recent)
                                                 (stringp p6) (eq s6 :repos)
                                                 (null p7) (null s7))))))))))))
                   ;; Tagged candidate discovery
                   (setf cur-side2 r-side2
                         cur-glish r-glish
                         cur-editor (sb-ext:native-namestring (merge-pathnames "ctx/editor-repo/src/app.lisp" dir))
                         cur-ws r-ws)
                   (invalidate-repos-scan-cache)
                   (let ((entries (discover-known-repo-entries nil nil)))
                     (check "discover-known-repo-entries tags side2, glish, editor, workspace, recent, and repos candidates"
                            (and (string= "[side2]" (cdr (assoc r-side2 entries :test #'string=)))
                                 (string= "[glish]" (cdr (assoc r-glish entries :test #'string=)))
                                 (string= "[editor]" (cdr (assoc r-editor entries :test #'string=)))
                                 (string= "[workspace]" (cdr (assoc r-ws entries :test #'string=)))
                                 (string= "[recent]" (cdr (assoc r-recent entries :test #'string=)))
                                 (string= "[repos]" (cdr (assoc r-d1 entries :test #'string=))))))))

               ;; 4d. Empty-state messaging, R/REPO focus, direct path open (valid + invalid),
               ;;     inline BROWSE folder navigator, and 0 B render gate with switcher open
               (let* ((non-git-str (string-right-trim "/" (sb-ext:native-namestring (truename non-git-dir))))
                      (*git-repos-store-path* (merge-pathnames "picker-empty-recent.sexp" dir))
                      (*git-repos-scan-roots* (list non-git-dir))
                      (generix.git-workbench::*context-side2-cwd-fn* (lambda (wb) (declare (ignore wb)) nil))
                      (generix.git-workbench::*context-glish-cwd-fn* (lambda (wb) (declare (ignore wb)) nil))
                      (generix.git-workbench::*context-editor-path-fn* (lambda (wb) (declare (ignore wb)) nil))
                      (generix.git-workbench::*context-workspace-root-fn* (lambda () non-git-str)))
                 (invalidate-repos-scan-cache)
                 (let* ((view (make-git-workbench-view :repo-path nil :sync-p t))
                        (root (make-instance 'ui-root :children (list view))))
                   (ensure-fonts-loaded)
                   (ui-measure root 1280 800)
                   (ui-layout root 0 0 1280 800)
                   (ui-focus root view)

                   (check "Empty state shows REPO: (none) and clear status + diff empty message"
                          (and (null (git-view-repo-root view))
                               (not (git-view-pinned-p view))
                               (string= "REPO: (none)" (ui-label-text (generix.git-workbench::%gv-repo-btn view)))
                               (string= "AUTO" (ui-label-text (generix.git-workbench::%gv-pin-btn view)))
                               (string= "No Git repository selected. Press R or click REPO to open or browse a repo."
                                        (ui-label-text (generix.git-workbench::%gv-status-label view)))
                               (string= "No Git repository selected. Press R or click REPO to open or browse a repo."
                                        (diff-view-empty-text (git-view-diff-widget view)))))

                   ;; Press R -> opens switcher and focuses path input; Esc closes and refocuses view
                   (ui-handle-key view 0 #x52 0 1)
                   (let ((opened-and-focused
                           (and (git-view-repo-switcher-open-p view)
                                (eq (ui-focused-node root) (generix.git-workbench::%gv-repo-path-input view)))))
                     (ui-handle-key view 0 #xff1b 0 1)
                     (check "Pressing R opens Repo Switcher and focuses path input; Esc closes and restores focus"
                            (and opened-and-focused
                                 (not (git-view-repo-switcher-open-p view))
                                 (eq (ui-focused-node root) view))))

                   ;; Direct path open: invalid (missing + non-git) shows inline feedback; valid pins & opens
                   (git-view-open-repo-switcher view)
                   (let ((res-missing (git-view-open-path view "/tmp/generix-nonexistent-repo-999999" :sync-p t))
                         (fb-missing (ui-label-text (generix.git-workbench::%gv-repo-feedback-lbl view)))
                         (vis-missing (ui-visible-p (generix.git-workbench::%gv-repo-feedback-lbl view))))
                     (let ((res-nongit (git-view-open-path view non-git-str :sync-p t))
                           (fb-nongit (ui-label-text (generix.git-workbench::%gv-repo-feedback-lbl view))))
                       (check "Invalid paths (missing or non-Git) show clear inline feedback without closing switcher"
                              (and (null res-missing) vis-missing (search "does not exist" fb-missing)
                                   (null res-nongit) (search "Not inside a Git repository" fb-nongit)
                                   (git-view-repo-switcher-open-p view)))))

                   ;; Valid path typed into input and submitted via Enter key
                   (let ((inp (generix.git-workbench::%gv-repo-path-input view)))
                     (setf (ui-value inp) (sb-ext:native-namestring (merge-pathnames "ctx/editor-repo/src/" dir)))
                     (ui-handle-key inp 0 #xff0d 0 1) ; Enter
                     (drain-view-until-idle view)
                     (check "Submitting a valid nested path via Enter resolves repo root, pins view, and closes switcher"
                            (and (string= r-editor (git-view-repo-root view))
                                 (git-view-pinned-p view)
                                 (string= "PINNED" (ui-label-text (generix.git-workbench::%gv-pin-btn view)))
                                 (not (git-view-repo-switcher-open-p view)))))

                   ;; Inline BROWSE folder navigator: badges [git], parent .., and SELECT HERE
                   (git-view-open-repo-switcher view)
                   (check "AUTO / UNPIN button is visible in switcher when pinned"
                          (ui-visible-p (generix.git-workbench::%gv-switcher-unpin-btn view)))
                   (multiple-value-bind (bdir brows) (git-view-browse-dir view scan-root)
                     (let ((d1-row (find "repo-d1/" brows :key #'third :test #'string=))
                           (org-row (find "org/" brows :key #'third :test #'string=))
                           (hid-row (find ".hidden/" brows :key #'third :test #'string=)))
                       ;; Descend into org/, then Backspace up to scan-root, then into repo-d1/
                       (git-view-browse-dir view (second (first org-row)))
                       (let ((in-org (generix.git-workbench::%gv-browse-dir view)))
                         (ui-handle-key (generix.git-workbench::%gv-browse-tbl view) 0 #xff08 0 1) ; Backspace -> ..
                         (let ((back-up (generix.git-workbench::%gv-browse-dir view)))
                           ;; 0 B steady-state render gate with switcher + browse open!
                           (let ((th (find-theme :motif-crimson)))
                             (ui-measure root 1280 800)
                             (ui-layout root 0 0 1280 800)
                             (dotimes (i 8) (ui-render root canvas th root))
                             (sb-ext:gc :full t)
                             (sb-impl::run-pending-finalizers)
                             (sb-ext:gc :full t)
                             (let ((b0 (sb-ext:get-bytes-consed)))
                               (dotimes (i 4096) (ui-render root canvas th root))
                               (let ((sw-delta (- (sb-ext:get-bytes-consed) b0)))
                                 (check (format nil "4,096 steady-state renders with Repo Switcher + Browse open allocate 0 B (got ~D B)" sw-delta)
                                        (zerop sw-delta)))))
                           ;; Navigate into repo-d1 and SELECT HERE
                           (git-view-browse-dir view r-d1)
                           (let ((lbl-has-git (search "[git]" (ui-label-text (generix.git-workbench::%gv-browse-path-lbl view)))))
                             (generix.git-workbench::%gv-browse-select-here view :sync-p t)
                             (check "BROWSE lists [git] badges, excludes hidden dirs, navigates into/up, and SELECT HERE opens & pins repo"
                                    (and (string= bdir (string-right-trim "/" (sb-ext:native-namestring (truename scan-root))))
                                         d1-row (string= "[git]" (second d1-row))
                                         org-row (string= "dir" (second org-row))
                                         (null hid-row)
                                         (search "/org" in-org)
                                         (string= back-up bdir)
                                         lbl-has-git
                                         (string= r-d1 (git-view-repo-root view))
                                         (git-view-pinned-p view)
                                         (not (git-view-repo-switcher-open-p view)))))))))))

               ;; 4e. Auto-follow vs Pinned behavior in %enter-git-workbench-mode + git-view-unpin
               (let* ((fake-app (gensym "WB-APP-"))
                      (active-ctx r-side2)
                      (*git-repos-store-path* (merge-pathnames "autofollow-recent.sexp" dir))
                      (*git-repos-scan-roots* (list non-git-dir))
                      (generix.git-workbench::*context-side2-cwd-fn* (lambda (wb) (declare (ignore wb)) active-ctx))
                      (generix.git-workbench::*context-glish-cwd-fn* (lambda (wb) (declare (ignore wb)) nil))
                      (generix.git-workbench::*context-editor-path-fn* (lambda (wb) (declare (ignore wb)) nil))
                      (generix.git-workbench::*context-workspace-root-fn* (lambda () nil)))
                 (unwind-protect
                      (let* ((host (generix.git-workbench::%build-git-workbench-body fake-app))
                             (root (make-instance 'ui-root :children (list host))))
                        (declare (ignore root))
                        ;; First enter: auto-follows r-side2 without pinning
                        (generix.git-workbench::%enter-git-workbench-mode fake-app)
                        (let ((view (generix.git-workbench::%git-host-view host)))
                          (drain-view-until-idle view)
                          (let ((step1-ok (and (string= r-side2 (git-view-repo-root view))
                                               (not (git-view-pinned-p view)))))
                            ;; Active context changes to r-glish -> re-entering auto-follows r-glish!
                            (setf active-ctx r-glish)
                            (generix.git-workbench::%enter-git-workbench-mode fake-app)
                            (drain-view-until-idle view)
                            (let ((step2-ok (and (string= r-glish (git-view-repo-root view))
                                                 (not (git-view-pinned-p view)))))
                              ;; Explicitly pick r-editor -> pins view
                              (git-view-open-path view r-editor :sync-p t)
                              ;; Context changes back to r-side2 -> stays pinned on r-editor!
                              (setf active-ctx r-side2)
                              (generix.git-workbench::%enter-git-workbench-mode fake-app)
                              (drain-view-until-idle view)
                              (let ((step3-ok (and (string= r-editor (git-view-repo-root view))
                                                   (git-view-pinned-p view))))
                                ;; Unpin -> immediately resolves & switches to active context (r-side2)
                                (git-view-unpin view :sync-p t)
                                (let ((step4-ok (and (string= r-side2 (git-view-repo-root view))
                                                     (not (git-view-pinned-p view))
                                                     (string= "AUTO" (ui-label-text (generix.git-workbench::%gv-pin-btn view))))))
                                  (check "Auto-follow switches on mode enter when unpinned, holds when pinned, and unpin resolves active repo"
                                         (and step1-ok step2-ok step3-ok step4-ok))))))))
                   (remhash fake-app generix.git-workbench::*wb-git-hosts*))))
          (ignore-errors (git-must (merge-pathnames "repo-d1/" scan-root)
                                   "worktree" "remove" "--force" (sb-ext:native-namestring r-wt-path)))
          (invalidate-repos-scan-cache)
          (destroy-rgba-canvas canvas)))))

  ;;; 5. Exported docstring audit for generix.git-workbench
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
