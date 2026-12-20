;;;; HOME=$(mktemp -d) sbcl --noinform --non-interactive --load tests/test-git-phase2.lisp
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix/git-workbench)
(asdf:load-system :generix/agent-bus)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.git-phase2-test
  (:use #:cl #:generix.protocol #:generix.theme #:generix.canvas #:generix.ui
        #:generix.git #:generix.git-workbench #:generix.test-helpers))
(in-package #:generix.git-phase2-test)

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

(defun drain-view-until-idle (view &optional (timeout-sec 4.0))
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

(with-checks ("generix/git-workbench Phase 2")

  ;;; 1. Reusable ui-transient-bar unit test + 0 B render gate
  (let* ((dispatched nil)
         (bar (make-instance 'ui-transient-bar :id :tb))
         (root (make-instance 'ui-root :children (list (ui-col :padding 4 bar))))
         (canvas (make-rgba-canvas 900 200)))
    (unwind-protect
         (progn
           (ensure-fonts-loaded)
           (transient-open bar "Push Test"
                           (list (list :key "-u" :flag "--set-upstream" :label "Upstream")
                                 (list :key "-f" :flag "--force-with-lease" :label "Force" :danger-p t))
                           (list (list :key "p" :label "Push"
                                       :fn (lambda (flags) (setf dispatched flags)))))
           (ui-measure root 900 200)
           (ui-layout root 0 0 900 200)
           (check "transient-open shows bar with empty default flags"
                  (and (transient-open-p bar) (null (transient-active-flags bar))))
           ;; Press `-` then `f` to toggle --force-with-lease
           (ui-handle-key bar 0 #x2d 0 1) ; -
           (ui-handle-key bar 0 #x66 0 1) ; f
           (check "Pressing -f toggles --force-with-lease flag ON"
                  (equal '("--force-with-lease") (transient-active-flags bar)))
           ;; 0 B steady-state render gate while open
           (let ((th (find-theme :motif-crimson)))
             (dotimes (i 8) (ui-render root canvas th root))
             (sb-ext:gc :full t)
             (sb-impl::run-pending-finalizers)
             (sb-ext:gc :full t)
             (let ((b0 (sb-ext:get-bytes-consed)))
               (dotimes (i 4096) (ui-render root canvas th root))
               (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                 (check (format nil "Open ui-transient-bar allocates 0 B over 4,096 renders (got ~D B)" delta)
                        (zerop delta)))))
           ;; Press `p` -> invokes action with active flags and closes bar
           (ui-handle-key bar 0 #x70 0 1) ; p
           (check "Action key dispatches active flags and closes transient bar"
                  (and (not (transient-open-p bar))
                       (equal '("--force-with-lease") dispatched))))
      (destroy-rgba-canvas canvas)))

  ;;; 2. Side-by-Side ui-diff-view + auto-fallback + 0 B render gate
  (let* ((sample (concatenate 'string
                   "diff --git a/lisp/demo.lisp b/lisp/demo.lisp" (string #\Newline)
                   "--- a/lisp/demo.lisp" (string #\Newline)
                   "+++ b/lisp/demo.lisp" (string #\Newline)
                   "@@ -1,5 +1,6 @@ (defun paint)" (string #\Newline)
                   " (defun paint (canvas theme)" (string #\Newline)
                   "-  (let ((bg #x1A2128FF)" (string #\Newline)
                   "-        (fg #xE3E8F2FF))" (string #\Newline)
                   "+  (let ((bg (theme-well-base theme))" (string #\Newline)
                   "+        (fg (theme-well-fg theme))" (string #\Newline)
                   "+        (hi (theme-diff-add-bg theme)))" (string #\Newline)
                   "     (list bg fg)))" (string #\Newline)))
         (dv (make-instance 'ui-diff-view :files (parse-unified-diff sample)))
         (root (make-instance 'ui-root :children (list (ui-col :padding 4 dv))))
         (canvas (make-rgba-canvas 1000 400)))
    (unwind-protect
         (progn
           (ensure-fonts-loaded)
           (ui-measure root 1000 400)
           (ui-layout root 0 0 1000 400)
           (ui-render root canvas (find-theme :motif-crimson) root)
           (let ((unified-cnt (diff-view-row-count dv)))
             ;; Press D -> toggle to :side-by-side
             (ui-handle-key dv 0 #x44 0 1)
             (ui-render root canvas (find-theme :motif-crimson) root)
             (let ((sbs-cnt (diff-view-row-count dv)))
               (check (format nil "Side-by-Side zips del/add pairs (unified=~D, sbs=~D)" unified-cnt sbs-cnt)
                      (and (eq :side-by-side (diff-view-mode dv))
                           (< sbs-cnt unified-cnt)
                           (= unified-cnt 9)
                           (= sbs-cnt 7))))
             ;; Auto-fallback when narrow (< 760px)
             (ui-layout root 0 0 600 400)
             (check "Side-by-Side auto-falls back to unified row count below 760px"
                    (= (diff-view-row-count dv) unified-cnt))
             ;; Back to wide and verify 0 B over 4,096 Side-by-Side renders!
             (ui-layout root 0 0 1000 400)
             (let ((th (find-theme :motif-crimson)))
               (dotimes (i 8) (ui-render root canvas th root))
               (sb-ext:gc :full t)
               (sb-impl::run-pending-finalizers)
               (sb-ext:gc :full t)
               (let ((b0 (sb-ext:get-bytes-consed)))
                 (dotimes (i 4096) (ui-render root canvas th root))
                 (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                   (check (format nil "Side-by-Side ui-diff-view allocates 0 B over 4,096 renders (got ~D B)" delta)
                          (zerop delta)))))))
      (destroy-rgba-canvas canvas)))

  ;;; 3. Real Temp Git Repo: History Surgery, Conflicts, Reflog Undo, Overlaps & Visual PNGs
  (with-temp-dir (dir "git-p2-test-" :in "build/")
    (let* ((repo-dir (merge-pathnames "repo/" dir))
           (wt-dir (merge-pathnames "repo-wt-other/" dir))
           (*git-repos-store-path* (merge-pathnames "git-repos.sexp" dir))
           (canvas (make-rgba-canvas 1280 800)))
      (ensure-directories-exist repo-dir)
      (git-must repo-dir "init" "-b" "main")
      (git-must repo-dir "config" "user.name" "Generix Hacker")
      (git-must repo-dir "config" "user.email" "hacker@generix.local")
      (git-must repo-dir "config" "commit.gpgsign" "false")

      ;; Build 4 linear commits: C1 (base), C2 (alpha), C3 (beta), C4 (gamma)
      (write-text-file (merge-pathnames "app.lisp" repo-dir)
                       (format nil "(in-package #:demo)~%~%(defun base () 1)~%"))
      (git-must repo-dir "add" "app.lisp")
      (git-must repo-dir "commit" "-m" "C1: base")

      (write-text-file (merge-pathnames "alpha.lisp" repo-dir) "(defun alpha () 2)\n")
      (git-must repo-dir "add" "alpha.lisp")
      (git-must repo-dir "commit" "-m" "C2: alpha")

      (write-text-file (merge-pathnames "beta.lisp" repo-dir) "(defun beta () 3)\n")
      (git-must repo-dir "add" "beta.lisp")
      (git-must repo-dir "commit" "-m" "C3: beta")

      (write-text-file (merge-pathnames "gamma.lisp" repo-dir) "(defun gamma () 4)\n")
      (git-must repo-dir "add" "gamma.lisp")
      (git-must repo-dir "commit" "-m" "C4: gamma")

      ;; 3a. Reword C3 (non-HEAD commit!) via pure-Lisp interactive rebase
      (let* ((commits (git-list-commits repo-dir :limit 10))
             (c3 (find "C3: beta" commits :key #'git-commit-subject :test #'string=)))
        (multiple-value-bind (ok msg)
            (git-rebase-todo-op repo-dir (git-commit-sha c3) :reword :new-message "C3: beta reworded")
          (let ((after (git-list-commits repo-dir :limit 10)))
            (check (format nil "git-rebase-todo-op :reword updates non-HEAD commit (~A)" msg)
                   (and ok
                        (= 4 (length after))
                        (string= "C4: gamma" (git-commit-subject (first after)))
                        (string= "C3: beta reworded" (git-commit-subject (second after))))))))

      ;; 3b. Move Down C4 (swap C4 and C3)
      (let* ((commits (git-list-commits repo-dir :limit 10))
             (c4 (first commits)))
        (multiple-value-bind (ok msg)
            (git-rebase-todo-op repo-dir (git-commit-sha c4) :move-down)
          (let ((after (git-list-commits repo-dir :limit 10)))
            (check (format nil "git-rebase-todo-op :move-down swaps HEAD with parent (~A)" msg)
                   (and ok
                        (string= "C3: beta reworded" (git-commit-subject (first after)))
                        (string= "C4: gamma" (git-commit-subject (second after))))))))

      ;; 3c. Fixup HEAD into parent -> 4 commits become 3, preserving both files
      (let* ((commits (git-list-commits repo-dir :limit 10))
             (top (first commits)))
        (multiple-value-bind (ok msg)
            (git-rebase-todo-op repo-dir (git-commit-sha top) :fixup)
          (let ((after (git-list-commits repo-dir :limit 10)))
            (check (format nil "git-rebase-todo-op :fixup folds commit into parent (~A)" msg)
                   (and ok
                        (= 3 (length after))
                        (probe-file (merge-pathnames "beta.lisp" repo-dir))
                        (probe-file (merge-pathnames "gamma.lisp" repo-dir)))))))

      ;; 3d. Drop C2 -> 3 commits become 2
      (let* ((commits (git-list-commits repo-dir :limit 10))
             (c2 (find "C2: alpha" commits :key #'git-commit-subject :test #'string=)))
        (multiple-value-bind (ok msg)
            (git-rebase-todo-op repo-dir (git-commit-sha c2) :drop)
          (let ((after (git-list-commits repo-dir :limit 10)))
            (check (format nil "git-rebase-todo-op :drop removes selected commit (~A)" msg)
                   (and ok
                        (= 2 (length after))
                        (not (probe-file (merge-pathnames "alpha.lisp" repo-dir))))))))

      ;; 3e. Revert HEAD commit
      (let ((head-sha (git-commit-sha (first (git-list-commits repo-dir :limit 5)))))
        (multiple-value-bind (ok msg) (git-revert-commit repo-dir head-sha)
          (let ((after (git-list-commits repo-dir :limit 5)))
            (check (format nil "git-revert-commit adds revert commit (~A)" msg)
                   (and ok (= 3 (length after))
                        (search "Revert" (git-commit-subject (first after))))))))

      ;; 3f. Merge conflict + git-resolve-conflict :theirs
      (git-must repo-dir "checkout" "-b" "feat/conflict")
      (write-text-file (merge-pathnames "app.lisp" repo-dir)
                       (format nil "(in-package #:demo)~%~%(defun base () :theirs)~%"))
      (git-must repo-dir "add" "app.lisp")
      (git-must repo-dir "commit" "-m" "theirs change")
      (git-must repo-dir "checkout" "main")
      (write-text-file (merge-pathnames "app.lisp" repo-dir)
                       (format nil "(in-package #:demo)~%~%(defun base () :ours)~%"))
      (git-must repo-dir "add" "app.lisp")
      (git-must repo-dir "commit" "-m" "ours change")
      ;; Trigger merge conflict (expected non-zero exit)
      (git-run repo-dir '("merge" "feat/conflict"))
      (multiple-value-bind (repo files) (git-status repo-dir)
        (check "Merge conflict detected in status and operation-in-progress"
               (and (eq :merge (git-repo-operation-in-progress repo))
                    (some #'git-file-conflicted-p files))))
      (multiple-value-bind (ok) (git-resolve-conflict repo-dir "app.lisp" :theirs)
        (check "git-resolve-conflict :theirs resolves and stages conflicted file"
               (and ok (search ":theirs" (read-text-file (merge-pathnames "app.lisp" repo-dir))))))
      (git-must repo-dir "commit" "-m" "Merge feat/conflict using theirs")

      ;; 3g. Overlap Radar + Cross-worktree Diff + Magit Transients + Reflog Undo + Visual PNGs
      (git-must repo-dir "worktree" "add" "-b" "feat/other" (sb-ext:native-namestring wt-dir) "main")
      (write-text-file (merge-pathnames "app.lisp" wt-dir)
                       (format nil "(in-package #:demo)~%~%(defun base () :other-wt)~%"))
      (git-must wt-dir "add" "app.lisp")
      (git-must wt-dir "commit" "-m" "other worktree edit")
      ;; Touch app.lisp in main too so passive overlap radar flags it!
      (write-text-file (merge-pathnames "app.lisp" repo-dir)
                       (format nil "(in-package #:demo)~%~%(defun base ()~%  (let ((mode :main-wt)~%        (theme :litho))~%    (list mode theme)))~%"))

      (let* ((view (make-git-workbench-view :repo-path repo-dir :sync-p t))
             (root (make-instance 'ui-root :children (list view))))
        (unwind-protect
             (progn
               (ensure-fonts-loaded)
               (ui-measure root 1280 800)
               (ui-layout root 0 0 1280 800)
               (ui-focus root view)

               ;; Overlap radar detected feat/other touching app.lisp
               (check "Passive overlap radar detects colliding worktree branch on app.lisp"
                      (and (member "feat/other"
                                   (gethash "app.lisp" (generix.git-workbench::%gv-file-overlaps view))
                                   :test #'string=)
                           (ui-visible-p (generix.git-workbench::%gv-overlap-btn view))))

               ;; Toggle Side-by-Side (`D`) and open Push Transient (`P`), toggle `-f`
               (ui-handle-key view 0 #x44 0 1) ; D -> :side-by-side
               (ui-handle-key view 0 #x50 0 1) ; P -> Push transient
               (ui-handle-key view 0 #x2d 0 1) ; -
               (ui-handle-key view 0 #x66 0 1) ; f -> --force-with-lease
               (check "D switches to Side-by-Side and P opens Push transient with -f toggled"
                      (and (eq :side-by-side (diff-view-mode (git-view-diff-widget view)))
                           (transient-open-p (git-view-transient-bar view))
                           (member "--force-with-lease"
                                   (transient-active-flags (git-view-transient-bar view))
                                   :test #'string=)))

               ;; Capture Dark PNG: Side-by-Side diff + docked Push Transient bar!
               (let ((dark-th (find-theme :motif-crimson)))
                 (ui-measure root 1280 800)
                 (ui-layout root 0 0 1280 800)
                 (canvas-clear canvas (theme-backdrop-base dark-th))
                 (ui-render root canvas dark-th root)
                 (write-rgba-png (merge-pathnames "../build/git-workbench-p2-sbs-dark.png" *load-truename*)
                                 (canvas-to-rgba-octets canvas) 1280 800))

               ;; Trigger `p` with --force-with-lease -> MUST open Tier-2 typed confirm banner!
               (ui-handle-key view 0 #x70 0 1) ; p
               (check "Force-with-lease push opens Tier-2 typed confirmation banner"
                      (and (not (transient-open-p (git-view-transient-bar view)))
                           (ui-visible-p (generix.git-workbench::%gv-confirm-banner view))))
               (banner-close (generix.git-workbench::%gv-confirm-banner view))

               ;; Open Rebase Transient (`r`) and capture Light PNG (Chroma Lithograph Warm Stone)!
               (ui-handle-key view 0 #x72 0 1) ; r -> Rebase transient
               (let ((light-th (or (find-theme :litho-stone) (find-theme :motif-parchment))))
                 (ui-measure root 1280 800)
                 (ui-layout root 0 0 1280 800)
                 (canvas-clear canvas (theme-backdrop-base light-th))
                 (ui-render root canvas light-th root)
                 (write-rgba-png (merge-pathnames "../build/git-workbench-p2-sbs-light.png" *load-truename*)
                                 (canvas-to-rgba-octets canvas) 1280 800))
               (transient-close (git-view-transient-bar view))

               ;; Reflog Undo (`z`): stage + commit, then undo back to pre-commit HEAD
               (let ((pre-sha (git-repo-head-sha (generix.git-workbench::%gv-repo-info view))))
                 (generix.git-workbench::%gv-run-mutation
                  view "stage all" (lambda () (git-stage-all repo-dir)) :sync-p t)
                 (generix.git-workbench::%gv-run-mutation
                  view "commit" (lambda () (git-commit-changes repo-dir "temp commit for undo"))
                  :sync-p t :record-undo-p t)
                 (let ((post-sha (git-repo-head-sha (generix.git-workbench::%gv-repo-info view))))
                   (ui-handle-key view 0 #x7a 0 1) ; z -> open undo confirm banner
                   (generix.ui::banner-trigger-confirm (generix.git-workbench::%gv-confirm-banner view))
                   (drain-view-until-idle view)
                   (let ((undone-sha (git-repo-head-sha (generix.git-workbench::%gv-repo-info view))))
                     (check "Reflog undo (z) resets HEAD cleanly back to pre-commit SHA"
                            (and (not (string= pre-sha post-sha))
                                 (string= pre-sha undone-sha)))))))
          (ignore-errors (git-must repo-dir "worktree" "remove" "--force" (sb-ext:native-namestring wt-dir)))
          (destroy-rgba-canvas canvas)))))

  ;;; 4. Exported docstring audit for all new Phase 2 symbols
  (let ((missing nil))
    (dolist (spec '((:generix.ui diff-view-mode diff-view-toggle-mode
                     ui-transient-bar transient-open transient-close
                     transient-open-p transient-active-flags
                     transient-toggle-flag transient-trigger-action transient-title)
                    (:generix.git-workbench worktree-file-overlaps
                     git-cherry-pick git-revert-commit git-fixup-commit
                     git-rebase-onto git-rebase-control git-reset-to
                     git-rebase-todo-op git-resolve-conflict git-diff-refs
                     git-view-transient-bar git-view-undo-stack git-view-open-transient)))
      (let ((pkg (find-package (car spec))))
        (dolist (sym-name (cdr spec))
          (let* ((sym (find-symbol (symbol-name sym-name) pkg))
                 (doc (or (and (fboundp sym) (documentation sym 'function))
                          (and (find-class sym nil) (documentation (find-class sym) t))
                          (documentation sym 'variable)
                          (documentation sym 'type))))
            (unless (and doc (plusp (length doc)))
              (push (format nil "~A:~A" (car spec) sym-name) missing))))))
    (check (format nil "All new Phase 2 exported symbols have docstrings (missing: ~S)" missing)
           (null missing))))
