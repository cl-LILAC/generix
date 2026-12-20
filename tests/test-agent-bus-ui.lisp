;;;; Super-Workbench `Agent Bus & Merge Master` Mode UI headless wlroots test suite.
;;;; Run from repo root (after generix/agent-bus is wired into generix.asd):
;;;;   sbcl --noinform --non-interactive --load tests/test-agent-bus-ui.lisp
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.agent-bus-ui-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:wb  #:generix.workbench)
                    (#:bus #:generix.agent-bus)))
(in-package #:generix.agent-bus-ui-tests)

(defvar *session* nil)
(defvar *win* nil)
(defvar *app* nil)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun pump (&optional (count 4) (timeout-ms 8))
  (dotimes (i count) (session-step *session* :timeout-ms timeout-ms)))

(defun find-id (id &optional (node (ui-app-root *app*)))
  (cond
    ((null node) nil)
    ((equal id (ui-id node)) node)
    ((typep node 'ui-container)
     (loop for kid in (ui-children node) thereis (find-id id kid)))
    (t nil)))

(defun click-node (node &optional (button 272))
  (assert node () "Expected retained UI node to click")
  (let* ((root (ui-app-root *app*))
         (entry (window-entry *win*))
         (sx (float (+ (surface-entry-x entry) (generix.ui::root-origin-x root)
                       (ui-x node) (max 5 (floor (ui-w node) 2))) 1.0f0))
         (sy (float (+ (surface-entry-y entry) (generix.ui::root-origin-y root)
                       (ui-y node) (max 5 (floor (ui-h node) 2))) 1.0f0))
         (be (session-backend *session*)))
    (hal-inject-pointer-motion be sx sy)
    (pump 2)
    (hal-inject-pointer-button be button 1 0)
    (pump 2)
    (hal-inject-pointer-button be button 0 0)
    (pump 4)))

(defun capture (path)
  (session-sync-workspace *session* :force t)
  (dotimes (i 5) (engine-tick (session-engine *session*)) (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend *session*) (engine-output-id (session-engine *session*)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    (assert (> (distinct-octet-count rgba) 64))
    (write-rgba-png path rgba w h))
  (format t "~&Captured ~A~%" path))

(defun run-allocation-gate (label)
  (generix.notifications:dismiss-notification :all)
  (sleep 0.05)
  (pump 60 0)
  ;; Keep the desktop's 1 Hz bar-widget poller from firing mid-gate.
  (setf (generix.session::next-widget-poll *session*) most-positive-fixnum)
  (let* ((root (ui-app-root *app*))
         (paints (ui-paint-count root))
         (uploads (ui-upload-count root)))
    (sb-ext:gc :full t)
    (when (fboundp 'sb-impl::run-pending-finalizers)
      (funcall 'sb-impl::run-pending-finalizers))
    (sb-ext:gc :full t)
    (let ((before (sb-ext:get-bytes-consed)))
      (pump 4096 0)
      (let ((bytes (- (sb-ext:get-bytes-consed) before)))
        (format t "~&~A: 4096 idle session-step calls allocated ~D B~%" label bytes)
        (check (format nil "~A: 4096 idle session-step calls allocate 0 B with 0 repaints" label)
          (and (zerop bytes)
               (= paints (ui-paint-count root))
               (= uploads (ui-upload-count root))))))))

(defun exercise-agent-bus-ui (dir)
  (let ((bus:*merge-train-store-path* (merge-pathnames "merge-trains.sexp" dir)))
    ;; 1. Mode registration & zero key-chord collisions
    (let* ((modes (wb:list-workbench-modes))
           (spec (wb:find-workbench-mode :agent-bus))
           (chords (remove nil (mapcar #'generix.workbench::extension-key-chord modes))))
      (check "Super-Workbench registers distinct :agent-bus (Merge Train) mode with unique key-chord"
        (and spec
             (string= "Merge Train" (wb:extension-label spec))
             (= (length chords) (length (remove-duplicates chords :test #'string-equal)))))
      (check "open-agent-bus command is registered in generix.protocol"
        (not (null (find-command 'bus:open-agent-bus)))))

    ;; 2. Populate realistic demo state (agents, tools, events, worktrees, overlaps, merge queue)
    (bus:make-demo-agent-bus-state)

    ;; 3. Open Super-Workbench directly into :agent-bus mode
    (let ((win (invoke-command 'bus:open-agent-bus nil)))
      (setf *win* win
            *app* (and win (native-window-app win)))
      (when (and *app* (wb:drawer-open-p *app*))
        (wb:toggle-drawer *app*))
      (pump 8)
      (check "open-agent-bus opens Super-Workbench in :agent-bus mode"
        (and *win* *app*
             (native-window-live-p *win*)
             (eq :agent-bus (wb:workbench-mode *app*))
             (eq :merge-train (bus:agent-bus-subview *app*)))))

    ;; Ensure UI reflects demo state cleanly
    (bus:agent-bus-refresh-ui *app* :refresh-proc-p nil :scan-git-p t)
    (pump 6)

    (let* ((st (bus:agent-bus-ui-state *app*))
           (mq (find-id :bus-merge-queue))
           (radar (find-id :bus-radar-box))
           (wt-tbl (find-id :bus-worktrees-table))
           (initial-queue (bus:merge-queue-list)))
      (check "View 1 (Merge Train) renders ordered queue, overlap radar, and worktrees from demo state"
        (and st mq radar wt-tbl
             (>= (length initial-queue) 2)
             (>= (length (ui-children mq)) 2)
             (plusp (length (ui-children radar)))))

      ;; Capture View 1: Merge Master / Worktree Train + Overlap Radar PNG!
      (capture "build/agent-bus-merge-master.png")

      ;; 4. Exercise [Promote] on a non-head queue entry (3rd if >=3, else 2nd)
      (let* ((q-before (bus:merge-queue-list))
             (target-entry (or (third q-before) (second q-before)))
             (target-id (and target-entry (bus:train-entry-id target-entry)))
             (orig-pos (and target-id (position target-id q-before :key #'bus:train-entry-id :test #'equal)))
             (promote-btn (find-id :bus-btn-promote)))
        (when target-entry
          (setf (ui-value mq) target-entry)
          (ui-invalidate mq)
          (pump 2)
          (click-node promote-btn)
          (let* ((q-after (bus:merge-queue-list))
                 (new-pos (position target-id q-after :key #'bus:train-entry-id :test #'equal)))
            (check "[Promote] button moves selected merge-train entry up in queue order"
              (and orig-pos new-pos (< new-pos orig-pos))))))

      ;; 5. Exercise [Hold / Resume] toggle on selected entry
      (let* ((sel (ui-value mq))
             (sel-id (and sel (bus:train-entry-id sel)))
             (was-held-p (and sel (eq :held (bus:train-entry-status sel))))
             (hold-btn (find-id :bus-btn-hold)))
        (when sel
          (click-node hold-btn)
          (let ((after-first (find sel-id (bus:merge-queue-list) :key #'bus:train-entry-id :test #'equal)))
            (check "[Hold / Resume] button toggles selected entry held state"
              (and after-first
                   (not (eq was-held-p (eq :held (bus:train-entry-status after-first)))))))
          ;; Toggle back to restore original status
          (click-node hold-btn)
          (let ((after-second (find sel-id (bus:merge-queue-list) :key #'bus:train-entry-id :test #'equal)))
            (check "[Hold / Resume] second click restores original entry state"
              (and after-second
                   (eq was-held-p (eq :held (bus:train-entry-status after-second))))))))

      ;; 6. Exercise [Rebase main] button cleanly (updates feedback well without signalling)
      (let ((rebase-btn (find-id :bus-btn-rebase))
            (fb (find-id :bus-feedback)))
        (click-node rebase-btn)
        (check "[Rebase main] triggers merge-queue-rebase-entry and updates feedback well"
          (and fb (plusp (length (ui-label-text fb))))))

      ;; 7. Exercise [Merge -> main] confirmation guard banner (open + cancel)
      (let ((merge-btn (find-id :bus-btn-merge))
            (banner (find-id :bus-confirm-banner)))
        (click-node merge-btn)
        (check "[Merge -> main] opens ui-confirm-banner safety guard"
          (and banner (ui-visible-p banner)))
        (banner-close banner)
        (pump 3)
        (check "Closing ui-confirm-banner dismisses merge guard cleanly"
          (not (ui-visible-p banner))))

      ;; 8. Switch to View 2: Agents & Sessions (SIDE2-independent)
      (let ((tab-agents (find-id :bus-tab-agents))
            (ag-tbl (find-id :bus-agents-table)))
        (click-node tab-agents)
        (check "View 2 (Agents & Sessions) displays live/demo agents independently of SIDE2"
          (and (eq :agents (bus:agent-bus-subview *app*))
               (ui-visible-p (find-id :bus-view-agents))
               (not (ui-visible-p (find-id :bus-view-merge-train)))
               ag-tbl
               (plusp (length (ui-children ag-tbl)))))
        (let ((launcher (find-id :bus-btn-focus-side2)))
          (check "Open SIDE2 advertises a launcher without requiring a linked session"
            (and (string= "Open SIDE2" (ui-label-text launcher))
                 (ui-enabled-p launcher))))
        ;; Supply collisions in the displayed snapshot only, leaving the demo train intact.
        (let* ((repo (bus::bus-ui-selected-repo st))
               (lee (make-instance 'bus:bus-agent :id "lee" :branch "icons" :repo repo))
               (hit (make-instance 'bus:merge-train-entry :id "match" :repo repo
                                   :worktree "/demo/icons" :agent-id "lee" :branch "icons"))
               (other (list (make-instance 'bus:merge-train-entry :id "same-agent" :repo repo
                                           :agent-id "lee" :branch "labels")
                            (make-instance 'bus:merge-train-entry :id "same-branch" :repo repo
                                           :agent-id "other" :branch "icons")
                            (make-instance 'bus:merge-train-entry :id "same-both" :repo "/demo/elsewhere"
                                           :agent-id "lee" :branch "icons")))
               (feedback (find-id :bus-feedback)))
          (setf (ui-value ag-tbl) lee
                (bus::mq-entries mq) (append other (list hit)))
          (click-node (find-id :bus-btn-jump-train))
          (check "Jump selects the one exact repo, branch and agent ID match"
            (and (eq :merge-train (bus:agent-bus-subview *app*))
                 (eq hit (ui-value mq))
                 (search "match" (ui-label-text feedback))))
          (setf (bus::mq-entries mq) (list hit (make-instance 'bus:merge-train-entry
                                              :id "duplicate" :repo repo :agent-id "lee" :branch "icons")))
          (bus::%bus-action-merge-confirm *app*)
          (bus::%bus-action-jump-agent-to-train *app*)
          (check "An ambiguous jump clears selection, detail and the old merge confirmation"
            (and (null (ui-value mq))
                 (not (ui-visible-p (bus::bus-ui-confirm-banner st)))
                 (search "Select a Merge Train entry" (ui-label-text (bus::bus-ui-mq-detail-label st)))
                 (search "Multiple" (ui-label-text feedback))))
          (setf (bus::mq-entries mq) other (ui-value mq) (first other))
          (bus::%bus-action-jump-agent-to-train *app*)
          (check "A missed jump clears a previous selection and explains the miss"
            (and (null (ui-value mq)) (search "No entry" (ui-label-text feedback))))
          (check "Missing branch and mismatched roster repository both fail closed"
            (and (null (bus::%bus-agent-train-entry
                        (make-instance 'bus:bus-agent :id "lee" :repo repo) repo (list hit)))
                 (null (bus::%bus-agent-train-entry lee "/demo/elsewhere" other))))
          (bus:agent-bus-refresh-ui *app*)
          (check "Polling after a failed jump keeps the populated queue unselected"
            (and (bus::mq-entries mq) (null (ui-value mq))))))

      ;; 9. Switch to View 3: MCP Bus & Tap
      (let ((tab-mcp (find-id :bus-tab-mcp))
            (tools-tbl (find-id :bus-tools-table))
            (tap (find-id :bus-event-tap)))
        (click-node tab-mcp)
        (check "View 3 (MCP Bus & Tap) displays registered tools and live bus event tap"
          (and (eq :mcp-tap (bus:agent-bus-subview *app*))
               (ui-visible-p (find-id :bus-view-mcp-tap))
               tools-tbl tap
               (plusp (length (ui-children tools-tbl)))
               (plusp (length (ui-children tap)))))
        ;; Exercise namespace filter pill ("merge" then back to "All")
        (let ((all-count (length (ui-children tools-tbl))))
          (click-node (find-id :bus-ns-merge))
          (let ((merge-count (length (ui-children tools-tbl))))
            (click-node (find-id :bus-ns-all))
            (check "Namespace filter pills narrow MCP tool catalog and restore All"
              (and (<= merge-count all-count)
                   (= all-count (length (ui-children tools-tbl)))))))
        ;; Capture View 3: MCP Bus & Live Event Tap PNG!
        (capture "build/agent-bus-mcp-tap.png"))

      ;; 9b. Regression: resolved overlaps clear stale conflict radar back to CLEAR
      (let* ((saved-wts (bus::bus-ui-worktrees st))
             (saved-ovs (bus::bus-ui-overlaps st))
             (saved-q   (bus::bus-ui-queue st))
             (clean-wt  (make-instance 'bus:worktree-info
                                       :repo "/demo/generix"
                                       :path "/demo/generix"
                                       :branch "main"
                                       :head-sha "0000000"
                                       :main-p t
                                       :touched-files nil))
             (stale-ov  (make-instance 'bus:worktree-overlap
                                       :file "apps/gbc-studio/studio-ui.lisp"
                                       :worktrees '("feat/chroma-hack-deck" "main"))))
        (unwind-protect
             (progn
               (setf (bus::bus-ui-worktrees st) (list clean-wt)
                     (bus::bus-ui-overlaps st) (list stale-ov))
               (bus:agent-bus-refresh-ui *app* :refresh-proc-p nil :scan-git-p nil)
               (check "agent-bus-refresh-ui clears stale cached overlaps when current worktrees have 0 overlaps"
                 (and (null (bus::bus-ui-overlaps st)))))
          (setf (bus::bus-ui-worktrees st) saved-wts
                (bus::bus-ui-overlaps st) saved-ovs
                (bus::bus-ui-queue st) saved-q)
          (bus:agent-bus-refresh-ui *app* :refresh-proc-p nil :scan-git-p nil)))

      ;; 10. Strict 0 B idle allocation gate over 4,096 session-step calls
      (run-allocation-gate "Agent Bus & Merge Master"))))

(ensure-directories-exist "build/")
(with-checks ("Agent Bus & Merge Master Super-Workbench UI")
  (with-temp-dir (dir "agent-bus-ui-" :in "build/")
    (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
      (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
    (let ((generix.switchyard-app::*next-poll* most-positive-fixnum)
          (wb:*switchyard-notes-provider* nil)
          (wb:*workbench-state-path* (merge-pathnames "wb-state.sexp" dir))
          (wb:*workbench-pins-path* (merge-pathnames "wb-pins.sexp" dir))
          (wb::*workbench-pins-loaded-path* :unloaded)
          (*session* (make-workspace-session :library "build/libhal_wlroots.so"
                                             :nested-p nil :headless-p t
                                             :width 1400 :height 800
                                             :launch-listener-p nil :launch-inspector-p nil)))
      (unwind-protect
           (progn
             (pump 6)
             (exercise-agent-bus-ui dir))
        (ignore-errors (bus:stop-agent-bus-server))
        (destroy-desktop-session *session*)))))
(format t "~&Agent Bus UI checks passed.~%")
