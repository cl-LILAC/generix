;;;; Mixed window layouts, output-local chrome and hotplug.
;;;; Use GENERIX_MULTIMON_MOCK=1 for mock, or GENERIX_DISPLAY_LARGE=1 for 4K + 1080p.
(require :asdf)
(require :sb-posix)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.display-policies-test
  (:use #:cl #:generix.hal #:generix.protocol #:generix.tier1 #:generix.session
        #:generix.windows #:generix.canvas #:generix.test-helpers)
  (:local-nicknames (#:d #:generix.displays) (#:fp #:generix.front-panel)
                    (#:session #:generix.session) (#:tier #:generix.tier1)))
(in-package #:generix.display-policies-test)

(defparameter *mock* (uiop:getenvp "GENERIX_MULTIMON_MOCK"))
(defparameter *large* (uiop:getenvp "GENERIX_DISPLAY_LARGE"))

(defun pump (session)
  (dotimes (i 6) (session-step session :timeout-ms (if *mock* 0 8))))

(defun click (session x y)
  (let ((backend (session-backend session)))
    (hal-inject-pointer-motion backend (float x 1f0) (float y 1f0))
    (hal-inject-pointer-button backend 272 1 0)
    (hal-inject-pointer-button backend 272 0 0)
    (pump session)))

(defun click-box (s box)
  (click s (+ 4 (presentation-box-x box)) (+ 5 (presentation-box-y box))))

(defun rect (entry)
  (list (surface-entry-x entry) (surface-entry-y entry)
        (surface-entry-width entry) (surface-entry-height entry)))

(defun tab-box (entry)
  (find entry fp:*tab-bar-hit-boxes* :key #'presentation-box-object))

(defun output-at (engine monitor) (engine-find-output engine (d:output-id monitor)))

(defun configure-pair (session)
  (let* ((eng (session-engine session)) (live (d::probe-session-outputs))
         (left (first live)) (right (second live)))
    (assert (= (length live) 2))
    (setf (d:output-primary-p left) t (d:output-primary-p right) nil
          (d:output-width left) (if *large* 3840 1280)
          (d:output-height left) (if *large* 2160 800)
          (d:output-x right) (if *large* 3840 -960)
          (d:output-y right) (if *large* 0 -40)
          (d:output-width right) (if *large* 1920 1440)
          (d:output-height right) (if *large* 1080 900)
          (d:output-scale right) 1.5f0
          (d:output-window-layout left) :bsp
          (d:output-window-layout right) :tabbed)
    (d:apply-display-layout live)
    (pump session)
    (run-check "Two independently configured monitors, including a fractional-scale head"
      (and (= (output-entry-width (output-at eng left)) (d:output-width left))
           (= (output-entry-width (output-at eng right)) (if *large* 1280 960))
           (= 1.5 (output-scale-factor (output-at eng right)))))
    (d:keep-display-changes)
    (let* ((saved (first (d:load-display-profiles)))
           (profile (d::profile-layout-for saved (reverse (d::probe-session-outputs)))))
      (run-check "Kept layout binds to physical identity even if probe order changes"
        (equal (mapcar #'d:output-window-layout (d:profile-outputs profile)) '(:tabbed :bsp))))
    (values left right)))

(defun check-layouts (s left right a b c d)
  (let* ((eng (session-engine s)) (first (d:output-id left)) (second (d:output-id right))
         (secondary (output-at eng right)) (original (list (rect a) (rect b))))
    (run-check "Only the secondary is tabbed. Primary BSP slots remain distinct"
      (and (not (equal (rect a) (rect b))) (equal (rect c) (rect d))
           (not (tab-box a)) (not (tab-box b)) (tab-box c) (tab-box d)
           (= second (surface-entry-output-id c) (surface-entry-output-id d))))
    (click-box s (tab-box c))
    (run-check "The secondary tab accepts a click at its global logical coordinates"
      (and (= (engine-focused-surface-id eng) (surface-entry-id c))
           (eq c (engine-surface-at-point eng (+ 8 (surface-entry-x c)) (+ 8 (surface-entry-y c))))))
    (invoke-command 'focus-window a)
    (run-check "Focusing another head leaves the selected tab hittable"
      (eq c (engine-surface-at-point eng (+ 8 (surface-entry-x c)) (+ 8 (surface-entry-y c)))))
    (invoke-command 'focus-window c)
    (invoke-command 'switch-layout-mode :cycle)
    (pump s)
    (run-check "A layout shortcut on the pinned head floats only its residents"
      (and (eq :floating (engine-output-layout-mode eng second))
           (eq :bsp (engine-layout-mode eng)) (not (tab-box c))
           (every #'surface-entry-floating-p (list c d))
           (equal original (list (rect a) (rect b)))))
    (engine-move-to-output eng b secondary)
    (run-check "Moving into floating layout gives the incoming tile usable geometry"
      (and (surface-entry-floating-p b) (plusp (surface-entry-float-width b))))
    (engine-move-to-output eng b (output-at eng left))
    (run-check "Moving back to BSP retiles an automatically floated window"
      (not (surface-entry-floating-p b)))
    (engine-set-floating eng (surface-entry-id d) t :width 450 :height 300)
    (invoke-command 'switch-layout-mode :tabbed)
    (run-check "Manual floating windows survive a change of layout"
      (and (surface-entry-floating-p d) (not (surface-entry-floating-p c))))
    (engine-set-floating eng (surface-entry-id d) nil)
    (let ((trial (d::probe-session-outputs)))
      (setf (d:output-window-layout (second trial)) :bsp)
      (d:apply-display-layout trial)
      (pump s)
      (run-check "Apply previews the proposed mode"
        (and (not (tab-box c)) (not (equal (rect c) (rect d)))))
      (d:revert-display-changes)
      (pump s)
      (run-check "Revert restores the previous tabs and geometry"
        (and (tab-box c) (tab-box d) (equal (rect c) (rect d)))))
    (engine-set-output-layout-mode eng first :activity)
    (engine-set-layout-mode eng :floating)
    (run-check "An unpinned display follows the Activity while the secondary stays tabbed"
      (and (surface-entry-floating-p a) (not (surface-entry-floating-p c))
           (eq :tabbed (engine-output-layout-mode eng second))))
    (engine-set-layout-mode eng :bsp)
    (d:refresh-displays :force t)
    (pump s)
    (run-check "Reapplying a saved profile restores both overrides"
      (and (eq :bsp (engine-output-layout-override eng first))
           (eq :tabbed (engine-output-layout-override eng second))))
    (invoke-command 'switch-activity :docs)
    (engine-set-layout-mode eng :floating)
    (let ((hidden (engine-register-native-window eng "Resident" :activity :dev)))
      (run-check "Pinned layout wins for an inactive Activity"
        (not (surface-entry-floating-p hidden)))
      (engine-unregister-window eng (surface-entry-id hidden)))
    (invoke-command 'switch-activity :dev)
    (pump s)))

(defun layout-box (output)
  (let ((item (generix.bar-widgets:find-bar-widget :status-layout)))
    (find-if (lambda (box)
               (and (eq item (presentation-box-object box))
                    (<= (d:output-x output) (presentation-box-x box))
                    (< (presentation-box-x box) (+ (d:output-x output) (d:output-logical-size output)))))
             generix.apps:*top-bar-hit-boxes*)))

(defun check-top-pixels (s oid canvas)
  (multiple-value-bind (pixels w h) (backend-capture-rgba (session-backend s) oid)
    (let* ((source (canvas-sap canvas)) (height (canvas-pixel-height canvas)))
      (assert (and pixels (= w (canvas-pixel-width canvas)) (> h height)))
      ;; The top two logical pixels may be covered by the Activity accent.
      (loop for y from 4 below height by 4
            always (loop for x from 2 below w by 11
                         for at = (* 4 (+ x (* w y)))
                         always (and (= (aref pixels at) (sb-sys:sap-ref-8 source (+ at 2)))
                                     (= (aref pixels (+ at 1)) (sb-sys:sap-ref-8 source (+ at 1)))
                                     (= (aref pixels (+ at 2)) (sb-sys:sap-ref-8 source at))))))))

(defun capture-pair (s left right)
  (let ((path (uiop:getenvp "GENERIX_DISPLAY_CAPTURE_DIR")))
    (when (and path (not *mock*))
      (capture-session-png s (merge-pathnames "primary.png" path) (d:output-id left))
      (capture-session-png s (merge-pathnames "secondary.png" path) (d:output-id right)))))

(defun check-strips (s left right a c)
  (let* ((eng (session-engine s)) (fp (session-front-panel s))
         (primary (output-at eng left)) (secondary (output-at eng right))
         (top-a (surface-entry-y a)) (top-c (surface-entry-y c)))
    (setf (setting-value :chrome-mode) :front-panel+top-strip)
    (pump s)
    (let* ((strip (first (fp::extra-strips fp)))
           (canvas (fp::extra-strip-canvas strip)))
      (run-check "Two logical top strips, one 1x and one 1.5x"
        (and (= 1 (length (fp::extra-strips fp)))
             (= (canvas-pixel-height (session::session-top-bar-canvas s)) 24)
             (= (canvas-pixel-height canvas) 36)
             (= (canvas-pixel-width canvas) (d:output-width right))
             (= (surface-entry-y a) (+ top-a 24)) (= (surface-entry-y c) (+ top-c 24))))
      (run-check "Only the primary reserves space at the bottom"
        (and (eq primary (engine-panel-output eng))
             (= (nth-value 3 (tier::output-work-area eng secondary)) (- (output-entry-height secondary) 24))
             (< (nth-value 3 (tier::output-work-area eng primary)) (- (output-entry-height primary) 24))))
      (run-check "Each strip presents the corresponding monitor's layout"
        (and (layout-box left) (layout-box right)
             (eq (session::%overlay-at-point s (+ 4 (presentation-box-x (layout-box right)))
                                               (+ 4 (presentation-box-y (layout-box right))))
                 (find (generix.bar-widgets:find-bar-widget :status-layout) (fp::extra-strip-boxes strip)
                       :key #'presentation-box-object))))
      (unless *mock*
        (run-check "Both scanouts contain their own strip's pixels"
          (and (check-top-pixels s (d:output-id left) (session::session-top-bar-canvas s))
               (check-top-pixels s (d:output-id right) canvas))))
      (capture-pair s left right)
      (invoke-command 'focus-window a)
      (click-box s (layout-box right))
      (run-check "Secondary layout button does not act on the focused primary"
        (and (eq :floating (engine-output-layout-mode eng (d:output-id right)))
             (eq :bsp (engine-output-layout-mode eng (d:output-id left)))
             (eq a (session::focused-entry eng))))
      (click-box s (layout-box right))
      (click-box s (layout-box right))
      (run-check "Cycling the local button returns to tabs" (tab-box c))
      (engine-set-fullscreen eng (surface-entry-id c) t)
      (pump s)
      (run-check "Fullscreen covers only the local strip's controls"
        (and (not (session::%overlay-at-point s (+ 4 (presentation-box-x (layout-box right)))
                                               (+ 4 (presentation-box-y (layout-box right)))))
             (session::%overlay-at-point s (+ 4 (presentation-box-x (layout-box left)))
                                         (+ 4 (presentation-box-y (layout-box left))))))
      (engine-set-fullscreen eng (surface-entry-id c) nil)
      (setf (setting-value :top-bar-outputs) :panel)
      (pump s)
      (run-check "The one-strip preference drops remote geometry, texture and boxes"
        (and (null (fp::extra-strips fp)) (null (getf (engine-ext eng) :extra-top-quads))
             (layout-box left) (not (layout-box right)) (= top-c (surface-entry-y c))))
      (setf (setting-value :chrome-mode) :front-panel)
      (pump s)
      (run-check "Disabling strips leaves no phantom gap or top hit target"
        (and (zerop (engine-top-bar-texture eng)) (null generix.apps:*top-bar-hit-boxes*)
             (= top-a (surface-entry-y a)) (= top-c (surface-entry-y c))))
      (setf (setting-value :top-bar-outputs) :all
            (setting-value :chrome-mode) :front-panel+top-strip)
      (pump s))))

(defun check-draft (s left right)
  (let* ((eng (session-engine s))
         (win (invoke-command 'd:open-display-arranger nil))
         (app (native-window-app win))
         (primary (find (d:output-id left) (d:arranger-draft app) :key #'d:output-id))
         (remote (find (d:output-id right) (d:arranger-draft app) :key #'d:output-id)))
    (unwind-protect
         (progn
           (d:arranger-select app primary)
           (d:cycle-output-layout app)
           (session::switch-output-layout s (d:output-id right) :floating)
           (d::poll-displays)
           (run-check "A monitor shortcut preserves the other monitor's unsaved edit"
             (and (eq primary (d:arranger-selected app))
                  (eq :tabbed (d:output-window-layout primary))
                  (eq :floating (d:output-window-layout remote))
                  (eq :bsp (engine-output-layout-mode eng (d:output-id left)))))
           (session::switch-output-layout s (d:output-id right) :tabbed)
           (d::poll-displays)
           (run-check "Shortcut changes follow the live display without resetting the draft"
             (and (eq :tabbed (d:output-window-layout remote)) (d:arranger-dirty-p app))))
      (invoke-command 'close-window (window-entry win))
      (pump s))))

(defun check-recall (s left right a c d)
  (let ((eng (session-engine s)) (fs-id (surface-entry-id d)))
    (invoke-command 'park-in-shadow-realm c)
    (engine-set-fullscreen eng fs-id t)
    (flet ((chooser ()
             (let ((win (generix.palette:meta-run-open-with-prefix "#shadow realm" s)))
               (pump s)
               win))
           (recall (win)
             (generix.palette:meta-run-execute-selected (native-window-app win) win eng)
             (pump s)))
      (let* ((win (chooser)) (modal (window-entry win))
             (path (uiop:getenvp "GENERIX_DISPLAY_CAPTURE_DIR")))
        (run-check "Meta-Run can be used above fullscreen on a secondary display"
          (and (= fs-id (engine-fullscreen-surface-id eng))
               (= (d:output-id right) (surface-entry-output-id modal))
               (eq modal (engine-surface-at-point eng (+ 22 (surface-entry-x modal))
                                                      (+ 34 (surface-entry-y modal))))))
        (when (and path (not *mock*))
          (capture-session-png s (merge-pathnames "recall.png" path) (d:output-id right)))
        (generix.palette:meta-run-close-if-open (native-window-app win))
        (pump s)
        (run-check "Dismissing Meta-Run retains fullscreen, focus and the parked window"
          (and (= fs-id (engine-fullscreen-surface-id eng) (engine-focused-surface-id eng))
               (surface-parked-p c))))
      (invoke-command 'focus-window a)
      (recall (chooser))
      (run-check "Recall onto the primary leaves the other display fullscreen"
        (and (= fs-id (engine-fullscreen-surface-id eng))
             (= (d:output-id left) (surface-entry-output-id c))
             (eq c (session::focused-entry eng))))
      (invoke-command 'park-in-shadow-realm c)
      (invoke-command 'focus-window d)
      (recall (chooser))
      (run-check "Recall to the tabbed display selects the new tab and exits local fullscreen"
        (and (zerop (engine-fullscreen-surface-id eng))
             (= (d:output-id right) (surface-entry-output-id c))
             (tab-box c) (engine-surface-presented-p eng c) (eq c (session::focused-entry eng)))))))

(defun check-steady (s)
  ;; Keep polling and animations outside the measured idle interval.
  (let ((eng (session-engine s))
        (poll (session::next-widget-poll s))
        (generix.ai-quota::*next-check* most-positive-fixnum)
        (generix.switchyard-app::*next-poll* most-positive-fixnum))
    (unwind-protect
         (progn
           (generix.notifications:dismiss-notification :all)
           (generix.motion:motion-clear-all)
           (setf (session::next-widget-poll s) most-positive-fixnum)
           ;; Tab recall also starts compositor geometry springs. Mock
           ;; session steps don't advance wall time like a display does.
           (loop repeat 100 while (engine-window-springs-active-p eng) do
             (sleep 0.008)
             (session-step s :timeout-ms 0))
           (run-check "Window transitions settle before measuring idle"
             (not (engine-window-springs-active-p eng)))
           (dotimes (i 64) (session-step s :timeout-ms 0))
           (sb-ext:gc :full t)
           (sb-impl::run-pending-finalizers)
           (sb-ext:gc :full t)
           (let ((fp (session-front-panel s)))
             (setf (fp::lambda-pulse-until fp) 0)
             (fp::update-lambda-led fp))
           (dotimes (i 8) (session-step s :timeout-ms 0))
           (let ((f0 (engine-frame-count eng)) (before (settled-heap-bytes)))
             (dotimes (i 4096) (session-step s :timeout-ms 0))
             (let ((bytes (- (settled-heap-bytes) before))
                   (frames (- (engine-frame-count eng) f0)))
               (run-check (format nil "4096 idle steps with both strips (~D B, ~D frames)" bytes frames)
                 (and (zerop bytes) (zerop frames)))))
           (when *mock*
             (dotimes (i 8) (engine-tick eng :force-commit t))
             (let ((before (settled-heap-bytes)))
               (dotimes (i 60) (engine-tick eng :force-commit t))
               (let ((bytes (- (settled-heap-bytes) before)))
                 (run-check (format nil "60 forced dual-strip commits (~D B)" bytes)
                   (zerop bytes))))))
      (setf (session::next-widget-poll s) poll))))

(defun check-retained-widgets (s)
  (let* ((fp (session-front-panel s))
         (item (fp:define-bar-widget :head-toggle :bar :top-strip :width 100
                 :builder (lambda () (make-instance 'generix.ui:ui-toggle :id :toggle :label "Local")))))
    (pump s)
    (let* ((mounts (remove-if-not (lambda (m) (eq (fp::mounted-item m) item)) (fp::panel-mounts fp)))
           (local (find-if-not #'fp::mount-strip mounts)) (remote (find-if #'fp::mount-strip mounts)))
      (run-check "Retained top widgets have separate roots" (and local remote (= 2 (length mounts))))
      (click s (+ 6 (fp::mount-x remote)) (+ 7 (fp::mount-y remote)))
      (run-check "A retained widget click goes only to the secondary tree"
        (and (not (generix.ui:ui-value (generix.ui:ui-find-node (fp::mount-root local) :toggle)))
             (generix.ui:ui-value (generix.ui:ui-find-node (fp::mount-root remote) :toggle))))
      remote)))

(defun check-replug (s left right entry remote)
  (let* ((eng (session-engine s)) (be (session-backend s))
         (original (backend-probe-outputs be)) (heads (copy-tree original)))
    (invoke-command 'park-in-shadow-realm entry)
    (setf (getf (second heads) :enabled) nil)
    (assert (backend-apply-output-config be heads))
    (pump s)
    (run-check "Disconnect drops tab hit boxes and migrates only the visible residents"
      (and (= 1 (length (engine-list-outputs eng))) (not fp:*tab-bar-hit-boxes*)
           (surface-parked-p entry) (zerop (surface-entry-output-id entry))))
    (let ((fp (session-front-panel s)))
      (run-check "Removing a head releases retained widget focus, mounts and textures"
        (and (null (fp::extra-strips fp)) (not (member remote (fp::panel-mounts fp)))
             (not (eq remote (fp::focused-mount fp))) (not (eq remote (fp::captured-mount fp))))))
    (run-check "A parked window reappears on the remaining display"
      (and (reveal-window (surface-entry-id entry))
           (= (surface-entry-output-id entry) (d:output-id left))))
    (assert (backend-apply-output-config be original))
    (pump s)
    (run-check "Reconnect preserves the second display's policy"
      (and (output-at eng right) (eq :tabbed (engine-output-layout-mode eng (d:output-id right)))))))

(defun run-test (s)
  (pump s)
  (multiple-value-bind (left right) (configure-pair s)
    (let* ((eng (session-engine s))
           (a (window-entry (session-listener-win s)))
           (b (window-entry (session-inspector-win s)))
           (c (window-entry (invoke-command 'open-editor nil))))
      (engine-move-to-output eng c (output-at eng right))
      (invoke-command 'focus-window c)
      (let ((d (window-entry (invoke-command 'open-settings nil))))
        (pump s)
        (check-layouts s left right a b c d)
        (check-draft s left right)
        (check-strips s left right a c)
        (check-recall s left right a c d)
        (check-steady s)
        (check-replug s left right c (check-retained-widgets s))))))

(with-checks ("Display policies")
  (with-temp-dir (dir "display-policies-")
    (let ((d:*displays-config-path* (merge-pathnames "displays.sexp" dir))
          (d:*display-manager* (make-instance 'd:display-manager))
          (generix.side2-ui:*side2-auto-connect* nil)
          (*setting-change-hook* nil))
      (sb-posix:setenv "GENERIX_HEADLESS_OUTPUTS" "2" 1)
      (let ((s (make-workspace-session :library (if *mock* "build/libhal_mock.so" "build/libhal_wlroots.so")
                                       :nested-p nil :headless-p t :width 1280 :height 800)))
        (unwind-protect (run-test s) (destroy-desktop-session s))))))
