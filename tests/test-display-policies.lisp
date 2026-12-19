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

(defun check-replug (s left right entry)
  (let* ((eng (session-engine s)) (be (session-backend s))
         (original (backend-probe-outputs be)) (heads (copy-tree original)))
    (invoke-command 'park-in-shadow-realm entry)
    (setf (getf (second heads) :enabled) nil)
    (assert (backend-apply-output-config be heads))
    (pump s)
    (run-check "Disconnect drops tab hit boxes and migrates only the visible residents"
      (and (= 1 (length (engine-list-outputs eng))) (not fp:*tab-bar-hit-boxes*)
           (surface-parked-p entry) (zerop (surface-entry-output-id entry))))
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
        (check-replug s left right c)))))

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
