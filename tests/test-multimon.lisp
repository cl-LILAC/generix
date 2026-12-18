;;;; Run from the checkout after building wlroots, mock, font and pty.
(require :asdf)
(require :sb-posix)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(defpackage #:generix.multimon-test
  (:use #:cl #:generix.hal #:generix.protocol #:generix.tier1 #:generix.session #:generix.windows #:generix.test-helpers)
  (:local-nicknames (#:d #:generix.displays) (#:image #:generix.image)
                    (#:shot #:generix.screenshot-overlay) (#:studio #:generix.image-studio)))
(in-package #:generix.multimon-test)

(defparameter *mock* (uiop:getenvp "GENERIX_MULTIMON_MOCK"))

(defmacro check (description form) `(run-check ,description ,form))

(defun pump (s) (dotimes (i 4) (session-step s :timeout-ms 8)))
(defun panel-at (engine output)
  (let ((rect (engine-front-panel-rect engine)))
    (and (= (aref rect 0) (d:output-x output))
         (= (aref rect 1) (- (+ (d:output-y output) (nth-value 1 (d:output-logical-size output))) (aref rect 3)))
         (= (aref rect 2) (d:output-logical-size output)))))

(defun panel-sample-matches (session id)
  ;; Match opaque BGRA canvas samples against RGBA scanout at the bottom edge.
  (let* ((canvas (generix.session::%session-front-panel-canvas session))
         (sap (generix.canvas:canvas-sap canvas)) (width (generix.canvas:canvas-width canvas))
         (height (generix.canvas:canvas-height canvas)))
    (multiple-value-bind (pixels w h) (backend-capture-rgba (session-backend session) id)
      (assert (and pixels (= width w) (>= h height)))
      (loop for y from 4 below height by 9 sum
        (loop for x from 7 below width by 17
              for src = (* 4 (+ x (* width y)))
              for dst = (* 4 (+ x (* w (+ (- h height) y))))
              count (and (= 255 (sb-sys:sap-ref-8 sap (+ src 3)))
                         (= (aref pixels dst) (sb-sys:sap-ref-8 sap (+ src 2)))
                         (= (aref pixels (+ dst 1)) (sb-sys:sap-ref-8 sap (+ src 1)))
                         (= (aref pixels (+ dst 2)) (sb-sys:sap-ref-8 sap src))))))))

(defun window-pixels (s entry)
  (let* ((backend (session-backend s))
         (engine (session-engine s))
         (selection (shot:capture-active-window-direct s backend engine entry))
         (direct (shot:selection-screenshot selection))
         (studio (studio:capture-window-image s entry)))
    (check "Direct and Studio window captures agree on the pixel rectangle"
      (and (= (image:image-width studio) (image:image-width direct))
           (= (image:image-height studio) (image:image-height direct))
           (equalp (image:image-rgba studio) (image:image-rgba direct))))
    direct))

(defun check-negative-output (s entry)
  (let* ((be (session-backend s))
         (eng (session-engine s))
         (id (surface-entry-output-id entry))
         (output (engine-find-output eng id))
         (x (surface-entry-x entry)) (y (surface-entry-y entry))
         (w (surface-entry-width entry)) (h (surface-entry-height entry))
         (old (engine-focused-output-id eng))
         (ov (shot:make-screenshot-overlay-state)))
    (multiple-value-bind (pixels width height) (backend-capture-rgba be id)
      ;; Independent readback by physical ID. Getting the dimensions right
      ;; alone won't catch accidentally reading the other 800x600 monitor.
      (let* ((expected (image:image-crop (image:make-generix-image width height pixels)
                                         (- x (output-entry-x output)) (- y (output-entry-y output)) w h))
             (actual (window-pixels s entry)))
        (check "The crop on the negative monitor is the Inspector, pixel for pixel"
          (and (minusp x) (minusp y) (equalp (image:image-rgba expected) (image:image-rgba actual))))
        (unwind-protect
             (progn
               (setf (engine-focused-output-id eng) id)
               (shot:screenshot-overlay-open ov s be eng)
               (shot:screenshot-overlay-handle-pointer-button ov x y 272 1)
               (shot:screenshot-overlay-handle-pointer-button ov (+ x w) (+ y h) 272 0)
               (check "The overlay and full-output Studio use the focused monitor"
                 (and (equalp pixels (image:image-rgba (studio:capture-output-image s)))
                      (equalp (image:image-rgba expected)
                              (image:image-rgba (shot:selection-screenshot
                                                 (shot:screenshot-overlay-selection ov)))))))
          (setf (engine-focused-output-id eng) old)
          (shot:screenshot-overlay-close ov))))))

(defun check-transforms (s entry config head)
  ;; Maintain an identical 480x320 logical desktop with 2x backing. The window
  ;; must remain upright at pixel resolution under each wl_output transform.
  (let (reference)
    (dotimes (transform 8)
      (setf (getf head :transform) transform
            (getf head :width) (if (oddp transform) 640 960)
            (getf head :height) (if (oddp transform) 960 640))
      (assert (backend-apply-output-config (session-backend s) config))
      (pump s) (pump s)
      (let ((img (window-pixels s entry)))
        (unless reference (setf reference (image:image-rgba img)))
        (check (format nil "2x capture remains upright and identical under transform ~D" transform)
          (and (= (image:image-width img) (* 2 (surface-entry-width entry)))
               (= (image:image-height img) (* 2 (surface-entry-height entry)))
               (equalp reference (image:image-rgba img))))))))

(defun run-test (s)
  (let* ((eng (session-engine s)) (be (session-backend s))
         (win (invoke-command 'd:open-display-arranger nil)) (app (native-window-app win))
         (first (first (d:arranger-draft app))) (second (second (d:arranger-draft app)))
         (second-id (d:output-id second))
         (one (window-entry (session-listener-win s))) (two (window-entry (session-inspector-win s))))
    (format t "~&Probed heads: ~S~%" (backend-probe-outputs be))
    (check "Two distinct connectors, physical modes and logical geometry"
           (and (= 2 (length (engine-list-outputs eng)) (length (d:arranger-draft app)))
                (search (if *mock* "MOCK-" "HEADLESS-") (d:output-name first))
                (not (equal (d:output-name first) (d:output-name second)))
                (/= (d:output-id first) second-id) (d:output-available-modes second)
                (= 800 (d:output-width second) (d:output-x second))))
    (check "Panel starts on primary" (panel-at eng first))
    (setf (d:output-x second) -800 (d:output-y second) -50)
    (d:arranger-select app second)
    (d:set-front-panel-here app)
    (check "Arranger applies monitor position and panel selection" (eq :pending-confirm (d:arranger-apply app)))
    (pump s)
    (let ((live (find second-id (d::probe-session-outputs) :key #'d:output-id)))
      (check "HAL reads back the committed layout at negative coordinates"
             (and (= -800 (d:output-x live)) (= -50 (d:output-y live)) (panel-at eng live))))
    (unless *mock*
      (let ((wire (uiop:run-program
                   (list "env" (format nil "WAYLAND_DISPLAY=~A" (backend-display-name be)) "wayland-info")
                   :output :string)))
        (check "An independent Wayland client sees output management and the new logical position"
               (and (search "zwlr_output_manager_v1" wire)
                    (search "logical_x: -800, logical_y: -50" wire))))
      (let ((on-host (panel-sample-matches s second-id))
            (on-primary (panel-sample-matches s (d:output-id first))))
        (check "Physical readback shows the Front Panel on the selected monitor"
               (and (> on-host 300) (> on-host (* 2 on-primary))))))
    (invoke-command 'move-window-to-next-output two)
    (pump s)
    (unless *mock* (pump s) (check-negative-output s two))
    (engine-set-layout-mode eng :tiled)
    (let ((gap (truncate (engine-window-gap eng))))
      (check "Each output tiles its own windows and reserves only its own panel"
             (and (= second-id (surface-entry-output-id two))
                  (= (+ -800 gap) (surface-entry-x two)) (= (+ -50 gap) (surface-entry-y two))
                  (= (- 800 gap gap) (surface-entry-width two))
                  (= (- 600 gap gap) (surface-entry-height one))
                  (< (surface-entry-height two) (surface-entry-height one))
                  (< (surface-entry-width one) (surface-entry-width two)))))
    (engine-set-layout-mode eng :tabbed)
    (pump s)
    (check "Each monitor has its own clickable tab strip"
           (let ((left (find two generix.front-panel:*tab-bar-hit-boxes* :key #'generix.canvas:presentation-box-object))
                 (right (find one generix.front-panel:*tab-bar-hit-boxes* :key #'generix.canvas:presentation-box-object)))
             (and left right (minusp (generix.canvas:presentation-box-x left))
                  (plusp (generix.canvas:presentation-box-x right)))))
    (engine-set-layout-mode eng :tiled)
    (invoke-command 'focus-next-output nil)
    (check "Focus crosses back to the primary output"
           (= (d:output-id first) (surface-entry-output-id (generix.session::focused-entry eng))))
    (engine-set-floating eng (surface-entry-id one) t :x 50 :y 50 :width 300 :height 220)
    (generix.session::%begin-window-drag s one :move 80 70)
    (hal-inject-pointer-motion be -500f0 120f0) (pump s)
    (generix.session::%end-window-drag s)
    (check "Pointer drag transfers ownership at the monitor boundary"
           (and (= second-id (surface-entry-output-id one)) (minusp (surface-entry-x one))))
    (engine-set-floating eng (surface-entry-id one) nil)
    (check "Dropping back into tiling divides only the destination output"
           (= (surface-entry-width one) (surface-entry-width two)))
    (let* ((heads (backend-probe-outputs be)) (bad (copy-tree heads)))
      (incf (getf (first bad) :x) 100)
      (setf (getf (second bad) :transform) 99)
      (check "Rejected second head leaves the entire transaction unchanged"
             (and (not (backend-apply-output-config be bad)) (equalp heads (backend-probe-outputs be)))))
    ;; Start a second preview before confirming: timeout restores the original
    ;; physical layout, not the intermediate preview. Let the real clock expire.
    (setf (d:output-y (second (d:arranger-draft app))) -100)
    (check "Reapplying starts a new confirmation deadline" (eq :pending-confirm (d:arranger-apply app)))
    (loop with deadline = (+ (get-internal-real-time) (* 13 internal-time-units-per-second))
          while (and (eq :pending-confirm (d:manager-state d:*display-manager*))
                     (< (get-internal-real-time) deadline))
          do (session-step s :timeout-ms 50))
    (pump s)
    (check "10-second timeout restores both real head positions and original panel host"
           (let ((heads (d::probe-session-outputs)))
             (and (eq :expired (d:manager-last-event d:*display-manager*))
                  (= 800 (d:output-x (second heads))) (zerop (d:output-y (second heads)))
                  (panel-at eng (first heads)))))
    (let* ((original (backend-probe-outputs be)) (custom (copy-tree original)) (head (second custom)))
      (setf (getf head :width) 960 (getf head :height) 640 (getf head :refresh-mhz) 75000
            (getf head :scale) 2f0 (getf head :transform) 1)
      (check "Batch changes physical mode, refresh, scale and transform" (backend-apply-output-config be custom))
      (pump s)
      (let ((current (second (backend-probe-outputs be))) (output (engine-find-output eng second-id)))
        (check "HAL reports physical pixels while Tier 1 tiles in transformed logical pixels"
               (and (= 960 (getf current :width)) (= 640 (getf current :height))
                    (= 75000 (getf current :refresh-mhz)) (= 2 (getf current :scale))
                    (= 1 (getf current :transform)) (= 320 (output-entry-width output))
                    (= 480 (output-entry-height output)))))
      (unless *mock*
        (multiple-value-bind (pixels w h) (backend-capture-rgba be second-id)
          (check "Readback selects the requested physical output" (and pixels (= w 960) (= h 640)))))
      (unless *mock* (check-transforms s two custom head))
      (setf (getf head :enabled) nil)
      (check "Disabling an output succeeds" (backend-apply-output-config be custom))
      (pump s)
      (check "A disabled output is still discoverable and its windows migrate"
             (and (not (getf (second (backend-probe-outputs be)) :enabled))
                  (= 1 (length (engine-list-outputs eng))) (= (surface-entry-output-id two) (d:output-id first))))
      (check "The same connected output can be enabled again" (backend-apply-output-config be original))
      (pump s)
      (check "Re-enabled output rejoins the layout" (engine-find-output eng second-id)))
    (dotimes (i 64) (session-step s :timeout-ms 0))
    (sb-ext:gc :full t)
    (let ((before (sb-ext:get-bytes-consed)))
      (dotimes (i 4096) (session-step s :timeout-ms 0))
      (let ((delta (- (sb-ext:get-bytes-consed) before)))
        (check (format nil "4,096 idle multi-output steps allocated ~D B" delta) (zerop delta))))))

(with-checks ("Multi-monitor")
  (with-temp-dir (dir "multimon-")
    (let ((old (uiop:getenv "GENERIX_HEADLESS_OUTPUTS"))
          (d:*displays-config-path* (merge-pathnames "multimon-empty-profiles.sexp" dir))
          (d:*display-manager* (make-instance 'd:display-manager)))
      (unwind-protect
           (progn (sb-posix:setenv "GENERIX_HEADLESS_OUTPUTS" "2" 1)
                  (let ((s (make-workspace-session :library (if *mock* "build/libhal_mock.so" "build/libhal_wlroots.so")
                                                   :nested-p nil :headless-p t :width 800 :height 600)))
                    (unwind-protect (run-test s) (destroy-desktop-session s))))
        (if old (sb-posix:setenv "GENERIX_HEADLESS_OUTPUTS" old 1) (sb-posix:unsetenv "GENERIX_HEADLESS_OUTPUTS"))))))
