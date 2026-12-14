;;;; Regression tests for Wave 6B: 4K/120 Hz Overview Caching, Motion Shadows
;;;; & Partial Dirty-Rect Rendering (lisp/overview.lisp).
;;;;
;;;; Runs headlessly against a Tier 1 engine with a stub backend (no HAL library
;;;; or full session needed):
;;;;   sbcl --noinform --non-interactive --load tests/test-perf-overview.lisp

(require :sb-posix)
(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system "generix/core"))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-overview-tests
  (:use #:cl #:generix.test-helpers #:generix.protocol #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.theme #:generix.motion
        #:generix.sound #:generix.overview))
(in-package #:generix.perf-overview-tests)

(defmacro check (label &body body)
  `(run-check ,label ,@body))

;;; ---------------------------------------------------------------------------
;;; Deterministic clock, stub backend, and scene helpers
;;; ---------------------------------------------------------------------------

(defvar *now* 1000 "Stand-in monotonic clock in milliseconds.")
(setf *motion-now-fn* (lambda () *now*))
(setf *sound-player-command* nil)

(defclass stub-backend () ()
  (:documentation "Minimal backend stub for headless Tier 1 overview rendering tests."))

(defmethod backend-fbuf-off-ops ((backend stub-backend)) 64)
(defmethod backend-configure-surface ((backend stub-backend) id w h flags)
  (declare (ignore id w h flags))
  nil)
(defmethod backend-focus-surface ((backend stub-backend) seat id)
  (declare (ignore seat id))
  nil)
(defmethod backend-close-surface ((backend stub-backend) id)
  (declare (ignore id))
  nil)
(defmethod backend-destroy-texture ((backend stub-backend) id)
  (declare (ignore id))
  nil)

(defconstant +screen-w+ 1280)
(defconstant +screen-h+ 800)

(defvar *next-texture* 900)

(defun make-test-engine (&key (w +screen-w+) (h +screen-h+))
  (let ((engine (make-tier1-engine (make-instance 'stub-backend))))
    (setf (engine-output-width engine) w
          (engine-output-height engine) h)
    engine))

(defun add-window (engine title &key (activity :dev) (x 40) (y 40) (w 520) (h 360))
  (let ((entry (let ((*window-mapped-hook* nil))
                 (engine-register-native-window engine title :activity activity))))
    (setf (surface-entry-texture-id entry) (incf *next-texture*)
          (surface-entry-x entry) x
          (surface-entry-y entry) y
          (surface-entry-width entry) w
          (surface-entry-height entry) h)
    entry))

(defun make-multi-window-scene (&key (dev-count 6) (web-count 2) (w +screen-w+) (h +screen-h+))
  "Create an engine with DEV-COUNT windows in :DEV and WEB-COUNT windows in :WEB."
  (let ((engine (make-test-engine :w w :h h)))
    (loop for i below dev-count do
      (add-window engine (format nil "Dev Window ~D" i)
                  :activity :dev
                  :x (+ 20 (* (mod i 3) 400))
                  :y (+ 30 (* (floor i 3) 340))
                  :w 380 :h 300))
    (loop for i below web-count do
      (add-window engine (format nil "Web Window ~D" i)
                  :activity :web
                  :x (+ 40 (* i 440))
                  :y 60 :w 420 :h 320))
    engine))

(defun settle (ov engine &optional (ms 400))
  (incf *now* ms)
  (overview-step ov engine)
  (overview-step ov engine))

(defun open-settled (ov engine)
  (overview-open ov engine)
  (settle ov engine))

(defun set-zoom-exact (value)
  "Force the mission-control motion value to exact single-float VALUE."
  (let ((v (float value 1f0)))
    (motion-start :mission-control v v :profile :instant)))

(defun pixel-at (canvas x y)
  (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ (* y (canvas-width canvas)) x))))

(defun painted-count (canvas)
  (loop for i below (* (canvas-width canvas) (canvas-height canvas))
        count (/= 0 (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 i)))))

(defun canvases-equal-p (a b)
  "True when A and B have identical dimensions and bit-for-bit identical pixels."
  (and (= (canvas-width a) (canvas-width b))
       (= (canvas-height a) (canvas-height b))
       (let ((w (canvas-width a))
             (h (canvas-height a))
             (sa (canvas-sap a))
             (sb (canvas-sap b)))
         (dotimes (y h t)
           (let ((row (* y w)))
             (dotimes (x w)
               (let ((off (* 4 (+ row x))))
                 (unless (= (sb-sys:sap-ref-32 sa off)
                            (sb-sys:sap-ref-32 sb off))
                   (return-from canvases-equal-p nil)))))))))

(defun render-reference-chrome (ov engine canvas theme)
  "Ground-truth full uncached render calling render-stage / render-strip / render-drag
directly without strip caching or partial clipping."
  (let* ((theme (or theme (active-theme)))
         (chrome (theme-chrome-ramp theme))
         (active (theme-active-ramp theme))
         (zoom (overview-zoom))
         (shown (max 0f0 (min 1f0 zoom)))
         (off-x (- (generix.overview::ov-output-x ov)))
         (off-y (- (generix.overview::ov-output-y ov)))
         (strip-y (generix.overview::px (generix.overview::snap (* (- zoom 1f0) generix.overview::+strip-h+))))
         (scrim (logior generix.overview::+scrim-rgb+
                        (generix.overview::px (* generix.overview::+scrim-alpha+ shown)))))
    (canvas-clear canvas scrim)
    (generix.overview::render-stage ov engine canvas theme chrome active zoom off-x off-y)
    (generix.overview::render-strip ov canvas theme chrome active off-x (+ off-y strip-y))
    (generix.overview::render-drag ov canvas theme off-x off-y)
    canvas))

(defun card-centre (card)
  (multiple-value-bind (x y w h) (overview-window-card-target card)
    (values (+ x (floor w 2)) (+ y (floor h 2)))))

(defun strip-card-for (ov activity)
  (loop for i below (overview-activity-count ov)
        for card = (overview-activity-card ov i)
        when (eq (overview-activity-card-activity card) activity)
          return card))

(defun strip-card-centre (card)
  (multiple-value-bind (x y w h) (overview-activity-card-rect card)
    (values (+ x (floor w 2)) (+ y (floor h 2)))))

(defun move-pointer (ov engine x y)
  (overview-handle-pointer-motion ov engine (float x 1f0) (float y 1f0)))

(defun press-button (ov engine x y state)
  (overview-handle-pointer-button ov engine (float x 1f0) (float y 1f0) 272 state))

;;; ---------------------------------------------------------------------------
;;; 1. Cached Activity Strip Offscreen Canvas
;;; ---------------------------------------------------------------------------

(defun test-strip-cache ()
  (let ((engine (make-multi-window-scene :dev-count 4 :web-count 2))
        (ov (make-overview-state))
        (canvas (make-rgba-canvas +screen-w+ +screen-h+))
        (ref (make-rgba-canvas +screen-w+ +screen-h+))
        (theme (find-theme :motif-crimson)))
    (unwind-protect
         (progn
           (motion-clear-all)
           (overview-open ov engine)
           ;; Step through 4 zoom levels (including negative strip-y top clipping)
           ;; and verify the strip is rendered ONCE and reused via blit!
           (set-zoom-exact 0.25f0)
           (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
             (check "Zoom 0.25 full repaint returns (canvas nil nil nil nil)"
               (and (eq ret canvas) (null dx) (null dy) (null dw) (null dh))))
           (let ((strip-c0 (generix.overview::ov-strip-canvas ov)))
             (check "First render allocates strip-canvas and renders strip exactly once"
               (and strip-c0
                    (= +screen-w+ (canvas-width strip-c0))
                    (= generix.overview::+strip-h+ (canvas-height strip-c0))
                    (= 1 (generix.overview::ov-strip-render-count ov))))

             ;; Zoom 0.50 (strip-y = -56, clipped at top) -> strip cache HIT + exact pixel parity!
             (set-zoom-exact 0.50f0)
             (overview-render-chrome ov engine canvas theme)
             (render-reference-chrome ov engine ref theme)
             (check "Zoom 0.50 reuses cached strip-canvas without re-rendering"
               (and (eq strip-c0 (generix.overview::ov-strip-canvas ov))
                    (= 1 (generix.overview::ov-strip-render-count ov))))
             (check "Negative strip-y (-56) cached strip blit is bit-for-bit identical to direct render"
               (canvases-equal-p canvas ref))

             ;; Zoom 0.80 -> still cache HIT!
             (set-zoom-exact 0.80f0)
             (overview-render-chrome ov engine canvas theme)
             (check "Zoom 0.80 still hits strip cache (render count remains 1)"
               (= 1 (generix.overview::ov-strip-render-count ov)))

             ;; Zoom 1.00 (settled, strip-y = 0) -> still cache HIT + exact pixel parity!
             (set-zoom-exact 1.0f0)
             (overview-render-chrome ov engine canvas theme)
             (render-reference-chrome ov engine ref theme)
             (check "Settled zoom 1.00 still hits strip cache and matches direct render bit-for-bit"
               (and (eq strip-c0 (generix.overview::ov-strip-canvas ov))
                    (= 1 (generix.overview::ov-strip-render-count ov))
                    (canvases-equal-p canvas ref)))

             ;; Hovering between window cards on the stage must NOT rebuild strip cache!
             (multiple-value-bind (cx cy) (card-centre (overview-window-card ov 0))
               (move-pointer ov engine cx cy))
             (overview-render-chrome ov engine canvas theme)
             (multiple-value-bind (cx cy) (card-centre (overview-window-card ov 1))
               (move-pointer ov engine cx cy))
             (overview-render-chrome ov engine canvas theme)
             (check "Hovering stage window cards keeps strip cache hot (render count still 1)"
               (= 1 (generix.overview::ov-strip-render-count ov)))

             ;; Hovering an activity card in the strip invalidates & rebuilds strip cache!
             (multiple-value-bind (sx sy) (strip-card-centre (strip-card-for ov :web))
               (move-pointer ov engine sx sy))
             (overview-render-chrome ov engine canvas theme)
             (check "Hovering :WEB strip card invalidates strip cache (render count increments to 2)"
               (= 2 (generix.overview::ov-strip-render-count ov)))

             ;; Resizing output/canvas reallocates strip-canvas cleanly.
             (let ((big-canvas (make-rgba-canvas 1600 900)))
               (unwind-protect
                    (progn
                      (overview-compute-layout ov engine 0 0 1600 900)
                      (overview-render-chrome ov engine big-canvas theme)
                      (check "Resizing to 1600x900 rebuilds strip-canvas to width 1600"
                        (and (generix.overview::ov-strip-canvas ov)
                             (= 1600 (canvas-width (generix.overview::ov-strip-canvas ov)))
                             (= 3 (generix.overview::ov-strip-render-count ov)))))
                 (destroy-rgba-canvas big-canvas))))

           ;; Closing overview frees strip-canvas cleanly.
           (overview-close ov engine)
           (settle ov engine)
           (check "Finishing overview close releases strip-canvas (NIL)"
             (null (generix.overview::ov-strip-canvas ov)))

           ;; Rendering closed overview clears canvas to transparent and keeps caches released.
           (canvas-clear canvas #x334455FF)
           (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
             (check "Closed overview-render-chrome clears canvas and returns full-repaint contract"
               (and (eq ret canvas) (null dx) (null dy) (null dw) (null dh)
                    (zerop (painted-count canvas))
                    (null (generix.overview::ov-strip-canvas ov)))))

           ;; Explicit overview-release-caches releases strip-canvas cleanly and is idempotent.
           (open-settled ov engine)
           (overview-render-chrome ov engine canvas theme)
           (check "Explicit overview-release-caches frees strip-canvas and is idempotent"
             (and (not (null (generix.overview::ov-strip-canvas ov)))
                  (eq ov (overview-release-caches ov))
                  (null (generix.overview::ov-strip-canvas ov))
                  (eq ov (overview-release-caches ov))
                  (null (generix.overview::ov-strip-canvas ov))))
           (overview-close ov engine)
           (settle ov engine))
      (overview-release-caches ov)
      (destroy-rgba-canvas canvas)
      (destroy-rgba-canvas ref))))

;;; ---------------------------------------------------------------------------
;;; 2. Lightweight Motion Shadow (< 0.99) vs Full Drop Shadow (Settled)
;;; ---------------------------------------------------------------------------

(defun test-motion-shadows ()
  (let ((engine (make-multi-window-scene :dev-count 4 :web-count 1))
        (ov (make-overview-state))
        (canvas (make-rgba-canvas +screen-w+ +screen-h+))
        (ref (make-rgba-canvas +screen-w+ +screen-h+))
        (theme (find-theme :motif-crimson)))
    (unwind-protect
         (progn
           (motion-clear-all)
           (overview-open ov engine)
           ;; Ensure no card is hovered so reticles don't overlap shadow probe points.
           (setf (generix.overview::ov-hovered-window-id ov) 0)

           ;; Mid-flight at zoom = 0.50 -> lightweight motion shadow active.
           (set-zoom-exact 0.50f0)
           (overview-render-chrome ov engine canvas theme)
           (let* ((card (overview-window-card ov 0))
                  (zoom 0.50f0)
                  (scrim-px (pixel-at canvas 2 (- +screen-h+ 3))))
             (multiple-value-bind (x y w h) (generix.overview::card-pixels-at card zoom)
               (multiple-value-bind (fx fy fw fh) (generix.overview::frame-of x y w h)
                 (declare (ignore fh))
                 (let ((inner-shadow-px (pixel-at canvas (+ fx fw 1) (+ fy 10)))
                       (outer-skirt-px  (pixel-at canvas (+ fx fw 5) (+ fy 10)))
                       (left-skirt-px   (pixel-at canvas (- fx 1) (+ fy 10)))
                       (hole-px         (pixel-at canvas (+ x (floor w 2)) (+ y (floor h 2)))))
                   (check "zoom=0.50 uses lightweight motion shadow (inner 4px strip painted, outer/left skirt skipped, hole clear)"
                     (and (generix.overview::ov-last-render-motion-shadow-p ov)
                          (/= inner-shadow-px scrim-px)
                          (> (ldb (byte 8 24) inner-shadow-px) (ldb (byte 8 24) scrim-px))
                          (= outer-skirt-px scrim-px)
                          (= left-skirt-px scrim-px)
                          (zerop hole-px)))))))

           ;; Transition to settled zoom = 1.00 -> full rich canvas-fill-drop-shadow!
           (set-zoom-exact 1.0f0)
           (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
             (render-reference-chrome ov engine ref theme)
             (let* ((card (overview-window-card ov 0))
                    (scrim-px (pixel-at canvas 2 (- +screen-h+ 3))))
               (multiple-value-bind (fx fy fw fh) (overview-window-card-frame card)
                 (declare (ignore fh))
                 (let ((outer-skirt-px (pixel-at canvas (+ fx fw 5) (+ fy 10)))
                       (left-skirt-px  (pixel-at canvas (- fx 1) (+ fy 10))))
                   (check "Transition zoom 0.50 -> 1.00 forces full repaint with full drop shadow (outer & left skirts active)"
                     (and (eq ret canvas) (null dx) (null dy) (null dw) (null dh)
                          (not (generix.overview::ov-last-render-motion-shadow-p ov))
                          (/= outer-skirt-px scrim-px)
                          (/= left-skirt-px scrim-px)
                          (canvases-equal-p canvas ref)))))))

           ;; Spring settle via overview-step marks dirty on moving -> settled transition.
           (overview-close ov engine)
           (settle ov engine)
           (let ((orig-profile (setting-value :ui-motion-profile)))
             (unwind-protect
                  (progn
                    (setf (setting-value :ui-motion-profile :by :test) :snappy)
                    (overview-open ov engine)
                    (incf *now* 40)
                    (overview-step ov engine)
                    (overview-render-chrome ov engine canvas theme)
                    (check "Mid-flight spring frame records motion-shadow-p = T"
                      (and (< (overview-zoom) 0.99f0)
                           (generix.overview::ov-last-render-motion-shadow-p ov)))
                    (incf *now* 300)
                    (overview-step ov engine)
                    (check "Settling frame marks overview-dirty-p = T so final full drop shadow paints"
                      (and (>= (overview-zoom) 0.99f0)
                           (overview-dirty-p ov)))
                    (overview-render-chrome ov engine canvas theme)
                    (render-reference-chrome ov engine ref theme)
                    (check "Final settled frame after spring renders exact full drop shadows"
                      (and (not (generix.overview::ov-last-render-motion-shadow-p ov))
                           (canvases-equal-p canvas ref))))
               (setf (setting-value :ui-motion-profile :by :test) orig-profile)))
           (overview-close ov engine)
           (settle ov engine))
      (overview-release-caches ov)
      (destroy-rgba-canvas canvas)
      (destroy-rgba-canvas ref))))

;;; ---------------------------------------------------------------------------
;;; 3. Partial Dirty-Rect Rendering & Bit-for-Bit Pixel Parity
;;; ---------------------------------------------------------------------------

(defun test-partial-dirty-rects ()
  (let* ((engine (make-multi-window-scene :dev-count 6 :web-count 2))
         (ov (make-overview-state))
         (canvas (make-rgba-canvas +screen-w+ +screen-h+))
         (ref (make-rgba-canvas +screen-w+ +screen-h+))
         (theme (find-theme :motif-crimson))
         (full-area (* +screen-w+ +screen-h+)))
    (unwind-protect
         (progn
           (motion-clear-all)
           (open-settled ov engine)

           ;; Initial settled frame -> full repaint (nil nil nil nil)
           (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
             (render-reference-chrome ov engine ref theme)
             (check "Initial settled overview-render-chrome returns full repaint with pixel parity"
               (and (eq ret canvas) (null dx) (null dy) (null dw) (null dh)
                    (canvases-equal-p canvas ref))))

           ;; Unchanged settled frame -> (canvas 0 0 0 0) and 0 B steady-state allocation!
           (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
             (check "Unchanged settled frame returns (values canvas 0 0 0 0)"
               (and (eq ret canvas) (= dx 0) (= dy 0) (= dw 0) (= dh 0))))
           (dotimes (i 16) (overview-render-chrome ov engine canvas theme))
           (sb-ext:gc :full t)
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 512)
               (overview-render-chrome ov engine canvas theme))
             (let ((bytes (- (sb-ext:get-bytes-consed) before)))
               (check (format nil "512 idle settled overview-render-chrome calls allocate 0 B (~D B)" bytes)
                 (zerop bytes))))

           ;; Clear any initial focus hover onto backdrop so card 0 hover is a clean 0 -> card0 transition.
           (multiple-value-bind (sx sy sw sh) (overview-stage-bounds ov)
             (declare (ignore sw))
             (move-pointer ov engine (+ sx 2) (+ sy sh -2))
             (overview-render-chrome ov engine canvas theme))

           ;; Hover card 0 -> card 1 (stationary adjacent cards in 3x2 grid)
           (let ((card0 (overview-window-card ov 0))
                 (card1 (overview-window-card ov 1)))
             (multiple-value-bind (x0 y0) (card-centre card0)
               (move-pointer ov engine x0 y0))
             (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
               (render-reference-chrome ov engine ref theme)
               (check "Hovering card 0 returns tight partial dirty rect (< 50% area) with bit-for-bit parity"
                 (and (eq ret canvas)
                      (integerp dx) (integerp dy) (plusp dw) (plusp dh)
                      (< (* dw dh) (floor full-area 2))
                      (canvases-equal-p canvas ref))))

             (let ((strip-renders-before (generix.overview::ov-strip-render-count ov)))
               (multiple-value-bind (x1 y1) (card-centre card1)
                 (move-pointer ov engine x1 y1))
               (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
                 (render-reference-chrome ov engine ref theme)
                 (check "Hover transition card 0 -> card 1 returns partial dirty rect (< 50%), skips strip rebuild, bit-for-bit parity"
                   (and (eq ret canvas)
                        (integerp dx) (integerp dy) (plusp dw) (plusp dh)
                        (< (* dw dh) (floor full-area 2))
                        (= strip-renders-before (generix.overview::ov-strip-render-count ov))
                        (canvases-equal-p canvas ref)))))

             ;; Hovering the close button on already-hovered card 1
             (multiple-value-bind (cx cy cw ch) (overview-window-card-close-rect card1)
               (move-pointer ov engine (+ cx (floor cw 2)) (+ cy (floor ch 2))))
             (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
               (render-reference-chrome ov engine ref theme)
               (check "Hovering card 1 close button returns tight single-card dirty rect (< 25%) with bit-for-bit parity"
                 (and (eq ret canvas)
                      (integerp dx) (integerp dy) (plusp dw) (plusp dh)
                      (< (* dw dh) (floor full-area 4))
                      (canvases-equal-p canvas ref)))))

           ;; Hovering an Activity card in the strip (:web -> :docs -> New card)
           (multiple-value-bind (sx sy sw sh) (overview-stage-bounds ov)
             (declare (ignore sw))
             ;; Move to backdrop first so stage hover clears cleanly.
             (move-pointer ov engine (+ sx 2) (+ sy sh -2))
             (overview-render-chrome ov engine canvas theme))
           (let ((strip-renders-before (generix.overview::ov-strip-render-count ov)))
             (multiple-value-bind (ax ay) (strip-card-centre (strip-card-for ov :web))
               (move-pointer ov engine ax ay))
             (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
               (render-reference-chrome ov engine ref theme)
               (check "Hovering :WEB card in strip returns strip-only partial dirty rect (< 20%) with bit-for-bit parity"
                 (and (eq ret canvas)
                      (integerp dx) (integerp dy) (plusp dw) (plusp dh)
                      (< dy generix.overview::+strip-h+)
                      (< (* dw dh) (floor full-area 5))
                      (= (1+ strip-renders-before) (generix.overview::ov-strip-render-count ov))
                      (canvases-equal-p canvas ref)))))

           (multiple-value-bind (ax ay) (strip-card-centre (strip-card-for ov :docs))
             (move-pointer ov engine ax ay))
           (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
             (render-reference-chrome ov engine ref theme)
             (check "Hovering :DOCS card in strip returns strip-only partial dirty rect with bit-for-bit parity"
               (and (eq ret canvas)
                    (integerp dx) (integerp dy) (plusp dw) (plusp dh)
                    (< (* dw dh) (floor full-area 5))
                    (canvases-equal-p canvas ref))))

           (let ((new-card (overview-activity-card ov (overview-activity-count ov))))
             (multiple-value-bind (nx ny) (strip-card-centre new-card)
               (move-pointer ov engine nx ny))
             (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
               (render-reference-chrome ov engine ref theme)
               (check "Hovering New card in strip returns strip-only partial dirty rect with bit-for-bit parity"
                 (and (eq ret canvas)
                      (integerp dx) (integerp dy) (plusp dw) (plusp dh)
                      (< (* dw dh) (floor full-area 5))
                      (canvases-equal-p canvas ref)))))

           ;; Dragging a window card across stage and onto Activity strip cards!
           (let ((card0 (overview-window-card ov 0)))
             (multiple-value-bind (x0 y0) (card-centre card0)
               (move-pointer ov engine x0 y0)
               (overview-render-chrome ov engine canvas theme)
               ;; Press and drag +30px to cross threshold -> card0 becomes dark well + drag overlay appears.
               (press-button ov engine x0 y0 1)
               (move-pointer ov engine (+ x0 30) y0)
               (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
                 (render-reference-chrome ov engine ref theme)
                 (check "Starting card drag returns partial dirty rect (< 50%) with bit-for-bit parity"
                   (and (overview-drag-moved-p ov)
                        (eq ret canvas)
                        (integerp dx) (integerp dy) (plusp dw) (plusp dh)
                        (< (* dw dh) (floor full-area 2))
                        (canvases-equal-p canvas ref))))

               ;; Drag motion on stage (+40px) -> tiny partial rect covering old+new drag overlay only!
               (let ((strip-renders-before (generix.overview::ov-strip-render-count ov)))
                 (move-pointer ov engine (+ x0 70) (- y0 20))
                 (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
                   (render-reference-chrome ov engine ref theme)
                   (check "Drag motion on stage returns tiny partial rect (< 20%), no strip rebuild, bit-for-bit parity"
                     (and (eq ret canvas)
                          (integerp dx) (integerp dy) (plusp dw) (plusp dh)
                          (< (* dw dh) (floor full-area 5))
                          (= strip-renders-before (generix.overview::ov-strip-render-count ov))
                          (canvases-equal-p canvas ref)))))

               ;; Move drag up near the strip, then directly over :DOCS Activity card!
               (multiple-value-bind (ax ay) (strip-card-centre (strip-card-for ov :docs))
                 (move-pointer ov engine ax (+ ay 90))
                 (overview-render-chrome ov engine canvas theme)
                 (move-pointer ov engine ax ay)
                 (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
                   (render-reference-chrome ov engine ref theme)
                   (check "Dragging card onto :DOCS strip target returns partial dirty rect (< 50%) with bit-for-bit parity"
                     (and (eq ret canvas)
                          (integerp dx) (integerp dy) (plusp dw) (plusp dh)
                          (< (* dw dh) (floor full-area 2))
                          (canvases-equal-p canvas ref))))

                 ;; Drag onto New card in strip!
                 (let ((new-card (overview-activity-card ov (overview-activity-count ov))))
                   (multiple-value-bind (nx ny) (strip-card-centre new-card)
                     (move-pointer ov engine nx ny)
                     (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
                       (render-reference-chrome ov engine ref theme)
                       (check "Dragging card onto New strip card returns partial dirty rect (< 50%) with bit-for-bit parity"
                         (and (eq ret canvas)
                              (integerp dx) (integerp dy) (plusp dw) (plusp dh)
                              (< (* dw dh) (floor full-area 2))
                              (canvases-equal-p canvas ref))))))

                 ;; Release drag over stage (cancels drop, restores card 0 transparent hole)
                 (move-pointer ov engine (+ x0 20) y0)
                 (overview-render-chrome ov engine canvas theme)
                 (press-button ov engine (+ x0 20) y0 0)
                 (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme)
                   (render-reference-chrome ov engine ref theme)
                   (check "Releasing drag over stage restores hole via partial dirty rect with bit-for-bit parity"
                     (and (not (overview-drag-moved-p ov))
                          (eq ret canvas)
                          (integerp dx) (integerp dy) (plusp dw) (plusp dh)
                          (< (* dw dh) (floor full-area 2))
                          (canvases-equal-p canvas ref)))))))

           (overview-close ov engine)
           (settle ov engine))
      (overview-release-caches ov)
      (destroy-rgba-canvas canvas)
      (destroy-rgba-canvas ref))))

;;; ---------------------------------------------------------------------------
;;; 4. Full Repaint Fallbacks & API Contract
;;; ---------------------------------------------------------------------------

(defun test-full-repaint-fallbacks ()
  (let ((engine (make-multi-window-scene :dev-count 4 :web-count 2))
        (ov (make-overview-state))
        (canvas (make-rgba-canvas +screen-w+ +screen-h+))
        (canvas2 (make-rgba-canvas +screen-w+ +screen-h+))
        (ref (make-rgba-canvas +screen-w+ +screen-h+))
        (theme1 (find-theme :motif-crimson))
        (theme2 (find-theme :amiga-wb3)))
    (unwind-protect
         (progn
           (motion-clear-all)
           (open-settled ov engine)
           (overview-render-chrome ov engine canvas theme1)

           ;; Activity switch (:dev -> :web) must trigger full repaint.
           (multiple-value-bind (ax ay) (strip-card-centre (strip-card-for ov :web))
             (move-pointer ov engine ax ay)
             (press-button ov engine ax ay 1)
             (press-button ov engine ax ay 0))
           (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme1)
             (render-reference-chrome ov engine ref theme1)
             (check "Activity switch triggers full repaint (nil nil nil nil) with bit-for-bit parity"
               (and (eq :web (overview-selected-activity ov))
                    (eq ret canvas) (null dx) (null dy) (null dw) (null dh)
                    (canvases-equal-p canvas ref))))

           ;; Theme change triggers full repaint and rebuilds strip cache.
           (let ((strip-renders-before (generix.overview::ov-strip-render-count ov)))
             (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas theme2)
               (render-reference-chrome ov engine ref theme2)
               (check "Theme change triggers full repaint, rebuilds strip cache, and matches bit-for-bit"
                 (and (eq ret canvas) (null dx) (null dy) (null dw) (null dh)
                      (= (1+ strip-renders-before) (generix.overview::ov-strip-render-count ov))
                      (canvases-equal-p canvas ref)))))

           ;; Passing a fresh canvas triggers full repaint (never skips into uninitialized pixels).
           (canvas-clear canvas2 #x112233FF)
           (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas2 theme2)
             (render-reference-chrome ov engine ref theme2)
             (check "Fresh canvas triggers full repaint and matches bit-for-bit"
               (and (eq ret canvas2) (null dx) (null dy) (null dw) (null dh)
                    (canvases-equal-p canvas2 ref))))

           ;; Zoom change triggers full repaint and activates motion shadow.
           (set-zoom-exact 0.60f0)
           (multiple-value-bind (ret dx dy dw dh) (overview-render-chrome ov engine canvas2 theme2)
             (check "Zoom change (1.0 -> 0.6) triggers full repaint and enables motion shadow"
               (and (eq ret canvas2) (null dx) (null dy) (null dw) (null dh)
                    (generix.overview::ov-last-render-motion-shadow-p ov))))

           ;; Exported symbol docstring contract (keeps test-wave-k3 happy).
           (check "OVERVIEW-RELEASE-CACHES is exported from GENERIX.OVERVIEW with a docstring"
             (multiple-value-bind (sym status) (find-symbol "OVERVIEW-RELEASE-CACHES" '#:generix.overview)
               (and (eq status :external)
                    (fboundp sym)
                    (stringp (documentation sym 'function)))))

           (overview-close ov engine)
           (settle ov engine))
      (overview-release-caches ov)
      (destroy-rgba-canvas canvas)
      (destroy-rgba-canvas canvas2)
      (destroy-rgba-canvas ref))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("Wave 6B Overview 4K Caching, Motion Shadows & Partial Dirty-Rects")
  (test-strip-cache)
  (test-motion-shadows)
  (test-partial-dirty-rects)
  (test-full-repaint-fallbacks))
