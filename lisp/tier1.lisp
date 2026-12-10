(in-package #:lisp-de.tier1)

(defconstant +max-managed-surfaces+ 256)

(defstruct surface-entry
  (id 0 :type (unsigned-byte 64))
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (width 0 :type (unsigned-byte 32))
  (height 0 :type (unsigned-byte 32))
  (active-p nil :type boolean)
  (app-id "" :type simple-string)
  (title "" :type simple-string))

(defstruct (tier1-engine (:constructor %make-tier1-engine)
                         (:conc-name engine-))
  (backend nil)
  (fbuf-off-ops 0 :type (unsigned-byte 32))
  (arena nil)
  (layout-hook nil :type guarded-hook)
  (frame-count 0 :type (unsigned-byte 64))
  (last-gc-bytes 0 :type (unsigned-byte 64))
  (last-arena-bytes 0 :type (unsigned-byte 64))
  (emergency-triggered-p nil :type boolean)
  (output-id 0 :type (unsigned-byte 64))
  (output-width 1920 :type (unsigned-byte 32))
  (output-height 1080 :type (unsigned-byte 32))
  (surface-count 0 :type fixnum)
  (surfaces (make-array +max-managed-surfaces+) :type simple-vector)
  (overlay-texture 0 :type (unsigned-byte 64))
  (overlay-rect (make-array 4 :element-type 'single-float :initial-element 0.0f0)
                :type (simple-array single-float (4)))
  (highlighted-surface-id 0 :type (unsigned-byte 64))
  (focused-surface-id 0 :type (unsigned-byte 64))
  (layout-mode :tiled :type symbol)
  (window-gap 12.0f0 :type single-float)
  (pointer-x 0.0f0 :type single-float)
  (pointer-y 0.0f0 :type single-float)
  (input-callback nil))

;;; ---------------------------------------------------------------------------
;;; Default Built-In Safe Layout (Also serves as Circuit Breaker Fallback)
;;; ---------------------------------------------------------------------------

(declaim (inline %emit-window-chrome))
(defun %emit-window-chrome (engine fbuf-sap off-ops sid x y w h)
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (type (unsigned-byte 64) sid)
           (type single-float x y w h)
           (optimize (speed 3) (safety 1)))
  (let* ((hl-p (= sid (engine-highlighted-surface-id engine)))
         (foc-p (= sid (engine-focused-surface-id engine)))
         (bw (cond (hl-p 4.0f0) (foc-p 3.0f0) (t 2.0f0)))
         (border-col (cond (hl-p #xE0AF68FF)   ;; Bright amber hover highlight!
                           (foc-p #x7DCFFFFF)  ;; Electric cyan focused border
                           (t #x64B5F6FF))))   ;; Classic cool blue
    (frame-buffer-emit-rect fbuf-sap off-ops
                            (- x bw) (- y bw) (+ w (* 2.0f0 bw)) (+ h (* 2.0f0 bw))
                            :fill-rgba #x1A1F2CFF
                            :border-rgba border-col
                            :border-w bw)))

(defun default-tiled-layout (engine fbuf-sap)
  "Side-by-side equal-width tiling layout. Uses per-frame arena for scratch geometry
and writes flat draw ops directly to FBUF-SAP with zero GC-heap consing."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (optimize (speed 3) (safety 1)))
  (let* ((off-ops (engine-fbuf-off-ops engine))
         (out-w (float (engine-output-width engine) 1.0f0))
         (out-h (float (engine-output-height engine) 1.0f0))
         (ov-tex (engine-overlay-texture engine))
         (ov-rect (engine-overlay-rect engine))
         (has-ov (/= ov-tex +hal-handle-null+))
         (work-h (if has-ov
                     (max 120.0f0 (- out-h (aref ov-rect 3) 8.0f0))
                     out-h))
         (n (engine-surface-count engine))
         (active-n 0)
         (surfaces (engine-surfaces engine)))
    (declare (type fixnum n active-n))
    (dotimes (i n)
      (when (surface-entry-active-p (the surface-entry (svref surfaces i)))
        (incf active-n)))
    (frame-buffer-emit-clear fbuf-sap off-ops #x11151EFF)
    (when (> active-n 0)
      (let* ((rects (make-array (* active-n 4) :element-type 'single-float))
             (gap (engine-window-gap engine))
             (tile-w (/ (- out-w (* gap (float (1+ active-n) 1.0f0)))
                        (float active-n 1.0f0)))
             (tile-h (- work-h (* 2.0f0 gap)))
             (slot-i 0))
        (declare (type fixnum slot-i))
        (dotimes (i n)
          (let ((entry (the surface-entry (svref surfaces i))))
            (when (surface-entry-active-p entry)
              (let ((base (* slot-i 4))
                    (x (+ gap (* (float slot-i 1.0f0) (+ tile-w gap)))))
                (setf (aref rects (+ base 0)) x
                      (aref rects (+ base 1)) gap
                      (aref rects (+ base 2)) tile-w
                      (aref rects (+ base 3)) tile-h)
                (%emit-window-chrome engine fbuf-sap off-ops
                                     (surface-entry-id entry) x gap tile-w tile-h)
                (incf slot-i)))))
        (setf slot-i 0)
        (dotimes (i n)
          (let ((entry (the surface-entry (svref surfaces i))))
            (when (surface-entry-active-p entry)
              (let* ((base (* slot-i 4))
                     (x (aref rects (+ base 0)))
                     (y (aref rects (+ base 1)))
                     (w (aref rects (+ base 2)))
                     (h (aref rects (+ base 3))))
                (frame-buffer-emit-foreign-surface fbuf-sap off-ops
                                                   (surface-entry-id entry)
                                                   x y w h)
                (incf slot-i)))))))
    (when has-ov
      (frame-buffer-emit-textured-quad fbuf-sap off-ops ov-tex
                                       (aref ov-rect 0) (aref ov-rect 1)
                                       (aref ov-rect 2) (aref ov-rect 3)))
    t))

(defun master-stack-layout (engine fbuf-sap)
  "Master-stack tiling layout (62% master left, stacked right).
Hot-swappable at runtime into ENGINE-LAYOUT-HOOK with zero GC-heap consing."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (optimize (speed 3) (safety 1)))
  (let* ((off-ops (engine-fbuf-off-ops engine))
         (out-w (float (engine-output-width engine) 1.0f0))
         (out-h (float (engine-output-height engine) 1.0f0))
         (ov-tex (engine-overlay-texture engine))
         (ov-rect (engine-overlay-rect engine))
         (has-ov (/= ov-tex +hal-handle-null+))
         (work-h (if has-ov
                     (max 120.0f0 (- out-h (aref ov-rect 3) 8.0f0))
                     out-h))
         (n (engine-surface-count engine))
         (active-n 0)
         (surfaces (engine-surfaces engine)))
    (declare (type fixnum n active-n))
    (dotimes (i n)
      (when (surface-entry-active-p (the surface-entry (svref surfaces i)))
        (incf active-n)))
    (frame-buffer-emit-clear fbuf-sap off-ops #x12101EFF)
    (when (> active-n 0)
      (let* ((rects (make-array (* active-n 4) :element-type 'single-float))
             (gap (engine-window-gap engine))
             (inner-w (- out-w (* 2.0f0 gap)))
             (inner-h (- work-h (* 2.0f0 gap)))
             (master-w (if (= active-n 1) inner-w (* (- inner-w gap) 0.62f0)))
             (stack-w (if (= active-n 1) 0.0f0 (- inner-w master-w gap)))
             (stack-n (max 1 (1- active-n)))
             (stack-h (if (= active-n 1)
                          inner-h
                          (/ (- inner-h (* gap (float (1- stack-n) 1.0f0)))
                             (float stack-n 1.0f0))))
             (slot-i 0))
        (declare (type fixnum slot-i stack-n))
        (dotimes (i n)
          (let ((entry (the surface-entry (svref surfaces i))))
            (when (surface-entry-active-p entry)
              (let ((base (* slot-i 4)))
                (if (= slot-i 0)
                    (setf (aref rects (+ base 0)) gap
                          (aref rects (+ base 1)) gap
                          (aref rects (+ base 2)) master-w
                          (aref rects (+ base 3)) inner-h)
                    (let* ((si (1- slot-i))
                           (sx (+ gap master-w gap))
                           (sy (+ gap (* (float si 1.0f0) (+ stack-h gap)))))
                      (setf (aref rects (+ base 0)) sx
                            (aref rects (+ base 1)) sy
                            (aref rects (+ base 2)) stack-w
                            (aref rects (+ base 3)) stack-h)))
                (%emit-window-chrome engine fbuf-sap off-ops
                                     (surface-entry-id entry)
                                     (aref rects (+ base 0))
                                     (aref rects (+ base 1))
                                     (aref rects (+ base 2))
                                     (aref rects (+ base 3)))
                (incf slot-i)))))
        (setf slot-i 0)
        (dotimes (i n)
          (let ((entry (the surface-entry (svref surfaces i))))
            (when (surface-entry-active-p entry)
              (let* ((base (* slot-i 4)))
                (frame-buffer-emit-foreign-surface fbuf-sap off-ops
                                                   (surface-entry-id entry)
                                                   (aref rects (+ base 0))
                                                   (aref rects (+ base 1))
                                                   (aref rects (+ base 2))
                                                   (aref rects (+ base 3)))
                (incf slot-i)))))))
    (when has-ov
      (frame-buffer-emit-textured-quad fbuf-sap off-ops ov-tex
                                       (aref ov-rect 0) (aref ov-rect 1)
                                       (aref ov-rect 2) (aref ov-rect 3)))
    t))

;;; ---------------------------------------------------------------------------
;;; Engine Construction & Destruction
;;; ---------------------------------------------------------------------------

(defun make-tier1-engine (backend &key (arena-bytes (* 2 1024 1024)))
  (let ((surfaces (make-array +max-managed-surfaces+)))
    (dotimes (i +max-managed-surfaces+)
      (setf (svref surfaces i) (make-surface-entry)))
    (%make-tier1-engine
     :backend backend
     :fbuf-off-ops (if (typep backend 'c-hal-backend)
                       (lisp-de.hal::c-hal-backend-fbuf-off-ops backend)
                       0)
     :arena (sb-vm:new-arena arena-bytes)
     :layout-hook (make-guarded-hook :layout-frame #'default-tiled-layout)
     :surfaces surfaces)))

(defun destroy-tier1-engine (engine)
  (when (engine-arena engine)
    (sb-vm:destroy-arena (engine-arena engine))
    (setf (engine-arena engine) nil)))

(defun engine-surface-at (engine index)
  (svref (engine-surfaces engine) index))

(defun engine-list-active-surfaces (engine)
  (loop for i below (engine-surface-count engine)
        for entry = (svref (engine-surfaces engine) i)
        when (surface-entry-active-p entry)
          collect entry))

(defun engine-surface-at-point (engine sx sy)
  "Return the active SURFACE-ENTRY covering screen coordinates (SX, SY), or NIL."
  (let ((ix (truncate sx))
        (iy (truncate sy)))
    (loop for i below (engine-surface-count engine)
          for entry = (svref (engine-surfaces engine) i)
          when (and (surface-entry-active-p entry)
                    (>= ix (surface-entry-x entry))
                    (< ix (+ (surface-entry-x entry) (surface-entry-width entry)))
                    (>= iy (surface-entry-y entry))
                    (< iy (+ (surface-entry-y entry) (surface-entry-height entry))))
            do (return entry))))

;;; ---------------------------------------------------------------------------
;;; Event Processing & Zero-Cons Arena Frame Tick
;;; ---------------------------------------------------------------------------

(defun %find-surface-entry (engine sid)
  (dotimes (i (engine-surface-count engine))
    (let ((entry (the surface-entry (svref (engine-surfaces engine) i))))
      (when (= (surface-entry-id entry) sid)
        (return-from %find-surface-entry entry))))
  nil)

(defun %reconfigure-tiled-surfaces (engine)
  "Send geometry hints to active foreign Wayland surfaces matching ENGINE-LAYOUT-MODE."
  (let* ((backend (engine-backend engine))
         (out-w (engine-output-width engine))
         (out-h (engine-output-height engine))
         (ov-tex (engine-overlay-texture engine))
         (ov-h (if (/= ov-tex +hal-handle-null+)
                   (truncate (aref (engine-overlay-rect engine) 3))
                   0))
         (work-h (max 120 (- out-h ov-h (if (> ov-h 0) 8 0))))
         (active (engine-list-active-surfaces engine))
         (n (length active)))
    (when (> n 0)
      (let* ((gap (truncate (engine-window-gap engine)))
             (inner-w (- out-w (* 2 gap)))
             (inner-h (- work-h (* 2 gap))))
        (ecase (engine-layout-mode engine)
          (:tiled
           (let ((tile-w (max 64 (truncate (- out-w (* gap (1+ n))) n)))
                 (tile-h (max 64 inner-h)))
             (loop for entry in active
                   for idx from 0 do
                     (let ((tx (+ gap (* idx (+ tile-w gap)))))
                       (setf (surface-entry-x entry) tx
                             (surface-entry-y entry) gap
                             (surface-entry-width entry) tile-w
                             (surface-entry-height entry) tile-h)
                       (backend-configure-surface backend (surface-entry-id entry)
                                                  tile-w tile-h 1)))))
          (:master-stack
           (let* ((master-w (if (= n 1) inner-w (truncate (* (- inner-w gap) 0.62))))
                  (stack-w (if (= n 1) 0 (max 64 (- inner-w master-w gap))))
                  (stack-n (max 1 (1- n)))
                  (stack-h (if (= n 1)
                               inner-h
                               (max 64 (truncate (- inner-h (* gap (1- stack-n))) stack-n)))))
             (loop for entry in active
                   for idx from 0 do
                     (let ((tx (if (= idx 0) gap (+ gap master-w gap)))
                           (ty (if (= idx 0) gap (+ gap (* (1- idx) (+ stack-h gap)))))
                           (w (if (= idx 0) master-w stack-w))
                           (h (if (= idx 0) inner-h stack-h)))
                       (setf (surface-entry-x entry) tx
                             (surface-entry-y entry) ty
                             (surface-entry-width entry) w
                             (surface-entry-height entry) h)
                       (backend-configure-surface backend (surface-entry-id entry)
                                                  w h 1))))))))))

(defun engine-set-window-gap (engine gap-px)
  "Update window gap in pixels and immediately reconfigure tiled surfaces."
  (setf (engine-window-gap engine) (float gap-px 1.0f0))
  (%reconfigure-tiled-surfaces engine)
  gap-px)

(defun engine-set-layout-mode (engine mode)
  "Hot-swap ENGINE's active layout hook between :TILED and :MASTER-STACK."
  (ecase mode
    (:tiled
     (setf (engine-layout-mode engine) :tiled)
     (update-guarded-hook (engine-layout-hook engine) #'default-tiled-layout))
    (:master-stack
     (setf (engine-layout-mode engine) :master-stack)
     (update-guarded-hook (engine-layout-hook engine) #'master-stack-layout)))
  (%reconfigure-tiled-surfaces engine)
  mode)

(defun %register-surface (engine sid w h app-id title)
  (let ((idx (engine-surface-count engine)))
    (when (< idx +max-managed-surfaces+)
      (let ((entry (the surface-entry (svref (engine-surfaces engine) idx))))
        (setf (surface-entry-id entry) sid
              (surface-entry-width entry) w
              (surface-entry-height entry) h
              (surface-entry-active-p entry) t
              (surface-entry-app-id entry) app-id
              (surface-entry-title entry) title)
        (incf (engine-surface-count engine))
        (%reconfigure-tiled-surfaces engine)))))

(defun %handle-hal-event (engine ev-sap strings-sap)
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer ev-sap strings-sap)
           (optimize (speed 3) (safety 1)))
  (let ((kind (event-kind ev-sap)))
    (cond
      ((= kind +hal-ev-frame-tick+)
       nil)
      ((= kind +hal-ev-output-added+)
       (setf (engine-output-id engine) (event-target ev-sap)
             (engine-output-width engine) (event-output-width ev-sap)
             (engine-output-height engine) (event-output-height ev-sap)))
      ((= kind +hal-ev-surface-map+)
       ;; Rare Tier 2 boundary: decode UTF-8 metadata OUTSIDE the per-frame arena
       ;; so persistent strings live on the traced GC heap with zero arena leaks.
       (sb-vm:without-arena
         (let ((app-id (ring-decode-utf8 strings-sap
                                         (event-surface-map-app-id-off ev-sap)
                                         (event-surface-map-app-id-len ev-sap)))
               (title (ring-decode-utf8 strings-sap
                                        (event-surface-map-title-off ev-sap)
                                        (event-surface-map-title-len ev-sap))))
           (%register-surface engine
                              (event-target ev-sap)
                              (event-surface-map-init-w ev-sap)
                              (event-surface-map-init-h ev-sap)
                              app-id
                              title))))
      ((= kind +hal-ev-surface-meta+)
       (sb-vm:without-arena
         (let ((entry (%find-surface-entry engine (event-target ev-sap))))
           (when entry
             (let ((app-id (ring-decode-utf8 strings-sap
                                             (event-surface-meta-app-id-off ev-sap)
                                             (event-surface-meta-app-id-len ev-sap)))
                   (title (ring-decode-utf8 strings-sap
                                            (event-surface-meta-title-off ev-sap)
                                            (event-surface-meta-title-len ev-sap))))
               (when (> (length app-id) 0) (setf (surface-entry-app-id entry) app-id))
               (when (> (length title) 0) (setf (surface-entry-title entry) title)))))))
      ((= kind +hal-ev-surface-unmap+)
       (sb-vm:without-arena
         (let ((entry (%find-surface-entry engine (event-target ev-sap))))
           (when entry
             (setf (surface-entry-active-p entry) nil)
             (%reconfigure-tiled-surfaces engine)))))
      ((= kind +hal-ev-pointer-motion+)
       (let ((ax (event-pointer-abs-x ev-sap))
             (ay (event-pointer-abs-y ev-sap)))
         (setf (engine-pointer-x engine) ax
               (engine-pointer-y engine) ay)
         (let ((cb (engine-input-callback engine)))
           (when (functionp cb)
             (sb-vm:without-arena
               (funcall cb :pointer-motion ax ay 0 0))))))
      ((= kind +hal-ev-pointer-button+)
       (let ((btn (event-pointer-button ev-sap))
             (st (event-pointer-button-state ev-sap))
             (mods (event-pointer-button-modifiers ev-sap))
             (cb (engine-input-callback engine)))
         (when (functionp cb)
           (sb-vm:without-arena
             (funcall cb :pointer-button (engine-pointer-x engine) (engine-pointer-y engine) btn st mods)))))
      ((= kind +hal-ev-key+)
       (let ((kc (event-key-keycode ev-sap))
             (ks (event-key-keysym ev-sap))
             (mods (event-key-modifiers ev-sap))
             (st (event-key-state ev-sap))
             (cb (engine-input-callback engine)))
         (when (functionp cb)
           (sb-vm:without-arena
             (funcall cb :key kc ks mods st)))))
      ((= kind +hal-ev-emergency-reset+)
       (setf (engine-emergency-triggered-p engine) t)
       (reset-guarded-hook (engine-layout-hook engine)))
      (t nil))))

(defun engine-tick (engine)
  "Execute one Tier 1 frame cycle:
1. Enter SBCL per-frame arena so all transient SAPs, events, and layout scratch
   bypass the GC heap completely.
2. Drain pending events from Tier 0 (rare Tier 2 state mutations escape via WITHOUT-ARENA).
3. Acquire back-buffer SAP, run guarded layout hook, commit atomically to Tier 0.
4. Record GC-consed / arena-used telemetry and O(1)-rewind the arena."
  (declare (type tier1-engine engine)
           (optimize (speed 3) (safety 1)))
  (let* ((backend (engine-backend engine))
         (arena (engine-arena engine))
         (gc-before (the fixnum (sb-ext:get-bytes-consed))))
    (declare (type fixnum gc-before))
    (sb-vm:with-arena (arena)
      ;; 1. Drain events
      (flet ((on-event (ev-sap strings-sap)
               (%handle-hal-event engine ev-sap strings-sap)))
        (declare (dynamic-extent #'on-event))
        (backend-drain-events backend #'on-event))
      ;; 2-3. Layout & atomic frame commit
      (let ((fbuf-sap (backend-begin-frame backend (engine-output-id engine))))
        (invoke-guarded-hook-2 (engine-layout-hook engine) engine fbuf-sap)
        (backend-commit-frame backend fbuf-sap)))
    ;; 4. Telemetry & O(1) arena rewind
    (let* ((arena-used (the fixnum (sb-vm:arena-bytes-used arena)))
           (gc-after (the fixnum (sb-ext:get-bytes-consed)))
           (gc-delta (the fixnum (- gc-after gc-before))))
      (declare (type fixnum arena-used gc-after gc-delta))
      (sb-vm:rewind-arena arena)
      (setf (engine-last-arena-bytes engine) arena-used
            (engine-last-gc-bytes engine) gc-delta)
      (incf (engine-frame-count engine))
      gc-delta)))
