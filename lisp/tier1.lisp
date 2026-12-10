(in-package #:lisp-de.tier1)

(defconstant +max-managed-surfaces+ 256)

(defstruct surface-entry
  (id 0 :type (unsigned-byte 64))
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
                :type (simple-array single-float (4))))

;;; ---------------------------------------------------------------------------
;;; Default Built-In Safe Layout (Also serves as Circuit Breaker Fallback)
;;; ---------------------------------------------------------------------------

(defun default-tiled-layout (engine fbuf-sap)
  "Simple side-by-side tiling layout. Uses per-frame arena for scratch geometry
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
      ;; Allocate scratch geometry inside the active SBCL arena (0 GC heap bytes!)
      (let* ((rects (make-array (* active-n 4) :element-type 'single-float))
             (gap 12.0f0)
             (tile-w (/ (- out-w (* gap (float (1+ active-n) 1.0f0)))
                        (float active-n 1.0f0)))
             (tile-h (- work-h (* 2.0f0 gap)))
             (slot-i 0))
        (declare (type fixnum slot-i))
        ;; Pass 1: compute tile geometry & emit window borders on layer_bg
        (dotimes (i n)
          (let ((entry (the surface-entry (svref surfaces i))))
            (when (surface-entry-active-p entry)
              (let ((base (* slot-i 4))
                    (x (+ gap (* (float slot-i 1.0f0) (+ tile-w gap)))))
                (setf (aref rects (+ base 0)) x
                      (aref rects (+ base 1)) gap
                      (aref rects (+ base 2)) tile-w
                      (aref rects (+ base 3)) tile-h)
                (frame-buffer-emit-rect fbuf-sap off-ops
                                        (- x 2.0f0) (- gap 2.0f0)
                                        (+ tile-w 4.0f0) (+ tile-h 4.0f0)
                                        :fill-rgba #x1A1F2CFF
                                        :border-rgba #x64B5F6FF
                                        :border-w 2.0f0)
                (incf slot-i)))))
        ;; Pass 2: emit foreign Wayland surfaces on layer_surfaces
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
    ;; Pass 3: emit native Lisp overlay on layer_overlay (always above foreign windows)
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
  "Send tiled geometry hints to active foreign Wayland surfaces."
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
      (let* ((gap 12)
             (tile-w (max 64 (truncate (- out-w (* gap (1+ n))) n)))
             (tile-h (max 64 (- work-h (* 2 gap)))))
        (dolist (entry active)
          (setf (surface-entry-width entry) tile-w
                (surface-entry-height entry) tile-h)
          (backend-configure-surface backend (surface-entry-id entry)
                                     tile-w tile-h 1))))))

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
