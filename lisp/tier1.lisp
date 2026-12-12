(in-package #:generix.tier1)

(defconstant +max-managed-surfaces+ 256)
(defconstant +max-managed-outputs+ 16)

(defstruct output-entry
  (id 0 :type (unsigned-byte 64))
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (width 0 :type (unsigned-byte 32))
  (height 0 :type (unsigned-byte 32))
  (scale-fp 65536 :type (unsigned-byte 32))
  (active-p nil :type boolean)
  (ext nil))

(defstruct surface-entry
  (id 0 :type (unsigned-byte 64))
  (kind :foreign :type symbol)           ;; :foreign (Wayland) or :native (Lisp window)
  (texture-id 0 :type (unsigned-byte 64)) ;; GPU texture handle for :native windows
  (chrome-texture-id 0 :type (unsigned-byte 64)) ;; Unified SSD Motif chrome texture for :foreign windows
  (chrome-canvas nil)                    ;; Off-heap BGRA canvas for :foreign SSD frame
  (chrome-w 0 :type fixnum)
  (chrome-h 0 :type fixnum)
  (chrome-dirty-p t :type boolean)
  (activity :dev :type symbol)           ;; Genera Activity / Workspace tag
  (peer nil)                             ;; Optional Tier 2 CLOS desktop-window-base
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (width 0 :type (unsigned-byte 32))
  (height 0 :type (unsigned-byte 32))
  (floating-p nil :type boolean)         ;; T for floating windows layered above tiled windows
  (z-order 0 :type fixnum)               ;; Ascending Z-order among floating windows
  (float-x 0 :type fixnum)
  (float-y 0 :type fixnum)
  (float-width 0 :type (unsigned-byte 32))
  (float-height 0 :type (unsigned-byte 32))
  (active-p nil :type boolean)
  (app-id "" :type simple-string)
  (title "" :type simple-string)
  (ext nil))

(defmethod present-object ((obj surface-entry))
  (values 'desktop-window
          (format nil "#<DESKTOP-WINDOW ~X ~S>" (surface-entry-id obj) (surface-entry-title obj))))

(defstruct (tier1-engine (:constructor %make-tier1-engine)
                         (:conc-name engine-))
  (backend nil)
  (fbuf-off-ops 0 :type (unsigned-byte 32))
  (arena nil)
  (layout-hook nil :type guarded-hook)
  (frame-count 0 :type (unsigned-byte 64))
  (last-gc-bytes 0 :type (unsigned-byte 64))
  (last-arena-bytes 0 :type (unsigned-byte 64))
  (scene-dirty-p t :type boolean)
  (emergency-triggered-p nil :type boolean)
  (output-id 0 :type (unsigned-byte 64))
  (output-width 1920 :type (unsigned-byte 32))
  (output-height 1080 :type (unsigned-byte 32))
  (outputs (make-array +max-managed-outputs+) :type simple-vector)
  (output-count 0 :type fixnum)
  (surface-count 0 :type fixnum)
  (surfaces (make-array +max-managed-surfaces+) :type simple-vector)
  (active-activity :dev :type symbol)
  (activities (list :dev :web :kernel :docs) :type list)
  (next-native-id #x8000000000000001 :type (unsigned-byte 64))
  (next-z-order 1 :type fixnum)
  (clear-rgba #x11151EFF :type (unsigned-byte 32))
  (backdrop-texture 0 :type (unsigned-byte 64))
  (top-bar-texture 0 :type (unsigned-byte 64))
  (top-bar-rect (make-array 4 :element-type 'single-float :initial-element 0.0f0)
                :type (simple-array single-float (4)))
  (front-panel-texture 0 :type (unsigned-byte 64))
  (front-panel-rect (make-array 4 :element-type 'single-float :initial-element 0.0f0)
                    :type (simple-array single-float (4)))
  (subpanel-texture 0 :type (unsigned-byte 64))
  (subpanel-rect (make-array 4 :element-type 'single-float :initial-element 0.0f0)
                 :type (simple-array single-float (4)))
  (overlay-texture 0 :type (unsigned-byte 64))
  (overlay-rect (make-array 4 :element-type 'single-float :initial-element 0.0f0)
                :type (simple-array single-float (4)))
  (toast-texture 0 :type (unsigned-byte 64))
  (toast-rect (make-array 4 :element-type 'single-float :initial-element 0.0f0)
              :type (simple-array single-float (4)))
  (lock-texture 0 :type (unsigned-byte 64))
  (locked-p nil :type boolean)
  (foreign-inset-x 0 :type fixnum)
  (foreign-inset-top 0 :type fixnum)
  (foreign-inset-bottom 0 :type fixnum)
  (highlighted-surface-id 0 :type (unsigned-byte 64))
  (focused-surface-id 0 :type (unsigned-byte 64))
  (fullscreen-surface-id 0 :type (unsigned-byte 64))
  (layout-mode :tiled :type symbol)      ;; :tiled | :master-stack | :monocle
  (window-gap 12.0f0 :type single-float)
  (pointer-x 0.0f0 :type single-float)
  (pointer-y 0.0f0 :type single-float)
  (input-callback nil)
  (ext nil))

;;; ---------------------------------------------------------------------------
;;; Shared Zero-Cons Chrome & Window Emission Helpers (Tier 1)
;;; ---------------------------------------------------------------------------

(declaim (inline %entry-visible-p %entry-tiled-visible-p %entry-floating-visible-p
                 %work-bounds %emit-backdrop %emit-window-chrome %emit-one-window %emit-bars
                 %emit-fullscreen-if-active))

(defun %entry-visible-p (engine entry)
  (declare (type tier1-engine engine)
           (type surface-entry entry)
           (optimize (speed 3) (safety 0)))
  (and (surface-entry-active-p entry)
       (eq (surface-entry-activity entry) (engine-active-activity engine))))

(defun %entry-tiled-visible-p (engine entry)
  (declare (type tier1-engine engine)
           (type surface-entry entry)
           (optimize (speed 3) (safety 0)))
  (and (%entry-visible-p engine entry)
       (not (surface-entry-floating-p entry))))

(defun %entry-floating-visible-p (engine entry)
  (declare (type tier1-engine engine)
           (type surface-entry entry)
           (optimize (speed 3) (safety 0)))
  (and (%entry-visible-p engine entry)
       (surface-entry-floating-p entry)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(surface-client-decorated-p surface-shaded-p surface-visible-height
            bsp-layout engine-set-bsp-ratio)))

(defun surface-client-decorated-p (entry) (getf (surface-entry-ext entry) :csd))
(defun surface-shaded-p (entry) (not (null (getf (surface-entry-ext entry) :shade-height))))
(defun surface-visible-height (entry) (or (getf (surface-entry-ext entry) :shade-height) (surface-entry-height entry)))

(defun configure-entry (engine entry w h flags)
  (let ((insets (and (not (surface-client-decorated-p entry)) (not (logtest flags 2)))))
    (backend-configure-surface (engine-backend engine) (surface-entry-id entry)
      (max 1 (- w (if insets (* 2 (engine-foreign-inset-x engine)) 0)))
      (max 1 (- h (if insets (+ (engine-foreign-inset-top engine) (engine-foreign-inset-bottom engine)) 0)))
      flags)))

(defun %work-bounds (engine)
  "Return (VALUES WORK-Y WORK-W WORK-H) accounting for optional top bar, Front Panel, and overlay."
  (declare (type tier1-engine engine)
           (optimize (speed 3) (safety 1)))
  (let* ((out-w (float (engine-output-width engine) 1.0f0))
         (out-h (float (engine-output-height engine) 1.0f0))
         (has-top (/= (engine-top-bar-texture engine) +hal-handle-null+))
         (top-h (if has-top (aref (engine-top-bar-rect engine) 3) 0.0f0))
         (has-ov (and (/= (engine-overlay-texture engine) +hal-handle-null+) (not (getf (engine-ext engine) :switcher))))
         (ov-h (if has-ov (+ (aref (engine-overlay-rect engine) 3) 8.0f0) 0.0f0))
         (has-fp (/= (engine-front-panel-texture engine) +hal-handle-null+))
         (fp-h (if has-fp (+ (aref (engine-front-panel-rect engine) 3) 6.0f0) 0.0f0))
         (bot-h (max ov-h fp-h)))
    (values top-h out-w (max 120.0f0 (- out-h top-h bot-h)))))

(defun %emit-backdrop (engine fbuf-sap off-ops)
  "Emit base clear + optional cached procedural BGRA backdrop texture (0 B GC)."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (optimize (speed 3) (safety 1)))
  (frame-buffer-emit-clear fbuf-sap off-ops (engine-clear-rgba engine))
  (let ((btex (engine-backdrop-texture engine)))
    (when (/= btex +hal-handle-null+)
      (frame-buffer-emit-textured-quad fbuf-sap off-ops btex
                                       0.0f0 0.0f0
                                       (float (engine-output-width engine) 1.0f0)
                                       (float (engine-output-height engine) 1.0f0)))))

(defun %emit-window-chrome (engine fbuf-sap off-ops sid kind x y w h)
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (type (unsigned-byte 64) sid)
           (type symbol kind)
           (type single-float x y w h)
           (optimize (speed 3) (safety 1)))
  (let* ((hl-p (= sid (engine-highlighted-surface-id engine)))
         (foc-p (= sid (engine-focused-surface-id engine)))
         (bw (cond (hl-p 4.0f0) (foc-p 3.0f0) (t 2.0f0)))
         (border-col (cond (hl-p #xE0AF68FF)                   ;; Amber hover highlight
                           (foc-p #x7DCFFFFF)                  ;; Electric cyan focus
                           ((eq kind :native) #xBB9AF7FF)      ;; Soft violet native Lisp pane
                           (t #x64B5F6FF))))                   ;; Cool blue foreign surface
    (frame-buffer-emit-rect fbuf-sap off-ops
                            (- x bw) (- y bw) (+ w (* 2.0f0 bw)) (+ h (* 2.0f0 bw))
                            :fill-rgba #x1A1F2CFF
                            :border-rgba border-col
                            :border-w bw)))

(defun %emit-one-window (engine fbuf-sap off-ops entry x y w h)
  "Emit a single native or foreign window with unified Motif SSD frame or legacy fallback (0 B GC)."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (type surface-entry entry)
           (type single-float x y w h)
           (optimize (speed 3) (safety 1)))
  (let ((sid (surface-entry-id entry))
        (kind (surface-entry-kind entry))
        (motif-p (> (engine-foreign-inset-top engine) 0)))
    (when (surface-shaded-p entry)
      (let ((tex (surface-entry-chrome-texture-id entry)))
        (unless (= tex +hal-handle-null+)
          (frame-buffer-emit-textured-quad fbuf-sap off-ops tex x y w (float (surface-visible-height entry) 1f0))))
      (return-from %emit-one-window))
    (when (and (eq kind :foreign) (surface-client-decorated-p entry))
      (frame-buffer-emit-foreign-surface fbuf-sap off-ops sid x y w h)
      (return-from %emit-one-window))
    (if (eq kind :foreign)
        (let ((ctex (surface-entry-chrome-texture-id entry)))
          (if (and motif-p (/= ctex +hal-handle-null+))
              (let* ((ix (float (engine-foreign-inset-x engine) 1.0f0))
                     (itop (float (engine-foreign-inset-top engine) 1.0f0))
                     (ibot (float (engine-foreign-inset-bottom engine) 1.0f0)))
                (frame-buffer-emit-textured-quad fbuf-sap off-ops ctex x y w h)
                (frame-buffer-emit-foreign-surface fbuf-sap off-ops sid
                                                   (+ x ix) (+ y itop)
                                                   (max 32.0f0 (- w (* 2.0f0 ix)))
                                                   (max 32.0f0 (- h itop ibot))))
              (progn
                (%emit-window-chrome engine fbuf-sap off-ops sid kind x y w h)
                (frame-buffer-emit-foreign-surface fbuf-sap off-ops sid x y w h))))
        (progn
          (unless motif-p
            (%emit-window-chrome engine fbuf-sap off-ops sid kind x y w h))
          (when (/= (surface-entry-texture-id entry) +hal-handle-null+)
            (frame-buffer-emit-textured-quad fbuf-sap off-ops
                                             (surface-entry-texture-id entry)
                                             x y w h))))))

(defun %emit-overlay (engine fbuf-sap off-ops)
  (declare (type tier1-engine engine) (type (unsigned-byte 32) off-ops)
           (type sb-sys:system-area-pointer fbuf-sap) (optimize (speed 3)))
  (let ((ov-tex (engine-overlay-texture engine)))
    (when (/= ov-tex +hal-handle-null+)
      (let ((r (engine-overlay-rect engine)))
        (frame-buffer-emit-textured-quad fbuf-sap off-ops ov-tex
                                         (aref r 0) (aref r 1) (aref r 2) (aref r 3))))))

(defun %emit-bars (engine fbuf-sap off-ops)
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (optimize (speed 3) (safety 1)))
  (let ((top-tex (engine-top-bar-texture engine)))
    (when (/= top-tex +hal-handle-null+)
      (let ((r (engine-top-bar-rect engine)))
        (frame-buffer-emit-textured-quad fbuf-sap off-ops top-tex
                                         (aref r 0) (aref r 1) (aref r 2) (aref r 3)))))
  (let ((fp-tex (engine-front-panel-texture engine)))
    (when (/= fp-tex +hal-handle-null+)
      (let ((r (engine-front-panel-rect engine)))
        (frame-buffer-emit-textured-quad fbuf-sap off-ops fp-tex
                                         (aref r 0) (aref r 1) (aref r 2) (aref r 3)))))
  (let ((sp-tex (engine-subpanel-texture engine)))
    (when (/= sp-tex +hal-handle-null+)
      (let ((r (engine-subpanel-rect engine)))
        (frame-buffer-emit-textured-quad fbuf-sap off-ops sp-tex
                                         (aref r 0) (aref r 1) (aref r 2) (aref r 3)))))
  (let ((ttex (engine-toast-texture engine)))
    (when (/= ttex +hal-handle-null+)
      (let ((r (engine-toast-rect engine)))
        (frame-buffer-emit-textured-quad fbuf-sap off-ops ttex
                                         (aref r 0) (aref r 1) (aref r 2) (aref r 3)))))
  (%emit-overlay engine fbuf-sap off-ops))

(defun %emit-fullscreen-if-active (engine fbuf-sap off-ops)
  "If session is locked OR a surface on active Activity is fullscreen, emit ONLY it (0 B GC) and return T."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (optimize (speed 3) (safety 1)))
  (when (engine-locked-p engine)
    (let ((ow (float (engine-output-width engine) 1.0f0))
          (oh (float (engine-output-height engine) 1.0f0))
          (ltex (engine-lock-texture engine)))
      (frame-buffer-emit-clear fbuf-sap off-ops #x0E1218FF)
      (when (/= ltex +hal-handle-null+)
        (frame-buffer-emit-textured-quad fbuf-sap off-ops ltex 0.0f0 0.0f0 ow oh)))
    (return-from %emit-fullscreen-if-active t))
  (let ((fs-id (engine-fullscreen-surface-id engine)))
    (when (/= fs-id +hal-handle-null+)
      (let ((n (engine-surface-count engine))
            (surfaces (engine-surfaces engine)))
        (declare (type fixnum n))
        (dotimes (i n)
          (let ((entry (the surface-entry (svref surfaces i))))
            (when (and (%entry-visible-p engine entry)
                       (= (surface-entry-id entry) fs-id))
              (let ((ow (float (engine-output-width engine) 1.0f0))
                    (oh (float (engine-output-height engine) 1.0f0)))
                (frame-buffer-emit-clear fbuf-sap off-ops #x000000FF)
                (if (eq (surface-entry-kind entry) :foreign)
                    (frame-buffer-emit-foreign-surface fbuf-sap off-ops fs-id 0.0f0 0.0f0 ow oh)
                    (when (/= (surface-entry-texture-id entry) +hal-handle-null+)
                      (frame-buffer-emit-textured-quad fbuf-sap off-ops
                                                       (surface-entry-texture-id entry)
                                                       0.0f0 0.0f0 ow oh))))
              (when (getf (engine-ext engine) :switcher) (%emit-overlay engine fbuf-sap off-ops))
              (return-from %emit-fullscreen-if-active t))))))
    nil))

(defun %emit-visible-windows (engine fbuf-sap off-ops rects)
  "Emit tiled windows in painter's order (chrome then window content) with zero GC consing."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (type (simple-array single-float (*)) rects)
           (optimize (speed 3) (safety 1)))
  (let ((n (engine-surface-count engine))
        (surfaces (engine-surfaces engine))
        (slot-i 0))
    (declare (type fixnum n slot-i))
    (dotimes (i n)
      (let ((entry (the surface-entry (svref surfaces i))))
        (when (%entry-tiled-visible-p engine entry)
          (let* ((base (* slot-i 4))
                 (x (aref rects (+ base 0)))
                 (y (aref rects (+ base 1)))
                 (w (aref rects (+ base 2)))
                 (h (aref rects (+ base 3))))
            (%emit-one-window engine fbuf-sap off-ops entry x y w h)
            (incf slot-i)))))))

(defun %emit-floating-windows (engine fbuf-sap off-ops)
  "Emit visible floating windows in ascending Z-order (shadow + chrome + surface/quad)
using only per-frame arena scratch (0 GC bytes). Foreign and native windows interleave
cleanly in true painter's order."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (optimize (speed 3) (safety 1)))
  (let ((n (engine-surface-count engine))
        (surfaces (engine-surfaces engine))
        (float-n 0))
    (declare (type fixnum n float-n))
    (dotimes (i n)
      (when (%entry-floating-visible-p engine (the surface-entry (svref surfaces i)))
        (incf float-n)))
    (when (> float-n 0)
      (let ((indices (make-array float-n :element-type 'fixnum))
            (zvals (make-array float-n :element-type 'fixnum))
            (k 0))
        (declare (type fixnum k))
        (dotimes (i n)
          (let ((entry (the surface-entry (svref surfaces i))))
            (when (%entry-floating-visible-p engine entry)
              (setf (aref indices k) i
                    (aref zvals k) (surface-entry-z-order entry))
              (incf k))))
        ;; Zero-cons insertion sort by ascending Z-order
        (loop for a fixnum from 1 below float-n do
          (let ((idx-key (aref indices a))
                (z-key (aref zvals a))
                (b (1- a)))
            (declare (type fixnum idx-key z-key b))
            (loop while (and (>= b 0) (> (aref zvals b) z-key)) do
              (setf (aref indices (1+ b)) (aref indices b)
                    (aref zvals (1+ b)) (aref zvals b))
              (decf b))
            (setf (aref indices (1+ b)) idx-key
                  (aref zvals (1+ b)) z-key)))
        ;; Emit each floating window with drop shadow + chrome + content in painter's order
        (dotimes (m float-n)
          (let* ((entry (the surface-entry (svref surfaces (aref indices m))))
                 (x (float (surface-entry-x entry) 1.0f0))
                 (y (float (surface-entry-y entry) 1.0f0))
                 (w (float (surface-entry-width entry) 1.0f0))
                 (h (float (surface-visible-height entry) 1.0f0)))
            ;; Subtle drop shadow right beneath this floating window
            (frame-buffer-emit-rect fbuf-sap off-ops
                                    (+ x 8.0f0) (+ y 8.0f0) w h
                                    :fill-rgba #x030509B0
                                    :border-rgba 0
                                    :border-w 0.0f0)
            (%emit-one-window engine fbuf-sap off-ops entry x y w h)))))))

;;; ---------------------------------------------------------------------------
;;; Zero-Cons Arena Layouts (Tile Foreign + Native Windows, Float Above in Z-Order!)
;;; ---------------------------------------------------------------------------

(defun default-tiled-layout (engine fbuf-sap)
  "Side-by-side equal-width tiling layout (unified foreign + native + floating windows)."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (optimize (speed 3) (safety 1)))
  (let* ((off-ops (engine-fbuf-off-ops engine))
         (n (engine-surface-count engine))
         (active-n 0)
         (surfaces (engine-surfaces engine)))
    (declare (type fixnum n active-n))
    (when (%emit-fullscreen-if-active engine fbuf-sap off-ops)
      (return-from default-tiled-layout t))
    (dotimes (i n)
      (when (%entry-tiled-visible-p engine (the surface-entry (svref surfaces i)))
        (incf active-n)))
    (%emit-backdrop engine fbuf-sap off-ops)
    (when (> active-n 0)
      (multiple-value-bind (work-y out-w work-h) (%work-bounds engine)
        (let* ((rects (make-array (* active-n 4) :element-type 'single-float))
               (gap (engine-window-gap engine))
               (tile-w (/ (- out-w (* gap (float (1+ active-n) 1.0f0)))
                          (float active-n 1.0f0)))
               (tile-h (- work-h (* 2.0f0 gap)))
               (slot-i 0))
          (declare (type fixnum slot-i))
          (dotimes (i n)
            (when (%entry-tiled-visible-p engine (the surface-entry (svref surfaces i)))
              (let ((base (* slot-i 4))
                    (x (+ gap (* (float slot-i 1.0f0) (+ tile-w gap))))
                    (y (+ work-y gap)))
                (setf (aref rects (+ base 0)) x
                      (aref rects (+ base 1)) y
                      (aref rects (+ base 2)) tile-w
                      (aref rects (+ base 3)) tile-h)
                (incf slot-i))))
          (%emit-visible-windows engine fbuf-sap off-ops rects))))
    (%emit-floating-windows engine fbuf-sap off-ops)
    (%emit-bars engine fbuf-sap off-ops)
    t))

(defun master-stack-layout (engine fbuf-sap)
  "Master-stack tiling layout (56% master left, stacked right; unified foreign + native + floating)."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (optimize (speed 3) (safety 1)))
  (let* ((off-ops (engine-fbuf-off-ops engine))
         (n (engine-surface-count engine))
         (active-n 0)
         (surfaces (engine-surfaces engine)))
    (declare (type fixnum n active-n))
    (when (%emit-fullscreen-if-active engine fbuf-sap off-ops)
      (return-from master-stack-layout t))
    (dotimes (i n)
      (when (%entry-tiled-visible-p engine (the surface-entry (svref surfaces i)))
        (incf active-n)))
    (%emit-backdrop engine fbuf-sap off-ops)
    (when (> active-n 0)
      (multiple-value-bind (work-y out-w work-h) (%work-bounds engine)
        (let* ((rects (make-array (* active-n 4) :element-type 'single-float))
               (gap (engine-window-gap engine))
               (inner-w (- out-w (* 2.0f0 gap)))
               (inner-h (- work-h (* 2.0f0 gap)))
               (master-w (if (= active-n 1) inner-w (* (- inner-w gap) 0.56f0)))
               (stack-w (if (= active-n 1) 0.0f0 (- inner-w master-w gap)))
               (stack-n (max 1 (1- active-n)))
               (stack-h (if (= active-n 1)
                            inner-h
                            (/ (- inner-h (* gap (float (1- stack-n) 1.0f0)))
                               (float stack-n 1.0f0))))
               (slot-i 0))
          (declare (type fixnum slot-i stack-n))
          (dotimes (i n)
            (when (%entry-tiled-visible-p engine (the surface-entry (svref surfaces i)))
              (let ((base (* slot-i 4)))
                (if (= slot-i 0)
                    (setf (aref rects (+ base 0)) gap
                          (aref rects (+ base 1)) (+ work-y gap)
                          (aref rects (+ base 2)) master-w
                          (aref rects (+ base 3)) inner-h)
                    (let* ((si (1- slot-i))
                           (sx (+ gap master-w gap))
                           (sy (+ work-y gap (* (float si 1.0f0) (+ stack-h gap)))))
                      (setf (aref rects (+ base 0)) sx
                            (aref rects (+ base 1)) sy
                            (aref rects (+ base 2)) stack-w
                            (aref rects (+ base 3)) stack-h)))
                (incf slot-i))))
          (%emit-visible-windows engine fbuf-sap off-ops rects))))
    (%emit-floating-windows engine fbuf-sap off-ops)
    (%emit-bars engine fbuf-sap off-ops)
    t))

(defconstant +tab-bar-height+ 28)

(defvar *tab-bar-owner* nil)
(defvar *tab-bar-texture* 0)
(declaim (type (unsigned-byte 64) *tab-bar-texture*))
(defvar *tab-bar-rect* (make-array 4 :element-type 'single-float :initial-element 0.0f0))
(declaim (type (simple-array single-float (4)) *tab-bar-rect*))

(defun engine-set-tab-bar-quad (engine texture-id x y w h)
  "Configure the cached Motif tab-bar texture quad for :TABBED layout (0 B GC in layout hook)."
  (setf *tab-bar-owner* (if (/= texture-id +hal-handle-null+) engine nil)
        *tab-bar-texture* texture-id)
  (let ((r *tab-bar-rect*))
    (setf (aref r 0) (float x 1.0f0)
          (aref r 1) (float y 1.0f0)
          (aref r 2) (float w 1.0f0)
          (aref r 3) (float h 1.0f0)))
  texture-id)

(defun monocle-layout (engine fbuf-sap)
  "Monocle / fullscreen-within-bar layout showing focused tiled window + any floating windows above."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (optimize (speed 3) (safety 1)))
  (let* ((off-ops (engine-fbuf-off-ops engine))
         (n (engine-surface-count engine))
         (surfaces (engine-surfaces engine))
         (foc-id (engine-focused-surface-id engine))
         (chosen nil))
    (declare (type fixnum n))
    (when (%emit-fullscreen-if-active engine fbuf-sap off-ops)
      (return-from monocle-layout t))
    (dotimes (i n)
      (let ((entry (the surface-entry (svref surfaces i))))
        (when (%entry-tiled-visible-p engine entry)
          (when (or (null chosen) (= (surface-entry-id entry) foc-id))
            (setf chosen entry)))))
    (%emit-backdrop engine fbuf-sap off-ops)
    (when chosen
      (multiple-value-bind (work-y out-w work-h) (%work-bounds engine)
        (let* ((gap (engine-window-gap engine))
               (x gap)
               (y (+ work-y gap))
               (w (- out-w (* 2.0f0 gap)))
               (h (- work-h (* 2.0f0 gap))))
          (%emit-one-window engine fbuf-sap off-ops chosen x y w h))))
    (%emit-floating-windows engine fbuf-sap off-ops)
    (%emit-bars engine fbuf-sap off-ops)
    t))

(defun tabbed-layout (engine fbuf-sap)
  "Motif tabbed container layout: folder-tab strip across the top + active tiled window maximized beneath."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (optimize (speed 3) (safety 1)))
  (let* ((off-ops (engine-fbuf-off-ops engine))
         (n (engine-surface-count engine))
         (surfaces (engine-surfaces engine))
         (foc-id (engine-focused-surface-id engine))
         (chosen nil))
    (declare (type fixnum n))
    (when (%emit-fullscreen-if-active engine fbuf-sap off-ops)
      (return-from tabbed-layout t))
    (dotimes (i n)
      (let ((entry (the surface-entry (svref surfaces i))))
        (when (%entry-tiled-visible-p engine entry)
          (when (or (null chosen) (= (surface-entry-id entry) foc-id))
            (setf chosen entry)))))
    (%emit-backdrop engine fbuf-sap off-ops)
    (when chosen
      (multiple-value-bind (work-y out-w work-h) (%work-bounds engine)
        (let* ((gap (engine-window-gap engine))
               (tab-h (float +tab-bar-height+ 1.0f0))
               (x gap)
               (y (+ work-y gap tab-h))
               (w (- out-w (* 2.0f0 gap)))
               (h (max 64.0f0 (- work-h (* 2.0f0 gap) tab-h))))
          (when (and (eq *tab-bar-owner* engine)
                     (/= *tab-bar-texture* +hal-handle-null+))
            (let ((r *tab-bar-rect*))
              (frame-buffer-emit-textured-quad fbuf-sap off-ops *tab-bar-texture*
                                               (aref r 0) (aref r 1) (aref r 2) (aref r 3))))
          (%emit-one-window engine fbuf-sap off-ops chosen x y w h))))
    (%emit-floating-windows engine fbuf-sap off-ops)
    (%emit-bars engine fbuf-sap off-ops)
    t))

(defun floating-layout (engine fbuf-sap)
  ;; Float by default. A rule can still explicitly tile a client under the floats.
  (default-tiled-layout engine fbuf-sap))

;;; ---------------------------------------------------------------------------
;;; Engine Construction, Window Registry, Activities & WM Navigation
;;; ---------------------------------------------------------------------------

(defun engine-mark-dirty (engine)
  "Mark ENGINE's scene graph dirty so the next ENGINE-TICK commits a frame to Tier 0."
  (setf (engine-scene-dirty-p engine) t)
  engine)

(defun make-tier1-engine (backend &key (arena-bytes (* 2 1024 1024)))
  (let ((surfaces (make-array +max-managed-surfaces+))
        (outputs (make-array +max-managed-outputs+)))
    (dotimes (i +max-managed-surfaces+)
      (setf (svref surfaces i) (make-surface-entry)))
    (dotimes (i +max-managed-outputs+)
      (setf (svref outputs i) (make-output-entry)))
    (%make-tier1-engine
     :backend backend
     :fbuf-off-ops (backend-fbuf-off-ops backend)
     :arena (sb-vm:new-arena arena-bytes)
     :layout-hook (make-guarded-hook :layout-frame 'default-tiled-layout)
     :outputs outputs
     :surfaces surfaces)))

(defun engine-list-outputs (engine)
  "Return a list of all active connected OUTPUT-ENTRY records."
  (loop for i below (engine-output-count engine)
        for o = (svref (engine-outputs engine) i)
        when (output-entry-active-p o) collect o))

(defun %upsert-output (engine oid ox oy ow oh scale-fp)
  (let ((outs (engine-outputs engine))
        (n (engine-output-count engine))
        (found nil))
    (dotimes (i n)
      (let ((o (the output-entry (svref outs i))))
        (when (and (output-entry-active-p o) (= (output-entry-id o) oid))
          (setf found o)
          (return))))
    (unless found
      (dotimes (i n)
        (let ((o (the output-entry (svref outs i))))
          (unless (output-entry-active-p o)
            (setf found o)
            (return))))
      (when (and (null found) (< n +max-managed-outputs+))
        (setf found (the output-entry (svref outs n)))
        (incf (engine-output-count engine))))
    (when found
      (setf (output-entry-id found) oid
            (output-entry-x found) ox
            (output-entry-y found) oy
            (output-entry-width found) ow
            (output-entry-height found) oh
            (output-entry-scale-fp found) (if (> scale-fp 0) scale-fp 65536)
            (output-entry-active-p found) t))
    found))

(defun %remove-output (engine oid)
  (let ((outs (engine-outputs engine))
        (n (engine-output-count engine)))
    (dotimes (i n)
      (let ((o (the output-entry (svref outs i))))
        (when (and (output-entry-active-p o) (= (output-entry-id o) oid))
          (setf (output-entry-active-p o) nil
                (output-entry-id o) +hal-handle-null+))))
    (when (= (engine-output-id engine) oid)
      (let ((fallback (first (engine-list-outputs engine))))
        (if fallback
            (setf (engine-output-id engine) (output-entry-id fallback)
                  (engine-output-width engine) (output-entry-width fallback)
                  (engine-output-height engine) (output-entry-height fallback))
            (setf (engine-output-id engine) +hal-handle-null+))))))

(defun destroy-tier1-engine (engine)
  (when (engine-arena engine)
    (sb-vm:destroy-arena (engine-arena engine))
    (setf (engine-arena engine) nil)))

(defun engine-surface-at (engine index)
  (svref (engine-surfaces engine) index))

(defun engine-list-all-active-surfaces (engine)
  "Return all active windows across all Activities."
  (loop for i below (engine-surface-count engine)
        for entry = (svref (engine-surfaces engine) i)
        when (surface-entry-active-p entry)
          collect entry))

(defun engine-list-active-surfaces (engine)
  "Return active windows belonging to ENGINE's current Activity."
  (let ((act (engine-active-activity engine)))
    (loop for i below (engine-surface-count engine)
          for entry = (svref (engine-surfaces engine) i)
          when (and (surface-entry-active-p entry)
                    (eq (surface-entry-activity entry) act))
            collect entry)))

(defun engine-surface-at-point (engine sx sy)
  "Return the topmost visible SURFACE-ENTRY covering screen coordinates (SX, SY), or NIL.
Checks floating windows in descending Z-order first, then tiled windows."
  (let ((ix (truncate sx))
        (iy (truncate sy))
        (act (engine-active-activity engine))
        (stacked-p (or (eq (engine-layout-mode engine) :monocle)
                       (eq (engine-layout-mode engine) :tabbed)))
        (foc-id (engine-focused-surface-id engine))
        (fs-id (engine-fullscreen-surface-id engine))
        (best-float nil)
        (best-z most-negative-fixnum))
    ;; 0) Fullscreen surface covers entire output
    (when (/= fs-id +hal-handle-null+)
      (let ((fse (%find-surface-entry engine fs-id)))
        (when (and fse (eq (surface-entry-activity fse) act))
          (return-from engine-surface-at-point fse))))
    ;; 1) Topmost floating window covering (ix, iy)
    (loop for i below (engine-surface-count engine)
          for entry = (svref (engine-surfaces engine) i)
          when (and (surface-entry-active-p entry)
                    (surface-entry-floating-p entry)
                    (eq (surface-entry-activity entry) act)
                    (>= ix (surface-entry-x entry))
                    (< ix (+ (surface-entry-x entry) (surface-entry-width entry)))
                    (>= iy (surface-entry-y entry))
                    (< iy (+ (surface-entry-y entry) (surface-visible-height entry)))
                    (> (surface-entry-z-order entry) best-z))
            do (setf best-float entry
                     best-z (surface-entry-z-order entry)))
    (when best-float
      (return-from engine-surface-at-point best-float))
    ;; 2) Fall through to tiled windows
    (let ((fallback-tiled nil))
      (loop for i below (engine-surface-count engine)
            for entry = (svref (engine-surfaces engine) i)
            when (and (surface-entry-active-p entry)
                      (not (surface-entry-floating-p entry))
                      (eq (surface-entry-activity entry) act)
                      (>= ix (surface-entry-x entry))
                      (< ix (+ (surface-entry-x entry) (surface-entry-width entry)))
                      (>= iy (surface-entry-y entry))
                      (< iy (+ (surface-entry-y entry) (surface-visible-height entry))))
              do (if (or (not stacked-p) (= (surface-entry-id entry) foc-id))
                     (return-from engine-surface-at-point entry)
                     (unless fallback-tiled (setf fallback-tiled entry))))
      fallback-tiled)))

(defun %find-surface-entry (engine sid)
  (dotimes (i (engine-surface-count engine))
    (let ((entry (the surface-entry (svref (engine-surfaces engine) i))))
      (when (and (surface-entry-active-p entry)
                 (= (surface-entry-id entry) sid))
        (return-from %find-surface-entry entry))))
  nil)

(defun %allocate-surface-slot (engine)
  "Find an available SURFACE-ENTRY slot index, reclaiming closed/inactive slots first."
  (let ((surfaces (engine-surfaces engine))
        (n (engine-surface-count engine)))
    (dotimes (i n)
      (unless (surface-entry-active-p (the surface-entry (svref surfaces i)))
        (return-from %allocate-surface-slot i)))
    (when (< n +max-managed-surfaces+)
      (incf (engine-surface-count engine))
      n)))

(defun partition-bsp (entries count x y w h horizontal ratio gap place)
  (if (= count 1)
      (funcall place (first entries) x y w h)
      (let* ((n (ceiling count 2))
             (span (if horizontal w h))
             (space (min gap (max 0 (- span 2))))
             (available (- span space))
             (first (max 1 (min (1- available) (round (* available ratio)))))
             (second (max 1 (- available first))))
        (partition-bsp entries n x y (if horizontal first w) (if horizontal h first)
                       (not horizontal) ratio gap place)
        (partition-bsp (nthcdr n entries) (- count n)
                       (if horizontal (+ x first space) x) (if horizontal y (+ y first space))
                       (if horizontal second w) (if horizontal h second) (not horizontal) ratio gap place))))

(defun bsp-layout (engine sap)
  "Emit the cached BSP leaves used for configure and hit-testing."
  (declare (type tier1-engine engine) (optimize (speed 3)))
  (let ((off (engine-fbuf-off-ops engine)))
    (unless (%emit-fullscreen-if-active engine sap off)
      (%emit-backdrop engine sap off)
      (dotimes (i (engine-surface-count engine))
        (let ((entry (the surface-entry (svref (engine-surfaces engine) i))))
          (when (%entry-tiled-visible-p engine entry)
            (%emit-one-window engine sap off entry (float (surface-entry-x entry) 1f0)
                              (float (surface-entry-y entry) 1f0) (float (surface-entry-width entry) 1f0)
                              (float (surface-entry-height entry) 1f0)))))
      (%emit-floating-windows engine sap off)
      (%emit-bars engine sap off))
    t))

(defun engine-reconfigure-surfaces (engine)
  "Recompute geometry for tiled windows and apply floating geometry in the active Activity."
  (setf (engine-scene-dirty-p engine) t)
  (let* ((out-w (engine-output-width engine))
         (out-h (engine-output-height engine))
         (top-h (if (/= (engine-top-bar-texture engine) +hal-handle-null+)
                    (truncate (aref (engine-top-bar-rect engine) 3))
                    0))
         (ov-h (if (and (/= (engine-overlay-texture engine) +hal-handle-null+) (not (getf (engine-ext engine) :switcher)))
                   (+ (truncate (aref (engine-overlay-rect engine) 3)) 8)
                   0))
         (fp-h (if (/= (engine-front-panel-texture engine) +hal-handle-null+)
                   (+ (truncate (aref (engine-front-panel-rect engine) 3)) 6)
                   0))
         (bot-h (max ov-h fp-h))
         (work-y top-h)
         (work-h (max 120 (- out-h top-h bot-h)))
         (active (engine-list-active-surfaces engine))
         (tiled (remove-if #'surface-entry-floating-p active))
         (floating (remove-if-not #'surface-entry-floating-p active))
         (n (length tiled)))
    (flet ((apply-geom (entry tx ty w h &optional (cfg-flags 1))
             (when (or (/= (surface-entry-width entry) w)
                       (/= (surface-entry-height entry) h))
               (setf (surface-entry-chrome-dirty-p entry) t))
             (setf (surface-entry-x entry) tx
                   (surface-entry-y entry) ty
                   (surface-entry-width entry) w
                   (surface-entry-height entry) h)
             (when (eq (surface-entry-kind entry) :foreign)
               (configure-entry engine entry w h cfg-flags))))
      ;; Tiled windows
      (when (> n 0)
        (let* ((gap (truncate (engine-window-gap engine)))
               (inner-w (- out-w (* 2 gap)))
               (inner-h (- work-h (* 2 gap))))
          (ecase (engine-layout-mode engine)
            ((:tiled :floating)
             (let ((tile-w (max 64 (truncate (- out-w (* gap (1+ n))) n)))
                   (tile-h (max 64 inner-h)))
               (loop for entry in tiled
                     for idx from 0 do
                       (apply-geom entry (+ gap (* idx (+ tile-w gap))) (+ work-y gap)
                                   tile-w tile-h 1))))
            (:bsp
             (partition-bsp tiled n gap (+ work-y gap) (max 1 inner-w) (max 1 inner-h) t
                            (getf (engine-ext engine) :bsp-ratio 1/2) gap #'apply-geom))
            (:master-stack
             (let* ((master-w (if (= n 1) inner-w (truncate (* (- inner-w gap) 0.56))))
                    (stack-w (if (= n 1) 0 (max 64 (- inner-w master-w gap))))
                    (stack-n (max 1 (1- n)))
                    (stack-h (if (= n 1)
                                 inner-h
                                 (max 64 (truncate (- inner-h (* gap (1- stack-n))) stack-n)))))
               (loop for entry in tiled
                     for idx from 0 do
                       (if (= idx 0)
                           (apply-geom entry gap (+ work-y gap) master-w inner-h 1)
                           (apply-geom entry (+ gap master-w gap)
                                       (+ work-y gap (* (1- idx) (+ stack-h gap)))
                                       stack-w stack-h 1)))))
            (:monocle
             (dolist (entry tiled)
               (apply-geom entry gap (+ work-y gap) (max 64 inner-w) (max 64 inner-h))))
            (:tabbed
             (let ((tab-y (+ work-y gap +tab-bar-height+))
                   (tab-h (max 64 (- inner-h +tab-bar-height+))))
               (dolist (entry tiled)
                 (apply-geom entry gap tab-y (max 64 inner-w) tab-h)))))))
      ;; Floating windows preserve explicit float geometry (flags: 9 = active+floating, 13 = active+maximized+floating)
      (dolist (entry floating)
        (apply-geom entry (surface-entry-float-x entry) (surface-entry-float-y entry)
                    (max 220 (surface-entry-float-width entry)) (max 140 (surface-entry-float-height entry))
                    (if (getf (surface-entry-ext entry) :maximized) 13 9)))
      ;; Fullscreen window overrides to full edge-to-edge output geometry with fullscreen state flag
      (let ((fs-id (engine-fullscreen-surface-id engine)))
        (when (/= fs-id +hal-handle-null+)
          (let ((fse (%find-surface-entry engine fs-id)))
            (when (and fse (eq (surface-entry-activity fse) (engine-active-activity engine)))
              (setf (surface-entry-x fse) 0
                    (surface-entry-y fse) 0
                    (surface-entry-width fse) out-w
                    (surface-entry-height fse) out-h
                    (surface-entry-chrome-dirty-p fse) t)
              (when (eq (surface-entry-kind fse) :foreign)
                (configure-entry engine fse out-w out-h 3)))))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(activity-descriptor activity-name activity-layout engine-find-activity
            engine-create-activity engine-rename-activity engine-delete-activity
            *window-mapped-hook*)))

(defclass activity-descriptor ()
  ((name :initarg :name :reader activity-name)
   (layout :initarg :layout :reader activity-layout)
   (previous-layout :initform :master-stack :accessor activity-previous-layout))
  (:documentation "Stable presentation identity for a workspace, including across renames."))

(defmethod present-object ((activity activity-descriptor))
  (values 'desktop-activity (format nil "~S (~A)" (activity-name activity) (activity-layout activity))))

(deftype activity-layout-mode () '(member :tiled :bsp :master-stack :monocle :tabbed :floating))

;; Extend the live descriptor, including in images that already loaded user settings.
(let ((setting (find-setting :default-layout)))
  (unless (member :bsp (setting-value-type setting))
    (setf (slot-value setting 'generix.protocol::value-type)
          (append (setting-value-type setting) '(:bsp)))))

(defun %activity-descriptors (engine)
  ;; EXT lets engines already alive when this file is loaded acquire the model.
  (or (getf (engine-ext engine) :activity-descriptors)
      (setf (getf (engine-ext engine) :activity-descriptors)
            (loop for name in (engine-activities engine)
                  collect (make-instance 'activity-descriptor :name name :layout (engine-layout-mode engine))))))

(defun engine-find-activity (engine designator)
  (if (typep designator 'activity-descriptor)
      (find designator (%activity-descriptors engine))
      (find designator (%activity-descriptors engine) :key #'activity-name)))

(defun %publish-activities (engine descriptors)
  (setf (getf (engine-ext engine) :activity-descriptors) descriptors
        (engine-activities engine) (mapcar #'activity-name descriptors))
  (engine-mark-dirty engine))

(defun engine-create-activity (engine name &key (layout (engine-layout-mode engine)))
  (check-type name keyword)
  (check-type layout activity-layout-mode)
  (when (engine-find-activity engine name) (error "Activity ~S already exists." name))
  (let ((descriptor (make-instance 'activity-descriptor :name name :layout layout)))
    (%publish-activities engine (append (%activity-descriptors engine) (list descriptor)))
    descriptor))

(defun %ensure-activity (engine designator)
  (or (engine-find-activity engine designator) (engine-create-activity engine designator)))

(defun %reassign-activity (engine old new)
  (dolist (entry (engine-list-all-active-surfaces engine))
    (when (eq old (surface-entry-activity entry)) (setf (surface-entry-activity entry) new))))

(defun %mutable-activity (engine designator)
  (let ((activity (engine-find-activity engine designator)))
    (unless activity (error "Unknown activity ~S." designator))
    (when (eq :dev (activity-name activity)) (error ":DEV is the permanent home activity."))
    activity))

(defun engine-rename-activity (engine designator new-name)
  (check-type new-name keyword)
  (let* ((activity (%mutable-activity engine designator)) (old (activity-name activity)))
    (unless (eq old new-name)
      (when (engine-find-activity engine new-name) (error "Activity ~S already exists." new-name))
      (%reassign-activity engine old new-name)
      (when (eq old (engine-active-activity engine)) (setf (engine-active-activity engine) new-name))
      (setf (slot-value activity 'name) new-name)
      (%publish-activities engine (%activity-descriptors engine)))
    activity))

(defvar *window-mapped-hook* nil
  "Symbol-backed Tier 2 policy invoked once with ENGINE and a newly registered entry.")

(defun engine-register-native-window (engine title &key (app-id "generix")
                                                        (activity (engine-active-activity engine))
                                                        peer)
  "Register a first-class native Lisp window peer into ENGINE's flat Tier 1 surface table."
  (let ((idx (%allocate-surface-slot engine)))
    (unless idx
      (error "Maximum managed window count (~D) reached" +max-managed-surfaces+))
    (let* ((descriptor (%ensure-activity engine activity))
           (nid (engine-next-native-id engine))
           (entry (the surface-entry (svref (engine-surfaces engine) idx))))
      (incf (engine-next-native-id engine))
      (setf (surface-entry-id entry) nid
            (surface-entry-ext entry) nil
            (surface-entry-kind entry) :native
            (surface-entry-texture-id entry) +hal-handle-null+
            (surface-entry-activity entry) (activity-name descriptor)
            (surface-entry-peer entry) peer
            (surface-entry-width entry) 400
            (surface-entry-height entry) 300
            (surface-entry-floating-p entry) nil
            (surface-entry-z-order entry) 0
            (surface-entry-float-x entry) 0
            (surface-entry-float-y entry) 0
            (surface-entry-float-width entry) 0
            (surface-entry-float-height entry) 0
            (surface-entry-active-p entry) t
            (surface-entry-app-id entry) app-id
            (surface-entry-title entry) title)
      (if (eq (activity-layout descriptor) :floating)
          (%spawn-floated-entry engine nid)
          (engine-reconfigure-surfaces engine))
      (when *window-mapped-hook* (funcall *window-mapped-hook* engine entry))
      entry)))

(defun engine-unregister-window (engine sid)
  (let ((entry (%find-surface-entry engine sid)))
    (when entry
      (when (/= (surface-entry-chrome-texture-id entry) +hal-handle-null+)
        (backend-destroy-texture (engine-backend engine) (surface-entry-chrome-texture-id entry)))
      (when (and (surface-entry-chrome-canvas entry) (getf (surface-entry-ext entry) :free-canvas))
        (funcall (getf (surface-entry-ext entry) :free-canvas) (surface-entry-chrome-canvas entry)))
      (setf (surface-entry-ext entry) nil
            (surface-entry-active-p entry) nil
            (surface-entry-floating-p entry) nil
            (surface-entry-z-order entry) 0
            (surface-entry-id entry) +hal-handle-null+
            (surface-entry-texture-id entry) +hal-handle-null+
            (surface-entry-chrome-texture-id entry) +hal-handle-null+
            (surface-entry-chrome-canvas entry) nil
            (surface-entry-chrome-w entry) 0
            (surface-entry-chrome-h entry) 0
            (surface-entry-chrome-dirty-p entry) t
            (surface-entry-peer entry) nil)
      (when (= (engine-focused-surface-id engine) sid)
        (let ((rem (engine-list-active-surfaces engine)))
          (setf (engine-focused-surface-id engine)
                (if rem (surface-entry-id (first rem)) +hal-handle-null+))))
      (when (= (engine-highlighted-surface-id engine) sid)
        (setf (engine-highlighted-surface-id engine) +hal-handle-null+))
      (when (= (engine-fullscreen-surface-id engine) sid)
        (setf (engine-fullscreen-surface-id engine) +hal-handle-null+))
      (engine-reconfigure-surfaces engine)
      t)))

(defun engine-set-fullscreen (engine sid fullscreen-p)
  "Enter or exit true edge-to-edge fullscreen for SID."
  (let* ((old-id (engine-fullscreen-surface-id engine))
         (target (and fullscreen-p (%find-surface-entry engine sid))))
    (setf (engine-fullscreen-surface-id engine)
          (if target sid +hal-handle-null+))
    (when (and (/= old-id +hal-handle-null+) (/= old-id (engine-fullscreen-surface-id engine)))
      (let ((old (%find-surface-entry engine old-id)))
        (when (and old (eq (surface-entry-kind old) :foreign))
          (configure-entry engine old (surface-entry-width old) (surface-entry-height old) 1))))
    (when target (remf (surface-entry-ext target) :shade-height))
    (when (and target (eq (surface-entry-activity target) (engine-active-activity engine)))
      (setf (engine-focused-surface-id engine) sid))
    (engine-reconfigure-surfaces engine)
    (/= (engine-fullscreen-surface-id engine) +hal-handle-null+)))

(defun engine-toggle-fullscreen (engine &optional sid)
  "Toggle edge-to-edge fullscreen on SID (or currently focused surface)."
  (let ((target-id (or sid (engine-focused-surface-id engine))))
    (if (= (engine-fullscreen-surface-id engine) target-id)
        (engine-set-fullscreen engine target-id nil)
        (when (/= target-id +hal-handle-null+)
          (engine-set-fullscreen engine target-id t)))))

(defun %modal-app-id-p (app-id)
  (or (string= app-id "command-palette")
      (string= app-id "run-launcher")))

(defun %spawn-floated-entry (engine sid &key width height)
  "Float a newly spawned window with centered, gently cascaded geometry."
  (multiple-value-bind (work-y out-w work-h) (%work-bounds engine)
    (let* ((ow (truncate out-w))
           (wy (truncate work-y))
           (wh (truncate work-h))
           (n-float (count-if #'surface-entry-floating-p (engine-list-active-surfaces engine)))
           (step (* 26 (mod n-float 6)))
           (fw (max 320 (min (- ow 32) (or width (truncate (* ow 58) 100)))))
           (fh (max 220 (min (- wh 24) (or height (truncate (* wh 66) 100)))))
           (fx (max 12 (min (- ow fw 12) (+ (truncate (- ow fw) 2) step))))
           (fy (max (+ wy 8) (min (- (+ wy wh) fh 8) (+ wy (truncate (- wh fh) 2) step)))))
      (engine-set-floating engine sid t :x fx :y fy :width fw :height fh))))

(defun engine-set-bsp-ratio (engine ratio)
  "Set the first child's share of each split, between 10% and 90%."
  (check-type ratio (real 1/10 9/10))
  (setf (getf (engine-ext engine) :bsp-ratio) ratio)
  (engine-reconfigure-surfaces engine)
  ratio)

(defun %install-layout-hook (engine mode)
  (let ((hook (ecase mode
                (:tiled 'default-tiled-layout)
                (:bsp 'bsp-layout)
                (:master-stack 'master-stack-layout)
                (:monocle 'monocle-layout)
                (:tabbed 'tabbed-layout)
                (:floating 'floating-layout))))
    (setf (engine-layout-mode engine) mode)
    (update-guarded-hook (engine-layout-hook engine) hook)))

(defun engine-set-layout-mode (engine mode)
  "Hot-swap ENGINE's active layout hook among :TILED, :BSP, :MASTER-STACK, :TABBED, :MONOCLE, and :FLOATING.
Uses symbol-backed hooks so live (DEFUN ...) redefinitions take effect immediately."
  (let ((prev (engine-layout-mode engine)))
    (%install-layout-hook engine mode)
    (setf (slot-value (%ensure-activity engine (engine-active-activity engine)) 'layout) mode)
    (cond
      ((eq mode :floating)
       (dolist (entry (engine-list-active-surfaces engine))
         (unless (surface-entry-floating-p entry)
           (%spawn-floated-entry engine (surface-entry-id entry)))))
      ((and (eq prev :floating) (not (eq mode :floating)))
       (dolist (entry (engine-list-active-surfaces engine))
         (when (and (surface-entry-floating-p entry)
                    (not (%modal-app-id-p (surface-entry-app-id entry))))
           (remf (surface-entry-ext entry) :before-maximize)
           (remf (surface-entry-ext entry) :maximized)
           (setf (surface-entry-floating-p entry) nil)))))
    (engine-reconfigure-surfaces engine)
    mode))

(defun engine-set-window-gap (engine gap-px)
  "Update window gap in pixels and immediately reconfigure tiled surfaces."
  (setf (engine-window-gap engine) (float gap-px 1.0f0))
  (engine-reconfigure-surfaces engine)
  gap-px)

(defun engine-set-activity (engine activity)
  "Switch active Genera Activity / workspace and focus its first window if any."
  (let ((descriptor (%ensure-activity engine activity)))
    (setf activity (activity-name descriptor)
          (engine-active-activity engine) activity)
    ;; Switching workspaces must preserve individually floated or snapped windows.
    (%install-layout-hook engine (activity-layout descriptor)))
  (let ((wins (engine-list-active-surfaces engine)))
    (setf (engine-focused-surface-id engine)
          (if wins (surface-entry-id (first wins)) +hal-handle-null+)))
  (engine-reconfigure-surfaces engine)
  activity)

(defun engine-move-surface-to-activity (engine sid activity)
  "Move window SID to ACTIVITY and reconfigure."
  (let ((entry (%find-surface-entry engine sid)))
    (when entry
      (setf activity (activity-name (%ensure-activity engine activity)))
      (setf (surface-entry-activity entry) activity)
      (when (and (eq :floating (activity-layout (engine-find-activity engine activity)))
                 (not (surface-entry-floating-p entry)))
        (%spawn-floated-entry engine sid))
      (when (and (= (engine-fullscreen-surface-id engine) sid)
                 (not (eq activity (engine-active-activity engine))))
        (setf (engine-fullscreen-surface-id engine) +hal-handle-null+))
      (when (and (= (engine-focused-surface-id engine) sid)
                 (not (eq activity (engine-active-activity engine))))
        (let ((rem (engine-list-active-surfaces engine)))
          (setf (engine-focused-surface-id engine)
                (if rem (surface-entry-id (first rem)) +hal-handle-null+))))
      (engine-reconfigure-surfaces engine)
      entry)))

(defun engine-delete-activity (engine designator)
  (let* ((activity (%mutable-activity engine designator)) (name (activity-name activity)))
    (%reassign-activity engine name :dev)
    (%publish-activities engine (remove activity (%activity-descriptors engine)))
    (if (eq name (engine-active-activity engine))
        (engine-set-activity engine :dev)
        (engine-reconfigure-surfaces engine))
    activity))

(defun restore-activity-layouts (engine layouts active)
  ;; Retain the identity of descriptors already spliced into a live Listener.
  (dolist (name (engine-activities engine))
    (unless (assoc name layouts) (%reassign-activity engine name :dev)))
  (%publish-activities engine
    (loop for (name mode) in layouts
          for descriptor = (or (engine-find-activity engine name)
                               (make-instance 'activity-descriptor :name name :layout mode))
          do (setf (slot-value descriptor 'layout) mode)
          collect descriptor))
  (engine-set-activity engine active))

(defun %cycle-focus (engine delta)
  (let* ((wins (engine-list-active-surfaces engine))
         (n (length wins)))
    (when (> n 0)
      (let* ((cur-id (engine-focused-surface-id engine))
             (pos (or (position cur-id wins :key #'surface-entry-id) 0))
             (next (nth (mod (+ pos delta) n) wins)))
        (setf (engine-focused-surface-id engine) (surface-entry-id next)
              (engine-scene-dirty-p engine) t)
        (when (eq (surface-entry-kind next) :foreign)
          (backend-focus-surface (engine-backend engine) 0 (surface-entry-id next)))
        next))))

(defun engine-focus-next (engine) (%cycle-focus engine 1))
(defun engine-focus-prev (engine) (%cycle-focus engine -1))

(defun engine-promote-to-master (engine &optional sid)
  "Swap SID (or currently focused window) into slot 0 of the active Activity."
  (let* ((target-id (or sid (engine-focused-surface-id engine)))
         (act (engine-active-activity engine))
         (surfaces (engine-surfaces engine))
         (n (engine-surface-count engine))
         (first-idx nil)
         (target-idx nil))
    (dotimes (i n)
      (let ((e (svref surfaces i)))
        (when (and (surface-entry-active-p e) (eq (surface-entry-activity e) act))
          (unless first-idx (setf first-idx i))
          (when (= (surface-entry-id e) target-id)
            (setf target-idx i)))))
    (when (and first-idx target-idx (/= first-idx target-idx))
      (rotatef (svref surfaces first-idx) (svref surfaces target-idx))
      (engine-reconfigure-surfaces engine)
      (svref surfaces first-idx))))

;;; ---------------------------------------------------------------------------
;;; Floating Window Controls (Toggle, Raise, Move, Resize)
;;; ---------------------------------------------------------------------------

(defun engine-raise-window (engine sid)
  "Raise floating window SID to the top of the Z-order stack."
  (let ((entry (%find-surface-entry engine sid)))
    (when entry
      (setf (surface-entry-z-order entry) (incf (engine-next-z-order engine))
            (engine-scene-dirty-p engine) t)
      entry)))

(defun engine-set-floating (engine sid floating-p &key x y width height maximized)
  "Set whether window SID is floating. Initializes centered geometry on first float
unless explicit X/Y/WIDTH/HEIGHT are supplied."
  (let ((entry (%find-surface-entry engine sid)))
    (when entry
      (setf (surface-entry-floating-p entry) (not (null floating-p))
            (getf (surface-entry-ext entry) :maximized) maximized)
      (unless maximized (remf (surface-entry-ext entry) :before-maximize))
      (when floating-p
        (let* ((out-w (engine-output-width engine))
               (out-h (engine-output-height engine))
               (def-w (max 320 (min 760 (truncate (* out-w 56) 100))))
               (def-h (max 220 (min 520 (truncate (* out-h 60) 100))))
               (fw (or width (if (> (surface-entry-float-width entry) 0)
                                 (surface-entry-float-width entry)
                                 def-w)))
               (fh (or height (if (> (surface-entry-float-height entry) 0)
                                  (surface-entry-float-height entry)
                                  def-h)))
               (fx (or x (if (> (surface-entry-float-width entry) 0)
                             (surface-entry-float-x entry)
                             (max 16 (truncate (- out-w fw) 2)))))
               (fy (or y (if (> (surface-entry-float-height entry) 0)
                             (surface-entry-float-y entry)
                             (max 44 (truncate (- out-h fh) 2))))))
          (setf (surface-entry-float-x entry) fx
                (surface-entry-float-y entry) fy
                (surface-entry-float-width entry) fw
                (surface-entry-float-height entry) fh
                (surface-entry-z-order entry) (incf (engine-next-z-order engine)))))
      (engine-reconfigure-surfaces engine)
      entry)))

(defun engine-toggle-floating (engine &optional sid)
  "Toggle floating state on SID (or currently focused window)."
  (let* ((target-id (or sid (engine-focused-surface-id engine)))
         (entry (%find-surface-entry engine target-id)))
    (when entry
      (engine-set-floating engine target-id (not (surface-entry-floating-p entry))))))

(defun desktop-bounds (engine &key reserve-panels)
  "Return the logical union as LEFT, TOP, RIGHT, BOTTOM. Only reserve chrome on an outer edge it occupies."
  (let* ((outputs (engine-list-outputs engine))
         (primary (find (engine-output-id engine) outputs :key #'output-entry-id))
         (primary-y (if primary (output-entry-y primary) 0)))
    (loop for o in outputs
          minimize (output-entry-x o) into left minimize (output-entry-y o) into top
          maximize (+ (output-entry-x o) (output-entry-width o)) into right
          maximize (+ (output-entry-y o) (output-entry-height o)) into bottom
          finally
             (unless outputs
               (setf left 0 top 0 right (engine-output-width engine) bottom (engine-output-height engine)))
             (multiple-value-bind (bar width height) (%work-bounds engine)
               (declare (ignore width))
               (let ((lower-margin (- (engine-output-height engine) (truncate bar) (truncate height))))
                 (return (values left
                                 (if (and reserve-panels (= top primary-y)) (+ top (truncate bar)) top)
                                 right
                                 (if (and reserve-panels (= bottom (+ primary-y (engine-output-height engine))))
                                     (- bottom lower-margin) bottom))))))))

(defun engine-snap-window (engine sid region &key force-maximize-p)
  "Snap window SID to a work-area REGION (auto-floating it if currently tiled):
:LEFT, :RIGHT, :TOP, :BOTTOM, :TOP-LEFT, :TOP-RIGHT, :BOTTOM-LEFT, :BOTTOM-RIGHT, :MAXIMIZE, :CENTER."
  (let ((entry (%find-surface-entry engine sid)))
    (when entry
      (multiple-value-bind (left work-y right bottom) (desktop-bounds engine :reserve-panels t)
        (let* ((gap (truncate (engine-window-gap engine)))
               (wy (+ (truncate work-y) gap))
               (iw (max 240 (- right left (* 2 gap))))
               (ih (max 160 (- bottom work-y (* 2 gap))))
               (hw (max 220 (truncate (- iw gap) 2)))
               (rw (max 220 (- iw hw gap)))
               (hh (max 140 (truncate (- ih gap) 2)))
               (bh (max 140 (- ih hh gap)))
               (cw (max 320 (min iw (truncate (* iw 62) 100))))
               (ch (max 220 (min ih (truncate (* ih 68) 100))))
               (already-max-p (and (surface-entry-floating-p entry)
                                   (<= (abs (- (surface-entry-float-width entry) iw)) 4)
                                   (<= (abs (- (surface-entry-float-height entry) ih)) 4)))
               (eff-region (if (and (eq region :maximize) (not force-maximize-p) already-max-p)
                               :center
                               region)))
          (multiple-value-bind (sx sy sw sh)
              (case eff-region
                (:left         (values gap wy hw ih))
                (:right        (values (+ gap hw gap) wy rw ih))
                (:top          (values gap wy iw hh))
                (:bottom       (values gap (+ wy hh gap) iw bh))
                (:top-left     (values gap wy hw hh))
                (:top-right    (values (+ gap hw gap) wy rw hh))
                (:bottom-left  (values gap (+ wy hh gap) hw bh))
                (:bottom-right (values (+ gap hw gap) (+ wy hh gap) rw bh))
                (:maximize     (values gap wy iw ih))
                (otherwise     (values (+ gap (truncate (- iw cw) 2))
                                       (+ wy (truncate (- ih ch) 2))
                                       cw ch)))
            (when (and (eq eff-region :maximize) (null (getf (surface-entry-ext entry) :before-maximize)))
              (setf (getf (surface-entry-ext entry) :before-maximize)
                    (list (surface-entry-floating-p entry) (surface-entry-x entry) (surface-entry-y entry)
                          (surface-entry-width entry) (surface-entry-height entry))))
            (engine-set-floating engine sid t :x (+ left sx) :y sy :width sw :height sh
                                 :maximized (eq eff-region :maximize))))))))

(defun engine-move-floating (engine sid new-x new-y)
  "Move floating window SID to (NEW-X, NEW-Y) with top-bar clamping."
  (let ((entry (%find-surface-entry engine sid)))
    (when (and entry (surface-entry-floating-p entry))
      (multiple-value-bind (left top right bottom) (desktop-bounds engine :reserve-panels t)
        (let ((cx (max (+ left 40 (- (surface-entry-width entry))) (min (- right 40) (truncate new-x))))
              (cy (max (+ top 4) (min (- bottom 32) (truncate new-y)))))
          (setf (surface-entry-float-x entry) cx
                (surface-entry-float-y entry) cy
                (surface-entry-x entry) cx
                (surface-entry-y entry) cy
                (engine-scene-dirty-p engine) t)
          entry)))))

(defun engine-resize-floating (engine sid new-w new-h)
  "Resize floating window SID to (NEW-W, NEW-H) and notify foreign Wayland client if applicable."
  (let ((entry (%find-surface-entry engine sid)))
    (when (and entry (surface-entry-floating-p entry))
      (multiple-value-bind (left top right bottom) (desktop-bounds engine)
        (let ((cw (max 220 (min (- right (max left (surface-entry-x entry))) (truncate new-w))))
              (ch (if (surface-shaded-p entry) (surface-entry-float-height entry)
                      (max 140 (min (- bottom (max top (surface-entry-y entry))) (truncate new-h))))))
          (remf (surface-entry-ext entry) :maximized)
          (remf (surface-entry-ext entry) :before-maximize)
          (setf (surface-entry-float-width entry) cw
                (surface-entry-float-height entry) ch
                (surface-entry-width entry) cw
                (surface-entry-height entry) ch
                (surface-entry-chrome-dirty-p entry) t
                (engine-scene-dirty-p engine) t)
          (when (eq (surface-entry-kind entry) :foreign)
            (configure-entry engine entry cw ch 9))
          entry)))))

;;; ---------------------------------------------------------------------------
;;; Event Processing & Zero-Cons Arena Frame Tick
;;; ---------------------------------------------------------------------------

(defun %register-surface (engine sid w h app-id title &key transient-p csd)
  (let ((idx (%allocate-surface-slot engine)))
    (when idx
      (let ((entry (the surface-entry (svref (engine-surfaces engine) idx))))
        (setf (surface-entry-id entry) sid
              (surface-entry-ext entry) (when csd (list :csd t))
              (surface-entry-kind entry) :foreign
              (surface-entry-texture-id entry) +hal-handle-null+
              (surface-entry-activity entry) (engine-active-activity engine)
              (surface-entry-peer entry) nil
              (surface-entry-width entry) w
              (surface-entry-height entry) h
              (surface-entry-floating-p entry) nil
              (surface-entry-z-order entry) 0
              (surface-entry-float-x entry) 0
              (surface-entry-float-y entry) 0
              (surface-entry-float-width entry) 0
              (surface-entry-float-height entry) 0
              (surface-entry-active-p entry) t
              (surface-entry-app-id entry) app-id
              (surface-entry-title entry) title)
        (when (= (engine-focused-surface-id engine) +hal-handle-null+)
          (setf (engine-focused-surface-id engine) sid))
        (cond
          ((and transient-p (setting-value :auto-float-dialogs))
           (engine-set-floating engine sid t
                                :width (when (> w 160) w)
                                :height (when (> h 100) h)))
          ((eq (engine-layout-mode engine) :floating)
           (%spawn-floated-entry engine sid
                                 :width (when (> w 220) (min w (truncate (* (engine-output-width engine) 75) 100)))
                                 :height (when (> h 160) (min h (truncate (* (engine-output-height engine) 75) 100)))))
          (t
           (engine-reconfigure-surfaces engine)))
        (when *window-mapped-hook* (funcall *window-mapped-hook* engine entry))
        entry))))

(defun %handle-hal-event (engine ev-sap strings-sap)
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer ev-sap strings-sap)
           (optimize (speed 3) (safety 1)))
  (let ((kind (event-kind ev-sap)))
    (cond
      ((= kind +hal-ev-frame-tick+)
       nil)
      ((= kind +hal-ev-output-added+)
       (let ((oid (event-target ev-sap))
             (ox (event-output-x ev-sap))
             (oy (event-output-y ev-sap))
             (ow (event-output-width ev-sap))
             (oh (event-output-height ev-sap))
             (sc (event-output-scale-fp ev-sap)))
         (%upsert-output engine oid ox oy ow oh sc)
         (when (= (engine-output-id engine) +hal-handle-null+)
           (setf (engine-output-id engine) oid
                 (engine-output-width engine) ow
                 (engine-output-height engine) oh))
         (setf (engine-scene-dirty-p engine) t)))
      ((= kind +hal-ev-output-changed+)
       (let ((oid (event-target ev-sap))
             (ox (event-output-x ev-sap))
             (oy (event-output-y ev-sap))
             (w (event-output-width ev-sap))
             (h (event-output-height ev-sap))
             (sc (event-output-scale-fp ev-sap)))
         (%upsert-output engine oid ox oy w h sc)
         (when (or (= (engine-output-id engine) oid)
                   (= (engine-output-id engine) +hal-handle-null+))
           (setf (engine-output-id engine) oid
                 (engine-output-width engine) w
                 (engine-output-height engine) h))
         (setf (engine-scene-dirty-p engine) t)
         (sb-vm:without-arena
           (engine-reconfigure-surfaces engine)
           (let ((cb (engine-input-callback engine)))
             (when (functionp cb)
               (funcall cb :output-changed (engine-output-width engine) (engine-output-height engine) 0 0))))))
      ((= kind +hal-ev-output-removed+)
       (sb-vm:without-arena
         (%remove-output engine (event-target ev-sap))
         (setf (engine-scene-dirty-p engine) t)
         (engine-reconfigure-surfaces engine)))
      ((= kind +hal-ev-surface-map+)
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
                              title
                              :csd (logtest 2 (event-flags ev-sap))
                              :transient-p (logtest (event-flags ev-sap) 1)))))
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
               (when (and (logtest 4 (event-flags ev-sap))
                          (not (eq (surface-client-decorated-p entry) (logtest 2 (event-flags ev-sap)))))
                 (setf (getf (surface-entry-ext entry) :csd) (logtest 2 (event-flags ev-sap)))
                 (engine-reconfigure-surfaces engine))
               (setf (surface-entry-chrome-dirty-p entry) t)
               (when (> (length app-id) 0) (setf (surface-entry-app-id entry) app-id))
               (when (> (length title) 0) (setf (surface-entry-title entry) title))
               (setf (engine-scene-dirty-p engine) t))))))
      ((= kind +hal-ev-surface-unmap+)
       (sb-vm:without-arena
         (engine-unregister-window engine (event-target ev-sap))))
      ((= kind +hal-ev-surface-request+)
       (let ((sid (event-target ev-sap))
             (req (event-surface-request-kind ev-sap))
             (fl  (event-flags ev-sap))
             (edg (event-surface-request-edges ev-sap))
             (cb  (engine-input-callback engine)))
         (when (functionp cb)
           (sb-vm:without-arena
             (funcall cb :surface-request sid req fl edg)))))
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
      ((= kind +hal-ev-pointer-axis+)
       (let ((dx (event-pointer-axis-dx ev-sap))
             (dy (event-pointer-axis-dy ev-sap))
             (disc (event-pointer-axis-discrete ev-sap))
             (cb (engine-input-callback engine)))
         (when (functionp cb)
           (sb-vm:without-arena
             (funcall cb :pointer-axis dx dy disc 0)))))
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
       (setf (engine-emergency-triggered-p engine) t
             (engine-scene-dirty-p engine) t)
       (reset-guarded-hook (engine-layout-hook engine)))
      (t nil))))

(defun engine-tick (engine &key (force-commit t))
  "Execute one Tier 1 frame cycle inside the SBCL per-frame arena (0 GC bytes steady-state).
When FORCE-COMMIT is NIL and ENGINE's scene is clean, drains events without rebuilding
or committing a redundant frame to Tier 0 (true idle-sleep behavior)."
  (declare (type tier1-engine engine)
           (optimize (speed 3) (safety 1)))
  (let* ((backend (engine-backend engine))
         (arena (engine-arena engine))
         (gc-before (the fixnum (sb-ext:get-bytes-consed)))
         (committed-p nil))
    (declare (type fixnum gc-before))
    (sb-vm:with-arena (arena)
      (flet ((on-event (ev-sap strings-sap)
               (%handle-hal-event engine ev-sap strings-sap)))
        (declare (dynamic-extent #'on-event))
        (backend-drain-events backend #'on-event))
      (when (or force-commit (engine-scene-dirty-p engine))
        (let ((fbuf-sap (backend-begin-frame backend (engine-output-id engine))))
          (invoke-guarded-hook-2 (engine-layout-hook engine) engine fbuf-sap)
          (backend-commit-frame backend fbuf-sap)
          (setf (engine-scene-dirty-p engine) nil
                committed-p t))))
    (let* ((arena-used (the fixnum (sb-vm:arena-bytes-used arena)))
           (gc-after (the fixnum (sb-ext:get-bytes-consed)))
           (gc-delta (the fixnum (- gc-after gc-before))))
      (declare (type fixnum arena-used gc-after gc-delta))
      (sb-vm:rewind-arena arena)
      (setf (engine-last-arena-bytes engine) arena-used
            (engine-last-gc-bytes engine) gc-delta)
      (when committed-p
        (incf (engine-frame-count engine)))
      gc-delta)))
