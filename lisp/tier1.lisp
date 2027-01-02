(in-package #:generix.tier1)

(deftype activity-layout-mode () '(member :bsp :tabbed :floating))

(defun normalize-layout-mode (mode)
  (ecase mode
    ((:master-stack :tiled :bsp) :bsp)
    ((:monocle :tabbed) :tabbed)
    (:floating :floating)))

(defconstant +max-managed-surfaces+ 256)
(defconstant +max-managed-outputs+ 16)
(defconstant +output-scale-fp-one+ 65536)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+output-scale-fp-one+ output-scale-factor scale-logical-px
            engine-outputs engine-output-count engine-output-generation
            engine-overview-texture
            engine-output-backdrop-textures engine-output-lock-textures engine-output-overview-textures
            engine-output-index
            engine-output-backdrop-texture engine-output-lock-texture engine-output-overview-texture
            engine-clear-output-textures engine-emit-overview-quads
            *window-springs-enabled-p* *suppress-window-springs*
            engine-window-springs-active-p engine-step-window-springs)))

(defstruct output-entry
  (id 0 :type (unsigned-byte 64))
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (width 0 :type (unsigned-byte 32))
  (height 0 :type (unsigned-byte 32))
  (scale-fp 65536 :type (unsigned-byte 32))
  (active-p nil :type boolean)
  (ext nil))

(defstruct (gpu-sub-quad (:conc-name gpu-sub-quad-))
  "Embedded Tier 0 GPU-resident textured sub-quad attached to a native window's SURFACE-ENTRY.
Coordinates (X, Y, W, H) are window-local logical pixels relative to (SURFACE-ENTRY-X, SURFACE-ENTRY-Y)."
  (owner nil)
  (texture-id +hal-handle-null+ :type (unsigned-byte 64))
  (x 0.0f0 :type single-float)
  (y 0.0f0 :type single-float)
  (w 0.0f0 :type single-float)
  (h 0.0f0 :type single-float)
  (visible-p t :type boolean))

(dolist (pair '((make-gpu-sub-quad        . "Construct a GPU-SUB-QUAD attached to a native window surface.")
                (gpu-sub-quad-p           . "Return true if object is a GPU-SUB-QUAD.")
                (gpu-sub-quad-owner       . "Return or set the owning widget/object key of a GPU-SUB-QUAD.")
                (gpu-sub-quad-texture-id  . "Return or set the HAL texture handle of a GPU-SUB-QUAD.")
                (gpu-sub-quad-x           . "Return or set the window-local X offset of a GPU-SUB-QUAD.")
                (gpu-sub-quad-y           . "Return or set the window-local Y offset of a GPU-SUB-QUAD.")
                (gpu-sub-quad-w           . "Return or set the logical width of a GPU-SUB-QUAD.")
                (gpu-sub-quad-h           . "Return or set the logical height of a GPU-SUB-QUAD.")
                (gpu-sub-quad-visible-p   . "Return or set whether a GPU-SUB-QUAD is currently emitted.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defstruct surface-entry
  (output-id 0 :type (unsigned-byte 64))
  (id 0 :type (unsigned-byte 64))
  (kind :foreign :type symbol)           ;; :foreign (Wayland) or :native (Lisp window)
  (texture-id 0 :type (unsigned-byte 64)) ;; GPU texture handle for :native windows
  (chrome-texture-id 0 :type (unsigned-byte 64)) ;; Unified SSD Motif chrome texture for :foreign windows
  (chrome-canvas nil)                    ;; Off-heap BGRA canvas for :foreign SSD frame
  (chrome-w 0 :type fixnum)
  (chrome-h 0 :type fixnum)
  (chrome-dirty-p t :type boolean)
  (extra-bottom-inset 0 :type fixnum)    ;; Per-surface bottom chrome strip height (e.g. Firefox modeline)
  (activity :dev :type symbol)           ;; An Activity keyword, or NIL while parked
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
  (hidden-p nil :type boolean)           ;; T while pooled/hidden (excluded from scene/focus/lists)
  (app-id "" :type simple-string)
  (title "" :type simple-string)
  (gpu-quads nil :type list)             ;; Embedded Tier 0 GPU sub-quads (0 B when NIL)
  ;; Generic embedded foreign surface slot for native windows (0 B per frame)
  (embedded-foreign-id 0 :type (unsigned-byte 64))
  (embedded-foreign-x 0.0f0 :type single-float)
  (embedded-foreign-y 0.0f0 :type single-float)
  (embedded-foreign-w 0.0f0 :type single-float)
  (embedded-foreign-h 0.0f0 :type single-float)
  ;; Phase A.2 120 Hz unboxed compositor window geometry springs (0 B GC)
  (anim-has-geom-p nil :type boolean)
  (anim-active-p nil :type boolean)
  (anim-from-x 0.0f0 :type single-float)
  (anim-from-y 0.0f0 :type single-float)
  (anim-from-w 0.0f0 :type single-float)
  (anim-from-h 0.0f0 :type single-float)
  (anim-cur-x 0.0f0 :type single-float)
  (anim-cur-y 0.0f0 :type single-float)
  (anim-cur-w 0.0f0 :type single-float)
  (anim-cur-h 0.0f0 :type single-float)
  (anim-start-ms 0 :type fixnum)
  (anim-dur-ms 0 :type fixnum)
  (ext nil))

(setf (documentation 'surface-entry-gpu-quads 'function)
      "Return or set the list of GPU-SUB-QUAD entries embedded inside a native SURFACE-ENTRY.")
(setf (documentation 'surface-entry-embedded-foreign-id 'function)
      "Return or set the HAL handle of a foreign surface embedded inside a native SURFACE-ENTRY (0 when none).")

(defvar *embedded-surface-claimers* nil
  "Alist of (OWNER . FN) predicates consulted when a foreign surface maps or updates its app-id.
Each FN is called as (FN ENGINE ENTRY); returning non-NIL claims ENTRY as an embedded child
surface so Tier 1 keeps it hidden from BSP tiling, focus cycling, and top-level window lists.")

(defun register-embedded-surface-claimer (owner fn)
  "Register FN under OWNER in *EMBEDDED-SURFACE-CLAIMERS* to claim embedded foreign surfaces."
  (setf *embedded-surface-claimers*
        (acons owner fn (remove owner *embedded-surface-claimers* :key #'car :test #'eq)))
  owner)

(defun unregister-embedded-surface-claimer (owner)
  "Remove OWNER from *EMBEDDED-SURFACE-CLAIMERS*."
  (setf *embedded-surface-claimers*
        (remove owner *embedded-surface-claimers* :key #'car :test #'eq))
  (values))

(defun %claim-embedded-surface-p (engine entry)
  (dolist (pair *embedded-surface-claimers* nil)
    (when (ignore-errors (funcall (cdr pair) engine entry))
      (return t))))

(defun surface-entry-embedded-foreign-rect (entry)
  "Return (VALUES FOREIGN-ID X Y W H) for the embedded foreign surface on ENTRY."
  (if entry
      (values (surface-entry-embedded-foreign-id entry)
              (surface-entry-embedded-foreign-x entry)
              (surface-entry-embedded-foreign-y entry)
              (surface-entry-embedded-foreign-w entry)
              (surface-entry-embedded-foreign-h entry))
      (values +hal-handle-null+ 0.0f0 0.0f0 0.0f0 0.0f0)))

(defun surface-entry-attach-foreign-surface (entry foreign-id x y w h)
  "Attach foreign surface FOREIGN-ID to native SURFACE-ENTRY ENTRY at window-local rect (X, Y, W, H) (0 B GC)."
  (when entry
    (setf (surface-entry-embedded-foreign-id entry) (or foreign-id +hal-handle-null+)
          (surface-entry-embedded-foreign-x entry) (float x 1.0f0)
          (surface-entry-embedded-foreign-y entry) (float y 1.0f0)
          (surface-entry-embedded-foreign-w entry) (max 0.0f0 (float w 1.0f0))
          (surface-entry-embedded-foreign-h entry) (max 0.0f0 (float h 1.0f0))))
  entry)

(defun surface-entry-detach-foreign-surface (entry)
  "Detach any embedded foreign surface from native SURFACE-ENTRY ENTRY (0 B GC)."
  (when entry
    (setf (surface-entry-embedded-foreign-id entry) +hal-handle-null+
          (surface-entry-embedded-foreign-x entry) 0.0f0
          (surface-entry-embedded-foreign-y entry) 0.0f0
          (surface-entry-embedded-foreign-w entry) 0.0f0
          (surface-entry-embedded-foreign-h entry) 0.0f0))
  (values))
(setf (documentation 'surface-entry-extra-bottom-inset 'function)
      "Return or set the per-surface extra bottom inset in logical pixels reserved for an attached compositor strip.")
(setf (documentation 'surface-entry-hidden-p 'function)
      "Return or set whether SURFACE-ENTRY is hidden/pooled (excluded from scene emission, focus, hit-testing, and window lists without entering the Shadow Realm).")

(defun surface-entry-upsert-gpu-quad (entry owner texture-id x y w h &key (visible-p t))
  "Attach or update in place (0 B when already registered) an embedded Tier 0 GPU-SUB-QUAD
owned by OWNER on SURFACE-ENTRY ENTRY at window-local rect (X, Y, W, H). Returns the GPU-SUB-QUAD."
  (when entry
    (let ((fx (float x 1.0f0))
          (fy (float y 1.0f0))
          (fw (max 0.0f0 (float w 1.0f0)))
          (fh (max 0.0f0 (float h 1.0f0)))
          (tex (or texture-id +hal-handle-null+))
          (vis (not (null visible-p))))
      (dolist (q (surface-entry-gpu-quads entry))
        (when (eq (gpu-sub-quad-owner q) owner)
          (setf (gpu-sub-quad-texture-id q) tex
                (gpu-sub-quad-x q) fx
                (gpu-sub-quad-y q) fy
                (gpu-sub-quad-w q) fw
                (gpu-sub-quad-h q) fh
                (gpu-sub-quad-visible-p q) vis)
          (return-from surface-entry-upsert-gpu-quad q)))
      (let ((q (make-gpu-sub-quad :owner owner :texture-id tex
                                  :x fx :y fy :w fw :h fh :visible-p vis)))
        (setf (surface-entry-gpu-quads entry)
              (nconc (surface-entry-gpu-quads entry) (list q)))
        q))))

(defun surface-entry-remove-gpu-quad (entry owner)
  "Remove any embedded GPU-SUB-QUAD owned by OWNER from SURFACE-ENTRY ENTRY."
  (when (and entry (surface-entry-gpu-quads entry))
    (setf (surface-entry-gpu-quads entry)
          (delete owner (surface-entry-gpu-quads entry) :key #'gpu-sub-quad-owner :test #'eq)))
  (values))

(defun surface-entry-clear-gpu-quads (entry)
  "Remove all embedded GPU-SUB-QUAD entries from SURFACE-ENTRY ENTRY."
  (when entry
    (setf (surface-entry-gpu-quads entry) nil))
  (values))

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
  (geometry-generation 0 :type fixnum)
  (output-generation 0 :type fixnum)
  (focused-output-id 0 :type (unsigned-byte 64))
  (panel-output-id 0 :type (unsigned-byte 64))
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
  (overview-texture 0 :type (unsigned-byte 64))
  (output-backdrop-textures (make-array +max-managed-outputs+ :element-type '(unsigned-byte 64) :initial-element 0)
                            :type (simple-array (unsigned-byte 64) (*)))
  (output-lock-textures (make-array +max-managed-outputs+ :element-type '(unsigned-byte 64) :initial-element 0)
                        :type (simple-array (unsigned-byte 64) (*)))
  (output-overview-textures (make-array +max-managed-outputs+ :element-type '(unsigned-byte 64) :initial-element 0)
                            :type (simple-array (unsigned-byte 64) (*)))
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
  (layout-mode :bsp :type symbol)
  (window-gap 12.0f0 :type single-float)
  (pointer-x 0.0f0 :type single-float)
  (pointer-y 0.0f0 :type single-float)
  (chrome-jewel-p t :type boolean)
  (jewel-accent-rgba 0 :type (unsigned-byte 32))
  (swap-flash-rect (make-array 4 :element-type 'single-float :initial-element 0.0f0)
                   :type (simple-array single-float (4)))
  (swap-flash-rgba 0 :type (unsigned-byte 32))
  (input-callback nil)
  (ext nil))

;;; ---------------------------------------------------------------------------
;;; Shared Zero-Cons Chrome & Window Emission Helpers (Tier 1)
;;; ---------------------------------------------------------------------------

(declaim (inline %entry-visible-p %entry-tiled-visible-p %entry-floating-visible-p
                 %work-bounds %emit-backdrop %emit-window-chrome %emit-one-window %emit-bars))

(defun %entry-visible-p (engine entry)
  (declare (type tier1-engine engine)
           (type surface-entry entry)
           (optimize (speed 3) (safety 0)))
  (and (surface-entry-active-p entry)
       (not (surface-entry-hidden-p entry))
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
  (export '(surface-client-decorated-p surface-shaded-p surface-visible-height surface-render-height surface-render-y
            engine-chrome-jewel-p engine-jewel-accent-rgba engine-swap-flash-rect engine-swap-flash-rgba
            bsp-layout engine-set-bsp-ratio *overview-emit-fn* *screenshot-overlay-emit-fn*
            *litho-overlay-emit-fn* *target-light-rects* *target-light-count*
            clear-target-light-rects add-target-light-rect target-light-count
            *floating-shadow-params-fn* *tiled-shadow-enabled* *litho-min-window-gap* engine-drain-events)))

(defvar *overview-emit-fn* nil
  "Optional zero-cons callback (FN ENGINE FBUF-SAP OFF-OPS) invoked after backdrop emission
to render Mission Control / Exposé chrome and live scaled thumbnails in place of desktop windows.")

(defvar *litho-overlay-emit-fn* nil
  "Optional zero-cons callback (FN ENGINE FBUF-SAP OFF-OPS) invoked after desktop emission
and right before *SCREENSHOT-OVERLAY-EMIT-FN* to render Chroma Lithograph overlays
(X-Ray structural blueprint + Presentation Hover Peek card).")

(defvar *screenshot-overlay-emit-fn* nil
  "Optional zero-cons callback (FN ENGINE FBUF-SAP OFF-OPS) invoked after desktop emission
to render the compositor-native screenshot region capture overlay above all windows and chrome.")

(defvar *target-light-rects*
  (make-array (* 32 5) :element-type 'fixnum :initial-element 0)
  "Pre-allocated flat fixnum table of up to 32 target-lighting rectangles (x y w h rgba) for 0 B GC.")
(declaim (type (simple-array fixnum (160)) *target-light-rects*))

(defvar *target-light-count* 0
  "Active count of compositor target-lighting rectangles (0..32).")
(declaim (type fixnum *target-light-count*))

(defun clear-target-light-rects ()
  "Clear all active compositor target-lighting highlights (0 B GC)."
  (setf *target-light-count* 0)
  nil)

(defun target-light-count ()
  "Return the number of active compositor target-lighting rectangles (0 B GC)."
  *target-light-count*)

(defun add-target-light-rect (x y w h rgba)
  "Append target-lighting rect (X Y W H RGBA) to the pre-allocated table if < 32 entries (0 B GC)."
  (let ((idx *target-light-count*))
    (declare (type fixnum idx))
    (when (< idx 32)
      (let ((ix (if (typep x 'fixnum) (the fixnum x) (the fixnum (truncate x))))
            (iy (if (typep y 'fixnum) (the fixnum y) (the fixnum (truncate y))))
            (iw (if (typep w 'fixnum) (the fixnum w) (the fixnum (truncate w))))
            (ih (if (typep h 'fixnum) (the fixnum h) (the fixnum (truncate h))))
            (col (if (typep rgba 'fixnum)
                     (logand (the fixnum rgba) #xFFFFFFFF)
                     (if (integerp rgba) (logand rgba #xFFFFFFFF) 0)))
            (rects *target-light-rects*))
        (declare (type fixnum ix iy iw ih col)
                 (type (simple-array fixnum (160)) rects))
        (when (and (> iw 0) (> ih 0))
          (let ((base (the fixnum (* idx 5))))
            (declare (type fixnum base))
            (setf (aref rects base) ix
                  (aref rects (+ base 1)) iy
                  (aref rects (+ base 2)) iw
                  (aref rects (+ base 3)) ih
                  (aref rects (+ base 4)) col
                  *target-light-count* (1+ idx))
            *target-light-count*))))))

(defun %emit-target-lights (fbuf-sap off-ops)
  "Emit crisp 2px glowing accent borders plus 3px bottom-right offset shadow bars (0 B GC)."
  (declare (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (optimize (speed 3) (safety 1)))
  (let ((n *target-light-count*))
    (declare (type fixnum n))
    (when (> n 0)
      (let ((rects *target-light-rects*)
            (limit (if (> n 32) 32 n)))
        (declare (type (simple-array fixnum (160)) rects)
                 (type fixnum limit))
        (dotimes (i limit)
          (let* ((base (the fixnum (* i 5)))
                 (rx (float (aref rects base) 1.0f0))
                 (ry (float (aref rects (+ base 1)) 1.0f0))
                 (rw (float (aref rects (+ base 2)) 1.0f0))
                 (rh (float (aref rects (+ base 3)) 1.0f0))
                 (raw-col (aref rects (+ base 4)))
                 (col (the (unsigned-byte 32)
                           (if (zerop raw-col) #xD44D28FF (logand raw-col #xFFFFFFFF)))))
            (declare (type single-float rx ry rw rh)
                     (type fixnum base raw-col)
                     (type (unsigned-byte 32) col))
            (when (and (> rw 0.0f0) (> rh 0.0f0))
              ;; 3px bottom-right offset shadow bars (L-shaped, never occluding target interior)
              (frame-buffer-emit-rect fbuf-sap off-ops
                                      (+ rx 3.0f0) (+ ry rh) rw 3.0f0
                                      :fill-rgba #x161614CC
                                      :border-rgba 0
                                      :border-w 0.0f0)
              (frame-buffer-emit-rect fbuf-sap off-ops
                                      (+ rx rw) (+ ry 3.0f0) 3.0f0 rh
                                      :fill-rgba #x161614CC
                                      :border-rgba 0
                                      :border-w 0.0f0)
              ;; Crisp 2px glowing vermilion/accent border around the target rect
              (frame-buffer-emit-rect fbuf-sap off-ops
                                      rx ry rw rh
                                      :fill-rgba 0
                                      :border-rgba col
                                      :border-w 2.0f0))))))))

(defvar *floating-shadow-offsets*
  (make-array 4 :element-type 'single-float
                :initial-contents '(8.0f0 8.0f0 8.0f0 8.0f0))
  "Unboxed single-float vector #(focused-ox focused-oy inactive-ox inactive-oy) for 0 B GC shadows.")
(declaim (type (simple-array single-float (4)) *floating-shadow-offsets*))

(defvar *floating-shadow-colors*
  (make-array 2 :element-type '(unsigned-byte 32)
                :initial-contents '(#x030509B0 #x030509B0))
  "Unboxed RGBA32 vector #(focused-rgba inactive-rgba) for 0 B GC floating window shadows.")
(declaim (type (simple-array (unsigned-byte 32) (2)) *floating-shadow-colors*))

(defvar *floating-shadow-params-fn* nil
  "Optional zero-cons callback (FN OFFSETS COLORS) invoked before window emission
to refresh *FLOATING-SHADOW-OFFSETS*, *FLOATING-SHADOW-COLORS*, *TILED-SHADOW-ENABLED*,
and *LITHO-MIN-WINDOW-GAP* from the active theme.")

(defvar *tiled-shadow-enabled* nil
  "When non-NIL (e.g. Chroma Lithograph theme), emit hard graphic offset shadows beneath tiled windows (0 B GC).")

(defvar *litho-min-window-gap* 0
  "Minimum positive tiled window gap enforced by the active theme (0 under Motif, 10 under Litho).")
(declaim (type fixnum *litho-min-window-gap*))

(defvar *window-springs-enabled-p* t
  "When non-NIL (and :ui-motion-profile is not :instant), smoothly spring-interpolate window
layout geometry transitions at native display refresh (0 B steady-state when settled).")

(defvar *suppress-window-springs* nil
  "Bound dynamically to T during interactive pointer move/resize drags to keep geometry 1:1.")

(defun engine-window-springs-active-p (engine)
  "Return T when any active window in ENGINE has an in-flight geometry spring (0 B GC)."
  (declare (type tier1-engine engine) (optimize (speed 3) (safety 1)))
  (let ((surfaces (engine-surfaces engine))
        (n (engine-surface-count engine)))
    (declare (type simple-vector surfaces) (type fixnum n))
    (dotimes (i n nil)
      (let ((e (the surface-entry (svref surfaces i))))
        (when (and (surface-entry-active-p e) (surface-entry-anim-active-p e))
          (return t))))))

(defun engine-step-window-springs (engine &optional now-ms)
  "Advance all active compositor window geometry springs on ENGINE to NOW-MS (0 B GC).
Returns T while any window spring is still moving, or NIL once all have settled."
  (declare (type tier1-engine engine) (optimize (speed 3) (safety 1)))
  (let* ((surfaces (engine-surfaces engine))
         (n (engine-surface-count engine))
         (now (if now-ms (the fixnum (values (floor now-ms))) (generix.motion::now-ms)))
         (profile (setting-value :ui-motion-profile))
         (any-moving nil)
         (any-stepped nil))
    (declare (type simple-vector surfaces) (type fixnum n now))
    (dotimes (i n)
      (let ((e (the surface-entry (svref surfaces i))))
        (when (and (surface-entry-active-p e) (surface-entry-anim-active-p e))
          (setf any-stepped t)
          (let ((elapsed (the fixnum (- now (surface-entry-anim-start-ms e))))
                (dur (surface-entry-anim-dur-ms e))
                (tx (float (surface-entry-x e) 1.0f0))
                (ty (float (surface-render-y e) 1.0f0))
                (tw (float (surface-entry-width e) 1.0f0))
                (th (float (surface-render-height e) 1.0f0)))
            (declare (type fixnum elapsed dur) (type single-float tx ty tw th))
            (if (or (>= elapsed dur) (<= dur 0) (eq profile :instant))
                (setf (surface-entry-anim-cur-x e) tx
                      (surface-entry-anim-cur-y e) ty
                      (surface-entry-anim-cur-w e) tw
                      (surface-entry-anim-cur-h e) th
                      (surface-entry-anim-active-p e) nil)
                (let* ((u (/ (float (max 0 elapsed) 1.0f0) (float dur 1.0f0)))
                       (k (generix.motion:motion-eval-curve u profile))
                       (fx (surface-entry-anim-from-x e))
                       (fy (surface-entry-anim-from-y e))
                       (fw (surface-entry-anim-from-w e))
                       (fh (surface-entry-anim-from-h e)))
                  (declare (type single-float u k fx fy fw fh))
                  (setf (surface-entry-anim-cur-x e) (+ fx (* (- tx fx) k))
                        (surface-entry-anim-cur-y e) (+ fy (* (- ty fy) k))
                        (surface-entry-anim-cur-w e) (max 32.0f0 (+ fw (* (- tw fw) k)))
                        (surface-entry-anim-cur-h e) (max 24.0f0 (+ fh (* (- th fh) k)))
                        any-moving t)))))))
    (when any-stepped
      (engine-mark-dirty engine))
    any-moving))

(defun surface-client-decorated-p (entry) (getf (surface-entry-ext entry) :csd))
(defun surface-shaded-p (entry) (not (null (getf (surface-entry-ext entry) :shade-height))))
(defun surface-visible-height (entry) (or (getf (surface-entry-ext entry) :shade-height) (surface-entry-height entry)))
(defun surface-render-height (entry)
  (or (getf (surface-entry-ext entry) :shade-render-height)
      (surface-visible-height entry)))
(defun surface-render-y (entry)
  (+ (surface-entry-y entry)
     (or (getf (surface-entry-ext entry) :render-y-offset) 0)))

(defun configure-entry (engine entry w h flags)
  (let* ((fullscreen-p (logtest flags 2))
         (insets (and (not (surface-client-decorated-p entry)) (not fullscreen-p)))
         (extra-bot (if fullscreen-p 0 (surface-entry-extra-bottom-inset entry))))
    (backend-configure-surface (engine-backend engine) (surface-entry-id entry)
      (max 1 (- w (if insets (* 2 (engine-foreign-inset-x engine)) 0)))
      (max 1 (- h (if insets (+ (engine-foreign-inset-top engine) (engine-foreign-inset-bottom engine)) 0)
                extra-bot))
      flags)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(surface-entry-output-id engine-focused-output-id engine-panel-output-id
            engine-find-output engine-panel-output engine-move-to-output)))

(declaim (inline output-scale-factor scale-logical-px))

(defun output-scale-factor (output)
  "Return OUTPUT's HiDPI backing scale factor as a single-float >= 1.0f0.
OUTPUT-ENTRY-SCALE-FP is 16.16 fixed-point (65536 = 1.0x, 98304 = 1.5x, 131072 = 2.0x)."
  (let ((fp (if output (output-entry-scale-fp output) +output-scale-fp-one+)))
    (if (<= fp +output-scale-fp-one+)
        1.0f0
        (/ (float fp 1.0f0) 65536.0f0))))

(defun scale-logical-px (px scale-fp)
  "Convert logical pixel dimension PX to physical backing pixels using 16.16 fixed-point SCALE-FP.
Exact identity when SCALE-FP <= 65536 (1.0x)."
  (declare (type fixnum px) (type (unsigned-byte 32) scale-fp))
  (let ((clamped (max 1 px)))
    (if (<= scale-fp +output-scale-fp-one+)
        clamped
        (max 1 (the fixnum (values (round (* clamped scale-fp) +output-scale-fp-one+)))))))

(defun engine-output-index (engine id)
  "Return the slot index (0..ENGINE-OUTPUT-COUNT-1) of active output ID, or NIL (0 B GC)."
  (declare (type tier1-engine engine)
           (type (unsigned-byte 64) id)
           (optimize (speed 3) (safety 1)))
  (let ((outputs (engine-outputs engine))
        (n (engine-output-count engine)))
    (declare (type simple-vector outputs) (type fixnum n))
    (dotimes (i n nil)
      (let ((o (the output-entry (svref outputs i))))
        (when (and (output-entry-active-p o) (= (output-entry-id o) id))
          (return i))))))

(defun engine-output-backdrop-texture (engine id)
  "Return the per-output backdrop texture handle registered for output ID, or +HAL-HANDLE-NULL+."
  (let ((idx (engine-output-index engine id)))
    (if idx (aref (engine-output-backdrop-textures engine) idx) +hal-handle-null+)))

(defun (setf engine-output-backdrop-texture) (tex engine id)
  (let ((idx (engine-output-index engine id)))
    (when idx
      (setf (aref (engine-output-backdrop-textures engine) idx) tex)))
  tex)

(defun engine-output-lock-texture (engine id)
  "Return the per-output lock-screen texture handle registered for output ID, or +HAL-HANDLE-NULL+."
  (let ((idx (engine-output-index engine id)))
    (if idx (aref (engine-output-lock-textures engine) idx) +hal-handle-null+)))

(defun (setf engine-output-lock-texture) (tex engine id)
  (let ((idx (engine-output-index engine id)))
    (when idx
      (setf (aref (engine-output-lock-textures engine) idx) tex)))
  tex)

(defun engine-output-overview-texture (engine id)
  "Return the per-output overview texture handle registered for output ID, or +HAL-HANDLE-NULL+."
  (let ((idx (engine-output-index engine id)))
    (if idx (aref (engine-output-overview-textures engine) idx) +hal-handle-null+)))

(defun (setf engine-output-overview-texture) (tex engine id)
  (let ((idx (engine-output-index engine id)))
    (when idx
      (setf (aref (engine-output-overview-textures engine) idx) tex)))
  tex)

(defun engine-clear-output-textures (engine kind)
  "Reset all per-output texture slots of KIND (:BACKDROP, :LOCK, or :OVERVIEW) to +HAL-HANDLE-NULL+."
  (let ((arr (ecase kind
               (:backdrop (engine-output-backdrop-textures engine))
               (:lock     (engine-output-lock-textures engine))
               (:overview (engine-output-overview-textures engine)))))
    (declare (type (simple-array (unsigned-byte 64) (*)) arr))
    (dotimes (i (length arr))
      (setf (aref arr i) +hal-handle-null+)))
  engine)

(defun engine-find-output (engine id)
  (loop for i below (engine-output-count engine)
        for o = (the output-entry (svref (engine-outputs engine) i))
        when (and (output-entry-active-p o) (= (output-entry-id o) id)) return o))

(defun engine-panel-output (engine)
  (or (engine-find-output engine (engine-panel-output-id engine))
      (engine-find-output engine (engine-output-id engine))))

(defun engine-output-layout-override (engine oid)
  "Return the explicit layout of output OID, or NIL when it follows the Activity.
The HAL handle includes a generation. Only the display profile persists a choice."
  (cdr (assoc oid (getf (engine-ext engine) :output-layouts))))

(defun engine-output-layout-mode (engine oid &optional (fallback (engine-layout-mode engine)))
  "Return OID's effective layout. FALLBACK is the relevant Activity's layout."
  (or (engine-output-layout-override engine oid) (normalize-layout-mode fallback)))

(defun output-top-rect (engine output)
  "The status strip's logical rectangle on OUTPUT, or NIL when hidden."
  (when (plusp (engine-top-bar-texture engine))
    (if (eq output (engine-panel-output engine))
        (engine-top-bar-rect engine)
        (and output (third (assoc (output-entry-id output) (getf (engine-ext engine) :extra-top-quads)))))))

(defun output-work-area (engine output)
  (let* ((primary (or (null output) (= (output-entry-id output) (engine-output-id engine))))
         (top-rect (output-top-rect engine output))
         (top (if top-rect (truncate (aref top-rect 3)) 0))
         (panel (if (and (not (getf (engine-ext engine) :front-panel-auto-hide))
                         (eq output (engine-panel-output engine))
                         (/= (engine-front-panel-texture engine) +hal-handle-null+))
                    (+ 6 (truncate (aref (engine-front-panel-rect engine) 3))) 0))
         (overlay (if (and primary (/= (engine-overlay-texture engine) +hal-handle-null+)
                           (not (getf (engine-ext engine) :switcher)))
                      (+ 8 (truncate (aref (engine-overlay-rect engine) 3))) 0)))
    (values (if output (output-entry-x output) 0) (+ top (if output (output-entry-y output) 0))
            (if output (output-entry-width output) (engine-output-width engine))
            (max 1 (- (if output (output-entry-height output) (engine-output-height engine))
                      top (max panel overlay))))))

(defun %work-bounds (engine)
  (multiple-value-bind (x y w h) (output-work-area engine (engine-find-output engine (engine-output-id engine)))
    (declare (ignore x))
    (values (float y 1f0) (float w 1f0) (float h 1f0))))

(defun %emit-backdrop (engine sap off)
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer sap)
           (type (unsigned-byte 32) off)
           (optimize (speed 3) (safety 1)))
  (frame-buffer-emit-clear sap off (engine-clear-rgba engine))
  (let ((fallback (engine-backdrop-texture engine))
        (btexs (engine-output-backdrop-textures engine))
        (outputs (engine-outputs engine))
        (n (engine-output-count engine)))
    (declare (type (unsigned-byte 64) fallback)
             (type (simple-array (unsigned-byte 64) (*)) btexs)
             (type simple-vector outputs)
             (type fixnum n))
    (dotimes (i n)
      (let ((o (the output-entry (svref outputs i))))
        (when (output-entry-active-p o)
          (let* ((per-out (aref btexs i))
                 (tex (if (/= per-out +hal-handle-null+) per-out fallback)))
            (declare (type (unsigned-byte 64) per-out tex))
            (when (/= tex +hal-handle-null+)
              (frame-buffer-emit-textured-quad sap off tex
                (float (output-entry-x o) 1f0) (float (output-entry-y o) 1f0)
                (float (output-entry-width o) 1f0) (float (output-entry-height o) 1f0)))))))))

(defun engine-emit-overview-quads (engine sap off)
  "Emit per-output Mission Control chrome/cover textures across every active output (0 B GC).
Falls back to ENGINE-OVERVIEW-TEXTURE on the primary output when its slot is null.
Returns T if at least one quad was emitted."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer sap)
           (type (unsigned-byte 32) off)
           (optimize (speed 3) (safety 1)))
  (let ((otexs (engine-output-overview-textures engine))
        (primary-id (engine-output-id engine))
        (fallback (engine-overview-texture engine))
        (outputs (engine-outputs engine))
        (n (engine-output-count engine))
        (emitted nil))
    (declare (type (simple-array (unsigned-byte 64) (*)) otexs)
             (type (unsigned-byte 64) primary-id fallback)
             (type simple-vector outputs)
             (type fixnum n))
    (dotimes (i n)
      (let ((o (the output-entry (svref outputs i))))
        (when (output-entry-active-p o)
          (let* ((per-out (aref otexs i))
                 (tex (cond ((/= per-out +hal-handle-null+) per-out)
                            ((= (output-entry-id o) primary-id) fallback)
                            (t +hal-handle-null+))))
            (declare (type (unsigned-byte 64) per-out tex))
            (when (/= tex +hal-handle-null+)
              (frame-buffer-emit-textured-quad sap off tex
                (float (output-entry-x o) 1f0) (float (output-entry-y o) 1f0)
                (float (output-entry-width o) 1f0) (float (output-entry-height o) 1f0))
              (setf emitted t))))))
    emitted))

(defvar *window-chrome-colors*
  (make-array 5 :element-type '(unsigned-byte 32)
                :initial-contents '(#x1A1F2CFF #xE0AF68FF #x7DCFFFFF #xBB9AF7FF #x64B5F6FF))
  "Unboxed RGBA32 vector #(fill hover-border focus-border native-border foreign-border) for Tier 1 borders (0 B GC).")
(declaim (type (simple-array (unsigned-byte 32) (5)) *window-chrome-colors*))

(defvar *window-chrome-widths*
  (make-array 3 :element-type 'single-float
                :initial-contents '(4.0f0 3.0f0 2.0f0))
  "Unboxed single-float vector #(hover-bw focus-bw inactive-bw) for Tier 1 borders (0 B GC).")
(declaim (type (simple-array single-float (3)) *window-chrome-widths*))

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
         (widths *window-chrome-widths*)
         (cols *window-chrome-colors*)
         (bw (cond (hl-p (aref widths 0))
                   (foc-p (aref widths 1))
                   (t (aref widths 2))))
         (border-col (cond (hl-p (aref cols 1))
                           (foc-p (aref cols 2))
                           ((eq kind :native) (aref cols 3))
                           (t (aref cols 4)))))
    (frame-buffer-emit-rect fbuf-sap off-ops
                            (- x bw) (- y bw) (+ w (* 2.0f0 bw)) (+ h (* 2.0f0 bw))
                            :fill-rgba (aref cols 0)
                            :border-rgba border-col
                            :border-w bw)))

(defun %emit-window-gpu-quads (fbuf-sap off-ops entry x y w rh)
  "Emit any visible Tier 0 GPU-SUB-QUADs embedded inside native window ENTRY, clipped to [0,W]x[0,RH] (0 B GC)."
  (declare (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (type surface-entry entry)
           (type single-float x y w rh)
           (optimize (speed 3) (safety 1)))
  (let ((quads (surface-entry-gpu-quads entry)))
    (when quads
      (dolist (q quads)
        (let ((gq (the gpu-sub-quad q)))
          (when (and (gpu-sub-quad-visible-p gq)
                     (/= (gpu-sub-quad-texture-id gq) +hal-handle-null+))
            (let* ((qx0 (max 0.0f0 (gpu-sub-quad-x gq)))
                   (qy0 (max 0.0f0 (gpu-sub-quad-y gq)))
                   (qx1 (min w (+ (gpu-sub-quad-x gq) (gpu-sub-quad-w gq))))
                   (qy1 (min rh (+ (gpu-sub-quad-y gq) (gpu-sub-quad-h gq))))
                   (qw (- qx1 qx0))
                   (qh (- qy1 qy0)))
              (declare (type single-float qx0 qy0 qx1 qy1 qw qh))
              (when (and (> qw 0.0f0) (> qh 0.0f0))
                (frame-buffer-emit-textured-quad fbuf-sap off-ops
                                                 (gpu-sub-quad-texture-id gq)
                                                 (+ x qx0) (+ y qy0) qw qh)))))))))

(defun %emit-one-window (engine fbuf-sap off-ops entry x y w h)
  "Emit a single native or foreign window with unified Motif SSD frame or legacy fallback (0 B GC)."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (type surface-entry entry)
           (type single-float x y w h)
           (optimize (speed 3) (safety 1)))
  (let* ((sid (surface-entry-id entry))
         (kind (surface-entry-kind entry))
         (motif-p (> (engine-foreign-inset-top engine) 0))
         (fs-p (= sid (engine-fullscreen-surface-id engine)))
         (extra-bot (if fs-p 0.0f0 (float (surface-entry-extra-bottom-inset entry) 1.0f0))))
    (when (surface-shaded-p entry)
      (let ((tex (surface-entry-chrome-texture-id entry))
            (rh (float (surface-render-height entry) 1.0f0)))
        (unless (= tex +hal-handle-null+)
          (frame-buffer-emit-textured-quad fbuf-sap off-ops tex x y w rh)))
      (return-from %emit-one-window))
    (when (and (eq kind :foreign) (surface-client-decorated-p entry))
      (frame-buffer-emit-foreign-surface fbuf-sap off-ops sid x y w (max 32.0f0 (- h extra-bot)))
      (when (and (not fs-p) (surface-entry-gpu-quads entry))
        (%emit-window-gpu-quads fbuf-sap off-ops entry x y w h))
      (return-from %emit-one-window))
    (let ((rh (if (surface-entry-anim-active-p entry)
                  h
                  (float (surface-render-height entry) 1.0f0))))
      (if (eq kind :foreign)
          (let ((ctex (surface-entry-chrome-texture-id entry)))
            (if (and motif-p (/= ctex +hal-handle-null+))
                (let* ((ix (float (engine-foreign-inset-x engine) 1.0f0))
                       (itop (float (engine-foreign-inset-top engine) 1.0f0))
                       (ibot (float (engine-foreign-inset-bottom engine) 1.0f0)))
                  (frame-buffer-emit-textured-quad fbuf-sap off-ops ctex x y w rh)
                  (frame-buffer-emit-foreign-surface fbuf-sap off-ops sid
                                                     (+ x ix) (+ y itop)
                                                     (max 32.0f0 (- w (* 2.0f0 ix)))
                                                     (max 32.0f0 (- rh itop ibot extra-bot))))
                (progn
                  (%emit-window-chrome engine fbuf-sap off-ops sid kind x y w rh)
                  (frame-buffer-emit-foreign-surface fbuf-sap off-ops sid x y w (max 32.0f0 (- rh extra-bot)))))
            (when (and (not fs-p) (surface-entry-gpu-quads entry))
              (%emit-window-gpu-quads fbuf-sap off-ops entry x y w rh)))
          (progn
            (unless motif-p
              (%emit-window-chrome engine fbuf-sap off-ops sid kind x y w rh))
            (when (/= (surface-entry-texture-id entry) +hal-handle-null+)
              (frame-buffer-emit-textured-quad fbuf-sap off-ops
                                               (surface-entry-texture-id entry)
                                               x y w rh))
            (let ((efid (surface-entry-embedded-foreign-id entry)))
              (when (and (/= efid +hal-handle-null+)
                         (> (surface-entry-embedded-foreign-w entry) 0.0f0)
                         (> (surface-entry-embedded-foreign-h entry) 0.0f0))
                (frame-buffer-emit-foreign-surface
                 fbuf-sap off-ops efid
                 (+ x (surface-entry-embedded-foreign-x entry))
                 (+ y (surface-entry-embedded-foreign-y entry))
                 (surface-entry-embedded-foreign-w entry)
                 (surface-entry-embedded-foreign-h entry))))
            (%emit-window-gpu-quads fbuf-sap off-ops entry x y w rh))))))

(defun %emit-overlay (engine fbuf-sap off-ops)
  (declare (type tier1-engine engine) (type (unsigned-byte 32) off-ops)
           (type sb-sys:system-area-pointer fbuf-sap) (optimize (speed 3)))
  (let ((ov-tex (engine-overlay-texture engine)))
    (when (/= ov-tex +hal-handle-null+)
      (let ((r (engine-overlay-rect engine))
            (dy (if (generix.motion:motion-active-p :overlay-reveal)
                    (generix.motion:motion-value :overlay-reveal 0.0f0)
                    0.0f0)))
        (declare (type single-float dy))
        (frame-buffer-emit-textured-quad fbuf-sap off-ops ov-tex
                                         (aref r 0) (+ (aref r 1) dy) (aref r 2) (aref r 3))))))

(defun %emit-bars (engine fbuf-sap off-ops)
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (optimize (speed 3) (safety 1)))
  (let ((top-tex (engine-top-bar-texture engine)))
    (when (/= top-tex +hal-handle-null+)
      (let ((r (engine-top-bar-rect engine)))
        (frame-buffer-emit-textured-quad fbuf-sap off-ops top-tex
                                         (aref r 0) (aref r 1) (aref r 2) (aref r 3)))
      (loop for (nil tex rect) in (getf (engine-ext engine) :extra-top-quads) do
        (let ((r (the (simple-array single-float (4)) rect)))
          (frame-buffer-emit-textured-quad fbuf-sap off-ops tex
                                           (aref r 0) (aref r 1) (aref r 2) (aref r 3))))))
  ;; 2px per-Activity Jewel Hybrid accent strip across the top of each non-fullscreen output (0 B GC).
  (when (and (engine-chrome-jewel-p engine) (/= (engine-jewel-accent-rgba engine) 0))
    (let ((fs-id (engine-fullscreen-surface-id engine))
          (accent (engine-jewel-accent-rgba engine))
          (outputs (engine-outputs engine)))
      (dotimes (i (engine-output-count engine))
        (let ((o (the output-entry (svref outputs i))))
          (when (and (output-entry-active-p o)
                     (or (= fs-id +hal-handle-null+)
                         (let ((fs-e (%find-surface-entry engine fs-id)))
                           (or (null fs-e) (/= (surface-entry-output-id fs-e) (output-entry-id o))))))
            (frame-buffer-emit-rect fbuf-sap off-ops
                                    (float (output-entry-x o) 1.0f0)
                                    (float (output-entry-y o) 1.0f0)
                                    (float (output-entry-width o) 1.0f0)
                                    2.0f0
                                    :fill-rgba accent
                                    :border-rgba 0 :border-w 0.0f0))))))
  ;; Crisp transient BSP tile-swap wireframe flash (0 ops & 0 B GC when idle).
  (let ((flash-col (engine-swap-flash-rgba engine)))
    (when (/= flash-col 0)
      (let ((r (engine-swap-flash-rect engine)))
        (when (and (> (aref r 2) 1.0f0) (> (aref r 3) 1.0f0))
          (frame-buffer-emit-rect fbuf-sap off-ops
                                  (aref r 0) (aref r 1) (aref r 2) (aref r 3)
                                  :fill-rgba 0
                                  :border-rgba flash-col
                                  :border-w 3.0f0)))))
  (let ((fp-tex (engine-front-panel-texture engine)))
    (when (/= fp-tex +hal-handle-null+)
      (let ((r (engine-front-panel-rect engine)))
        (frame-buffer-emit-textured-quad fbuf-sap off-ops fp-tex
                                         (aref r 0) (aref r 1) (aref r 2) (aref r 3)))))
  (let ((sp-tex (engine-subpanel-texture engine)))
    (when (/= sp-tex +hal-handle-null+)
      (let ((r (engine-subpanel-rect engine))
            (dy (if (generix.motion:motion-active-p :subpanel-reveal)
                    (generix.motion:motion-value :subpanel-reveal 0.0f0)
                    0.0f0)))
        (declare (type single-float dy))
        (frame-buffer-emit-textured-quad fbuf-sap off-ops sp-tex
                                         (aref r 0) (+ (aref r 1) dy) (aref r 2) (aref r 3)))))
  (let ((ttex (engine-toast-texture engine)))
    (when (/= ttex +hal-handle-null+)
      (let ((r (engine-toast-rect engine)))
        (frame-buffer-emit-textured-quad fbuf-sap off-ops ttex
                                         (aref r 0) (aref r 1) (aref r 2) (aref r 3)))))
  (%emit-overlay engine fbuf-sap off-ops))

(defun %modal-chooser-p (entry)
  (and (eq :native (surface-entry-kind entry))
       (let ((app-id (surface-entry-app-id entry)))
         (or (string= app-id "command-palette")
             (string= app-id "run-launcher")
             (string= app-id "meta-run")))))

(defun %chooser-over-fullscreen (engine fullscreen focus)
  ;; A native chooser owns the input grab until dismissal. Keep it above the
  ;; fullscreen client without making Escape change the client's window state.
  (and focus (not (eq focus fullscreen)) (%entry-floating-visible-p engine focus)
       (= (surface-entry-output-id focus) (surface-entry-output-id fullscreen))
       (%modal-chooser-p focus) focus))

(defun %emit-one-floating-window (engine sap off entry)
  (declare (type tier1-engine engine) (type surface-entry entry)
           (type sb-sys:system-area-pointer sap) (type (unsigned-byte 32) off)
           (optimize (speed 3) (safety 1)))
  (let* ((offs *floating-shadow-offsets*) (cols *floating-shadow-colors*)
         (focused (= (surface-entry-id entry) (engine-focused-surface-id engine)))
         (anim-p (surface-entry-anim-active-p entry))
         (x (if anim-p (surface-entry-anim-cur-x entry) (float (surface-entry-x entry) 1f0)))
         (y (if anim-p (surface-entry-anim-cur-y entry) (float (surface-render-y entry) 1f0)))
         (w (if anim-p (surface-entry-anim-cur-w entry) (float (surface-entry-width entry) 1f0)))
         (h (if anim-p (surface-entry-anim-cur-h entry) (float (surface-render-height entry) 1f0))))
    (declare (type (simple-array single-float (4)) offs)
             (type (simple-array (unsigned-byte 32) (2)) cols)
             (type single-float x y w h))
    (let ((shadow-col (aref cols (if focused 0 1))))
      (unless (zerop shadow-col)
        (frame-buffer-emit-rect sap off (+ x (aref offs (if focused 0 2))) (+ y (aref offs (if focused 1 3))) w h
                                :fill-rgba shadow-col :border-rgba 0 :border-w 0f0)))
    (%emit-one-window engine sap off entry x y w h)))

(defun %emit-floating-windows (engine fbuf-sap off-ops &optional defer)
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
        ;; EMIT-DESKTOP-LAYOUT sampled the shadow parameters before drawing.
        (dotimes (m float-n)
          (let ((entry (the surface-entry (svref surfaces (aref indices m)))))
            (unless (eq entry defer)
              (%emit-one-floating-window engine fbuf-sap off-ops entry))))))))

;;; ---------------------------------------------------------------------------
;;; Zero-Cons Arena Layouts (Tile Foreign + Native Windows, Float Above in Z-Order!)
;;; ---------------------------------------------------------------------------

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

(defun selected-tile-id (engine output focus)
  (if (and focus (%entry-tiled-visible-p engine focus) output
           (= (surface-entry-output-id focus) (output-entry-id output)))
      (surface-entry-id focus)
      (and output (getf (output-entry-ext output) :selected))))

(defun engine-surface-presented-p (engine entry)
  "True for a resident of the active Activity shown by its output's layout.
Floating occlusion is ignored. Only the selected tab counts on tabbed outputs."
  (and (%entry-visible-p engine entry)
       (or (surface-entry-floating-p entry)
           (not (eq :tabbed (engine-output-layout-mode engine (surface-entry-output-id entry))))
           (let ((output (engine-find-output engine (surface-entry-output-id entry)))
                 (focus (%find-surface-entry engine (engine-focused-surface-id engine))))
             (eql (surface-entry-id entry) (selected-tile-id engine output focus))))))

(defun emit-desktop-layout (engine sap)
  "Paint the same output-local geometries used for configure and pointer routing."
  (let ((sync-fn *floating-shadow-params-fn*))
    (when sync-fn
      (funcall (the function sync-fn) *floating-shadow-offsets* *floating-shadow-colors*)))
  (let* ((off (engine-fbuf-off-ops engine)) (n (engine-surface-count engine))
         (focus (%find-surface-entry engine (engine-focused-surface-id engine)))
         (chosen (make-array +max-managed-outputs+ :element-type 'fixnum :initial-element -1))
         (fs nil) (chooser nil))
    ;; A lock always wins. The saver owns separate textures and never
    ;; participates in authentication, even during a display change.
    (when (or (engine-locked-p engine) (getf (engine-ext engine) :screensaver-textures))
      (frame-buffer-emit-clear sap off #x0E1218FF)
      (let ((fallback (if (engine-locked-p engine) (engine-lock-texture engine) +hal-handle-null+))
            (ltexs (if (engine-locked-p engine) (engine-output-lock-textures engine)
                       (getf (engine-ext engine) :screensaver-textures)))
            (outputs (engine-outputs engine))
            (out-n (engine-output-count engine)))
        (declare (type (unsigned-byte 64) fallback)
                 (type (simple-array (unsigned-byte 64) (*)) ltexs)
                 (type simple-vector outputs)
                 (type fixnum out-n))
        (dotimes (i out-n)
          (let ((o (the output-entry (svref outputs i))))
            (when (output-entry-active-p o)
              (let* ((per-out (aref ltexs i))
                     (tex (if (/= per-out +hal-handle-null+) per-out fallback)))
                (declare (type (unsigned-byte 64) per-out tex))
                (when (/= tex +hal-handle-null+)
                  (frame-buffer-emit-textured-quad sap off tex
                    (float (output-entry-x o) 1f0) (float (output-entry-y o) 1f0)
                    (float (output-entry-width o) 1f0) (float (output-entry-height o) 1f0))))))))
      (return-from emit-desktop-layout t))
    (%emit-backdrop engine sap off)
    (let ((ov-fn *overview-emit-fn*))
      (when (and ov-fn (funcall ov-fn engine sap off))
        (return-from emit-desktop-layout t)))
    (dotimes (i n)
      (let ((e (the surface-entry (svref (engine-surfaces engine) i))))
        (when (%entry-visible-p engine e)
          (when (= (surface-entry-id e) (engine-fullscreen-surface-id engine)) (setf fs e))
          (when (and (not (surface-entry-floating-p e))
                     (eq :tabbed (engine-output-layout-mode engine (surface-entry-output-id e))))
            (let ((slot (or (position (surface-entry-output-id e) (engine-outputs engine)
                                      :key #'output-entry-id :end (engine-output-count engine)) 0)))
              (when (or (minusp (aref chosen slot))
                        (eql (surface-entry-id e) (selected-tile-id engine (svref (engine-outputs engine) slot) focus)))
                (setf (aref chosen slot) i)))))))
    (let ((tiled-shadow-p *tiled-shadow-enabled*)
          (offs *floating-shadow-offsets*)
          (cols *floating-shadow-colors*)
          (foc-id (engine-focused-surface-id engine))
          (fs-id (engine-fullscreen-surface-id engine)))
      (declare (type (simple-array single-float (4)) offs)
               (type (simple-array (unsigned-byte 32) (2)) cols)
               (type (unsigned-byte 64) foc-id fs-id))
      (dotimes (i n)
        (let ((e (the surface-entry (svref (engine-surfaces engine) i))))
          (when (and (%entry-tiled-visible-p engine e)
                     (or (not (eq :tabbed (engine-output-layout-mode engine (surface-entry-output-id e))))
                         (position i chosen)))
            (let* ((anim-p (surface-entry-anim-active-p e))
                   (x (if anim-p (surface-entry-anim-cur-x e) (float (surface-entry-x e) 1f0)))
                   (y (if anim-p (surface-entry-anim-cur-y e) (float (surface-entry-y e) 1f0)))
                   (w (if anim-p (surface-entry-anim-cur-w e) (float (surface-entry-width e) 1f0)))
                   (h (if anim-p (surface-entry-anim-cur-h e) (float (surface-entry-height e) 1f0))))
              (declare (type single-float x y w h))
              (when (and tiled-shadow-p (/= (surface-entry-id e) fs-id))
                (let* ((foc-p (= (surface-entry-id e) foc-id))
                       (ox (aref offs (if foc-p 0 2)))
                       (oy (aref offs (if foc-p 1 3)))
                       (shadow-rgba (aref cols (if foc-p 0 1)))
                       (sy (if anim-p y (float (surface-render-y e) 1f0)))
                       (sh (if anim-p h (float (surface-render-height e) 1f0))))
                  (declare (type single-float ox oy sy sh)
                           (type (unsigned-byte 32) shadow-rgba))
                  (frame-buffer-emit-rect sap off (+ x ox) (+ sy oy) w sh
                                          :fill-rgba shadow-rgba
                                          :border-rgba 0
                                          :border-w 0.0f0)))
              (%emit-one-window engine sap off e x y w h))))))
    (when (and (eq engine *tab-bar-owner*) (plusp *tab-bar-texture*)
               (eq (engine-output-layout-mode engine (engine-output-id engine)) :tabbed))
      (let ((r *tab-bar-rect*))
        (frame-buffer-emit-textured-quad sap off *tab-bar-texture* (aref r 0) (aref r 1) (aref r 2) (aref r 3))))
    (loop for (texture x y w h) in (getf (engine-ext engine) :tab-quads) do
      (frame-buffer-emit-textured-quad sap off texture x y w h))
    (when fs (setf chooser (%chooser-over-fullscreen engine fs focus)))
    (%emit-floating-windows engine sap off chooser)
    (%emit-bars engine sap off)
    (when fs
      (let ((x (float (surface-entry-x fs) 1f0)) (y (float (surface-entry-y fs) 1f0))
            (w (float (surface-entry-width fs) 1f0)) (h (float (surface-entry-height fs) 1f0)))
        (frame-buffer-emit-rect sap off x y w h :fill-rgba #x000000ff :border-rgba 0 :border-w 0f0)
        (if (eq (surface-entry-kind fs) :foreign)
            (frame-buffer-emit-foreign-surface sap off (surface-entry-id fs) x y w h)
            (progn
              (frame-buffer-emit-textured-quad sap off (surface-entry-texture-id fs) x y w h)
              (%emit-window-gpu-quads sap off fs x y w h)))
        (when chooser (%emit-one-floating-window engine sap off chooser))
        (when (getf (engine-ext engine) :switcher) (%emit-overlay engine sap off))))
    (when (plusp *target-light-count*)
      (%emit-target-lights sap off))
    (let ((litho-fn *litho-overlay-emit-fn*))
      (when litho-fn (funcall litho-fn engine sap off)))
    (let ((ss-fn *screenshot-overlay-emit-fn*))
      (when ss-fn (funcall ss-fn engine sap off)))
    t))

(defun default-tiled-layout (engine sap) (emit-desktop-layout engine sap))
(defun master-stack-layout (engine sap) (emit-desktop-layout engine sap))
(defun monocle-layout (engine sap) (emit-desktop-layout engine sap))
(defun tabbed-layout (engine sap) (emit-desktop-layout engine sap))
(defun floating-layout (engine sap) (emit-desktop-layout engine sap))
(defun bsp-layout (engine sap) (emit-desktop-layout engine sap))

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
     :layout-hook (make-guarded-hook :layout-frame 'bsp-layout)
     :outputs outputs
     :surfaces surfaces)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(engine-output-ready-p fullscreen-at-point)))

(defun engine-output-ready-p (engine)
  (and (plusp (engine-output-count engine))
       (/= +hal-handle-null+ (engine-output-id engine))
       (plusp (engine-output-width engine)) (plusp (engine-output-height engine))))

(defun engine-list-outputs (engine)
  "Return a list of all active connected OUTPUT-ENTRY records."
  (loop for i below (engine-output-count engine)
        for o = (svref (engine-outputs engine) i)
        when (output-entry-active-p o) collect o))

(defun surface-parked-p (entry)
  "True for a mapped window in the Shadow Realm. It belongs to no Activity or output."
  (and (surface-entry-active-p entry) (null (surface-entry-activity entry))))

(defun surface-park-on-close-p (entry)
  "Match a foreign toplevel's exact app ID, never a document title or transient dialog."
  (let ((id (surface-entry-app-id entry)))
    (and (eq :foreign (surface-entry-kind entry))
         (not (getf (surface-entry-ext entry) :transient))
         (plusp (length id))
         (loop for item in (uiop:split-string (setting-value :shadow-realm-apps) :separator '(#\,))
               thereis (string-equal id (string-trim '(#\Space #\Tab) item))))))

(defun translate-output-windows (engine old-id new-id dx dy)
  ;; Floating and unmaximize coordinates are global, including on inactive activities.
  (loop for i below (engine-surface-count engine) for e = (svref (engine-surfaces engine) i)
        when (and (surface-entry-active-p e) (surface-entry-activity e)
                  (= old-id (surface-entry-output-id e))) do
          (setf (surface-entry-output-id e) new-id)
          (when (plusp (surface-entry-float-width e))
            (incf (surface-entry-float-x e) dx) (incf (surface-entry-float-y e) dy))
          (let ((saved (getf (surface-entry-ext e) :before-maximize)))
            (when saved (incf (second saved) dx) (incf (third saved) dy)))
          (unless (= old-id new-id) (sync-resident-layout engine e))))

(defun %upsert-output (engine oid ox oy ow oh scale-fp)
  (incf (engine-output-generation engine))
  (let ((outs (engine-outputs engine))
        (n (engine-output-count engine))
        (found nil)
        (found-idx -1))
    (dotimes (i n)
      (let ((o (the output-entry (svref outs i))))
        (when (and (output-entry-active-p o) (= (output-entry-id o) oid))
          (setf found o found-idx i)
          (return))))
    (unless found
      (dotimes (i n)
        (let ((o (the output-entry (svref outs i))))
          (unless (output-entry-active-p o)
            (setf found o found-idx i)
            (return))))
      (when (and (null found) (< n +max-managed-outputs+))
        (setf found (the output-entry (svref outs n))
              found-idx n)
        (incf (engine-output-count engine))))
    (when found
      (unless (output-entry-active-p found)
        (setf (output-entry-ext found) nil)
        (when (>= found-idx 0)
          (setf (aref (engine-output-backdrop-textures engine) found-idx) +hal-handle-null+
                (aref (engine-output-lock-textures engine) found-idx) +hal-handle-null+
                (aref (engine-output-overview-textures engine) found-idx) +hal-handle-null+)))
      (when (output-entry-active-p found)
        (translate-output-windows engine oid oid (- ox (output-entry-x found)) (- oy (output-entry-y found))))
      (setf (output-entry-id found) oid
            (output-entry-x found) ox
            (output-entry-y found) oy
            (output-entry-width found) ow
            (output-entry-height found) oh
            (output-entry-scale-fp found) (if (> scale-fp 0) scale-fp +output-scale-fp-one+)
            (output-entry-active-p found) t))
    found))

(defun %remove-output (engine oid)
  (incf (engine-output-generation engine))
  (let ((old-idx (engine-output-index engine oid)))
    (when old-idx
      (let ((old (the output-entry (svref (engine-outputs engine) old-idx))))
        (setf (output-entry-active-p old) nil
              (aref (engine-output-backdrop-textures engine) old-idx) +hal-handle-null+
              (aref (engine-output-lock-textures engine) old-idx) +hal-handle-null+
              (aref (engine-output-overview-textures engine) old-idx) +hal-handle-null+)
        (let* ((fallback (or (engine-find-output engine (engine-output-id engine))
                             (first (engine-list-outputs engine))))
               (id (if fallback (output-entry-id fallback) +hal-handle-null+))
               (fb-idx (when fallback (engine-output-index engine id))))
          (when (= (engine-output-id engine) oid)
            (setf (engine-output-id engine) id
                  (engine-backdrop-texture engine)
                  (if fb-idx (aref (engine-output-backdrop-textures engine) fb-idx) +hal-handle-null+)
                  (engine-lock-texture engine)
                  (if fb-idx (aref (engine-output-lock-textures engine) fb-idx) +hal-handle-null+)
                  (engine-overview-texture engine)
                  (if fb-idx (aref (engine-output-overview-textures engine) fb-idx) +hal-handle-null+))
            (when fallback
              (setf (engine-output-width engine) (output-entry-width fallback)
                    (engine-output-height engine) (output-entry-height fallback))))
          (when (= (engine-focused-output-id engine) oid) (setf (engine-focused-output-id engine) id))
          (translate-output-windows engine oid id (- (if fallback (output-entry-x fallback) 0) (output-entry-x old))
                                                  (- (if fallback (output-entry-y fallback) 0) (output-entry-y old))))))))

(defun destroy-tier1-engine (engine)
  (when (engine-arena engine)
    (sb-vm:destroy-arena (engine-arena engine))
    (setf (engine-arena engine) nil)))

(defun engine-surface-at (engine index)
  (svref (engine-surfaces engine) index))

(defun engine-list-all-active-surfaces (engine &key include-parked)
  "Return residents of all Activities. INCLUDE-PARKED also lists live windows in the Shadow Realm."
  (loop for i below (engine-surface-count engine)
        for entry = (svref (engine-surfaces engine) i)
        when (and (surface-entry-active-p entry)
                  (not (surface-entry-hidden-p entry))
                  (or include-parked (surface-entry-activity entry)))
          collect entry))

(defvar *listing-output* nil "Optional monitor filter for output-local tab presentations.")

(defun engine-list-active-surfaces (engine)
  "Return active windows belonging to ENGINE's current Activity."
  (let ((act (engine-active-activity engine)))
    (loop for i below (engine-surface-count engine)
          for entry = (svref (engine-surfaces engine) i)
          when (and (surface-entry-active-p entry)
                    (not (surface-entry-hidden-p entry))
                    (eq (surface-entry-activity entry) act)
                      (or (null *listing-output*) (= *listing-output* (surface-entry-output-id entry))))
            collect entry)))

(defun fullscreen-at-point (engine x y)
  (declare (type tier1-engine engine) (optimize (speed 3) (safety 1)))
  (let* ((id (engine-fullscreen-surface-id engine))
         (entry (unless (= id +hal-handle-null+) (%find-surface-entry engine id))))
    (declare (type (unsigned-byte 64) id))
    (when (and entry (not (surface-entry-hidden-p entry))
               (eq (surface-entry-activity entry) (engine-active-activity engine))
               (<= (surface-entry-x entry) x) (< x (+ (surface-entry-x entry) (surface-entry-width entry)))
               (<= (surface-entry-y entry) y) (< y (+ (surface-entry-y entry) (surface-entry-height entry))))
      entry)))

(defun engine-surface-at-point (engine sx sy)
  "Return the topmost visible SURFACE-ENTRY covering screen coordinates (SX, SY), or NIL.
Checks floating windows in descending Z-order first, then tiled windows."
  (declare (type tier1-engine engine) (optimize (speed 3) (safety 1)))
  (let ((ix (the fixnum (truncate sx)))
        (iy (the fixnum (truncate sy)))
        (act (engine-active-activity engine))
        (foc-id (engine-focused-surface-id engine))
        (surfaces (engine-surfaces engine))
        (count (engine-surface-count engine))
        (best-float nil)
        (best-z most-negative-fixnum))
    (declare (type fixnum ix iy count best-z)
             (type (unsigned-byte 64) foc-id)
             (type simple-vector surfaces))
    (let ((fs (fullscreen-at-point engine ix iy)))
      (when fs
        (let ((chooser (%chooser-over-fullscreen engine fs (%find-surface-entry engine foc-id))))
          (return-from engine-surface-at-point
            (if (and chooser
                     (<= (surface-entry-x chooser) ix) (< ix (+ (surface-entry-x chooser) (surface-entry-width chooser)))
                     (<= (surface-entry-y chooser) iy) (< iy (+ (surface-entry-y chooser) (surface-visible-height chooser))))
                chooser fs)))))
    ;; 1) Topmost floating window covering (ix, iy)
    (loop for i fixnum below count
          for entry = (the surface-entry (svref surfaces i))
          when (and (surface-entry-active-p entry)
                    (not (surface-entry-hidden-p entry))
                    (surface-entry-floating-p entry)
                    (eq (surface-entry-activity entry) act)
                    (>= ix (surface-entry-x entry))
                    (< ix (+ (surface-entry-x entry) (surface-entry-width entry)))
                    (>= iy (surface-entry-y entry))
                    (< iy (+ (surface-entry-y entry) (the fixnum (surface-visible-height entry))))
                    (> (surface-entry-z-order entry) best-z))
            do (setf best-float entry
                     best-z (surface-entry-z-order entry)))
    (when best-float
      (return-from engine-surface-at-point best-float))
    ;; 2) Fall through to tiled windows
    (let ((fallback-tiled nil))
      (loop for i fixnum below count
            for entry = (the surface-entry (svref surfaces i))
            when (and (surface-entry-active-p entry)
                      (not (surface-entry-hidden-p entry))
                      (not (surface-entry-floating-p entry))
                      (eq (surface-entry-activity entry) act)
                      (>= ix (surface-entry-x entry))
                      (< ix (+ (surface-entry-x entry) (surface-entry-width entry)))
                      (>= iy (surface-entry-y entry))
                      (< iy (+ (surface-entry-y entry) (the fixnum (surface-visible-height entry)))))
              do (if (or (= (surface-entry-id entry) foc-id)
                         (not (eq (engine-output-layout-mode engine (surface-entry-output-id entry)) :tabbed)))
                     (return-from engine-surface-at-point entry)
                     (when (or (null fallback-tiled)
                               (eql (surface-entry-id entry)
                                    (selected-tile-id engine (engine-find-output engine (surface-entry-output-id entry)) nil)))
                       (setf fallback-tiled entry))))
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

;;; The surface table owns windows. A split tree owns placement, referring to
;;; residents by ID (table slots can be recycled). No tree walk occurs in the
;;; frame emitter. Geometry changes alone reconcile and configure the tree.
(defstruct bsp-node (axis :horizontal :type (member :horizontal :vertical))
  (ratio 0.5f0 :type single-float) left right leaf-sid)
(defstruct bsp-workspace activity output-id root edited-p (startup-p t))

(defun bsp-workspace-for (engine oid)
  (let ((activity (engine-find-activity engine (engine-active-activity engine))))
    (find-if (lambda (ws) (and (eq activity (bsp-workspace-activity ws))
                               (= oid (bsp-workspace-output-id ws))))
             (getf (engine-ext engine) :bsp-workspaces))))

(defun prune-bsp (engine ws node)
  (when node
    (if (bsp-node-leaf-sid node)
        (let ((entry (%find-surface-entry engine (bsp-node-leaf-sid node))))
          (and entry (not (surface-entry-floating-p entry))
               (= (surface-entry-output-id entry) (bsp-workspace-output-id ws))
               (eq (surface-entry-activity entry) (activity-name (bsp-workspace-activity ws))) node))
        (let ((left (prune-bsp engine ws (bsp-node-left node)))
              (right (prune-bsp engine ws (bsp-node-right node))))
          (cond ((null left) right) ((null right) left)
                (t (setf (bsp-node-left node) left (bsp-node-right node) right) node))))))

(defun bsp-leaf (node sid &optional parent)
  (when node
    (if (bsp-node-leaf-sid node)
        (when (eql sid (bsp-node-leaf-sid node)) (values node parent))
        (multiple-value-bind (leaf split) (bsp-leaf (bsp-node-left node) sid node)
          (if leaf (values leaf split) (bsp-leaf (bsp-node-right node) sid node))))))

(defun opposite-axis (axis) (if (eq axis :horizontal) :vertical :horizontal))

(defun bsp-subtree-shaded-height (engine node gap)
  "Return the compact height required by NODE if every leaf in NODE is shaded, else NIL."
  (when (and engine node)
    (let ((sid (bsp-node-leaf-sid node)))
      (if sid
          (let ((entry (%find-surface-entry engine sid)))
            (when (and entry (surface-shaded-p entry))
              (max 1 (surface-visible-height entry))))
          (let ((lsh (bsp-subtree-shaded-height engine (bsp-node-left node) gap))
                (rsh (bsp-subtree-shaded-height engine (bsp-node-right node) gap)))
            (when (and lsh rsh)
              (if (eq (bsp-node-axis node) :vertical)
                  (+ lsh gap rsh)
                  (max lsh rsh))))))))

(defun partition-bsp (node x y w h gap place &optional (depth 0) engine)
  (if (bsp-node-leaf-sid node)
      (funcall place node x y w h depth)
      (let* ((left (bsp-node-left node))
             (right (bsp-node-right node))
             (lsh (and engine (bsp-subtree-shaded-height engine left gap)))
             (rsh (and engine (bsp-subtree-shaded-height engine right gap)))
             (one-shaded-p (and (or lsh rsh) (not (and lsh rsh))))
             (v-space (min gap (max 0 (- h 2))))
             (v-avail (- h v-space)))
        (if (and one-shaded-p (> v-avail 48))
            ;; Reclaim space from a shaded leaf/subtree: stack the shaded strip along
            ;; top (left shaded) or bottom (right shaded) and give the unshaded sibling
            ;; full width and all remaining height without mutating the BSP tree.
            (let* ((sh (or lsh rsh))
                   (band (max 1 (min sh (max 1 (- v-avail 48)))))
                   (rest (max 1 (- v-avail band))))
              (if lsh
                  (let ((offset (min (1- h) (+ band v-space))))
                    (partition-bsp left x y w band gap place (1+ depth) engine)
                    (partition-bsp right x (+ y offset) w rest gap place (1+ depth) engine))
                  (let ((offset (min (1- h) (+ rest v-space))))
                    (partition-bsp left x y w rest gap place (1+ depth) engine)
                    (partition-bsp right x (+ y offset) w band gap place (1+ depth) engine))))
            (let* ((across (eq (bsp-node-axis node) :horizontal))
                   (span (if across w h)) (space (min gap (max 0 (- span 2))))
                   (available (- span space))
                   (first (if (and (not across) lsh rsh (<= available (+ lsh rsh)))
                              (max 1 (min (1- available) lsh))
                              (max 1 (min (1- available) (round (* available (bsp-node-ratio node)))))))
                   (second (max 1 (- available first)))
                   ;; A one-pixel span cannot be split into two disjoint pixels.
                   (offset (min (1- span) (+ first space))))
              (partition-bsp left x y (if across first w) (if across h first) gap place (1+ depth) engine)
              (partition-bsp right
                             (if across (+ x offset) x) (if across y (+ y offset))
                             (if across second w) (if across h second) gap place (1+ depth) engine))))))

(defun insert-bsp (root sid focus w h gap ratio)
  (unless root (return-from insert-bsp (make-bsp-node :leaf-sid sid)))
  (let ((target nil) (best -1) (axis :horizontal))
    (block choose
      (partition-bsp root 0 0 w h gap
        (lambda (node x y width height depth)
          (declare (ignore x y))
          (let ((focused (eql focus (bsp-node-leaf-sid node))))
            (when (or focused (>= depth best))
              (setf target node best depth axis (if (>= width height) :horizontal :vertical))
              (when focused (return-from choose)))))))
    (setf (bsp-node-left target) (make-bsp-node :leaf-sid (bsp-node-leaf-sid target))
          (bsp-node-right target) (make-bsp-node :leaf-sid sid)
          (bsp-node-axis target) axis (bsp-node-ratio target) ratio (bsp-node-leaf-sid target) nil)
    root))

(defun seed-bsp (entries count axis ratio)
  ;; Import a batch of already-open windows in legacy partition order.
  (if (= count 1) (make-bsp-node :leaf-sid (surface-entry-id (first entries)))
      (let ((middle (ceiling count 2)) (next (opposite-axis axis)))
        (make-bsp-node :axis axis :ratio ratio
                       :left (seed-bsp entries middle next ratio)
                       :right (seed-bsp (nthcdr middle entries) (- count middle) next ratio)))))

(defvar *repack-automatic-bsp* nil)
(defun reconcile-bsp (engine output entries w h gap)
  (let* ((oid (if output (output-entry-id output) (engine-output-id engine)))
         (ws (or (bsp-workspace-for engine oid)
                 (let ((new (make-bsp-workspace :activity (engine-find-activity engine (engine-active-activity engine))
                                                :output-id oid)))
                   (push new (getf (engine-ext engine) :bsp-workspaces)) new)))
         (root (bsp-workspace-root ws))
         (focus (engine-focused-surface-id engine))
         (ratio (float (getf (engine-ext engine) :bsp-ratio 0.5f0) 1f0))
         (new (remove-if (lambda (e) (bsp-leaf root (surface-entry-id e))) entries)))
    ;; Before the seat has ever focused a window, the startup batch retains
    ;; its familiar rail/column order. Once focus exists, including on another
    ;; monitor, mapping a window splits one leaf and preserves the other tiles.
    (unless (= focus +hal-handle-null+) (setf (bsp-workspace-startup-p ws) nil))
    (cond ((and (not (bsp-workspace-edited-p ws))
                (or (and *repack-automatic-bsp* (not (engine-output-layout-override engine oid)))
                    (and new (bsp-workspace-startup-p ws))
                    (and (null root) (rest entries))))
           (setf root (seed-bsp entries (length entries) (if (>= w h) :horizontal :vertical) ratio)))
          (t (dolist (entry new)
               (setf root (insert-bsp root (surface-entry-id entry) focus w h gap ratio)))))
    (setf (bsp-workspace-root ws) root)))

(defun reconfigure-output (engine output active)
  (multiple-value-bind (origin-x work-y out-w work-h) (output-work-area engine output)
    (let* ((tiled (remove-if #'surface-entry-floating-p active))
           (floating (remove-if-not #'surface-entry-floating-p active))
           (n (length tiled)))
      ;; Keep one valid selection on every nonempty head. A popup or focus on
      ;; another monitor must not make a different tab appear in hit testing,
      ;; X-Ray or the Workbench than in the compositor.
      (when (and output (eq :tabbed (engine-output-layout-mode engine (output-entry-id output))))
        (let ((selected (getf (output-entry-ext output) :selected)))
          (unless (and selected (find selected tiled :key #'surface-entry-id))
            (if tiled
                (setf (getf (output-entry-ext output) :selected) (surface-entry-id (first tiled)))
                (remf (output-entry-ext output) :selected)))))
      (flet ((apply-geom (entry tx ty w h &optional (cfg-flags 1))
               (when (or (/= (surface-entry-width entry) w)
                         (/= (surface-entry-height entry) h))
                 (setf (surface-entry-chrome-dirty-p entry) t))
               (setf (surface-entry-x entry) (+ origin-x tx)
                     (surface-entry-y entry) ty
                     (surface-entry-width entry) w
                     (surface-entry-height entry) h)
               (when (and (eq (surface-entry-kind entry) :foreign)
                          (not (surface-shaded-p entry)))
                 (configure-entry engine entry w h cfg-flags))))
        ;; Tiled windows
        (when (> n 0)
          (let* ((raw-gap (truncate (engine-window-gap engine)))
                 (eff-gap (if (and (plusp raw-gap) (> *litho-min-window-gap* raw-gap))
                              *litho-min-window-gap*
                              raw-gap))
                 (gap (min eff-gap (floor out-w (+ n 2)) (floor work-h (+ n 2))))
                 (inner-w (- out-w (* 2 gap)))
                 (inner-h (- work-h (* 2 gap))))
            (ecase (engine-output-layout-mode engine (if output (output-entry-id output) (engine-output-id engine)))
              (:floating
               (let ((tile-w (max 1 (truncate (- out-w (* gap (1+ n))) n)))
                     (tile-h (max 1 inner-h)))
                 (loop for entry in tiled
                       for idx from 0 do
                         (apply-geom entry (+ gap (* idx (+ tile-w gap))) (+ work-y gap)
                                     tile-w tile-h 1))))
              (:bsp
               (let* ((w (max 1 inner-w)) (h (max 1 inner-h))
                      (root (sb-vm:without-arena (reconcile-bsp engine output tiled w h gap))))
                 (partition-bsp root gap (+ work-y gap) w h gap
                   (lambda (node x y width height depth)
                     (declare (ignore depth))
                     (apply-geom (%find-surface-entry engine (bsp-node-leaf-sid node)) x y width height))
                   0 engine)))
              (:tabbed
               (let ((tab-y (+ work-y gap +tab-bar-height+))
                     (tab-h (max 1 (- inner-h +tab-bar-height+))))
                 (dolist (entry tiled)
                   (apply-geom entry gap tab-y (max 1 inner-w) tab-h)))))))
        ;; Floating windows preserve explicit float geometry (flags: 9 = active+floating, 13 = active+maximized+floating)
        (dolist (entry floating)
          (apply-geom entry (- (surface-entry-float-x entry) origin-x) (surface-entry-float-y entry)
                      (max 220 (surface-entry-float-width entry))
                      ;; A native mini-player may opt into a single row under its title bar.
                      (max (if (and (eq :native (surface-entry-kind entry))
                                    (getf (surface-entry-ext entry) :compact-strip)) 64 140)
                           (surface-entry-float-height entry))
                      (if (getf (surface-entry-ext entry) :maximized) 13 9)))
        (let ((fs (find (engine-fullscreen-surface-id engine) active :key #'surface-entry-id)))
          (when fs
            (setf (surface-entry-x fs) origin-x (surface-entry-y fs) (if output (output-entry-y output) 0)
                  (surface-entry-width fs) out-w
                  (surface-entry-height fs) (if output (output-entry-height output) (engine-output-height engine)))
            (when (eq :foreign (surface-entry-kind fs))
              (configure-entry engine fs out-w (surface-entry-height fs) 3))))))))

(defun engine-reconfigure-surfaces (engine)
  "Reconcile output-local tiling trees and configure every visible surface in its work area."
  (incf (engine-geometry-generation engine))
  (setf (engine-scene-dirty-p engine) t)
  (let ((active (engine-list-active-surfaces engine)) (outputs (engine-list-outputs engine)))
    ;; Snapshot current visual rects before layout so moved/resized tiles can spring smoothly.
    (dolist (entry active)
      (when (surface-entry-anim-has-geom-p entry)
        (if (surface-entry-anim-active-p entry)
            (setf (surface-entry-anim-from-x entry) (surface-entry-anim-cur-x entry)
                  (surface-entry-anim-from-y entry) (surface-entry-anim-cur-y entry)
                  (surface-entry-anim-from-w entry) (surface-entry-anim-cur-w entry)
                  (surface-entry-anim-from-h entry) (surface-entry-anim-cur-h entry))
            (setf (surface-entry-anim-from-x entry) (float (surface-entry-x entry) 1.0f0)
                  (surface-entry-anim-from-y entry) (float (surface-render-y entry) 1.0f0)
                  (surface-entry-anim-from-w entry) (float (surface-entry-width entry) 1.0f0)
                  (surface-entry-anim-from-h entry) (float (surface-render-height entry) 1.0f0))))
      (unless (engine-find-output engine (surface-entry-output-id entry))
        (setf (surface-entry-output-id entry) (engine-output-id engine))))
    (let ((forest (getf (engine-ext engine) :bsp-workspaces)))
      (when forest
        (setf (getf (engine-ext engine) :bsp-workspaces)
              (delete-if (lambda (ws)
                           (null (setf (bsp-workspace-root ws) (prune-bsp engine ws (bsp-workspace-root ws)))))
                         forest))))
    (if outputs
        (dolist (o outputs)
          (reconfigure-output engine o (remove-if-not (lambda (e) (= (output-entry-id o) (surface-entry-output-id e))) active)))
        (reconfigure-output engine nil active))
    ;; Arm 120 Hz geometry springs for any existing visible windows whose rect moved or resized.
    (let* ((profile (setting-value :ui-motion-profile))
           (dur (generix.motion:motion-profile-duration profile))
           (animate-p (and *window-springs-enabled-p*
                           (not *suppress-window-springs*)
                           (not (eq profile :instant))
                           (plusp dur)))
           (now (if animate-p (generix.motion::now-ms) 0)))
      (dolist (entry active)
        (let ((tx (float (surface-entry-x entry) 1.0f0))
              (ty (float (surface-render-y entry) 1.0f0))
              (tw (float (surface-entry-width entry) 1.0f0))
              (th (float (surface-render-height entry) 1.0f0)))
          (cond
            ((and animate-p
                  (surface-entry-anim-has-geom-p entry)
                  (not (surface-shaded-p entry))
                  (or (>= (abs (- tx (surface-entry-anim-from-x entry))) 2.0f0)
                      (>= (abs (- ty (surface-entry-anim-from-y entry))) 2.0f0)
                      (>= (abs (- tw (surface-entry-anim-from-w entry))) 2.0f0)
                      (>= (abs (- th (surface-entry-anim-from-h entry))) 2.0f0)))
             (setf (surface-entry-anim-cur-x entry) (surface-entry-anim-from-x entry)
                   (surface-entry-anim-cur-y entry) (surface-entry-anim-from-y entry)
                   (surface-entry-anim-cur-w entry) (surface-entry-anim-from-w entry)
                   (surface-entry-anim-cur-h entry) (surface-entry-anim-from-h entry)
                   (surface-entry-anim-start-ms entry) now
                   (surface-entry-anim-dur-ms entry) dur
                   (surface-entry-anim-active-p entry) t))
            (t
             (setf (surface-entry-anim-cur-x entry) tx
                   (surface-entry-anim-cur-y entry) ty
                   (surface-entry-anim-cur-w entry) tw
                   (surface-entry-anim-cur-h entry) th
                   (surface-entry-anim-active-p entry) nil
                   (surface-entry-anim-has-geom-p entry) t))))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(normalize-layout-mode activity-last-focused-id engine-bsp-swap-windows
            engine-bsp-rotate-position engine-bsp-move-to-corner activity-descriptor activity-name activity-layout engine-find-activity
            engine-create-activity engine-rename-activity engine-delete-activity
            *window-mapped-hook*)))

(defclass activity-descriptor ()
  ((name :initarg :name :reader activity-name)
   (config-key :initarg :config-key :initform nil :accessor activity-config-key)
   (layout :initarg :layout :reader activity-layout)
   (last-focused-id :initform +hal-handle-null+ :accessor activity-last-focused-id)
   (previous-layout :initform :bsp :accessor activity-previous-layout))
  (:documentation "Stable presentation identity for a workspace, including across renames."))

(defmethod activity-layout :around ((activity activity-descriptor))
  ;; Live descriptors may predate the canonical layout names.
  (normalize-layout-mode (call-next-method)))

(defmethod present-object ((activity activity-descriptor))
  (values 'desktop-activity (format nil "~S (~A)" (activity-name activity) (activity-layout activity))))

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

(defun remember-focus (engine id)
  (let ((entry (%find-surface-entry engine id)))
    (when (and entry (%entry-visible-p engine entry))
      (setf (activity-last-focused-id (engine-find-activity engine (surface-entry-activity entry))) id)))
  (funcall #'(setf engine-focused-surface-id) id engine))

;; Preserve the DEFSTRUCT slot and its representation in running images.
(defsetf engine-focused-surface-id remember-focus)

(defun forget-resident (engine entry)
  (let ((activity (engine-find-activity engine (surface-entry-activity entry))))
    (when (and activity (= (surface-entry-id entry) (activity-last-focused-id activity)))
      (setf (activity-last-focused-id activity) +hal-handle-null+))))

(defun %publish-activities (engine descriptors)
  (setf (getf (engine-ext engine) :activity-descriptors) descriptors
        (engine-activities engine) (mapcar #'activity-name descriptors))
  (engine-mark-dirty engine))

(defun activity-key (activity)
  ;; Lazily initialize descriptors created before this slot existed.
  (or (activity-config-key activity)
      (setf (activity-config-key activity) (activity-name activity))))

(defun activity-config-records (engine)
  (loop for a in (%activity-descriptors engine)
        collect (list (activity-key a) (activity-name a) (activity-layout a))))

(defun apply-activity-config (engine records)
  "Restore saved names and layouts by stable key, retaining descriptors and focus."
  (let* ((existing (%activity-descriptors engine))
         ;; Validate every layout before changing the first resident or descriptor.
         (modes (loop for (nil nil mode) in records collect (normalize-layout-mode mode)))
         (entries (loop for (key name) in records for mode in modes
                        collect (or (find key existing :key #'activity-key :test #'equal)
                                    (make-instance 'activity-descriptor :config-key key :name name :layout mode))))
         (registry (append existing (remove-if (lambda (a) (member a existing)) entries)))
         (changes (loop for a in entries for (nil name) in records
                        unless (eq name (activity-name a)) collect (cons (activity-name a) name)))
         (active (engine-active-activity engine)))
    (unless (= (length records) (length (remove-duplicates records :key #'car :test #'equal)))
      (error "Duplicate saved Activity key."))
    (when (or changes (/= (length existing) (length registry)))
      (let ((names (append (mapcar #'second records)
                           (loop for a in existing unless (member a entries) collect (activity-name a)))))
        (unless (= (length names) (length (remove-duplicates names)))
          (error "Saved Activity name conflicts with a live Activity.")))
      ;; Apply simultaneous renames exactly once to each resident (names can swap).
      (dolist (e (engine-list-all-active-surfaces engine))
        (let ((change (assoc (surface-entry-activity e) changes)))
          (when change (setf (surface-entry-activity e) (cdr change)))))
      (loop for a in entries for (nil name) in records do (setf (slot-value a 'name) name))
      (setf (engine-active-activity engine) (or (cdr (assoc active changes)) active))
      (%publish-activities engine registry))
    ;; A settings reload must not switch Activities just to change hidden windows.
    (loop for a in entries for mode in modes
          for old = (activity-layout a)
          unless (eq old mode)
            do (if (eq (activity-name a) (engine-active-activity engine))
                   (engine-set-layout-mode engine mode)
                   (progn
                     (setf (slot-value a 'layout) mode)
                     (%apply-resident-layout engine (activity-name a) old mode))))
    (engine-mark-dirty engine)))

(defun engine-create-activity (engine name &key (layout (engine-layout-mode engine)))
  (check-type name keyword)
  (setf layout (normalize-layout-mode layout))
  (when (engine-find-activity engine name) (error "Activity ~S already exists." name))
  (let* ((existing (%activity-descriptors engine))
         (key (loop for n from 1 for id = (if (= n 1) name (list name n))
                    unless (find id existing :key #'activity-key :test #'equal) return id))
         (descriptor (make-instance 'activity-descriptor :name name :layout layout :config-key key)))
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
    (when (eq (first (engine-activities engine)) (activity-name activity)) (error "The home activity cannot be deleted."))
    activity))

(defun engine-rename-activity (engine designator new-name)
  (check-type new-name keyword)
  (let* ((activity (or (engine-find-activity engine designator) (error "Unknown activity ~S" designator))) (old (activity-name activity)))
    (unless (eq old new-name)
      (when (engine-find-activity engine new-name) (error "Activity ~S already exists." new-name))
      (activity-key activity)
      (%reassign-activity engine old new-name)
      (when (eq old (engine-active-activity engine)) (setf (engine-active-activity engine) new-name))
      (setf (slot-value activity 'name) new-name)
      (%publish-activities engine (%activity-descriptors engine)))
    activity))

(defvar *window-mapped-hook* nil
  "Symbol-backed Tier 2 policy invoked once with ENGINE and a newly registered entry.")

(defun report-desktop-event (engine kind subject detail)
  "Report a structured desktop event (KIND SUBJECT DETAIL) to registered Conductor/session hooks."
  ;; Observers must never prevent registration, teardown or layout changes.
  (ignore-errors (desktop-event engine kind subject detail)))

(defun new-window-output-id (engine)
  (let ((focused (%find-surface-entry engine (engine-focused-surface-id engine))))
    (cond (focused (surface-entry-output-id focused))
          ((engine-find-output engine (engine-focused-output-id engine)) (engine-focused-output-id engine))
          (t (engine-output-id engine)))))

(defun engine-focused-layout-mode (engine)
  "Return the layout used by the focused window, or the output taking new windows."
  (engine-output-layout-mode engine (new-window-output-id engine)))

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
            (surface-entry-output-id entry) (new-window-output-id engine)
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
            (surface-entry-hidden-p entry) nil
            (surface-entry-app-id entry) app-id
            (surface-entry-title entry) title)
      (if (eq (engine-output-layout-mode engine (surface-entry-output-id entry)
                                         (activity-layout descriptor)) :floating)
          (%spawn-floated-entry engine nid)
          (engine-reconfigure-surfaces engine))
      (when *window-mapped-hook* (funcall *window-mapped-hook* engine entry))
      (report-desktop-event engine :window-opened app-id :native)
      entry)))

(defun engine-unregister-window (engine sid)
  (let ((entry (%find-surface-entry engine sid)))
    (when entry
      (forget-resident engine entry)
      (when (/= (surface-entry-chrome-texture-id entry) +hal-handle-null+)
        (backend-destroy-texture (engine-backend engine) (surface-entry-chrome-texture-id entry)))
      (when (and (surface-entry-chrome-canvas entry) (getf (surface-entry-ext entry) :free-canvas))
        (funcall (getf (surface-entry-ext entry) :free-canvas) (surface-entry-chrome-canvas entry)))
      (setf (surface-entry-ext entry) nil
            (surface-entry-active-p entry) nil
            (surface-entry-hidden-p entry) nil
            (surface-entry-floating-p entry) nil
            (surface-entry-z-order entry) 0
            (surface-entry-id entry) +hal-handle-null+
            (surface-entry-texture-id entry) +hal-handle-null+
            (surface-entry-chrome-texture-id entry) +hal-handle-null+
            (surface-entry-chrome-canvas entry) nil
            (surface-entry-chrome-w entry) 0
            (surface-entry-chrome-h entry) 0
            (surface-entry-chrome-dirty-p entry) t
            (surface-entry-extra-bottom-inset entry) 0
            (surface-entry-gpu-quads entry) nil
            (surface-entry-embedded-foreign-id entry) +hal-handle-null+
            (surface-entry-embedded-foreign-x entry) 0.0f0
            (surface-entry-embedded-foreign-y entry) 0.0f0
            (surface-entry-embedded-foreign-w entry) 0.0f0
            (surface-entry-embedded-foreign-h entry) 0.0f0
            (surface-entry-peer entry) nil)
      ;; If any native window was embedding SID as a child viewport, detach cleanly.
      (let ((surfaces (engine-surfaces engine))
            (n (engine-surface-count engine)))
        (dotimes (i n)
          (let ((e (the surface-entry (svref surfaces i))))
            (when (and (surface-entry-active-p e)
                       (= (surface-entry-embedded-foreign-id e) sid))
              (surface-entry-detach-foreign-surface e)))))
      ;; Shrink the surface high-water mark over any trailing inactive slots
      ;; so per-frame loops don't scan empty tail slots forever after bursts.
      (let ((surfaces (engine-surfaces engine))
            (n (engine-surface-count engine)))
        (loop while (and (> n 0)
                         (not (surface-entry-active-p (the surface-entry (svref surfaces (1- n))))))
              do (decf n))
        (setf (engine-surface-count engine) n))
      (when (= (engine-focused-surface-id engine) sid)
        (let ((rem (engine-list-active-surfaces engine)))
          (setf (engine-focused-surface-id engine)
                (if rem (surface-entry-id (first rem)) +hal-handle-null+))))
      (when (= (engine-highlighted-surface-id engine) sid)
        (setf (engine-highlighted-surface-id engine) +hal-handle-null+))
      (when (= (engine-fullscreen-surface-id engine) sid)
        (setf (engine-fullscreen-surface-id engine) +hal-handle-null+))
      (engine-reconfigure-surfaces engine)
      (report-desktop-event engine :window-closed (surface-entry-app-id entry) (surface-entry-kind entry))
      t)))

(defun engine-set-fullscreen (engine sid fullscreen-p)
  "Enter or exit true edge-to-edge fullscreen for SID."
  (let* ((old-id (engine-fullscreen-surface-id engine))
         (target (and fullscreen-p (%find-surface-entry engine sid))))
    (when (and target (surface-parked-p target)) (return-from engine-set-fullscreen nil))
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

(defun engine-set-surface-hidden (engine sid hidden-p &key (reconfigure nil))
  "Hide or unhide active surface SID without tearing down its backing resources or placing it
in the Shadow Realm. Hidden surfaces are excluded from scene emission, hit-testing, focus
traversal, and active window lists. Returns the SURFACE-ENTRY, or NIL if not found."
  (let ((entry (%find-surface-entry engine sid)))
    (when entry
      (let ((want (not (null hidden-p))))
        (setf (surface-entry-hidden-p entry) want
              (surface-entry-anim-active-p entry) nil)
        (if want
            (progn
              (when (= (engine-highlighted-surface-id engine) sid)
                (setf (engine-highlighted-surface-id engine) +hal-handle-null+))
              (when (= (engine-fullscreen-surface-id engine) sid)
                (setf (engine-fullscreen-surface-id engine) +hal-handle-null+))
              (when (= (engine-focused-surface-id engine) sid)
                (let ((rem (engine-list-active-surfaces engine)))
                  (setf (engine-focused-surface-id engine)
                        (if rem (surface-entry-id (first rem)) +hal-handle-null+)))))
            (progn
              (setf (surface-entry-activity entry) (engine-active-activity engine)
                    (surface-entry-output-id entry) (new-window-output-id engine))
              (when (surface-entry-floating-p entry)
                (setf (surface-entry-z-order entry) (incf (engine-next-z-order engine))))))
        (setf (engine-scene-dirty-p engine) t)
        (when reconfigure
          (engine-reconfigure-surfaces engine)))
      entry)))

(defun engine-park-window (engine sid)
  "Keep SID mapped without a workspace, output, keyboard focus or visible geometry.
Return the parked entry, or NIL for a stale handle or a modal chooser."
  (let ((entry (%find-surface-entry engine sid)))
    (when (and entry (not (%modal-chooser-p entry)))
      (unless (surface-parked-p entry)
        (let* ((oid (surface-entry-output-id entry))
               (output (engine-find-output engine oid)))
          (forget-resident engine entry)
          (when (and output (eql sid (getf (output-entry-ext output) :selected)))
            (remf (output-entry-ext output) :selected))
          (when (= sid (engine-fullscreen-surface-id engine))
            (setf (engine-fullscreen-surface-id engine) +hal-handle-null+))
          (when (= sid (engine-highlighted-surface-id engine))
            (setf (engine-highlighted-surface-id engine) +hal-handle-null+))
          (setf (surface-entry-activity entry) nil
                (surface-entry-output-id entry) +hal-handle-null+)
          (when (= sid (engine-focused-surface-id engine))
            (let* ((wins (engine-list-active-surfaces engine))
                   (next (or (find oid wins :key #'surface-entry-output-id) (first wins))))
              (setf (engine-focused-surface-id engine) (if next (surface-entry-id next) +hal-handle-null+))))
          (when (eq :foreign (surface-entry-kind entry))
            (configure-entry engine entry (surface-entry-width entry) (surface-entry-height entry) 0))
          (engine-reconfigure-surfaces engine)))
      entry)))

(defun %spawn-floated-entry (engine sid &key width height (automatic t) (reconfigure t))
  "Float a newly spawned window with centered, gently cascaded geometry."
  ;; Restore can float residents while another Activity owns the seat.
  (let* ((target (%find-surface-entry engine sid))
         (oid (surface-entry-output-id target))
         (activity (surface-entry-activity target))
         (n-float (loop for i below (engine-surface-count engine)
                        for e = (svref (engine-surfaces engine) i)
                        count (and (surface-entry-active-p e) (surface-entry-floating-p e)
                                   (eq activity (surface-entry-activity e))
                                   (= oid (surface-entry-output-id e))))))
    (multiple-value-bind (left work-y out-w work-h)
        (output-work-area engine (engine-find-output engine oid))
      (let* ((ow (truncate out-w))
             (wy (truncate work-y))
             (wh (truncate work-h))
             (step (* 26 (mod n-float 6)))
             (fw (max 320 (min (- ow 32) (or width (truncate (* ow 58) 100)))))
             (fh (max 220 (min (- wh 24) (or height (truncate (* wh 66) 100)))))
             (fx (max 12 (min (- ow fw 12) (+ (truncate (- ow fw) 2) step))))
             (fy (max (+ wy 8) (min (- (+ wy wh) fh 8) (+ wy (truncate (- wh fh) 2) step)))))
        (engine-set-floating engine sid t :x (+ left fx) :y fy :width fw :height fh
                             :automatic automatic :reconfigure reconfigure)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(engine-bsp-flip-split engine-bsp-toggle-split-axis engine-bsp-rotate-tree
            engine-bsp-resize-split engine-bsp-equalize)))

(defun existing-bsp-workspace (engine oid)
  ;; A live pre-tree engine already has geometry, but no roots until its first
  ;; reconfiguration. A structural command may be the first thing after reload.
  (or (bsp-workspace-for engine oid)
      (when (find-if (lambda (e) (and (= oid (surface-entry-output-id e))
                                      (not (surface-entry-floating-p e))))
                     (engine-list-active-surfaces engine))
        (engine-reconfigure-surfaces engine)
        (bsp-workspace-for engine oid))))

(defun bsp-edit-target (engine)
  (when (eq :bsp (engine-focused-layout-mode engine))
    (let* ((focus (%find-surface-entry engine (engine-focused-surface-id engine)))
           (oid (cond ((and focus (%entry-visible-p engine focus)) (surface-entry-output-id focus))
                      ((engine-find-output engine (engine-focused-output-id engine)) (engine-focused-output-id engine))
                      (t (engine-output-id engine))))
           (ws (existing-bsp-workspace engine oid))
           (root (and ws (bsp-workspace-root ws))))
      (when (and root (not (bsp-node-leaf-sid root)))
        (values ws root (nth-value 1 (bsp-leaf root (engine-focused-surface-id engine))))))))

(defun finish-bsp-edit (engine ws result)
  (setf (bsp-workspace-edited-p ws) t)
  (engine-reconfigure-surfaces engine)
  result)

(defun engine-bsp-flip-split (engine &key (scope :root))
  "Exchange the children of the current output's root or focused leaf's parent. Return T on a flip."
  (multiple-value-bind (ws root parent) (bsp-edit-target engine)
    (let ((node (ecase scope (:root root) (:parent parent))))
      (when node
        (rotatef (bsp-node-left node) (bsp-node-right node))
        (finish-bsp-edit engine ws t)))))

(defun engine-bsp-toggle-split-axis (engine)
  "Toggle the focused tile's parent between side-by-side and stacked. Return its new axis or NIL."
  (multiple-value-bind (ws root parent) (bsp-edit-target engine)
    (declare (ignore root))
    (when parent
      (finish-bsp-edit engine ws (setf (bsp-node-axis parent) (opposite-axis (bsp-node-axis parent)))))))

(defun map-bsp-splits (function node)
  (when (and node (not (bsp-node-leaf-sid node)))
    (funcall function node)
    (map-bsp-splits function (bsp-node-left node))
    (map-bsp-splits function (bsp-node-right node))))

(defun engine-bsp-rotate-tree (engine &optional (direction :cw))
  "Rotate every split on the focused output a quarter turn clockwise or counterclockwise. Return T on rotation."
  (check-type direction (member :cw :ccw))
  (multiple-value-bind (ws root) (bsp-edit-target engine)
    (when root
      (map-bsp-splits
       (lambda (node)
         (when (eq (bsp-node-axis node) (if (eq direction :cw) :vertical :horizontal))
           (rotatef (bsp-node-left node) (bsp-node-right node))
           (setf (bsp-node-ratio node) (- 1f0 (bsp-node-ratio node))))
         (setf (bsp-node-axis node) (opposite-axis (bsp-node-axis node))))
       root)
      (finish-bsp-edit engine ws t))))

(defun engine-bsp-resize-split (engine delta)
  "Add DELTA to the first child's share at the focused tile's parent. Return the clamped ratio or NIL."
  (check-type delta real)
  (multiple-value-bind (ws root parent) (bsp-edit-target engine)
    (declare (ignore root))
    (when parent
      (finish-bsp-edit engine ws
        (setf (bsp-node-ratio parent) (coerce (max .15f0 (min .85f0 (+ (bsp-node-ratio parent) delta)))
                                              'single-float))))))

(defun engine-bsp-equalize (engine)
  "Give both children equal space at every split on the focused output. Return T if it has splits."
  (multiple-value-bind (ws root) (bsp-edit-target engine)
    (when root
      (map-bsp-splits (lambda (node) (setf (bsp-node-ratio node) .5f0)) root)
      (finish-bsp-edit engine ws t))))

(defun engine-set-bsp-ratio (engine ratio)
  "Set all existing BSP splits and the default for future splits to RATIO (10% through 90%)."
  (check-type ratio (real 1/10 9/10))
  (setf (getf (engine-ext engine) :bsp-ratio) ratio)
  (dolist (ws (getf (engine-ext engine) :bsp-workspaces))
    (map-bsp-splits (lambda (node) (setf (bsp-node-ratio node) (coerce ratio 'single-float)))
                    (bsp-workspace-root ws)))
  (engine-reconfigure-surfaces engine)
  ratio)

(defun %install-layout-hook (engine mode)
  (let ((hook (ecase mode
                (:bsp 'bsp-layout)
                (:tabbed 'tabbed-layout)
                (:floating 'floating-layout))))
    (setf (engine-layout-mode engine) mode)
    (update-guarded-hook (engine-layout-hook engine) hook)))

(defun sync-resident-layout (engine entry)
  ;; Advance the resident's policy without recursively reconfiguring the whole
  ;; desktop. Manual floats (dialogs, pinned tools) survive a layout round trip.
  (let* ((activity (engine-find-activity engine (surface-entry-activity entry)))
         (mode (and activity (engine-output-layout-mode engine (surface-entry-output-id entry)
                                                        (activity-layout activity)))))
    (cond ((eq mode :floating)
           (unless (surface-entry-floating-p entry)
             (%spawn-floated-entry engine (surface-entry-id entry) :reconfigure nil)))
          ((and mode (getf (surface-entry-ext entry) :layout-floating)
                (not (%modal-chooser-p entry)))
           (remf (surface-entry-ext entry) :layout-floating)
           (setf (surface-entry-floating-p entry) nil)))))

(defun %apply-resident-layout (engine name previous mode)
  "Apply an Activity transition only on displays that follow it."
  (when (or (eq mode :floating) (eq previous :floating))
    (dolist (entry (engine-list-all-active-surfaces engine))
      (when (and (eq (surface-entry-activity entry) name)
                 (not (engine-output-layout-override engine (surface-entry-output-id entry))))
        (sync-resident-layout engine entry)))))

(defun engine-set-output-layout-mode (engine oid mode)
  "Pin OID to MODE across Activities, or follow each Activity with :ACTIVITY or NIL.
The handle may be waiting for the HAL's output-added event after a display apply."
  (check-type oid (unsigned-byte 64))
  (let* ((new (unless (member mode '(nil :activity)) (normalize-layout-mode mode)))
         (overrides (getf (engine-ext engine) :output-layouts))
         (cell (assoc oid overrides)))
    (unless (eq new (cdr cell))
      (cond ((null new) (setf (getf (engine-ext engine) :output-layouts) (delete cell overrides)))
            (cell (setf (cdr cell) new))
            (t (push (cons oid new) (getf (engine-ext engine) :output-layouts))))
      (dolist (entry (engine-list-all-active-surfaces engine))
        (when (= oid (surface-entry-output-id entry)) (sync-resident-layout engine entry)))
      ;; Monitor geometry has not changed. Avoid a hotplug reprobe and a
      ;; full repaint of the cached backdrops on every layout shortcut.
      (engine-reconfigure-surfaces engine))
    new))

(defun engine-set-layout-mode (engine mode)
  "Hot-swap ENGINE's active layout hook among :BSP, :TABBED and :FLOATING.
Explicitly reselecting BSP packs automatic tiles in surface order. Trees edited
with the BSP manipulation commands retain their splits across layout changes."
  (setf mode (normalize-layout-mode mode))
  (let* ((prev (engine-layout-mode engine))
         (*repack-automatic-bsp* (and (eq prev :bsp) (eq mode :bsp))))
    (%install-layout-hook engine mode)
    (setf (slot-value (%ensure-activity engine (engine-active-activity engine)) 'layout) mode)
    (%apply-resident-layout engine (engine-active-activity engine) prev mode)
    (engine-reconfigure-surfaces engine)
    mode))

(defun engine-set-window-gap (engine gap-px)
  "Update window gap in pixels and immediately reconfigure tiled surfaces."
  (setf (engine-window-gap engine) (float gap-px 1.0f0))
  (engine-reconfigure-surfaces engine)
  gap-px)

(defun engine-set-activity (engine activity)
  "Restore the last resident that held focus, if it still exists."
  (let* ((target (%ensure-activity engine activity))
         (outgoing (engine-find-activity engine (engine-active-activity engine)))
         (old (%find-surface-entry engine (engine-focused-surface-id engine))))
    (when (and outgoing old (eq (activity-name outgoing) (surface-entry-activity old)))
      (setf (activity-last-focused-id outgoing) (surface-entry-id old)))
    (setf (engine-active-activity engine) (activity-name target))
    (%install-layout-hook engine (normalize-layout-mode (activity-layout target)))
    (let* ((wins (engine-list-active-surfaces engine))
           (next (or (find (activity-last-focused-id target) wins :key #'surface-entry-id)
                     (first wins))))
      (setf (engine-focused-surface-id engine) (if next (surface-entry-id next) +hal-handle-null+)))
    (engine-reconfigure-surfaces engine)
    (unless (eq target outgoing)
      (report-desktop-event engine :activity-changed (activity-name target)
                            (when outgoing (activity-name outgoing))))
    (activity-name target)))

(defun engine-unpark-window (engine sid &key (activity (engine-active-activity engine)) output-id)
  "Return a parked SID to ACTIVITY on the focused output, even after a hotplug.
Keep the same native peer or Wayland client. The caller decides whether to focus it."
  (let ((entry (%find-surface-entry engine sid)))
    (when (and entry (surface-parked-p entry))
      (let* ((target (%ensure-activity engine activity))
             (oid (if (and output-id (engine-find-output engine output-id))
                      output-id (new-window-output-id engine)))
             (fullscreen (%find-surface-entry engine (engine-fullscreen-surface-id engine))))
        ;; Explicit recall must actually expose the window. Leave other heads alone.
        (when (and fullscreen (= oid (surface-entry-output-id fullscreen))
                   (eq (activity-name target) (surface-entry-activity fullscreen)))
          (engine-set-fullscreen engine (surface-entry-id fullscreen) nil))
        (setf (surface-entry-activity entry) (activity-name target)
              (surface-entry-output-id entry) oid
              (surface-entry-chrome-dirty-p entry) t
              (getf (surface-entry-ext entry) :unparked) t)
        (remf (surface-entry-ext entry) :shade-height)
        (remf (surface-entry-ext entry) :shade-render-height)
        (if (and (surface-entry-floating-p entry) (not (getf (surface-entry-ext entry) :layout-floating)))
            ;; Previous global coordinates may now be off-screen.
            (%spawn-floated-entry engine sid :width (surface-entry-float-width entry)
                                           :height (surface-entry-float-height entry) :automatic nil)
            (progn
              (setf (surface-entry-floating-p entry) nil)
              (sync-resident-layout engine entry)
              (engine-reconfigure-surfaces engine)))
        entry))))

(defun engine-move-surface-to-activity (engine sid activity)
  "Move window SID to ACTIVITY and reconfigure."
  (let ((entry (%find-surface-entry engine sid)))
    (when entry
      (when (surface-parked-p entry)
        (return-from engine-move-surface-to-activity (engine-unpark-window engine sid :activity activity)))
      (setf activity (activity-name (%ensure-activity engine activity)))
      (unless (eq activity (surface-entry-activity entry)) (forget-resident engine entry))
      (setf (surface-entry-activity entry) activity)
      (sync-resident-layout engine entry)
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
    (%reassign-activity engine name (first (engine-activities engine)))
    (%publish-activities engine (remove activity (%activity-descriptors engine)))
    (if (eq name (engine-active-activity engine))
        (engine-set-activity engine (first (engine-activities engine)))
        (engine-reconfigure-surfaces engine))
    activity))

(defun restore-activity-layouts (engine layouts active)
  ;; Retain the identity of descriptors already spliced into a live Listener.
  (dolist (name (engine-activities engine))
    (unless (assoc name layouts) (%reassign-activity engine name (caar layouts))))
  (%publish-activities engine
    (loop for (name mode) in layouts
          for canonical = (normalize-layout-mode mode)
          for descriptor = (or (engine-find-activity engine name)
                               (make-instance 'activity-descriptor :name name :layout canonical))
          do (setf (slot-value descriptor 'layout) canonical)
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

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export 'engine-bsp-move-window))

(defun bsp-leaves (engine source)
  "Visible BSP leaves in partition order on SOURCE's unobscured output."
  (when (and source (%entry-tiled-visible-p engine source)
             (eq :bsp (engine-output-layout-mode engine (surface-entry-output-id source))))
    (let ((output (surface-entry-output-id source))
          (fs (%find-surface-entry engine (engine-fullscreen-surface-id engine))))
      (unless (and fs (%entry-visible-p engine fs) (= output (surface-entry-output-id fs)))
        (let ((ws (existing-bsp-workspace engine output)) (result nil))
          (labels ((visit (node)
                     (if (bsp-node-leaf-sid node)
                         (push (%find-surface-entry engine (bsp-node-leaf-sid node)) result)
                         (progn (visit (bsp-node-left node)) (visit (bsp-node-right node))))))
            (when ws (visit (bsp-workspace-root ws))))
          (nreverse result))))))

(defun swap-leaves (engine source other)
  (when (and source other (not (eq source other)))
    (let* ((ws (bsp-workspace-for engine (surface-entry-output-id source)))
           (root (bsp-workspace-root ws))
           (a (bsp-leaf root (surface-entry-id source)))
           (b (bsp-leaf root (surface-entry-id other)))
           (entries (engine-surfaces engine)))
      (when (and a b)
        (rotatef (bsp-node-leaf-sid a) (bsp-node-leaf-sid b))
        ;; Other layout modes historically inherit the swapped surface order.
        (rotatef (svref entries (position source entries)) (svref entries (position other entries)))
        (finish-bsp-edit engine ws source)))))

(defun engine-bsp-swap-windows (engine sid-a sid-b)
  "Exchange two visible tiles on one output. Return the first entry on success."
  (let ((source (%find-surface-entry engine sid-a)))
    (swap-leaves engine source (find sid-b (bsp-leaves engine source) :key #'surface-entry-id))))

(defun engine-bsp-rotate-position (engine &optional (delta 1))
  "Swap the focused tile with the leaf DELTA places away in tree order, wrapping at either end."
  (check-type delta integer)
  (let* ((source (%find-surface-entry engine (engine-focused-surface-id engine)))
         (leaves (bsp-leaves engine source)))
    (when leaves
      (swap-leaves engine source (nth (mod (+ (position source leaves) delta) (length leaves)) leaves)))))

(defun engine-bsp-move-to-corner (engine corner)
  "Swap the focused tile into the leaf nearest CORNER of its output."
  (check-type corner (member :top-left :top-right :bottom-left :bottom-right))
  (let* ((source (%find-surface-entry engine (engine-focused-surface-id engine)))
         (leaves (bsp-leaves engine source))
         (right (member corner '(:top-right :bottom-right)))
         (bottom (member corner '(:bottom-left :bottom-right))))
    (flet ((x (e) (+ (surface-entry-x e) (if right (surface-entry-width e) 0)))
           (y (e) (+ (surface-entry-y e) (if bottom (surface-entry-height e) 0))))
      (when leaves
        (let ((cx (reduce (if right #'max #'min) leaves :key #'x))
              (cy (reduce (if bottom #'max #'min) leaves :key #'y)))
          (swap-leaves engine source
            (first (stable-sort leaves #'< :key (lambda (e)
                     (+ (expt (- (x e) cx) 2) (expt (- (y e) cy) 2)))))))))))

(defun engine-bsp-move-window (engine direction)
  "Prefer a facing edge, then the nearest diagonal leaf in the requested half-plane."
  (check-type direction (member :left :right :up :down))
  (let* ((source (%find-surface-entry engine (engine-focused-surface-id engine)))
         (leaves (bsp-leaves engine source))
         (horizontal (member direction '(:left :right)))
         (forward (member direction '(:right :down)))
         (neighbor nil) (rank nil))
    (flet ((bounds (e)
             (let ((x (surface-entry-x e)) (y (surface-entry-y e))
                   (w (surface-entry-width e)) (h (surface-entry-height e)))
               (if horizontal (values x (+ x w) y (+ y h)) (values y (+ y h) x (+ x w)))))
           (better (a b)
             (loop for x in a for y in b unless (= x y) return (< x y))))
      (when leaves
        (multiple-value-bind (lo hi cross end) (bounds source)
          (dolist (other leaves)
            (multiple-value-bind (a b c d) (bounds other)
              (let ((advance (* (if forward 1 -1) (- (+ a b) (+ lo hi))))
                    (gap (max 0 (if forward (- a hi) (- lo b))))
                    (span (- (min end d) (max cross c))))
                (when (plusp advance)
                  (let ((score (if (plusp span) (list 0 gap (- span))
                                   (list 1 (+ (* gap gap) (* span span)) advance))))
                    (when (or (null rank) (better score rank))
                      (setf rank score neighbor other))))))))))
    (swap-leaves engine source neighbor)))

(defun engine-promote-to-master (engine &optional sid)
  "Promote SID or the focused window to its output's first BSP leaf.
Other layouts promote the surface into the first slot on its own output."
  (let* ((target-id (or sid (engine-focused-surface-id engine)))
         (act (engine-active-activity engine))
         (surfaces (engine-surfaces engine))
         (n (engine-surface-count engine))
         (source (%find-surface-entry engine target-id))
         (first-idx nil)
         (target-idx nil))
    (unless source (return-from engine-promote-to-master nil))
    (when (eq (engine-output-layout-mode engine (surface-entry-output-id source)) :bsp)
      (let ((first (first (bsp-leaves engine source))))
        (when first (return-from engine-promote-to-master (swap-leaves engine source first)))))
    (dotimes (i n)
      (let ((e (svref surfaces i)))
        (when (and (surface-entry-active-p e) (eq (surface-entry-activity e) act)
                   (= (surface-entry-output-id e) (surface-entry-output-id source)))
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

(defun engine-set-floating (engine sid floating-p &key x y width height maximized automatic (reconfigure t))
  "Set whether window SID is floating. Initializes centered geometry on first float
unless explicit X/Y/WIDTH/HEIGHT are supplied."
  (let ((entry (%find-surface-entry engine sid)))
    (when entry
      (setf (surface-entry-floating-p entry) (not (null floating-p))
            (getf (surface-entry-ext entry) :maximized) maximized)
      (if automatic
          (setf (getf (surface-entry-ext entry) :layout-floating) t)
          (remf (surface-entry-ext entry) :layout-floating))
      (unless maximized (remf (surface-entry-ext entry) :before-maximize))
      (when floating-p
        (let* ((out (engine-find-output engine (surface-entry-output-id entry)))
               (out-w (if out (output-entry-width out) (engine-output-width engine)))
               (out-h (if out (output-entry-height out) (engine-output-height engine)))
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
                             (+ (if out (output-entry-x out) 0) (max 16 (truncate (- out-w fw) 2))))))
               (fy (or y (if (> (surface-entry-float-height entry) 0)
                             (surface-entry-float-y entry)
                             (+ (if out (output-entry-y out) 0) (max 44 (truncate (- out-h fh) 2)))))))
          (setf (surface-entry-float-x entry) fx
                (surface-entry-float-y entry) fy
                (surface-entry-float-width entry) fw
                (surface-entry-float-height entry) fh
                (surface-entry-z-order entry) (incf (engine-next-z-order engine)))))
      (when reconfigure (engine-reconfigure-surfaces engine))
      entry)))

(defun engine-toggle-floating (engine &optional sid)
  "Toggle floating state on SID (or currently focused window)."
  (let* ((target-id (or sid (engine-focused-surface-id engine)))
         (entry (%find-surface-entry engine target-id)))
    (when entry
      (engine-set-floating engine target-id (not (surface-entry-floating-p entry))))))

(defun desktop-bounds (engine)
  "Return the union of active monitors as LEFT, TOP, RIGHT and BOTTOM."
  (let ((outputs (engine-list-outputs engine)))
    (if outputs
        (loop for o in outputs
              minimize (output-entry-x o) into left minimize (output-entry-y o) into top
              maximize (+ (output-entry-x o) (output-entry-width o)) into right
              maximize (+ (output-entry-y o) (output-entry-height o)) into bottom
              finally (return (values left top right bottom)))
        (values 0 0 (engine-output-width engine) (engine-output-height engine)))))

(defun engine-snap-window (engine sid region &key force-maximize-p)
  "Snap window SID to a work-area REGION (auto-floating it if currently tiled):
:LEFT, :RIGHT, :TOP, :BOTTOM, :TOP-LEFT, :TOP-RIGHT, :BOTTOM-LEFT, :BOTTOM-RIGHT, :MAXIMIZE, :CENTER."
  (let ((entry (%find-surface-entry engine sid)))
    (when entry
      (multiple-value-bind (left work-y width height) (output-work-area engine (engine-find-output engine (surface-entry-output-id entry)))
        (let* ((gap (truncate (engine-window-gap engine)))
               (wy (+ (truncate work-y) gap))
               (iw (max 1 (- width (* 2 gap))))
               (ih (max 1 (- height (* 2 gap))))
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
      (multiple-value-bind (left top right bottom) (desktop-bounds engine)
        (let ((cx (max (+ left 40 (- (surface-entry-width entry))) (min (- right 40) (truncate new-x))))
              (cy (max (+ top 4) (min (- bottom 32) (truncate new-y)))))
          (setf (surface-entry-float-x entry) cx
                (surface-entry-float-y entry) cy
                (surface-entry-x entry) cx
                (surface-entry-y entry) cy
                (surface-entry-anim-cur-x entry) (float cx 1.0f0)
                (surface-entry-anim-cur-y entry) (float cy 1.0f0)
                (surface-entry-anim-active-p entry) nil
                (engine-scene-dirty-p engine) t)
          (loop with x = (+ cx (floor (surface-entry-width entry) 2))
                with y = (+ cy (min 16 (floor (surface-entry-height entry) 2)))
                for o in (engine-list-outputs engine)
                when (and (<= (output-entry-x o) x) (< x (+ (output-entry-x o) (output-entry-width o)))
                          (<= (output-entry-y o) y) (< y (+ (output-entry-y o) (output-entry-height o))))
                  do (setf (surface-entry-output-id entry) (output-entry-id o))
                     (when (= sid (engine-focused-surface-id engine))
                       (setf (engine-focused-output-id engine) (output-entry-id o)))
                     (return))
          entry)))))

(defun engine-move-to-output (engine entry dest)
  (when (surface-parked-p entry) (return-from engine-move-to-output nil))
  (let ((old (engine-find-output engine (surface-entry-output-id entry))))
    (when (and old (surface-entry-floating-p entry))
      ;; Coordinates are global. Keep both a manual float and its saved
      ;; unmaximize rectangle reachable even on a smaller destination.
      (multiple-value-bind (x y w h) (output-work-area engine dest)
        (let ((dx (- (output-entry-x dest) (output-entry-x old)))
              (dy (- (output-entry-y dest) (output-entry-y old)))
              (saved (getf (surface-entry-ext entry) :before-maximize)))
          (flet ((relocate (px py width height)
                   (let ((fw (min w width)) (fh (min h height)))
                     (values (max x (min (+ px dx) (- (+ x w) fw)))
                             (max y (min (+ py dy) (- (+ y h) fh))) fw fh))))
            (when saved
              (setf (values (second saved) (third saved) (fourth saved) (fifth saved))
                    (relocate (second saved) (third saved) (fourth saved) (fifth saved))))
            (setf (values (surface-entry-float-x entry) (surface-entry-float-y entry)
                          (surface-entry-float-width entry) (surface-entry-float-height entry))
                  (if (getf (surface-entry-ext entry) :maximized)
                      (let ((gap (truncate (engine-window-gap engine))))
                        (values (+ x gap) (+ y gap) (max 1 (- w (* 2 gap))) (max 1 (- h (* 2 gap)))))
                      (relocate (surface-entry-float-x entry) (surface-entry-float-y entry)
                                (surface-entry-float-width entry) (surface-entry-float-height entry))))))))
    (setf (surface-entry-output-id entry) (output-entry-id dest))
    (sync-resident-layout engine entry)
    (engine-reconfigure-surfaces engine)
    entry))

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
                (surface-entry-anim-cur-w entry) (float cw 1.0f0)
                (surface-entry-anim-cur-h entry) (float ch 1.0f0)
                (surface-entry-anim-active-p entry) nil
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
              (surface-entry-output-id entry) (new-window-output-id engine)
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
              (surface-entry-hidden-p entry) nil
              (surface-entry-app-id entry) app-id
              (surface-entry-title entry) title)
        (when transient-p (setf (getf (surface-entry-ext entry) :transient) t))
        ;; Allow native host apps (e.g. embedded viewports) to claim this foreign surface
        ;; before BSP insertion, focus, or top-level window events see it.
        (when (%claim-embedded-surface-p engine entry)
          (setf (surface-entry-hidden-p entry) t
                (engine-scene-dirty-p engine) t)
          (return-from %register-surface entry))
        (report-desktop-event engine :window-opened app-id :foreign)
        ;; Park before a first focus, BSP insertion or frame could reveal the client.
        (when (surface-park-on-close-p entry)
          (return-from %register-surface (engine-park-window engine sid)))
        (when (= (engine-focused-surface-id engine) +hal-handle-null+)
          (setf (engine-focused-surface-id engine) sid))
        (cond
          ((and transient-p (setting-value :auto-float-dialogs))
           (engine-set-floating engine sid t
                                :width (when (> w 160) w)
                                :height (when (> h 100) h)))
          ((eq (engine-output-layout-mode engine (surface-entry-output-id entry)) :floating)
           (%spawn-floated-entry engine sid
                                 :width (when (> w 220) (min w (truncate (* (engine-output-width engine) 75) 100)))
                                 :height (when (> h 160) (min h (truncate (* (engine-output-height engine) 75) 100)))))
          (t
           (engine-reconfigure-surfaces engine)))
        (when *window-mapped-hook* (funcall *window-mapped-hook* engine entry))
        entry))))

(defun output-layout-changed (engine)
  (engine-reconfigure-surfaces engine)
  (let ((cb (engine-input-callback engine)))
    (when cb (funcall cb :output-changed (engine-output-width engine) (engine-output-height engine) 0 0))))

(defun %handle-hal-event (engine ev-sap strings-sap)
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer ev-sap strings-sap)
           (optimize (speed 3) (safety 1)))
  (let ((kind (event-kind ev-sap)))
    (cond
      ((= kind +hal-ev-frame-tick+)
       nil)
      ((= kind +hal-ev-output-added+)
       (let* ((oid (event-target ev-sap))
              (ox (event-output-x ev-sap))
              (oy (event-output-y ev-sap))
              (ow (event-output-width ev-sap))
              (oh (event-output-height ev-sap))
              (sc (event-output-scale-fp ev-sap))
              (known (engine-find-output engine oid))
              (entry (%upsert-output engine oid ox oy ow oh sc)))
         (when (or (= (engine-output-id engine) +hal-handle-null+) (= (engine-output-id engine) oid))
           (translate-output-windows engine +hal-handle-null+ oid ox oy)
           (setf (engine-output-id engine) oid
                 (engine-output-width engine) ow
                 (engine-output-height engine) oh))
         (sb-vm:without-arena
           (output-layout-changed engine)
           (when (and entry (not known))
             (report-desktop-event engine :display-connected ow oh)))))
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
         (sb-vm:without-arena (output-layout-changed engine))))
      ((= kind +hal-ev-output-removed+)
       (sb-vm:without-arena
         (let ((old (engine-find-output engine (event-target ev-sap))))
           (%remove-output engine (event-target ev-sap))
           (output-layout-changed engine)
           (when old
             (report-desktop-event engine :display-disconnected
                                   (output-entry-width old) (output-entry-height old))))))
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
               (when (and (plusp (length app-id)) (not (string= app-id (surface-entry-app-id entry))))
                 (setf (surface-entry-app-id entry) app-id)
                 (when (%claim-embedded-surface-p engine entry)
                   (engine-set-surface-hidden engine (surface-entry-id entry) t :reconfigure t))
                 ;; Some clients supply their identity after the first commit.
                 ;; Title updates and activation requests must never undo a reveal.
                 (when (and (not (getf (surface-entry-ext entry) :unparked))
                            (surface-park-on-close-p entry))
                   (engine-park-window engine (surface-entry-id entry))
                   (let ((cb (engine-input-callback engine)))
                     (when cb (funcall cb :surface-parked (surface-entry-id entry) 0 0 0)))))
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
      ((= kind +hal-ev-gesture-swipe+)
       (let ((phase (case (hal-ev-gesture-phase ev-sap)
                      (0 :begin) (1 :update) (2 :end) (t :cancel)))
             (fingers (hal-ev-gesture-fingers ev-sap))
             (dx (hal-ev-gesture-dx ev-sap))
             (dy (hal-ev-gesture-dy ev-sap))
             (cancelled (hal-ev-gesture-cancelled ev-sap))
             (cb (engine-input-callback engine)))
         (when (functionp cb)
           (sb-vm:without-arena
             (funcall cb :gesture-swipe phase fingers dx dy cancelled)))))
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

(defun reset-frame-packet (engine sap)
  (declare (ignore engine))
  ;; hal_frame_buffer_t op_count and glyph_count. Keep the output and sequence.
  (setf (sb-sys:sap-ref-32 sap 16) 0 (sb-sys:sap-ref-32 sap 20) 0))

(defun engine-drain-events (engine)
  "Drain pending Tier 0 HAL events inside ENGINE's per-frame arena without committing a frame (0 B GC)."
  (declare (type tier1-engine engine)
           (optimize (speed 3) (safety 1)))
  (let ((backend (engine-backend engine))
        (arena (engine-arena engine)))
    (unwind-protect
         (sb-vm:with-arena (arena)
           (flet ((on-event (ev-sap strings-sap)
                    (%handle-hal-event engine ev-sap strings-sap)))
             (declare (dynamic-extent #'on-event))
             (backend-drain-events backend #'on-event)))
      (sb-vm:rewind-arena arena))))

(defun engine-tick (engine &key (force-commit t) (drain-events t))
  "Execute one Tier 1 frame cycle inside the SBCL per-frame arena (0 GC bytes steady-state).
When FORCE-COMMIT is NIL and ENGINE's scene is clean, drains events without rebuilding
or committing a redundant frame to Tier 0 (true idle-sleep behavior).
When DRAIN-EVENTS is NIL, assumes the caller already drained HAL events via ENGINE-DRAIN-EVENTS."
  (declare (type tier1-engine engine)
           (optimize (speed 3) (safety 1)))
  (let* ((backend (engine-backend engine))
         (arena (engine-arena engine))
         (gc-before (the fixnum (sb-ext:get-bytes-consed)))
         (committed-p nil))
    (declare (type fixnum gc-before))
    (unwind-protect
         (sb-vm:with-arena (arena)
           (when drain-events
             (flet ((on-event (ev-sap strings-sap)
                      (%handle-hal-event engine ev-sap strings-sap)))
               (declare (dynamic-extent #'on-event))
               (backend-drain-events backend #'on-event)))
           (when (and (or force-commit (engine-scene-dirty-p engine)) (engine-output-ready-p engine))
             (let ((fbuf-sap (backend-begin-frame backend (engine-output-id engine))))
               (invoke-guarded-hook-2 (engine-layout-hook engine) engine fbuf-sap #'reset-frame-packet)
               (backend-commit-frame backend fbuf-sap)
               (setf (engine-scene-dirty-p engine) nil
                     committed-p t))))
      (setf (engine-last-arena-bytes engine) (sb-vm:arena-bytes-used arena))
      (sb-vm:rewind-arena arena))
    (let* ((gc-after (the fixnum (sb-ext:get-bytes-consed)))
           (gc-delta (the fixnum (- gc-after gc-before))))
      (declare (type fixnum gc-after gc-delta))
      (setf (engine-last-gc-bytes engine) gc-delta)
      (when committed-p
        (incf (engine-frame-count engine)))
      gc-delta)))
