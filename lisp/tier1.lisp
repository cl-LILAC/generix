(in-package #:lisp-de.tier1)

(defconstant +max-managed-surfaces+ 256)

(defstruct surface-entry
  (id 0 :type (unsigned-byte 64))
  (kind :foreign :type symbol)           ;; :foreign (Wayland) or :native (Lisp window)
  (texture-id 0 :type (unsigned-byte 64)) ;; GPU texture handle for :native windows
  (activity :dev :type symbol)           ;; Genera Activity / Workspace tag
  (peer nil)                             ;; Optional Tier 2 CLOS desktop-window-base
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (width 0 :type (unsigned-byte 32))
  (height 0 :type (unsigned-byte 32))
  (active-p nil :type boolean)
  (app-id "" :type simple-string)
  (title "" :type simple-string))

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
  (surface-count 0 :type fixnum)
  (surfaces (make-array +max-managed-surfaces+) :type simple-vector)
  (active-activity :dev :type symbol)
  (activities (list :dev :web :kernel) :type list)
  (next-native-id #x8000000000000001 :type (unsigned-byte 64))
  (top-bar-texture 0 :type (unsigned-byte 64))
  (top-bar-rect (make-array 4 :element-type 'single-float :initial-element 0.0f0)
                :type (simple-array single-float (4)))
  (overlay-texture 0 :type (unsigned-byte 64))
  (overlay-rect (make-array 4 :element-type 'single-float :initial-element 0.0f0)
                :type (simple-array single-float (4)))
  (highlighted-surface-id 0 :type (unsigned-byte 64))
  (focused-surface-id 0 :type (unsigned-byte 64))
  (layout-mode :tiled :type symbol)      ;; :tiled | :master-stack | :monocle
  (window-gap 12.0f0 :type single-float)
  (pointer-x 0.0f0 :type single-float)
  (pointer-y 0.0f0 :type single-float)
  (input-callback nil))

;;; ---------------------------------------------------------------------------
;;; Shared Zero-Cons Chrome & Window Emission Helpers (Tier 1)
;;; ---------------------------------------------------------------------------

(declaim (inline %entry-visible-p %work-bounds %emit-window-chrome %emit-bars))

(defun %entry-visible-p (engine entry)
  (declare (type tier1-engine engine)
           (type surface-entry entry)
           (optimize (speed 3) (safety 0)))
  (and (surface-entry-active-p entry)
       (eq (surface-entry-activity entry) (engine-active-activity engine))))

(defun %work-bounds (engine)
  "Return (VALUES WORK-Y WORK-W WORK-H) accounting for optional top bar and bottom overlay."
  (declare (type tier1-engine engine)
           (optimize (speed 3) (safety 1)))
  (let* ((out-w (float (engine-output-width engine) 1.0f0))
         (out-h (float (engine-output-height engine) 1.0f0))
         (has-top (/= (engine-top-bar-texture engine) +hal-handle-null+))
         (top-h (if has-top (aref (engine-top-bar-rect engine) 3) 0.0f0))
         (has-ov (/= (engine-overlay-texture engine) +hal-handle-null+))
         (bot-h (if has-ov (+ (aref (engine-overlay-rect engine) 3) 8.0f0) 0.0f0)))
    (values top-h out-w (max 120.0f0 (- out-h top-h bot-h)))))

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
  (let ((ov-tex (engine-overlay-texture engine)))
    (when (/= ov-tex +hal-handle-null+)
      (let ((r (engine-overlay-rect engine)))
        (frame-buffer-emit-textured-quad fbuf-sap off-ops ov-tex
                                         (aref r 0) (aref r 1) (aref r 2) (aref r 3))))))

(defun %emit-visible-windows (engine fbuf-sap off-ops rects)
  "Emit Pass 1 (chrome on layer_bg), Pass 2 (foreign surfaces on layer_surfaces),
and Pass 3 (native Lisp windows + bars on layer_overlay) with zero GC consing."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) off-ops)
           (type (simple-array single-float (*)) rects)
           (optimize (speed 3) (safety 1)))
  (let ((n (engine-surface-count engine))
        (surfaces (engine-surfaces engine))
        (slot-i 0))
    (declare (type fixnum n slot-i))
    ;; Pass 1: Chrome borders for ALL visible windows (foreign + native)
    (dotimes (i n)
      (let ((entry (the surface-entry (svref surfaces i))))
        (when (%entry-visible-p engine entry)
          (let ((base (* slot-i 4)))
            (%emit-window-chrome engine fbuf-sap off-ops
                                 (surface-entry-id entry)
                                 (surface-entry-kind entry)
                                 (aref rects (+ base 0))
                                 (aref rects (+ base 1))
                                 (aref rects (+ base 2))
                                 (aref rects (+ base 3)))
            (incf slot-i)))))
    ;; Pass 2: Foreign Wayland surfaces (layer_surfaces)
    (setf slot-i 0)
    (dotimes (i n)
      (let ((entry (the surface-entry (svref surfaces i))))
        (when (%entry-visible-p engine entry)
          (when (eq (surface-entry-kind entry) :foreign)
            (let ((base (* slot-i 4)))
              (frame-buffer-emit-foreign-surface fbuf-sap off-ops
                                                 (surface-entry-id entry)
                                                 (aref rects (+ base 0))
                                                 (aref rects (+ base 1))
                                                 (aref rects (+ base 2))
                                                 (aref rects (+ base 3)))))
          (incf slot-i))))
    ;; Pass 3: Native Lisp windows (layer_overlay, peers to foreign windows)
    (setf slot-i 0)
    (dotimes (i n)
      (let ((entry (the surface-entry (svref surfaces i))))
        (when (%entry-visible-p engine entry)
          (when (and (eq (surface-entry-kind entry) :native)
                     (/= (surface-entry-texture-id entry) +hal-handle-null+))
            (let ((base (* slot-i 4)))
              (frame-buffer-emit-textured-quad fbuf-sap off-ops
                                               (surface-entry-texture-id entry)
                                               (aref rects (+ base 0))
                                               (aref rects (+ base 1))
                                               (aref rects (+ base 2))
                                               (aref rects (+ base 3)))))
          (incf slot-i))))))

;;; ---------------------------------------------------------------------------
;;; Zero-Cons Arena Layouts (Tile Foreign + Native Lisp Windows Together!)
;;; ---------------------------------------------------------------------------

(defun default-tiled-layout (engine fbuf-sap)
  "Side-by-side equal-width tiling layout (unified foreign + native windows)."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (optimize (speed 3) (safety 1)))
  (let* ((off-ops (engine-fbuf-off-ops engine))
         (n (engine-surface-count engine))
         (active-n 0)
         (surfaces (engine-surfaces engine)))
    (declare (type fixnum n active-n))
    (dotimes (i n)
      (when (%entry-visible-p engine (the surface-entry (svref surfaces i)))
        (incf active-n)))
    (frame-buffer-emit-clear fbuf-sap off-ops #x11151EFF)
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
            (when (%entry-visible-p engine (the surface-entry (svref surfaces i)))
              (let ((base (* slot-i 4))
                    (x (+ gap (* (float slot-i 1.0f0) (+ tile-w gap))))
                    (y (+ work-y gap)))
                (setf (aref rects (+ base 0)) x
                      (aref rects (+ base 1)) y
                      (aref rects (+ base 2)) tile-w
                      (aref rects (+ base 3)) tile-h)
                (incf slot-i))))
          (%emit-visible-windows engine fbuf-sap off-ops rects))))
    (%emit-bars engine fbuf-sap off-ops)
    t))

(defun master-stack-layout (engine fbuf-sap)
  "Master-stack tiling layout (56% master left, stacked right; unified foreign + native)."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (optimize (speed 3) (safety 1)))
  (let* ((off-ops (engine-fbuf-off-ops engine))
         (n (engine-surface-count engine))
         (active-n 0)
         (surfaces (engine-surfaces engine)))
    (declare (type fixnum n active-n))
    (dotimes (i n)
      (when (%entry-visible-p engine (the surface-entry (svref surfaces i)))
        (incf active-n)))
    (frame-buffer-emit-clear fbuf-sap off-ops #x10131DFF)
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
            (when (%entry-visible-p engine (the surface-entry (svref surfaces i)))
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
    (%emit-bars engine fbuf-sap off-ops)
    t))

(defun monocle-layout (engine fbuf-sap)
  "Monocle / fullscreen-within-bar layout showing only the focused window in the active Activity."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap)
           (optimize (speed 3) (safety 1)))
  (let* ((off-ops (engine-fbuf-off-ops engine))
         (n (engine-surface-count engine))
         (surfaces (engine-surfaces engine))
         (foc-id (engine-focused-surface-id engine))
         (chosen nil))
    (declare (type fixnum n))
    (dotimes (i n)
      (let ((entry (the surface-entry (svref surfaces i))))
        (when (%entry-visible-p engine entry)
          (when (or (null chosen) (= (surface-entry-id entry) foc-id))
            (setf chosen entry)))))
    (frame-buffer-emit-clear fbuf-sap off-ops #x0E111AFF)
    (when chosen
      (multiple-value-bind (work-y out-w work-h) (%work-bounds engine)
        (let* ((gap (engine-window-gap engine))
               (x gap)
               (y (+ work-y gap))
               (w (- out-w (* 2.0f0 gap)))
               (h (- work-h (* 2.0f0 gap))))
          (%emit-window-chrome engine fbuf-sap off-ops
                               (surface-entry-id chosen)
                               (surface-entry-kind chosen)
                               x y w h)
          (if (eq (surface-entry-kind chosen) :foreign)
              (frame-buffer-emit-foreign-surface fbuf-sap off-ops
                                                 (surface-entry-id chosen) x y w h)
              (when (/= (surface-entry-texture-id chosen) +hal-handle-null+)
                (frame-buffer-emit-textured-quad fbuf-sap off-ops
                                                 (surface-entry-texture-id chosen)
                                                 x y w h))))))
    (%emit-bars engine fbuf-sap off-ops)
    t))

;;; ---------------------------------------------------------------------------
;;; Engine Construction, Window Registry, Activities & WM Navigation
;;; ---------------------------------------------------------------------------

(defun engine-mark-dirty (engine)
  "Mark ENGINE's scene graph dirty so the next ENGINE-TICK commits a frame to Tier 0."
  (setf (engine-scene-dirty-p engine) t)
  engine)

(defun make-tier1-engine (backend &key (arena-bytes (* 2 1024 1024)))
  (let ((surfaces (make-array +max-managed-surfaces+)))
    (dotimes (i +max-managed-surfaces+)
      (setf (svref surfaces i) (make-surface-entry)))
    (%make-tier1-engine
     :backend backend
     :fbuf-off-ops (backend-fbuf-off-ops backend)
     :arena (sb-vm:new-arena arena-bytes)
     :layout-hook (make-guarded-hook :layout-frame 'default-tiled-layout)
     :surfaces surfaces)))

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
  "Return the visible SURFACE-ENTRY covering screen coordinates (SX, SY), or NIL."
  (let ((ix (truncate sx))
        (iy (truncate sy))
        (act (engine-active-activity engine))
        (monocle-p (eq (engine-layout-mode engine) :monocle))
        (foc-id (engine-focused-surface-id engine)))
    (loop for i below (engine-surface-count engine)
          for entry = (svref (engine-surfaces engine) i)
          when (and (surface-entry-active-p entry)
                    (eq (surface-entry-activity entry) act)
                    (or (not monocle-p) (= (surface-entry-id entry) foc-id))
                    (>= ix (surface-entry-x entry))
                    (< ix (+ (surface-entry-x entry) (surface-entry-width entry)))
                    (>= iy (surface-entry-y entry))
                    (< iy (+ (surface-entry-y entry) (surface-entry-height entry))))
            do (return entry))))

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

(defun engine-reconfigure-surfaces (engine)
  "Recompute geometry for all windows in the active Activity and notify foreign clients."
  (setf (engine-scene-dirty-p engine) t)
  (let* ((backend (engine-backend engine))
         (out-w (engine-output-width engine))
         (out-h (engine-output-height engine))
         (top-h (if (/= (engine-top-bar-texture engine) +hal-handle-null+)
                    (truncate (aref (engine-top-bar-rect engine) 3))
                    0))
         (ov-h (if (/= (engine-overlay-texture engine) +hal-handle-null+)
                   (+ (truncate (aref (engine-overlay-rect engine) 3)) 8)
                   0))
         (work-y top-h)
         (work-h (max 120 (- out-h top-h ov-h)))
         (active (engine-list-active-surfaces engine))
         (n (length active)))
    (when (> n 0)
      (let* ((gap (truncate (engine-window-gap engine)))
             (inner-w (- out-w (* 2 gap)))
             (inner-h (- work-h (* 2 gap))))
        (flet ((apply-geom (entry tx ty w h)
                 (setf (surface-entry-x entry) tx
                       (surface-entry-y entry) ty
                       (surface-entry-width entry) w
                       (surface-entry-height entry) h)
                 (when (eq (surface-entry-kind entry) :foreign)
                   (backend-configure-surface backend (surface-entry-id entry) w h 1))))
          (ecase (engine-layout-mode engine)
            (:tiled
             (let ((tile-w (max 64 (truncate (- out-w (* gap (1+ n))) n)))
                   (tile-h (max 64 inner-h)))
               (loop for entry in active
                     for idx from 0 do
                       (apply-geom entry (+ gap (* idx (+ tile-w gap))) (+ work-y gap)
                                   tile-w tile-h))))
            (:master-stack
             (let* ((master-w (if (= n 1) inner-w (truncate (* (- inner-w gap) 0.56))))
                    (stack-w (if (= n 1) 0 (max 64 (- inner-w master-w gap))))
                    (stack-n (max 1 (1- n)))
                    (stack-h (if (= n 1)
                                 inner-h
                                 (max 64 (truncate (- inner-h (* gap (1- stack-n))) stack-n)))))
               (loop for entry in active
                     for idx from 0 do
                       (if (= idx 0)
                           (apply-geom entry gap (+ work-y gap) master-w inner-h)
                           (apply-geom entry (+ gap master-w gap)
                                       (+ work-y gap (* (1- idx) (+ stack-h gap)))
                                       stack-w stack-h)))))
            (:monocle
             (dolist (entry active)
               (apply-geom entry gap (+ work-y gap) (max 64 inner-w) (max 64 inner-h))))))))))

(defun engine-register-native-window (engine title &key (app-id "lisp-de")
                                                        (activity (engine-active-activity engine))
                                                        peer)
  "Register a first-class native Lisp window peer into ENGINE's flat Tier 1 surface table."
  (let ((idx (%allocate-surface-slot engine)))
    (unless idx
      (error "Maximum managed window count (~D) reached" +max-managed-surfaces+))
    (let* ((nid (engine-next-native-id engine))
           (entry (the surface-entry (svref (engine-surfaces engine) idx))))
      (incf (engine-next-native-id engine))
      (setf (surface-entry-id entry) nid
            (surface-entry-kind entry) :native
            (surface-entry-texture-id entry) +hal-handle-null+
            (surface-entry-activity entry) activity
            (surface-entry-peer entry) peer
            (surface-entry-width entry) 400
            (surface-entry-height entry) 300
            (surface-entry-active-p entry) t
            (surface-entry-app-id entry) app-id
            (surface-entry-title entry) title)
      (unless (member activity (engine-activities engine))
        (setf (engine-activities engine) (append (engine-activities engine) (list activity))))
      (engine-reconfigure-surfaces engine)
      entry)))

(defun engine-unregister-window (engine sid)
  (let ((entry (%find-surface-entry engine sid)))
    (when entry
      (setf (surface-entry-active-p entry) nil
            (surface-entry-id entry) +hal-handle-null+
            (surface-entry-texture-id entry) +hal-handle-null+
            (surface-entry-peer entry) nil)
      (when (= (engine-focused-surface-id engine) sid)
        (let ((rem (engine-list-active-surfaces engine)))
          (setf (engine-focused-surface-id engine)
                (if rem (surface-entry-id (first rem)) +hal-handle-null+))))
      (when (= (engine-highlighted-surface-id engine) sid)
        (setf (engine-highlighted-surface-id engine) +hal-handle-null+))
      (engine-reconfigure-surfaces engine)
      t)))

(defun engine-set-layout-mode (engine mode)
  "Hot-swap ENGINE's active layout hook among :TILED, :MASTER-STACK, and :MONOCLE.
Uses symbol-backed hooks so live (DEFUN ...) redefinitions take effect immediately."
  (ecase mode
    (:tiled
     (setf (engine-layout-mode engine) :tiled)
     (update-guarded-hook (engine-layout-hook engine) 'default-tiled-layout))
    (:master-stack
     (setf (engine-layout-mode engine) :master-stack)
     (update-guarded-hook (engine-layout-hook engine) 'master-stack-layout))
    (:monocle
     (setf (engine-layout-mode engine) :monocle)
     (update-guarded-hook (engine-layout-hook engine) 'monocle-layout)))
  (engine-reconfigure-surfaces engine)
  mode)

(defun engine-set-window-gap (engine gap-px)
  "Update window gap in pixels and immediately reconfigure tiled surfaces."
  (setf (engine-window-gap engine) (float gap-px 1.0f0))
  (engine-reconfigure-surfaces engine)
  gap-px)

(defun engine-set-activity (engine activity)
  "Switch active Genera Activity / workspace and focus its first window if any."
  (unless (member activity (engine-activities engine))
    (setf (engine-activities engine) (append (engine-activities engine) (list activity))))
  (setf (engine-active-activity engine) activity)
  (let ((wins (engine-list-active-surfaces engine)))
    (setf (engine-focused-surface-id engine)
          (if wins (surface-entry-id (first wins)) +hal-handle-null+)))
  (engine-reconfigure-surfaces engine)
  activity)

(defun engine-move-surface-to-activity (engine sid activity)
  "Move window SID to ACTIVITY and reconfigure."
  (let ((entry (%find-surface-entry engine sid)))
    (when entry
      (unless (member activity (engine-activities engine))
        (setf (engine-activities engine) (append (engine-activities engine) (list activity))))
      (setf (surface-entry-activity entry) activity)
      (engine-reconfigure-surfaces engine)
      entry)))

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
;;; Event Processing & Zero-Cons Arena Frame Tick
;;; ---------------------------------------------------------------------------

(defun %register-surface (engine sid w h app-id title)
  (let ((idx (%allocate-surface-slot engine)))
    (when idx
      (let ((entry (the surface-entry (svref (engine-surfaces engine) idx))))
        (setf (surface-entry-id entry) sid
              (surface-entry-kind entry) :foreign
              (surface-entry-texture-id entry) +hal-handle-null+
              (surface-entry-activity entry) (engine-active-activity engine)
              (surface-entry-peer entry) nil
              (surface-entry-width entry) w
              (surface-entry-height entry) h
              (surface-entry-active-p entry) t
              (surface-entry-app-id entry) app-id
              (surface-entry-title entry) title)
        (when (= (engine-focused-surface-id engine) +hal-handle-null+)
          (setf (engine-focused-surface-id engine) sid))
        (engine-reconfigure-surfaces engine)))))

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
             (engine-output-height engine) (event-output-height ev-sap)
             (engine-scene-dirty-p engine) t))
      ((= kind +hal-ev-output-changed+)
       (let ((w (event-output-width ev-sap))
             (h (event-output-height ev-sap)))
         (setf (engine-output-width engine) w
               (engine-output-height engine) h
               (engine-scene-dirty-p engine) t)
         (sb-vm:without-arena
           (engine-reconfigure-surfaces engine)
           (let ((cb (engine-input-callback engine)))
             (when (functionp cb)
               (funcall cb :output-changed w h 0 0))))))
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
               (when (> (length title) 0) (setf (surface-entry-title entry) title))
               (setf (engine-scene-dirty-p engine) t))))))
      ((= kind +hal-ev-surface-unmap+)
       (sb-vm:without-arena
         (engine-unregister-window engine (event-target ev-sap))))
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
