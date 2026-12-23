;;;; Reusable GPU/CPU Retained Shader View Widget (GENERIX.UI:UI-SHADER-VIEW)
;;;;
;;;; Renders any registered glisp / generix.shader program using a 3-tier pipeline:
;;;;   1. Zero-copy Tier 0 wlroots GPU-resident FBO embedded via GPU-SUB-QUAD
;;;;      (0 glReadPixels, 0 CPU swizzle, 0 window SHM upload on animated ticks)
;;;;   2. Standalone surfaceless EGL/GLES (glisp/egl -> libglisp_egl.so) into a
;;;;      retained off-heap RGBA-CANVAS
;;;;   3. Pure-CL CPU fallback (shader-render-to-canvas)
;;;;
;;;; Enforces strict 0 B steady-state idle allocation when paused, honors HiDPI
;;;; u_scale, configurable render-scale & FPS cap, interactive u_mouse drag,
;;;; and revision-matched Fault Guard diagnostics.

(in-package #:generix.ui)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(ui-shader-view
            shader-view-shader
            shader-view-time
            shader-view-playing-p
            shader-view-fps-cap
            shader-view-render-scale
            shader-view-max-width
            shader-view-max-height
            shader-view-prefer-tier0-p
            shader-view-mouse-enabled-p
            shader-view-uniforms
            shader-view-uniform-fn
            shader-view-on-render
            shader-view-canvas
            shader-view-backend
            shader-view-last-render-ms
            shader-view-target-width
            shader-view-target-height
            shader-view-last-error
            shader-view-dirty-p
            shader-view-mark-dirty
            shader-view-step-time
            shader-view-poll
            shader-view-set-mouse
            destroy-shader-view
            blit-bgra-canvas-scaled)))

;;; ---------------------------------------------------------------------------
;;; Zero-Alloc HiDPI-Aware BGRA8888 Canvas Blit
;;; ---------------------------------------------------------------------------

(defun blit-bgra-canvas-scaled (dst-canvas src-canvas rx ry rw rh)
  "Nearest-neighbor blit of premultiplied BGRA8888 SRC-CANVAS into DST-CANVAS at logical rect
(RX, RY, RW, RH), honoring DST-CANVAS's active clip bounds and HiDPI scale with 0 B heap allocation."
  (declare (type fixnum rx ry rw rh)
           (optimize (speed 3) (safety 1)))
  (when (and dst-canvas src-canvas (plusp rw) (plusp rh))
    (when (generix.canvas::%canvas-gpu-dl dst-canvas)
      (return-from blit-bgra-canvas-scaled
        (canvas-blit-bgra-canvas dst-canvas src-canvas rx ry rw rh)))
    (let ((sw (the fixnum (canvas-pixel-width src-canvas)))
          (sh (the fixnum (canvas-pixel-height src-canvas)))
          (sstride (the fixnum (canvas-stride src-canvas)))
          (src-sap (canvas-sap src-canvas))
          (dw (the fixnum (canvas-pixel-width dst-canvas)))
          (dh (the fixnum (canvas-pixel-height dst-canvas)))
          (dstride (the fixnum (canvas-stride dst-canvas)))
          (dst-sap (canvas-sap dst-canvas))
          (sfp (the (unsigned-byte 32) (canvas-scale-fp dst-canvas))))
      (declare (type fixnum sw sh sstride dw dh dstride)
               (type sb-sys:system-area-pointer src-sap dst-sap))
      (when (and (plusp sw) (plusp sh) (plusp dw) (plusp dh))
        (multiple-value-bind (cx0 cy0 cx1 cy1) (generix.canvas::%clip-bounds dst-canvas)
          (declare (type fixnum cx0 cy0 cx1 cy1))
          (let* ((hi-p (> sfp +canvas-scale-fp-one+))
                 (prx (if hi-p (the fixnum (canvas-scale-px rx sfp)) rx))
                 (pry (if hi-p (the fixnum (canvas-scale-px ry sfp)) ry))
                 (prx1 (if hi-p (the fixnum (canvas-scale-px (the fixnum (+ rx rw)) sfp))
                           (the fixnum (+ rx rw))))
                 (pry1 (if hi-p (the fixnum (canvas-scale-px (the fixnum (+ ry rh)) sfp))
                           (the fixnum (+ ry rh))))
                 (prw (the fixnum (- prx1 prx)))
                 (prh (the fixnum (- pry1 pry)))
                 (pcx0 (if hi-p (the fixnum (canvas-scale-px cx0 sfp)) cx0))
                 (pcy0 (if hi-p (the fixnum (canvas-scale-px cy0 sfp)) cy0))
                 (pcx1 (if hi-p (the fixnum (canvas-scale-px cx1 sfp)) cx1))
                 (pcy1 (if hi-p (the fixnum (canvas-scale-px cy1 sfp)) cy1))
                 (x0 (max 0 pcx0 prx))
                 (y0 (max 0 pcy0 pry))
                 (x1 (min dw pcx1 prx1))
                 (y1 (min dh pcy1 pry1)))
            (declare (type fixnum prx pry prx1 pry1 prw prh pcx0 pcy0 pcx1 pcy1 x0 y0 x1 y1))
            (when (and (< x0 x1) (< y0 y1) (plusp prw) (plusp prh))
              (loop for py fixnum from y0 below y1
                    for sy fixnum = (min (the fixnum (1- sh))
                                         (the fixnum (floor (the fixnum (* (the fixnum (- py pry)) sh)) prh)))
                    for srow fixnum = (the fixnum (* sy sstride))
                    for drow fixnum = (the fixnum (* py dstride)) do
                      (loop for px fixnum from x0 below x1
                            for sx fixnum = (min (the fixnum (1- sw))
                                                 (the fixnum (floor (the fixnum (* (the fixnum (- px prx)) sw)) prw)))
                            do (setf (sb-sys:sap-ref-32 dst-sap (the fixnum (+ drow (the fixnum (ash px 2)))))
                                     (sb-sys:sap-ref-32 src-sap (the fixnum (+ srow (the fixnum (ash sx 2)))))))))))))))

;;; ---------------------------------------------------------------------------
;;; Retained UI-SHADER-VIEW Widget Class
;;; ---------------------------------------------------------------------------

(defclass ui-shader-view (ui-node)
  ((shader          :initarg :shader          :initform nil    :accessor shader-view-shader)
   (time            :initarg :time            :initform 0.0f0  :accessor shader-view-time)
   (playing-p       :initarg :playing-p       :initform nil    :accessor shader-view-playing-p)
   (fps-cap         :initarg :fps-cap         :initform 30     :accessor shader-view-fps-cap)
   (render-scale    :initarg :render-scale    :initform 1.0f0  :accessor shader-view-render-scale)
   (max-width       :initarg :max-width       :initform 512    :accessor shader-view-max-width)
   (max-height      :initarg :max-height      :initform 384    :accessor shader-view-max-height)
   (prefer-tier0-p  :initarg :prefer-tier0-p  :initform t      :accessor shader-view-prefer-tier0-p)
   (mouse-enabled-p :initarg :mouse-enabled-p :initform t      :accessor shader-view-mouse-enabled-p)
   (uniforms        :initarg :uniforms        :initform nil    :accessor shader-view-uniforms)
   (uniform-fn      :initarg :uniform-fn      :initform nil    :accessor shader-view-uniform-fn)
   (on-render       :initarg :on-render       :initform nil    :accessor shader-view-on-render)
   ;; Retained rendering state
   (canvas          :initform nil   :accessor shader-view-canvas)
   (dirty-p         :initform t     :accessor shader-view-dirty-p)
   (backend         :initform :cpu  :accessor shader-view-backend)
   (last-render-ms  :initform 0.0f0 :accessor shader-view-last-render-ms)
   (target-width    :initform 0     :accessor shader-view-target-width)
   (target-height   :initform 0     :accessor shader-view-target-height)
   (last-error      :initform nil   :accessor shader-view-last-error)
   ;; Cached GPU handles & revision tracking
   (egl-prog-id     :initform 0     :accessor %sv-egl-prog-id)
   (egl-name        :initform nil   :accessor %sv-egl-name)
   (egl-rev         :initform -1    :accessor %sv-egl-rev)
   (egl-prec        :initform nil   :accessor %sv-egl-prec)
   (egl-target-id   :initform 0     :accessor %sv-egl-target-id)
   (egl-target-w    :initform 0     :accessor %sv-egl-target-w)
   (egl-target-h    :initform 0     :accessor %sv-egl-target-h)
   (egl-pbo-prog    :initform 0     :accessor %sv-egl-pbo-prog)
   (tier0-engine    :initform nil   :accessor %sv-tier0-engine)
   (tier0-entry     :initform nil   :accessor %sv-tier0-entry)
   (tier0-prog-id   :initform 0     :accessor %sv-tier0-prog-id)
   (tier0-name      :initform nil   :accessor %sv-tier0-name)
   (tier0-rev       :initform -1    :accessor %sv-tier0-rev)
   (tier0-prec      :initform nil   :accessor %sv-tier0-prec)
   (tier0-target-id :initform 0     :accessor %sv-tier0-target-id)
   (tier0-target-w  :initform 0     :accessor %sv-tier0-target-w)
   (tier0-target-h  :initform 0     :accessor %sv-tier0-target-h)
   (tier0-scale     :initform 1.0f0 :accessor %sv-tier0-scale)
   (rendered-name   :initform nil   :accessor %sv-rendered-name)
   (rendered-rev    :initform -1    :accessor %sv-rendered-rev)
   (last-theme-gen  :initform -1    :accessor %sv-last-theme-gen)
   (last-scale-fp   :initform 65536 :accessor %sv-last-scale-fp)
   (last-tick       :initform 0     :accessor %sv-last-tick)
   ;; Pre-allocated u_mouse vec4 (0 B allocation during drag/hover)
   (mouse-vec       :initform (make-array 4 :element-type 'single-float :initial-element 0.0f0)
                    :reader %sv-mouse-vec)
   (dragging-p      :initform nil   :accessor %sv-dragging-p))
  (:default-initargs :min-w 120 :min-h 90 :weight 1 :focusable-p nil)
  (:documentation "Reusable retained shader surface widget rendering via Tier 0 zero-copy GPU sub-quads,
standalone glisp/egl, or pure-CL CPU fallback with 0 B steady-state idle cost."))

(dolist (pair '((shader-view-shader          . "Return or set the shader keyword or SHADER-PROGRAM rendered by UI-SHADER-VIEW.")
                (shader-view-time            . "Return or set the current u_time (seconds) of UI-SHADER-VIEW.")
                (shader-view-playing-p       . "Return or set whether UI-SHADER-VIEW advances time during SHADER-VIEW-POLL.")
                (shader-view-fps-cap         . "Return or set the animation frame rate ceiling (Hz) of UI-SHADER-VIEW.")
                (shader-view-render-scale    . "Return or set the render resolution multiplier (0.25..1.0) of UI-SHADER-VIEW.")
                (shader-view-max-width       . "Return or set the software/EGL readback width cap in physical pixels.")
                (shader-view-max-height      . "Return or set the software/EGL readback height cap in physical pixels.")
                (shader-view-prefer-tier0-p  . "Return or set whether UI-SHADER-VIEW uses zero-copy Tier 0 GPU sub-quads when available.")
                (shader-view-mouse-enabled-p . "Return or set whether pointer drags update u_mouse on UI-SHADER-VIEW.")
                (shader-view-uniforms        . "Return or set the alist of (:U-NAME . VALUE) uniform overrides for UI-SHADER-VIEW.")
                (shader-view-uniform-fn      . "Return or set an optional callback (FN VIEW PROG THEME) returning (VALUES CPU-ALIST GPU-LIST).")
                (shader-view-on-render       . "Return or set an optional post-render callback (FN VIEW PROG BACKEND ERR).")
                (shader-view-canvas          . "Return the off-heap RGBA-CANVAS holding the rendered frame (or NIL in zero-copy Tier 0 mode).")
                (shader-view-backend         . "Return the active rendering backend keyword (:TIER0-GPU, :GLES3, :GLES2, or :CPU).")
                (shader-view-last-render-ms  . "Return the wall-clock render time in milliseconds of the most recent frame.")
                (shader-view-target-width    . "Return the rendered target width in pixels of the most recent frame.")
                (shader-view-target-height   . "Return the rendered target height in pixels of the most recent frame.")
                (shader-view-last-error      . "Return the latest GPU compilation/render diagnostic string, or NIL when healthy.")
                (shader-view-dirty-p         . "Return or set whether UI-SHADER-VIEW needs a fresh shader render.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

;;; ---------------------------------------------------------------------------
;;; Precision, Resolution & Uniform Helpers
;;; ---------------------------------------------------------------------------

(defun %sv-resolve-shader (spec)
  (cond
    ((typep spec 'gx.shader:shader-program) spec)
    (spec (gx.shader:find-shader spec))
    (t nil)))

(defun %sv-resolve-precision (glsl-ver)
  (let* ((pref (and (find-setting :shader-precision) (setting-value :shader-precision))))
    (case pref
      (:mediump :mediump)
      (:highp   :highp)
      (otherwise (if (or (eq glsl-ver :es100) #+arm64 t #-arm64 nil)
                     :mediump :highp)))))

(defun %sv-clamped-render-scale (node)
  (let ((rs (shader-view-render-scale node)))
    (cond
      ((typep rs 'single-float) (if (< rs 0.25f0) 0.25f0 (if (> rs 1.0f0) 1.0f0 rs)))
      ((realp rs) (max 0.25f0 (min 1.0f0 (float rs 1.0f0))))
      (t 1.0f0))))

(defun %sv-target-dims (node iw ih scale-fp &key cap-p)
  "Compute physical target buffer dimensions (TW, TH) for logical (IW, IH) and SCALE-FP."
  (let* ((hi-p (> scale-fp +canvas-scale-fp-one+))
         (rscale (%sv-clamped-render-scale node))
         (raw-pw (max 16 (if hi-p (canvas-scale-px iw scale-fp) iw)))
         (raw-ph (max 16 (if hi-p (canvas-scale-px ih scale-fp) ih)))
         (pw (max 16 (round (* raw-pw rscale))))
         (ph (max 16 (round (* raw-ph rscale)))))
    (if (and cap-p (plusp (shader-view-max-width node)) (plusp (shader-view-max-height node))
             (or (> pw (shader-view-max-width node)) (> ph (shader-view-max-height node))))
        (let* ((mw (shader-view-max-width node))
               (mh (shader-view-max-height node))
               (ratio (min (/ (float mw 1.0f0) (float pw 1.0f0))
                           (/ (float mh 1.0f0) (float ph 1.0f0)))))
          (values (max 16 (round (* pw ratio)))
                  (max 16 (round (* ph ratio)))))
        (values pw ph))))

(defun %sv-build-uniforms (node prog theme)
  "Resolve (VALUES CPU-ALIST GPU-LIST) for NODE and PROG, including u_mouse when enabled."
  (multiple-value-bind (cpu-alist gpu-list)
      (if (shader-view-uniform-fn node)
          (funcall (shader-view-uniform-fn node) node prog theme)
          (let* ((surface (if (eq (gx.shader:shader-kind prog) :finish) :chrome :backdrop))
                 (theme-alist (gx.shader:shader-theme-uniforms theme :surface surface))
                 (overrides (shader-view-uniforms node))
                 (c-out nil)
                 (g-out nil))
            (dolist (spec (gx.shader:shader-uniform-specs prog))
              (let* ((uname (gx.shader:shader-uniform-name spec))
                     (gname (gx.shader:shader-uniform-glsl-name spec))
                     (utype (gx.shader:shader-uniform-type spec))
                     (ov (assoc uname overrides :test #'eq))
                     (tp (assoc uname theme-alist :test #'eq))
                     (val (cond (ov (cdr ov))
                                (tp (cdr tp))
                                (t (gx.shader:shader-uniform-default spec)))))
                (push (cons uname val) c-out)
                (push (list gname utype val) g-out)))
            (values (nreverse c-out) (nreverse g-out))))
    (if (shader-view-mouse-enabled-p node)
        (let ((mv (%sv-mouse-vec node)))
          (values (cons (cons :u-mouse mv) cpu-alist)
                  (cons (list "u_mouse" :vec4 mv) gpu-list)))
        (values cpu-alist gpu-list))))

;;; ---------------------------------------------------------------------------
;;; Lifecycle & Resource Management
;;; ---------------------------------------------------------------------------

(defun %sv-release-tier0 (node)
  (let* ((eng (%sv-tier0-engine node))
         (be (and eng (engine-backend eng)))
         (entry (%sv-tier0-entry node)))
    (when entry
      (surface-entry-remove-gpu-quad entry node)
      (setf (%sv-tier0-entry node) nil))
    (when (and be (integerp (%sv-tier0-target-id node)) (plusp (%sv-tier0-target-id node)))
      (ignore-errors (backend-destroy-texture be (%sv-tier0-target-id node))))
    (when (and be (integerp (%sv-tier0-prog-id node)) (plusp (%sv-tier0-prog-id node)))
      (ignore-errors (gx.shader-hal:hal-shader-destroy be (%sv-tier0-prog-id node))))
    (setf (%sv-tier0-target-id node) 0
          (%sv-tier0-target-w node) 0
          (%sv-tier0-target-h node) 0
          (%sv-tier0-prog-id node) 0
          (%sv-tier0-name node) nil
          (%sv-tier0-rev node) -1
          (%sv-tier0-prec node) nil
          (%sv-tier0-engine node) nil)))

(defun %sv-release-egl-target (node)
  (let ((tid (%sv-egl-target-id node)))
    (when (and (integerp tid) (plusp tid))
      (ignore-errors (gx.shader-hal:egl-shader-target-destroy tid))))
  (setf (%sv-egl-target-id node) 0
        (%sv-egl-target-w node) 0
        (%sv-egl-target-h node) 0
        (%sv-egl-pbo-prog node) 0))

(defun destroy-shader-view (node)
  "Release all Tier 0 GPU targets/programs, standalone EGL targets/programs, embedded
GPU sub-quads, and off-heap RGBA-CANVAS owned by UI-SHADER-VIEW NODE."
  (when node
    (%sv-release-tier0 node)
    (%sv-release-egl-target node)
    (let ((c (shader-view-canvas node)))
      (when c
        (ignore-errors (destroy-rgba-canvas c))
        (setf (shader-view-canvas node) nil)))
    (let ((pid (%sv-egl-prog-id node)))
      (when (and (integerp pid) (plusp pid))
        (ignore-errors (gx.shader-hal:egl-shader-destroy-program pid))
        (setf (%sv-egl-prog-id node) 0)))
    (setf (%sv-egl-name node) nil
          (%sv-egl-rev node) -1
          (%sv-egl-prec node) nil
          (%sv-rendered-name node) nil
          (%sv-rendered-rev node) -1
          (shader-view-dirty-p node) t))
  (values))

(defun shader-view-mark-dirty (node)
  "Mark UI-SHADER-VIEW NODE dirty and request a repaint (or zero-copy Tier 0 redraw)."
  (when node
    (setf (shader-view-dirty-p node) t)
    (ui-invalidate node))
  node)

(defun shader-view-step-time (node &optional (delta 0.25f0))
  "Advance UI-SHADER-VIEW NODE's u_time by DELTA seconds and mark dirty."
  (when node
    (incf (shader-view-time node) (float delta 1.0f0))
    (shader-view-mark-dirty node)
    (shader-view-time node)))

(defun shader-view-set-mouse (node mx my &optional (cx nil cx-p) (cy nil cy-p))
  "Update UI-SHADER-VIEW NODE's pre-allocated u_mouse vec4 in normalized [0, 1] UV coordinates (0 B GC)."
  (when node
    (let ((mv (%sv-mouse-vec node)))
      (setf (aref mv 0) (float mx 1.0f0)
            (aref mv 1) (float my 1.0f0))
      (when cx-p (setf (aref mv 2) (float cx 1.0f0)))
      (when cy-p (setf (aref mv 3) (float cy 1.0f0)))))
  node)

;;; ---------------------------------------------------------------------------
;;; GPU Program Compilation & 3-Tier Frame Rendering
;;; ---------------------------------------------------------------------------

(defun %sv-ensure-tier0-program (node backend prog)
  (let* ((name (gx.shader:shader-name prog))
         (rev (gx.shader:shader-revision prog))
         (ver (or (gx.shader-hal:hal-shader-glsl-version backend) :es300))
         (prec (%sv-resolve-precision ver))
         (old-id (%sv-tier0-prog-id node)))
    (if (and (eq name (%sv-tier0-name node))
             (= rev (%sv-tier0-rev node))
             (eq prec (%sv-tier0-prec node))
             (integerp old-id) (plusp old-id))
        (values old-id nil)
        (let ((glsl (handler-case
                        (gx.shader:shader-glsl-for prog :version ver :precision prec :premultiply t)
                      (error (e) (return-from %sv-ensure-tier0-program (values nil (princ-to-string e)))))))
          (multiple-value-bind (new-id err) (gx.shader-hal:hal-shader-compile backend glsl)
            (cond
              ((and new-id (plusp new-id))
               (when (and (integerp old-id) (plusp old-id))
                 (ignore-errors (gx.shader-hal:hal-shader-destroy backend old-id)))
               (setf (%sv-tier0-prog-id node) new-id
                     (%sv-tier0-name node) name
                     (%sv-tier0-rev node) rev
                     (%sv-tier0-prec node) prec)
               (values new-id nil))
              (t
               (values nil (or err "Tier 0 GPU shader compilation failed")))))))))

(defun %sv-ensure-egl-program (node prog)
  (let* ((name (gx.shader:shader-name prog))
         (rev (gx.shader:shader-revision prog))
         (ver (or (gx.shader-hal:egl-shader-glsl-version) :es300))
         (prec (%sv-resolve-precision ver))
         (old-id (%sv-egl-prog-id node)))
    (if (and (eq name (%sv-egl-name node))
             (= rev (%sv-egl-rev node))
             (eq prec (%sv-egl-prec node))
             (integerp old-id) (plusp old-id))
        (values old-id nil)
        (let ((glsl (handler-case
                        (gx.shader:shader-glsl-for prog :version ver :precision prec :premultiply t)
                      (error (e) (return-from %sv-ensure-egl-program (values nil (princ-to-string e)))))))
          (multiple-value-bind (new-id err) (gx.shader-hal:egl-shader-compile glsl)
            (cond
              ((and new-id (plusp new-id))
               (when (and (integerp old-id) (plusp old-id))
                 (ignore-errors (gx.shader-hal:egl-shader-destroy-program old-id)))
               (setf (%sv-egl-prog-id node) new-id
                     (%sv-egl-name node) name
                     (%sv-egl-rev node) rev
                     (%sv-egl-prec node) prec)
               (values new-id nil))
              (t
               (values nil (or err "GLES3 compilation failed")))))))))

(defun %sv-render-tier0-now (node eng entry prog ix iy iw ih scale-fp theme)
  "Attempt zero-copy Tier 0 GPU-resident FBO render for NODE. Returns (VALUES OK-P ERR)."
  (let ((backend (and eng (engine-backend eng))))
    (unless (and (shader-view-prefer-tier0-p node)
                 backend
                 entry
                 (gx.shader-hal:hal-shader-supported-p backend))
      (return-from %sv-render-tier0-now (values nil nil)))
    (multiple-value-bind (pid err) (%sv-ensure-tier0-program node backend prog)
      (when err
        (return-from %sv-render-tier0-now (values nil err)))
      (multiple-value-bind (tw th) (%sv-target-dims node iw ih scale-fp :cap-p nil)
        (when (or (zerop (%sv-tier0-target-id node))
                  (/= (%sv-tier0-target-w node) tw)
                  (/= (%sv-tier0-target-h node) th)
                  (not (eq (%sv-tier0-engine node) eng)))
          (when (and (%sv-tier0-engine node)
                     (plusp (%sv-tier0-target-id node)))
            (ignore-errors (backend-destroy-texture (engine-backend (%sv-tier0-engine node))
                                                    (%sv-tier0-target-id node))))
          (let ((tid (gx.shader-hal:hal-shader-target-create backend tw th)))
            (unless (and tid (plusp tid))
              (setf (%sv-tier0-target-id node) 0)
              (return-from %sv-render-tier0-now (values nil "Tier 0 GPU target allocation failed")))
            (setf (%sv-tier0-target-id node) tid
                  (%sv-tier0-target-w node) tw
                  (%sv-tier0-target-h node) th
                  (%sv-tier0-engine node) eng)))
        (let* ((phys-scale (/ (float (max +canvas-scale-fp-one+ scale-fp) 1.0f0) 65536.0f0))
               (eff-scale (* phys-scale (%sv-clamped-render-scale node)))
               (t0 (get-internal-real-time)))
          (multiple-value-bind (cpu-alist gpu-list) (%sv-build-uniforms node prog theme)
            (declare (ignore cpu-alist))
            (if (gx.shader-hal:hal-shader-render backend pid (%sv-tier0-target-id node)
                                                 (shader-view-time node) eff-scale gpu-list)
                (let ((ms (float (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                                (float internal-time-units-per-second 1.0d0)))
                                 1.0f0)))
                  (setf (%sv-tier0-entry node) entry
                        (%sv-tier0-scale node) eff-scale
                        (shader-view-backend node) :tier0-gpu
                        (shader-view-target-width node) tw
                        (shader-view-target-height node) th
                        (shader-view-last-render-ms node) ms
                        (shader-view-last-error node) nil
                        (%sv-rendered-name node) (gx.shader:shader-name prog)
                        (%sv-rendered-rev node) (gx.shader:shader-revision prog)
                        (shader-view-dirty-p node) nil
                        (%sv-last-theme-gen node) (theme-generation)
                        (%sv-last-scale-fp node) scale-fp)
                  ;; Release stale CPU preview canvas & EGL target when promoted to Tier 0 zero-copy
                  (%sv-release-egl-target node)
                  (when (shader-view-canvas node)
                    (ignore-errors (destroy-rgba-canvas (shader-view-canvas node)))
                    (setf (shader-view-canvas node) nil))
                  (surface-entry-upsert-gpu-quad entry node (%sv-tier0-target-id node)
                                                 ix iy iw ih :visible-p t)
                  (values t nil))
                (values nil "Tier 0 GPU shader render failed"))))))))

(defun %sv-render-canvas-now (node prog iw ih scale-fp theme &optional tier0-err)
  "Render PROG into NODE's off-heap RGBA-CANVAS via glisp/egl or CPU fallback."
  (when (%sv-tier0-entry node)
    (surface-entry-remove-gpu-quad (%sv-tier0-entry node) node)
    (setf (%sv-tier0-entry node) nil))
  (multiple-value-bind (tw th) (%sv-target-dims node iw ih scale-fp :cap-p t)
    (let ((cur (shader-view-canvas node)))
      (unless (and cur
                   (= (canvas-pixel-width cur) tw)
                   (= (canvas-pixel-height cur) th))
        (when cur (ignore-errors (destroy-rgba-canvas cur)))
        (setf cur (make-rgba-canvas tw th)
              (shader-view-canvas node) cur))
      (let* ((phys-scale (/ (float (max +canvas-scale-fp-one+ scale-fp) 1.0f0) 65536.0f0))
             (eff-scale (* phys-scale (%sv-clamped-render-scale node)))
             (time (shader-view-time node))
             (gl-err tier0-err)
             (new-backend :cpu)
             (t0 (get-internal-real-time)))
        (multiple-value-bind (cpu-alist gpu-list) (%sv-build-uniforms node prog theme)
          (when (gx.shader-hal:egl-shader-available-p)
            (multiple-value-bind (pid err) (%sv-ensure-egl-program node prog)
              (cond
                (err (setf gl-err err))
                ((shader-view-playing-p node)
                 ;; Animated playback: persistent offscreen FBO + batched async PBO readback
                 (let ((ok nil))
                   (gx.shader-hal:with-egl-shader-batch ()
                     (when (or (zerop (%sv-egl-target-id node))
                               (/= (%sv-egl-target-w node) tw)
                               (/= (%sv-egl-target-h node) th))
                       (%sv-release-egl-target node)
                       (let ((tid (gx.shader-hal:egl-shader-target-create tw th :filter :linear)))
                         (when (and (integerp tid) (plusp tid))
                           (setf (%sv-egl-target-id node) tid
                                 (%sv-egl-target-w node) tw
                                 (%sv-egl-target-h node) th
                                 (%sv-egl-pbo-prog node) 0))))
                     (let ((tid (%sv-egl-target-id node)))
                       (when (and (integerp tid) (plusp tid)
                                  (gx.shader-hal:egl-shader-render-to-target
                                   pid tid time eff-scale gpu-list))
                         (let ((pbo-st (gx.shader-hal:egl-shader-readback-async-to-canvas tid cur)))
                           (cond
                             ((and (eq pbo-st :ready) (= (%sv-egl-pbo-prog node) pid))
                              (setf ok t))
                             ((or (eq pbo-st :primed) (eq pbo-st :ready))
                              ;; Program switched or first frame: sync-fill frame 0 so it's immediately exact
                              (setf (%sv-egl-pbo-prog node) pid
                                    ok (gx.shader-hal:egl-shader-readback-to-canvas tid cur)))
                             (t
                              ;; Driver lacks PBO async readback: fall back to sync readback cleanly
                              (setf (%sv-egl-pbo-prog node) 0
                                    ok (gx.shader-hal:egl-shader-readback-to-canvas tid cur))))))))
                   (if ok
                       (setf new-backend (if (gx.shader-hal:egl-shader-gles3-p) :gles3 :gles2)
                             gl-err nil)
                       (setf gl-err "GLES3 preview rendering failed"))))
                ((gx.shader-hal:egl-shader-render-to-canvas pid cur time eff-scale gpu-list)
                 (setf (%sv-egl-pbo-prog node) 0
                       new-backend (if (gx.shader-hal:egl-shader-gles3-p) :gles3 :gles2)
                       gl-err nil))
                (t (setf gl-err "GLES3 preview rendering failed")))))
          (when (eq new-backend :cpu)
            (let ((ds (if (gx.shader:shader-simd-p prog)
                          (if (> tw 1280) 2 1)
                          (if (> tw 320) 2 1))))
              (gx.shader:shader-render-to-canvas prog cur
                                                 :time time
                                                 :uniforms cpu-alist
                                                 :downsample ds))))
        (let ((ms (float (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                        (float internal-time-units-per-second 1.0d0)))
                         1.0f0)))
          (setf (shader-view-backend node) new-backend
                (shader-view-target-width node) tw
                (shader-view-target-height node) th
                (shader-view-last-render-ms node) ms
                (shader-view-last-error node) gl-err
                (%sv-rendered-name node) (gx.shader:shader-name prog)
                (%sv-rendered-rev node) (gx.shader:shader-revision prog)
                (shader-view-dirty-p node) nil
                (%sv-last-theme-gen node) (theme-generation)
                (%sv-last-scale-fp node) scale-fp))))))

(defun %sv-current-p (node prog)
  (and prog
       (eq (gx.shader:shader-name prog) (%sv-rendered-name node))
       (= (gx.shader:shader-revision prog) (%sv-rendered-rev node))))

;;; ---------------------------------------------------------------------------
;;; Retained Widget Methods (Measure, Render, Pointer u_mouse, Zero-Alloc Poll)
;;; ---------------------------------------------------------------------------

(defmethod ui-measure ((node ui-shader-view) w h)
  (declare (ignore w h))
  (values (max 120 (ui-min-w node)) (max 90 (ui-min-h node))))

(defmethod ui-render ((node ui-shader-view) c theme root)
  (let* ((x (ui-draw-x node root))
         (y (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (ix (+ x 2))
         (iy (+ y 2))
         (iw (max 0 (- w 4)))
         (ih (max 0 (- h 4))))
    (if (litho-theme-p theme)
        (progn
          (canvas-fill-rect c x y w h (theme-well-base theme))
          (when (and (> w 1) (> h 1))
            (canvas-stroke-rect c x y w h 1 (theme-hairline theme))))
        (let ((r (theme-chrome-ramp theme)))
          (paint-bevel c x y w h (theme-well-base theme)
                       (bevel-ramp-hi r) (bevel-ramp-lo r)
                       :bevel 2 :sunken-p t)))
    (when (and (plusp iw) (plusp ih))
      (let* ((prog (%sv-resolve-shader (shader-view-shader node)))
             (sfp (canvas-scale-fp c))
             (win (root-window root))
             (entry (and win (window-entry win)))
             (eng *render-engine*))
        (when prog
          (let* ((tier0-avail (and (shader-view-prefer-tier0-p node)
                                   eng entry
                                   (gx.shader-hal:hal-shader-supported-p (engine-backend eng))))
                 (cur (shader-view-canvas node)))
            (multiple-value-bind (tw th)
                (%sv-target-dims node iw ih sfp :cap-p (not tier0-avail))
              (let ((need-render
                      (or (shader-view-dirty-p node)
                          (/= (%sv-last-theme-gen node) (theme-generation))
                          (/= (%sv-last-scale-fp node) sfp)
                          (not (%sv-current-p node prog))
                          (if tier0-avail
                              (or (not (eq (shader-view-backend node) :tier0-gpu))
                                  (zerop (%sv-tier0-target-id node))
                                  (/= (%sv-tier0-target-w node) tw)
                                  (/= (%sv-tier0-target-h node) th))
                              (or (null cur)
                                  (/= (canvas-pixel-width cur) tw)
                                  (/= (canvas-pixel-height cur) th))))))
                (when need-render
                  (multiple-value-bind (t0-ok t0-err)
                      (%sv-render-tier0-now node eng entry prog ix iy iw ih sfp theme)
                    (unless t0-ok
                      (%sv-render-canvas-now node prog iw ih sfp theme t0-err)))
                  (when (shader-view-on-render node)
                    (funcall (shader-view-on-render node)
                             node prog (shader-view-backend node) (shader-view-last-error node))))
                ;; Keep Tier 0 quad geometry synced on layout/scroll without re-rendering
                (when (and (eq (shader-view-backend node) :tier0-gpu)
                           entry
                           (plusp (%sv-tier0-target-id node)))
                  (surface-entry-upsert-gpu-quad entry node (%sv-tier0-target-id node)
                                                 ix iy iw ih :visible-p t))
                ;; On EGL/CPU paths, blit cached off-heap canvas with 0 B allocation
                (when (and (not (eq (shader-view-backend node) :tier0-gpu))
                           (shader-view-canvas node))
                  (with-widget-clip (c ix iy iw ih)
                    (blit-bgra-canvas-scaled c (shader-view-canvas node) ix iy iw ih)))))))))))

(defmethod ui-handle-pointer ((node ui-shader-view) phase x y button mods)
  (declare (ignore mods))
  (unless (shader-view-mouse-enabled-p node)
    (return-from ui-handle-pointer nil))
  (let* ((ix (+ (ui-x node) 2))
         (iy (+ (ui-y node) 2))
         (iw (max 1 (- (ui-w node) 4)))
         (ih (max 1 (- (ui-h node) 4)))
         (u (max 0.0f0 (min 1.0f0 (/ (float (- x ix) 1.0f0) (float iw 1.0f0)))))
         (v (max 0.0f0 (min 1.0f0 (/ (float (- y iy) 1.0f0) (float ih 1.0f0)))))
         (mv (%sv-mouse-vec node)))
    (case phase
      (:press
       (when (= button 272)
         (setf (%sv-dragging-p node) t
               (aref mv 0) u (aref mv 1) v (aref mv 2) u (aref mv 3) v)
         (shader-view-mark-dirty node)
         (values t node)))
      (:motion
       (when (%sv-dragging-p node)
         (setf (aref mv 0) u (aref mv 1) v)
         (shader-view-mark-dirty node)
         t))
      ((:release :cancel)
       (when (%sv-dragging-p node)
         (setf (%sv-dragging-p node) nil
               (aref mv 2) (- (abs (aref mv 2)))
               (aref mv 3) (- (abs (aref mv 3))))
         (shader-view-mark-dirty node)
         t))
      (otherwise nil))))

(defun shader-view-poll (node)
  "Advance UI-SHADER-VIEW NODE at its FPS-CAP when SHADER-VIEW-PLAYING-P is true.
Strictly 0 B allocated when paused (default). When backed by a Tier 0 GPU sub-quad,
renders directly into the GPU FBO and marks the compositor dirty with 0 window SHM uploads."
  (when (and node (shader-view-playing-p node))
    (let* ((now (get-internal-real-time))
           (last (%sv-last-tick node))
           (fps (max 1 (min 120 (the fixnum (shader-view-fps-cap node)))))
           (step (max 1 (floor internal-time-units-per-second fps)))
           (dt-ticks (if (zerop last) step (- now last))))
      (when (>= dt-ticks step)
        (setf (%sv-last-tick node) now)
        (incf (shader-view-time node)
              (min 0.25f0 (/ (float dt-ticks 1.0f0)
                             (float internal-time-units-per-second 1.0f0))))
        (let* ((eng (%sv-tier0-engine node))
               (entry (%sv-tier0-entry node))
               (prog (%sv-resolve-shader (shader-view-shader node)))
               (root (ui-root-of node)))
          (cond
            ;; Fast path: zero-copy Tier 0 GPU FBO update without touching the window canvas!
            ((and (eq (shader-view-backend node) :tier0-gpu)
                  eng entry prog root
                  (eligible-p node root)
                  (plusp (%sv-tier0-prog-id node))
                  (plusp (%sv-tier0-target-id node))
                  (gx.shader-hal:hal-shader-supported-p (engine-backend eng)))
             (let ((t0 (get-internal-real-time)))
               (multiple-value-bind (cpu-alist gpu-list)
                   (%sv-build-uniforms node prog (active-theme))
                 (declare (ignore cpu-alist))
                 (if (gx.shader-hal:hal-shader-render (engine-backend eng)
                                                      (%sv-tier0-prog-id node)
                                                      (%sv-tier0-target-id node)
                                                      (shader-view-time node)
                                                      (%sv-tier0-scale node)
                                                      gpu-list)
                     (progn
                       (setf (shader-view-last-render-ms node)
                             (float (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                                   (float internal-time-units-per-second 1.0d0)))
                                    1.0f0))
                       (when (shader-view-on-render node)
                         (funcall (shader-view-on-render node)
                                  node prog :tier0-gpu nil))
                       (engine-mark-dirty eng))
                     (shader-view-mark-dirty node)))))
            (t
             (shader-view-mark-dirty node))))
        t))))
