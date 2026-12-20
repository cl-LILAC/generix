;;;; Generix GPU Shader HAL & glisp/egl Runtime Bridge
;;;;
;;;; Provides two clean execution paths for compiled GLSL ES shaders:
;;;;   1. Tier 0 zero-copy GPU-resident FBOs inside libhal_wlroots.so (GLES2/3-gated),
;;;;      dynamically probed so older libhal_wlroots.so images never fail on reload.
;;;;   2. Standalone headless surfaceless EGL/GLES offscreen rendering backed by
;;;;      cl-LILAC/glisp (glisp/egl -> build/libglisp_egl.so), safe under
;;;;      libhal_mock.so, headless Mesa containers, and live sessions.

(defpackage #:generix.shader-hal
  (:nicknames #:gx.shader-hal)
  (:use #:cl)
  (:export
   ;; Tier 0 wlroots GPU-resident shader pipeline
   #:hal-shader-supported-p
   #:hal-shader-gles-version
   #:hal-shader-glsl-version
   #:hal-shader-compile
   #:hal-shader-destroy
   #:hal-shader-target-create
   #:hal-shader-render
   ;; Standalone headless surfaceless EGL/GLES shim (backed by glisp/egl)
   #:egl-shader-available-p
   #:egl-shader-renderer-info
   #:egl-shader-gles3-p
   #:egl-shader-glsl-version
   #:egl-shader-compile
   #:egl-shader-destroy-program
   #:egl-shader-create-texture
   #:egl-shader-update-canvas
   #:egl-shader-set-texture-filter
   #:egl-shader-upload-canvas
   #:egl-shader-destroy-texture
   #:egl-shader-target-create
   #:egl-shader-target-destroy
   #:egl-shader-target-texture
   #:egl-shader-render-to-target
   #:egl-shader-readback-to-canvas
   #:egl-shader-render-to-canvas
   #:egl-shader-shutdown
   ;; Uniform marshaling helper
   #:shader-uniform-value))

(in-package #:generix.shader-hal)

;;; ---------------------------------------------------------------------------
;;; ABI Constants (must match c/hal.h hal_shader_uniform_t)
;;; ---------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +hal-uniform-float+ 1)
  (defconstant +hal-uniform-int+   2)
  (defconstant +hal-uniform-vec2+  3)
  (defconstant +hal-uniform-vec3+  4)
  (defconstant +hal-uniform-vec4+  5)
  (defconstant +hal-uniform-tex+   6)
  (defconstant +hal-uniform-bool+  7)
  (defconstant +hal-uniform-ivec2+ 8)
  (defconstant +hal-uniform-ivec3+ 9)
  (defconstant +hal-uniform-ivec4+ 10)

  (defconstant +uniform-struct-size+ 32)
  (defconstant +max-shader-uniforms+ 64)
  (defconstant +err-scratch-cap+     4096))

;;; ---------------------------------------------------------------------------
;;; Compile-Time-Typed Dynamic Foreign Call Macro (0-dispatch overhead)
;;; ---------------------------------------------------------------------------

(defmacro %foreign-call (addr-form result-type &rest typed-args)
  "Invoke the C function at integer address ADDR-FORM with compile-time-known
SB-ALIEN signature."
  `(sb-alien:alien-funcall
    (sb-alien:sap-alien (sb-sys:int-sap ,addr-form)
                        (function ,result-type ,@(mapcar #'first typed-args)))
    ,@(mapcar #'second typed-args)))

(defun %lookup-foreign-sym (name)
  (or (sb-sys:find-dynamic-foreign-symbol-address name)
      (sb-sys:find-foreign-symbol-address name)))

;;; ---------------------------------------------------------------------------
;;; Reusable Foreign Scratch Buffers & Uniform Packing (0 B steady-state)
;;; ---------------------------------------------------------------------------

(defvar *shader-ffi-lock* (sb-thread:make-mutex :name "Generix Shader FFI")
  "Serializes foreign scratch buffers for Tier 0 HAL shader FFI calls.")

(defvar *uniform-scratch-alien* nil)
(defvar *uniform-scratch-sap* (sb-sys:int-sap 0))
(defvar *err-scratch-alien* nil)
(defvar *err-scratch-sap* (sb-sys:int-sap 0))

(defvar *uniform-name-cache* (make-hash-table :test #'equal :synchronized t)
  "Maps uniform GLSL name strings to permanently allocated NUL-terminated C-string SAPs.")
(defvar *uniform-name-aliens* nil
  "Retains alien allocations backing *UNIFORM-NAME-CACHE*.")

(defun %ensure-scratch-buffers ()
  (when (null *uniform-scratch-alien*)
    (let ((u (sb-alien:make-alien (sb-alien:unsigned 8)
                                  (* +max-shader-uniforms+ +uniform-struct-size+)))
          (e (sb-alien:make-alien (sb-alien:unsigned 8) +err-scratch-cap+)))
      (setf *uniform-scratch-alien* u
            *uniform-scratch-sap* (sb-alien:alien-sap u)
            *err-scratch-alien* e
            *err-scratch-sap* (sb-alien:alien-sap e))))
  *uniform-scratch-sap*)

(defun %read-c-string-from-sap (sap max-len)
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum max-len))
  (let ((len 0))
    (declare (type fixnum len))
    (loop while (and (< len max-len)
                     (/= 0 (sb-sys:sap-ref-8 sap len)))
          do (incf len))
    (if (zerop len)
        ""
        (let ((octets (make-array len :element-type '(unsigned-byte 8))))
          (sb-kernel:copy-ub8-from-system-area sap 0 octets 0 len)
          (sb-ext:octets-to-string octets :external-format :utf-8)))))

(defun %uniform-kind-code (kind)
  (ecase kind
    (:float            +hal-uniform-float+)
    (:int              +hal-uniform-int+)
    (:bool             +hal-uniform-bool+)
    (:vec2             +hal-uniform-vec2+)
    (:vec3             +hal-uniform-vec3+)
    (:vec4             +hal-uniform-vec4+)
    (:ivec2            +hal-uniform-ivec2+)
    (:ivec3            +hal-uniform-ivec3+)
    (:ivec4            +hal-uniform-ivec4+)
    ((:sampler2d :tex) +hal-uniform-tex+)))

(defun %normalize-uniform-name (name)
  (etypecase name
    (string name)
    (symbol (glisp:shader-glsl-identifier name :avoid-reserved nil))))

(defun %uniform-name-sap (name)
  (let ((key (%normalize-uniform-name name)))
    (or (gethash key *uniform-name-cache*)
        (sb-thread:with-recursive-lock (*shader-ffi-lock*)
          (or (gethash key *uniform-name-cache*)
              (let* ((octets (sb-ext:string-to-octets key :external-format :utf-8 :null-terminate t))
                     (len (length octets))
                     (alien (sb-alien:make-alien (sb-alien:unsigned 8) len))
                     (sap (sb-alien:alien-sap alien)))
                (sb-kernel:copy-ub8-to-system-area octets 0 sap 0 len)
                (push alien *uniform-name-aliens*)
                (setf (gethash key *uniform-name-cache*) sap)))))))

(defun shader-uniform-value (spec-or-name &optional (kind nil kind-p) value)
  "Construct or normalize shader uniform specifications for HAL-SHADER-RENDER,
EGL-SHADER-RENDER-TO-CANVAS, and EGL-SHADER-RENDER-TO-TARGET.

With three arguments (GLSL-NAME KIND VALUE), returns a normalized uniform entry
\(GLSL-NAME KIND VALUE) where KIND is one of :FLOAT, :INT, :BOOL, :VEC2, :VEC3,
:VEC4, :IVEC2, :IVEC3, :IVEC4, :SAMPLER2D, or :TEX.

With one argument (an alist/sequence of (GLSL-NAME KIND VALUE) entries),
validates each entry's KIND and returns a normalized list suitable for passing
directly as the UNIFORMS argument."
  (if kind-p
      (glisp.egl:normalize-uniform spec-or-name kind value)
      (glisp.egl:normalize-uniform spec-or-name)))

(declaim (inline %seq-float %seq-int))
(defun %seq-float (val idx)
  (declare (type fixnum idx))
  (cond
    ((typep val '(simple-array single-float (*)))
     (if (< idx (length val)) (aref val idx) 0.0f0))
    ((vectorp val)
     (if (< idx (length val)) (float (aref val idx) 1.0f0) 0.0f0))
    ((consp val)
     (let ((elt (nth idx val)))
       (if elt (float elt 1.0f0) 0.0f0)))
    ((numberp val)
     (float val 1.0f0))
    (t 0.0f0)))

(defun %seq-int (val idx)
  (declare (type fixnum idx))
  (cond
    ((typep val '(simple-array fixnum (*)))
     (if (< idx (length val)) (aref val idx) 0))
    ((vectorp val)
     (if (< idx (length val))
         (let ((e (aref val idx)))
           (cond ((integerp e) e) ((numberp e) (truncate e)) (e 1) (t 0)))
         0))
    ((consp val)
     (let ((elt (nth idx val)))
       (cond ((integerp elt) elt) ((numberp elt) (truncate elt)) (elt 1) (t 0))))
    ((integerp val) val)
    ((numberp val) (truncate val))
    (val 1)
    (t 0)))

(defun %pack-uniform-entry (base off name kind value)
  (declare (type sb-sys:system-area-pointer base)
           (type fixnum off))
  (let ((name-sap (%uniform-name-sap name))
        (code (%uniform-kind-code kind)))
    (setf (sb-sys:sap-ref-sap base (+ off 0)) name-sap
          (sb-sys:sap-ref-32 base (+ off 8)) code
          (sb-sys:sap-ref-32 base (+ off 12)) 0)
    (case code
      (#.+hal-uniform-float+
       (setf (sb-sys:sap-ref-single base (+ off 16)) (float value 1.0f0)
             (sb-sys:sap-ref-32 base (+ off 20)) 0
             (sb-sys:sap-ref-32 base (+ off 24)) 0
             (sb-sys:sap-ref-32 base (+ off 28)) 0))
      (#.+hal-uniform-int+
       (setf (sb-sys:signed-sap-ref-32 base (+ off 16)) (truncate value)
             (sb-sys:sap-ref-32 base (+ off 20)) 0
             (sb-sys:sap-ref-32 base (+ off 24)) 0
             (sb-sys:sap-ref-32 base (+ off 28)) 0))
      (#.+hal-uniform-bool+
       (setf (sb-sys:signed-sap-ref-32 base (+ off 16)) (if (and value (not (eql value 0))) 1 0)
             (sb-sys:sap-ref-32 base (+ off 20)) 0
             (sb-sys:sap-ref-32 base (+ off 24)) 0
             (sb-sys:sap-ref-32 base (+ off 28)) 0))
      (#.+hal-uniform-vec2+
       (setf (sb-sys:sap-ref-single base (+ off 16)) (%seq-float value 0)
             (sb-sys:sap-ref-single base (+ off 20)) (%seq-float value 1)
             (sb-sys:sap-ref-32 base (+ off 24)) 0
             (sb-sys:sap-ref-32 base (+ off 28)) 0))
      (#.+hal-uniform-vec3+
       (setf (sb-sys:sap-ref-single base (+ off 16)) (%seq-float value 0)
             (sb-sys:sap-ref-single base (+ off 20)) (%seq-float value 1)
             (sb-sys:sap-ref-single base (+ off 24)) (%seq-float value 2)
             (sb-sys:sap-ref-32 base (+ off 28)) 0))
      (#.+hal-uniform-vec4+
       (setf (sb-sys:sap-ref-single base (+ off 16)) (%seq-float value 0)
             (sb-sys:sap-ref-single base (+ off 20)) (%seq-float value 1)
             (sb-sys:sap-ref-single base (+ off 24)) (%seq-float value 2)
             (sb-sys:sap-ref-single base (+ off 28)) (%seq-float value 3)))
      (#.+hal-uniform-ivec2+
       (setf (sb-sys:signed-sap-ref-32 base (+ off 16)) (%seq-int value 0)
             (sb-sys:signed-sap-ref-32 base (+ off 20)) (%seq-int value 1)
             (sb-sys:sap-ref-32 base (+ off 24)) 0
             (sb-sys:sap-ref-32 base (+ off 28)) 0))
      (#.+hal-uniform-ivec3+
       (setf (sb-sys:signed-sap-ref-32 base (+ off 16)) (%seq-int value 0)
             (sb-sys:signed-sap-ref-32 base (+ off 20)) (%seq-int value 1)
             (sb-sys:signed-sap-ref-32 base (+ off 24)) (%seq-int value 2)
             (sb-sys:sap-ref-32 base (+ off 28)) 0))
      (#.+hal-uniform-ivec4+
       (setf (sb-sys:signed-sap-ref-32 base (+ off 16)) (%seq-int value 0)
             (sb-sys:signed-sap-ref-32 base (+ off 20)) (%seq-int value 1)
             (sb-sys:signed-sap-ref-32 base (+ off 24)) (%seq-int value 2)
             (sb-sys:signed-sap-ref-32 base (+ off 28)) (%seq-int value 3)))
      (#.+hal-uniform-tex+
       (setf (sb-sys:sap-ref-64 base (+ off 16))
             (if (and (integerp value) (>= value 0)) value 0)
             (sb-sys:sap-ref-64 base (+ off 24)) 0)))))

(defun %pack-uniforms (uniforms)
  "Pack UNIFORMS (list or vector of (NAME KIND VALUE)) into *UNIFORM-SCRATCH-SAP*.
Returns (VALUES SAP COUNT). Must be called while holding *SHADER-FFI-LOCK*."
  (let ((base (%ensure-scratch-buffers))
        (count 0))
    (declare (type fixnum count))
    (cond
      ((null uniforms)
       (values (sb-sys:int-sap 0) 0))
      ((listp uniforms)
       (dolist (entry uniforms)
         (when (< count +max-shader-uniforms+)
           (%pack-uniform-entry base (* count +uniform-struct-size+)
                                (first entry) (second entry) (third entry))
           (incf count)))
       (values base count))
      ((vectorp uniforms)
       (let ((n (min (length uniforms) +max-shader-uniforms+)))
         (dotimes (i n)
           (let ((entry (aref uniforms i)))
             (%pack-uniform-entry base (* count +uniform-struct-size+)
                                  (first entry) (second entry) (third entry))
             (incf count))))
       (values base count))
      (t
       (values (sb-sys:int-sap 0) 0)))))

;;; ---------------------------------------------------------------------------
;;; Tier 0 C HAL Shader Pipeline (probed dynamically from loaded libhal_*.so)
;;; ---------------------------------------------------------------------------

(defvar *hal-shader-lib-tag* :unprobed)
(defvar *addr-hal-shader-supported* nil)
(defvar *addr-hal-shader-gles-version* nil)
(defvar *addr-hal-shader-create* nil)
(defvar *addr-hal-shader-destroy* nil)
(defvar *addr-hal-shader-target-create* nil)
(defvar *addr-hal-shader-render* nil)

(defun %current-hal-lib-tag ()
  (let ((pkg (find-package :generix.hal)))
    (when pkg
      (let ((sym (find-symbol "*LOADED-HAL-LIBRARY*" pkg)))
        (when (and sym (boundp sym))
          (symbol-value sym))))))

(defun %probe-hal-shader-syms ()
  (let ((cur (%current-hal-lib-tag)))
    (unless (and (equal cur *hal-shader-lib-tag*) *addr-hal-shader-supported*)
      (let ((a-sup (%lookup-foreign-sym "hal_shader_supported"))
            (a-ver (%lookup-foreign-sym "hal_shader_gles_version"))
            (a-cre (%lookup-foreign-sym "hal_shader_create"))
            (a-des (%lookup-foreign-sym "hal_shader_destroy"))
            (a-tgt (%lookup-foreign-sym "hal_shader_target_create"))
            (a-ren (%lookup-foreign-sym "hal_shader_render")))
        (setf *hal-shader-lib-tag* cur)
        (if (and a-sup a-cre a-des a-tgt a-ren)
            (setf *addr-hal-shader-supported* a-sup
                  *addr-hal-shader-gles-version* a-ver
                  *addr-hal-shader-create* a-cre
                  *addr-hal-shader-destroy* a-des
                  *addr-hal-shader-target-create* a-tgt
                  *addr-hal-shader-render* a-ren)
            (setf *addr-hal-shader-supported* nil
                  *addr-hal-shader-gles-version* nil
                  *addr-hal-shader-create* nil
                  *addr-hal-shader-destroy* nil
                  *addr-hal-shader-target-create* nil
                  *addr-hal-shader-render* nil)))))
  (not (null *addr-hal-shader-supported*)))

(defun %backend-ctx-sap (backend)
  (when (and backend (typep backend 'generix.hal:c-hal-backend))
    (let ((ctx (generix.hal:c-hal-backend-ctx backend)))
      (when (and (sb-sys:system-area-pointer-p ctx)
                 (not (sb-sys:sap= ctx (sb-sys:int-sap 0))))
        ctx))))

(defun hal-shader-supported-p (backend)
  "Return T when BACKEND exposes the Tier 0 GPU shader pipeline and its active
wlroots renderer supports GLES FBO rendering, or NIL otherwise. Safe to call
against mock backends, Pixman renderers, or older libhal_wlroots.so builds."
  (let ((ctx (%backend-ctx-sap backend)))
    (and ctx
         (%probe-hal-shader-syms)
         (not (zerop (%foreign-call *addr-hal-shader-supported* sb-alien:int
                                    (sb-sys:system-area-pointer ctx)))))))

(defun hal-shader-gles-version (backend)
  "Return the OpenGL ES major version (3 or 2) supported by BACKEND's Tier 0
shader pipeline, or 0 if Tier 0 GPU shaders are unavailable."
  (let ((ctx (%backend-ctx-sap backend)))
    (cond
      ((or (null ctx) (not (%probe-hal-shader-syms))) 0)
      (*addr-hal-shader-gles-version*
       (%foreign-call *addr-hal-shader-gles-version* sb-alien:int
                      (sb-sys:system-area-pointer ctx)))
      ((not (zerop (%foreign-call *addr-hal-shader-supported* sb-alien:int
                                  (sb-sys:system-area-pointer ctx))))
       3)
      (t 0))))

(defun hal-shader-glsl-version (backend)
  "Return the recommended glisp GLSL target keyword (:ES300 or :ES100) for
BACKEND's Tier 0 shader pipeline, or NIL if Tier 0 GPU shaders are unavailable."
  (let ((v (hal-shader-gles-version backend)))
    (cond ((>= v 3) :es300)
          ((= v 2)  :es100)
          (t nil))))

(defun hal-shader-compile (backend frag-glsl)
  "Compile fragment shader source FRAG-GLSL on BACKEND's Tier 0 GLES renderer.
Returns (VALUES HANDLE NIL) on success, or (VALUES NIL ERROR-STRING) on failure."
  (let ((ctx (%backend-ctx-sap backend)))
    (cond
      ((null ctx)
       (values nil "Backend is not a live C HAL backend"))
      ((not (%probe-hal-shader-syms))
       (values nil "Loaded HAL library does not export Tier 0 shader entrypoints"))
      ((not (stringp frag-glsl))
       (values nil "Fragment shader source must be a string"))
      (t
       (sb-thread:with-recursive-lock (*shader-ffi-lock*)
         (%ensure-scratch-buffers)
         (setf (sb-sys:sap-ref-8 *err-scratch-sap* 0) 0)
         (let ((handle (%foreign-call *addr-hal-shader-create* (sb-alien:unsigned 64)
                                      (sb-sys:system-area-pointer ctx)
                                      ((sb-alien:c-string :external-format :utf-8) frag-glsl)
                                      (sb-sys:system-area-pointer *err-scratch-sap*)
                                      ((sb-alien:unsigned 32) +err-scratch-cap+))))
           (if (plusp handle)
               (values handle nil)
               (let ((err (%read-c-string-from-sap *err-scratch-sap* +err-scratch-cap+)))
                 (values nil (if (plusp (length err))
                                 err
                                 "Tier 0 shader compilation failed"))))))))))

(defun hal-shader-destroy (backend handle)
  "Destroy a Tier 0 GPU shader program previously returned by HAL-SHADER-COMPILE."
  (let ((ctx (%backend-ctx-sap backend)))
    (when (and ctx (integerp handle) (plusp handle) (%probe-hal-shader-syms))
      (%foreign-call *addr-hal-shader-destroy* sb-alien:void
                     (sb-sys:system-area-pointer ctx)
                     ((sb-alien:unsigned 64) handle))))
  (values))

(defun hal-shader-target-create (backend width height)
  "Allocate a ping-pong GPU-resident FBO texture target of WIDTH x HEIGHT pixels
on BACKEND's Tier 0 renderer. Returns an opaque HAL texture handle suitable for
HAL_OP_TEXTURED_QUAD and HAL-SHADER-RENDER, or NIL if unsupported or allocation fails."
  (let ((ctx (%backend-ctx-sap backend)))
    (when (and ctx
               (integerp width) (plusp width)
               (integerp height) (plusp height)
               (%probe-hal-shader-syms))
      (let ((h (%foreign-call *addr-hal-shader-target-create* (sb-alien:unsigned 64)
                              (sb-sys:system-area-pointer ctx)
                              ((sb-alien:unsigned 32) width)
                              ((sb-alien:unsigned 32) height))))
        (when (plusp h) h)))))

(defun hal-shader-render (backend shader-handle target-tex-handle time-sec scale &optional uniforms)
  "Execute SHADER-HANDLE into the back FBO of TARGET-TEX-HANDLE on BACKEND's
Tier 0 wlr_thread, passing TIME-SEC, SCALE, and optional UNIFORMS (list or vector
of (GLSL-NAME KIND VALUE) entries). Swaps the ping-pong target buffer and marks
matching scene quads dirty. Returns T on success or NIL on failure."
  (let ((ctx (%backend-ctx-sap backend)))
    (when (and ctx
               (integerp shader-handle) (plusp shader-handle)
               (integerp target-tex-handle) (plusp target-tex-handle)
               (%probe-hal-shader-syms))
      (sb-thread:with-recursive-lock (*shader-ffi-lock*)
        (multiple-value-bind (u-sap u-count) (%pack-uniforms uniforms)
          (zerop (%foreign-call *addr-hal-shader-render* sb-alien:int
                                (sb-sys:system-area-pointer ctx)
                                ((sb-alien:unsigned 64) shader-handle)
                                ((sb-alien:unsigned 64) target-tex-handle)
                                (sb-alien:single-float (float (or time-sec 0.0f0) 1.0f0))
                                (sb-alien:single-float (float (or scale 1.0f0) 1.0f0))
                                (sb-sys:system-area-pointer u-sap)
                                ((sb-alien:unsigned 32) u-count))))))))

;;; ---------------------------------------------------------------------------
;;; Standalone Headless Surfaceless EGL/GLES Shim (backed by cl-LILAC/glisp)
;;; ---------------------------------------------------------------------------

(defun egl-shader-available-p ()
  "Return T if the standalone surfaceless EGL/GLES shim (glisp/egl -> libglisp_egl.so)
can be loaded and initialized, or NIL if unavailable (caller should fall back to CPU)."
  (glisp.egl:egl-available-p))

(defun egl-shader-renderer-info ()
  "Return a string describing the standalone EGL shim's GL_RENDERER and GL_VERSION,
or NIL if the standalone EGL shader shim is unavailable."
  (glisp.egl:egl-renderer-info))

(defun egl-shader-gles3-p ()
  "Return T if the standalone EGL context supports OpenGL ES 3.x (#version 300 es),
or NIL if it is GLES 2.0 (#version 100) or unavailable."
  (glisp.egl:egl-gles3-p))

(defun egl-shader-glsl-version ()
  "Return the recommended glisp GLSL target keyword (:ES300 or :ES100) for the
standalone EGL shim, or NIL if the EGL shim is unavailable."
  (when (glisp.egl:egl-available-p)
    (if (glisp.egl:egl-gles3-p) :es300 :es100)))

(defun egl-shader-compile (frag-glsl)
  "Compile fragment shader source FRAG-GLSL using the standalone surfaceless
EGL/GLES shim. Returns (VALUES PROG-ID NIL) on success, or (VALUES NIL ERROR-STRING)
containing the real Mesa/GLES compiler or linker diagnostic on failure."
  (glisp.egl:egl-compile frag-glsl))

(defun egl-shader-destroy-program (prog-id)
  "Delete a compiled GL program PROG-ID previously returned by EGL-SHADER-COMPILE."
  (glisp.egl:egl-destroy-program prog-id))

(defun egl-shader-create-texture (width height &key (filter :linear))
  "Allocate an empty persistent WIDTH x HEIGHT GL_TEXTURE_2D with FILTER
\(:LINEAR or :NEAREST) for zero-allocation in-place updates via EGL-SHADER-UPDATE-CANVAS."
  (glisp.egl:egl-create-texture width height :filter filter))

(defun egl-shader-update-canvas (tex-id canvas)
  "Update an existing GL texture TEX-ID in place (via glTexSubImage2D, zero malloc)
from Generix RGBA-CANVAS at its physical HiDPI pixel dimensions. Returns T or NIL."
  (when (and tex-id canvas)
    (glisp.egl:egl-update-bgra-sap tex-id
                                   (generix.canvas:canvas-sap canvas)
                                   (generix.canvas:canvas-pixel-width canvas)
                                   (generix.canvas:canvas-pixel-height canvas)
                                   (generix.canvas:canvas-stride canvas))))

(defun egl-shader-set-texture-filter (tex-id filter)
  "Set the GL texture filtering mode (:NEAREST or :LINEAR) on TEX-ID."
  (glisp.egl:egl-set-texture-filter tex-id filter))

(defun egl-shader-upload-canvas (canvas &key (filter :linear))
  "Upload Generix RGBA-CANVAS (premultiplied BGRA8888 backing buffer at full
physical HiDPI pixel dimensions) as a GL_TEXTURE_2D in the standalone EGL shim.
FILTER may be :LINEAR (default) or :NEAREST. Returns a positive texture ID, or NIL."
  (when canvas
    (let ((tex (glisp.egl:egl-upload-bgra-sap (generix.canvas:canvas-sap canvas)
                                              (generix.canvas:canvas-pixel-width canvas)
                                              (generix.canvas:canvas-pixel-height canvas)
                                              (generix.canvas:canvas-stride canvas))))
      (when (and tex (eq filter :nearest))
        (glisp.egl:egl-set-texture-filter tex :nearest))
      tex)))

(defun egl-shader-destroy-texture (tex-id)
  "Delete a GL texture TEX-ID previously returned by EGL-SHADER-UPLOAD-CANVAS or
EGL-SHADER-CREATE-TEXTURE."
  (glisp.egl:egl-destroy-texture tex-id))

(defun egl-shader-target-create (width height &key (filter :linear))
  "Allocate an offscreen FBO render target of WIDTH x HEIGHT pixels in the
standalone EGL shim for multi-pass or ping-pong feedback rendering."
  (glisp.egl:egl-target-create width height :filter filter))

(defun egl-shader-target-destroy (target-id)
  "Destroy an offscreen FBO render target TARGET-ID allocated by EGL-SHADER-TARGET-CREATE."
  (glisp.egl:egl-target-destroy target-id))

(defun egl-shader-target-texture (target-id)
  "Return the GL texture ID backing offscreen FBO target TARGET-ID so it can be
passed as a :SAMPLER2D uniform to subsequent shader passes."
  (glisp.egl:egl-target-texture target-id))

(defun egl-shader-render-to-target (prog-id target-id time-sec scale &optional uniforms)
  "Render compiled shader PROG-ID into offscreen FBO target TARGET-ID without
CPU readback. Returns T on success or NIL on failure."
  (glisp.egl:egl-render-to-target prog-id target-id time-sec scale :uniforms uniforms))

(defun egl-shader-readback-to-canvas (target-id canvas)
  "Read pixels from offscreen FBO target TARGET-ID into Generix RGBA-CANVAS
\(premultiplied BGRA8888). Returns T on success or NIL on failure."
  (when (and target-id canvas)
    (glisp.egl:egl-readback-target-sap target-id
                                       (generix.canvas:canvas-sap canvas)
                                       (generix.canvas:canvas-stride canvas)
                                       :format :bgra-premul)))

(defun egl-shader-render-to-canvas (prog-id canvas time-sec scale &optional uniforms)
  "Render compiled shader PROG-ID into Generix RGBA-CANVAS (premultiplied BGRA8888
at CANVAS's physical pixel dimensions) using the standalone EGL/GLES shim.
Passes TIME-SEC, SCALE, and optional UNIFORMS (list or vector of (GLSL-NAME KIND VALUE)).
Returns T on success or NIL on failure."
  (when (and prog-id canvas)
    (glisp.egl:egl-render-to-sap prog-id
                                 (generix.canvas:canvas-sap canvas)
                                 (generix.canvas:canvas-pixel-width canvas)
                                 (generix.canvas:canvas-pixel-height canvas)
                                 (generix.canvas:canvas-stride canvas)
                                 time-sec scale
                                 :uniforms uniforms
                                 :format :bgra-premul)))

(defun egl-shader-shutdown ()
  "Destroy the standalone surfaceless EGL/GLES context and release its GPU
resources. Safe to call repeatedly; subsequent EGL-SHADER-* calls lazily
re-create a fresh context."
  (glisp.egl:egl-shutdown))
