;;;; Generix GPU Shader HAL & Headless EGL FFI Bindings
;;;;
;;;; Provides two clean execution paths for compiled GLSL ES shaders:
;;;;   1. Tier 0 zero-copy GPU-resident FBOs inside libhal_wlroots.so (GLES2-gated),
;;;;      dynamically probed so older libhal_wlroots.so images never fail on reload.
;;;;   2. Standalone headless surfaceless EGL/GLES3 offscreen rendering shim
;;;;      (build/libgenerix_shader.so), independent of wlroots and safe under
;;;;      libhal_mock.so, headless Mesa llvmpipe containers, and live sessions.

(defpackage #:generix.shader-hal
  (:nicknames #:gx.shader-hal)
  (:use #:cl)
  (:export
   ;; Tier 0 wlroots GPU-resident shader pipeline
   #:hal-shader-supported-p
   #:hal-shader-compile
   #:hal-shader-destroy
   #:hal-shader-target-create
   #:hal-shader-render
   ;; Standalone headless surfaceless EGL/GLES3 offscreen shim
   #:egl-shader-available-p
   #:egl-shader-renderer-info
   #:egl-shader-compile
   #:egl-shader-destroy-program
   #:egl-shader-upload-canvas
   #:egl-shader-destroy-texture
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

  (defconstant +uniform-struct-size+ 32)
  (defconstant +max-shader-uniforms+ 64)
  (defconstant +err-scratch-cap+     4096))

(defparameter *source-directory*
  (let ((file '#.(or *compile-file-truename* *load-truename*)))
    (and file (make-pathname :name nil :type nil :version nil :defaults file)))
  "Directory containing lisp/shader-hal.lisp, captured at compile or load time.")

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
  "Serializes foreign scratch buffers and lazy EGL shim initialization.")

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
    (:vec2             +hal-uniform-vec2+)
    (:vec3             +hal-uniform-vec3+)
    (:vec4             +hal-uniform-vec4+)
    ((:sampler2d :tex) +hal-uniform-tex+)))

(defun %normalize-uniform-name (name)
  (etypecase name
    (string name)
    (symbol (string-downcase (symbol-name name)))))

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
  "Construct or normalize shader uniform specifications for HAL-SHADER-RENDER and
EGL-SHADER-RENDER-TO-CANVAS.

With three arguments (GLSL-NAME KIND VALUE), returns a normalized uniform entry
\(GLSL-NAME KIND VALUE) where KIND is one of :FLOAT, :INT, :VEC2, :VEC3, :VEC4,
or :SAMPLER2D.

With one argument (an alist/sequence of (GLSL-NAME KIND VALUE) entries),
validates each entry's KIND and returns a normalized list suitable for passing
directly as the UNIFORMS argument."
  (if kind-p
      (progn
        (%uniform-kind-code kind)
        (list (%normalize-uniform-name spec-or-name) kind value))
      (map 'list
           (lambda (entry)
             (destructuring-bind (name k val) entry
               (%uniform-kind-code k)
               (list (%normalize-uniform-name name) k val)))
           spec-or-name)))

(declaim (inline %seq-float))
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
    (t 0.0f0)))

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
            (a-cre (%lookup-foreign-sym "hal_shader_create"))
            (a-des (%lookup-foreign-sym "hal_shader_destroy"))
            (a-tgt (%lookup-foreign-sym "hal_shader_target_create"))
            (a-ren (%lookup-foreign-sym "hal_shader_render")))
        (setf *hal-shader-lib-tag* cur)
        (if (and a-sup a-cre a-des a-tgt a-ren)
            (setf *addr-hal-shader-supported* a-sup
                  *addr-hal-shader-create* a-cre
                  *addr-hal-shader-destroy* a-des
                  *addr-hal-shader-target-create* a-tgt
                  *addr-hal-shader-render* a-ren)
            (setf *addr-hal-shader-supported* nil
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
wlroots renderer supports GLES2 FBO rendering, or NIL otherwise. Safe to call
against mock backends, Pixman renderers, or older libhal_wlroots.so builds."
  (let ((ctx (%backend-ctx-sap backend)))
    (and ctx
         (%probe-hal-shader-syms)
         (not (zerop (%foreign-call *addr-hal-shader-supported* sb-alien:int
                                    (sb-sys:system-area-pointer ctx)))))))

(defun hal-shader-compile (backend frag-glsl)
  "Compile fragment shader source FRAG-GLSL on BACKEND's Tier 0 GLES2 renderer.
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
;;; Standalone Headless Surfaceless EGL/GLES3 Shim (build/libgenerix_shader.so)
;;; ---------------------------------------------------------------------------

(defvar *egl-lib-loaded* nil)
(defvar *egl-lib-rejected* nil)
(defvar *egl-last-error* nil)
(defvar *egl-ctx* nil)

(defvar *addr-egl-create* nil)
(defvar *addr-egl-destroy* nil)
(defvar *addr-egl-info* nil)
(defvar *addr-egl-compile* nil)
(defvar *addr-egl-program-destroy* nil)
(defvar *addr-egl-upload-texture* nil)
(defvar *addr-egl-texture-destroy* nil)
(defvar *addr-egl-render-bgra* nil)

(defun %egl-library-candidates ()
  (remove nil
          (list (let ((env (sb-ext:posix-getenv "GENERIX_SHADER_LIB")))
                  (and env (plusp (length env)) (sb-ext:parse-native-namestring env)))
                (merge-pathnames "build/libgenerix_shader.so")
                (and *source-directory*
                     (merge-pathnames "../build/libgenerix_shader.so" *source-directory*)))))

(defun %egl-try-load-library (path)
  (let* ((truename (ignore-errors (probe-file path)))
         (stamp (and truename (cons truename (ignore-errors (file-write-date truename))))))
    (when (and truename (not (equal stamp *egl-lib-rejected*)))
      (handler-case
          (progn
            (sb-alien:load-shared-object (namestring truename) :dont-save t)
            (let ((a-cre (%lookup-foreign-sym "gx_shader_egl_create"))
                  (a-des (%lookup-foreign-sym "gx_shader_egl_destroy"))
                  (a-inf (%lookup-foreign-sym "gx_shader_egl_info"))
                  (a-cmp (%lookup-foreign-sym "gx_shader_egl_compile"))
                  (a-pde (%lookup-foreign-sym "gx_shader_egl_program_destroy"))
                  (a-upl (%lookup-foreign-sym "gx_shader_egl_upload_texture"))
                  (a-tde (%lookup-foreign-sym "gx_shader_egl_texture_destroy"))
                  (a-ren (%lookup-foreign-sym "gx_shader_egl_render_bgra")))
              (unless (and a-cre a-des a-inf a-cmp a-pde a-upl a-tde a-ren)
                (error "Missing gx_shader_egl_* symbols in ~A" truename))
              (setf *addr-egl-create* a-cre
                    *addr-egl-destroy* a-des
                    *addr-egl-info* a-inf
                    *addr-egl-compile* a-cmp
                    *addr-egl-program-destroy* a-pde
                    *addr-egl-upload-texture* a-upl
                    *addr-egl-texture-destroy* a-tde
                    *addr-egl-render-bgra* a-ren
                    *egl-lib-loaded* truename
                    *egl-lib-rejected* nil
                    *egl-last-error* nil)
              truename))
        (error (c)
          (setf *egl-lib-rejected* stamp
                *egl-last-error* (princ-to-string c))
          nil)))))

(defun %ensure-egl-ctx ()
  (sb-thread:with-recursive-lock (*shader-ffi-lock*)
    (when (and *egl-ctx*
               (sb-sys:system-area-pointer-p *egl-ctx*)
               (not (sb-sys:sap= *egl-ctx* (sb-sys:int-sap 0))))
      (return-from %ensure-egl-ctx *egl-ctx*))
    (unless *egl-lib-loaded*
      (some #'%egl-try-load-library (%egl-library-candidates)))
    (when (and *egl-lib-loaded* *addr-egl-create*)
      (%ensure-scratch-buffers)
      (setf (sb-sys:sap-ref-8 *err-scratch-sap* 0) 0)
      (let ((ctx (%foreign-call *addr-egl-create* sb-sys:system-area-pointer
                                (sb-sys:system-area-pointer *err-scratch-sap*)
                                ((sb-alien:unsigned 32) +err-scratch-cap+))))
        (if (and (sb-sys:system-area-pointer-p ctx)
                 (not (sb-sys:sap= ctx (sb-sys:int-sap 0))))
            (progn
              (setf *egl-ctx* ctx
                    *egl-last-error* nil)
              ctx)
            (progn
              (setf *egl-last-error*
                    (%read-c-string-from-sap *err-scratch-sap* +err-scratch-cap+))
              nil))))))

(defun egl-shader-available-p ()
  "Return T if the standalone surfaceless EGL/GLES3 shim (build/libgenerix_shader.so)
can be loaded and initialized, or NIL if unavailable (caller should fall back to CPU)."
  (not (null (%ensure-egl-ctx))))

(defun egl-shader-renderer-info ()
  "Return a string describing the standalone EGL shim's GL_RENDERER and GL_VERSION,
or NIL if the standalone EGL shader shim is unavailable."
  (let ((ctx (%ensure-egl-ctx)))
    (when (and ctx *addr-egl-info*)
      (sb-thread:with-recursive-lock (*shader-ffi-lock*)
        (%ensure-scratch-buffers)
        (setf (sb-sys:sap-ref-8 *err-scratch-sap* 0) 0)
        (let ((n (%foreign-call *addr-egl-info* sb-alien:int
                                (sb-sys:system-area-pointer ctx)
                                (sb-sys:system-area-pointer *err-scratch-sap*)
                                ((sb-alien:unsigned 32) +err-scratch-cap+))))
          (when (plusp n)
            (%read-c-string-from-sap *err-scratch-sap* +err-scratch-cap+)))))))

(defun egl-shader-compile (frag-glsl)
  "Compile fragment shader source FRAG-GLSL using the standalone surfaceless
EGL/GLES3 shim. Returns (VALUES PROG-ID NIL) on success, or (VALUES NIL ERROR-STRING)
containing the real Mesa/GLES compiler or linker diagnostic on failure."
  (cond
    ((not (stringp frag-glsl))
     (values nil "Fragment shader source must be a string"))
    (t
     (let ((ctx (%ensure-egl-ctx)))
       (if (null ctx)
           (values nil (or *egl-last-error* "Standalone EGL shader shim unavailable"))
           (sb-thread:with-recursive-lock (*shader-ffi-lock*)
             (%ensure-scratch-buffers)
             (setf (sb-sys:sap-ref-8 *err-scratch-sap* 0) 0)
             (let ((prog (%foreign-call *addr-egl-compile* (sb-alien:unsigned 32)
                                        (sb-sys:system-area-pointer ctx)
                                        ((sb-alien:c-string :external-format :utf-8) frag-glsl)
                                        (sb-sys:system-area-pointer *err-scratch-sap*)
                                        ((sb-alien:unsigned 32) +err-scratch-cap+))))
               (if (plusp prog)
                   (values prog nil)
                   (let ((err (%read-c-string-from-sap *err-scratch-sap* +err-scratch-cap+)))
                     (values nil (if (plusp (length err))
                                     err
                                     "EGL shader compilation failed")))))))))))

(defun egl-shader-destroy-program (prog-id)
  "Delete a compiled GL program PROG-ID previously returned by EGL-SHADER-COMPILE."
  (when (and (integerp prog-id) (plusp prog-id) *egl-ctx* *addr-egl-program-destroy*)
    (sb-thread:with-recursive-lock (*shader-ffi-lock*)
      (when *egl-ctx*
        (%foreign-call *addr-egl-program-destroy* sb-alien:void
                       (sb-sys:system-area-pointer *egl-ctx*)
                       ((sb-alien:unsigned 32) prog-id)))))
  (values))

(defun egl-shader-upload-canvas (canvas)
  "Upload Generix RGBA-CANVAS (premultiplied BGRA8888 backing buffer at full
physical HiDPI pixel dimensions) as a GL_TEXTURE_2D in the standalone EGL shim.
Returns a positive texture ID for :SAMPLER2D uniforms, or NIL on failure."
  (let ((ctx (%ensure-egl-ctx)))
    (when (and ctx canvas *addr-egl-upload-texture*)
      (let ((w (generix.canvas:canvas-pixel-width canvas))
            (h (generix.canvas:canvas-pixel-height canvas))
            (stride (generix.canvas:canvas-stride canvas))
            (sap (generix.canvas:canvas-sap canvas)))
        (when (and (plusp w) (plusp h)
                   (sb-sys:system-area-pointer-p sap)
                   (not (sb-sys:sap= sap (sb-sys:int-sap 0))))
          (let ((tex (%foreign-call *addr-egl-upload-texture* (sb-alien:unsigned 32)
                                    (sb-sys:system-area-pointer ctx)
                                    ((sb-alien:unsigned 32) w)
                                    ((sb-alien:unsigned 32) h)
                                    (sb-sys:system-area-pointer sap)
                                    ((sb-alien:unsigned 32) stride))))
            (when (plusp tex) tex)))))))

(defun egl-shader-destroy-texture (tex-id)
  "Delete a GL texture TEX-ID previously returned by EGL-SHADER-UPLOAD-CANVAS."
  (when (and (integerp tex-id) (plusp tex-id) *egl-ctx* *addr-egl-texture-destroy*)
    (sb-thread:with-recursive-lock (*shader-ffi-lock*)
      (when *egl-ctx*
        (%foreign-call *addr-egl-texture-destroy* sb-alien:void
                       (sb-sys:system-area-pointer *egl-ctx*)
                       ((sb-alien:unsigned 32) tex-id)))))
  (values))

(defun egl-shader-render-to-canvas (prog-id canvas time-sec scale &optional uniforms)
  "Render compiled shader PROG-ID into Generix RGBA-CANVAS (premultiplied BGRA8888
at CANVAS's physical pixel dimensions) using the standalone EGL/GLES3 shim.
Passes TIME-SEC, SCALE, and optional UNIFORMS (list or vector of (GLSL-NAME KIND VALUE)).
Returns T on success or NIL on failure."
  (let ((ctx (%ensure-egl-ctx)))
    (when (and ctx
               (integerp prog-id) (plusp prog-id)
               canvas
               *addr-egl-render-bgra*)
      (let ((w (generix.canvas:canvas-pixel-width canvas))
            (h (generix.canvas:canvas-pixel-height canvas))
            (stride (generix.canvas:canvas-stride canvas))
            (sap (generix.canvas:canvas-sap canvas)))
        (when (and (plusp w) (plusp h)
                   (sb-sys:system-area-pointer-p sap)
                   (not (sb-sys:sap= sap (sb-sys:int-sap 0))))
          (sb-thread:with-recursive-lock (*shader-ffi-lock*)
            (multiple-value-bind (u-sap u-count) (%pack-uniforms uniforms)
              (zerop (%foreign-call *addr-egl-render-bgra* sb-alien:int
                                    (sb-sys:system-area-pointer ctx)
                                    ((sb-alien:unsigned 32) prog-id)
                                    ((sb-alien:unsigned 32) w)
                                    ((sb-alien:unsigned 32) h)
                                    (sb-alien:single-float (float (or time-sec 0.0f0) 1.0f0))
                                    (sb-alien:single-float (float (or scale 1.0f0) 1.0f0))
                                    (sb-sys:system-area-pointer u-sap)
                                    ((sb-alien:unsigned 32) u-count)
                                    (sb-sys:system-area-pointer sap)
                                    ((sb-alien:unsigned 32) stride))))))))))

(defun egl-shader-shutdown ()
  "Destroy the standalone surfaceless EGL/GLES3 context and release its GPU
resources. Safe to call repeatedly; subsequent EGL-SHADER-* calls lazily
re-create a fresh context."
  (sb-thread:with-recursive-lock (*shader-ffi-lock*)
    (when (and *egl-ctx* *addr-egl-destroy*)
      (%foreign-call *addr-egl-destroy* sb-alien:void
                     (sb-sys:system-area-pointer *egl-ctx*))
      (setf *egl-ctx* nil)))
  t)
