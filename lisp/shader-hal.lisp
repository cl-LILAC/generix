;;;; Generix GPU Shader HAL & glisp/egl Runtime Bridge
;;;;
;;;; Provides two clean execution paths for compiled GLSL ES shaders:
;;;;   1. Tier 0 zero-copy GPU-resident FBOs & DMA-BUF texture import inside
;;;;      libhal_wlroots.so (GLES2/3-gated), dynamically probed so older
;;;;      libhal_wlroots.so images never fail on reload.
;;;;   2. Standalone headless surfaceless EGL/GLES offscreen rendering backed by
;;;;      cl-LILAC/glisp (glisp/egl -> libglisp_egl.so), including batched EGL
;;;;      contexts, float/MRT/mipmap targets, async PBO readback, DMA-BUF export,
;;;;      persistent disk program-binary caching, declarative multi-pass render
;;;;      graphs, instanced vertex+fragment pipelines, and GLES 3.10 compute/SSBOs.

(defpackage #:generix.shader-hal
  (:nicknames #:gx.shader-hal)
  (:use #:cl)
  (:import-from #:glisp.egl
                #:render-graph
                #:make-render-graph
                #:run-render-graph
                #:render-graph-target
                #:render-graph-texture
                #:destroy-render-graph)
  (:export
   ;; Tier 0 wlroots GPU-resident shader pipeline & zero-copy DMA-BUF import
   #:hal-shader-supported-p
   #:hal-shader-gles-version
   #:hal-shader-glsl-version
   #:hal-shader-compile
   #:hal-shader-destroy
   #:hal-shader-target-create
   #:hal-shader-render
   #:hal-shader-dmabuf-import-p
   #:hal-shader-import-dmabuf
   #:hal-shader-touch-dmabuf
   #:egl-shader-present-to-hal
   #:hal-shader-ui-batch-p
   #:hal-shader-create-pipeline
   #:hal-shader-upload-atlas
   #:hal-shader-draw-ui-batch
   #:hal-shader-set-ui-env
   #:hal-shader-set-ui-ptr
   #:hal-display-filter-supported-p
   #:hal-output-display-filter-supported-p
   #:hal-inherit-display-filter
   #:hal-set-display-filter
   ;; Standalone headless surfaceless EGL/GLES shim (backed by glisp/egl)
   #:egl-shader-available-p
   #:egl-shader-renderer-info
   #:egl-shader-gles3-p
   #:egl-shader-glsl-version
   #:egl-shader-float-targets-p
   #:egl-shader-dmabuf-export-p
   #:egl-shader-program-binary-p
   #:egl-shader-instancing-p
   #:egl-shader-compute-p
   ;; EGL batching
   #:egl-shader-begin-batch
   #:egl-shader-end-batch
   #:with-egl-shader-batch
   ;; Shader compilation & persistent disk program binary cache
   #:*egl-shader-binary-cache-p*
   #:*egl-shader-binary-cache-dir*
   #:egl-shader-binary-cache-dir
   #:egl-shader-clear-binary-cache
   #:egl-shader-compile
   #:egl-shader-compile-pipeline
   #:egl-shader-compile-compute
   #:egl-shader-get-program-binary
   #:egl-shader-load-program-binary
   #:egl-shader-destroy-program
   ;; Textures & uploads
   #:egl-shader-create-texture
   #:egl-shader-update-canvas
   #:egl-shader-update-f32
   #:egl-shader-set-texture-filter
   #:egl-shader-upload-canvas
   #:egl-shader-destroy-texture
   ;; Offscreen FBO targets, mipmaps, DMA-BUF export & sync/async readback
   #:egl-shader-target-create
   #:egl-shader-target-destroy
   #:egl-shader-target-texture
   #:egl-shader-target-generate-mipmaps
   #:egl-shader-target-export-dmabuf
   #:egl-shader-render-to-target
   #:egl-shader-readback-to-canvas
   #:egl-shader-readback-async-to-canvas
   #:egl-shader-readback-f32
   #:egl-shader-render-to-canvas
   #:egl-shader-shutdown
   ;; Compute SSBOs, dispatch & instanced vertex+fragment drawing
   #:egl-shader-create-ssbo
   #:egl-shader-upload-ssbo
   #:egl-shader-read-ssbo-f32
   #:egl-shader-read-ssbo-u32
   #:egl-shader-destroy-ssbo
   #:egl-shader-dispatch-compute
   #:egl-shader-create-mesh
   #:egl-shader-destroy-mesh
   #:egl-shader-draw-instanced
   ;; Declarative multi-pass render graph (re-exported from glisp.egl)
   #:render-graph
   #:make-render-graph
   #:run-render-graph
   #:render-graph-target
   #:render-graph-texture
   #:destroy-render-graph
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
  (defconstant +hal-uniform-uint+  11)
  (defconstant +hal-uniform-uvec2+ 12)
  (defconstant +hal-uniform-uvec3+ 13)
  (defconstant +hal-uniform-uvec4+ 14)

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
    (:uint             +hal-uniform-uint+)
    (:uvec2            +hal-uniform-uvec2+)
    (:uvec3            +hal-uniform-uvec3+)
    (:uvec4            +hal-uniform-uvec4+)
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
\(GLSL-NAME KIND VALUE) where KIND is one of :FLOAT, :INT, :UINT, :BOOL,
:VEC2, :VEC3, :VEC4, :IVEC2, :IVEC3, :IVEC4, :UVEC2, :UVEC3, :UVEC4,
:SAMPLER2D, or :TEX.

With one argument (an alist/sequence of (GLSL-NAME KIND VALUE) entries),
validates each entry's KIND and returns a normalized list suitable for passing
directly as the UNIFORMS argument."
  (if kind-p
      (glisp.egl:normalize-uniform spec-or-name kind value)
      (glisp.egl:normalize-uniform spec-or-name)))

(declaim (inline %seq-float %seq-int %seq-uint))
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

(defun %seq-uint (val idx)
  (declare (type fixnum idx))
  (logand #xFFFFFFFF (%seq-int val idx)))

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
      (#.+hal-uniform-uint+
       (setf (sb-sys:sap-ref-32 base (+ off 16)) (logand #xFFFFFFFF (truncate value))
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
      (#.+hal-uniform-uvec2+
       (setf (sb-sys:sap-ref-32 base (+ off 16)) (%seq-uint value 0)
             (sb-sys:sap-ref-32 base (+ off 20)) (%seq-uint value 1)
             (sb-sys:sap-ref-32 base (+ off 24)) 0
             (sb-sys:sap-ref-32 base (+ off 28)) 0))
      (#.+hal-uniform-uvec3+
       (setf (sb-sys:sap-ref-32 base (+ off 16)) (%seq-uint value 0)
             (sb-sys:sap-ref-32 base (+ off 20)) (%seq-uint value 1)
             (sb-sys:sap-ref-32 base (+ off 24)) (%seq-uint value 2)
             (sb-sys:sap-ref-32 base (+ off 28)) 0))
      (#.+hal-uniform-uvec4+
       (setf (sb-sys:sap-ref-32 base (+ off 16)) (%seq-uint value 0)
             (sb-sys:sap-ref-32 base (+ off 20)) (%seq-uint value 1)
             (sb-sys:sap-ref-32 base (+ off 24)) (%seq-uint value 2)
             (sb-sys:sap-ref-32 base (+ off 28)) (%seq-uint value 3)))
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
(defvar *hal-shader-lib-generation* -1
  "The GENERIX.HAL::*HAL-LIBRARY-GENERATION* the cached addresses below were looked up in.")
(defvar *addr-hal-shader-supported* nil)
(defvar *addr-hal-shader-gles-version* nil)
(defvar *addr-hal-shader-create* nil)
(defvar *addr-hal-shader-destroy* nil)
(defvar *addr-hal-shader-target-create* nil)
(defvar *addr-hal-shader-render* nil)
(defvar *addr-hal-shader-import-dmabuf* nil)
(defvar *addr-hal-shader-create-pipeline* nil)
(defvar *addr-hal-shader-upload-atlas* nil)
(defvar *addr-hal-shader-draw-ui-batch* nil)
(defvar *addr-hal-shader-set-ui-env* nil)
(defvar *addr-hal-shader-set-ui-ptr* nil)
(defvar *addr-hal-set-display-filter* nil)
(defvar *addr-hal-set-output-display-filter* nil)
(defvar *display-filter-scratch-alien* nil)
(defvar *display-filter-scratch-sap* (sb-sys:int-sap 0))

(defun %probe-hal-shader-syms ()
  (let ((cur generix.hal::*loaded-hal-library*)
        (gen generix.hal::*hal-library-generation*))
    ;; The generation matters as much as the name: a second session in one process
    ;; reloads the same library, which may map it at a new address and leave every
    ;; address cached here pointing at unmapped memory.
    (unless (and (eq cur *hal-shader-lib-tag*)
                 (eql gen *hal-shader-lib-generation*))
      (let ((a-sup (%lookup-foreign-sym "hal_shader_supported"))
            (a-ver (%lookup-foreign-sym "hal_shader_gles_version"))
            (a-cre (%lookup-foreign-sym "hal_shader_create"))
            (a-des (%lookup-foreign-sym "hal_shader_destroy"))
            (a-tgt (%lookup-foreign-sym "hal_shader_target_create"))
            (a-ren (%lookup-foreign-sym "hal_shader_render"))
            (a-dma (%lookup-foreign-sym "hal_shader_import_dmabuf"))
            (a-pip (%lookup-foreign-sym "hal_shader_create_pipeline"))
            (a-atl (%lookup-foreign-sym "hal_shader_upload_atlas"))
            (a-ui  (%lookup-foreign-sym "hal_shader_draw_ui_batch"))
            (a-env (%lookup-foreign-sym "hal_shader_set_ui_env"))
            (a-ptr (%lookup-foreign-sym "hal_shader_set_ui_ptr"))
            (a-dsp (%lookup-foreign-sym "hal_set_display_filter"))
            (a-output (%lookup-foreign-sym "hal_set_output_display_filter")))
        (setf *hal-shader-lib-tag* cur
              *hal-shader-lib-generation* gen)
        (if (and a-sup a-cre a-des a-tgt a-ren)
            (setf *addr-hal-shader-supported* a-sup
                  *addr-hal-shader-gles-version* a-ver
                  *addr-hal-shader-create* a-cre
                  *addr-hal-shader-destroy* a-des
                  *addr-hal-shader-target-create* a-tgt
                  *addr-hal-shader-render* a-ren
                  *addr-hal-shader-import-dmabuf* a-dma
                  *addr-hal-shader-create-pipeline* a-pip
                  *addr-hal-shader-upload-atlas* a-atl
                  *addr-hal-shader-draw-ui-batch* a-ui
                  *addr-hal-shader-set-ui-env* a-env
                  *addr-hal-shader-set-ui-ptr* a-ptr
                  *addr-hal-set-display-filter* a-dsp
                  *addr-hal-set-output-display-filter* a-output)
            (setf *addr-hal-shader-supported* nil
                  *addr-hal-shader-gles-version* nil
                  *addr-hal-shader-create* nil
                  *addr-hal-shader-destroy* nil
                  *addr-hal-shader-target-create* nil
                  *addr-hal-shader-render* nil
                  *addr-hal-shader-import-dmabuf* nil
                  *addr-hal-shader-create-pipeline* nil
                  *addr-hal-shader-upload-atlas* nil
                  *addr-hal-shader-draw-ui-batch* nil
                  *addr-hal-shader-set-ui-env* nil
                  *addr-hal-shader-set-ui-ptr* nil
                  *addr-hal-set-display-filter* nil
                  *addr-hal-set-output-display-filter* nil)))))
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

(defun hal-shader-dmabuf-import-p (backend)
  "Return T when BACKEND's Tier 0 renderer supports zero-copy Linux DMA-BUF
texture import via HAL-SHADER-IMPORT-DMABUF, or NIL otherwise."
  (and (hal-shader-supported-p backend)
       (not (null *addr-hal-shader-import-dmabuf*))))

(defun hal-shader-import-dmabuf (backend dmabuf-fd width height drm-format stride
                                 &key (existing-tex-id 0) (offset 0) (modifier 0))
  "Import a Linux DMA-BUF file descriptor (e.g. exported from glisp/egl) as a
zero-copy Tier 0 GPU texture handle on BACKEND. Clones DMABUF-FD internally so
the caller retains ownership and should close DMABUF-FD normally. When
EXISTING-TEX-ID is a positive handle, swaps the imported buffer into that handle
in place. Returns the HAL texture handle on success, or NIL if unsupported or
import fails."
  (let ((ctx (%backend-ctx-sap backend)))
    (when (and ctx
               (hal-shader-dmabuf-import-p backend)
               (integerp dmabuf-fd) (>= dmabuf-fd 0)
               (integerp width) (plusp width)
               (integerp height) (plusp height)
               (integerp stride) (plusp stride))
      (let ((h (%foreign-call *addr-hal-shader-import-dmabuf* (sb-alien:unsigned 64)
                              (sb-sys:system-area-pointer ctx)
                              ((sb-alien:unsigned 64) (or existing-tex-id 0))
                              (sb-alien:int dmabuf-fd)
                              ((sb-alien:unsigned 32) width)
                              ((sb-alien:unsigned 32) height)
                              ((sb-alien:unsigned 32) (logand #xFFFFFFFF (or drm-format 0)))
                              ((sb-alien:unsigned 32) stride)
                              ((sb-alien:unsigned 32) (or offset 0))
                              ((sb-alien:unsigned 64) (logand #xFFFFFFFFFFFFFFFF (or modifier 0))))))
        (when (plusp h) h)))))

(defun hal-shader-touch-dmabuf (backend tex-id)
  "Mark an already-imported Tier 0 DMA-BUF texture handle TEX-ID dirty in place
so wlroots re-samples its updated GPU contents on the next composite without
re-importing the file descriptor. Returns T on success or NIL on failure."
  (let ((ctx (%backend-ctx-sap backend)))
    (when (and ctx
               (hal-shader-dmabuf-import-p backend)
               (integerp tex-id) (plusp tex-id))
      (plusp (%foreign-call *addr-hal-shader-import-dmabuf* (sb-alien:unsigned 64)
                            (sb-sys:system-area-pointer ctx)
                            ((sb-alien:unsigned 64) tex-id)
                            (sb-alien:int -1)
                            ((sb-alien:unsigned 32) 0)
                            ((sb-alien:unsigned 32) 0)
                            ((sb-alien:unsigned 32) 0)
                            ((sb-alien:unsigned 32) 0)
                            ((sb-alien:unsigned 32) 0)
                            ((sb-alien:unsigned 64) 0))))))

(defun egl-shader-present-to-hal (backend target-id &key (existing-tex-id 0) (attachment 0))
  "Export standalone glisp/egl offscreen TARGET-ID (e.g. the output of a
multi-pass RENDER-GRAPH or compute+instanced draw) via DMA-BUF and import it
zero-copy into BACKEND as a Tier 0 HAL texture handle. Closes the temporary
DMA-BUF fd automatically. Returns the HAL texture handle on success, or NIL if
DMA-BUF export or Tier 0 import is unavailable."
  (when (and backend target-id
             (hal-shader-dmabuf-import-p backend)
             (glisp.egl:egl-dmabuf-export-p))
    (multiple-value-bind (fd fourcc stride offset modifier width height)
        (glisp.egl:egl-target-export-dmabuf target-id :attachment attachment)
      (when (and (integerp fd) (>= fd 0))
        (unwind-protect
             (hal-shader-import-dmabuf backend fd width height fourcc stride
                                       :existing-tex-id existing-tex-id
                                       :offset (or offset 0)
                                       :modifier (or modifier 0))
          (ignore-errors (sb-posix:close fd)))))))

(defun hal-shader-ui-batch-p (backend)
  "Return T when BACKEND's Tier 0 GLES renderer exports the shared-context GPU
UI instanced batch entrypoints (reusing wlroots' EGL context directly)."
  (and (hal-shader-supported-p backend)
       (not (null *addr-hal-shader-create-pipeline*))
       (not (null *addr-hal-shader-upload-atlas*))
       (not (null *addr-hal-shader-draw-ui-batch*))))

(defun hal-shader-create-pipeline (backend vert-glsl frag-glsl)
  "Compile a custom vertex + fragment GLSL pipeline inside BACKEND's Tier 0
wlroots GLES context. Returns (VALUES HANDLE NIL) or (VALUES NIL ERR-STRING)."
  (let ((ctx (%backend-ctx-sap backend)))
    (cond
      ((null ctx) (values nil "Backend is not a live C HAL backend"))
      ((not (hal-shader-ui-batch-p backend))
       (values nil "Loaded HAL library does not export Tier 0 pipeline entrypoints"))
      ((not (and (stringp vert-glsl) (stringp frag-glsl)))
       (values nil "Vertex and fragment sources must be strings"))
      (t
       (sb-thread:with-recursive-lock (*shader-ffi-lock*)
         (%ensure-scratch-buffers)
         (setf (sb-sys:sap-ref-8 *err-scratch-sap* 0) 0)
         (let ((handle (%foreign-call *addr-hal-shader-create-pipeline* (sb-alien:unsigned 64)
                                      (sb-sys:system-area-pointer ctx)
                                      ((sb-alien:c-string :external-format :utf-8) vert-glsl)
                                      ((sb-alien:c-string :external-format :utf-8) frag-glsl)
                                      (sb-sys:system-area-pointer *err-scratch-sap*)
                                      ((sb-alien:unsigned 32) +err-scratch-cap+))))
           (if (plusp handle)
               (values handle nil)
               (let ((err (%read-c-string-from-sap *err-scratch-sap* +err-scratch-cap+)))
                 (values nil (if (plusp (length err))
                                 err
                                 "Tier 0 pipeline compilation failed"))))))))))

(defun hal-shader-upload-atlas (backend existing-tex width height rgba-sap)
  "Create, update, or destroy (when RGBA-SAP is NULL) an RGBA8 texture inside
BACKEND's Tier 0 wlroots GLES context. Returns the GL texture ID or 0."
  (let ((ctx (%backend-ctx-sap backend)))
    (if (and ctx (hal-shader-ui-batch-p backend))
        (%foreign-call *addr-hal-shader-upload-atlas* (sb-alien:unsigned 32)
                       (sb-sys:system-area-pointer ctx)
                       ((sb-alien:unsigned 32) (or existing-tex 0))
                       ((sb-alien:unsigned 32) (or width 0))
                       ((sb-alien:unsigned 32) (or height 0))
                       (sb-sys:system-area-pointer (or rgba-sap (sb-sys:int-sap 0))))
        0)))

(defun hal-shader-set-ui-env (backend x y z w)
  "Set the 4-float GPU UI environment uniform u_ui_env (pointer_x, pointer_y,
material_mode, material_strength) on BACKEND before HAL-SHADER-DRAW-UI-BATCH.
Strictly 0 B allocation; no-op when unsupported."
  (let ((ctx (%backend-ctx-sap backend)))
    (when (and ctx *addr-hal-shader-set-ui-env*)
      (%foreign-call *addr-hal-shader-set-ui-env* sb-alien:void
                     (sb-sys:system-area-pointer ctx)
                     (sb-alien:single-float (float x 1.0f0))
                     (sb-alien:single-float (float y 1.0f0))
                     (sb-alien:single-float (float z 1.0f0))
                     (sb-alien:single-float (float w 1.0f0)))
      t)))

(defun hal-shader-set-ui-ptr (backend style radius-px intensity flags)
  "Set the 4-float decoupled GPU UI pointer-highlight uniform u_ui_ptr
\(style, radius_px, intensity, flags) on BACKEND before HAL-SHADER-DRAW-UI-BATCH.
Strictly 0 B allocation; no-op when unsupported."
  (let ((ctx (%backend-ctx-sap backend)))
    (when (and ctx *addr-hal-shader-set-ui-ptr*)
      (%foreign-call *addr-hal-shader-set-ui-ptr* sb-alien:void
                     (sb-sys:system-area-pointer ctx)
                     (sb-alien:single-float (float style 1.0f0))
                     (sb-alien:single-float (float radius-px 1.0f0))
                     (sb-alien:single-float (float intensity 1.0f0))
                     (sb-alien:single-float (float flags 1.0f0)))
      t)))

(defun hal-display-filter-supported-p (backend)
  "Return T when BACKEND exports whole-output display emulation post-processing
\(HAL-SET-DISPLAY-FILTER on libhal_kms.so)."
  (and (%backend-ctx-sap backend)
       (%probe-hal-shader-syms)
       (not (null *addr-hal-set-display-filter*))
       (hal-shader-supported-p backend)))

(defun hal-output-display-filter-supported-p (backend)
  "True if BACKEND offers independent filters for generation-checked output handles."
  (and (hal-display-filter-supported-p backend) (not (null *addr-hal-set-output-display-filter*))))

(defun %set-output-filter (ctx output-id sap)
  (and (typep output-id '(integer 1 #xffffffffffffffff))
       *addr-hal-set-output-display-filter*
       (zerop (%foreign-call *addr-hal-set-output-display-filter* sb-alien:int
                             (sb-sys:system-area-pointer ctx)
                             ((sb-alien:unsigned 64) output-id)
                             (sb-sys:system-area-pointer sap)))))

(defun hal-inherit-display-filter (backend output-id)
  "Remove OUTPUT-ID's override. Explicit bypass instead uses HAL-SET-DISPLAY-FILTER with family 0."
  (when (hal-output-display-filter-supported-p backend)
    (%set-output-filter (%backend-ctx-sap backend) output-id (sb-sys:int-sap 0))))

(defun %ensure-display-filter-scratch ()
  (when (null *display-filter-scratch-alien*)
    (let ((a (sb-alien:make-alien (sb-alien:unsigned 8) 80)))
      (setf *display-filter-scratch-alien* a
            *display-filter-scratch-sap* (sb-alien:alien-sap a))))
  *display-filter-scratch-sap*)

(defun hal-set-display-filter (backend &key output-id (family 0) (mask-type 0) (quality 1) (mono 0)
                                            (scanline 0.0f0) (mask 0.0f0) (pitch 3.0f0)
                                            (curvature 0.0f0) (convergence 0.0f0)
                                            (bloom 0.0f0) (persistence 0.0f0)
                                            (vignette 0.0f0) (tint-amt 1.0f0) (ab-split 0.0f0)
                                            (tint-r 1.0f0) (tint-g 1.0f0) (tint-b 1.0f0)
                                            (bg-r 0.0f0) (bg-g 0.0f0) (bg-b 0.0f0))
  "Configure whole-output display emulation post-processing on BACKEND (0=off/bypass,
1=CRT, 2=LCD, 3=Dot-Matrix/Plasma/VFD, 4=E-Ink). OUTPUT-ID selects just
one handle. A stale or unsupported target never falls back to the desktop default."
  (let ((ctx (%backend-ctx-sap backend)))
    (when (and ctx (%probe-hal-shader-syms) *addr-hal-set-display-filter*)
      (sb-thread:with-recursive-lock (*shader-ffi-lock*)
        (let ((sap (%ensure-display-filter-scratch)))
          (setf (sb-sys:sap-ref-32 sap 0)  (logand #xFFFFFFFF family)
                (sb-sys:sap-ref-32 sap 4)  (logand #xFFFFFFFF mask-type)
                (sb-sys:sap-ref-32 sap 8)  (logand #xFFFFFFFF quality)
                (sb-sys:sap-ref-32 sap 12) (logand #xFFFFFFFF mono)
                (sb-sys:sap-ref-single sap 16) (float scanline 1.0f0)
                (sb-sys:sap-ref-single sap 20) (float mask 1.0f0)
                (sb-sys:sap-ref-single sap 24) (float pitch 1.0f0)
                (sb-sys:sap-ref-single sap 28) (float curvature 1.0f0)
                (sb-sys:sap-ref-single sap 32) (float convergence 1.0f0)
                (sb-sys:sap-ref-single sap 36) (float bloom 1.0f0)
                (sb-sys:sap-ref-single sap 40) (float persistence 1.0f0)
                (sb-sys:sap-ref-single sap 44) (float vignette 1.0f0)
                (sb-sys:sap-ref-single sap 48) (float tint-amt 1.0f0)
                (sb-sys:sap-ref-single sap 52) (float ab-split 1.0f0)
                (sb-sys:sap-ref-single sap 56) (float tint-r 1.0f0)
                (sb-sys:sap-ref-single sap 60) (float tint-g 1.0f0)
                (sb-sys:sap-ref-single sap 64) (float tint-b 1.0f0)
                (sb-sys:sap-ref-single sap 68) (float bg-r 1.0f0)
                (sb-sys:sap-ref-single sap 72) (float bg-g 1.0f0)
                (sb-sys:sap-ref-single sap 76) (float bg-b 1.0f0))
          (if output-id
              (%set-output-filter ctx output-id sap)
              (zerop (%foreign-call *addr-hal-set-display-filter* sb-alien:int
                                    (sb-sys:system-area-pointer ctx)
                                    (sb-sys:system-area-pointer sap)))))))))

(defun hal-shader-draw-ui-batch (backend pipe-handle target-tex-handle atlas-tex
                                 instances-sap instance-count
                                 &key (clear-p t) (swap-p t) (linear-p nil)
                                      (cr 0.0f0) (cg 0.0f0) (cb 0.0f0) (ca 1.0f0))
  "Execute one batched GPU UI shader draw (instanced on GLES 3.x, expanded quad
VBO on GLES 2.0) directly inside BACKEND's Tier 0 wlroots GLES context into
TARGET-TEX-HANDLE's ping-pong FBO. Returns T on success or NIL on failure."
  (let ((ctx (%backend-ctx-sap backend)))
    (when (and ctx (hal-shader-ui-batch-p backend)
               (integerp pipe-handle) (plusp pipe-handle)
               (integerp target-tex-handle) (plusp target-tex-handle))
      (let ((flags (logior (if clear-p 1 0)
                           (if swap-p 2 0)
                           (if linear-p 4 0))))
        (zerop (%foreign-call *addr-hal-shader-draw-ui-batch* sb-alien:int
                              (sb-sys:system-area-pointer ctx)
                              ((sb-alien:unsigned 64) pipe-handle)
                              ((sb-alien:unsigned 64) target-tex-handle)
                              ((sb-alien:unsigned 32) (or atlas-tex 0))
                              (sb-sys:system-area-pointer (or instances-sap (sb-sys:int-sap 0)))
                              ((sb-alien:unsigned 32) (or instance-count 0))
                              ((sb-alien:unsigned 32) flags)
                              (sb-alien:single-float (float cr 1.0f0))
                              (sb-alien:single-float (float cg 1.0f0))
                              (sb-alien:single-float (float cb 1.0f0))
                              (sb-alien:single-float (float ca 1.0f0))))))))

;;; ---------------------------------------------------------------------------
;;; Persistent Disk GLSL Program Binary Cache (Pure-CL SHA-256 + Atomic Write)
;;; ---------------------------------------------------------------------------

(defvar *egl-shader-binary-cache-p* t
  "When non-NIL, EGL-SHADER-COMPILE, EGL-SHADER-COMPILE-PIPELINE, and
EGL-SHADER-COMPILE-COMPUTE transparently cache compiled driver program binaries
on disk under EGL-SHADER-BINARY-CACHE-DIR keyed by renderer string and source hash.")

(defvar *egl-shader-binary-cache-dir* nil
  "Optional pathname override for the persistent GLSL program binary cache
directory. When NIL, uses $XDG_CACHE_HOME/generix/shaders/ or ~/.cache/generix/shaders/.")

(defvar *binary-cache-seq* 0)

(defparameter *sha256-k*
  (make-array 64
              :element-type '(unsigned-byte 32)
              :initial-contents
              '(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
                #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
                #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
                #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
                #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
                #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
                #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
                #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2)))

(declaim (inline %rotr32 %add32))
(defun %rotr32 (x n)
  (declare (type (unsigned-byte 32) x)
           (type (integer 0 31) n))
  (logand #xFFFFFFFF (logior (ash x (- n)) (ash x (- 32 n)))))

(defun %add32 (a b)
  (declare (type (unsigned-byte 32) a b))
  (logand #xFFFFFFFF (+ a b)))

(defun %sha256-hex (octets)
  "Compute the lowercase 64-char SHA-256 hex digest of simple-array (unsigned-byte 8) OCTETS."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (let* ((len (length octets))
         (bit-len (* len 8))
         (pad-len (let ((rem (mod (+ len 9) 64)))
                    (+ len 9 (if (zerop rem) 0 (- 64 rem)))))
         (msg (make-array pad-len :element-type '(unsigned-byte 8) :initial-element 0))
         (w (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
         (k *sha256-k*)
         (h0 #x6a09e667) (h1 #xbb67ae85) (h2 #x3c6ef372) (h3 #xa54ff53a)
         (h4 #x510e527f) (h5 #x9b05688c) (h6 #x1f83d9ab) (h7 #x5be0cd19))
    (declare (type (simple-array (unsigned-byte 32) (64)) w k)
             (type (unsigned-byte 32) h0 h1 h2 h3 h4 h5 h6 h7))
    (replace msg octets)
    (setf (aref msg len) #x80)
    (dotimes (i 8)
      (setf (aref msg (- pad-len 1 i)) (ldb (byte 8 (* i 8)) bit-len)))
    (loop for off from 0 below pad-len by 64 do
      (dotimes (i 16)
        (let ((j (+ off (* i 4))))
          (setf (aref w i)
                (logior (ash (aref msg j) 24)
                        (ash (aref msg (+ j 1)) 16)
                        (ash (aref msg (+ j 2)) 8)
                        (aref msg (+ j 3))))))
      (loop for i from 16 below 64 do
        (let* ((w15 (aref w (- i 15)))
               (w2 (aref w (- i 2)))
               (s0 (logxor (%rotr32 w15 7) (%rotr32 w15 18) (ash w15 -3)))
               (s1 (logxor (%rotr32 w2 17) (%rotr32 w2 19) (ash w2 -10))))
          (setf (aref w i) (%add32 (%add32 (aref w (- i 16)) s0)
                                   (%add32 (aref w (- i 7)) s1)))))
      (let ((a h0) (b h1) (c h2) (d h3) (e h4) (f h5) (g h6) (h h7))
        (declare (type (unsigned-byte 32) a b c d e f g h))
        (dotimes (i 64)
          (let* ((s1 (logxor (%rotr32 e 6) (%rotr32 e 11) (%rotr32 e 25)))
                 (ch (logxor (logand e f) (logand (logand #xFFFFFFFF (lognot e)) g)))
                 (temp1 (%add32 (%add32 (%add32 h s1) ch) (%add32 (aref k i) (aref w i))))
                 (s0 (logxor (%rotr32 a 2) (%rotr32 a 13) (%rotr32 a 22)))
                 (maj (logxor (logand a b) (logand a c) (logand b c)))
                 (temp2 (%add32 s0 maj)))
            (setf h g g f f e e (%add32 d temp1)
                  d c c b b a a (%add32 temp1 temp2))))
        (setf h0 (%add32 h0 a) h1 (%add32 h1 b) h2 (%add32 h2 c) h3 (%add32 h3 d)
              h4 (%add32 h4 e) h5 (%add32 h5 f) h6 (%add32 h6 g) h7 (%add32 h7 h))))
    (format nil "~8,'0x~8,'0x~8,'0x~8,'0x~8,'0x~8,'0x~8,'0x~8,'0x"
            h0 h1 h2 h3 h4 h5 h6 h7)))

(defun egl-shader-binary-cache-dir ()
  "Return the directory pathname used for persistent compiled GLSL program
binaries ($XDG_CACHE_HOME/generix/shaders/ or ~/.cache/generix/shaders/, or
*EGL-SHADER-BINARY-CACHE-DIR* when bound)."
  (cond
    (*egl-shader-binary-cache-dir*
     (uiop:ensure-directory-pathname *egl-shader-binary-cache-dir*))
    (t
     (let ((xdg (uiop:getenv "XDG_CACHE_HOME")))
       (if (and xdg (plusp (length xdg)))
           (merge-pathnames "generix/shaders/" (uiop:ensure-directory-pathname xdg))
           (merge-pathnames ".cache/generix/shaders/" (user-homedir-pathname)))))))

(defun egl-shader-clear-binary-cache ()
  "Delete all cached GLSL program binaries (.gxsb) in EGL-SHADER-BINARY-CACHE-DIR.
Returns the number of cache files removed."
  (let* ((dir (egl-shader-binary-cache-dir))
         (pattern (merge-pathnames "*.gxsb" dir))
         (removed 0))
    (when (probe-file dir)
      (dolist (p (directory pattern))
        (when (ignore-errors (delete-file p) t)
          (incf removed))))
    removed))

(defun %binary-cache-path (stage-tag source-a &optional source-b)
  (let* ((renderer (or (glisp.egl:egl-renderer-info) "unknown"))
         (key-str (if source-b
                      (format nil "gxsb-v1~%~A~%~A~%~A~%---~%~A"
                              renderer stage-tag source-a source-b)
                      (format nil "gxsb-v1~%~A~%~A~%~A"
                              renderer stage-tag source-a)))
         (hex (%sha256-hex (sb-ext:string-to-octets key-str :external-format :utf-8))))
    (merge-pathnames (format nil "~A.gxsb" hex) (egl-shader-binary-cache-dir))))

(defun %read-u32-le (octets off)
  (logior (aref octets off)
          (ash (aref octets (+ off 1)) 8)
          (ash (aref octets (+ off 2)) 16)
          (ash (aref octets (+ off 3)) 24)))

(defun %write-u32-le (octets off val)
  (setf (aref octets off)       (ldb (byte 8 0) val)
        (aref octets (+ off 1)) (ldb (byte 8 8) val)
        (aref octets (+ off 2)) (ldb (byte 8 16) val)
        (aref octets (+ off 3)) (ldb (byte 8 24) val)))

(defun %binary-cache-try-load (path)
  "Try loading a cached GL program binary from PATH. Returns PROG-ID on hit or NIL on miss/invalid."
  (when (probe-file path)
    (let ((raw (ignore-errors
                 (with-open-file (in path :direction :input :element-type '(unsigned-byte 8))
                   (let* ((n (file-length in))
                          (buf (and (integerp n) (>= n 16)
                                    (make-array n :element-type '(unsigned-byte 8)))))
                     (when (and buf (= n (read-sequence buf in)))
                       buf))))))
      (when (and raw
                 (= (aref raw 0) #x47) (= (aref raw 1) #x58)
                 (= (aref raw 2) #x53) (= (aref raw 3) #x42)
                 (= (%read-u32-le raw 4) 1))
        (let* ((fmt (%read-u32-le raw 8))
               (plen (%read-u32-le raw 12)))
          (when (and (plusp plen) (= (+ 16 plen) (length raw)))
            (let ((payload (make-array plen :element-type '(unsigned-byte 8))))
              (replace payload raw :start2 16)
              (let ((pid (glisp.egl:egl-load-program-binary fmt payload)))
                (when (and (integerp pid) (plusp pid))
                  (return-from %binary-cache-try-load pid)))))))
      ;; Corrupt or driver-rejected stale binary: evict cleanly.
      (ignore-errors (delete-file path)))
    nil))

(defun %binary-cache-store (path prog-id)
  "Extract and atomically write PROG-ID's driver binary to PATH (best-effort)."
  (ignore-errors
    (multiple-value-bind (fmt payload) (glisp.egl:egl-get-program-binary prog-id)
      (when (and fmt payload (plusp (length payload)))
        (ensure-directories-exist path)
        (let* ((plen (length payload))
               (buf (make-array (+ 16 plen) :element-type '(unsigned-byte 8)))
               (tmp (merge-pathnames
                     (format nil "~A.tmp.~D.~D"
                             (pathname-name path)
                             (sb-posix:getpid)
                             (incf *binary-cache-seq*))
                     (make-pathname :name nil :type nil :defaults path))))
          (setf (aref buf 0) #x47 (aref buf 1) #x58
                (aref buf 2) #x53 (aref buf 3) #x42)
          (%write-u32-le buf 4 1)
          (%write-u32-le buf 8 fmt)
          (%write-u32-le buf 12 plen)
          (replace buf payload :start1 16)
          (unwind-protect
               (progn
                 (with-open-file (out tmp :direction :output
                                          :element-type '(unsigned-byte 8)
                                          :if-exists :supersede)
                   (write-sequence buf out))
                 (rename-file tmp path))
            (when (probe-file tmp)
              (ignore-errors (delete-file tmp)))))))))

(defun %compile-with-binary-cache (stage-tag source-a source-b compile-fn)
  (let* ((use-cache (and *egl-shader-binary-cache-p*
                         (glisp.egl:egl-program-binary-p)))
         (cache-path (and use-cache (%binary-cache-path stage-tag source-a source-b))))
    (when cache-path
      (let ((cached-pid (%binary-cache-try-load cache-path)))
        (when cached-pid
          (return-from %compile-with-binary-cache (values cached-pid nil)))))
    (multiple-value-bind (pid err) (funcall compile-fn)
      (when (and cache-path (integerp pid) (plusp pid))
        (%binary-cache-store cache-path pid))
      (values pid err))))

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

(defun egl-shader-float-targets-p ()
  "Return T when the standalone EGL shim supports floating-point color FBO
targets (:RGBA16F, :RGBA32F, :R32F, :RG16F)."
  (glisp.egl:egl-float-targets-p))

(defun egl-shader-dmabuf-export-p ()
  "Return T when the standalone EGL shim supports zero-copy Linux DMA-BUF export
of offscreen FBO targets via EGL-SHADER-TARGET-EXPORT-DMABUF."
  (glisp.egl:egl-dmabuf-export-p))

(defun egl-shader-program-binary-p ()
  "Return T when the standalone EGL shim supports GL program binary caching
\(GL_OES_get_program_binary / GLES 3.0)."
  (glisp.egl:egl-program-binary-p))

(defun egl-shader-instancing-p ()
  "Return T when the standalone EGL shim supports hardware instanced vertex +
fragment drawing (glDrawArraysInstanced / glVertexAttribDivisor)."
  (glisp.egl:egl-instancing-p))

(defun egl-shader-compute-p ()
  "Return T when the standalone EGL shim supports OpenGL ES 3.1+ compute shaders
and Shader Storage Buffer Objects (SSBOs)."
  (glisp.egl:egl-compute-p))

(defun egl-shader-begin-batch ()
  "Bind the standalone EGL context once for a batch of GPU operations (nestable).
Pair with EGL-SHADER-END-BATCH or prefer WITH-EGL-SHADER-BATCH."
  (glisp.egl:egl-begin-batch))

(defun egl-shader-end-batch ()
  "Release one nesting level of EGL-SHADER-BEGIN-BATCH, unbinding the EGL context
when the outermost batch finishes."
  (glisp.egl:egl-end-batch))

(defmacro with-egl-shader-batch (() &body body)
  "Execute BODY with the standalone EGL context held current for the entire block,
eliminating per-call eglMakeCurrent churn across multi-pass renders, texture
uploads, compute dispatches, and readbacks."
  `(glisp.egl:with-egl-batch () ,@body))

(defun egl-shader-compile (frag-glsl)
  "Compile fragment shader source FRAG-GLSL using the standalone surfaceless
EGL/GLES shim, transparently using the persistent disk program binary cache when
*EGL-SHADER-BINARY-CACHE-P* is true. Returns (VALUES PROG-ID NIL) on success,
or (VALUES NIL ERROR-STRING) on failure."
  (if (stringp frag-glsl)
      (%compile-with-binary-cache "frag" frag-glsl nil
                                  (lambda () (glisp.egl:egl-compile frag-glsl)))
      (glisp.egl:egl-compile frag-glsl)))

(defun egl-shader-compile-pipeline (vert-glsl frag-glsl)
  "Compile and link a custom vertex + fragment GLSL shader pipeline on the
standalone EGL shim, using the persistent disk program binary cache when enabled.
Returns (VALUES PROG-ID NIL) on success, or (VALUES NIL ERROR-STRING) on failure."
  (if (and (stringp vert-glsl) (stringp frag-glsl))
      (%compile-with-binary-cache "pipe" vert-glsl frag-glsl
                                  (lambda () (glisp.egl:egl-compile-pipeline vert-glsl frag-glsl)))
      (glisp.egl:egl-compile-pipeline vert-glsl frag-glsl)))

(defun egl-shader-compile-compute (comp-glsl)
  "Compile and link an OpenGL ES 3.10 compute shader on the standalone EGL shim,
using the persistent disk program binary cache when enabled.
Returns (VALUES PROG-ID NIL) on success, or (VALUES NIL ERROR-STRING) on failure."
  (if (stringp comp-glsl)
      (%compile-with-binary-cache "comp" comp-glsl nil
                                  (lambda () (glisp.egl:egl-compile-compute comp-glsl)))
      (glisp.egl:egl-compile-compute comp-glsl)))

(defun egl-shader-get-program-binary (prog-id)
  "Extract the driver-compiled binary of PROG-ID as (VALUES FORMAT OCTETS), or
\(VALUES NIL NIL) if program binaries are unsupported."
  (glisp.egl:egl-get-program-binary prog-id))

(defun egl-shader-load-program-binary (format octets)
  "Recreate a compiled GL program directly from FORMAT and OCTETS previously
returned by EGL-SHADER-GET-PROGRAM-BINARY. Returns PROG-ID or NIL if rejected."
  (glisp.egl:egl-load-program-binary format octets))

(defun egl-shader-destroy-program (prog-id)
  "Delete a compiled GL program PROG-ID previously returned by EGL-SHADER-COMPILE,
EGL-SHADER-COMPILE-PIPELINE, or EGL-SHADER-COMPILE-COMPUTE."
  (glisp.egl:egl-destroy-program prog-id))

(defun egl-shader-create-texture (width height &key (filter :linear) (format :rgba8))
  "Allocate an empty persistent WIDTH x HEIGHT GL_TEXTURE_2D with FILTER
\(:LINEAR or :NEAREST) and FORMAT (:RGBA8, :RGBA16F, :RGBA32F, :R32F, or :RG16F)
for zero-allocation in-place updates via EGL-SHADER-UPDATE-CANVAS or EGL-SHADER-UPDATE-F32."
  (glisp.egl:egl-create-texture width height :filter filter :format format))

(defun egl-shader-update-canvas (tex-id canvas)
  "Update an existing GL texture TEX-ID in place (via glTexSubImage2D, zero malloc)
from Generix RGBA-CANVAS at its physical HiDPI pixel dimensions. Returns T or NIL."
  (when (and tex-id canvas)
    (glisp.egl:egl-update-bgra-sap tex-id
                                   (generix.canvas:canvas-sap canvas)
                                   (generix.canvas:canvas-pixel-width canvas)
                                   (generix.canvas:canvas-pixel-height canvas)
                                   (generix.canvas:canvas-stride canvas))))

(defun egl-shader-update-f32 (tex-id floats width height &key (format :rgba32f))
  "Upload single-float vector FLOATS into floating-point GL texture TEX-ID
\(WIDTH x HEIGHT, FORMAT :RGBA32F, :RGBA16F, :R32F, or :RG16F) for GPU LUTs or simulation state."
  (glisp.egl:egl-update-f32 tex-id floats width height :format format))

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

(defun egl-shader-target-create (width height &key (filter :linear) (format :rgba8) mipmaps (attachments 1))
  "Allocate an offscreen FBO render target of WIDTH x HEIGHT pixels in the
standalone EGL shim for multi-pass, ping-pong, HDR/float (:RGBA16F, :RGBA32F,
:R32F, :RG16F), MRT (ATTACHMENTS 1..4), or mipmapped rendering."
  (glisp.egl:egl-target-create width height
                               :filter filter
                               :format format
                               :mipmaps mipmaps
                               :attachments attachments))

(defun egl-shader-target-destroy (target-id)
  "Destroy an offscreen FBO render target TARGET-ID allocated by EGL-SHADER-TARGET-CREATE."
  (glisp.egl:egl-target-destroy target-id))

(defun egl-shader-target-texture (target-id &key (attachment 0))
  "Return the GL texture ID backing color ATTACHMENT (default 0) of offscreen
FBO target TARGET-ID so it can be passed as a :SAMPLER2D uniform to subsequent passes."
  (glisp.egl:egl-target-texture target-id :attachment attachment))

(defun egl-shader-target-generate-mipmaps (target-id)
  "Generate hardware mipmap levels for mipmap-enabled offscreen target TARGET-ID."
  (glisp.egl:egl-target-generate-mipmaps target-id))

(defun egl-shader-target-export-dmabuf (target-id &key (attachment 0))
  "Export ATTACHMENT (default 0) of offscreen target TARGET-ID as a Linux DMA-BUF.
Returns (VALUES FD FOURCC STRIDE OFFSET MODIFIER WIDTH HEIGHT) on success, or NIL
if unsupported. Caller owns FD and must close it."
  (glisp.egl:egl-target-export-dmabuf target-id :attachment attachment))

(defun egl-shader-render-to-target (prog-id target-id time-sec scale &optional uniforms)
  "Render compiled shader PROG-ID into offscreen FBO target TARGET-ID without
CPU readback. Returns T on success or NIL on failure."
  (glisp.egl:egl-render-to-target prog-id target-id time-sec scale :uniforms uniforms))

(defun egl-shader-readback-to-canvas (target-id canvas)
  "Synchronously read pixels from offscreen FBO target TARGET-ID into Generix
RGBA-CANVAS (premultiplied BGRA8888). Returns T on success or NIL on failure."
  (when (and target-id canvas)
    (glisp.egl:egl-readback-target-sap target-id
                                       (generix.canvas:canvas-sap canvas)
                                       (generix.canvas:canvas-stride canvas)
                                       :format :bgra-premul)))

(defun egl-shader-readback-async-to-canvas (target-id canvas)
  "Perform double-buffered asynchronous PBO readback from offscreen FBO target
TARGET-ID into Generix RGBA-CANVAS (premultiplied BGRA8888). Returns :READY when
the previous frame's completed pixels were copied, :PRIMED on the initial frame
while the first PBO DMA is in flight, or NIL on error."
  (when (and target-id canvas)
    (glisp.egl:egl-readback-target-async-sap target-id
                                             (generix.canvas:canvas-sap canvas)
                                             (generix.canvas:canvas-stride canvas)
                                             :format :bgra-premul)))

(defun egl-shader-readback-f32 (target-id width height &key (attachment 0))
  "Read floating-point pixels (WIDTH x HEIGHT x 4 floats) from ATTACHMENT
\(default 0) of float FBO target TARGET-ID into a fresh (SIMPLE-ARRAY SINGLE-FLOAT (*))."
  (glisp.egl:egl-readback-target-f32 target-id width height :attachment attachment))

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

(defun egl-shader-create-ssbo (byte-size &key initial-data)
  "Allocate an OpenGL ES 3.1+ Shader Storage Buffer Object (SSBO) of BYTE-SIZE
bytes, optionally initialized from INITIAL-DATA (octet, single-float, or u32 vector).
Returns a positive SSBO ID or NIL."
  (glisp.egl:egl-create-ssbo byte-size :initial-data initial-data))

(defun egl-shader-upload-ssbo (ssbo-id data &key (byte-offset 0))
  "Upload octet, single-float, or (unsigned-byte 32) vector DATA into SSBO-ID
starting at BYTE-OFFSET. Returns T on success or NIL on failure."
  (glisp.egl:egl-upload-ssbo ssbo-id data :byte-offset byte-offset))

(defun egl-shader-read-ssbo-f32 (ssbo-id count &key (byte-offset 0) out)
  "Read COUNT single-floats from SSBO-ID starting at BYTE-OFFSET into OUT or a
fresh (SIMPLE-ARRAY SINGLE-FLOAT (*))."
  (glisp.egl:egl-read-ssbo-f32 ssbo-id count :byte-offset byte-offset :out out))

(defun egl-shader-read-ssbo-u32 (ssbo-id count &key (byte-offset 0) out)
  "Read COUNT (unsigned-byte 32) words from SSBO-ID starting at BYTE-OFFSET into
OUT or a fresh (SIMPLE-ARRAY (UNSIGNED-BYTE 32) (*))."
  (glisp.egl:egl-read-ssbo-u32 ssbo-id count :byte-offset byte-offset :out out))

(defun egl-shader-destroy-ssbo (ssbo-id)
  "Destroy an SSBO previously allocated by EGL-SHADER-CREATE-SSBO."
  (glisp.egl:egl-destroy-ssbo ssbo-id))

(defun egl-shader-dispatch-compute (prog-id groups-x
                                    &key (groups-y 1) (groups-z 1) buffers
                                         (time 0.0f0) (scale 1.0f0) uniforms)
  "Dispatch compute shader PROG-ID over (GROUPS-X GROUPS-Y GROUPS-Z) workgroups
with optional UNIFORMS and BUFFERS binding pairs ((BINDING . SSBO-ID) ...).
Automatically issues a shader-storage + vertex-attrib memory barrier. Returns T or NIL."
  (glisp.egl:egl-dispatch-compute prog-id groups-x
                                  :groups-y groups-y :groups-z groups-z
                                  :buffers buffers
                                  :time time :scale scale :uniforms uniforms))

(defun egl-shader-create-mesh (attrs)
  "Create a VAO mesh binding vertex and/or per-instance attribute buffers.
ATTRS is a list of plists (:LOCATION N :COMPONENTS 1..4 :BUFFER BUFFER-ID
:STRIDE S :OFFSET O :DIVISOR D), supporting zero-copy SSBO instance buffers.
Returns a positive MESH-ID or NIL."
  (glisp.egl:egl-create-mesh attrs))

(defun egl-shader-destroy-mesh (mesh-id)
  "Destroy a mesh previously created by EGL-SHADER-CREATE-MESH."
  (glisp.egl:egl-destroy-mesh mesh-id))

(defun egl-shader-draw-instanced (prog-id mesh-id target-id vertex-count instance-count
                                  &key (mode :triangles) (time 0.0f0) (scale 1.0f0)
                                       uniforms clear (blend :none))
  "Draw INSTANCE-COUNT instances of VERTEX-COUNT vertices from MESH-ID using
vertex+fragment pipeline PROG-ID into offscreen FBO TARGET-ID with optional
MODE (:TRIANGLES, :TRIANGLE-STRIP, :LINES, :POINTS), CLEAR color sequence,
BLEND (:NONE, :ALPHA, :ADDITIVE), and UNIFORMS. Returns T or NIL."
  (glisp.egl:egl-draw-instanced prog-id mesh-id target-id vertex-count instance-count
                                :mode mode :time time :scale scale
                                :uniforms uniforms :clear clear :blend blend))

(defun egl-shader-shutdown ()
  "Destroy the standalone surfaceless EGL/GLES context and release its GPU
resources. Safe to call repeatedly; subsequent EGL-SHADER-* calls lazily
re-create a fresh context."
  (glisp.egl:egl-shutdown))
