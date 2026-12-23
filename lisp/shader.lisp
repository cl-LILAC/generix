;;;; Generix Shader Bridge over cl-LILAC/glisp
;;;;
;;;; Re-exports the standalone glisp compiler, built-in shader library, and CPU
;;;; fallback under #:generix.shader (#:gx.shader) for single-source-of-truth
;;;; compatibility, and adds Generix-specific theme uniform mapping and direct
;;;; RGBA-CANVAS rendering helpers.

(defpackage #:generix.shader
  (:nicknames #:gx.shader)
  (:use #:cl #:glisp)
  (:export
   ;; Re-exported from cl-LILAC/glisp
   #:shader-compile-error
   #:shader-error-form
   #:shader-error-message
   #:shader-uniform-spec
   #:make-shader-uniform-spec
   #:shader-uniform-spec-p
   #:shader-uniform-name
   #:shader-uniform-glsl-name
   #:shader-uniform-type
   #:shader-uniform-default
   #:shader-uniform-min
   #:shader-uniform-max
   #:shader-uniform-step
   #:shader-uniform-doc
   #:shader-sampler
   #:make-shader-sampler
   #:shader-sampler-p
   #:shader-sampler-width
   #:shader-sampler-height
   #:shader-sampler-fn
   #:shader-sampler-texel-fn
   #:shader-program
   #:shader-name
   #:shader-title
   #:shader-kind
   #:shader-doc
   #:shader-animated-p
   #:shader-source-form
   #:shader-source-string
   #:shader-uniform-specs
   #:shader-glsl
   #:shader-glsl-for
   #:shader-cpu-fn
   #:shader-revision
   #:shader-last-error
   #:shader-faulted-p
   #:*shaders*
   #:*shader-functions*
   #:*shader-macros*
   #:define-shader
   #:define-shader-fn
   #:define-shader-macro
   #:shader-glsl-identifier
   #:compile-shader-glsl
   #:compile-shader-from-string
   #:find-shader
   #:list-shaders
   #:remove-shader
   #:shaders-by-kind
   #:find-shader-fn
   #:list-shader-fns
   #:shader-uniform-default-alist
   #:make-palette-uniforms
   #:shader-eval-cpu
   #:render-to-sap
   #:render-to-octets
   ;; CPU SIMD & parallel worker pool controls
   #:*cpu-render-threads*
   #:*cpu-parallel-pixel-threshold*
   #:*cpu-use-simd*
   #:shader-simd-p
   #:shutdown-cpu-workers
   ;; Vertex & compute stage specs, classes, registries & compilers
   #:shader-attribute-spec
   #:make-shader-attribute-spec
   #:shader-attribute-spec-p
   #:shader-attribute-name
   #:shader-attribute-glsl-name
   #:shader-attribute-type
   #:shader-attribute-location
   #:shader-attribute-divisor
   #:shader-varying-spec
   #:make-shader-varying-spec
   #:shader-varying-spec-p
   #:shader-varying-name
   #:shader-varying-glsl-name
   #:shader-varying-type
   #:shader-buffer-spec
   #:make-shader-buffer-spec
   #:shader-buffer-spec-p
   #:shader-buffer-name
   #:shader-buffer-glsl-name
   #:shader-buffer-element-type
   #:shader-buffer-binding
   #:shader-buffer-access
   #:vertex-shader-program
   #:vertex-shader-name
   #:vertex-shader-title
   #:vertex-shader-doc
   #:vertex-shader-attributes
   #:vertex-shader-varyings
   #:vertex-shader-uniform-specs
   #:vertex-shader-glsl
   #:*vertex-shaders*
   #:define-vertex-shader
   #:compile-vertex-glsl
   #:find-vertex-shader
   #:list-vertex-shaders
   #:remove-vertex-shader
   #:compute-shader-program
   #:compute-shader-name
   #:compute-shader-title
   #:compute-shader-doc
   #:compute-shader-local-size
   #:compute-shader-buffers
   #:compute-shader-uniform-specs
   #:compute-shader-glsl
   #:*compute-shaders*
   #:define-compute-shader
   #:compile-compute-glsl
   #:find-compute-shader
   #:list-compute-shaders
   #:remove-compute-shader
   ;; Generix-specific desktop theme & RGBA-CANVAS integration
   #:shader-theme-uniforms
   #:shader-render-to-canvas))

(in-package #:generix.shader)

(defun %theme-call (fn-name &rest args)
  (let* ((pkg (find-package '#:generix.theme))
         (sym (and pkg (find-symbol fn-name pkg))))
    (when (and sym (fboundp sym))
      (apply sym args))))

(defun shader-theme-uniforms (&optional theme &rest keys)
  "Map active (or supplied) Generix THEME colors to standard float4 uniform bindings:
:U-BASE, :U-ACCENT, :U-INK, :U-HI, and :U-LO. Accepts :SURFACE :BACKDROP (default) or :CHROME/:FINISH."
  (destructuring-bind (&key (surface :backdrop)) keys
    (let ((th (or theme (%theme-call "ACTIVE-THEME"))))
      (if th
          (let* ((chrome-p (member surface '(:chrome :finish)))
                 (base-rgba (if chrome-p
                                (or (%theme-call "THEME-CHROME-BASE" th) #xE8E3D5FF)
                                (or (%theme-call "THEME-BACKDROP-BASE" th) #xE8E3D5FF)))
                 (accent-rgba (or (%theme-call "THEME-SIGNAL-ACCENT" th)
                                  (%theme-call "THEME-ACTIVE-BASE" th)
                                  #xD44D28FF))
                 (ink-rgba (or (%theme-call "THEME-HAIRLINE" th) #x161614FF))
                 (ramp (and chrome-p (%theme-call "THEME-CHROME-RAMP" th)))
                 (hi-rgba (or (and ramp (%theme-call "BEVEL-RAMP-HI" ramp))
                              (%theme-call "ADJUST-RGBA-LUMA" base-rgba 0.28f0)
                              #xFAF8F0FF))
                 (lo-rgba (or (and ramp (%theme-call "BEVEL-RAMP-LO" ramp))
                              (%theme-call "ADJUST-RGBA-LUMA" base-rgba -0.32f0)
                              #xBFB8A6FF)))
            (make-palette-uniforms :base base-rgba
                                   :accent accent-rgba
                                   :ink ink-rgba
                                   :hi hi-rgba
                                   :lo lo-rgba))
          ;; Standalone fallback (Chroma Lithograph Stone defaults)
          (make-palette-uniforms)))))

(defun shader-render-to-canvas (shader canvas &key (time 0.0f0) uniforms (downsample 1))
  "Render compiled SHADER directly into a Generix RGBA-CANVAS using glisp's pure-CL CPU fallback.
Writes premultiplied BGRA8888 physical pixels (respecting HiDPI backing resolution and scale).
Optional integer DOWNSAMPLE (>= 1) evaluates 1 sample per NxN block for fast software previews.
Returns CANVAS."
  (let* ((pw (generix.canvas:canvas-pixel-width canvas))
         (ph (generix.canvas:canvas-pixel-height canvas))
         (stride (generix.canvas:canvas-stride canvas))
         (sap (generix.canvas:canvas-sap canvas))
         (scale (/ (float (generix.canvas:canvas-scale-fp canvas) 1.0f0) 65536.0f0)))
    (render-to-sap shader sap pw ph stride
                   :time time
                   :scale scale
                   :uniforms uniforms
                   :downsample downsample
                   :format :bgra-premul)
    canvas))
