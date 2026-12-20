;;;; GPU Shader Pipeline Tests (Tier 0 wlroots FBO ABI + Headless EGL/GLES3 Shim)
;;;;
;;;; Run via: make test-shader-gpu
;;;; Requires: build/libhal_mock.so, build/libhal_wlroots.so, build/libglisp_egl.so

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system "generix/base")
  (unless (find-package :generix.shader-hal)
    (load (merge-pathnames "lisp/shader-hal.lisp" root))))

(defpackage #:generix.shader-gpu-test
  (:use #:cl #:generix.test-helpers #:generix.hal #:generix.canvas #:generix.shader-hal))

(in-package #:generix.shader-gpu-test)

(defparameter *test-file* (or *load-truename* *compile-file-truename*))

(defun canvas-pixel-rgba (canvas x y)
  "Read pixel (X, Y) from premultiplied BGRA8888 RGBA-CANVAS as (VALUES R G B A)."
  (let* ((sap (canvas-sap canvas))
         (stride (canvas-stride canvas))
         (off (+ (* y stride) (* x 4))))
    (values (sb-sys:sap-ref-8 sap (+ off 2))  ; R
            (sb-sys:sap-ref-8 sap (+ off 1))  ; G
            (sb-sys:sap-ref-8 sap (+ off 0))  ; B
            (sb-sys:sap-ref-8 sap (+ off 3))))) ; A

(defun near-u8-p (actual expected &optional (tol 4))
  (<= (abs (- actual expected)) tol))

(defparameter *gradient-frag-es300*
  "#version 300 es
precision highp float;
in vec2 v_uv;
out vec4 out_color;
void main() {
    out_color = vec4(v_uv.x, 0.0, v_uv.y, 1.0);
}
")

(defparameter *invalid-frag-es300*
  "#version 300 es
precision highp float;
in vec2 v_uv;
out vec4 out_color;
void main() {
    out_color = this_symbol_does_not_exist + vec4(1.0);
}
")

(defparameter *uniforms-frag-es300*
  "#version 300 es
precision highp float;
in vec2 v_uv;
uniform vec2 u_resolution;
uniform float u_time;
uniform float u_scale;
uniform float u_f;
uniform int u_i;
uniform vec2 u_v2;
uniform vec3 u_v3;
uniform vec4 u_v4;
out vec4 out_color;
void main() {
    float r = clamp(u_time * 0.1 + u_f + u_v2.x, 0.0, 1.0);
    float g = clamp(float(u_i) * 0.1 + u_v3.y + u_v4.g, 0.0, 1.0);
    float b = clamp(u_scale * 0.1 + u_v2.y + u_v3.z + u_v4.b + (u_resolution.x > 0.0 ? 0.05 : 0.0), 0.0, 1.0);
    out_color = vec4(r, g, b, u_v4.a);
}
")

(defparameter *sampler-invert-frag-es300*
  "#version 300 es
precision highp float;
in vec2 v_uv;
uniform sampler2D u_tex;
out vec4 out_color;
void main() {
    vec4 c = texture(u_tex, v_uv);
    out_color = vec4(1.0 - c.r, 1.0 - c.g, 1.0 - c.b, 1.0);
}
")

(defun run-wlroots-pixman-child ()
  "Verify libhal_wlroots.so with c/hal_shader.c linked runs cleanly under WLR_RENDERER=pixman."
  (with-checks ("Shader GPU (wlroots pixman child)")
    (load-hal-library "build/libhal_wlroots.so")
    (let ((be (make-c-hal-backend :headless-p t :width 320 :height 240 :refresh-hz 60)))
      (unwind-protect
           (progn
             (backend-start be)
             (run-check "wlroots Pixman reports hal-shader-supported-p = NIL and gles-version = 0"
               (and (null (hal-shader-supported-p be))
                    (= 0 (hal-shader-gles-version be))
                    (null (hal-shader-glsl-version be))))
             (run-check "wlroots Pixman hal-shader-compile fails cleanly with diagnostic"
               (multiple-value-bind (handle err)
                   (hal-shader-compile be *gradient-frag-es300*)
                 (and (null handle) (stringp err) (plusp (length err)))))
             (run-check "wlroots Pixman hal-shader-target-create returns NIL"
               (null (hal-shader-target-create be 64 64)))
             (run-check "wlroots Pixman hal-shader-render returns NIL"
               (null (hal-shader-render be 1 1 0.0f0 1.0f0))))
        (destroy-c-hal-backend be)))))

(defun run-main-suite ()
  (with-checks ("Shader GPU Pipeline")
    ;; 1. Headless EGL/GLES3 availability and renderer info
    (run-check "egl-shader-available-p succeeds under headless Mesa EGL"
      (egl-shader-available-p))

    (let ((info (egl-shader-renderer-info)))
      (format t "~&[INFO] EGL shader renderer: ~A~%" info)
      (run-check "egl-shader-renderer-info returns non-empty renderer string"
        (and (stringp info) (plusp (length info)))))

    ;; 2. Valid compilation & real Mesa error reporting on invalid GLSL
    (let ((grad-prog nil))
      (unwind-protect
           (progn
             (run-check "egl-shader-compile compiles valid #version 300 es gradient shader"
               (multiple-value-bind (prog err) (egl-shader-compile *gradient-frag-es300*)
                 (setf grad-prog prog)
                 (and (integerp prog) (plusp prog) (null err))))

             (run-check "egl-shader-compile rejects invalid GLSL with real Mesa error log"
               (multiple-value-bind (prog err) (egl-shader-compile *invalid-frag-es300*)
                 (and (null prog)
                      (stringp err)
                      (> (length err) 5))))

             ;; 3. Top-left UV orientation + BGRA swizzle pixel verification
             (let ((canvas (make-rgba-canvas 64 64)))
               (unwind-protect
                    (progn
                      (run-check "gradient shader renders into 64x64 rgba-canvas"
                        (and grad-prog
                             (egl-shader-render-to-canvas grad-prog canvas 0.0f0 1.0f0)))
                      (multiple-value-bind (r g b a) (canvas-pixel-rgba canvas 0 0)
                        (run-check (format nil "top-left (0,0) is black (got ~D,~D,~D,~D)" r g b a)
                          (and (near-u8-p r 0 8) (near-u8-p g 0 2)
                               (near-u8-p b 0 8) (= a 255))))
                      (multiple-value-bind (r g b a) (canvas-pixel-rgba canvas 63 0)
                        (run-check (format nil "top-right (63,0) is red (got ~D,~D,~D,~D)" r g b a)
                          (and (near-u8-p r 255 8) (near-u8-p g 0 2)
                               (near-u8-p b 0 8) (= a 255))))
                      (multiple-value-bind (r g b a) (canvas-pixel-rgba canvas 0 63)
                        (run-check (format nil "bottom-left (0,63) is blue (got ~D,~D,~D,~D)" r g b a)
                          (and (near-u8-p r 0 8) (near-u8-p g 0 2)
                               (near-u8-p b 255 8) (= a 255))))
                      (multiple-value-bind (r g b a) (canvas-pixel-rgba canvas 63 63)
                        (run-check (format nil "bottom-right (63,63) is magenta (got ~D,~D,~D,~D)" r g b a)
                          (and (near-u8-p r 255 8) (near-u8-p g 0 2)
                               (near-u8-p b 255 8) (= a 255)))))
                 (destroy-rgba-canvas canvas))))
        (when grad-prog (egl-shader-destroy-program grad-prog))))

    ;; 4a. Scalar + vector uniform binding (u_time, u_scale, float, int, vec2, vec3, vec4)
    (let ((u-prog nil)
          (canvas (make-rgba-canvas 32 32)))
      (unwind-protect
           (progn
             (multiple-value-bind (prog err) (egl-shader-compile *uniforms-frag-es300*)
               (declare (ignore err))
               (setf u-prog prog))
             (run-check "uniforms test shader compiles"
               (and (integerp u-prog) (plusp u-prog)))
             (let ((uniforms (shader-uniform-value
                              '(("u_f"  :float 0.25)
                                ("u_i"  :int   3)
                                ("u_v2" :vec2  #(0.15 0.10))
                                ("u_v3" :vec3  (0.0 0.20 0.15))
                                ("u_v4" :vec4  #(0.0 0.10 0.20 1.0))))))
               ;; Expected:
               ;;   r = 2.0*0.1 + 0.25 + 0.15 = 0.60 -> ~153
               ;;   g = 3*0.1   + 0.20 + 0.10 = 0.60 -> ~153
               ;;   b = 2.0*0.1 + 0.10 + 0.15 + 0.20 + 0.05 = 0.70 -> ~179
               ;;   a = 1.0 -> 255
               (run-check "uniforms shader renders with all uniform types"
                 (and u-prog
                      (egl-shader-render-to-canvas u-prog canvas 2.0f0 2.0f0 uniforms)))
               (multiple-value-bind (r g b a) (canvas-pixel-rgba canvas 16 16)
                 (run-check (format nil "all scalar/vec uniforms match expected RGB (got ~D,~D,~D,~D)" r g b a)
                   (and (near-u8-p r 153 4)
                        (near-u8-p g 153 4)
                        (near-u8-p b 179 4)
                        (= a 255))))))
        (destroy-rgba-canvas canvas)
        (when u-prog (egl-shader-destroy-program u-prog))))

    ;; 4b. sampler2D texture upload & sampling test
    (let ((samp-prog nil)
          (tex-id nil)
          (src (make-rgba-canvas 32 32))
          (dst (make-rgba-canvas 32 32)))
      (unwind-protect
           (progn
             ;; Top half: R=240, G=20, B=10, A=255 (#xF0140AFF)
             ;; Bottom half: R=10, G=220, B=30, A=255 (#x0ADC1EFF)
             (canvas-fill-rect src 0 0 32 16 #xF0140AFF)
             (canvas-fill-rect src 0 16 32 16 #x0ADC1EFF)
             (setf tex-id (egl-shader-upload-canvas src))
             (multiple-value-bind (prog err) (egl-shader-compile *sampler-invert-frag-es300*)
               (declare (ignore err))
               (setf samp-prog prog))
             (run-check "egl-shader-upload-canvas and sampler2D shader succeed"
               (and (integerp tex-id) (plusp tex-id)
                    (integerp samp-prog) (plusp samp-prog)))
             (let ((uniforms (list (shader-uniform-value "u_tex" :sampler2d tex-id))))
               (run-check "sampler2D invert shader renders to destination canvas"
                 (egl-shader-render-to-canvas samp-prog dst 0.0f0 1.0f0 uniforms))
               (multiple-value-bind (r g b a) (canvas-pixel-rgba dst 16 4)
                 (run-check (format nil "sampler2D top half inverted accurately (got ~D,~D,~D,~D)" r g b a)
                   (and (near-u8-p r 15 4)
                        (near-u8-p g 235 4)
                        (near-u8-p b 245 4)
                        (= a 255))))
               (multiple-value-bind (r g b a) (canvas-pixel-rgba dst 16 28)
                 (run-check (format nil "sampler2D bottom half inverted accurately (got ~D,~D,~D,~D)" r g b a)
                   (and (near-u8-p r 245 4)
                        (near-u8-p g 35 4)
                        (near-u8-p b 225 4)
                        (= a 255))))))
        (when tex-id (egl-shader-destroy-texture tex-id))
        (when samp-prog (egl-shader-destroy-program samp-prog))
        (destroy-rgba-canvas src)
        (destroy-rgba-canvas dst)))

    ;; 4c. In-place glTexSubImage2D canvas update, GL_NEAREST, offscreen FBO target & keyword uniform names
    (let ((tex (egl-shader-create-texture 16 16 :filter :nearest))
          (tgt (egl-shader-target-create 16 16 :filter :nearest))
          (prog nil)
          (src (make-rgba-canvas 16 16))
          (dst (make-rgba-canvas 16 16)))
      (unwind-protect
           (progn
             (canvas-fill-rect src 0 0 16 16 #x20D040FF)
             (multiple-value-bind (p err) (egl-shader-compile *sampler-invert-frag-es300*)
               (declare (ignore err))
               (setf prog p))
             (let* ((u-norm (shader-uniform-value :u-tex :sampler2d tex))
                    (upd-ok (and tex (egl-shader-update-canvas tex src)))
                    (ren-ok (and prog tgt upd-ok
                                 (egl-shader-render-to-target prog tgt 0.0f0 1.0f0 (list u-norm))))
                    (rb-ok  (and ren-ok (egl-shader-readback-to-canvas tgt dst))))
               (run-check "egl-shader-create-texture + update-canvas + target render + readback + :u-tex normalization"
                 (and (string= (first u-norm) "u_tex")
                      (egl-shader-gles3-p)
                      (eq (egl-shader-glsl-version) :es300)
                      (integerp (egl-shader-target-texture tgt))
                      (plusp (egl-shader-target-texture tgt))
                      upd-ok ren-ok rb-ok
                      (multiple-value-bind (r g b a) (canvas-pixel-rgba dst 8 8)
                        (and (near-u8-p r 223 4)
                             (near-u8-p g 47 4)
                             (near-u8-p b 191 4)
                             (= a 255)))))))
        (when tex (egl-shader-destroy-texture tex))
        (when tgt (egl-shader-target-destroy tgt))
        (when prog (egl-shader-destroy-program prog))
        (destroy-rgba-canvas src)
        (destroy-rgba-canvas dst)))

    ;; Shutdown + clean lazy re-init check
    (run-check "egl-shader-shutdown and lazy re-init succeed"
      (and (egl-shader-shutdown)
           (egl-shader-available-p)
           (egl-shader-shutdown)))

    ;; 5. Mock HAL backend (build/libhal_mock.so)
    (load-hal-library "build/libhal_mock.so")
    (let ((mock-be (make-c-hal-backend :headless-p t :width 320 :height 240 :refresh-hz 60)))
      (unwind-protect
           (progn
             (backend-start mock-be)
             (run-check "mock HAL reports hal-shader-supported-p = NIL and gles-version = 0"
               (and (null (hal-shader-supported-p mock-be))
                    (= 0 (hal-shader-gles-version mock-be))
                    (null (hal-shader-glsl-version mock-be))))
             (run-check "mock HAL hal-shader-compile returns (VALUES NIL ERR)"
               (multiple-value-bind (handle err)
                   (hal-shader-compile mock-be *gradient-frag-es300*)
                 (and (null handle)
                      (stringp err)
                      (search "Mock" err))))
             (run-check "mock HAL target-create/render/destroy fail safely without crash"
               (and (null (hal-shader-target-create mock-be 64 64))
                    (null (hal-shader-render mock-be 1 1 0.0f0 1.0f0))
                    (progn (hal-shader-destroy mock-be 1) t))))
        (destroy-c-hal-backend mock-be)))

    ;; 6. Headless libhal_wlroots.so under WLR_RENDERER=pixman (separate SBCL image
    ;; so libhal_mock.so and libhal_wlroots.so symbols never collide in dlopen).
    (run-check "headless libhal_wlroots.so (WLR_RENDERER=pixman) loads cleanly with hal_shader.c"
      (multiple-value-bind (out err code)
          (uiop:run-program
           (list "env" "GENERIX_SHADER_GPU_WLROOTS_CHILD=1" "WLR_RENDERER=pixman"
                 "sbcl" "--noinform" "--non-interactive"
                 "--load" (namestring *test-file*))
           :output *standard-output*
           :error-output *error-output*
           :ignore-error-status t)
        (declare (ignore out err))
        (zerop code)))

    ;; 7. Exported docstring audit for :generix.shader-hal
    (run-check "every exported symbol in :generix.shader-hal has a non-empty docstring"
      (let ((missing '())
            (count 0))
        (do-external-symbols (sym (find-package :generix.shader-hal))
          (incf count)
          (let ((doc (or (documentation sym 'function)
                         (documentation sym 'variable)
                         (documentation sym 'type))))
            (unless (and (stringp doc) (plusp (length doc)))
              (push sym missing))))
        (when missing
          (format t "~&  Missing docstrings: ~S~%" missing))
        (and (plusp count) (null missing))))))

(if (uiop:getenvp "GENERIX_SHADER_GPU_WLROOTS_CHILD")
    (run-wlroots-pixman-child)
    (run-main-suite))
