;;;; A repeatable experiment, not a machine-dependent performance gate.
(require :asdf)
(asdf:load-asd (merge-pathnames "../generix.asd" *load-truename*))
(asdf:load-system "generix/screensaver")
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(in-package #:generix.screensaver)

(defun measure-frames (name backend draw)
  (dotimes (i 3) (funcall draw i))
  (let* ((n 32) (before (generix.test-helpers:settled-heap-bytes))
         (start (get-internal-real-time)))
    (dotimes (i n) (funcall draw i))
    (let ((elapsed (- (get-internal-real-time) start))
          (bytes (- (generix.test-helpers:settled-heap-bytes) before)))
      (format t "~12A ~7A ~7,3F ms/frame  ~9D B/frame~%"
              name backend (/ (* 1000 elapsed) n internal-time-units-per-second)
              (round bytes n)))))

(defun benchmark-scenes (w h)
  (let ((canvas (make-rgba-canvas w h)))
    (unwind-protect
         (progn
           (format t "~&~Dx~D, 32 frames after warmup, EGL includes readback~%" w h)
           (when (glisp.egl:egl-available-p)
             (format t "~A~%" (glisp.egl:egl-renderer-info)))
           (dolist (name *classics*)
             (let* ((prog (scene-program name))
                    (gpu (nth-value 1 (scene-bindings prog))))
               (measure-frames name :cpu
                 (lambda (i) (render-scene canvas 0 0 w h (* i 33) :scene name :speed :normal)))
               (when (glisp.egl:egl-available-p)
                 (multiple-value-bind (id err)
                     (glisp.egl:egl-compile
                      (sh:shader-glsl-for prog :version (if (glisp.egl:egl-gles3-p) :es300 :es100)))
                   (unless id (error "~A" err))
                   (unwind-protect
                        (measure-frames name :egl
                          (lambda (i)
                            (unless (gx.shader-hal:egl-shader-render-to-canvas
                                     id canvas (seconds (* i 33) :normal) 1.0 gpu)
                              (error "EGL draw failed for ~S" name))))
                     (glisp.egl:egl-destroy-program id)))))))
      (destroy-rgba-canvas canvas))))

(benchmark-scenes 320 180)
