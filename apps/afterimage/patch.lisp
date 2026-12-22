;;;; Corona, shader compilation, and the on-disk data format.
(in-package #:generix.afterimage)

(defparameter *corona*
"(define-shader :corona
  (:uniforms
   ((radius :float :default 0.255 :min 0.0 :max 0.48)
    (glow :float :default 0.76 :min 0.0 :max 3)
    (warp :float :default 0.35 :min 0.0 :max 2)
    (hue :float :default 0.0 :min 0.0 :max 6.28319)))
  (let* ((p (- uv 0.5))
         (xy (/ (* p u-resolution) (min (.x u-resolution) (.y u-resolution))))
         (r (length xy))
         (a (atan (.y xy) (.x xy)))
         ; Change 5.0 to 8.0, then Ctrl+Enter
         (petals 5.0)
         (spin (* 0.48 u-time))
         (angle (+ (* petals a) spin))
         (fold (sin (+ angle (* 0.7 (sin (- (* 3.0 a) spin))))))
         (curl (cos (- (* 3.0 a) (* spin 1.6))))
         (bend (* warp (+ (* 0.057 fold) (* 0.027 curl))))
         (d (- r radius bend))

         ; Ribbons of light
         (width (+ 0.047 (* 0.028 (sin (+ angle curl spin)))))
         (v (/ d width))
         (weave (+ (* 7.0 v) (* 2.1 curl) (* 2.4 fold)))
         (edge (abs (- (abs v) 0.88)))
         (ribbon (exp (* -1.25 (abs v))))
         (silk (* ribbon (+ 0.54 (* 0.46 (cos weave)))))
         (threads (pow (abs (cos (* 3.0 weave))) 12.0))
         (rim (exp (* -21.0 edge)))
         (mist (exp (* -11.0 (abs d))))

         ; Outputs used by the color pass
         (light (* glow (+ (* 0.28 mist) (* 1.45 silk)
                           (* 0.7 threads ribbon) (* 0.92 rim))))
         (ink (+ hue (* 2.0 a) (* 0.94 v) (* 0.65 fold) spin))
         (col (+ 0.53 (* 0.47 (cos (+ ink (vec3 0.0 2.2 4.3)))))))
    (vec4 (+ (vec3 0.018 0.026 0.075) (* col col light 1.55)
             (* (vec3 0.23 0.19 0.25) light light)) 1.0)))")

(defparameter *corona-links*
  '((:radius .255 :punch .085) (:glow .76 :high .9)
    (:warp .35 :bend .88) (:hue 0 nil 1)))

(defstruct mapping id spec base source depth lo hi)
(defstruct patch graph program text mappings)
(defun clamp-to (value lo hi) (min hi (max lo value)))

(defun make-links (program graph settings)
  (loop for spec in (gx.shader:shader-uniform-specs program)
        for id = (gx.shader:shader-uniform-name spec)
        for ty = (gx.shader:shader-uniform-type spec)
        for old = (assoc id settings)
        unless (and (eq ty :sampler2d) (eq id :feedback))
        collect
        (progn
          (unless (eq ty :float) (error "Use float controls or a feedback sampler2d, not ~A" ty))
          (let* ((default (or (gx.shader:shader-uniform-default spec) 0))
                 (lo (float (or (gx.shader:shader-uniform-min spec) 0) 1f0))
                 (hi (float (or (gx.shader:shader-uniform-max spec) (max 1 default)) 1f0)))
            (unless (< lo hi) (error "Check the limits for ~S" id))
            (destructuring-bind (base src depth)
                (if old (cdr old) (list default nil (* .5f0 (- hi lo))))
              (when src (signal-value graph src))
              (make-mapping :id id :spec spec :lo lo :hi hi
                            :base (clamp-to (float base 1f0) lo hi)
                            :source src :depth (number-in depth -10000 10000)))))))

(defun link-settings (patch)
  (loop for m in (patch-mappings patch) collect
    (list (mapping-id m) (mapping-base m) (mapping-source m) (mapping-depth m))))

(defun compile-patch (forms text settings)
  ;; Never install the submitted name into the global shader library.
  ;; Link the graph, the uniforms and the GPU program before touching the view.
  (let ((graph (compile-graph forms)) (gx.shader:*shaders* (make-hash-table :test #'eq)))
    (unless (and (stringp text) (<= 1 (length text) 65536)) (error "Expected GLisp under 64K"))
    (multiple-value-bind (program ok why)
        (gx.shader:compile-shader-from-string text :name :afterimage :kind :visualizer :animated-p t)
      (unless ok (error "~A" why))
      (when (> (length (gx.shader:shader-uniform-specs program)) 32) (error "At most 32 uniforms"))
      (let ((links (make-links program graph settings)))
        (when (gx.shader-hal:egl-shader-available-p)
          (multiple-value-bind (id message)
              (gx.shader-hal:egl-shader-compile
               (gx.shader:shader-glsl-for program :version (gx.shader-hal:egl-shader-glsl-version)))
            (unless (and id (plusp id)) (error "GPU rejected the shader: ~A" message))
            (gx.shader-hal:egl-shader-destroy-program id)))
        (make-patch :graph graph :text text :program program :mappings links)))))

(defun factory-patch () (compile-patch (corona-graph) *corona* *corona-links*))

(defun read-data (text)
  ;; Graphs and saved patches are data. In particular neither reader
  ;; evaluation nor constructors for arbitrary structure types are needed.
  (with-standard-io-syntax
    (let ((*read-eval* nil) (*readtable* (copy-readtable nil)))
      (set-macro-character #\# (lambda (in ch) (declare (ignore in ch))
                                 (error "Reader dispatch is disabled in patches")))
      (with-input-from-string (in text)
        (prog1 (read in) (unless (eq (read in nil in) in) (error "Expected one patch form")))))))

(defun graph-text (graph)
  (with-output-to-string (out)
    (format out ";; 48 kHz stereo | 512 frames per hop~%;; Link each input to an earlier name.~%(")
    (loop for (form . tail) on (graph-forms graph) do
      (let ((*print-case* :downcase)) (prin1 form out))
      (when tail (format out "~% ")))
    (format out ")~%")))

(defvar *patch-directory* nil)
(defun patch-directory ()
  (or *patch-directory* (merge-pathnames "generix/afterimage/" (uiop:xdg-config-home))))

(defun patch-path (name)
  (unless (and (<= 1 (length name) 40)
               (every (lambda (c) (or (alphanumericp c) (find c "-_"))) name))
    (error "Use 1-40 letters, digits, - or _ for the patch name"))
  (merge-pathnames (make-pathname :name name :type "sexp") (patch-directory)))

(defun save-patch (patch name &optional layout)
  (let ((path (patch-path name)))
    (ensure-directories-exist path)
    (uiop:with-temporary-file (:stream out :pathname tmp :directory (patch-directory)
                               :prefix ".afterimage-" :type "tmp" :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil) (*print-pretty* nil))
          (write (list :afterimage 2 (graph-forms (patch-graph patch))
                       (patch-text patch) (link-settings patch) layout) :stream out)))
      (finish-output out)
      (when (> (file-length out) 524288) (error "Patch exceeds 512 KiB"))
      (close out)
      (uiop:rename-file-overwriting-target tmp path))))

(defun load-patch (name)
  (with-open-file (in (patch-path name) :external-format :utf-8)
    (when (> (file-length in) 524288) (error "Patch exceeds 512 KiB"))
    (destructuring-bind (tag version graph text links &optional layout)
        (read-data (uiop:slurp-stream-string in))
      (unless (and (eq tag :afterimage) (member version '(1 2))) (error "Unknown patch format"))
      (unless (and (<= (length layout) 65)
                   (every (lambda (entry)
                            (destructuring-bind (id x y) entry
                              (and (or (null id) (valid-id-p id))
                                   (typep x '(integer -65536 65536))
                                   (typep y '(integer -65536 65536)))))
                          layout))
        (error "Invalid module positions"))
      (values (compile-patch graph text links) layout))))

(defclass display-view (ui-shader-view)
  ((links :initform nil :accessor links)
   (signals :initform nil :accessor signals)
   (frame :initform nil :accessor last-frame)
   (texture :initform nil :accessor texture)
   (sampler :initform nil :accessor sampler))
  (:default-initargs :playing-p t :weight 1 :min-h 120 :mouse-enabled-p t))

(defun release-view (view)
  (when (texture view) (gx.shader-hal:egl-shader-destroy-texture (texture view)))
  (when (last-frame view) (destroy-rgba-canvas (last-frame view)))
  (setf (last-frame view) nil (texture view) nil (sampler view) nil)
  (destroy-shader-view view))

(defun remember-frame (view program backend error)
  (declare (ignore program backend))
  (when (and (not error) (last-frame view) (shader-view-canvas view))
    (blit-bgra-canvas-scaled (last-frame view) (shader-view-canvas view) 0 0 640 360)))

(defun feedback (view)
  (unless (last-frame view)
    (let ((canvas (make-rgba-canvas 640 360)))
      (canvas-clear canvas #x000000ff)
      (setf (last-frame view) canvas
            (sampler view)
            (gx.shader:make-shader-sampler
             :width 640 :height 360
             :fn (lambda (u v)
                   (let* ((x (clamp-to (floor (* u 640)) 0 639))
                          (y (clamp-to (floor (* v 360)) 0 359))
                          (p (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ x (* y 640))))))
                     (vector (/ (ldb (byte 8 16) p) 255f0) (/ (ldb (byte 8 8) p) 255f0)
                             (/ (ldb (byte 8 0) p) 255f0) 1f0)))))))
  (when (gx.shader-hal:egl-shader-available-p)
    (if (texture view)
        (gx.shader-hal:egl-shader-update-canvas (texture view) (last-frame view))
        (setf (texture view) (gx.shader-hal:egl-shader-upload-canvas (last-frame view)))))
  (values (sampler view) (or (texture view) 0)))

(defun current-value (view m)
  (let ((src (mapping-source m)))
    (clamp-to (+ (mapping-base m) (if src (* (mapping-depth m) (cdr (assoc src (signals view)))) 0f0))
              (mapping-lo m) (mapping-hi m))))

(defun uniforms (view program theme)
  (declare (ignore theme))
  (let ((cpu nil) (gpu nil))
    (dolist (spec (gx.shader:shader-uniform-specs program))
      (let ((name (gx.shader:shader-uniform-name spec)) (ty (gx.shader:shader-uniform-type spec)))
        (multiple-value-bind (cv gv)
            (if (eq ty :sampler2d)
                (feedback view)
                (let ((v (current-value view (find spec (links view) :key #'mapping-spec))))
                  (values v v)))
          (push (cons name cv) cpu)
          (push (list (gx.shader:shader-uniform-glsl-name spec) ty gv) gpu))))
    (values cpu gpu)))

(defun configure-view (view patch)
  (let ((gpu (gx.shader-hal:egl-shader-available-p)) (program (patch-program patch)))
    (release-view view)
    (setf (shader-view-shader view) program
          (links view) (patch-mappings patch)
          (signals view) (loop for u across (signal-nodes (patch-graph patch))
                               collect (cons (unit-id u) 0f0))
          (shader-view-prefer-tier0-p view)
          (not (find :sampler2d (gx.shader:shader-uniform-specs program)
                     :key #'gx.shader:shader-uniform-type))
          (shader-view-uniform-fn view) #'uniforms
          (shader-view-on-render view) #'remember-frame
          (shader-view-max-width view) (if gpu 960 160)
          (shader-view-max-height view) (if gpu 640 100)
          (shader-view-fps-cap view) (if gpu 30 12))
    (shader-view-mark-dirty view)))
