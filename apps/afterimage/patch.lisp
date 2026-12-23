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
(defstruct (instrument-link (:include mapping))
  voices (motion 0f0 :type single-float))
(defun clamp-to (value lo hi) (min hi (max lo value)))

(defun make-links (program graph settings)
  (loop for spec in (gx.shader:shader-uniform-specs program)
        for id = (gx.shader:shader-uniform-name spec)
        for ty = (gx.shader:shader-uniform-type spec)
        for old = (assoc id settings)
        unless (and (eq ty :sampler2d) (member id '(:feedback :media)))
        collect
        (progn
          (unless (eq ty :float) (error "Use float controls or a feedback or media sampler2d. Found ~A" ty))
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

(defun compile-program (graph text settings)
  ;; Never install the submitted name into the global shader library.
  ;; Link the graph, the uniforms and the GPU program before touching the view.
  (let ((gx.shader:*shaders* (make-hash-table :test #'eq)))
    (unless (and (stringp text) (<= 1 (length text) 196608)) (error "The picture exceeds 192K of GLisp"))
    (multiple-value-bind (program ok why)
        (gx.shader:compile-shader-from-string text :name :afterimage :kind :visualizer :animated-p t)
      (unless ok (error "~A" why))
      (when (> (length (gx.shader:shader-uniform-specs program)) 56) (error "At most 56 controls and samplers"))
      (let ((links (make-links program graph settings)))
        (when (gx.shader-hal:egl-shader-available-p)
          (multiple-value-bind (id message)
              (gx.shader-hal:egl-shader-compile
               (gx.shader:shader-glsl-for program :version (gx.shader-hal:egl-shader-glsl-version)))
            (unless (and id (plusp id)) (error "GPU rejected the shader: ~A" message))
            (gx.shader-hal:egl-shader-destroy-program id)))
        (make-patch :graph graph :text text :program program :mappings links)))))

(defun compile-patch (forms text settings)
  (unless (and (stringp text) (<= 1 (length text) 65536)) (error "Expected GLisp under 64K"))
  (compile-program (compile-graph forms) text settings))

(defun factory-patch () (compile-patch (corona-graph) *corona* *corona-links*))

(defun read-data (text &optional sequence depth-limit)
  ;; Graphs and saved patches are data. In particular neither reader
  ;; evaluation nor constructors for arbitrary structure types are needed.
  (with-standard-io-syntax
    (let ((*read-eval* nil) (*readtable* (copy-readtable nil)))
      (set-macro-character #\# (lambda (in ch) (declare (ignore in ch))
                                 (error "Reader dispatch is disabled in patches")))
      ;; The byte limit alone can't bound reader recursion. For a document,
      ;; count nested forms while reading, before checking module depth.
      ;; Leave strings (including all GLisp source) and comments alone.
      (when depth-limit
        (loop for macro across "('`," do
          (let ((reader (get-macro-character macro)))
            (set-macro-character macro
              (lambda (in ch)
                (when (zerop depth-limit) (error "Patch data nested too deeply"))
                (decf depth-limit)
                (unwind-protect (funcall reader in ch) (incf depth-limit)))))))
      (with-input-from-string (in text)
        (if sequence
            (loop for form = (read in nil in) until (eq form in) collect form)
            (prog1 (read in) (unless (eq (read in nil in) in) (error "Expected one patch form"))))))))

(defun graph-text (graph)
  (with-output-to-string (out)
    (format out ";; 48 kHz stereo | 512 frames per hop~%;; Only Delay can record a later output.~%(")
    (loop for (form . tail) on (graph-forms graph) do
      (let ((*print-case* :downcase)) (prin1 form out))
      (when tail (format out "~% ")))
    (format out ")~%")))

(defvar *patch-directory* nil)
(defun patch-directory ()
  (or *patch-directory* (merge-pathnames "generix/afterimage/" (uiop:xdg-config-home))))

(defun check-patch-name (name)
  (unless (and (stringp name) (<= 1 (length name) 40)
               (every (lambda (c) (or (alphanumericp c) (find c "-_"))) name))
    (error "Use 1-40 letters, digits, - or _ for the patch name"))
  name)

(defun patch-path (name)
  (merge-pathnames (make-pathname :name (check-patch-name name) :type "sexp") (patch-directory)))

;; Ports describe the current, exposed knobs. Handles are UI-thread only.
;; Neither structure holds the patch or window alive or participates in saves.
(defstruct live-port id label picture op lo hi hue-p)
(defstruct (live-handle (:copier nil))
  window port ticket
  (value 0f0 :type single-float) (level 0f0 :type single-float)
  (from 0f0 :type single-float) (delta 0f0 :type single-float) (to 0f0 :type single-float)
  (started 0 :type integer) (duration 0 :type integer))

(defmethod print-object ((handle live-handle) stream)
  (print-unreadable-object (handle stream :type t :identity t)
    (princ (live-port-label (live-handle-port handle)) stream)))

(defclass display-view (ui-shader-view)
  ((links :initform nil :accessor links)
   (biases :initform nil :accessor biases)
   (drivers :initform nil :accessor live-drivers)
   (gliding :initform nil :accessor gliding-p)
   (mirror :initform nil :accessor mirror)
   (frame-stamp :initform nil :accessor frame-stamp)
   (signals :initform nil :accessor signals)
   (input :initform nil :accessor media-input)
   (frame :initform nil :accessor last-frame)
   (texture :initform nil :accessor texture)
   (sampler :initform nil :accessor sampler))
  (:default-initargs :playing-p t :weight 1 :min-h 120 :mouse-enabled-p t))

(declaim (ftype function media-uniform release-media))

(defun release-view (view &key keep-input)
  (unless keep-input (release-media view))
  (when (texture view) (gx.shader-hal:egl-shader-destroy-texture (texture view)))
  (when (last-frame view) (destroy-rgba-canvas (last-frame view)))
  (setf (last-frame view) nil (texture view) nil (sampler view) nil)
  (destroy-shader-view view))

(defun remember-frame (view program backend error)
  (declare (ignore program backend))
  (when (and (not error) (shader-view-canvas view))
    (when (frame-stamp view) (incf (frame-stamp view)))
    (when (last-frame view)
      (blit-bgra-canvas-scaled (last-frame view) (shader-view-canvas view) 0 0 640 360))))

(defun canvas-sampler (canvas)
  ;; Both history and external pictures use a fixed 16:9 input surface.
  (gx.shader:make-shader-sampler
   :width 640 :height 360
   :fn (lambda (u v)
         (let* ((x (clamp-to (floor (* u 640)) 0 639))
                (y (clamp-to (floor (* v 360)) 0 359))
                (p (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ x (* y 640))))))
           (vector (/ (ldb (byte 8 16) p) 255f0) (/ (ldb (byte 8 8) p) 255f0)
                   (/ (ldb (byte 8 0) p) 255f0) 1f0)))))

(defun feedback (view)
  (unless (last-frame view)
    (let ((canvas (make-rgba-canvas 640 360)))
      (canvas-clear canvas #x000000ff)
      (setf (last-frame view) canvas (sampler view) (canvas-sampler canvas))))
  (when (gx.shader-hal:egl-shader-available-p)
    (if (texture view)
        (gx.shader-hal:egl-shader-update-canvas (texture view) (last-frame view))
        (setf (texture view) (gx.shader-hal:egl-shader-upload-canvas (last-frame view)))))
  (values (sampler view) (or (texture view) 0)))

(defun current-value (view m)
  (let ((driver (cdr (assoc (mapping-id m) (live-drivers view))))
        (src (mapping-source m)))
    (when driver (return-from current-value (live-handle-value driver)))
    (clamp-to (+ (mapping-base m) (or (cdr (assoc (mapping-id m) (biases view))) 0f0)
                 (if src (* (mapping-depth m) (cdr (assoc src (signals view)))) 0f0)
                 (if (instrument-link-p m) (instrument-link-motion m) 0f0))
              (mapping-lo m) (mapping-hi m))))

(defun uniforms (view program theme)
  (declare (ignore theme))
  (let ((cpu nil) (gpu nil))
    (dolist (spec (gx.shader:shader-uniform-specs program))
      (let ((name (gx.shader:shader-uniform-name spec)) (ty (gx.shader:shader-uniform-type spec)))
        (multiple-value-bind (cv gv)
            (if (eq ty :sampler2d)
                (ecase name (:feedback (feedback view)) (:media (media-uniform view)))
                (let ((v (current-value view (find spec (links view) :key #'mapping-spec))))
                  (values v v)))
          (push (cons name cv) cpu)
          (push (list (gx.shader:shader-uniform-glsl-name spec) ty gv) gpu))))
    (values cpu gpu)))

(defun prefer-tier0-p (view program)
  ;; A board borrows the editor's rendered canvas. A zero-copy Tier 0
  ;; surface has no readable pixels. Never do a second render for a tile.
  (not (or (frame-stamp view) (mirror view)
           (find :sampler2d (gx.shader:shader-uniform-specs program)
                 :key #'gx.shader:shader-uniform-type))))

(defun configure-view (view patch)
  (let ((gpu (gx.shader-hal:egl-shader-available-p)) (program (patch-program patch)))
    (release-view view :keep-input t)
    (setf (shader-view-shader view) program
          (links view) (patch-mappings patch) (biases view) nil
          (signals view) (loop for u across (signal-nodes (patch-graph patch))
                               collect (cons (unit-id u) 0f0))
          (shader-view-prefer-tier0-p view) (prefer-tier0-p view program)
          (shader-view-uniform-fn view) #'uniforms
          (shader-view-on-render view) #'remember-frame
          (shader-view-max-width view) (if gpu 960 160)
          (shader-view-max-height view) (if gpu 640 100)
          (shader-view-fps-cap view) (if gpu 30 12))
    (shader-view-mark-dirty view)))
