;;;; LispAmp GLisp sources. Keep the original text (including comments and
;;;; indentation) for the Playground. Only the shader DSL reads these forms.
(in-package #:generix.lispamp)

(defstruct scene title source settings)
(defstruct drive name base source (gain 100) (smooth 35) value)

(defparameter *factory-scenes*
  (list
   (make-scene :title "Phosphor"
    :settings '((:zoom 1.0 :bass 55 68) (:glow 0.42 :beat 80 35))
    :source
"(define-shader :phosphor
  (:uniforms
   ((trace :sampler2d) ; stereo XY, newest trace brightest
    (zoom :float :default 1.0 :min 0.5 :max 2.0)
    (glow :float :default 0.42 :min 0.0 :max 1.0)))
  (let* ((p (- uv 0.5))
         (xy (* p (vec2 (/ (.x u-resolution) (.y u-resolution)) 1.0)))
         (q (+ 0.5 (/ xy zoom)))
         (r (length xy))
         (ticks (abs (- (fract (+ (* xy 12.0) 0.5)) 0.5)))
         (grid (* 0.11 (- 1.0 (smoothstep 0.008 0.027
                                   (min (.x ticks) (.y ticks))))))
         (ring (* 0.32 (- 1.0 (smoothstep 0.001 0.003
                                         (abs (- r 0.42))))))
         (beam (.r (sample trace q)))
         (halo (+ (.r (sample trace (+ q (vec2 0.004 0.0))))
                  (.r (sample trace (- q (vec2 0.004 0.0))))
                  (.r (sample trace (+ q (vec2 0.0 0.004))))
                  (.r (sample trace (- q (vec2 0.0 0.004))))))
         (light (+ grid ring (* glow 0.29 halo)
                   (* 0.13 (max 0.0 (- 1.0 (* r 1.8)))))))
    (vec4 (+ (* (vec3 0.08 0.91 0.57) light)
             (* (vec3 0.62 1.8 1.05) beam)) 1.0)))")
   (make-scene :title "Terrain"
    :settings '((:sun 0.14 :bass 45 82) (:haze 0.15 :treble 70 50))
    :source
"(define-shader :terrain
  (:uniforms
   ((ridges :sampler2d) ; projected history of all 20 FFT bands
    (sun :float :default 0.14 :min 0.04 :max 0.28)
    (haze :float :default 0.15 :min 0.0 :max 1.0)))
  (let* ((x (* (- (.x uv) 0.5) (/ (.x u-resolution) (.y u-resolution))))
         (y (.y uv))
         (d (length (vec2 x (- y 0.34))))
         (line (.r (sample ridges uv)))
         (sky (+ (vec3 0.021 0.009 0.09)
                 (* (vec3 0.64 0.08 0.31)
                    (exp (* -7.0 (abs (- y 0.46)))))))
         (disk (* (- 1.0 (smoothstep sun (+ sun 0.003) d))
                  (step (* y 0.68) (fract (* y 47.0)))))
         (dusk (+ sky (* (vec3 1.0 0.54 0.13) disk)
                  (* (vec3 0.89 0.25 0.03) haze (exp (* -5.0 d)))))
         (wire (mix (vec3 1.0 0.19 0.72) (vec3 0.1 1.0 1.0) y)))
    (vec4 (+ (* dusk (- 1.0 (.g (sample ridges uv))))
             (* wire line 1.6)) 1.0)))")
   (make-scene :title "Afterburner"
    :settings '((:thrust 0.025 :bass 65 55) (:twist 0.01 :beat 85 60)
                (:fire 0.3 :treble 90 20))
    :source
"(define-shader :afterburner
  (:uniforms
   ((feedback :sampler2d) ; previous frame, black on reset
    (thrust :float :default 0.025 :min 0.0 :max 0.10)
    (twist :float :default 0.01 :min 0.0 :max 0.12)
    (fire :float :default 0.30 :min 0.0 :max 1.0)))
  (let* ((p (- uv 0.5))
         (t0 (* u-time 1.27))
         (r (length p))
         (a (+ twist (* 0.056 (sin (- (* r 14.0) t0)))))
         (rot (+ (* p (cos a)) (* (vec2 (- (.y p)) (.x p)) (sin a))))
         (q (+ 0.5 (* rot (- 1.0 thrust))))
         (echo (.rgb (sample feedback q)))
         (petal (+ (* 0.047 (sin (+ t0 (* 34.0 (.x p)))))
                   (* 0.043 (cos (- (* 31.0 (.y p)) t0)))))
         (d (abs (- r (+ 0.15 petal))))
         (ink (+ 0.55 (* 0.45 (cos (+ (vec3 0.0 2.1 4.2)
                                     (+ t0 (* r 15.0)))))))
         (flame (* ink fire (exp (* -110.0 d)))))
    (vec4 (+ (* 0.95 echo) flame) 1.0)))")
   (make-scene :title "Grooves"
    :settings '((:pitch 41.0 :treble 70 83) (:label 0.13 :beat 52 38)
                (:tint #(0.96 0.16 0.26) :album 100 55))
    :source
"(define-shader :grooves
  (:uniforms
   ((pitch :float :default 41.0 :min 16.0 :max 78.0)
    (label :float :default 0.13 :min 0.06 :max 0.24)
    (tint :vec3 :default (0.96 0.16 0.26))))
  (let* ((p (* (- uv 0.5) (vec2 (/ (.x u-resolution) (.y u-resolution)) 1.0)))
         (r (length p))
         (shine (dot p (vec2 (cos u-time) (sin u-time))))
         (sweep (exp (* -8.0 (abs shine))))
         (track (sin (* r pitch 6.283)))
         (vinyl (* (vec3 0.42 0.56 0.76) (+ 0.2 sweep) (+ 0.7 (* 0.4 track))))
         (disc (mix tint vinyl (smoothstep label (+ label 0.003) r)))
         (outer (mix disc (* tint 0.09) (smoothstep 0.454 0.46 r))))
    (vec4 (* outer (smoothstep 0.014 0.018 r)) 1.0)))")
   (make-scene :title "Aurora"
    :settings '((:silk #(0.18 0.87 0.75) :album 100 55)
                (:swell 0.11 :left 94 74) (:curl 2.0 :right 96 75)
                (:intensity 0.42 :treble 85 42))
    :source
"(define-shader :aurora
  (:uniforms
   ((silk :vec3 :default (0.18 0.87 0.75))
    (swell :float :default 0.11 :min 0.0 :max 0.38)
    (curl :float :default 2.0 :min 1.0 :max 9.0)
    (intensity :float :default 0.42 :min 0.1 :max 1.0)))
  (let* ((x (.x uv)) (y (.y uv))
         (t0 (* 0.64 u-time))
         (tide (+ (* swell (sin (+ (* x 6.0) t0)))
                  (* 0.08 (cos (- (* x curl 2.4) t0)))))
         (d (- y (+ 0.46 tide)))
         (d2 (+ d (* 0.095 (cos (+ (* x 13.0) t0)))))
         (rays (+ 0.74 (* 0.26 (sin (+ (* x 120.0) (* 36.0 tide))))))
         (veil (* silk rays (exp (* -8.0 (abs d))) intensity))
         (edge (* (+ silk 0.42) (exp (* -84.0 (abs d)))))
         (ribbon (* (.brg silk) (exp (* -32.0 (abs d2)))))
         (sky (vec3 0.018 0.019 0.085)))
    (vec4 (+ sky edge veil ribbon) 1.0)))")))

(defun compile-scene (source)
  ;; Never let a name inside a remix replace a desktop shader. Each view
  ;; receives the actual program and invalidates its GPU cache on a swap.
  (let ((gx.shader:*shaders* (make-hash-table :test #'eq)))
    (multiple-value-bind (program ok why)
        (gx.shader:compile-shader-from-string source :name :lispamp :kind :visualizer :animated-p t)
      (unless ok (error "~A" why))
      (dolist (spec (gx.shader:shader-uniform-specs program))
        (unless (or (member (gx.shader:shader-uniform-type spec) '(:float :int :bool :vec2 :vec3 :vec4))
                    (and (eq (gx.shader:shader-uniform-type spec) :sampler2d)
                         (member (gx.shader:shader-uniform-name spec) '(:trace :ridges :feedback))))
          (error "Use float, int, bool, vec2, vec3, vec4 or trace/ridges/feedback samplers")))
      (when (> (length (gx.shader:shader-uniform-specs program)) 60)
        (error "Too many uniforms"))
      (when (gx.shader-hal:egl-shader-available-p)
        (multiple-value-bind (id message)
            (gx.shader-hal:egl-shader-compile
             (gx.shader:shader-glsl-for program :version (gx.shader-hal:egl-shader-glsl-version)))
          (unless (and id (plusp id)) (error "~A" message))
          (gx.shader-hal:egl-shader-destroy-program id)))
      program)))

(defparameter *sources* '((nil "Manual") (:bass "Bass") (:treble "Treble")
                          (:beat "Beat") (:left "Left") (:right "Right") (:album "Album")))
(defun bounds (spec)
  (case (gx.shader:shader-uniform-type spec)
    ((:vec2 :vec3 :vec4 :bool) (values 0f0 1f0))
    (otherwise
     (let* ((lo (or (gx.shader:shader-uniform-min spec) 0))
            (hi (or (gx.shader:shader-uniform-max spec) (max (1+ lo) (gx.shader:shader-uniform-default spec)))))
       (unless (< lo hi) (error "Check the range for ~A" (gx.shader:shader-uniform-name spec)))
       (values (float lo 1f0) (float hi 1f0))))))

(defun controls-for (program settings)
  (loop for spec in (gx.shader:shader-uniform-specs program)
        for name = (gx.shader:shader-uniform-name spec)
        for ty = (gx.shader:shader-uniform-type spec)
        for default = (gx.shader:shader-uniform-default spec)
        for old = (assoc name settings)
        unless (eq ty :sampler2d)
          collect
          (multiple-value-bind (lo hi) (bounds spec)
            (destructuring-bind (base source gain smooth)
                (if old (cdr old) (list default nil 100 35))
              (unless (and (assoc source *sources*) (typep gain '(integer 0 200))
                           (typep smooth '(integer 0 99)))
                (error "Invalid audio mapping for ~A" name))
              (let ((v (cond ((vectorp default)
                              (if (and (vectorp base) (= (length base) (length default)))
                                  (map 'floats #'fraction base) (copy-seq default)))
                             ((eq ty :bool) (if (if (numberp base) (>= base 0.5) base) 1f0 0f0))
                             (t (min hi (max lo (float (if (realp base) base default) 1f0)))))))
                (make-drive :name name :base v :source source :gain gain :smooth smooth
                            :value (if (vectorp v) (copy-seq v) v)))))))

(defun settings-for (controls)
  (loop for d in controls collect
    (list (drive-name d) (if (vectorp (drive-base d)) (copy-seq (drive-base d)) (drive-base d))
          (drive-source d) (drive-gain d) (drive-smooth d))))

(defun audio-value (app source channel)
  (let* ((a (analyzer-of app)) (levels (analyzer-levels a)))
    (ecase source
      (:bass (aref levels 4)) (:treble (aref levels 5)) (:beat (analyzer-beat a))
      (:left (fraction (* 2f0 (aref levels 2)))) (:right (fraction (* 2f0 (aref levels 3))))
      (:album (let ((color (deck-tint app)))
                (flet ((component (i) (/ (ldb (byte 8 (- 24 (* 8 i))) color) 255f0)))
                  (if channel (component channel)
                      (+ (* 0.299 (component 0)) (* 0.587 (component 1)) (* 0.114 (component 2))))))))))

(defun mapped-value (app spec d)
  ;; Smoothing applies to the signal, never to a manual slider. The slider
  ;; sets the resting value. An album mapping interpolates toward actual RGB.
  (let ((source (drive-source d)) (base (drive-base d)) (v (drive-value d)))
    (multiple-value-bind (lo hi) (bounds spec)
      (flet ((step-value (start last channel)
               (if (or (null source) (eql channel 3)) start
                   (let* ((s (audio-value app source channel))
                          (depth (/ (drive-gain d) 100f0))
                          (target (if (eq source :album)
                                      (+ start (* depth (- (+ lo (* s (- hi lo))) start)))
                                      (+ start (* depth s (- hi start))))))
                     (+ last (* (- 1f0 (/ (drive-smooth d) 100f0))
                                (- (min hi (max lo target)) last)))))))
        (if (vectorp v)
            (dotimes (i (length v) v)
              (setf (aref v i) (step-value (aref base i) (aref v i) i)))
            (let ((result (setf (drive-value d) (step-value base v nil))))
              (case (gx.shader:shader-uniform-type spec)
                (:int (round result)) (:bool (>= result 0.5f0)) (otherwise result))))))))

(defvar *scene-file* nil)
(defun scene-file ()
  (or *scene-file* (merge-pathnames "generix/lispamp/visualizers.sexp" (uiop:xdg-config-home))))

(defun read-scenes ()
  (let ((path (scene-file)) (*read-eval* nil))
    (when (probe-file path)
      (with-open-file (in path)
        (unless (< (file-length in) 1048576) (error "Visualizer file too large"))
        (loop for (title source settings) in (read in nil nil)
              when (and (stringp title) (stringp source) (listp settings))
                collect (make-scene :title title :source source :settings settings))))))

(defun write-scene (scene)
  (let* ((path (scene-file))
         (scenes (cons scene (remove (scene-title scene) (read-scenes)
                                     :test #'string-equal :key #'scene-title))))
    (ensure-directories-exist path)
    (uiop:with-temporary-file (:stream out :pathname tmp :directory (uiop:pathname-directory-pathname path)
                               :prefix ".visualizers-" :type "tmp")
      (with-standard-io-syntax
        (let ((*print-readably* nil) (*print-pretty* nil))
          (write (loop for s in scenes collect
                   (list (scene-title s) (scene-source s) (scene-settings s))) :stream out)))
      (finish-output out)
      (when (>= (file-length out) 1048576) (error "Visualizers exceed 1 MiB"))
      (close out)
      (uiop:rename-file-overwriting-target tmp path))
    scenes))

(defun check-scene-library ()
  ;; The package check can run in a worker without a desktop or GL context.
  (dolist (scene *factory-scenes* t)
    (assert (controls-for (compile-scene (scene-source scene)) (scene-settings scene)))))
