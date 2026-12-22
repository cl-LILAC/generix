;;;; The stored shader source opens directly in the Workbench's GLISP reader.
(defpackage #:generix.screensaver
  (:use #:cl #:generix.canvas #:generix.theme #:generix.ui #:generix.protocol)
  (:local-nicknames (#:session #:generix.session) (#:win #:generix.windows)
                    (#:tier #:generix.tier1) (#:sh #:glisp))
  (:export #:define-screensaver #:open-screensaver #:render-scene
           #:screensaver-package-version #:screensaver-package-self-check))

(in-package #:generix.screensaver)

(defmacro define-screensaver (name options &body body)
  "Register an animated GLisp fragment shader in the Screensaver gallery.
NAME is a keyword. OPTIONS accepts :TITLE, :DOC and GLisp :UNIFORMS."
  `(sh:define-shader ,name (:kind :screensaver :animated-p t ,@options) ,@body))

(in-package #:glisp)

;; A stable cell seed, with no textures or frame-to-frame state.
(define-shader-fn saver-seed ((col :float) (row :float)) :float
  (let* ((a (fract (* col 0.1031))) (b (fract (* row 0.11369)))
         (k (+ (* a (+ b 19.19)) (* b (+ a 19.19)))))
    (fract (* (+ a k) (+ b k)))))

(generix.screensaver:define-screensaver :horizon
    (:title "Horizon" :doc "A striped sunset beyond a rolling wireframe valley."
     :uniforms ((u-cruise :float :default 1.0 :min 0.2 :max 3.0 :step 0.1
                           :doc "Forward motion of the grid.")))
  (let* ((x (* (- (.x uv) 0.5) (/ (.x u-resolution) (.y u-resolution))))
         (y (- (.y uv) 0.565))
         (tide (* u-time u-cruise))
         (sx (* x 58.0)) (sy (* y 58.0))
         (seed (saver-seed (floor sx) (floor sy)))
         (dot-x (- (fract sx) (+ 0.2 (* 0.6 seed))))
         (dot-y (- (fract sy) (+ 0.2 (* 0.6 (fract (* seed 23.1))))))
         (stars (if (> seed 0.78)
                    (* (- 1.0 (smoothstep 0.0 0.012 (+ (* dot-x dot-x) (* dot-y dot-y))))
                       (+ 0.6 (* 0.4 (sin (+ (* seed 18.0) (* u-time 2.5)))))) 0.0))
         (rise (+ y 0.182 (* 0.021 (sin (* u-time 0.42)))))
         (r2 (+ (* x x) (* rise rise)))
         (halo (/ 0.052 (+ 0.05 r2)))
         (sun (* (- 1.0 (smoothstep 0.030 0.031 r2))
                 (step (max 0.0 (* (+ rise 0.084) 2.2)) (fract (* rise 42.0)))))
         (ridge (+ 0.032 (* 0.15 (abs x)) (* 0.033 (sin (+ (* x 24.0) (* tide 0.4))))
                   (* 0.017 (sin (* x 61.0))) (* 0.008 (sin (* x 148.0)))))
         (sky (step y (- ridge)))
         (d (max 0.001 (+ y (* 0.11 (abs x) (sin (+ (* tide 1.1) (* 8.0 x) (* y 14.0)))))))
         (depth (/ 0.64 (+ 0.042 d)))
         (u (* x depth 4.0)) (v (+ depth (* tide 1.8)))
         (line-x (* (abs (- (fract (+ u 0.5)) 0.5)) (/ 1.0 (* 4.0 depth))))
         (line-y (* (abs (- (fract (+ v 0.5)) 0.5)) (/ 0.64 (* depth depth))))
         (line (min line-x line-y))
         (width (max 0.0011 (/ 0.76 (.y u-resolution))))
         (mesh (* (smoothstep 0.0 0.10 d)
                  (+ (- 1.0 (smoothstep 0.0 (* width 1.8) line)) (/ 0.26 (+ 1.0 (* 250.0 line))))))
         (low (smoothstep 0.02 0.43 d))
         (rim (* 0.5 (- 1.0 (smoothstep 0.0 0.012 (abs (+ y ridge)))))))
    (vec4 (mix (+ 0.055 rim (* mesh (- 0.99 low))) (+ 0.032 stars (* halo halo 0.98) sun) sky)
          (mix (+ 0.016 (* mesh low 0.87)) (+ 0.016 stars (* 0.115 halo) (* sun (- 0.54 (* rise 2.35)))) sky)
          (mix (+ 0.16 rim (* mesh 0.94)) (+ 0.14 stars (* 0.53 halo) (* sun 0.10)) sky)
          1.0)))

(generix.screensaver:define-screensaver :starfield
    (:title "Starfield" :doc "Drift through a blue and amber star tunnel."
     :uniforms ((u-warp :float :default 1.0 :min 0.2 :max 3.0 :step 0.1
                        :doc "Length of the star trails.")))
  ;; Bin stars by direction. Only the local ray in each depth layer can
  ;; contribute to this fragment, regardless of the total number of stars.
  (let* ((x (- (* (- (.x uv) 0.5) (/ (.x u-resolution) (.y u-resolution)))
               (* 0.08 (sin (* u-time 0.47)))))
         (y (- (.y uv) 0.5 (* 0.045 (cos (* u-time 0.59)))))
         (r (sqrt (+ (* x x) (* y y))))
         (theta (+ 0.5 (* 0.15915494 (atan y (+ x 0.000001)))))
         (ray (* theta 237.0))
         (dust (/ 0.032 (+ 0.12 r)))
         (ice 0.0) (gold 0.0) (layer 1.0))
    (dotimes (i 5)
      (let* ((seed (saver-seed (floor ray) layer))
             (age (fract (+ (* u-time (+ 0.15 (* 0.12 seed))) (fract (* seed 31.91)))))
             (head (+ 0.018 (* 1.36 age age age)))
             (delta (- head r))
             (cross (* r (- (fract ray) (+ 0.15 (* 0.70 seed))) 0.02651))
             (width (+ 0.0012 (* seed seed 0.0035)))
             (tail (+ width (* u-warp r r 0.185)))
             (flux (* (smoothstep 0.01 0.2 r)
                      (- 1.0 (smoothstep 0.0 width (abs cross)))
                      (- 1.0 (smoothstep 0.0 tail (abs delta)))
                      (smoothstep (- width) 0.0 delta)
                      (+ 0.42 age))))
        (if (> seed 0.81) (setf gold (+ gold flux)) (setf ice (+ ice flux))))
      (setf layer (+ layer 1.0))
      (setf ray (+ ray 29.37)))
    (vec4 (+ 0.006 (* 0.12 dust) (* 0.68 ice) (* 1.35 gold))
          (+ 0.012 (* 0.32 dust) ice (* 0.80 gold))
          (+ 0.043 dust (* 1.45 ice) (* 0.36 gold)) 1.0)))

(define-shader-fn saver-bounce ((p :float)) :float
  (+ 0.018 (* 1.928 (abs (- (fract p) 0.5)))))

(define-shader-fn saver-segment ((x :float) (y :float) (a :float) (b :float)
                                 (c :float) (d :float) (aspect :float)) :float
  (let* ((dx (* (- c a) aspect)) (dy (- d b))
         (px (* (- x a) aspect)) (py (- y b))
         (f (clamp (/ (+ (* px dx) (* py dy)) (max 0.000001 (+ (* dx dx) (* dy dy)))) 0.0 1.0))
         (rx (- px (* dx f))) (ry (- py (* dy f))))
    (+ (* rx rx) (* ry ry))))

(generix.screensaver:define-screensaver :ribbons
    (:title "Ribbons" :doc "Bouncing phosphor outlines with a fading neon trail."
     :uniforms ((u-trail :float :default 1.0 :min 0.2 :max 2.0 :step 0.1
                         :doc "Spacing between successive outlines.")))
  (let* ((x (.x uv)) (y (.y uv)) (aspect (/ (.x u-resolution) (.y u-resolution)))
         (width (max 0.0016 (/ 0.84 (.y u-resolution))))
         (age 0.0) (red 0.0) (green 0.0) (blue 0.0))
    (dotimes (i 10)
      (let* ((stamp (- u-time (* age u-trail 0.057)))
             (a (saver-bounce (+ 0.12 (* stamp 0.105))))
             (b (saver-bounce (+ 0.91 (* stamp 0.154))))
             (c (saver-bounce (+ 0.44 (* stamp 0.138))))
             (d (saver-bounce (+ 0.16 (* stamp 0.083))))
             (e (saver-bounce (+ 0.66 (* stamp 0.093))))
             (f (saver-bounce (+ 0.33 (* stamp 0.133))))
             (g (saver-bounce (+ 0.87 (* stamp 0.167))))
             (h (saver-bounce (+ 0.64 (* stamp 0.107))))
             (d2 (min (min (saver-segment x y a b c d aspect) (saver-segment x y c d e f aspect))
                      (min (saver-segment x y e f g h aspect) (saver-segment x y g h a b aspect))))
             (ink (/ (- 1.0 (* age 0.087)) (+ 1.0 (/ d2 (* width width)))))
             (phase (+ (* u-time 0.78) (* age 0.32))))
        (setf red (+ red (* ink (+ 0.63 (* 0.61 (cos phase))))))
        (setf green (+ green (* ink (+ 0.55 (* 0.53 (cos (+ phase 2.3)))))))
        (setf blue (+ blue (* ink (+ 0.72 (* 0.51 (cos (+ phase 4.3))))))))
      (setf age (+ age 1.0)))
    (vec4 (+ red 0.019) (+ green 0.008) (+ blue 0.052) 1.0)))

(generix.screensaver:define-screensaver :plasma
    (:title "Plasma" :doc "Interference waves flowing through a cycling palette."
     :uniforms ((u-ripples :float :default 1.0 :min 0.3 :max 2.0 :step 0.1
                           :doc "Density of the interference pattern.")))
  (let* ((x (* (- (.x uv) 0.5) u-ripples 8.0 (/ (.x u-resolution) (.y u-resolution))))
         (y (* (- (.y uv) 0.5) u-ripples 8.0))
         (a (sin (+ x (* 0.79 u-time) (cos (- y u-time)))))
         (b (cos (+ y (* -0.62 u-time) (sin (+ x u-time)))))
         (c (sin (+ (* 0.53 (+ x y)) (* u-time 0.43))))
         (crest (+ a b c (sin (+ (* 0.73 (- x y)) a b))))
         (hue (+ (* 1.77 crest) (* 0.83 u-time)))
         (shine (* 0.19 (cos (* hue 2.0)))))
    (vec4 (+ 0.49 (* 0.50 (cos hue)) shine)
          (+ 0.32 (* 0.46 (cos (+ hue 1.65))) shine)
          (+ 0.62 (* 0.38 (cos (+ hue 3.1))) (- shine)) 1.0)))
