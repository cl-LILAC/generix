;;;; Every visual card is a starting point for the GLisp editor. No
;;;; renderer-specific behavior is hidden in the board or the inspector.
(in-package #:generix.afterimage)

(defun brush (op name group hint controls body &optional feedback)
  (make-brush :op op :name name :group group :hint hint
              :text (with-output-to-string (out)
                      (let ((*print-case* :downcase))
                        (format out "(define-shader ~S~%  (:uniforms~%   (" op)
                        (loop for (label base lo hi) in controls for first = t then nil
                              unless first do (format out "~%    ")
                              do (format out "(~A :float :default ~S :min ~S :max ~S)" label base lo hi))
                        (when feedback (format out "~%    (~A :sampler2d)" (if (eq feedback :media) "media" "feedback")))
                        (format out "))~%  ~A)" body)))))

(defun brush-for (op) (find op *brushes* :key #'brush-op))

(defparameter *generators*
  (list
   (brush :rings "Rings" :generator "Radial waves"
          '((:density 5.0 0.5 18) (:speed 1.2 -6 6) (:hue 0.4 0 6.28))
          "(let* ((p (/ (* (- uv 0.5) u-resolution) (.y u-resolution)))
         (d (length p))
         (r (- (* 6.28318 d density) (* speed u-time)))
         (ray (cos (+ r (* 0.7 (sin (* 3.0 r))))))
         (light (+ (* 0.4 (exp (* -4.0 (abs ray))))
                   (pow (max 0.0 ray) 24.0)))
         (col (+ 0.55 (* 0.45 (cos (+ hue (* d 8.0) (vec3 0.0 1.7 4.3)))))))
    (vec4 (+ (vec3 0.02 0.018 0.06) (* light col 1.5)) 1.0))")
   (brush :plasma "Plasma" :generator "Liquid color"
          '((:size 4.5 1 14) (:speed 0.7 -3 3) (:hue 1.2 0 6.28))
          "(let* ((p (* size (- uv 0.5)))
         (t0 (* u-time speed))
         (q (+ p (* 0.63 (sin (+ (* 1.8 (.yx p)) t0)))))
         (d (+ (sin (+ (* 2.2 (.x q)) t0)) (sin (- (* 3.0 (.y q)) t0))
               (cos (+ (* 3.5 (length q)) t0))))
         (c (+ 0.52 (* 0.48 (cos (+ hue (* 1.5 d) (vec3 0.0 1.65 4.2)))))))
    (vec4 (* c c (+ 0.65 (* 0.35 (cos (* d 5.0))))) 1.0))")
   (brush :noise "Noise" :generator "Drifting ink"
          '((:scale 5.0 0.2 22) (:drift 0.4 -2 2) (:hue 2.8 0 6.28))
          "(let* ((p (* uv scale))
         (t0 (* u-time drift))
         (n (fbm2 (+ p (vec2 t0 0.0))))
         (q (fbm2 (- (+ (* 1.3 p) (* n 2.9)) (vec2 0.0 t0))))
         (col (+ 0.5 (* 0.5 (cos (+ hue (* 6.0 q) (vec3 0.0 2.0 4.5)))))))
    (vec4 (+ (* col q 1.4) (* 0.35 (pow (abs (sin (* 22.0 q))) 15.0))) 1.0))")
   (brush :particles "Particles" :generator "Fireflies"
          '((:count 14.0 3 38) (:glow 0.6 0 2) (:speed 0.5 -3 3))
          "(let* ((q (* uv count (/ u-resolution (.y u-resolution))))
         (p (+ q (vec2 (* 0.23 speed u-time) (* speed u-time))))
         (id (floor p))
         (seed (hash21 id))
         (phase (+ (* seed 43.0) (* speed u-time)))
         (v (- (fract p) 0.5 (* 0.28 (sin (+ phase (vec2 0.0 2.1))))))
         (r (length v))
         (c (+ 0.62 (* 0.38 (cos (+ (* seed 4.0) (vec3 1.2 3.3 4.8))))))
         (l (* (+ 0.6 (* 0.4 (sin phase))) (+ (exp (* -18.0 r)) (exp (* -7.0 r))))))
    (vec4 (+ (vec3 0.015 0.02 0.06) (* l glow c 2.8)) 1.0))")
   (brush :shapes "Shapes" :generator "Orbiting polygon"
          '((:sides 6 3 12) (:radius 0.32 0.05 0.7) (:spin 0.3 -3 3))
          "(let* ((p (/ (* (- uv 0.5) u-resolution) (.y u-resolution)))
         (a (+ (atan (.y p) (.x p)) (* u-time spin)))
         (arc (/ 6.28318 (floor sides)))
         (edge (* (cos (- (* arc (floor (+ 0.5 (/ a arc)))) a)) (length p)))
         (d (- edge radius))
         (ink (+ (* 0.32 (- 1.0 (smoothstep -0.01 0.0 d))) (exp (* -85.0 (abs d)))))
         (col (+ 0.56 (* 0.44 (cos (+ a (* 12.0 edge) (vec3 0.5 3.3 4.8)))))))
    (vec4 (+ (vec3 0.02 0.04 0.06) (* ink col 1.4)) 1.0))")
   (brush :waveforms "Waveforms" :generator "Oscilloscope"
          '((:cycles 3.0 0.2 14) (:height 0.19 0 0.45) (:speed 2.0 -8 8))
          "(let* ((x (* (.x uv) 6.28318 cycles))
         (y (- (.y uv) 0.5))
         (phase (* u-time speed))
         (amp (* height (cos (- (* x 0.4) phase))))
         (wave (* amp (sin (+ x phase))))
         (d (abs (- y wave)))
         (e (abs (+ y (* 0.68 wave))))
         (l (+ (exp (* -165.0 d)) (* 0.45 (exp (* -25.0 d))))))
    (vec4 (+ (vec3 0.01 0.018 0.06) (* l (vec3 0.2 1.0 0.92))
             (* (exp (* -90.0 e)) (vec3 1.0 0.32 0.55))) 1.0))")
   (brush :solid "Color" :generator "Solid RGB"
          '((:red 0.12 0 1) (:green 0.75 0 1) (:blue 0.92 0 1))
          "(vec4 red green blue 1.0)")))

(defparameter *transforms*
  (list
   (brush :rotate "Rotate" :transform "Spin / zoom"
          '((:angle 0.35 -3.14 3.14) (:speed 0.25 -4 4) (:zoom 1.0 0.2 4))
          "(let* ((p (* (- uv 0.5) u-resolution))
         (q (* (rot2 (+ angle (* speed u-time))) p)))
    (input (+ 0.5 (/ q (* zoom u-resolution)))))")
   (brush :kaleido "Kaleidoscope" :transform "Fold wedges"
          '((:folds 6.0 2 24) (:spin 0.1 -2 2) (:offset 0.18 -0.5 0.5))
          "(let* ((p (/ (* (- uv 0.5) u-resolution) (.y u-resolution)))
         (w (/ 6.28318 (floor folds)))
         (a (+ (atan (.y p) (.x p)) (* u-time spin)))
         (arc (abs (- (mod a w) (* 0.5 w))))
         (q (* (length p) (vec2 (cos arc) (sin arc)))))
    (input (+ q (vec2 0.2 0.3) offset)))")
   (brush :warp "Warp" :transform "Sine ripples"
          '((:amount 0.07 0 0.4) (:scale 13.0 1 55) (:speed 1.0 -5 5))
          "(let ((offset (* amount (sin (+ (* scale (.yx uv)) (* u-time speed))))))
    (input (+ uv offset)))")
   (brush :mirror "Mirror" :transform "Reflect axes"
          '((:center 0.5 0 1) (:vertical 0.3 0 1))
          "(let* ((p (- uv (vec2 center 0.5)))
         (v (mix (.y uv) (* 2.0 (abs (.y p))) vertical)))
    (input (vec2 (* 2.0 (abs (.x p))) v)))")
   (brush :tunnel "Tunnel" :transform "Polar travel"
          '((:speed 0.24 -1 1) (:depth 0.3 0.01 1) (:twist 0.5 -2 2))
          "(let* ((p (- uv 0.5))
         (r (max 0.025 (length p)))
         (a (/ (atan (.y p) (.x p)) 6.28318))
         (z (+ (/ depth r) (* speed u-time)))
         (q (fract (vec2 (+ a (* r twist)) z))))
    (vec4 (* (.rgb (input q)) (smoothstep 0.02 0.18 r)) 1.0))")
   (brush :repeat "Repeat" :transform "Tile a picture"
          '((:cols 3.0 1 24) (:rows 2.0 1 24) (:shift 0.0 -1 1))
          "(input (fract (+ (* uv (vec2 cols rows)) (vec2 (* u-time shift) 0.0))))")))

(defparameter *effects*
  (list
   (brush :bloom "Bloom" :effect "Light spill"
          '((:gain 0.75 0 2.5) (:radius 0.009 0 0.06))
          "(let* ((p (vec2 radius 0.0))
         (q (.yx p))
         (c (.rgb (input uv)))
         (halo (* 0.25 (.rgb (+ (input (+ uv p)) (input (- uv p))
                               (input (+ uv q)) (input (- uv q)))))))
    (vec4 (+ c (* gain halo halo)) 1.0))")
   (brush :blur "Blur" :effect "Soft focus"
          '((:radius 0.006 0 0.08) (:angle 0.15 -3.14 3.14))
          "(let ((d (* radius (vec2 (cos angle) (sin angle)))))
    (* 0.25 (+ (input (+ uv d)) (* 2.0 (input uv)) (input (- uv d)))))")
   (brush :chroma "Chromatic" :effect "Aberration"
          '((:amount 0.015 -0.08 0.08) (:angle 0.0 -3.14 3.14))
          "(let ((d (* amount (vec2 (cos angle) (sin angle)))))
    (vec4 (.r (input (+ uv d))) (.g (input uv)) (.b (input (- uv d))) 1.0))")
   (brush :pixelate "Pixelate" :effect "Mosaic"
          '((:cells 55.0 4 224))
          "(let ((grid (* cells (/ u-resolution (.y u-resolution)))))
    (input (/ (+ (floor (* uv grid)) 0.5) grid)))")
   (brush :trails "Trails" :effect "Light echo"
          '((:decay 0.86 0 0.995) (:zoom 1.025 0.8 1.2))
          "(let* ((q (+ 0.5 (/ (- uv 0.5) zoom)))
         (past (.rgb (sample feedback (clamp q 0.0 1.0)))))
    (vec4 (max (.rgb (input uv)) (* decay past)) 1.0))" t)
   (brush :posterize "Posterize" :effect "Color steps"
          '((:levels 4 2 24) (:lift 0.18 0 1))
          "(let* ((c (.rgb (input uv))) (n (floor levels)))
    (vec4 (/ (floor (+ (* n c) lift)) n) 1.0))")))

(defun composite-brush (op name hint formula &optional (base 0.8))
  (brush op name :blend hint (list (list :amount base 0 1))
         (format nil "(let* ((a (.rgb (input uv)))~%         (b (.rgb (layer uv))))~%    (vec4 ~A 1.0))" formula)))

(defparameter *blends*
  (list
   (composite-brush :add "Add" "Sum light" "(+ a (* b amount))")
   (composite-brush :multiply "Multiply" "Tint / shadow" "(mix a (* a b) amount)")
   (composite-brush :screen "Screen" "Soft light" "(- 1.0 (* (- 1.0 a) (- 1.0 (* amount b))))")
   (composite-brush :mask "Mask" "Luma stencil" "(* a (mix 1.0 (dot b (vec3 0.2126 0.7152 0.0722)) amount))" 1.0)
   (composite-brush :crossfade "Crossfade" "Blend A / B" "(mix a b amount)" 0.5)
   (composite-brush :layer "Layer" "Key out black" "(mix a b (* amount (smoothstep 0.05 0.45 (length b))))")))

(defparameter *feedback-brush*
  (brush :feedback "Feedback" :effect "Previous frame"
         '((:decay 0.89 0 0.999) (:turn 0.035 -0.32 0.32) (:zoom 1.02 0.72 1.3))
         "(let* ((p (* (- uv 0.5) u-resolution))
         (q (+ 0.5 (/ (* (rot2 turn) p) (* zoom u-resolution))))
         (inside (- 1.0 (smoothstep 0.47 0.5 (max (abs (- (.x q) 0.5)) (abs (- (.y q) 0.5))))))
         (last (.rgb (sample feedback (clamp q 0.0 1.0))))
         (now (.rgb (input uv)))
         (echo (* inside decay last)))
    (vec4 (+ now (* (- 1.0 (clamp now 0.0 1.0)) echo)) 1.0))" t))
(pushnew *feedback-brush* *effects* :key #'brush-op)
(setf *generators* (append *generators*
  (list (brush :previous "Previous" :generator "Output return"
               '((:level 0.9 0 1)) "(vec4 (* level (.rgb (sample feedback uv))) 1.0)" t))))
(setf *generators*
      (append *generators*
              (list
               (brush :media "Media" :generator "Image / movie / cam"
                      '((:zoom 1 0.25 5) (:shift 0 -0.5 0.5) (:gain 1 0 3))
                      "(let* ((q (+ 0.5 (/ (- uv 0.5) zoom) (vec2 shift 0.0)))
         (rgb (.rgb (sample media (fract q)))))
    (vec4 (* gain rgb) 1.0))" :media))))
(setf *effects*
      (append *effects*
              (list
               (brush :ink "Ink" :effect "Tint / Shelf color"
                      '((:red 0.24 0 1) (:green 0.94 0 1) (:blue 0.98 0 1) (:amount 0.9 0 1))
                      "(let* ((c (.rgb (input uv)))
         (v (dot c (vec3 0.2126 0.7152 0.0722)))
         (pigment (* (vec3 red green blue) (* 1.65 v)))
         (paper (+ pigment (* (smoothstep 0.62 1.05 v) (vec3 0.8 0.88 1.0)))))
    (vec4 (mix c paper amount) 1.0))"))))
(setf *brushes* (append *generators* *transforms* *effects* *blends*))

(defun brush-node (id op &optional input layer)
  (list id op (brush-text (or (brush-for op) (error "Unknown picture ~A" op))) input layer nil))

(defun example-picture (brush)
  ;; Preview an effect with the same two subjects across all the cards.
  (let* ((kind (brush-group brush)) (op (brush-op brush))
         (a (unless (eq kind :generator) (brush-node :a :plasma)))
         (b (when (eq kind :blend) (brush-node :b :rings)))
         (nodes (remove nil (list a b (brush-node :example op (car a) (car b))))))
    (compile-composition nil (list :pictures :example nodes) nil)))

(defparameter *picture-presets*
  '(("Nightshift" "Morph / steps"
     ((:audio :in) (:fft :bins :in) (:band :bass :bins 32 195 3.0)
      (:onset :kick :bass 0.08 4.6) (:envelope :pulse :kick 0.004 0.24))
     ((:dusk :plasma) (:tide :rings) (:veil :crossfade :dusk :tide)
      (:glass :kaleido :veil) (:light :feedback :glass))
     ((:glass :offset 0.015 :pulse 0.13) (:light :decay 0.53 :pulse 0.22)
      (:light :turn 0.024 nil 0.08) (:light :zoom 1.032 nil 0.15)))
    ("Relay" "Hit / Note / Gate / CV"
     ((:hit :hit) (:note :note) (:gate :gate) (:cv :fader)
      (:audio :bus) (:fft :analyzer :bus) (:band :bass :analyzer 32 215 3.2)
      (:envelope :tail :bass 0.008 0.28) (:mix :impact :tail :hit 0.65))
     ((:bloom :rings) (:glass :kaleido :bloom) (:ink :ink :glass) (:tails :feedback :ink))
     ((:bloom :density 4.4 :note 7.5) (:bloom :speed 0.65 :gate 3.0)
      (:glass :offset -0.02 :impact 0.19) (:ink :amount 0.6 :fader 0.4)
      (:ink :red 1 nil 0.5) (:ink :green 0.2 :gate 0.65) (:ink :blue 0.29 nil 0.5)
      (:tails :zoom 1.017 :hit 0.06) (:tails :turn 0.018 :note -0.05) (:tails :decay 0.75 :fader 0.23)))
    ("Prismatica" "Media / glass"
     ((:sine :turn 0.065) (:hit :hit) (:audio :bus) (:fft :bins :bus)
      (:band :bass :bins 32 195 3.0) (:onset :kick :bass 0.08 4.6)
      (:envelope :pulse :kick 0.004 0.18) (:mix :flash :pulse :hit 0.65))
     ((:feed :media) (:lens :kaleido :feed) (:split :chroma :lens))
     ((:lens :offset -0.06 :turn 0.34) (:split :amount 0.002 :flash 0.055)))
    ("Loopback" "Self-patched LFO"
     ((:delay :past :spin 0.14) (:sine :spin (:mod 0.2 :past 1.8)))
     ((:light :rings) (:echo :feedback :light))
     ((:light :hue 0.12 :spin 4.5) (:echo :decay 0.78 :spin 0.19) (:echo :turn -0.02 :spin 0.045)))
    ("Cathedral" "Plasma / folds"
     ((:sine :drift 0.09)) ((:silk :plasma) (:prism :kaleido :silk) (:split :chroma :prism))
     ((:prism :offset -0.04 :drift 0.28) (:split :amount 0.004 nil 0.02)))
    ("Parallax" "Star tunnel"
     ((:sine :zoom 0.07))
     ((:stars :particles) (:depth :tunnel :stars) (:halo :rings) (:dust :screen :depth :halo))
     ((:depth :depth 0.16 :zoom 0.12) (:halo :speed 1.3 nil 0.5) (:dust :amount 0.56 nil 0.3)))
    ("Glasshouse" "Bass / bloom"
     ((:audio :in) (:fft :bins :in) (:band :bass :bins 35 190 3.0) (:envelope :kick :bass 0.003 0.2))
     ((:prism :shapes) (:tiles :repeat :prism) (:glass :bloom :tiles))
     ((:prism :radius 0.17 :kick 0.23) (:glass :gain 0.3 :kick 1.3)))
    ("Solarwind" "Wave trails"
     ((:sine :wind 0.1))
     ((:wave :waveforms) (:echo :trails :wave) (:lens :kaleido :echo))
     ((:echo :decay 0.89 :wind 0.097) (:lens :offset 0.1 :wind 0.11)))))

(defun build-example (spec)
  (destructuring-bind (name hint signals nodes routes) spec
    (declare (ignore name hint))
    (compile-composition signals
                         (list :pictures (caar (last nodes))
                               (loop for item in nodes collect (apply #'brush-node item)))
                         (loop for (id key base source depth) in routes
                               collect (list (local-control id key) base source depth)))))

(defun portable-shader-form (form)
  ;; Quoted examples at a Listener must load without the original package.
  (cond ((consp form) (cons (portable-shader-form (car form)) (portable-shader-form (cdr form))))
        ((and (symbolp form) (not (keywordp form))) (intern (symbol-name form) :cl-user))
        (t form)))

(defun define-visual-module (id name source &key (group :generator) (hint "Custom GLisp"))
  "Add a visual card to Modules. ID is a keyword, NAME and HINT are captions.
SOURCE is GLisp text or a quoted shader form. GROUP is :GENERATOR,
:TRANSFORM, :EFFECT or :BLEND. Existing instances retain their own source."
  (unless (and (valid-id-p id) (<= (length (symbol-name id)) 20)
               (not (member id '(:instrument :inlet-a :inlet-b :glisp :delay :audio :fft :band :constant
                                 :sine :onset :envelope :smooth :scale :clamp :offset :mix)))
               (member group '(:generator :transform :effect :blend))
               (stringp name) (plusp (length name)) (stringp hint))
    (error "Invalid module name, label or group"))
  (let* ((brush (make-brush :op id :name name :group group :hint hint
                            :text (if (stringp source) source (code-string (portable-shader-form source) t))))
         (item (list :test id (brush-text brush) nil nil)))
    (compile-composition nil (list :pictures :test (list item)) nil)
    (setf *brushes* (append (remove id *brushes* :key #'brush-op) (list brush)))
    id))
