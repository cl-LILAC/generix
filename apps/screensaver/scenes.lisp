;;;; Stateless, time-driven renderers shared by the native widget and every output.
(defpackage #:generix.screensaver
  (:use #:cl #:generix.canvas #:generix.theme #:generix.ui #:generix.protocol)
  (:local-nicknames (#:session #:generix.session) (#:win #:generix.windows)
                    (#:tier #:generix.tier1))
  (:export #:open-screensaver #:render-scene #:screensaver-package-version
           #:screensaver-package-self-check))

(in-package #:generix.screensaver)

(define-setting :screensaver-scene (member :horizon :starfield :ribbons :plasma) :horizon
  "Animation shown in the screensaver and its preview.")
(define-setting :screensaver-speed (member :slow :normal :fast) :normal
  "Playback speed for all screensaver scenes.")

;; These palettes are the artwork. UI elements use the current desktop theme.
(defun palette (&rest stops)
  (let ((colors (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (i 256 colors)
      (multiple-value-bind (index part) (floor (* i (1- (length stops))) 256)
        (setf (aref colors i) (mix-rgba (nth index stops) (nth (1+ index) stops) (/ part 256.0)))))))

(defparameter *sines*
  (let ((table (make-array 1024 :element-type '(signed-byte 16))))
    (dotimes (i 1024 table)
      (setf (aref table i) (round (* 256 (sin (* i (/ pi 512)))))))))

(declaim (inline wave ink))
(defun wave (phase)
  (aref (the (simple-array (signed-byte 16) (1024)) *sines*) (logand phase 1023)))

(defun ink (palette i)
  (aref (the (simple-array (unsigned-byte 32) (256)) palette) (logand i 255)))

(defparameter *starlight* (palette #x293166ff #x468deeff #x9ff2ffff #xffffffff))
(defparameter *stars*
  ;; A local sequence keeps frame replay deterministic without changing *RANDOM-STATE*.
  (let ((seed 97) (stars (make-array 2048 :element-type '(unsigned-byte 16))))
    (dotimes (i 2048 stars)
      (setf seed (logand #xffffffff (+ 1013904223 (* seed 1664525)))
            (aref stars i) (ash seed -16)))))

(defun stardust (canvas x y w h tick)
  (let ((stars (the (simple-array (unsigned-byte 16) (2048)) *stars*)))
    (loop for i from 0 below 650 by 2 do
      (let ((sx (+ x (ash (* w (aref stars i)) -16)))
            (sy (+ y (ash (* h (aref stars (1+ i))) -16)))
            (glint (+ 70 (ash (wave (+ (* i 73) (ash tick -2))) -2))))
        (canvas-fill-rect canvas sx sy 1 1 (ink *starlight* glint))))))

(defun starfield (canvas x y w h tick)
  (canvas-fill-rect canvas x y w h #x030512ff)
  (stardust canvas x y w h tick)
  (let ((stars (the (simple-array (unsigned-byte 16) (2048)) *stars*))
        (cx (+ x (ash w -1) (ash (* w (wave (floor tick 17))) -11)))
        (cy (+ y (ash h -1) (ash (* h (wave (floor tick 13))) -11))))
    (loop for i from 0 below 2048 by 4 do
      ;; A near plane prevents a star shooting through infinity on wrap.
      (let* ((z (+ 96 (logand 4095 (- (aref stars i) tick))))
             (dx (ash (* w (- (aref stars (+ i 1)) 32768)) -6))
             (dy (ash (* h (- (aref stars (+ i 2)) 32768)) -6))
             (sx (+ cx (truncate dx z))) (sy (+ cy (truncate dy z)))
             (brightness (- 255 (ash z -5)))
             (tail (+ z 96)))
        (when (and (<= x sx (+ x w)) (<= y sy (+ y h)))
          (canvas-draw-line canvas (+ cx (truncate dx tail)) (+ cy (truncate dy tail))
                            sx sy (ink *starlight* (- brightness 90)))
          (canvas-fill-disc canvas sx sy (cond ((< z 450) 2) ((< z 1200) 1) (t 0))
                            (if (zerop (logand 15 (aref stars (+ i 3))))
                                #xffc880ff (ink *starlight* brightness))))))))

(defparameter *neon* (palette #x32eaffff #x4764ffff #xff40caff #xff944bff #xfff28aff #x3affaeff #x32eaffff))

(defun bounce (size time rate phase)
  ;; A triangle wave reflects at each edge, even after a long pause.
  (ash (* (1- size) (abs (- 32768 (logand 65535 (+ phase (* rate time)))))) -15))

(defun ribbons (canvas x y w h tick)
  (canvas-fill-rect canvas x y w h #x070418ff)
  (dotimes (bundle 2)
    (loop for age downfrom 20 to 0 do
      (let* ((time (+ tick (* bundle 21917) (* age -38)))
             (ax (+ x (bounce w time 9 31000))) (ay (+ y (bounce h time 14 3500)))
             (bx (+ x (bounce w time 13 4000))) (by (+ y (bounce h time 8 46999)))
             (cx (+ x (bounce w time 7 48000))) (cy (+ y (bounce h time 11 12000)))
             (dx (+ x (bounce w time 11 12000))) (dy (+ y (bounce h time 7 39000)))
             (color (ink *neon* (+ (ash tick -5) (* bundle 122) (* age 2))))
             (thickness (if (zerop age) 2 1)))
        (canvas-draw-line canvas ax ay bx by color :thickness thickness)
        (canvas-draw-line canvas bx by cx cy color :thickness thickness)
        (canvas-draw-line canvas cx cy dx dy color :thickness thickness)
        (canvas-draw-line canvas dx dy ax ay color :thickness thickness)))))

(defparameter *sky* (palette #x080929ff #x231354ff #x651876ff #xf33d86ff))
(defparameter *sun* (palette #xfff6a9ff #xffaa41ff #xff4971ff))
(defparameter *mesh* (palette #x631eaaff #xfa40baff #x693cffff #x24edffff))

(defun horizon (canvas x y w h tick)
  (let* ((cx (+ x (ash w -1))) (sky (max 1 (floor (* 55 h) 100)))
         (base (+ y sky))
         (sun-x (+ cx (ash (* w (wave (floor tick 43))) -11)))
         (radius (max 1 (floor (min w h) 6)))
         (cy (- base radius (ash (* radius (+ 256 (wave (floor tick 27)))) -11)))
         (phase (floor tick 3)))
    (dotimes (i sky)
      (canvas-fill-rect canvas x (+ y i) w 1 (ink *sky* (floor (* i 256) sky))))
    (stardust canvas x y w (floor (* sky 3) 4) tick)
    ;; The gaps between solar bands widen towards the horizon.
    (loop for dy from (- radius) below radius
          for half = (isqrt (- (* radius radius) (* dy dy)))
          for v = (floor (* 128 (+ dy radius)) radius)
          when (or (< v 104) (> (mod v 20) (floor (- v 90) 11))) do
            (canvas-fill-rect canvas (- sun-x half) (+ cy dy) (1+ (* 2 half)) 1 (ink *sun* v)))
    (canvas-fill-rect canvas x base w (- h sky) #x0b052aff)
    ;; Project a continuous height field. The row index follows the camera,
    ;; keeping the ridges attached to the receding grid instead of wobbling.
    (let ((last-x (make-array 35 :element-type 'fixnum))
          (last-y (make-array 35 :element-type 'fixnum)))
      (declare (dynamic-extent last-x last-y))
      (loop for row from 0 to 22
            for depth = (+ 1024 (ash row 8) (logand phase 255))
            for distance = (floor (* h depth depth) 83886080)
            for world = (- row (ash phase -8))
            for color = (ink *mesh* (min 255 (+ 10 (ash (- depth 1024) -4))))
            do (dotimes (i 35)
                 (let* ((k (- i 17))
                        (px (+ cx (floor (* k w depth) 36864)
                               (ash (* w (wave (+ (floor tick 21) (ash depth -4)))) -13)))
                        (ridge (max 0 (- (abs k) 3)))
                        (noise (+ 540 (wave (+ (* world 81) (* k 96)))
                                    (wave (- (* k 67) (* world 53)))))
                        (height (floor (* h ridge noise (min 256 (- depth 1024))) 10240000))
                        (py (+ base distance (- height))))
                   ;; Cull the wide near-plane edges before the rasterizer.
                   (flet ((connect (j)
                            (let ((sx (aref last-x j)))
                              (when (and (< (min sx px) (+ x w)) (>= (max sx px) x))
                                (canvas-draw-line canvas sx (aref last-y j) px py color)))))
                     (when (plusp row) (connect i))
                     (when (plusp i) (connect (1- i))))
                   (setf (aref last-x i) px (aref last-y i) py)))))))

(defparameter *lava*
  (palette #x140831ff #x593ce5ff #x20dfeaff #x2819a3ff #xdb267eff #xffaf40ff #xff4964ff #x140831ff))

(defun plasma (canvas x y w h tick)
  ;; Quantized like an indexed-color demo. Limit samples even on large outputs.
  (let* ((step (max 1 (ceiling (max w h) 256)))
         (t1 (ash tick -2)) (t2 (ash tick -3))
         (u-step (max 1 (floor (* 2304 step) (max w h)))))
    (loop for dy from 0 below h by step for v from 0 by u-step
          for a = (wave (+ v t1))
          do (loop for dx from 0 below w by step for u from 0 by u-step
                   for b = (wave (- u t1))
                   for c = (wave (+ (ash (+ u v) -1) t2))
                   for d = (wave (+ (ash (- u v) -1) a b))
                   do (canvas-fill-rect canvas (+ x dx) (+ y dy) step step
                                        (ink *lava* (+ (ash t2 -2) (ash (+ a b c d) -3))))))))

(defun render-scene (canvas x y w h elapsed-ms &key (scene (setting-value :screensaver-scene))
                                                   (speed (setting-value :screensaver-speed)))
  "Paint SCENE at ELAPSED-MS into a clipped rectangle of CANVAS, scaled by SPEED."
  (when (and (plusp w) (plusp h))
    (with-widget-clip (canvas x y w h)
      (let ((tick (ecase speed (:slow (ash elapsed-ms -1)) (:normal elapsed-ms) (:fast (* 2 elapsed-ms)))))
        (ecase scene
          (:horizon (horizon canvas x y w h tick))
          (:starfield (starfield canvas x y w h tick))
          (:ribbons (ribbons canvas x y w h tick))
          (:plasma (plasma canvas x y w h tick)))))))

(defun render-output (canvas elapsed-ms)
  (render-scene canvas 0 0 (canvas-width canvas) (canvas-height canvas) elapsed-ms))

(setf session:*screensaver-renderer* 'render-output)
