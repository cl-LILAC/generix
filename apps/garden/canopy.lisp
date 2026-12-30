;;;; Foliage for an aging maple. Build a sheet of single leaves, pairs
;;;; with a leader, and five-leaf fans from the original engravings.
(in-package #:generix.garden)

(defconstant +plate+ 1440)

(defun clamp (x lo hi) (min hi (max lo x)))

(defstruct blade anchor angle size tone order)

(defun foliage-stage (year)
  ;; Change the engraving only when buds renew under the winter snow.
  (cond ((< year 3) nil) ((< year 28) 0) ((< year 120) 1) (t 2)))

(defun wood-age (year)
  ;; Weeks to form the scaffold, months to become a veteran. Later rings
  ;; continue to accumulate slowly without overwhelming the pot.
  (+ (* .56 (min 1.0 (/ year 42.0)))
     (* .52 (min 1.0 (/ (max 0 (- year 42)) 160.0)))
     (* .32 (/ year (+ 3650.0 year)))))

;; A leaf or a short spray occupies one pose. The first eleven atlas
;; entries stay single for the falling leaves and the three on the moss.
(defun leaf-count (k stage)
  (let ((p (mod k 100)))
    (if (or (null stage) (< p 11)) 1
        (let ((h (mod (* 37 (- p 11)) 89)))
          (cond ((< h (aref #(49 11 2) stage)) 1)
                ((< h (aref #(89 64 21) stage)) 3)
                (t 5))))))

(defun tile-start (i)
  (* 4 (+ (* 144 (mod i 10)) (* 144 +plate+ (floor i 10)))))
(defun stamp-blade (a dst base source x y angle scale ink)
  (declare (type (simple-array (unsigned-byte 8) (*)) a dst)
           (type fixnum base source ink) (type single-float scale angle x y)
           (optimize (speed 3) (safety 1)))
  (let ((c (/ (cos angle) scale)) (s (/ (sin angle) scale)))
    (loop for j fixnum from 2 to 141 for dy single-float = (- j y) do
      (loop for i fixnum from 2 to 141
            for dx single-float = (- i x)
            for sx fixnum = (round (+ 9.5 (* c dx) (* s dy)))
            for sy fixnum = (round (+ 72.0 (* c dy) (* -1.0 s dx)))
            when (and (<= 0 sx 143) (<= 0 sy 143))
              do (let* ((k (+ source (* 4 (+ sx (* sy +plate+)))))
                        (n (+ base (* 4 (+ i (* j +plate+))))))
                   (when (> (aref a (+ k 3)) 90)
                     (setf (aref dst n) (clamp (+ (aref a k) ink) 0 255)
                           (aref dst (+ n 1)) (aref a (+ k 1))
                           (aref dst (+ n 2)) (aref a (+ k 2))
                           (aref dst (+ n 3)) (aref a (+ k 3)))))))))
(defun spray-atlas (a stage)
  (unless stage (return-from spray-atlas a))
  (let ((dst (copy-seq a)))
    (loop for p from 11 below 100 for n = (leaf-count p stage)
          for base = (tile-start p)
          when (> n 1) do
      (loop for y from 0 below 144 for k = (+ base (* y 4 +plate+)) do
        (fill dst 0 :start k :end (+ k (* 144 4))))
      (let ((j 0))
        (flet ((randomness (scale) (* scale (- (noise-at p (incf j)) .5))))
          (flet ((blade (x angle size tone)
                   (stamp-blade a dst base (tile-start (mod (+ p (* 29 j)) 100))
                                x 72.0 (+ angle (randomness .27)) (+ size (randomness .04))
                                (+ tone (round (randomness 37))))))
            (loop for x from 9 to (if (= n 5) 78 58) do
              (loop for y from 71 to 72 for k = (+ base (* 4 (+ x (* +plate+ y)))) do
                (setf (aref dst k) 78 (aref dst (+ k 1)) 109
                      (aref dst (+ k 2)) 58 (aref dst (+ k 3)) 255)))
            (if (= n 5)
                (progn
                  (dolist (s '(-1 1)) (blade (+ 17.0 (randomness 6)) (* s 1.16) .435 -23))
                  (dolist (s '(-1 1)) (blade (+ 47.0 (randomness 9)) (* s .81) .465 -5))
                  (blade (+ 74.0 (randomness 6)) .0 .48 14))
                (progn
                  (dolist (s '(-1 1)) (blade (+ 18.0 (randomness 9)) (* s .86) .525 -14))
                  (blade (+ 55.0 (randomness 8)) .0 .595 11)))))))
    dst))

;; Light is strongest on the outside of the low arms. Keep the trunk
;; fork in shade and let the lower branches reach sideways.
(defun inside-fork (p fork)
  (let* ((d (abs (- p fork)))
         (v (clamp (/ (- 346 d) 215) 0.0 1.0)))
    (* v v (- 3 (* 2 v)))))

(defun canopy-tip (tip b stage fork height size)
  (unless stage (return-from canopy-tip tip))
  (let* ((v (- tip b)) (x (realpart v)) (y (imagpart v))
         (width (aref #(1.4 2.38 3.48) stage))
         (up (aref #(1.05 1.18 1.46) stage))
         (low (clamp (/ (+ 10 (imagpart b)) 205) 0.0 1.0))
         (open (- 1.0 (* .95 (inside-fork b fork))))
         (side (clamp (/ (- (realpart b) (realpart fork)) 200) -1.0 1.0))
         (reach (* size open (aref #(8 36 66) stage) side low))
         (top (* (aref #(.0 .45 1.0) stage) (clamp (/ (- (imagpart +base+) (imagpart b) (* .75 height)) (* .15 height)) 0.0 1.0)))
         (middle (- 1.0 (clamp (/ (abs (- (realpart b) (+ (realpart fork) 100))) 330) 0.0 1.0))))
    (+ b (complex (+ reach (* x (+ 1 (* (- width 1) open) (* top 1.15))))
                  (+ (* y (+ 1 (* open (- up 1)))) (* .048 (abs x) width)
                     (* -.077 (abs reach)) (* size top (- 42 (* 66 middle))))))))

(defun leafy (blades stage fork)
  (unless stage (return-from leafy blades))
  ;; Spread a fixed budget evenly over the crown. Never truncate the
  ;; last limb or let an entry spill into the next row of the pose map.
  (let* ((n (length blades)) (limit (min n (aref #(1450 1600 1750) stage)))
         (out (loop for b in blades for i from 1
                    when (> (floor (* i limit) n) (floor (* (1- i) limit) n))
                      collect b)))
    (loop for b in out for k from 11 for ct = (leaf-count k stage)
          for anchor = (blade-anchor b)
          for inner = (inside-fork anchor fork)
          for drops = (sin (blade-angle b))
          for shade = (+ (* 50 inner) (* 21 drops)
                         (* 12 (clamp (/ (+ 260 (imagpart anchor)) 610) 0.0 1.0)))
          do (setf (blade-size b) (* (blade-size b) (case ct (1 1.0) (3 1.84) (5 2.18))
                                    (- 1 (* .60 inner)))
                   (blade-tone b) (clamp (- (blade-tone b) shade) 0 255)))
    (assert (<= (+ 11 (length out)) 2048))
    out))
