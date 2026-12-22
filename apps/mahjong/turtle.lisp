(in-package #:generix.mahjong)

;; Coordinates count half tiles. The two offset wings and the cap overlap
;; several neighbours. This is the common geometry for rules and painting.
(defstruct spot x y z above left right)

(defun turtle ()
  (let ((spots (make-array 144 :fill-pointer 0)))
    (flet ((add (x y z) (vector-push (make-spot :x x :y y :z z) spots)))
      (loop for n in '(12 8 10 12 12 10 8 12) for y from 0 by 2 do
        (when (= y 8) (add 0 7 0) (add 26 7 0) (add 28 7 0))
        (dotimes (i n) (add (+ (- 14 n) (* 2 i)) y 0)))
      (loop for n in '(6 4 2 1) for z from 1 do
        (dotimes (j n)
          (dotimes (i n) (add (+ (- 14 n) (* 2 i)) (+ (- 8 n) (* 2 j)) z)))))
    (assert (= (length spots) 144))
    (loop for s across spots do
      (loop for other across spots for j from 0
            for dx = (- (spot-x other) (spot-x s))
            for dz = (- (spot-z other) (spot-z s))
            when (< (abs (- (spot-y other) (spot-y s))) 2) do
              (cond ((and (plusp dz) (< (abs dx) 2)) (push j (spot-above s)))
                    ((and (zerop dz) (= dx -2)) (push j (spot-left s)))
                    ((and (zerop dz) (= dx 2)) (push j (spot-right s))))))
    spots))

(defparameter *spots* (turtle))

(defun free-tile-p (above left right)
  "A tile is free if ABOVE is empty and at least one of LEFT and RIGHT is empty."
  (and (null above) (or (null left) (null right))))

(defun matching-faces-p (a b)
  "Match two face numbers from 0 to 41. Flowers 34-37 and seasons 38-41 match by group."
  (and (typep a '(integer 0 41)) (typep b '(integer 0 41))
       (or (= a b) (and (<= 34 a 37) (<= 34 b 37)) (and (>= a 38) (>= b 38)))))

(defstruct deal
  faces route
  (live (make-array 144 :element-type 'bit :initial-element 1) :type simple-bit-vector)
  (left 144) action)

(declaim (inline present-p))
(defun present-p (d i) (= 1 (sbit (deal-live d) i)))

(defun available-p (d i)
  (and (typep i '(integer 0 143)) (present-p d i)
       (let ((s (aref *spots* i)))
         (flet ((occupied (side) (loop for j in side thereis (present-p d j))))
           (free-tile-p (occupied (spot-above s)) (occupied (spot-left s))
                        (occupied (spot-right s)))))))

(defun match-p (d i j)
  (and (/= i j) (available-p d i) (available-p d j)
       (matching-faces-p (aref (deal-faces d) i) (aref (deal-faces d) j))))

(defun remove-pair (d i j)
  "Return a new snapshot only for two different, free, matching tiles."
  (when (match-p d i j)
    (let ((bits (copy-seq (deal-live d))))
      (setf (sbit bits i) 0 (sbit bits j) 0)
      (make-deal :faces (deal-faces d) :route (deal-route d) :live bits
                 :left (- (deal-left d) 2) :action (vector i j)))))

(defun first-deal ()
  (make-deal :faces *first-faces* :route *first-route*))

(defun shuffled-route (state)
  ;; Plan removals on an unmarked Turtle. A rare dead end (e.g., the last
  ;; two stacked) discards the plan. A known route bounds generation time.
  (let ((route (make-array 144)) (open (make-array 144 :fill-pointer 0)))
    (dotimes (attempt 12 *first-route*)
      (let ((d (make-deal)))
        (loop for k below 144 by 2 do
          (setf (fill-pointer open) 0)
          (dotimes (i 144) (when (available-p d i) (vector-push i open)))
          (when (< (length open) 2) (return))
          (let ((a (random (length open) state)))
            (rotatef (aref open a) (aref open (1- (length open)))))
          (let* ((i (vector-pop open)) (j (aref open (random (length open) state))))
            (setf (sbit (deal-live d) i) 0 (sbit (deal-live d) j) 0
                  (aref route k) i (aref route (1+ k)) j))
          finally (return-from shuffled-route route))))))

(defun shuffle (v state)
  (loop for i downfrom (1- (length v)) above 0 do
    (rotatef (aref v i) (aref v (random (1+ i) state))))
  v)

(defun new-deal (&optional (state (make-random-state t)))
  (let* ((route (shuffled-route state)) (faces (make-array 144))
         (pairs (shuffle (coerce (loop for i below 72 collect i) 'vector) state))
         (flowers (shuffle (vector 34 35 36 37) state))
         (seasons (shuffle (vector 38 39 40 41) state)))
    (loop for pair across pairs for k from 0 by 2 do
      (dotimes (side 2)
        (setf (aref faces (aref route (+ k side)))
              (cond ((< pair 68) (floor pair 2))
                    ((< pair 70) (aref flowers (+ side (* 2 (- pair 68)))))
                    (t (aref seasons (+ side (* 2 (- pair 70)))))))))
    (make-deal :faces faces :route route)))

(defun find-pair (d &optional selected)
  "Prefer the recorded route, falling back to legal alternatives after a divergence."
  (let ((path (deal-route d)))
    (loop for k below 144 by 2 for i = (aref path k) for j = (aref path (1+ k))
          when (and (or (null selected) (= selected i) (= selected j)) (match-p d i j))
            do (return-from find-pair (values i j))))
  (dotimes (i 144)
    (when (and (or (null selected) (= i selected)) (available-p d i))
      (dotimes (j 144)
        (when (match-p d i j) (return-from find-pair (values i j)))))))

(defun replay-route (d)
  (loop with route = (deal-route d) for k below 144 by 2 do
    (setf d (remove-pair d (aref route k) (aref route (1+ k))))
    (unless d (error "Invalid Turtle solution.")))
  d)
