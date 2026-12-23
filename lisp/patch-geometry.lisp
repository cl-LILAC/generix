;;;; Shared patch canvas math. Editor state, port types and clocks belong to
;;;; the caller. Drawing and probing traverse exactly the same integer path.
(defpackage #:generix.patch
  (:use #:cl #:generix.canvas)
  (:export #:pixels #:units #:zoom-origin #:socket-hit-p #:snap-distance
           #:draw-wire #:wire-hit-p))
(in-package #:generix.patch)

(defun pixels (zoom distance)
  "Project a patch DISTANCE into pixels at ZOOM percent."
  (round (* distance zoom) 100))

(defun units (zoom distance)
  "Convert a pixel DISTANCE into patch units at ZOOM percent."
  (round (* distance 100) zoom))

(defun zoom-origin (origin pointer zoom next-zoom)
  "Reposition ORIGIN so POINTER stays over the same point at NEXT-ZOOM."
  (- pointer (round (* next-zoom (- pointer origin)) zoom)))

(defun socket-hit-p (zoom x y jack-x jack-y)
  "Test an exact socket hit in pixels, retaining a usable target when zoomed out."
  (let ((radius (min 18 (max 6 (pixels zoom 13)))))
    (and (<= (abs (- x jack-x)) radius) (<= (abs (- y jack-y)) radius))))

(defun snap-distance (x y jack-x jack-y best)
  "Return squared pixel distance if nearer than BEST, or NIL. Use 441 for a 21 px reach."
  (let* ((dx (- x jack-x)) (dy (- y jack-y))
         (distance (+ (* dx dx) (* dy dy))))
    (and (< distance best) distance)))

(defun near-segment-p (x y x2 y2 probe-x probe-y)
  (let* ((dx (- x2 x)) (dy (- y2 y))
         (px (- probe-x x)) (py (- probe-y y))
         (area (max 1 (+ (* dx dx) (* dy dy))))
         (n (max 0 (min area (+ (* px dx) (* py dy)))))
         (ex (- px (round (* n dx) area))) (ey (- py (round (* n dy) area))))
    (<= (+ (* ex ex) (* ey ey)) 25)))

(defun cubic-coordinate (a b c d i)
  (let ((j (- 24 i)))
    (round (+ (* j j j a) (* 3 i j j b) (* 3 i i j c) (* i i i d)) 13824)))

(defun trace-wire (zoom x y x2 y2 canvas ink width probe-x probe-y)
  ;; Use local calls, no retained path or sampled point list per paint.
  (labels ((segment (x y x2 y2)
             (cond (canvas
                    (when (and (>= (max x x2) (- width)) (>= (max y y2) (- width))
                               (<= (min x x2) (+ width (canvas-width canvas)))
                               (<= (min y y2) (+ width (canvas-height canvas))))
                      (canvas-draw-line canvas x y x2 y2 ink :thickness width)))
                   ((near-segment-p x y x2 y2 probe-x probe-y)
                    (return-from trace-wire t))))
           (arc (x y cx cy dx dy x2 y2)
             (let ((px x) (py y))
               (loop for i from 1 to 24
                     for nx = (cubic-coordinate x cx dx x2 i)
                     for ny = (cubic-coordinate y cy dy y2 i)
                     do (segment px py nx ny) (setf px nx py ny)))))
    (let ((gap (- x2 x)))
      (cond
        ((<= gap (pixels zoom 16))
         ;; Return through a channel between rows.
         (let* ((r (pixels zoom 15)) (right (+ x r)) (left (- x2 r))
                (mid (if (< (abs (- y2 y)) (pixels zoom 83))
                         (+ (max y y2) (pixels zoom 51))
                         (+ y (pixels zoom (if (> y2 y) 51 -61))))))
           (arc x y (+ x r r) y (+ x r r) mid right mid)
           (segment right mid left mid)
           (arc left mid (- left r) mid (- left r) y2 x2 y2)))
        ((and (> gap (pixels zoom 300)) (> (abs (- y2 y)) (pixels zoom 110)))
         ;; Leave the source row gradually, approaching through the gutter.
         (arc x y (+ x (round (* 7 gap) 10)) y (- x2 (pixels zoom 21)) y2 x2 y2))
        (t (let ((bend (round gap 2)))
             (arc x y (+ x bend) y (- x2 bend) y2 x2 y2))))))
  nil)

(defun draw-wire (canvas zoom x y x2 y2 ink width)
  "Draw an output-to-input patch cable between pixel endpoints on CANVAS."
  (trace-wire zoom x y x2 y2 canvas ink width nil nil))

(defun wire-hit-p (zoom x y x2 y2 probe-x probe-y)
  "True when PROBE-X and PROBE-Y lie within five pixels of the displayed cable."
  (trace-wire zoom x y x2 y2 nil nil nil probe-x probe-y))
