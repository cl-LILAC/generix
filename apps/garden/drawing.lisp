;;;; Draw in material space only at structural changes. The light and wind
;;;; passes can then move the print without re-tessellating a single twig.
(in-package #:generix.garden)

(defconstant +plate+ 1440)

(defun clamp (x lo hi) (min hi (max lo x)))
;; A fitted material sheet stays fixed during camera motion. The pot is
;; always printed in world space. Only wood and buds need a fitted sheet.
(defstruct (lens (:constructor lens (x y scale))) x y scale)
(defvar *sheet* (lens 0.0 0.0 1.0))

(defun opening-flush (root opening)
  (when opening (floor (- (reduce #'max (shoots root) :key #'shoot-id) 100) 3)))

(defun extension (s latest opening)
  (if (and latest (= latest (floor (- (shoot-id s) 100) 3))) opening 1.0))

(defun fit-tree (root &optional opening)
  (let ((west 0) (east 1000) (north 0) (latest (opening-flush root opening)))
    (walk-tree root
      (lambda (s parent)
        ;; Ease the automatic framing at the same speed as a new shoot.
        (let* ((a (point parent))
               (p (+ a (* (extension s latest opening) (- (point s) a)))))
          (setf west (min west (- (realpart p) 135))
                east (max east (+ (realpart p) 135))
                north (min north (- (imagpart p) 135))))))
    (let ((span (max (- east west) (- 1000 north))))
      (lens (/ (- (+ west east) span) 2.0) (float (- 1000 span)) (/ 1000.0 span)))))

(defun origin (lens) (complex (lens-x lens) (lens-y lens)))
(defun project (lens p) (* (- p (origin lens)) (lens-scale lens)))
(defun unproject (lens p) (+ (origin lens) (/ p (lens-scale lens))))

(defun curve (a b bend u)
  (+ a (* (- b a) u)
     ;; A lateral bough bows under its own weight between the two nodes.
     (* #c(0 0.23) (abs (realpart (- b a))) u (- 1 u))
     (* #c(0 1) (signum (- b a)) 4 u (- 1 u)
        (+ bend (* .049 (abs (- b a)) (sin (* 6.28 u)))))))

;; Unboxed single-float curve evaluator matching CURVE exactly, with 0 B heap allocation.
(declaim (inline curve-xy))
(defun curve-xy (ax ay bx by bend u)
  (declare (type single-float ax ay bx by bend u)
           (optimize (speed 3) (safety 1)))
  (let* ((dx (- bx ax))
         (dy (- by ay))
         (len (sqrt (+ (* dx dx) (* dy dy))))
         (u1 (* u (- 1.0f0 u)))
         (s (* 4.0f0 u1 (+ bend (* 0.049f0 len (sin (* 6.28f0 u))))))
         (inv-len (if (> len 0.0f0) (/ 1.0f0 len) 0.0f0)))
    (declare (type single-float dx dy len u1 s inv-len))
    (values (+ ax (* dx u) (* (- dy) inv-len s))
            (+ ay (* dy u) (* 0.23f0 (abs dx) u1) (* dx inv-len s)))))

;; A nib with a dark outline, longitudinal grain and a pale upper ridge.
;; Lay down disks in material channels R=value G=kind B=exposure A=coverage.
(defun nib (data x y r seed bud)
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type single-float x y r) (type fixnum seed)
           (optimize (speed 3) (safety 1)))
  (let* ((rr (* r r))
         (inv-r (/ 1.0f0 r))
         (j0 (max 0 (the fixnum (ceiling (- y r)))))
         (j1 (min 1439 (the fixnum (floor (+ y r)))))
         (i0 (max 0 (the fixnum (ceiling (- x r)))))
         (i1 (min 1439 (the fixnum (floor (+ x r)))))
         (kind (if bud 66 20)))
    (declare (type single-float rr inv-r)
             (type fixnum j0 j1 i0 i1 kind))
    (loop for j fixnum from j0 to j1
          for dy single-float = (- (float j 1.0f0) y)
          for dy2 single-float = (* dy dy)
          for dy37 single-float = (* 0.37f0 dy)
          for row-base fixnum = (the fixnum (* j +plate+))
          for j-term fixnum = (the fixnum (+ seed (the fixnum (* 7 (the fixnum (ash j -2)))))) do
      (loop for i fixnum from i0 to i1
            for dx single-float = (- (float i 1.0f0) x)
            when (<= (+ (* dx dx) dy2) rr) do
              (let* ((offset (the fixnum (ash (the fixnum (+ i row-base)) 2)))
                     (edge (* (+ dx dy37) inv-r))
                     (shine (max 0.0f0 (- 1.0f0 (abs (+ edge 0.42f0)))))
                     (grain (logand 63 (the fixnum (+ j-term
                                                      (the fixnum (* 741 i))
                                                      (the fixnum (* 13 (the fixnum (ash (the fixnum (+ (the fixnum (* i 7)) j)) -4))))))))
                     (v (if bud 159
                            (if (or (> (abs edge) 0.92f0) (< grain 9)) 33
                                (the fixnum (+ (the fixnum (truncate (+ 16.5f0 (* 109.0f0 shine)))) grain))))))
                (declare (type single-float edge shine)
                         (type fixnum offset grain v))
                (setf (aref data offset) (logand #xFF v)
                      (aref data (the fixnum (+ 1 offset))) kind
                      (aref data (the fixnum (+ 2 offset))) (the fixnum (truncate (+ 0.5f0 (* 229.0f0 shine))))
                      (aref data (the fixnum (+ 3 offset))) 255))))))

(defun stroke (data a b bend start end seed &optional bud)
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type fixnum seed)
           (optimize (speed 3) (safety 1)))
  (let* ((ax (float (realpart a) 1.0f0)) (ay (float (imagpart a) 1.0f0))
         (bx (float (realpart b) 1.0f0)) (by (float (imagpart b) 1.0f0))
         (bf (float bend 1.0f0))
         (sf (float start 1.0f0)) (ef (float end 1.0f0))
         (dx (- bx ax)) (dy (- by ay))
         (dist (sqrt (+ (* dx dx) (* dy dy))))
         (n (max 1 (the fixnum (ceiling (* 1.9f0 dist)))))
         (inv-n (/ 1.0f0 (float n 1.0f0)))
         (sh *sheet*)
         (lx (float (lens-x sh) 1.0f0))
         (ly (float (lens-y sh) 1.0f0))
         (lscale (float (lens-scale sh) 1.0f0))
         (pscale (* 1.44f0 lscale))
         (dr (- ef sf)))
    (declare (type single-float ax ay bx by bf sf ef dx dy dist inv-n lx ly lscale pscale dr)
             (type fixnum n))
    (loop for i fixnum from 0 to n
          for u single-float = (* (float i 1.0f0) inv-n) do
            (multiple-value-bind (cx cy) (curve-xy ax ay bx by bf u)
              (declare (type single-float cx cy))
              (nib data
                   (* pscale (- cx lx))
                   (* pscale (- cy ly))
                   (max 0.96f0 (* pscale (+ sf (* u dr))))
                   seed bud)))))

(defstruct blade anchor angle size tone order)
(defun draw-tree (data root year opening)
  (let ((blades nil)
        (latest (opening-flush root opening)))
    (labels ((spray (s a b size)
               ;; Buds and fine twigs renew each spring, even in a full
               ;; crown. Older wood and the pruning targets remain stable.
               (let ((id (shoot-id s)) (seq (* 181 year)))
                 (flet ((rand (n) (* n (noise-at id (incf seq)))))
                   (dotimes (k (if (shoot-children s) 1 5))
                     (let* ((theta (+ (phase (- b a)) (* k 2.4) (rand .53)))
                            (tip (+ b (* (cis theta) size (+ 11 (rand 36)))))
                            (tone (+ 60 (rand 121))))
                       (stroke data b tip (- (rand 11) 5) 1.25 .53 id)
                       (stroke data tip (+ tip (* 6 (cis theta))) 0 1.9 .4 0 t)
                       (dotimes (leaf 4)
                         (push (make-blade :anchor tip :angle (+ -.54 (* 1.24 leaf) (rand 1.48))
                                           :size (* size (+ 19 (rand 21))) :tone (+ tone (rand 83) -27)
                                           :order (+ 12 (rand 237))) blades)))))))
             (branch (s parent)
               (let* ((a (point parent))
                      (size (extension s latest opening))
                      (b (+ a (* size (- (point s) a))))
                      (r (+ (shoot-radius s) (* .83 (sqrt (1- (length (shoots s)))))))
                      (children (shoot-children s)))
                 (stroke data a b (* size (shoot-bend s)) (* r 1.18) (* r .68) (shoot-id s))
                 (when (or (null children) (and (prunable-p s) (null (cdr children))))
                   (spray s a b size))
                 (dolist (c children) (branch c s)))))
      (dolist (end '(#c(291 776) #c(352 797) #c(424 791) #c(511 796) #c(597 771)))
        (stroke data +base+ end (if (< (realpart end) 433) -9 9) 14 .8 9))
      (branch root nil))
    blades))

(defun pack-leaves (blades data grid)
  ;; At most 79 terminal sprays in a crown of 156 shoots. Candidate bins
  ;; put foreground leaves first, with a terminator even for a dense crown.
  (let ((cells (make-array 1024 :initial-element nil)))
    (fill grid 0)
    (fill data 0)
    (labels ((store-rgba (array pixel &rest values)
               (loop for value in values for k from (* pixel 4) do
                 (setf (aref array k) (clamp (round value) 0 255))))
             (pack (id p)
               (setf p (project *sheet* p))
               (multiple-value-bind (x xr) (floor (* (realpart p) 65.025d0) 255)
                 (multiple-value-bind (y yr) (floor (* (imagpart p) 65.025d0) 255)
                   (store-rgba data id x y xr yr))))
             (index-at (id p size)
               (setf p (project *sheet* p))
               (let ((r (* 1.66 size (lens-scale *sheet*))))
                 (flet ((cell (x) (clamp (floor (* .032 x)) 0 31)))
                   (loop for y from (cell (- (imagpart p) r)) to (cell (+ (imagpart p) r)) do
                     (loop for x from (cell (- (realpart p) r)) to (cell (+ (realpart p) r))
                           do (push id (aref cells (+ x (* 32 y)))))))))
             (put (id b)
               (let ((p (blade-anchor b)) (s (blade-size b)))
                 (pack id p)
                 (store-rgba data (+ 2048 id) (* 255 (mod (/ (blade-angle b) (* 2 pi)) 1))
                             (* s 4 (lens-scale *sheet*)) (blade-tone b) (blade-order b))
                 (index-at id p s))))
      (loop for b in blades for i from 11 do (put i b))
      (loop for (x y a s) in '((199 790 2.6 22) (340 806 -1.1 25) (553 785 .73 20))
            for i from 8 do
              (put i (make-blade :anchor (complex x y) :angle a :size s :tone 186 :order 199)))
      ;; The soloists fly from actual buds to the moss.
      (dotimes (i 8)
        (let* ((p (blade-anchor (nth (floor (* i (length blades)) 8) blades)))
               (dest (complex (clamp (+ (realpart p) 48) 165 850) (+ 777 (mod (* 11 i) 29)))))
          (put i (make-blade :anchor p :angle (+ .6 (* .17 i)) :size 30 :tone 164 :order 232))
          (pack (+ 4096 i) dest)
          (index-at i dest 30)))
      (loop for ids across cells for cell from 0 do
        (loop for id in ids repeat 255 for slot from (* cell 256) do
          (store-rgba grid slot (mod (1+ id) 256) (ash (1+ id) -8) 0 255))))))
