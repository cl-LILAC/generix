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

;; A nib with a dark outline, longitudinal grain and a pale upper ridge.
;; Lay down disks in material channels R=value G=kind B=exposure A=coverage.
(defun nib (data x y r seed bud)
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type single-float x y r) (type fixnum seed)
           (optimize (speed 3)))
  (let ((rr (* r r)))
    (loop for j fixnum from (max 0 (ceiling (- y r))) to (min 1439 (floor (+ y r)))
          for dy = (- (float j) y) do
      (loop for i fixnum from (max 0 (ceiling (- x r))) to (min 1439 (floor (+ x r)))
            for dx = (- (float i) x)
            for d = (+ (* dx dx) (* dy dy))
            when (<= d rr) do
              (let* ((offset (* 4 (+ i (* j +plate+))))
                     (edge (/ (+ dx (* .37 dy)) r))
                     (shine (max 0.0 (- 1.0 (abs (+ edge .42)))))
                     (grain (logand 63 (+ seed (* 741 i) (* 7 (ash j -2)) (* 13 (ash (+ (* i 7) j) -4)))))
                     (v (if bud 159
                            (if (or (> (abs edge) .92) (< grain 9)) 33
                                (round (+ 16.0 (* 109 shine) grain))))))
                (setf (aref data offset) v (aref data (+ 1 offset)) (if bud 66 20)
                      (aref data (+ 2 offset)) (round (* 229 shine))
                      (aref data (+ 3 offset)) 255))))))

(defun stroke (data a b bend start end seed &optional bud)
  (let ((n (max 1 (ceiling (* 1.9 (abs (- b a)))))))
    (loop for i from 0 to n for u = (/ (float i) n)
          for p = (* 1.44 (project *sheet* (curve a b bend u)))
          do (nib data (realpart p) (imagpart p)
                  (max .96 (* 1.44 (lens-scale *sheet*) (+ start (* u (- end start))))) seed bud))))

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
