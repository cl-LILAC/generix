;;;; The first fork. Geometry uses the 1000-unit square of the botanical print.
(in-package #:generix.garden)

(defconstant +capacity+ 104)
(defconstant +year+ 86400)
(defstruct (shoot (:constructor shoot (id x y bend radius &rest children)))
  id x y bend radius children)
(defstruct (maple (:conc-name tree-) (:constructor %maple (planted root)))
  planted root (hour 0) (cuts 0))

(defun maple-root (tree)
  "Return the root of TREE, a Japanese maple. Treat the result as immutable."
  (tree-root tree))

(defun sapling (&optional (planted (get-universal-time)))
  "Plant a young maple at universal time PLANTED, with a leader and two lateral shoots."
  (%maple planted
    (shoot 1 371 542 -27 12
      (shoot 2 442 448 9 8
        (shoot 3 424 320 -17 5
          (shoot 4 470 235 11 3
            (shoot 5 528 202 6 1) (shoot 6 459 176 -4 1))
          (shoot 7 340 285 -13 3
            (shoot 8 267 264 9 1) (shoot 9 317 215 -4 1)))
        (shoot 10 558 390 13 4
          (shoot 11 651 332 -18 3
            (shoot 12 736 321 6 1) (shoot 13 657 260 7 1))
          (shoot 14 572 320 -6 1)))
      (shoot 15 503 516 -17 4
        (shoot 16 617 501 16 2))
      (shoot 17 284 464 -10 4
        (shoot 18 190 455 -8 2)
        (shoot 19 245 385 13 1)))))

(defun branch-form (limb)
  "Describe LIMB as a nested Lisp expression, including its stable branch numbers."
  (list* (if (shoot-children limb) 'fork 'bud) (shoot-id limb)
         (mapcar #'branch-form (shoot-children limb))))

(defun find-shoot (root id)
  (when id
    (if (= (shoot-id root) id) root
        (loop for child in (shoot-children root)
              thereis (find-shoot child id)))))

(defun prunable-p (s)
  ;; Leave the first two sections of the trunk as a permanent stock.
  (and s (> (shoot-id s) 2)))

(defun prune (tree id)
  "Return a maple without shoot ID and its descendants. TREE is never mutated."
  (unless (prunable-p (find-shoot (tree-root tree) id))
    (error "Choose a living side shoot."))
  (labels ((cut (s)
             (let ((new (copy-shoot s)))
               (setf (shoot-children new)
                     (loop for c in (shoot-children s) unless (= id (shoot-id c))
                           collect (cut c)))
               new)))
    (let ((new (copy-maple tree)))
      (setf (tree-root new) (cut (tree-root tree)))
      (incf (tree-cuts new))
      new)))

(defun noise-at (id tick)
  ;; A local stream per shoot. Looking into a possible future cannot use up
  ;; randomness in the living tree or move a neighbouring spray of leaves.
  (let* ((k (logand #xffffffff (+ (* 1664525 id) (* 1013904223 tick))))
         (m (logand #xffffffff (* #x45d9f3b (logxor k (ash k -16))))))
    (/ (logand #xffff (logxor m (ash m -16))) 65536.0)))

(defun walk-tree (root fn)
  (labels ((visit (s parent)
             (funcall fn s parent)
             (dolist (c (shoot-children s)) (visit c s))))
    (visit root nil)))

(defun shoots (root)
  (let (all)
    (walk-tree root (lambda (s p) (declare (ignore p)) (push s all)))
    all))

(defun sunlit-p (s all)
  (not (loop for other in all
             thereis (and (< (shoot-y other) (- (shoot-y s) 32))
                          (< (abs (- (shoot-x other) (shoot-x s))) 85)))))

(defun proposal (s parent all hour)
  ;; Try both sides of the growing tip. Favour an open patch of sky.
  (let* ((id (shoot-id s)) (x (shoot-x s)) (y (shoot-y s))
         (angle (atan (- y (shoot-y parent)) (- x (shoot-x parent))))
         (bright (sunlit-p s all))
         (reach (if bright 73 53))
         (phase (noise-at id hour))
         (best 0) point)
    (dolist (offset '(0.0 -0.86 0.86 -1.45 1.45))
      (let* ((a (+ angle offset (* .84 (- phase .5))))
             (px (round (+ x (* reach (cos a)))))
             (py (round (+ y (* reach (sin a)) -11))))
        (when (and (<= 115 px 886) (<= 118 py 581)
                   (not (loop for o in all
                              thereis (< (+ (expt (- (shoot-x o) px) 2)
                                            (expt (- (shoot-y o) py) 2)) 1950))))
          (let ((score (+ (if bright 5 1) (* 2 phase) (* -.65 (abs offset))
                          (if (< py y) 1 0) (if (and bright (> y 445)) 3 0) (if (shoot-children s) -2 0))))
            (when (> score best)
              (setf best score point (list s px py (round (* 20 (- phase .5))))))))))
    (values point best)))

(defun flush-buds (root hour)
  ;; ROOT belongs to a private copy. The canopy shares a finite supply of
  ;; energy. Once it fills the pot's silhouette, a cut can open it again.
  ;; A flush has three numbered positions. This keeps IDs stable across
  ;; save/load even if every shoot made during an earlier flush was cut.
  (let* ((all (shoots root)) (budget (min 3 (- +capacity+ (length all)))) options)
    (when (plusp budget)
      (walk-tree root
        (lambda (s p)
          (when (and p (< (length (shoot-children s)) 2)
                     (or (null (shoot-children s)) (oddp (shoot-id s)) (= (shoot-id s) 2)))
            (multiple-value-bind (plan score) (proposal s p all hour)
              (when plan (push (cons score plan) options))))))
      (let ((born nil))
        (loop for (score parent x y bend) in (stable-sort options #'> :key #'car)
              until (= (length born) budget)
              unless (some (lambda (p) (< (+ (expt (- x (shoot-x p)) 2)
                                               (expt (- y (shoot-y p)) 2)) 2100)) born)
                do (let ((child (shoot (+ 100 (* hour 3) (length born)) x y bend 1)))
                     (push child born)
                     (push child (shoot-children parent))))))))

(defun grow-to (tree now)
  "Advance TREE to universal time NOW. Return a new value, sharing uneventful intervals."
  (let* ((end (max 0 (floor (- now (tree-planted tree)) 3600)))
         (start (tree-hour tree)))
    (when (<= end start) (return-from grow-to tree))
    (let ((new (copy-maple tree)))
      (setf (tree-hour new) end)
      (labels ((duplicate (s)
                 (let ((copy (copy-shoot s)))
                   (setf (shoot-children copy) (mapcar #'duplicate (shoot-children s)))
                   copy)))
        (loop for hour from (1+ start) to end
              when (member (mod hour 24) '(1 3 5 7 9 11)) do
                (when (>= (length (shoots (tree-root new))) +capacity+) (return))
                (when (eq (tree-root new) (tree-root tree))
                  (setf (tree-root new) (duplicate (tree-root tree))))
                (flush-buds (tree-root new) hour)))
      new)))

(defun season-at (tree time)
  (mod (/ (max 0 (- time (tree-planted tree))) 21600.0) 4.0))

(defun pigment-season (phase)
  ;; Break bud after the snow, then hold the richest colour through mid-autumn.
  (cond ((< phase 1) phase)
        ((< phase 2) (min 2.0 (+ 1.0 (* 1.33 (- phase 1)))))
        ((< phase 3) (max 2.0 (- (* 1.5 phase) 1.5)))
        (t phase)))
