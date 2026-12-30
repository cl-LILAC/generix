;;;; The first fork. World coordinates are measured in thousandths of the original print.
(in-package #:generix.garden)

(defconstant +capacity+ 156)
(defconstant +year+ 86400)
(defstruct (shoot (:constructor shoot (id x y bend radius &rest children)))
  id x y bend radius children)
(defstruct (maple (:conc-name tree-) (:constructor %maple (planted root)))
  planted root (hour 0) (cuts 0) (host 16) (moss 0))

(defconstant +base+ #c(433 749))
(defun point (s) (if s (complex (shoot-x s) (shoot-y s)) +base+))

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

(defun sky (x y all slope &optional ignore)
  ;; Cast a narrow ray towards morning, noon or afternoon. A clear gap
  ;; through an otherwise crowded crown is enough to draw a branch out.
  (not (loop for o in all for height = (- y (shoot-y o))
             thereis (and (not (eq o ignore)) (> height 24)
                          (< (abs (- (shoot-x o) x (* slope height))) 64)))))

(defun exposure (x y all &optional ignore)
  (flet ((daylight (slope n) (if (sky x y all slope ignore) n 0)))
    (+ (daylight -.72 1) (daylight 0 2) (daylight .72 1))))

(defun sunlit-p (s all)
  (>= (exposure (shoot-x s) (shoot-y s) all) 3))

(defun side-light (s all hour px py angle light)
  ;; On alternate flushes let shaded terminal buds see a lower sun.
  ;; Their advantage fades near the leader and beyond the overhang.
  (when (and (>= hour 24) (= (mod hour 4) 3) (< light 3)
             (null (shoot-children s)))
    (let* ((x (shoot-x s)) (y (shoot-y s))
           (side (signum (- x (realpart +base+))))
           (out (* side (sin angle))))
      (when (and (plusp out) (sky px py all (* side 2.0) s))
        (let* ((top (reduce #'min all :key #'shoot-y))
               (depth (/ (- y top) (max 1 (- (imagpart +base+) top))))
               (lead (loop for o in all when (< (shoot-y o) (- y 90))
                             maximize (* side (- (shoot-x o) x)))))
          (when lead
            (* 4 out (max 0.0 (min 1.0 (/ (- depth .34) .29)))
               (max 0.0 (min 1.0 (/ (+ 180 lead) 160.0))))))))))

(defun proposal (s parent all hour)
  ;; Spend the bud's energy on continuing its leader or reaching an open
  ;; flank. Inherited direction matters, but there is no window here.
  (let* ((id (shoot-id s)) (x (shoot-x s)) (y (shoot-y s))
         (a (atan (- (shoot-x s) (shoot-x parent)) (- (shoot-y parent) y)))
         (light (exposure x y all))
         (phase (noise-at id hour))
         (reach (+ (if (shoot-children s) 31 41) (* light 5) (round (* 13 phase))))
         (heading (max -1.29 (min 1.29 (+ (* .85 a) (* .74 (- (noise-at id (+ hour 151)) .5))))))
         (best most-negative-single-float) point)
    (dolist (offset '(0.0 -.64 .64 -1.24 1.24 -2.0 2.0))
      (let* ((angle (+ heading offset))
             (px (round (+ x (* reach (sin angle)))))
             (py (round (- y (* reach (cos angle))))))
        (when (and (< (abs angle) 1.55) (< (abs px) 16000) (>= py -16000)
                   (not (loop for o in all
                              thereis (< (+ (expt (- (shoot-x o) px) 2)
                                            (expt (- (shoot-y o) py) 2)) 1510))))
          (let* ((open (exposure px py all s))
                 (bud-energy (if (shoot-children s) 2.55 .64))
                 ;; Share vigour with the lower crown. With sustained light
                 ;; a lateral bud can overtake the top of the tree.
                 (score (+ (or (side-light s all hour px py angle light) 0.0)
                           (* .4 open) (* .32 light) (* 3.8 phase) bud-energy
                           (* -.51 (abs offset)) (* .13 (cos angle))
                           (* .00145 y) (if (and (>= light 3) (> y 445)) 3.6 0))))
            (when (> score best)
              (setf best score point (list s px py (round (* 22 (- phase .5))))))))))
    (values point best)))

;; The weather is a function of the planting time and the garden hour.
;; A preview never consumes random numbers or changes the living habitat.
(defun shower-p (tree hour)
  (multiple-value-bind (year h) (floor hour 24)
    (let ((seed (+ year (tree-planted tree))))
      (or (= h (+ 1 (floor (* 3 (noise-at seed 41)))))
          (= h (+ 6 (floor (* 3 (noise-at seed 42)))))
          (= h (+ 13 (floor (* 3 (noise-at seed 43)))))
          (= h 16)))))

(defun humidity (tree hour)
  (or (loop for lag from 0 to 5
            when (shower-p tree (- hour lag)) return (- 1.0 (* .14 lag)))
      .19))

(defun host-shoot (tree)
  (find-shoot (tree-root tree) (tree-host tree)))

(defun shelter (tree)
  ;; If the player removes an occupied branch, move its inhabitants to a
  ;; surviving twig. Their biological clock is independent of that choice.
  (let* ((all (shoots (tree-root tree)))
         (candidates (remove-if-not (lambda (s) (and (prunable-p s) (not (sunlit-p s all)))) all))
         (pool (or candidates all)))
    (setf (tree-host tree) (shoot-id (nth (mod (floor (tree-hour tree) 24) (length pool)) pool)))))

(defun tend-floor (tree hour)
  ;; The understory retains a little history of canopy shade and moisture.
  (when (and (< (tree-moss tree) 100) (< (mod hour 24) 18)
             (>= (humidity tree hour) .70))
    (let ((shade (- 4 (exposure 540 750 (shoots (tree-root tree))))))
      (setf (tree-moss tree) (min 100 (+ (tree-moss tree) 1 shade))))))

(defun moth-stage (tree)
  (let ((h (mod (tree-hour tree) 24)))
    (cond ((< h 3) :eggs) ((< h 7) :caterpillar) ((< h 10) :cocoon)
          ((< h 15) :moth) (t :empty-cocoon))))

(defun residents (tree)
  ;; Each record is (branch-id species stage). The expressions in the
  ;; Inspector and the creatures in the print use the same observations.
  (let* ((age (tree-hour tree)) (h (mod age 24)) (host (host-shoot tree))
         (root (tree-root tree)) (life (list (list (shoot-id host) 'silk-moth (moth-stage tree)))))
    (flet ((vacant-fork (s)
             (and s (prunable-p s) (second (shoot-children s))
                  (not (assoc (shoot-id s) life))
                  (> (abs (- (point s) (point host))) 140))))
      (when (and (>= age 24) (< h 9))
        (let ((fork (find-if #'vacant-fork (reverse (shoots root)))))
          (when fork (push (list (shoot-id fork) 'songbird (if (< h 5) :nest :perched)) life))))
      (when (and (<= 3 h 17) (>= (humidity tree age) .55))
        (let ((fork (find-if #'vacant-fork (shoots root))))
          (when fork (push (list (shoot-id fork) 'spider :web) life)))))
    life))

(defun branch-life (tree limb)
  "Describe a maple branch with the creatures sheltering on it and its descendants."
  (let ((life (residents tree)))
    (labels ((visit (s)
               (let ((guest (assoc (shoot-id s) life)))
                 (list* (if (shoot-children s) 'fork 'bud) (shoot-id s)
                        (append (when guest (list (list 'inhabitants (cdr guest))))
                                (mapcar #'visit (shoot-children s)))))))
      (visit limb))))

(defun girth (s)
  ;; The existing radius byte remembers peak support after a cut. The
  ;; largest possible crown fits in the original 1..18 scale.
  (max (shoot-radius s) (round (* 1.44 (sqrt (1- (length (shoots s))))))))

(defun remove-limb (tree id)
  ;; Path copy only the ancestors. Retain the wood they already laid down.
  (labels ((cut (s)
             (let ((children (shoot-children s)))
               (if (not (find-shoot s id)) s
                   (let ((new (copy-shoot s)))
                     (setf (shoot-radius new) (girth s)
                           (shoot-children new)
                           (loop for c in children unless (= id (shoot-id c)) collect (cut c)))
                     new)))))
    (let ((new (copy-maple tree)))
      (setf (tree-root new) (cut (tree-root tree)))
      (unless (host-shoot new) (shelter new))
      new)))

(defun prune (tree id)
  "Return a maple without shoot ID and its descendants. TREE is never mutated."
  (unless (prunable-p (find-shoot (tree-root tree) id))
    (error "Choose a living side shoot."))
  (let ((new (remove-limb tree id)))
    (incf (tree-cuts new))
    new))

(defun renew-tip (tree)
  ;; At an occasional budbreak, one shaded outer twig gives way to a
  ;; new shoot. Keep the original wood, forks and anything in use.
  (let ((all (shoots (tree-root tree))) (best 5.0) victim)
    (when (= (length all) +capacity+)
      (dolist (s all)
        (let ((id (shoot-id s)))
          (when (and (> id 19) (null (shoot-children s)) (/= id (tree-host tree)))
            (let ((light (exposure (shoot-x s) (shoot-y s) all)))
              (when (< light 3)
                (let ((score (+ light (noise-at id (tree-hour tree)))))
                  (when (< score best) (setf best score victim id)))))))))
    (if victim (remove-limb tree victim) tree)))

(defun flush-buds (root hour)
  ;; ROOT belongs to a private copy. The canopy shares a finite supply of
  ;; energy. Slow the flush as the maple matures.
  ;; A flush has three numbered positions. This keeps IDs stable across
  ;; save/load even if every shoot made during an earlier flush was cut.
  (let* ((all (shoots root)) (size (length all))
         (budget (min (cond ((< size 55) 3) ((< size 95) 2) (t 1)) (- +capacity+ size)))
         (options nil))
    (when (plusp budget)
      (walk-tree root
        (lambda (s p)
          ;; Tip buds open first. Side buds join from the second flush.
          (when (and p (< (length (shoot-children s)) 2)
                     (or (not (shoot-children s)) (>= hour 3)))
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

(defun grow-until (tree end)
  (let ((start (tree-hour tree)))
    (when (<= end start) (return-from grow-until tree))
    (let* ((spring (* 24 (floor end 24)))
           ;; Split at the last budbreak so a visitor stays on its original
           ;; branch as the year's new shoots open around it.
           (tree (if (< start spring end) (grow-until tree spring) tree))
           (start (tree-hour tree)) (new (copy-maple tree)))
      (setf (tree-hour new) end)
      (labels ((duplicate (s)
                 (let ((copy (copy-shoot s)))
                   (setf (shoot-children copy) (mapcar #'duplicate (shoot-children s)))
                   copy)))
        (let ((full (>= (length (shoots (tree-root new))) +capacity+)))
          (loop for hour from (1+ start) to end do
            (when (and full (= (tree-moss new) 100)) (return))
            (when (and (not full) (member (mod hour 24) '(1 3 5 7 9 11)))
              (when (eq (tree-root new) (tree-root tree))
                (setf (tree-root new) (duplicate (tree-root tree))))
              (flush-buds (tree-root new) hour)
              (setf full (>= (length (shoots (tree-root new))) +capacity+)))
            (tend-floor new hour))))
      ;; Choose a new home at budbreak, using the same tree whether the
      ;; window was closed or open. A full crown can skip whole years.
      (when (< (floor start 24) (floor end 24)) (shelter new))
      new)))

(defconstant +renewal-hours+ (* 28 24))

(defun grow-to (tree now)
  "Advance TREE to universal time NOW. Return a new value, sharing uneventful intervals."
  (let ((end (max 0 (floor (- now (tree-planted tree)) 3600))))
    ;; Split at the same budbreaks during a forecast or a long absence.
    ;; A full, mossy maple skips the intervening hours in GROW-UNTIL.
    (loop for boundary from (* +renewal-hours+ (1+ (floor (tree-hour tree) +renewal-hours+)))
                       to end by +renewal-hours+
          do (setf tree (renew-tip (grow-until tree boundary))))
    (grow-until tree end)))

(defun season-at (tree time)
  (mod (/ (max 0 (- time (tree-planted tree))) 21600.0) 4.0))

(defun pigment-season (phase)
  ;; Break bud after the snow, then hold the richest colour through mid-autumn.
  (cond ((< phase 1) phase)
        ((< phase 2) (min 2.0 (+ 1.0 (* 1.33 (- phase 1)))))
        ((< phase 3) (max 2.0 (- (* 1.5 phase) 1.5)))
        (t phase)))
