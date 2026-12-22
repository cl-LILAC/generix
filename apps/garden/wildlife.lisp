;;;; Tiny natural histories, composed once onto the retained print.
(in-package #:generix.garden)

(defparameter *wildlife* (generix.games:load-sheet (embedded-png "wildlife.png") 4 4 :half-size t))

(defun pixel (r p) (* (/ +size+ 1000.0) (project (camera r) p)))

(defun creature (r tile p width)
  (let* ((q (pixel r p))
         (size (max 3 (round (* width (lens-scale (camera r)) (/ +size+ 1000.0)))))
         (half (floor size 2)))
    (generix.games:paint-sprite (studio-canvas r) *wildlife* tile
                               (- (round (realpart q)) half) (- (round (imagpart q)) half) size size)))

(defun silk (r from to)
  (let ((p (pixel r from)) (q (pixel r to)))
    (canvas-draw-line (studio-canvas r) (realpart p) (imagpart p) (realpart q) (imagpart q)
                      #xe1dbc1ff)))

(defun smooth (lo hi x)
  (let ((u (clamp (/ (- x lo) (- hi lo)) 0.0 1.0))) (* u u (- 3 (* 2 u)))))

(defun moving-point (r p seconds turn)
  ;; Sample the same wind as garden-gust and garden-bough at a silk
  ;; attachment. Only the few occupied twigs need this on the CPU.
  (let* ((sheet (/ (project (studio-fit r) p) 1000.0))
         (age (- seconds (* 1.42 (realpart sheet)) (* .29 (imagpart sheet)))))
    (if (or (studio-issue r) (not (< 0 age 6.4))) p
        (let* ((x (/ (realpart p) 1000.0)) (y (/ (imagpart p) 1000.0))
               (seed (mod (* turn 1.672) 6.28))
               (reach (max (smooth .38 .92 x) (- 1 (smooth 0 .32 x))))
               (top (- 1 (smooth .03 .36 y)))
               (flex (* (max top reach (* .57 (- 1 (smooth .17 .65 y)))) (- 1 (smooth .603 .704 y))))
               (gust (+ (* (smooth 0 1.35 age) (- 1 (smooth 1.48 4.88 age))
                           (+ .8 (* .2 (sin (+ (* 4.7 age) seed)))))
                        (* .22 (smooth 3.1 4.35 age) (- 1 (smooth 4.35 6.4 age)))))
               (wave (sin (+ (* x 25) (* y 31) (* -5.2 seconds) seed))))
          (+ p (* .66 flex gust
                  (complex (+ 17 (* wave 4.2)) (+ (* reach 8) (* wave 6.4)))))))))

(defun web (r fork clock wet turn)
  ;; Stretch a little fan of silk between the two real arms of the fork.
  (let ((p (moving-point r (point fork) clock turn)))
    (flet ((tie (child)
             (moving-point r (curve (point fork) (point child) (shoot-bend child) .81) clock turn)))
      (let* ((a (tie (first (shoot-children fork)))) (b (tie (second (shoot-children fork))))
             (hub (+ (* .4 p) (* .3 (+ a b)) #c(0 4))))
        (flet ((thread-point (u radius)
                 (let ((rim (+ (* (- 1 u) a) (* u b) (* #c(0 32) u (- 1 u)))))
                   (+ hub (* radius (- rim hub))))))
          (silk r p hub)
          (dotimes (i 5) (silk r hub (thread-point (* .25 i) 1.0)))
          (loop for radius in '(.45 .75 1.0) do
            (loop for i from 0 below 4 for q = (thread-point (* i .25) radius)
                  do (silk r q (thread-point (* (1+ i) .25) radius))
                     (when (and (> wet .69) (oddp i))
                       (let ((pt (pixel r q)))
                         (canvas-fill-disc (studio-canvas r) (realpart pt) (imagpart pt)
                                           (max 1 (* 1.6 (lens-scale (camera r)))) #xfffff1ff))))))
          (creature r 7 (+ hub (* (- a hub) .14 (sin clock))) 25)))))

(defun silk-moth (r p stage clock)
  (let ((wave (sin (* .314159 clock))))
    (case stage
      (:eggs (creature r 3 (+ p #c(6 12)) 49))
      (:caterpillar
       (creature r 4 (+ p (complex (+ -19 (* wave 13)) (- -9 (* 2 (sin (* 5 clock)))))) 58))
      (:cocoon (creature r 5 (+ p #c(0 29)) 63))
      (otherwise
       (creature r 6 (+ p #c(0 21)) 46)
       (when (eq stage :moth)
         ;; Leave the split silk behind. A gust lifts the adult into two
         ;; loose arcs. At the end of the breeze it settles beside the case.
         (let* ((away (if (> (realpart p) 500) -1 1))
                (flight (+ p (complex (* away (+ 36 (* wave (+ 88 (* 66 (sin (* clock 1.41)))))))
                                      (- -28 (* wave (+ 83 (* 47 (cos (* 2.8 clock)))))))))
                (beat (* wave (abs (sin (* 9.0 clock))))))
           (creature r (cond ((> beat .83) 2) ((> beat .41) 1) (t 0)) flight 113)))))))

(defun understory (r tree clock)
  (let* ((age (tree-hour tree)) (h (mod age 24)) (wet (humidity tree age))
         (moss (tree-moss tree)) (wave (sin (* .314159 clock))))
    ;; Reveal successive tufts in the shade of the trunk, then along the rim.
    (loop for p in '(#c(495 777) #c(380 786) #c(552 765) #c(323 758) #c(486 757)
                     #c(259 758) #c(610 781) #c(700 778) #c(222 766) #c(787 783))
          for threshold from 0 by 9
          when (> moss threshold)
            do (creature r 13 p (min 52 (+ 8 (* 2 (- moss threshold))))))
    (when (and (> wet .55) (< wet 1) (< h 18))
      (creature r 8 (complex (+ 205 (* 155 (- 1.0 wet)) (* clock 1.2)) 757) 62))
    (when (and (>= moss 15) (<= 13 h 17) (> wet .55))
      (creature r 9 #c(697 748) (+ 43 (* 5 (- h 13)))))
    (when (and (<= 10 h 14) (< wet 1))
      (dotimes (i 6)
        (let* ((phase (+ (* i 1.79) (* clock 1.86)))
               (p (complex (+ 190 (* 645 (noise-at i 15)) (* wave 29 (sin phase)))
                           (+ 512 (* 221 (noise-at i 21)) (* wave 49 (cos (* phase .6)))))))
          (creature r 12 p (+ 36 (* 18 (sin phase)))))))))

(defun paint-wildlife (r tree clock turn)
  (understory r tree clock)
  (loop for (id species stage) in (residents tree)
        for s = (find-shoot (tree-root tree) id) for p = (moving-point r (point s) clock turn)
        do (case species
             (spider (web r s clock (humidity tree (tree-hour tree)) turn))
             (songbird
              (creature r 11 (+ p #c(0 -18)) 83)
              (when (eq stage :perched)
                (creature r 10 (+ p #c(-27 -57)) 102)))
             (silk-moth (silk-moth r p stage clock)))))
