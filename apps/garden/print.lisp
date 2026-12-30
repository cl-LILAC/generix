(in-package #:generix.garden)

;; The desktop can run from a dumped image without the source checkout.
(defmacro embedded-png (filename)
  (with-open-file (in (merge-pathnames filename (or *compile-file-truename* *load-truename*))
                      :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence v in)
      v)))
(defparameter *pot* (embedded-png "pot.png"))
(defparameter *veranda* (embedded-png "veranda.png"))
(defparameter *atlas* (embedded-png "atlas.png"))
(defparameter *paints* #(("Borrowed light" .75 .69 .30 .54)
                         ("Naturalist" .83 .0 .0 .55)
                         ("Moon gate" .97 .04 1.0 .46)
                         ("Watercolour" .02 1.0 .0 .42)))
(defconstant +size+ 880)

(defun octets (size)
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))
(defun decode (png)
  (let ((img (generix.image:decode-png-octets png)))
    (assert (= +plate+ (generix.image:image-width img) (generix.image:image-height img)))
    (generix.image:image-rgba img)))

(defstruct glide from current start duration)
(defstruct studio
  canvas (view-width 0) (view-height 0) root year mix (fit (lens 0.0 0.0 1.0)) camera glide (cut #(0.0 0.0))
  (pot (decode *pot*)) (wood (octets (* 4 +plate+ +plate+)))
  (buds (octets (* 4 2048 3))) (grid (octets (* 4 256 1024)))
  blades programs textures targets proof output (pbo-primed nil)
  ;; Cached pass keys to skip redundant pose / foliage passes during pan/zoom & pigment mix
  (pose-gen 0 :type fixnum)
  pose-root pose-year pose-phase pose-clock pose-turn (pose-cut-x -1.0f0) (pose-cut-y -1.0f0)
  (fol-pose-gen -1 :type fixnum) fol-lx fol-ly fol-lw fol-phase fol-turn (fol-cut-x -1.0f0) (fol-cut-y -1.0f0)
  (last-gpu-ms 0.0f0 :type single-float)
  issue)

(defun destination (r) (or (studio-camera r) (studio-fit r)))

(defun camera (r)
  (if (studio-glide r) (glide-current (studio-glide r)) (destination r)))

;; The lens spans the middle square. Extend the painting past its edges
;; without changing the scale of the maple or the shape of the moon.
(defun print-side (r)
  (let ((c (studio-canvas r))) (min (canvas-width c) (canvas-height c))))

(defun print-offset (r)
  (let ((c (studio-canvas r)) (side (print-side r)))
    (complex (* .5 (- (canvas-width c) side)) (* .5 (- (canvas-height c) side)))))

(defun pixel (r p)
  (+ (print-offset r) (* (/ (print-side r) 1000.0) (project (camera r) p))))

(defun resize-print (r w h)
  ;; W and H are backing pixels, including the display scale. Keep both
  ;; leaf passes across resizes. Bound the cost of the final readback.
  (when (and (studio-canvas r) (plusp w) (plusp h)
             (or (/= w (studio-view-width r)) (/= h (studio-view-height r))))
    (let* ((factor (min 1.0 (/ 2560.0 (max w h)) (sqrt (/ 2100000.0 (* w h)))))
           (width (max 1 (round (* w factor)))) (height (max 1 (round (* h factor))))
           (old (studio-canvas r)))
      (setf (studio-view-width r) w (studio-view-height r) h)
      (unless (and (= width (canvas-width old)) (= height (canvas-height old)))
        (setf (studio-canvas r) (make-rgba-canvas width height))
        (destroy-rgba-canvas old)
        (egl:egl-target-destroy (shiftf (studio-output r) nil))
        (setf (studio-pbo-primed r) nil))
      (egl:egl-target-destroy (shiftf (studio-proof r) nil))
      (let ((samples (min 2.0 (/ 2560.0 (max w h)) (sqrt (/ 1440000.0 (* w h))))))
        (when (and (> samples 1.05) (not (studio-issue r)))
          (setf (studio-proof r) (egl:egl-target-create (round (* w samples)) (round (* h samples))))))
      t)))

(defun release-studio (r)
  (egl:egl-target-destroy (shiftf (studio-proof r) nil))
  (egl:egl-target-destroy (shiftf (studio-output r) nil))
  (setf (studio-pbo-primed r) nil)
  (mapc #'egl:egl-destroy-program (shiftf (studio-programs r) nil))
  (mapc #'egl:egl-target-destroy (shiftf (studio-targets r) nil))
  (mapc #'egl:egl-destroy-texture (shiftf (studio-textures r) nil))
  (when (studio-canvas r) (destroy-rgba-canvas (shiftf (studio-canvas r) nil))))

(defun open-studio ()
  (let ((r (make-studio)))
    (setf (studio-canvas r) (make-rgba-canvas +size+ +size+))
    (handler-case
        (progn
          (unless (egl:egl-gles3-p) (error "OpenGL ES 3 unavailable"))
          (dolist (pass '(resolve-pass garden-pass foliage-pass pose-pass))
            (multiple-value-bind (program issue) (egl:egl-compile (funcall pass))
              (unless program (error "Garden shader ~A: ~A" pass issue))
              (push program (studio-programs r))))
          (dolist (image (list (list (decode *veranda*) +plate+ +plate+)
                               (list (studio-pot r) +plate+ +plate+)
                               (list (studio-grid r) 256 1024)
                               (list (studio-buds r) 2048 3)
                               (list (studio-wood r) +plate+ +plate+)
                               (list (decode *atlas*) +plate+ +plate+)))
            (push (or (apply #'egl:egl-upload-octets image) (error "Texture unavailable"))
                  (studio-textures r)))
          (push (or (egl:egl-target-create 1152 1152) (error "Canopy unavailable"))
                (studio-targets r))
          (push (or (egl:egl-target-create 2048 3 :filter :nearest) (error "Pose unavailable"))
                (studio-targets r)))
      (error (e) (setf (studio-issue r) (princ-to-string e))))
    r))

(defun redraw (r root year opening)
  (fill (studio-wood r) 0)
  (let* ((stage (foliage-stage year))
         (*sheet* (setf (studio-fit r) (fit-tree root opening stage)))
         (blades (draw-tree (studio-wood r) root year opening)))
    (setf (studio-blades r) blades)
    (pack-leaves blades (studio-buds r) (studio-grid r))
    (unless (studio-issue r)
      (destructuring-bind (atlas wood buds grid pot veranda) (studio-textures r)
        (declare (ignore pot veranda))
        ;; Replace the engraving only on entering a new age (or returning
        ;; from a preview which crossed that boundary).
        (unless (eql stage (and (studio-year r) (foliage-stage (studio-year r))))
          (unless (egl:egl-update-octets atlas (spray-atlas (decode *atlas*) stage) +plate+ +plate+)
            (setf (studio-issue r) "Foliage update failed")))
        (unless (and (egl:egl-update-octets wood (studio-wood r) +plate+ +plate+)
                     (egl:egl-update-octets buds (studio-buds r) 2048 3)
                     (egl:egl-update-octets grid (studio-grid r) 256 1024))
          (setf (studio-issue r) "Texture update failed"))))
    (setf (studio-root r) (unless opening root) (studio-year r) year
          (studio-pose-root r) nil (studio-fol-pose-gen r) -1)))

(defun mapping (name from to)
  ;; Normalized texture coordinates, from screen to sheet or world.
  (let ((p (/ (project to (origin from)) 1000.0)))
    (egl:normalize-uniform name :vec3
      (vector (realpart p) (imagpart p) (/ (lens-scale to) (lens-scale from))))))

(defun leaf-region (r cam fit)
  ;; Crop the square leaf target to visible material as we zoom. Include
  ;; the offscreen leaves that still cast a shadow into the image.
  ;; During an active 60 Hz camera glide, keep the full canopy sheet when
  ;; already valid so glide ticks skip the 1152x1152 foliage pass entirely.
  (let* ((c (studio-canvas r))
         (ratio (/ (lens-scale fit) (lens-scale cam)))
         (extent (* ratio (/ (float (max (canvas-width c) (canvas-height c))) (print-side r))))
         (border (* .16 (lens-scale fit)))
         (width (if (and (studio-glide r) (<= ratio 1.05) (eql (studio-fol-lw r) 1.0))
                    1.0
                    (min 1.0 (+ extent border))))
         (centre (/ (project fit (unproject cam #c(500 500))) 1000.0)))
    (flet ((start (n) (clamp (- n (* .5 width)) 0.0 (- 1.0 width))))
      (let ((lx (start (realpart centre))) (ly (start (imagpart centre))))
        (values (egl:normalize-uniform :u-leaves :vec3 (vector lx ly width))
                lx ly width)))))

(defun cut-position (r)
  (let ((c (studio-cut r)))
    (if (equalp c #(0.0 0.0)) c
        (let ((p (/ (project (studio-fit r) (* 1000 (complex (aref c 0) (aref c 1)))) 1000.0)))
          (vector (realpart p) (imagpart p))))))

(defun weather (tree phase)
  ;; Slow the transitions at the ends of each shower during a time lapse.
  (let* ((h (tree-hour tree)) (part (mod (* phase 6) 1.0))
         (wet (humidity tree h)) (next (humidity tree (1+ h)))
         (f (max 0.0 (- (* part 2) 1.0))))
    (vector (+ (if (= next 1) f 0.0) (if (= wet 1) (- 1.0 f) 0.0))
            (+ wet (* f (- next wet))) (/ (tree-moss tree) 100.0))))

(defun gpu-print (r tree phase paint clock turn &optional animate-p)
  (destructuring-bind (pose foliage garden resolve) (studio-programs r)
    (destructuring-bind (atlas wood buds grid pot veranda) (studio-textures r)
      (destructuring-bind (angles canopy) (studio-targets r)
        (destructuring-bind (ink sun night grain) (or (studio-mix r) (rest (aref *paints* paint)))
          (flet ((num (n x) (egl:normalize-uniform n :float x))
                 (tex (n id) (egl:normalize-uniform n :sampler2d id)))
            (let* ((t0 (get-internal-real-time))
                   (cam (camera r)) (fit (studio-fit r)) (hour (* 6 phase))
                   (dusk (clamp (min (* .55 (- hour 9)) (* .5 (- 16 hour))) 0.0 1.0))
                   (world (mapping :u-world cam (lens 0.0 0.0 1.0)))
                   (sheet (mapping :u-map cam fit))
                   (w (canvas-width (studio-canvas r))) (h (canvas-height (studio-canvas r)))
                   (weather (egl:normalize-uniform :u-weather :vec3 (weather tree phase)))
                   (cut-vec (cut-position r))
                   (cx (float (aref cut-vec 0) 1.0f0)) (cy (float (aref cut-vec 1) 1.0f0))
                   (cut (egl:normalize-uniform :u-cut :vec2 cut-vec))
                   (pseason (pigment-season phase))
                   (pigment (num :u-season pseason)) (air (num :u-wind .66))
                   (seed (num :u-seed (mod (* turn 1.672) 6.28)))
                   (index (num :u-turn (float turn)))
                   (proof (studio-proof r)))
              (multiple-value-bind (leaves lx ly lw) (leaf-region r cam fit)
                (let* ((colours (list sheet leaves world weather (tex :u-veranda veranda) (tex :u-pot pot)
                                      (tex :u-wood wood) (tex :u-leaf (egl:egl-target-texture canopy))
                                      pigment (num :u-ink ink) (num :u-light sun)
                                      (num :u-night (+ night (* dusk .53 (- 1.0 night))))
                                      air (num :u-air .67) seed (num :u-grain grain)))
                       (need-pose (not (and (eq (studio-pose-root r) (tree-root tree))
                                            (eql (studio-pose-year r) (studio-year r))
                                            (eql (studio-pose-phase r) pseason)
                                            (eql (studio-pose-clock r) clock)
                                            (eql (studio-pose-turn r) turn)
                                            (= (studio-pose-cut-x r) cx)
                                            (= (studio-pose-cut-y r) cy))))
                       (out (or (studio-output r)
                                (setf (studio-output r) (egl:egl-target-create w h :filter :linear))))
                       (ok
                         (egl:with-egl-batch ()
                           (when need-pose
                             (unless (egl:egl-render-to-target pose angles clock 1.0 :uniforms
                                       (list cut (tex :u-buds buds) pigment air index seed
                                             (mapping :u-pot-map (lens 0.0 0.0 1.0) fit)))
                               (return-from gpu-print nil))
                             (incf (studio-pose-gen r))
                             (setf (studio-pose-root r) (tree-root tree)
                                   (studio-pose-year r) (studio-year r)
                                   (studio-pose-phase r) pseason
                                   (studio-pose-clock r) clock
                                   (studio-pose-turn r) turn
                                   (studio-pose-cut-x r) cx
                                   (studio-pose-cut-y r) cy))
                           (let ((need-fol (not (and (= (studio-fol-pose-gen r) (studio-pose-gen r))
                                                     (eql (studio-fol-lx r) lx)
                                                     (eql (studio-fol-ly r) ly)
                                                     (eql (studio-fol-lw r) lw)
                                                     (eql (studio-fol-phase r) pseason)
                                                     (eql (studio-fol-turn r) turn)
                                                     (= (studio-fol-cut-x r) cx)
                                                     (= (studio-fol-cut-y r) cy)))))
                             (when need-fol
                               (unless (egl:egl-render-to-target foliage canopy clock 1.0 :uniforms
                                         (list cut leaves (tex :u-pose (egl:egl-target-texture angles))
                                               (tex :u-atlas atlas) (tex :u-bins grid) index pigment))
                                 (return-from gpu-print nil))
                               (setf (studio-fol-pose-gen r) (studio-pose-gen r)
                                     (studio-fol-lx r) lx (studio-fol-ly r) ly (studio-fol-lw r) lw
                                     (studio-fol-phase r) pseason (studio-fol-turn r) turn
                                     (studio-fol-cut-x r) cx (studio-fol-cut-y r) cy)))
                           (and (or (not proof) (egl:egl-render-to-target garden proof clock 1.0 :uniforms colours))
                                (if out
                                    (and (egl:egl-render-to-target (if proof resolve garden) out clock 1.0
                                           :uniforms (if proof
                                                         (list (tex :u-print (egl:egl-target-texture proof)))
                                                         colours))
                                         (if animate-p
                                             (progn
                                               (setf (studio-pbo-primed r) t)
                                               (egl:egl-readback-target-async-sap
                                                out (canvas-sap (studio-canvas r)) (* w 4)))
                                             (progn
                                               (setf (studio-pbo-primed r) nil)
                                               (egl:egl-readback-target-sap
                                                out (canvas-sap (studio-canvas r)) (* w 4)))))
                                    (egl:egl-render-to-sap (if proof resolve garden) (canvas-sap (studio-canvas r))
                                      w h (* w 4) clock 1.0
                                      :uniforms (if proof (list (tex :u-print (egl:egl-target-texture proof)))
                                                    colours)))))))
                  (setf (studio-last-gpu-ms r)
                        (float (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                              (float internal-time-units-per-second 1.0d0)))
                               1.0f0))
                  ok)))))))))

;; In the absence of GLES, keep the same geometry, hit targets, seasons
;; and pruning controls. Paint flat pigments only when the specimen changes.
(defun flat-print (r season paint)
  (let ((src (studio-wood r)) (c (studio-canvas r)) (night (= paint 2)))
    (declare (type (simple-array (unsigned-byte 8) (*)) src))
    (canvas-clear c (if night #x204458ff #xf7eed7ff))
    (dolist (layer (list (cons (studio-pot r) (lens 0.0 0.0 1.0))
                         (cons src (studio-fit r))))
      (let* ((sheet (cdr layer)) (pixels (car layer))
             (step (/ (* +plate+ (lens-scale sheet)) (* (print-side r) (lens-scale (camera r)))))
             (offset (- (* 1.44 (project sheet (origin (camera r)))) (* step (print-offset r)))))
        (dotimes (y (canvas-height c))
          (let ((j (floor (+ (imagpart offset) (* y step)))))
            (when (<= 0 j (1- +plate+))
              (dotimes (x (canvas-width c))
                (let ((u (floor (+ (realpart offset) (* x step)))))
                  (when (<= 0 u (1- +plate+))
                    (let ((i (* 4 (+ u (* +plate+ j)))))
                      (when (> (aref pixels (+ i 3)) 90)
                        (let* ((k (aref pixels (1+ i))) (v (aref pixels i))
                               (base (cond ((< k 44) #x452b20ff) ((< k 86) #xa02b20ff)
                                           ((< k 133) #x53621aff) ((< k 176) #x48464bff)
                                           ((< k 221) #x235553ff) (t #x957035ff))))
                          (canvas-fill-rect c x y 1 1 (mix-rgba base #xfff7d1ff (/ v 350.0))))))))))))))
    (dolist (blade (studio-blades r))
      (when (> (blade-order blade) (* 255 (- season 2)))
        (let* ((p (blade-anchor blade)) (a (blade-angle blade))
               (col (mix-rgba (cond ((< season .7) #x7ea018ff) ((< season 1.6) #x175132ff)
                                    (t #xa21b14ff))
                              #xffcf42ff (/ (blade-tone blade) 340.0))))
          (dotimes (j 7)
            (let* ((v (pixel r (+ p (* (blade-size blade) (cis a) .46))))
                   (size (* (/ (print-side r) 1000.0) (lens-scale (camera r)) (blade-size blade)))
                   (z (+ v (* size (cis (+ a (* .63 (- j 3))))))))
              (canvas-draw-line c (round (realpart v)) (round (imagpart v))
                               (round (realpart z)) (round (imagpart z)) col)
              (canvas-fill-disc c (round (realpart v)) (round (imagpart v)) (max 1 (round (* .3 size))) col))))))))

(defun upgrade-print (r)
  ;; A live update can inherit an open window with the previous five
  ;; textures. Keep its view, palette, canvas and wind targets intact.
  (handler-case
      (multiple-value-bind (program issue) (egl:egl-compile (garden-pass))
        (unless program (error "Veranda shader: ~A" issue))
        (egl:egl-destroy-program (shiftf (third (studio-programs r)) program))
        (let ((texture (egl:egl-upload-octets (decode *veranda*) +plate+ +plate+)))
          (unless texture (error "Veranda texture unavailable"))
          (setf (studio-textures r) (append (studio-textures r) (list texture))
                (studio-root r) nil (studio-year r) nil)))
    (error (e) (setf (studio-issue r) (princ-to-string e)))))

(defun paint-maple (r tree phase paint clock turn &optional opening animate-p)
  (when (and (not (studio-issue r)) (not (sixth (studio-textures r)))) (upgrade-print r))
  ;; Renew the tips during the bare part of winter, before the leaves open.
  (let ((year (floor (+ (tree-hour tree) 6) 24)))
    (unless (and (eq (studio-root r) (tree-root tree)) (eql year (studio-year r)))
      (redraw r (tree-root tree) year opening)))
  (unless (studio-issue r)
    (unless (gpu-print r tree phase paint clock turn animate-p) (setf (studio-issue r) "Drawing pass failed")))
  (when (studio-issue r) (flat-print r (pigment-season phase) paint))
  (studio-canvas r))
