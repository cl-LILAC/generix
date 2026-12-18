;;;; Retained controls share the toolkit's focus, pointer and key activation.
(in-package #:generix.epoch)

(defclass tile (ui-button)
  ((variant :initarg :variant :reader variant)
   (glyph :initarg :glyph :reader glyph)
   (detail :initarg :detail :reader detail)
   (extra :initarg :extra :reader extra)
   (marked :initarg :marked :reader marked)
   (role :initarg :role :reader role)))

(defun tile (app id variant glyph title detail role action &key selected extra marked)
  (make-instance 'tile :id id :variant variant :glyph glyph :label title
    :detail detail :extra extra :role role :marked marked :latched selected
    :weight (if (eq variant :entry) 0 1) :tooltip (format nil "~A  ·  ~A" title detail)
    :on-click (lambda () (guarded app action))))

(defmethod ui-measure ((node tile) w h)
  (declare (ignore w h))
  (ecase (variant node)
    (:entry (values 140 60)) (:status (values 70 63)) (:map (values 78 120))))

(defun iso-layer (c x y color fg bg)
  (let ((lo (mix-rgba color bg 0.50)) (hi (mix-rgba color fg 0.22)))
    (dotimes (i 25)
      (let ((start (- (+ y 12) (floor i 2))))
        (canvas-fill-rect c (- x i) start 1 8 lo)
        (canvas-fill-rect c (+ x i) start 1 8 color)))
    (dotimes (i 25)
      (let ((d (- 24 (* 2 (abs (- i 12))))))
        (canvas-fill-rect c (- x d) (+ y i -12) (1+ (* 2 d)) 1 hi)))
    (canvas-draw-line c (- x 24) y x (+ y 12) fg)
    (canvas-draw-line c (+ x 24) y x (+ y 12) fg)
    (canvas-draw-line c (- x 22) (+ y 3) (- x 14) (+ y 7) color)
    (canvas-draw-line c (+ x 20) (+ y 5) (+ x 16) (+ y 7) bg)))

(defun emblem (c theme kind x y)
  (let* ((fg (theme-well-fg theme)) (bg (theme-well-base theme))
         (palette (theme-ansi-palette theme))
         (color (aref palette (case kind (:herbarium 2) (:fork 3) (:home 1)
                               (:point 3) (:desktop 5) (:child 6) (:os 4) (t 8))))
         (ink (mix-rgba bg color 0.17)))
    (flet ((line (ax ay bx by value thickness)
             (canvas-draw-line c (+ x ax) (+ y ay) (+ x bx) (+ y by) value :thickness thickness)))
      (case kind
        (:home
         (canvas-fill-rect c (- x 15) (- y 3) 30 22 fg)
         (canvas-fill-rect c (- x 5) (+ y 6) 10 13 ink)
         (dotimes (i 17)
           (canvas-fill-rect c (- x i) (+ y i -19) (1+ (* 2 i)) 2 color))
         (line -21 0 0 -20 color 3) (line 0 -20 21 0 color 3))
        (:make
         (line -23 0 0 -12 color 2) (line 23 0 0 -12 color 2)
         (line -23 0 0 12 color 2) (line 23 0 0 12 color 2)
         (line 0 -20 0 3 fg 3) (line -9 -9 9 -9 fg 3))
        (:herbarium
         (iso-layer c x (+ y 4) (aref palette 6) fg bg)
         (line 0 5 0 -14 ink 4) (line 0 0 0 -13 color 2)
         (line 0 -10 13 -23 color 6) (line -1 -7 -12 -17 color 6)
         (line 2 -13 11 -21 fg 1))
        (:fork
         (iso-layer c x y (aref palette 6) fg bg)
         (line -12 -1 1 -7 ink 1) (line -7 2 5 -4 ink 1)
         (line 1 7 20 -13 ink 6) (line 1 6 19 -14 color 4) (line 2 5 0 8 fg 2))
        (otherwise
         (iso-layer c x (+ y 3) (aref palette 8) fg bg)
         (iso-layer c x (- y 7) color fg bg)
         (case kind
           ((:desktop :child)
            (line -7 -12 -2 -14 ink 3) (line -2 -14 9 -4 ink 3) (line 2 -10 -9 -5 ink 3))
           (:point
            (canvas-stroke-rect c (+ x 12) (+ y 1) 11 14 2 fg)
            (canvas-fill-rect c (+ x 8) (+ y 7) 19 14 ink)
            (canvas-fill-rect c (+ x 9) (+ y 8) 17 12 color)
            (line 17 12 17 16 ink 2))
           (otherwise (line -8 -7 0 -11 ink 2) (line 0 -11 8 -7 ink 2)
                      (line 8 -7 0 -3 ink 2) (line 0 -3 -8 -7 ink 2))))))))

(defun status-symbol (canvas id x y color)
  (flet ((stroke (a b c d) (canvas-draw-line canvas (+ x a) (+ y b) (+ x c) (+ y d) color :thickness 2)))
    (case id
      (:running
       (canvas-stroke-rect canvas (- x 9) (- y 8) 19 13 2 color)
       (stroke 0 4 0 8) (stroke -4 8 4 8))
      (:running-os
       (dolist (step '(-8 2))
         (canvas-stroke-rect canvas (- x 9) (+ y step) 19 7 1 color)
         (canvas-fill-disc canvas (- x 5) (+ y step 3) 1 color)))
      (otherwise (stroke -8 0 8 0) (stroke 2 -6 8 0) (stroke 2 6 8 0)))))

(defun centered (c text x y width color font)
  (canvas-draw-text c text (+ x (max 2 (floor (- width (measure-text text :font font)) 2)))
                    y color :font font))

(defmethod ui-render ((node tile) c theme root)
  (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root)) (w (ui-w node)) (h (ui-h node))
         (fg (theme-well-fg theme)) (muted (theme-semantic-fg theme :muted))
         (accent (theme-semantic-fg theme (role node)))
         (selected (ui-button-latched-p node))
         (active (or (eq node (ui-hovered-node root)) (ui-pressed-p node)))
         (bg (theme-well-base theme)))
    (with-widget-clip (c x y w h)
      (canvas-fill-rect c x y w h (if (or selected active) (mix-rgba bg accent (if active 0.16 0.10)) bg))
      (when (and (eq (variant node) :map) (not (or selected active)))
        (let ((dot (mix-rgba bg fg 0.13)))
          (loop for a from (+ x 7) below (+ x w) by 16
                do (loop for b from (+ y 8) below (+ y h) by 16
                         do (canvas-fill-rect c a b 1 1 dot)))))
      (when selected
        (canvas-stroke-rect c x y w h 1 accent)
        (if (eq :map (variant node))
            (dolist (dy '(0 -1))
              (let ((edge (if (zerop dy) y (+ y h -2))))
                (canvas-fill-rect c x edge 11 2 accent)
                (canvas-fill-rect c (+ x w -11) edge 11 2 accent)))
            (canvas-fill-rect c x y 3 h accent)))
      (when (eq node (ui-focused-node root))
        (draw-reticle c (+ x 2) (+ y 2) (- w 4) (- h 4) fg))
      (ecase (variant node)
        (:status
         (canvas-fill-rect c (+ x 1) (+ y 8) 1 (- h 16) (theme-hairline theme))
         (let ((left (+ x (if (>= w 210) 45 12))))
           (when (>= w 210) (status-symbol c (ui-id node) (+ x 23) (+ y 32) accent))
           (canvas-draw-text c (ui-label-text node) left (+ y 4) muted :font :mono-small)
           (canvas-draw-text c (detail node) left (+ y 18) fg :font '(:ui-bold . 17))
           (canvas-fill-disc c (+ left 3) (+ y 49) 3 accent)
           (canvas-draw-text c (extra node) (+ left 13) (+ y 40) accent :font :ui)))
        (:map
         (let ((mid (+ y (floor h 2))))
           (emblem c theme (glyph node) (+ x (floor w 2)) (- mid 18))
           (when (marked node)
             (let ((a (+ x (floor w 2) 19)) (b (- mid 5)))
               (canvas-fill-disc c a b 9 bg)
               (canvas-fill-disc c a b 7 (theme-semantic-fg theme :ok))
               (canvas-draw-line c (- a 4) b (- a 1) (+ b 3) bg :thickness 2)
               (canvas-draw-line c (- a 1) (+ b 3) (+ a 4) (- b 3) bg :thickness 2)))
           (centered c (ui-label-text node) x (+ mid 12) w fg (if (> w 145) '(:ui-bold . 16) :ui-bold))
           (centered c (detail node) x (+ mid 34) w accent (if (> w 145) :ui :mono-small))))
        (:entry
         (let* ((right (if (extra node) (+ 20 (measure-text (extra node) :font :mono-small)) 0))
                (start (if (> w 350) 72 14)))
           (when (> w 350) (emblem c theme (glyph node) (+ x 35) (+ y 30)))
           (with-widget-clip (c (+ x start) y (max 1 (- w right start)) 30)
             (canvas-draw-text c (ui-label-text node) (+ x start) (+ y 10) fg :font :ui-bold))
           (when (extra node)
             (canvas-draw-text c (extra node) (+ x w 8 (- right)) (+ y 11) accent :font :mono-small))
           (canvas-draw-text c (detail node) (+ x start) (+ y 33) muted :font :mono-small)
           (canvas-fill-rect c x (+ y h -1) w 1 (mix-rgba bg fg 0.20))))))))

(defclass link-arrow (ui-node) ((reverse :initarg :reverse :reader arrow-reversed-p)))
(defmethod ui-measure ((arrow link-arrow) w h)
  (declare (ignore w h)) (values 56 38))

(defmethod ui-render ((arrow link-arrow) c theme root)
  (let* ((x (+ 2 (ui-draw-x arrow root))) (w (- (ui-w arrow) 4))
         (y (+ (ui-draw-y arrow root) (floor (ui-h arrow) 2) -14))
         (fg (theme-semantic-fg theme :muted)) (rev (arrow-reversed-p arrow))
         (to (if rev x (+ x w))) (back (+ to (if rev 5 -5))))
    (centered c (ui-label-text arrow) x (- y 21) w fg :mono-small)
    (if (equal (ui-label-text arrow) "fork")
        (loop for dot from x below (+ x w -4) by 9 do (canvas-fill-rect c dot y 5 1 fg))
        (unless (zerop (length (ui-label-text arrow)))
          (canvas-draw-line c x y (+ x w) y fg)))
    (unless (zerop (length (ui-label-text arrow)))
      (canvas-draw-line c to y back (- y 4) fg)
      (canvas-draw-line c to y back (+ y 4) fg))))

(defun arrow (text &optional reverse)
  (make-instance 'link-arrow :label text :reverse reverse))


(defun action (app id text fn &key primary selected hint (enabled t) (weight 0))
  (ui-btn text (lambda () (when enabled (guarded app fn)))
          :id id :weight weight :min-h (if primary 34 29) :font (if primary '(:ui-bold . 15) '(:ui . 14)) :hint hint :tooltip hint :primary primary :latched selected
          :enabled-p enabled :align :center))

(defun paragraph (text &optional role (font :ui))
  (make-instance 'ui-wrapped-label :text text :font (if (eq font :ui) '(:ui . 14) font) :color-role role :tooltip text))

(defun heading (text)
  (ui-lbl text :font :mono-bold :color-role :accent :shrink-p t))

(defun datum (key value &optional role)
  (let ((text (if (null value) "—" (format nil "~A" value))))
    (ui-row :padding 0 :gap 2
      (ui-lbl key :font :ui :color-role :muted :min-w 100 :shrink-p t :tooltip key)
      (ui-lbl text :font :ui :color-role role :weight 1 :shrink-p t :tooltip text))))

(defun paragraph-lines (lines &optional (font :ui))
  (ui-col :padding 0 :gap 3 :children
          (loop for line in lines when line
                collect (paragraph (if (checked-digest-p line)
                                       (format nil "~A~%~A" (subseq line 0 32) (subseq line 32))
                                       line)
                                   nil (if (checked-digest-p line) :mono-small font)))))

(defun input-row (app name label default)
  (unless (field app name nil) (setf (field app name) default))
  (ui-row :gap 4 :padding 0
    (ui-lbl label :min-w 85 :font :mono-small :shrink-p t :tooltip label)
    (make-instance 'ui-text-input :weight 1 :shrink-p t :id name :font :mono-small
      :value (field app name default)
      :on-change (lambda (control text) (declare (ignore control)) (setf (field app name) text)))))

(defun entry (app kind id symbol title detail badge role &optional action)
  (tile app kind :entry symbol title detail role
        (or action (lambda () (select-object app kind id)))
        :selected (selected-p app kind id) :extra badge))

(defclass inspector-heading (ui-node)
  ((kind :initarg :kind :reader glyph) (caption :initarg :caption :reader caption)))

(defun object-heading (kind caption title)
  (make-instance 'inspector-heading :kind kind :label title :caption caption :tooltip title))

(defmethod ui-measure ((n inspector-heading) w h)
  (declare (ignore w h))
  (values 120 55))

(defmethod ui-render ((n inspector-heading) c theme root)
  (let ((x (ui-draw-x n root)) (y (ui-draw-y n root)))
    (with-widget-clip (c x y (ui-w n) (ui-h n))
      (emblem c theme (glyph n) (+ x 26) (+ y 26))
      (canvas-draw-text c (caption n) (+ x 63) (+ y 4) (bevel-ramp-fg (theme-chrome-ramp theme)) :font :mono-bold)
      (canvas-draw-text c (ui-label-text n) (+ x 63) (+ y 19) (bevel-ramp-fg (theme-chrome-ramp theme)) :font '(:ui-bold . 22)))))

(defun panel (name &rest controls)
  (ui-col :padding 10 :gap 7 :raised-p t
          :children (cons (if (stringp name)
                              (ui-lbl name :font '(:ui-bold . 19) :shrink-p t :tooltip name)
                              name)
                          (remove nil controls))))

(defclass columns (ui-container) () (:default-initargs :weight 1))
(defmethod ui-measure ((n columns) width height)
  (declare (ignore width height)) (values 0 0))
(defmethod ui-layout ((n columns) x y w h)
  (destructuring-bind (left right) (ui-children n)
    (if (< w 751)
        (let ((top (round (* h 0.47))))
          (ui-layout left x y w top)
          (ui-layout right x (+ y top 6) w (max 0 (- h top 6))))
        (let ((side (max 320 (min 452 (round w 3)))))
          (ui-layout left x y (- w side 6) h)
          (ui-layout right (+ x (- w side)) y side h)))))

(defclass tile-grid (ui-container)
  ((row-height :initarg :row-height :reader row-height)
   (threshold :initarg :threshold :reader threshold)))
(defmethod ui-measure ((n tile-grid) width height)
  (declare (ignore height))
  (values 0 (if (< width (threshold n)) (+ 3 (* 2 (row-height n))) (row-height n))))
(defmethod ui-layout ((n tile-grid) x y w h)
  (declare (ignore h))
  (let* ((count (length (ui-children n))) (cols (if (< w (threshold n)) (floor count 2) count)))
    (loop for child in (ui-children n) for i from 0 for col = (mod i cols)
          for begin = (floor (* col (+ w 3)) cols)
          for end = (floor (* (1+ col) (+ w 3)) cols)
          do (ui-layout child (+ x begin) (+ y (* (floor i cols) (+ 3 (row-height n))))
                        (max 0 (- end begin 3)) (row-height n)))))
