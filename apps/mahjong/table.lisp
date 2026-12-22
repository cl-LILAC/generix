(in-package #:generix.mahjong)

;; Embed the PNGs so a dumped desktop does not need the checkout at runtime.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun read-art (name)
    (with-open-file (in (merge-pathnames name (or *compile-file-truename* *load-truename*))
                        :element-type '(unsigned-byte 8))
      (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
        (read-sequence bytes in) bytes))))
(defparameter *bloom* #.(read-art "bloom.png"))
(defparameter *silk* #.(read-art "silk.png"))
(defparameter *art* nil)
(defparameter *cloth* nil)
(defun tile-art () (or *art* (setf *art* (load-sheet *bloom* 7 7 :half-size t))))
(defun table-art () (or *cloth* (setf *cloth* (load-sheet *silk* 1 1))))

(defclass tile-table (ui-container)
  ((journal :initarg :journal :accessor journal)
   (file :initarg :file :reader save-path)
   (status :initarg :status :reader status)
   (tally :initarg :tally :reader tally)
   (hover :initform nil :accessor hover)
   (selected :initform nil :accessor selected)
   (highlights :initform nil :accessor highlights)
   (blocked :initform nil :accessor blocked)
   (gallery :initform nil :accessor gallery)
   (xs :initform (make-array 144 :initial-element 0) :reader xs)
   (ys :initform (make-array 144 :initial-element 0) :reader ys)
   (tw :initform 0 :accessor tw) (th :initform 0 :accessor th))
  (:default-initargs :weight 1 :id :table :min-h 140))

(defun current (b) (history-current (journal b)))
(defun face (b i) (aref (deal-faces (current b)) i))
(defun tile-name (b i) (first (aref *tiles* (face b i))))
(defun dialog (b) (first (ui-children b)))

(defmethod ui-measure ((b tile-table) w h)
  (declare (ignore w h))
  (values 180 (ui-min-h b)))

(defmethod ui-layout ((b tile-table) x y w h)
  ;; Project both axes with the same scale. Round each absolute position
  ;; once, so narrow windows and the half-offset wings cannot accumulate drift.
  (setf (hover b) nil)
  (let* ((scale (min (floor (* 1000 w) 1156) (floor (* 1000 h) 775)))
         (ox (floor (- w (round (* 1156 scale) 1000)) 2))
         (oy (floor (- h (round (* 775 scale) 1000)) 2)))
    (setf (tw b) (max 1 (round (* scale 74) 1000))
          (th b) (max 1 (round (* scale 96) 1000)))
    (loop for s across *spots* for i from 0 do
      (setf (aref (xs b) i)
            (+ ox (round (* scale (+ 4900 (* 3525 (spot-x s)) (* -570 (spot-z s)))) 100000))
            (aref (ys b) i)
            (+ oy (round (* scale (+ 390 (* 440 (spot-y s)) (* -87 (spot-z s)))) 10000)))))
  (when (dialog b)
    (let* ((width (max 1 (min 518 (- w 16))))
           (height (min h (nth-value 1 (ui-measure (dialog b) width h)))))
      (ui-layout (dialog b) (+ x (floor (- w width) 2)) (+ y (floor (- h height) 2))
                 width height))))

(defun pick (b x y)
  "Pick in reverse paint order, including the exposed portion of a covered tile."
  (loop for i downfrom 143 to 0
        when (and (present-p (current b) i)
                  (<= 0 (- x (aref (xs b) i)) (1- (tw b)))
                  (<= 0 (- y (aref (ys b) i)) (1- (th b))))
          return i))

(defun paint-layer (b c ox oy start end hovered)
  ;; Cast all shadows before drawing this layer, avoiding a dark seam
  ;; where tiles at the same level touch.
  (let* ((art (tile-art)) (d (current b)) (w (tw b)) (h (th b))
         (dx (floor w 2)) (dy (- (floor h 2) (max 1 (floor h 25)))))
    (let ((pad (ceiling w 5)))
      (loop for i from start below end when (present-p d i) do
        (let ((x (+ ox (aref (xs b) i))) (y (+ oy (aref (ys b) i))))
          ;; Skip the transparent margins around the two shadow sprites.
          (with-widget-clip (c (- x pad) (- y pad) (+ w pad pad) (+ h pad pad))
            (paint-sprite c art (if (zerop start) 42 43)
                          (- x dx) (- y dy) (* 2 w) (* 2 h))))))
    (loop for i from start below end when (present-p d i) do
      (let ((x (+ ox (aref (xs b) i))) (y (+ oy (aref (ys b) i)))
            (outline (cond ((eql i (selected b)) #x994aafff)
                           ((member i (blocked b)) #xca3646ff)
                           ((member i (highlights b)) #xf2a51aff)
                           ((eql i hovered) #x54a080ff))))
        (paint-sprite c art (face b i) x y w h)
        (when outline
          (canvas-stroke-rect c x y (round (* w 94) 100) (round (* h 90) 100)
                              (max 2 (round w 15)) outline))))))

(defmethod ui-render ((b tile-table) c theme root)
  (let ((x (ui-draw-x b root)) (y (ui-draw-y b root)))
    (paint-sprite c (table-art) 0 x y (ui-w b) (ui-h b))
    (let ((start 0) (hovered (and (not (dialog b)) (eq b (ui-hovered-node root)) (hover b))))
      (loop for i from 1 to 144
            when (or (= i 144) (/= (spot-z (aref *spots* start)) (spot-z (aref *spots* i))))
              do (paint-layer b c x y start i hovered) (setf start i)))
    (when (dialog b)
      (let* ((panel (dialog b)) (px (ui-draw-x panel root)) (py (ui-draw-y panel root))
             (w (ui-w panel)) (h (ui-h panel)))
        (canvas-fill-hard-shadow c px py w h)
        (canvas-fill-rect c px py w h (theme-chrome-base theme))
        (canvas-stroke-rect c px py w h 2 (theme-semantic-fg theme :fg :surface :chrome))
        (call-next-method)))))

(defclass tile-picture (ui-node)
  ((index :initarg :index :reader picture-index))
  (:default-initargs :min-w 104 :min-h 135))

(defmethod ui-render ((picture tile-picture) c theme root)
  (let* ((w (min (ui-w picture) (floor (* 86 (ui-h picture)) 112)))
         (h (floor (* w 112) 86)))
    (paint-sprite c (tile-art) (picture-index picture)
                  (+ (ui-draw-x picture root) (floor (- (ui-w picture) w) 2))
                  (+ (ui-draw-y picture root) (floor (- (ui-h picture) h) 2)) w h)))
