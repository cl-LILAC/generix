;;;; Small facilities shared by Solitaire and Mahjong. Rules, layout, save
;;;; formats and the lifetimes of the loaded atlases belong to each game.
(uiop:define-package #:generix.games
  (:use #:cl #:generix.canvas)
  (:export #:make-history #:history-p #:history-current #:history-past #:history-future
           #:record-step #:step-back #:step-forward #:state-file
           #:load-sheet #:paint-sprite))
(in-package #:generix.games)

(defstruct (history (:conc-name %history-) (:predicate nil) (:constructor %history (current)))
  current past future)

(defun make-history (&key current)
  "Begin a reversible game at the immutable snapshot CURRENT."
  (%history current))

(defun history-p (object)
  "Is OBJECT a game history?"
  (typep object 'history))

(defun history-current (h)
  "Return the snapshot at the cursor."
  (%history-current h))

(defun history-past (h)
  "Return prior snapshots, newest first. Treat the list as read-only."
  (%history-past h))

(defun history-future (h)
  "Return redo snapshots, nearest first. Treat the list as read-only."
  (%history-future h))

(defun record-step (h state)
  "Record an accepted STATE and discard redo. NIL leaves the history untouched."
  (when state
    (push (%history-current h) (%history-past h))
    (setf (%history-future h) nil (%history-current h) state)))

(defun step-back (h)
  "Undo one action, returning the new current state or NIL at the beginning."
  (when (%history-past h)
    (push (%history-current h) (%history-future h))
    (setf (%history-current h) (pop (%history-past h)))))

(defun step-forward (h)
  "Redo one action, returning the new current state or NIL at the end."
  (when (%history-future h)
    (push (%history-current h) (%history-past h))
    (setf (%history-current h) (pop (%history-future h)))))

(defun state-file (relative-path)
  "Resolve RELATIVE-PATH under the local XDG state directory."
  (let ((dir (uiop:getenv "XDG_STATE_HOME")))
    (merge-pathnames relative-path
                     (if (and dir (uiop:absolute-pathname-p dir))
                         (uiop:ensure-directory-pathname dir)
                         (merge-pathnames ".local/state/" (user-homedir-pathname))))))

(defstruct sheet
  (pixels (make-array 0 :element-type '(unsigned-byte 32)) :type (simple-array (unsigned-byte 32) (*)))
  half
  (width 0 :type fixnum) (height 0 :type fixnum)
  (columns 0 :type fixnum) (count 0 :type fixnum))

(declaim (inline average-pair))
(defun average-pair (a b)
  (declare (type (unsigned-byte 32) a b))
  (+ (logand a b) (ash (logand (logxor a b) #xfefefefe) -1)))

(defun half-sheet (pixels w h columns rows)
  ;; Filter once at load time. Large sheets reduced to small tabletop
  ;; sprites would otherwise discard most of the fine engraved strokes.
  (let ((half (make-array (/ (* w h) 4) :element-type '(unsigned-byte 32))))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels)
             (type fixnum w h))
    (loop for y below h by 2 for row from 0 by (ash w -1) do
      (loop for x below w by 2 for src = (+ (* w y) x) for dst from row do
        (setf (aref half dst)
              (average-pair (average-pair (aref pixels src) (aref pixels (+ src 1)))
                            (average-pair (aref pixels (+ src w)) (aref pixels (+ src w 1)))))))
    (make-sheet :pixels half :width (/ w columns 2) :height (/ h rows 2)
                :columns columns :count (* columns rows))))

(defun load-sheet (octets columns rows &key half-size)
  "Decode PNG OCTETS into a grid of equally sized premultiplied sprites."
  (let* ((image (generix.image:decode-png-octets octets))
         (src (generix.image:image-rgba image))
         (w (generix.image:image-width image)) (h (generix.image:image-height image))
         (pixels (make-array (* w h) :element-type '(unsigned-byte 32))))
    (assert (and (plusp columns) (plusp rows) (zerop (mod w columns)) (zerop (mod h rows))
                 (>= w (* 2 columns)) (>= h (* 2 rows))))
    (locally (declare (type (simple-array (unsigned-byte 8) (*)) src))
      (loop for i below (length pixels) for j from 0 by 4 do
        (setf (aref pixels i)
              (generix.canvas::%rgba->premul-argb32
               (logior (ash (aref src j) 24) (ash (aref src (+ j 1)) 16)
                       (ash (aref src (+ j 2)) 8) (aref src (+ j 3)))))))
    (when half-size (assert (and (zerop (mod w (* 2 columns))) (zerop (mod h (* 2 rows)))
                                 (>= w (* 4 columns)) (>= h (* 4 rows)))))
    (make-sheet :pixels pixels :half (when half-size (half-sheet pixels w h columns rows))
                :width (/ w columns) :height (/ h rows)
                :columns columns :count (* columns rows))))

(defun paint-sprite (canvas sheet tile x y w h)
  "Scale a row-major sprite to logical bounds, respecting backing scale and damage."
  (declare (type sheet sheet) (type fixnum tile x y w h)
           (optimize (speed 3) (safety 1)))
  (unless (< -1 tile (sheet-count sheet)) (error "No sprite ~D in sheet" tile))
  (let* ((scale (canvas-scale-fp canvas))
         (left (canvas-scale-px x scale)) (top (canvas-scale-px y scale))
         (width (- (canvas-scale-px (+ x w) scale) left))
         (height (- (canvas-scale-px (+ y h) scale) top))
         (sheet (if (and (sheet-half sheet) (<= (* 3 width) (sheet-width sheet)))
                    (sheet-half sheet) sheet))
         (pixels (sheet-pixels sheet))
         (sw (sheet-width sheet)) (sh (sheet-height sheet)) (cols (sheet-columns sheet))
         (pitch (* sw cols))
         (offset (+ (* (mod tile cols) sw) (* (floor tile cols) sh pitch)))
         (filter-p (<= (* width 3) (* sw 2)))
         (max-x (- sw (if filter-p 2 1))) (max-y (- sh (if filter-p 2 1)))
         (dst (canvas-sap canvas)) (stride (canvas-pixel-width canvas)))
    (declare (type fixnum left top width height pitch offset stride max-x max-y))
    (multiple-value-bind (x0 y0 x1 y1) (generix.canvas::%physical-clip-bounds canvas)
      (declare (type fixnum x0 y0 x1 y1))
      (loop for py fixnum from (max top y0) below (min y1 (+ top height))
            for sy fixnum = (min max-y (floor (* (- py top) sh) height))
            for row fixnum = (+ offset (* pitch sy))
            for out fixnum = (* stride py) do
        (loop for px fixnum from (max left x0) below (min x1 (+ left width))
              for i fixnum = (+ row (min max-x (floor (* (- px left) sw) width)))
              for a of-type (unsigned-byte 32) = (aref pixels i)
              for color of-type (unsigned-byte 32) =
                (if filter-p
                    (average-pair (average-pair a (aref pixels (1+ i)))
                                  (average-pair (aref pixels (+ i pitch))
                                                (aref pixels (+ i pitch 1))))
                    a)
              for j fixnum = (* 4 (+ out px)) do
                (setf (sb-sys:sap-ref-32 dst j)
                      (if (>= color #xff000000) color
                          (generix.canvas::pixel-over color (sb-sys:sap-ref-32 dst j) 255))))))))
