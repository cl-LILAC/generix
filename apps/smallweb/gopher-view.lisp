;;;; Render document cells. Only menu fields supply link destinations.
(in-package #:generix.smallweb)

(defclass gopher-grid (ui-node)
  ((art :initarg :art :reader grid-art)
   (plain :initarg :plain :reader grid-plain-p)
   (fixed :initarg :fixed :reader grid-fixed-p)
   (glyphs :initarg :glyphs :reader grid-glyphs)
   (cell-width :accessor grid-cw)
   (cell-height :accessor grid-ch)
   (regular :accessor grid-regular)
   (bold :accessor grid-bold)))

;; Keep the horizontal scrollbar on the picture. The title, links and
;; the other menu items must stay at the left edge when the user pans.
(defclass gopher-strip (ui-scroll-view) ()
  (:default-initargs :auto-hide-p t :min-h 0 :focusable-p nil))

(defmethod ui-measure ((node gopher-strip) w h)
  (multiple-value-bind (width height) (ui-measure (first (ui-children node)) w h)
    (if (<= width w)
        (values width height)
        ;; Reserve the toolkit's horizontal gutter, leaving vertical
        ;; scrolling to the article even if the picture has many rows.
        (call-next-method node w most-positive-fixnum))))

(defun art-widget (art glyphs mode fixed)
  (let ((grid (make-instance 'gopher-grid :art art :glyphs glyphs
                             :plain (eq mode :plain) :fixed fixed)))
    (if fixed (make-instance 'gopher-strip :children (list grid)) grid)))

(defun art-glyphs (d)
  ;; One cached string per distinct glyph on the entire page. Drawing one
  ;; cell at a time keeps fallback fonts from moving later columns.
  (let ((table (make-hash-table :test 'eql)))
    (dolist (block (blocks d))
      (let ((art (fourth block)))
        (when art
          (loop for line across (gopher-art-lines art) do
            (loop for ch across (art-line-text line)
                  unless (gethash ch table) do (setf (gethash ch table) (string ch)))))))
    table))

(defun grid-size (node width)
  (loop for size from (max 8 *ui-font-size*) downto 8
        for font = (cons :mono size) do
    (multiple-value-bind (cw ch) (font-metrics :font font)
      (when (or (grid-fixed-p node) (<= (* +art-width+ cw) width) (= size 8))
        ;; The smallest installed face may still be wider than the reader.
        ;; Keep every column on screen in Fit. Fixed size remains pannable.
        (let ((advance (if (grid-fixed-p node) cw (min cw (max 1 (floor width +art-width+))))))
          (return (values advance ch font (cons :mono-bold size))))))))

(defmethod ui-measure ((node gopher-grid) w h)
  (declare (ignore h))
  (multiple-value-bind (cw ch) (grid-size node w)
    (values (* cw +art-width+) (* ch (length (gopher-art-lines (grid-art node)))))))

(defmethod ui-layout :after ((node gopher-grid) x y w h)
  (declare (ignore x y h))
  (setf (values (grid-cw node) (grid-ch node) (grid-regular node) (grid-bold node))
        (grid-size node w)))

;; xterm's fixed 6x6x6 cube and gray ramp are document colors, independent
;; of desktop chrome. The first 16 entries follow the current well palette.
(defparameter *art-extended-palette*
  (let ((colors (make-array 256 :initial-element 0)))
    (flet ((level (i) (if (zerop i) 0 (+ 55 (* 40 i)))))
      (loop for i below 216 do
        (setf (aref colors (+ 16 i))
              (- (art-rgb (level (floor i 36)) (level (mod (floor i 6) 6)) (level (mod i 6))) 256))))
    (loop for i from 232 below 256 for v from 8 by 10 do
      (setf (aref colors i) (- (art-rgb v v v) 256)))
    colors))

(defun art-color (n palette default)
  (cond ((null n) default) ((< n 16) (svref palette n))
        ((< n 256) (svref *art-extended-palette* n)) (t (- n 256))))

(defun paint-art-cell (node canvas ch x y fg bg pen)
  (let* ((cw (grid-cw node)) (lh (grid-ch node))
         (half (floor lh 2)) (mid (floor cw 2)))
    ;; Block art needs edge-to-edge coverage, even with a font whose
    ;; drawing glyphs have side bearings or come from another typeface.
    (case ch
      (#\Space)
      (#\█ (canvas-fill-rect canvas x y cw lh fg))
      (#\▀ (canvas-fill-rect canvas x y cw half fg))
      (#\▄ (canvas-fill-rect canvas x (+ y half) cw (- lh half) fg))
      (#\▌ (canvas-fill-rect canvas x y mid lh fg))
      (#\▐ (canvas-fill-rect canvas (+ x mid) y (- cw mid) lh fg))
      ((#\░ #\▒ #\▓)
       (canvas-fill-rect canvas x y cw lh (mix-rgba bg fg (case ch (#\░ 0.25) (#\▒ 0.5) (t 0.75)))))
      (t (canvas-draw-text canvas (gethash ch (grid-glyphs node)) x y fg
                           :font (if (and pen (art-pen-bold pen)) (grid-bold node) (grid-regular node)))))
    (when (and pen (art-pen-under pen)) (canvas-fill-rect canvas x (+ y lh -2) cw 1 fg))
    (when (and pen (art-pen-strike pen)) (canvas-fill-rect canvas x (+ y half) cw 1 fg))))

(defmethod ui-render ((node gopher-grid) canvas theme root)
  (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root))
         (cw (grid-cw node)) (lh (grid-ch node))
         (lines (gopher-art-lines (grid-art node)))
         (palette (theme-ansi-palette theme))
         (base (theme-well-base theme)) (ink (theme-well-fg theme))
         (plain (grid-plain-p node)))
    (with-widget-clip (canvas x y (ui-w node) (ui-h node))
      (loop for row from (max 0 (floor (- y) lh)) below (length lines)
            for top = (+ y (* row lh)) while (< top (canvas-height canvas))
            for line = (aref lines row) do
        (dotimes (column +art-width+)
          (let* ((left (+ x (* column cw)))
                 (ch (char (art-line-text line) column))
                 (pen (unless plain (aref (art-line-pens line) column)))
                 (fg (if pen (art-color (art-pen-fg pen) palette ink) ink))
                 (bg (if pen (art-color (art-pen-bg pen) palette base) base)))
            (when (and pen (art-pen-reverse pen)) (rotatef fg bg))
            (when (and pen (art-pen-faint pen)) (setf fg (mix-rgba fg bg 0.4)))
            (unless (= bg base) (canvas-fill-rect canvas left top cw lh bg))
            (paint-art-cell node canvas ch left top fg bg pen)))))))
