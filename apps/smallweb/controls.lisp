;;;; Compact controls for Folio's dock layout. Nothing here knows about a library or a network.
(in-package #:generix.smallweb)

;;; Text fitting. Call these on a layout or state change, never while painting.
(defun wrap-line (line max-w font)
  "Split LINE into strings that fit MAX-W pixels."
  (let ((limit (max 48 max-w))
        (len (length line)))
    (cond
      ((zerop len) (list ""))
      ((<= (measure-text line :font font) limit) (list line))
      (t
       (loop with start = 0
             while (< start len)
             for cut = (loop with last = start
                             for sp = (position #\Space line :start start)
                               then (position #\Space line :start (1+ sp))
                             for seg-end = (or sp len)
                             when (> (measure-text (subseq line start seg-end) :font font) limit)
                               return (if (= start last)
                                          ;; Single long word/URL: hard-break to fit
                                          (loop for k from (min len (+ start 8)) to len
                                                when (> (measure-text (subseq line start k) :font font) limit)
                                                  return (max (1+ start) (1- k))
                                                finally (return len))
                                          last)
                             unless sp return len
                             do (setf last sp))
             collect (subseq line start cut)
             do (setf start (if (and (< cut len) (char= (char line cut) #\Space))
                                (1+ cut) cut)))))))

(defun fit-label (text width &key (font :mono-small) continued)
  "Shorten TEXT with an ellipsis to fit WIDTH. CONTINUED marks text cut elsewhere."
  (if (and (not continued) (<= (measure-text text :font font) width))
      text
      (let ((low 0) (high (length text))
            (room (- width (measure-text "..." :font font))))
        (loop while (< low high)
              for mid = (ceiling (+ low high) 2)
              do (if (<= (measure-text text :font font :end mid) room)
                     (setf low mid)
                     (setf high (1- mid))))
        (cat (string-right-trim " " (subseq text 0 low)) "..."))))

(defun two-lines (text width font)
  "Wrap TEXT to at most two lines, shortening the second."
  (let ((lines (wrap-line text width font)))
    (when (cddr lines)
      (setf (second lines) (fit-label (second lines) width :font font :continued t)
            (cddr lines) nil))
    lines))

(defun one-line (text &optional (limit 256))
  (substitute #\Space #\Newline (subseq text 0 (min limit (length text)))))

;;; Index columns. A list switches between a table and a compact column by its
;;; own width, so a dragged sash and a narrow window need no separate mode.
(defun table-p (width) (>= width (* 56 *ui-font-size*)))
(defun line-height* () (+ 9 *ui-font-size*))
(defun index-columns (width)
  "Return the right edges of points and replies, the left edges of title and source, and the right edge of age."
  (let* ((em *ui-font-size*) (age (- width 12))
         (source (- age (* 4 em) (max (* 12 em) (min (floor width 4) (* 25 em))))))
    (values (* 5 em) (* 11 em) (+ (* 12 em) 4) source age)))

(defun text-top (y h) (+ y (max 1 (floor (- h (+ 2 *ui-font-size*)) 2))))

;;; Buttons without a box. Only the hovered one takes the shape of a control.
(defclass quiet-button (ui-button)
  ((note :initarg :note :initform nil :reader button-note)
   (row-p :initarg :row-p :initform nil :reader button-row-p)
   (indent :initarg :indent :initform 0 :reader button-indent)
   (role :initarg :role :initform nil :reader button-role)
   (shown :initform "" :accessor button-shown))
  (:documentation "Borderless action with an optional right-hand NOTE, for example its key or a count."))

(defun quiet (label action &rest args)
  (apply #'make-instance 'quiet-button :label label :on-click action args))

(defun note-width (n)
  (if (button-note n) (+ 7 (measure-text (button-note n) :font :mono-small)) 0))
(defmethod ui-measure ((n quiet-button) w h)
  (declare (ignore w h))
  ;; A :FILL row takes the width it is given, so a long name never widens its list.
  (values (if (eq :fill (button-row-p n)) 40
              (+ 12 (button-indent n) (measure-text (ui-label-text n) :font (ui-button-font n)) (note-width n)))
          (if (button-row-p n) (+ 10 *ui-font-size*) (ui-control-height))))
(defmethod ui-layout ((n quiet-button) x y w h)
  (declare (ignore x y h))
  (setf (button-shown n)
        (fit-label (ui-label-text n) (- w 11 (button-indent n) (note-width n)) :font (ui-button-font n))))
(defmethod ui-render ((n quiet-button) c theme root)
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root)) (w (ui-w n)) (h (ui-h n))
         (enabled (ui-enabled-p n)) (pressed (ui-pressed-p n))
         (hot (and enabled (or pressed (eq n (ui-hovered-node root)))))
         (fn (ui-button-active-fn n))
         (on (if fn (not (null (funcall fn))) (ui-button-latched-p n)))
         (ty (text-top y h)))
    (when hot (generix.ui::paint-control c theme x y w h "" nil :hovered t :pressed pressed))
    ;; A hovered button is chrome, even when it sits inside a well.
    (flet ((ink (role) (if hot (theme-role-color theme role :chrome) (theme-role-color theme role))))
      (when on (canvas-fill-rect c x (+ y 2) 3 (max 1 (- h 4)) (ink :accent)))
      (canvas-draw-text c (button-shown n) (+ x 6 (button-indent n)) ty
                        (cond ((not enabled) (ink :muted)) ((or on (button-role n)) (ink (or (button-role n) :accent)))
                              (t (ink nil)))
                        :font (ui-button-font n))
      (when (button-note n)
        (canvas-draw-text c (button-note n)
                          (- (+ x w) 5 (measure-text (button-note n) :font :mono-small)) ty
                          (ink :muted) :font :mono-small)))))

(defclass rail-caption (ui-label) ()
  (:default-initargs :font :mono-small :color-role :muted))
(defmethod ui-measure ((n rail-caption) w h)
  (declare (ignore w h))
  (values (+ 12 (measure-text (ui-label-text n) :font :mono-small)) (+ 12 *ui-font-size*)))

;;; Popups stay inside the window. They hold ordinary widgets.
(defclass popup-frame (ui-container)
  ((popup :initform nil :accessor frame-popup)
   (anchor :initform nil :accessor frame-anchor)
   (before :initform nil :accessor frame-before))
  (:documentation "A page followed by any number of popups, at most one of them open."))

(defun frame-of (node)
  (loop for n = node then (ui-parent n) while n when (typep n 'popup-frame) return n))

(defun close-popup (frame)
  (let ((popup (frame-popup frame)) (root (ui-root-of frame)) (before (frame-before frame)))
    (when popup
      (setf (frame-popup frame) nil (frame-anchor frame) nil (frame-before frame) nil
            (ui-visible-p popup) nil)
      (when before (ui-focus root before))
      t)))

(defun popup-items (popup)
  (remove-if-not (lambda (n) (and (ui-focusable-p n) (ui-enabled-p n) (ui-visible-p n))) (ui-children popup)))

(defun open-popup (popup anchor)
  (let* ((frame (frame-of popup)) (root (ui-root-of frame)) (before (ui-focused-node root)))
    (close-popup frame)
    (setf (frame-popup frame) popup (frame-anchor frame) anchor
          (frame-before frame) (unless (eq before anchor) before)
          (ui-visible-p popup) t)
    (let ((items (popup-items popup)))
      (ui-focus root (or (find-if (lambda (n) (let ((fn (and (typep n 'ui-button) (ui-button-active-fn n))))
                                                (and fn (funcall fn)))) items)
                         (first items))))
    popup))

(defun popup-key (frame ks)
  "Handle KS for an open popup. Any other key closes it and keeps its usual meaning."
  (let ((popup (frame-popup frame)))
    (when popup
      (let* ((root (ui-root-of frame)) (items (popup-items popup))
             (i (position (ui-focused-node root) items)))
        (flet ((step-to (n) (when items (ui-focus root (nth (mod n (length items)) items))) t))
          (cond ((= ks #xff1b) (close-popup frame))
                ((member ks '(106 #xff54)) (step-to (if i (1+ i) 0)))
                ((member ks '(107 #xff52)) (step-to (1- (or i 0))))
                ((member ks '(#xff0d 32)) (when i (generix.ui::activate (nth i items))) t)
                ((<= #xffe1 ks #xffee) t)
                (t (close-popup frame) nil)))))))

(defmethod ui-layout ((n popup-frame) x y w h)
  (ui-layout (first (ui-children n)) x y w h)
  (let ((popup (frame-popup n)) (anchor (frame-anchor n)))
    (when popup
      (multiple-value-bind (pw ph) (ui-measure popup w h)
        (let* ((pw (min (max pw (ui-w anchor)) w)) (ph (min ph h))
               (below (+ (ui-y anchor) (ui-h anchor) 2)))
          (ui-layout popup
                     (max x (min (ui-x anchor) (- (+ x w) pw 4)))
                     (max y (if (<= (+ below ph) (+ y h)) below (- (+ y h) ph)))
                     pw ph))))))
(defmethod ui-hit-test ((n popup-frame) x y)
  ;; A press outside an open popup only closes it.
  (let ((popup (frame-popup n)))
    (if popup (or (ui-hit-test popup x y) n)
        (or (ui-hit-test (first (ui-children n)) x y) n))))
(defmethod ui-handle-pointer ((n popup-frame) phase x y button mods)
  (declare (ignore x y button mods))
  (when (frame-popup n)
    (when (eq phase :press) (close-popup n))
    t))
(defun popup-column (&rest args)
  (apply #'ui-col :raised-p t :padding 4 :gap 0 :visible-p nil args))

;;; One of several values, chosen from a popup. Picking a value never steps
;;; through the ones before it, which on a network would each send a request.
(defclass choice-button (ui-button)
  ((prefix :initarg :prefix :initform "" :reader choice-prefix)
   (options :initarg :options :initform nil :reader choice-options)
   (choose :initarg :on-choose :reader on-choose)
   (caption :initform "" :accessor choice-caption))
  (:documentation "Button showing PREFIX and the current one of OPTIONS, each (value label [note])."))

(defun refresh-caption (n)
  (setf (choice-caption n)
        (format nil "~A~A v" (choice-prefix n)
                (or (second (assoc (ui-value n) (choice-options n) :test #'equal)) "Choose")))
  (ui-invalidate n :layout t))
(defmethod initialize-instance :after ((n choice-button) &key) (refresh-caption n))
(defmethod (setf ui-value) :after (value (n choice-button))
  (declare (ignore value)) (refresh-caption n))
(defun set-options (n options)
  (unless (equal options (choice-options n))
    (setf (slot-value n 'options) options)
    (refresh-caption n)))
(defmethod generix.ui::control-label ((n choice-button)) (choice-caption n))

(defun choose (n value) (funcall (on-choose n) n value))
(defmethod generix.ui::activate ((n choice-button))
  (let* ((frame (frame-of n)) (popup (ui-find-node frame :choices)))
    (ui-rebuild-children popup
      (loop for (value label note) in (choice-options n) collect
        (let ((value value))
          (quiet label (lambda () (close-popup frame) (choose n value))
                 :note note :row-p t :active-fn (lambda () (equal value (ui-value n)))))))
    (generix.ui::play-sound :click)
    (open-popup popup n)))

;;; Tabs as wide as their labels.
(defclass reader-tabs (ui-segmented-bar) () (:default-initargs :min-w 0))
(defun tab-extent (label font) (+ 16 (measure-text label :font font)))
(defmethod ui-measure ((n reader-tabs) w h)
  (declare (ignore w h))
  (values (loop for (nil label) in (segmented-options n) sum (tab-extent label :ui)) (ui-control-height)))
(defmethod ui-render ((n reader-tabs) c theme root)
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root)) (h (ui-h n)) (ty (text-top y h))
         (hovered (eq n (ui-hovered-node root))))
    (dolist (option (segmented-options n))
      (let* ((label (second option)) (on (equal (first option) (ui-value n))) (w (tab-extent label :ui)))
        (canvas-draw-text c label (+ x 8) ty
                          (theme-role-color theme (if (and (ui-enabled-p n) (or on hovered)) nil :muted)) :font :ui)
        (when on (canvas-fill-rect c (+ x 6) (+ y h -3) (- w 12) 2 (theme-role-color theme :accent)))
        (incf x w)))))
(defmethod ui-handle-pointer ((n reader-tabs) phase x y button mods)
  (declare (ignore y mods))
  (when (and (= button 272) (eq phase :press))
    (loop with left = (ui-x n)
          for (nil label) in (segmented-options n) for i from 0
          do (incf left (tab-extent label :ui))
          when (< x left) return (generix.ui::%select-segment-index n i))
    t))

;;; Two groups at opposite ends of a line. The second drops below when they collide.
(defclass wrap-row (ui-container) ())
(defun wrap-geometry (n w h)
  (destructuring-bind (left right) (ui-children n)
    (multiple-value-bind (lw lh) (ui-measure left w h)
      (multiple-value-bind (rw rh) (ui-measure right w h)
        (values lw lh rw rh (> (+ lw rw 6) w))))))
(defmethod ui-measure ((n wrap-row) w h)
  (multiple-value-bind (lw lh rw rh wrap) (wrap-geometry n w h)
    (declare (ignore lw rw))
    (values 80 (if wrap (+ lh rh) (max lh rh)))))
(defmethod ui-layout ((n wrap-row) x y w h)
  (multiple-value-bind (lw lh rw rh wrap) (wrap-geometry n w h)
    (destructuring-bind (left right) (ui-children n)
      (ui-layout left x y (if wrap w (max lw (- w rw 6))) lh)
      (ui-layout right (if wrap x (- (+ x w) rw)) (if wrap (+ y lh) y) (min rw w) rh))))

;;; Controls at their natural width, continued on the next line when one is full.
(defclass flow-row (ui-container)
  ;; OUTSET aligns the text of the first quiet button with the text above it.
  ((outset :initarg :outset :initform 0 :reader flow-outset)))
(defun flow-children (n w fn)
  "Call FN with every visible child of N and its offset and size. Return the total height."
  (let ((x 0) (y 0) (line 0))
    (dolist (c (ui-children n) (+ y line))
      (when (ui-visible-p c)
        (multiple-value-bind (cw ch) (ui-measure c w 0)
          (let ((cw (min cw w)))
            (when (and (plusp x) (> (+ x cw) w)) (setf x 0 y (+ y line) line 0))
            (funcall fn c x y cw ch)
            (setf x (+ x cw 2) line (max line ch))))))))
(defmethod ui-measure ((n flow-row) w h)
  (declare (ignore h))
  (values 60 (flow-children n w (constantly nil))))
(defmethod ui-layout ((n flow-row) x y w h)
  (declare (ignore h))
  (flow-children n w (lambda (c dx dy cw ch) (ui-layout c (- (+ x dx) (flow-outset n)) (+ y dy) cw ch))))
(defun flow (nodes &rest args) (apply #'make-instance 'flow-row :children (remove nil nodes) args))

;;; List and reader. Hiding either pane gives all of its space to the other.
(defclass dock-pane (ui-split-pane) ()
  (:default-initargs :hide-sash-when-collapsed-p t :focusable-p nil))
(defmethod split-collapsed-p ((n dock-pane))
  (notevery #'ui-visible-p (ui-children n)))
(defmethod generix.ui::split-collapse-side ((n dock-pane))
  (if (ui-visible-p (first (ui-children n))) :second :first))

;;; Pages. JUMP is a position to restore once the new content has a layout.
(defclass reading-column (ui-container)
  ((centered :initarg :centered :initform t :reader column-centered-p)))
(defun column-width (width) (min width (* 60 *ui-font-size*)))
(defmethod ui-measure ((n reading-column) w h)
  (ui-measure (first (ui-children n)) (column-width w) h))
(defmethod ui-layout ((n reading-column) x y w h)
  (let ((width (column-width w)))
    (ui-layout (first (ui-children n)) (if (column-centered-p n) (+ x (floor (- w width) 2)) x) y width h)))

(defclass reading-scroll (ui-scroll-view)
  ((jump :initform nil :accessor jump)))
(defmethod ui-layout :after ((n reading-scroll) x y w h)
  (declare (ignore x w h))
  (let ((to (shiftf (jump n) nil)))
    (when to
      (ui-scroll-to n :y
        (cond ((numberp to) to)
              ((consp to)
               ;; Preserve the line below an image that finished above the viewport.
               (destructuring-bind (id bottom fallback) to
                 (let ((item (ui-find-node n id)))
                   (if item (+ (ui-scroll-y n) (- (+ (ui-y item) (ui-h item)) y bottom)) fallback))))
              (t (+ (ui-scroll-y n) (- (ui-y to) y))))))))

;;; A list keeps its selection in view when it changes shape.
(defgeneric selected-span (list)
  (:documentation "Return the window y and height of the selected row, or NIL."))

(defclass list-scroll (reading-scroll)
  ((list :initarg :list :reader scrolled-list)
   (shape :initform nil :accessor list-shape))
  (:default-initargs :auto-hide-p t :shrink-p t :well-p t :weight 1))
(defun reveal-selection (scroll)
  (multiple-value-bind (y h) (selected-span (scrolled-list scroll))
    (when y
      (let* ((top (- y (ui-y scroll))) (room (generix.ui::viewport-height scroll)))
        (cond ((< top 0) (ui-scroll-to scroll :y (+ (ui-scroll-y scroll) top)))
              ((> (+ top h) room)
               (ui-scroll-to scroll :y (+ (ui-scroll-y scroll) (- (+ top h) room)))))))))
(defmethod ui-layout :around ((n list-scroll) x y w h)
  (let ((shape (if (table-p w) :table :compact)) (moved (jump n)))
    (call-next-method)
    (unless (and (eq shape (list-shape n)) (not moved))
      (setf (list-shape n) shape)
      (reveal-selection n))))

(defclass column-heads (ui-node)
  ((list :initarg :list :reader heads-list) ; the columns follow this list, which leaves room for a scrollbar
   (source :initarg :source :initform "Community" :reader heads-source)
   (points :initarg :points :initform "Points" :reader heads-points))
  (:documentation "Column titles above an index. Takes no space above a compact list."))
(defmethod ui-measure ((n column-heads) w h)
  (declare (ignore h)) (values 40 (if (table-p (- w 14)) (line-height*) 0)))
(defmethod ui-render ((n column-heads) c theme root)
  (let* ((x (ui-draw-x (heads-list n) root)) (y (text-top (ui-draw-y n root) (ui-h n)))
         (ink (theme-role-color theme :muted)))
    (multiple-value-bind (points replies title source age) (index-columns (ui-w (heads-list n)))
      (flet ((right (text edge)
               (canvas-draw-text c text (- (+ x edge) (measure-text text :font :mono-small)) y ink :font :mono-small))
             (left (text edge) (canvas-draw-text c text (+ x edge) y ink :font :mono-small)))
        (right (heads-points n) points) (right "Replies" replies) (left "Title" title)
        (left (heads-source n) source) (right "Age" age)))))

;;; A picture beside a heading. Nothing downloads until its button is confirmed.
(defclass picture-box (ui-container) ())
(defun picture-width () (* 16 *ui-font-size*))
(defmethod ui-measure ((n picture-box) w h)
  (declare (ignore w))
  (let ((child (first (ui-children n))) (width (picture-width)))
    (values width (if (typep child 'ui-article-image)
                      (max (* 4 *ui-font-size*) (min (* 14 *ui-font-size*) (+ 2 (nth-value 1 (ui-measure child (- width 2) h)))))
                      (* 9 *ui-font-size*)))))
(defmethod ui-layout ((n picture-box) x y w h)
  (let ((children (ui-children n)))
    (if (typep (first children) 'ui-article-image)
        (ui-layout (first children) (1+ x) (1+ y) (- w 2) (- h 2))
        (let* ((sizes (loop for c in children collect (multiple-value-list (ui-measure c (- w 8) h))))
               (top (+ y (floor (- h (reduce #'+ sizes :key #'second)) 2))))
          (loop for c in children for (cw ch) in sizes for width = (min cw (- w 8)) do
            (ui-layout c (+ x (floor (- w width) 2)) top width ch)
            (incf top ch))))))
(defmethod ui-render :before ((n picture-box) c theme root)
  (let ((x (ui-draw-x n root)) (y (ui-draw-y n root)))
    (canvas-fill-rect c x y (ui-w n) (ui-h n) (theme-well-dim-bg theme))
    (canvas-stroke-rect c x y (ui-w n) (ui-h n) 1 (theme-rule-muted theme))))

(defclass post-heading (ui-container) ()
  (:documentation "Text, then an optional picture. The picture sits at the left when there is room."))
(defun heading-geometry (n w h)
  (destructuring-bind (text &optional picture) (ui-children n)
    (if (null picture) (values w (nth-value 1 (ui-measure text w h)) 0 0 nil)
        (multiple-value-bind (pw ph) (ui-measure picture w h)
          (let* ((side (>= w (* 40 *ui-font-size*))) (tw (if side (- w pw 14) w)))
            (values tw (nth-value 1 (ui-measure text tw h)) pw ph side))))))
(defmethod ui-measure ((n post-heading) w h)
  (multiple-value-bind (tw th pw ph side) (heading-geometry n w h)
    (declare (ignore tw pw))
    (values 60 (if side (max th ph) (+ th ph (if (zerop ph) 0 8))))))
(defmethod ui-layout ((n post-heading) x y w h)
  (multiple-value-bind (tw th pw ph side) (heading-geometry n w h)
    (destructuring-bind (text &optional picture) (ui-children n)
      (ui-layout text (if side (+ x pw 14) x) y tw th)
      (when picture (ui-layout picture x (if side y (+ y th 8)) pw ph)))))

;;; Say what belongs in an empty field.
(defclass hint-field (ui-text-input) ((hint-text :initarg :empty :initform "" :reader field-hint)))
(defmethod ui-render :after ((n hint-field) c theme root)
  (when (equal "" (ui-value n))
    (let ((x (ui-draw-x n root)) (y (ui-draw-y n root)))
      (with-widget-clip (c (+ x 4) y (max 0 (- (ui-w n) 8)) (ui-h n))
        (canvas-draw-text c (field-hint n) (+ x 7) (text-top y (ui-h n)) (theme-semantic-fg theme :muted) :font :ui)))))

;;; The address doubles as a location line. The first click selects all of it.
(defclass address-field (hint-field) ())
(defun select-address (field)
  (ui-text-set-caret field 0)
  (ui-text-set-caret field (length (ui-value field)) t))
(defmethod ui-handle-pointer ((n address-field) phase x y button mods)
  (declare (ignore x y mods))
  (if (and (eq phase :press) (= button 272)
           (zerop (generix.ui::text-cursor n)) (zerop (generix.ui::text-anchor n)) (plusp (length (ui-value n))))
      (progn (select-address n) t)
      (call-next-method)))
