(in-package #:generix.ui)

;;; ===========================================================================
;;; Wave U2 Promoted UI Primitives & Compact Builder DSL
;;; ===========================================================================
;;; Shared widgets consolidated from across Workbench, Side2, File Browser,
;;; Activity Monitor, Displays, Hardware Rack, Calendar, LispCalc, and LispAmp.
;;; All widgets honor surface-aware contrast (THEME-ROLE-COLOR / *UI-WELL-CONTEXT-P*)
;;; and allocate 0 bytes on steady-state idle frames.

;;; ---------------------------------------------------------------------------
;;; Shared Option-List Helpers (0 B when option labels are strings)
;;; ---------------------------------------------------------------------------

(defun %option-value (opt)
  "Extract the semantic value from an option spec OPT: (val . label), (val label), or atom."
  (if (consp opt) (car opt) opt))

(defun %option-label (opt)
  "Extract the display string from an option spec OPT without allocating when already a string."
  (let ((raw (cond
               ((consp opt)
                (if (consp (cdr opt)) (cadr opt) (cdr opt)))
               (t opt))))
    (cond
      ((stringp raw) raw)
      ((symbolp raw) (symbol-name raw))
      (t (princ-to-string raw)))))

;;; ---------------------------------------------------------------------------
;;; UI-BADGE — Surface-Aware Status Badge / Pill / Well Readout
;;; ---------------------------------------------------------------------------

(defclass ui-badge (ui-label)
  ((caption :initarg :caption :initform nil :accessor ui-badge-caption)
   (surface :initarg :surface :initform :sunken-well :accessor ui-badge-surface)
   (led-role :initarg :led-role :initform nil :accessor ui-badge-led-role)
   (hint :initarg :hint :initform nil :accessor ui-badge-hint)
   (tint :initarg :tint :initform nil :accessor ui-badge-tint))
  (:default-initargs :font :mono-small :min-h 20)
  (:documentation "Compact status badge with :SUNKEN-WELL, :CHROME, or :PILL surface and automatic WCAG contrast.
A :PILL badge takes an optional :TINT, an RGBA background or a function of the theme returning one
(NIL falls back to the role color); the text keeps automatic contrast against it."))

(setf (documentation 'ui-badge-tint 'function)
      "Return BADGE's :PILL background override: an RGBA integer, a function of the theme, or NIL.")

(defun ui-badge-color-role (badge)
  "Return the semantic color role (:OK, :WARN, :ERR, :ACCENT, :MUTED, :WELL, or NIL) of BADGE."
  (label-color-role badge))

(defun (setf ui-badge-color-role) (role badge)
  "Set the semantic color role of BADGE and invalidate its paint region."
  (setf (label-color-role badge) role))

(invalidate-setters ui-badge t ui-badge-caption ui-badge-led-role)
(invalidate-setters ui-badge nil ui-badge-surface ui-badge-hint ui-badge-tint)

(defun %badge-display-text (badge)
  (or (ui-badge-caption badge) (ui-label-text badge)))

(defmethod ui-mouse-doc ((node ui-badge))
  (let ((cap (%badge-display-text node)))
    (values cap (or (ui-badge-hint node)
                    (unless (string= cap (ui-label-text node)) (ui-label-text node)))
            nil nil)))

(defmethod ui-pointer-action ((node ui-badge) (button (eql 272)))
  (when (ui-badge-hint node)
    (values :inspect (ui-badge-hint node))))

(defmethod ui-measure ((n ui-badge) w h)
  (declare (ignore w h))
  (let* ((text (%badge-display-text n))
         (led-pad (if (ui-badge-led-role n) 12 0))
         (pref-w (if (plusp (ui-weight n))
                     (max 56 (ui-min-w n))
                     (max (ui-min-w n) (+ 12 led-pad (measure-text text :font (label-font n)))))))
    (values pref-w (max (ui-min-h n) (ui-control-height)))))

(defmethod ui-render ((n ui-badge) c theme root)
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root))
         (w (ui-w n)) (h (ui-h n))
         (r (theme-chrome-ramp theme))
         (ar (theme-active-ramp theme))
         (litho-p (litho-theme-p theme))
         (surf (ui-badge-surface n))
         (role (label-color-role n))
         (led (ui-badge-led-role n))
         (font (label-font n))
         (text (%badge-display-text n))
         (fg (ecase surf
               (:sunken-well
                (if litho-p
                    (progn
                      (canvas-fill-rect c x y w h (theme-well-base theme))
                      (when (and (> w 1) (> h 1))
                        (canvas-stroke-rect c x y w h 1 (theme-hairline theme))))
                    (paint-bevel c x y w h (theme-well-base theme)
                                 (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1 :sunken-p t))
                (theme-role-color theme role :well))
               (:chrome
                (if litho-p
                    (progn
                      (canvas-fill-rect c x y w h (theme-surface-2 theme))
                      (when (and (> w 1) (> h 1))
                        (canvas-stroke-rect c x y w h 1 (theme-hairline theme))))
                    (paint-bevel c x y w h (bevel-ramp-base r)
                                 (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1))
                (theme-role-color theme role :chrome))
               (:pill
                (let* ((tint-spec (ui-badge-tint n))
                       (tint (if (functionp tint-spec) (funcall tint-spec theme) tint-spec))
                       (bg (or tint
                               (case role
                                 (:ok (theme-ok-bg theme))
                                 (:warn (theme-warn-bg theme))
                                 (:err (theme-err-bg theme))
                                 (:accent (if litho-p (theme-active-base theme) (bevel-ramp-base ar)))
                                 (otherwise (if litho-p (theme-surface-0 theme) (bevel-ramp-sel r)))))))
                  (if litho-p
                      (progn
                        (canvas-fill-rect c x y w h bg)
                        (when (and (> w 1) (> h 1))
                          (canvas-stroke-rect c x y w h 1 (theme-hairline theme))))
                      (paint-bevel c x y w h bg (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1))
                  (if (and (eq role :accent) (null tint))
                      (bevel-ramp-fg ar)
                      (auto-contrast-fg bg))))))
         (tx (+ x (if led 16 6)))
         (ty (+ y (max 2 (floor (- h (+ 2 generix.canvas:*ui-font-size*)) 2)))))
    (when (and led (> w 14) (> h 8))
      (let ((led-col (if (eq surf :pill)
                         fg
                         (theme-role-color theme led (if (eq surf :sunken-well) :well :chrome)))))
        (canvas-fill-disc c (+ x 8) (+ y (floor h 2)) 3 led-col)))
    (with-widget-clip (c (+ x 2) (+ y 1) (max 0 (- w 4)) (max 0 (- h 2)))
      (canvas-draw-text c text tx ty fg :font font))))

;;; ---------------------------------------------------------------------------
;;; UI-STATUS-LED — Crisp Hardware Indicator LED with Optional Label
;;; ---------------------------------------------------------------------------

(defclass ui-status-led (ui-node)
  ((state :initarg :state :initform :muted :accessor led-state)
   (shape :initarg :shape :initform :circle :accessor led-shape)
   (size :initarg :size :initform 8 :reader led-size)
   (font :initarg :font :initform :mono-small :reader led-font))
  (:default-initargs :min-w 14 :min-h 16)
  (:documentation "Hardware status LED indicator (:OK, :WARN, :ERR, :ACCENT, :MUTED, :OFF) in :CIRCLE or :SQUARE shape."))

(invalidate-setters ui-status-led nil led-state led-shape)

(defmethod ui-measure ((n ui-status-led) w h)
  (declare (ignore w h))
  (let* ((sz (max 4 (led-size n)))
         (lbl (ui-label-text n))
         (tw (if (plusp (length lbl)) (+ 6 (measure-text lbl :font (led-font n))) 0)))
    (values (max (ui-min-w n) (+ sz 6 tw))
            (max (ui-min-h n) (+ sz 6)))))

(defmethod ui-render ((n ui-status-led) c theme root)
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root))
         (w (ui-w n)) (h (ui-h n))
         (sz (max 4 (min (led-size n) (- h 4))))
         (st (led-state n))
         (surf (if *ui-well-context-p* :well :chrome))
         (col (if (eq st :off)
                  (theme-well-dim-bg theme)
                  (theme-role-color theme st surf)))
         (r (theme-chrome-ramp theme))
         (lx (+ x 3))
         (ly (+ y (floor (- h sz) 2)))
         (lbl (ui-label-text n)))
    (if (eq (led-shape n) :square)
        (progn
          (canvas-fill-rect c lx ly sz sz col)
          (canvas-stroke-rect c lx ly sz sz 1 (bevel-ramp-lo r)))
        (let ((rad (max 2 (floor sz 2))))
          (canvas-fill-disc c (+ lx rad) (+ y (floor h 2)) (1+ rad) (bevel-ramp-lo r))
          (canvas-fill-disc c (+ lx rad) (+ y (floor h 2)) rad col)))
    (when (plusp (length lbl))
      (let ((tx (+ lx sz 5))
            (ty (+ y (max 1 (floor (- h (+ 2 generix.canvas:*ui-font-size*)) 2)))))
        (with-widget-clip (c tx y (max 0 (- (+ x w) tx)) h)
          (canvas-draw-text c lbl tx ty (theme-role-color theme nil surf) :font (led-font n)))))))

;;; ---------------------------------------------------------------------------
;;; UI-WRAPPED-LABEL — Width-Cached Multi-Line Word-Wrapping Paragraph
;;; ---------------------------------------------------------------------------

(defclass ui-wrapped-label (ui-label)
  ((cached-width :initform -1 :accessor wrapped-cached-width)
   (cached-text :initform nil :accessor wrapped-cached-text)
   (cached-font :initform nil :accessor wrapped-cached-font)
   (cached-gen :initform nil :accessor wrapped-cached-gen)
   (cached-lines :initform nil :accessor wrapped-cached-lines)
   (cached-line-h :initform 18 :accessor wrapped-cached-line-h))
  (:default-initargs :min-w 56)
  (:documentation "Multi-line word-wrapping text label with width/font/theme caching and 0 B idle redraw."))

(defun %wrap-paragraph-lines (text max-w font)
  (let ((limit (max 24 max-w))
        (len (length text)))
    (if (zerop len)
        '("")
        (loop with start = 0
              while (< start len)
              for nl = (position #\Newline text :start start)
              for end = (or nl len)
              for cut = (if (= start end)
                            end
                            (loop with last = start
                                  for space = (position #\Space text :start start :end end)
                                    then (position #\Space text :start (1+ space) :end end)
                                  for seg-end = (or space end)
                                  when (> (measure-text (subseq text start seg-end) :font font) limit)
                                    return (if (= start last) seg-end last)
                                  unless space return end
                                  do (setf last space)))
              collect (subseq text start cut)
              do (setf start (if (< cut len) (1+ cut) len))))))

(defun %ensure-wrapped-lines (node width)
  (let ((text (ui-label-text node))
        (font (label-font node))
        (gen (theme-generation))
        (w (max 24 width)))
    (unless (and (= w (wrapped-cached-width node))
                 (eq text (wrapped-cached-text node))
                 (equal font (wrapped-cached-font node))
                 (eql gen (wrapped-cached-gen node)))
      (multiple-value-bind (_cw ch _asc) (generix.canvas:font-metrics :font font)
        (declare (ignore _cw _asc))
        (setf (wrapped-cached-width node) w
              (wrapped-cached-text node) text
              (wrapped-cached-font node) font
              (wrapped-cached-gen node) gen
              (wrapped-cached-line-h node) (max 14 (+ ch 3))
              (wrapped-cached-lines node) (%wrap-paragraph-lines text (- w 10) font))))
    (wrapped-cached-lines node)))

(defmethod ui-measure ((n ui-wrapped-label) w h)
  (declare (ignore h))
  (let* ((avail (if (plusp w) w (max 120 (ui-min-w n))))
         (lines (%ensure-wrapped-lines n avail))
         (lh (wrapped-cached-line-h n)))
    (values (max 56 (ui-min-w n))
            (max (ui-min-h n) (+ 6 (* lh (max 1 (length lines))))))))

(defmethod ui-render ((n ui-wrapped-label) c theme root)
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root))
         (w (ui-w n)) (h (ui-h n))
         (lines (%ensure-wrapped-lines n w))
         (lh (wrapped-cached-line-h n))
         (font (label-font n))
         (fg (theme-role-color theme (label-color-role n))))
    (with-widget-clip (c x y w h)
      (loop for line in lines
            for ly from (+ y 3) by lh
            while (< ly (+ y h))
            do (canvas-draw-text c line (+ x 5) ly fg :font font)))))

;;; ---------------------------------------------------------------------------
;;; UI-SEGMENTED-BAR — Horizontal Mutually-Exclusive Option Selector
;;; ---------------------------------------------------------------------------

(defclass ui-segmented-bar (ui-control)
  ((options :initarg :options :initform nil :accessor segmented-options)
   (on-change :initarg :on-change :initform nil :accessor segmented-on-change)
   (font :initarg :font :initform :ui :accessor segmented-font)
   (hint :initarg :hint :initform "Select option" :accessor segmented-hint))
  (:default-initargs :min-w 64)
  (:documentation "Horizontal segmented toggle bar selecting one value from OPTIONS."))

(invalidate-setters ui-segmented-bar t segmented-options segmented-font)
(invalidate-setters ui-segmented-bar nil segmented-hint)

(defmethod corner-focus-p ((node ui-segmented-bar)) t)

(defmethod ui-pointer-action ((n ui-segmented-bar) (button (eql 272)))
  (values :select (or (segmented-hint n) "Select option")))

(defmethod ui-measure ((n ui-segmented-bar) w h)
  (declare (ignore w h))
  (let* ((font (segmented-font n))
         (total (loop for opt in (segmented-options n)
                      sum (+ 14 (measure-text (%option-label opt) :font font)))))
    (values (max (ui-min-w n) total)
            (max (ui-min-h n) (ui-control-height)))))

(defun %select-segment-index (n idx)
  (let* ((opts (segmented-options n))
         (count (length opts)))
    (when (and (plusp count) (<= 0 idx) (< idx count))
      (let ((val (%option-value (nth idx opts))))
        (unless (equal val (ui-value n))
          (setf (ui-value n) val)
          (play-sound :click)
          (when (segmented-on-change n) (funcall (segmented-on-change n) n val))
          (notify-control n)
          (ui-invalidate n))
        t))))

(defmethod ui-render ((n ui-segmented-bar) c theme root)
  (let* ((opts (segmented-options n))
         (count (length opts))
         (x (ui-draw-x n root)) (y (ui-draw-y n root))
         (w (ui-w n)) (h (ui-h n))
         (font (segmented-font n))
         (cur (ui-value n))
         (used 0))
    (when (plusp count)
      (loop for opt in opts for i from 0
            for sw = (if (= i (1- count))
                         (max 1 (- w used))
                         (max 1 (floor w count)))
            for sel = (equal (%option-value opt) cur)
            do (paint-control c theme (+ x used) y sw h (%option-label opt) sel
                              :down sel :pressed sel :font font :align :center
                              :disabled (not (ui-enabled-p n)))
               (incf used sw)))))

(defmethod ui-handle-pointer ((n ui-segmented-bar) phase x y button mods)
  (declare (ignore y mods))
  (when (and (= button 272) (eq phase :press))
    (let* ((opts (segmented-options n))
           (count (length opts)))
      (when (and (plusp count) (plusp (ui-w n)))
        (let* ((rel (max 0 (- x (ui-x n))))
               (idx (min (1- count) (floor (* rel count) (ui-w n)))))
          (%select-segment-index n idx))))))

(defmethod ui-handle-key ((n ui-segmented-bar) kc ks mods state)
  (declare (ignore kc mods))
  (when (and (= state 1) (member ks '(#xff51 #xff53)) (segmented-options n))
    (let* ((opts (segmented-options n))
           (cur (or (position (ui-value n) opts :key #'%option-value :test #'equal) 0)))
      (%select-segment-index n (mod (+ cur (if (= ks #xff51) -1 1)) (length opts))))))

;;; ---------------------------------------------------------------------------
;;; UI-DECK — Headerless Index-Switched Container (0 B Active-Child Lookup)
;;; ---------------------------------------------------------------------------

(defclass ui-deck (ui-container)
  ((selected :initarg :selected-index :initform 0 :accessor ui-selected-index)
   (active-cell :initform (cons nil nil) :reader deck-active-cell))
  (:documentation "Headerless multi-page container displaying only the child at UI-SELECTED-INDEX."))

(defmethod (setf ui-selected-index) :after (value (n ui-deck))
  (declare (ignore value))
  (ui-invalidate n :layout t)
  (repair-root (ui-root-of n)))

(defmethod ui-active-children ((n ui-deck))
  (let* ((children (ui-children n))
         (count (length children)))
    (if (zerop count)
        nil
        (let* ((idx (max 0 (min (1- count) (or (ui-selected-index n) 0))))
               (child (nth idx children))
               (cell (deck-active-cell n)))
          (setf (car cell) child
                (cdr cell) nil)
          cell))))

(defmethod ui-measure ((n ui-deck) w h)
  (let ((child (first (ui-active-children n))))
    (if child (ui-measure child w h) (values (ui-min-w n) (ui-min-h n)))))

(defmethod ui-layout ((n ui-deck) x y w h)
  (dolist (child (ui-active-children n))
    (ui-layout child x y w h)))

(defmethod ui-render ((n ui-deck) c theme root)
  (dolist (child (ui-active-children n))
    (when (ui-visible-p child)
      (ui-render child c theme root))))

;;; ---------------------------------------------------------------------------
;;; UI-SECTION-CARD — Raised Motif Bevel Card with Standardized Header & Body
;;; ---------------------------------------------------------------------------

(defclass ui-section-card (ui-vstack)
  ((title :initarg :title :initform "" :accessor card-title)
   (subtitle :initarg :subtitle :initform nil :accessor card-subtitle)
   (header-actions :initarg :header-actions :initform nil :reader card-header-actions)
   (well-body-p :initarg :well-body-p :initform nil :reader card-well-body-p)
   (title-node :initform nil :accessor card-title-node)
   (subtitle-node :initform nil :accessor card-subtitle-node))
  (:default-initargs :padding 6 :gap 4)
  (:documentation "Raised bevel section card with a standardized title/subtitle/actions header and groove divider."))

(defmethod initialize-instance :after ((n ui-section-card) &key)
  (let* ((body-children (copy-list (ui-children n)))
         (title-lbl (make-instance 'ui-label :text (card-title n) :color-role :accent :weight 1 :shrink-p t))
         (sub-lbl (when (card-subtitle n)
                    (make-instance 'ui-label :text (card-subtitle n) :color-role :muted :font :mono-small)))
         (header-kids (append (list title-lbl)
                              (when sub-lbl (list sub-lbl))
                              (card-header-actions n)))
         (header (make-instance 'ui-hstack :gap 4 :padding 0 :children header-kids))
         (divider (make-instance 'ui-divider))
         (body (if (card-well-body-p n)
                   (list (make-instance 'ui-vstack :well-p t :padding 4 :gap 4 :weight 1
                                                   :children body-children))
                   body-children)))
    (setf (card-title-node n) title-lbl
          (card-subtitle-node n) sub-lbl)
    (ui-rebuild-children n (list* header divider body))))

(defmethod (setf card-title) :after (value (n ui-section-card))
  (when (card-title-node n)
    (setf (ui-label-text (card-title-node n)) (or value ""))))

(defmethod (setf card-subtitle) :after (value (n ui-section-card))
  (when (card-subtitle-node n)
    (setf (ui-label-text (card-subtitle-node n)) (or value ""))))

(defmethod ui-render :before ((n ui-section-card) c theme root)
  (let ((x (ui-draw-x n root)) (y (ui-draw-y n root))
        (w (ui-w n)) (h (ui-h n)))
    (if (litho-theme-p theme)
        (progn
          (canvas-fill-rect c x y w h (theme-surface-2 theme))
          (when (and (> w 1) (> h 1))
            (canvas-stroke-rect c x y w h 1 (theme-hairline theme)))
          (when (and (> w 4) (> h 2))
            (canvas-fill-rect c (+ x 1) (+ y 1) 2 (- h 2) (theme-signal-accent theme))))
        (let ((r (theme-chrome-ramp theme)))
          (paint-bevel c x y w h
                       (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1)))))

;;; ---------------------------------------------------------------------------
;;; UI-READOUT-STRIP — Sunken LCD/Well Horizontal Telemetry Strip
;;; ---------------------------------------------------------------------------

(defclass ui-readout-strip (ui-hstack)
  ()
  (:default-initargs :well-p t :padding 4 :gap 6 :min-h 24)
  (:documentation "Sunken well-styled horizontal readout strip propagating well contrast to child labels and LEDs."))

;;; ---------------------------------------------------------------------------
;;; UI-CYCLE-BUTTON — Click-to-Cycle Option Button with Zero-Alloc Caption Cache
;;; ---------------------------------------------------------------------------

(defclass ui-cycle-button (ui-button)
  ((options :initarg :options :initform nil :accessor cycle-options)
   (prefix :initarg :prefix :initform nil :accessor cycle-prefix)
   (on-change :initarg :on-change :initform nil :accessor cycle-on-change)
   (cached-caption :initform "" :accessor cycle-cached-caption)
   (cached-value :initform '#:unset :accessor cycle-cached-value)
   (cached-prefix :initform '#:unset :accessor cycle-cached-prefix))
  (:default-initargs :hint "Cycle option")
  (:documentation "Button cycling through OPTIONS on click (right-click cycles backwards) with cached 0 B caption."))

(invalidate-setters ui-cycle-button t cycle-options cycle-prefix)

(defmethod (setf cycle-options) :after (val (n ui-cycle-button))
  (declare (ignore val))
  (setf (cycle-cached-value n) '#:unset))

(defun %cycle-refresh-caption (n)
  (let ((val (ui-value n))
        (pfx (cycle-prefix n)))
    (unless (and (equal val (cycle-cached-value n))
                 (equal pfx (cycle-cached-prefix n)))
      (let* ((opts (cycle-options n))
             (match (or (find val opts :key #'%option-value :test #'equal)
                        (first opts)))
             (lbl (if match (%option-label match) (if (stringp val) val (princ-to-string val)))))
        (setf (cycle-cached-value n) val
              (cycle-cached-prefix n) pfx
              (cycle-cached-caption n) (if (and pfx (plusp (length pfx)))
                                           (concatenate 'string pfx lbl)
                                           lbl)))))
  (cycle-cached-caption n))

(defmethod control-label ((n ui-cycle-button))
  (%cycle-refresh-caption n))

(defun %cycle-step (n delta)
  (let* ((opts (cycle-options n))
         (count (length opts)))
    (when (plusp count)
      (let* ((cur (or (position (ui-value n) opts :key #'%option-value :test #'equal) 0))
             (next-idx (mod (+ cur delta) count))
             (next-val (%option-value (nth next-idx opts))))
        (setf (ui-value n) next-val)
        (when (cycle-on-change n) (funcall (cycle-on-change n) n next-val))
        (ui-invalidate n :layout t)))))

(defmethod activate ((n ui-cycle-button))
  (%cycle-step n 1)
  (call-next-method))

(defmethod ui-handle-pointer ((n ui-cycle-button) phase x y button mods)
  (if (and (= button 273) (eq phase :press) (zerop mods))
      (progn
        (play-sound :click)
        (%cycle-step n -1)
        (notify-control n)
        t)
      (call-next-method)))

;;; ---------------------------------------------------------------------------
;;; Compact Retained Builder DSL
;;; ---------------------------------------------------------------------------

(defun %split-dsl-args (args)
  "Split leading keyword/value pairs from trailing child widget nodes."
  (let ((keys nil)
        (rest args))
    (loop while (and (consp rest) (keywordp (car rest)) (consp (cdr rest)))
          do (push (car rest) keys)
             (push (cadr rest) keys)
             (setf rest (cddr rest)))
    (values (nreverse keys) (remove nil rest))))

(defun ui-row (&rest args)
  "Construct a horizontal UI-HSTACK from optional leading keyword initargs and child widgets."
  (multiple-value-bind (keys children) (%split-dsl-args args)
    (apply #'make-instance 'ui-hstack :children (or (getf keys :children) children) keys)))

(defun ui-col (&rest args)
  "Construct a vertical UI-VSTACK from optional leading keyword initargs and child widgets."
  (multiple-value-bind (keys children) (%split-dsl-args args)
    (apply #'make-instance 'ui-vstack :children (or (getf keys :children) children) keys)))

(defun ui-scroll (content &rest args)
  "Wrap CONTENT in a weighted UI-SCROLL-VIEW. Use :AUTO-HIDE-P T to remove both gutters when all content fits."
  (apply #'make-instance 'ui-scroll-view :children (if content (list content) nil)
         :weight (getf args :weight 1) args))

(defun ui-well (&rest args)
  "Construct a sunken well-styled UI-VSTACK (:WELL-P T) with optional leading keyword initargs and child widgets."
  (multiple-value-bind (keys children) (%split-dsl-args args)
    (apply #'make-instance 'ui-vstack :well-p t :padding (getf keys :padding 4)
           :children (or (getf keys :children) children) keys)))

(defun ui-toolbar (&rest args)
  "Construct a compact horizontal toolbar UI-HSTACK with standard padding and gap."
  (multiple-value-bind (keys children) (%split-dsl-args args)
    (apply #'make-instance 'ui-hstack :padding (getf keys :padding 4) :gap (getf keys :gap 4)
           :children (or (getf keys :children) children) keys)))

(defun ui-status-bar (&rest args)
  "Construct a sunken horizontal UI-READOUT-STRIP for window status footers."
  (multiple-value-bind (keys children) (%split-dsl-args args)
    (apply #'make-instance 'ui-readout-strip :children (or (getf keys :children) children) keys)))

(defun ui-btn (label action &rest args)
  "Construct a UI-BUTTON with LABEL, zero-arg callback ACTION, and optional initargs (:HINT, :ACTIVE-FN, :ICON, etc.)."
  (apply #'make-instance 'ui-button :label label :on-click action args))

(defun ui-lbl (text &rest args)
  "Construct a UI-LABEL with TEXT and optional initargs (:COLOR-ROLE, :FONT, :ALIGN, :WEIGHT, :SHRINK-P)."
  (apply #'make-instance 'ui-label :text text args))
