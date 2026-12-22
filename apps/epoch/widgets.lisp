;;;; Retained controls share the toolkit's focus, pointer and key activation.
(in-package #:generix.epoch)

(defclass tile (ui-button)
  ((variant :initarg :variant :reader variant)
   (glyph :initarg :glyph :reader glyph)
   (detail :initarg :detail :reader detail)
   (extra :initarg :extra :reader extra)
   (eyebrow :initarg :eyebrow :initform nil :reader eyebrow)
   (tag :initarg :tag :initform nil :reader tile-tag)
   (tag-role :initarg :tag-role :initform nil :reader tile-tag-role)
   (marked :initarg :marked :reader marked)
   (role :initarg :role :reader role)))

(defun tile (app id variant glyph title detail role action
             &key selected extra marked eyebrow tag tag-role)
  (make-instance 'tile :id id :variant variant :glyph glyph :label title
    :detail detail :extra extra :eyebrow eyebrow :tag tag :tag-role tag-role
    :role role :marked marked :latched selected
    :weight (if (eq variant :entry) 0 1)
    :tooltip (format nil "~A  ·  ~A" title detail)
    :on-click (lambda () (guarded app action))))

(defmethod ui-measure ((node tile) w h)
  (declare (ignore w h))
  (ecase (variant node)
    (:entry (values 140 62))
    (:status (values 70 68))
    (:map (values 88 134))))

(defun centered (c text x y width color font)
  (canvas-draw-text c text (+ x (max 2 (floor (- width (canvas-measure-text c text :font font)) 2)))
                    y color :font font))

(defun %pill-colors (theme role &optional (surface :well))
  "Return (VALUES fg-rgba bg-rgba border-rgba) for a compact semantic pill (0 B GC)."
  (let* ((light-p (if (eq surface :chrome) (theme-chrome-light-p theme) (theme-well-light-p theme)))
         (base (if (eq surface :chrome) (theme-chrome-base theme) (theme-well-base theme)))
         (fg (theme-semantic-fg theme (or role :muted) :surface surface))
         (bg (case role
               (:ok   (if light-p (mix-rgba base fg 0.14f0) (mix-rgba base fg 0.17f0)))
               (:warn (if light-p (mix-rgba base fg 0.15f0) (mix-rgba base fg 0.19f0)))
               (:err  (if light-p (mix-rgba base fg 0.15f0) (mix-rgba base fg 0.21f0)))
               (:kw   (if light-p (mix-rgba base fg 0.13f0) (mix-rgba base fg 0.17f0)))
               (:def  (if light-p (mix-rgba base fg 0.13f0) (mix-rgba base fg 0.17f0)))
               (:accent (if light-p (mix-rgba base fg 0.13f0) (mix-rgba base fg 0.17f0)))
               (otherwise (mix-rgba base (if light-p #x1B2028FF #xDCE4EEFF) 0.10f0))))
         (border (mix-rgba bg fg (if light-p 0.42f0 0.45f0))))
    (values fg bg border)))

(defun %status-glyph-kind (id role)
  (case id
    (:running :status-desktop)
    (:running-os :status-os)
    (otherwise (if (eq role :warn) :status-trial :status-next))))

(defmethod ui-render ((node tile) c theme root)
  (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root)) (w (ui-w node)) (h (ui-h node))
         (fg (theme-well-fg theme)) (muted (theme-semantic-fg theme :muted))
         (accent (theme-semantic-fg theme (role node)))
         (selected (ui-button-latched-p node))
         (hovered (eq node (ui-hovered-node root)))
         (active (or hovered (ui-pressed-p node)))
         (bg (theme-well-base theme))
         (light-p (theme-well-light-p theme))
         (card-bg (mix-rgba bg fg (if light-p 0.03f0 0.045f0)))
         (border-col (if (litho-theme-p theme)
                         (theme-rule-muted theme)
                         (mix-rgba bg fg (if light-p 0.18f0 0.16f0)))))
    (with-widget-clip (c x y w h)
      (ecase (variant node)
        ;; -------------------------------------------------------------------
        ;; Top 4-Card Status Strip: Desktop (per-user) & OS (machine-wide)
        ;; -------------------------------------------------------------------
        (:status
         (let* ((fill-col (if active (mix-rgba bg accent 0.14f0) bg))
                (strip-col (if (eq (role node) :warn)
                               (theme-semantic-fg theme :warn)
                               accent))
                (show-icon (>= w 168))
                (left (+ x (if show-icon 44 10)))
                (tag (tile-tag node)))
           (canvas-fill-rect c x y w h fill-col)
           ;; Crisp 2px top semantic indicator bar + subtle perimeter border
           (canvas-stroke-rect c x y w h 1 border-col)
           (canvas-fill-rect c x y w 2 strip-col)
           ;; Stronger left separator between Desktop pair (:running/:login) and OS pair (:running-os/:boot-os)
           (when (eq (ui-id node) :running-os)
             (canvas-fill-rect c x y 2 h (theme-hairline theme)))
           (when show-icon
             (draw-epoch-icon c theme (%status-glyph-kind (ui-id node) (role node))
                              (+ x 23) (+ y 36) :size 24 :surface :well :accent strip-col))
           ;; Eyebrow + optional right scope/taint tag
           (canvas-draw-text c (ui-label-text node) left (+ y 6) muted :font :mono-small)
           (when (and tag (>= w 190))
             (let* ((tw (+ 16 (canvas-measure-text c tag :font :mono-small)))
                    (tx (- (+ x w) tw 6)))
               (when (> tx (+ left (canvas-measure-text c (ui-label-text node) :font :mono-small) 6))
                 (multiple-value-bind (pfg pbg pbd)
                     (%pill-colors theme (or (tile-tag-role node) (role node)) :well)
                   (draw-aa-pill c theme tx (+ y 5) tw 16 tag pfg pbg :border-rgba pbd)))))
           ;; Generation ID (primary focus)
           (with-widget-clip (c left (+ y 20) (max 1 (- (+ x w) left 6)) 24)
             (canvas-draw-text c (detail node) left (+ y 20) fg :font '(:ui-bold . 17)))
           ;; Bottom state line with crisp status dot
           (canvas-fill-disc c (+ left 3) (+ y 52) 3 strip-col)
           (with-widget-clip (c (+ left 12) (+ y 43) (max 1 (- (+ x w) left 18)) 20)
             (canvas-draw-text c (extra node) (+ left 12) (+ y 43) strip-col :font :ui))))

        ;; -------------------------------------------------------------------
        ;; Epoch Map Architecture Node Card
        ;; -------------------------------------------------------------------
        (:map
         (let* ((fill-col (cond (active (mix-rgba card-bg accent 0.16f0))
                                (selected (mix-rgba card-bg accent 0.11f0))
                                (t card-bg)))
                (mid (+ y (floor h 2)))
                (eye (eyebrow node))
                (icon-y (- mid 14))
                (title-font (if (> w 145) '(:ui-bold . 16) :ui-bold)))
           (canvas-fill-rect c x y w h fill-col)
           ;; Crisp card border (subtle when idle, bold accent + registration corners when selected)
           (if selected
               (progn
                 (canvas-stroke-rect c x y w h 2 accent)
                 (canvas-fill-rect c x y 12 3 accent)
                 (canvas-fill-rect c (+ x w -12) y 12 3 accent)
                 (canvas-fill-rect c x (+ y h -3) 12 3 accent)
                 (canvas-fill-rect c (+ x w -12) (+ y h -3) 12 3 accent))
               (progn
                 (canvas-stroke-rect c x y w h 1 (if active accent border-col))
                 (canvas-fill-rect c (+ x 1) (+ y 1) (max 0 (- w 2)) 2 (mix-rgba card-bg accent 0.45f0))))
           ;; Top category eyebrow
           (when (and eye (> h 108))
             (centered c eye x (+ y 7) w muted :mono-small))
           ;; HiDPI-native anti-aliased vector emblem
           (draw-epoch-icon c theme (glyph node) (+ x (floor w 2)) icon-y
                            :size 48 :surface :well)
           ;; Known-good AA checkmark seal badge
           (when (marked node)
             (draw-epoch-icon c theme :check-badge
                              (+ x (floor w 2) 19) (+ icon-y 13)
                              :size 18 :surface :well))
           ;; Primary object title
           (centered c (ui-label-text node) x (+ mid 14) w fg title-font)
           ;; Crisp semantic status pill at bottom of card
           (let* ((det (detail node))
                  (text-w (canvas-measure-text c det :font :mono-small))
                  (dot-p (> (- w 16) (+ text-w 26)))
                  (pw (min (max 24 (- w 12)) (+ (if dot-p 26 18) text-w)))
                  (px (+ x (max 4 (floor (- w pw) 2))))
                  (py (+ mid 37)))
             (multiple-value-bind (pfg pbg pbd) (%pill-colors theme (role node) :well)
               (draw-aa-pill c theme px py pw 19 det pfg pbg :dot-p dot-p :border-rgba pbd)))))

        ;; -------------------------------------------------------------------
        ;; Scannable List Row Entry
        ;; -------------------------------------------------------------------
        (:entry
         (let* ((fill-col (cond (active (mix-rgba bg accent 0.15f0))
                                (selected (mix-rgba bg accent 0.10f0))
                                (t bg)))
                (badge (extra node))
                (badge-w (if badge (+ 26 (canvas-measure-text c badge :font :mono-small)) 0))
                (show-icon (> w 260))
                (start (if show-icon 64 14)))
           (canvas-fill-rect c x y w h fill-col)
           (when selected
             (canvas-stroke-rect c x y w h 1 accent)
             (canvas-fill-rect c x y 3 h accent))
           (when show-icon
             (draw-epoch-icon c theme (glyph node) (+ x 32) (+ y (floor h 2))
                              :size 38 :surface :well)
             (when (marked node)
               (draw-epoch-icon c theme :check-badge (+ x 46) (+ y (floor h 2) 11)
                                :size 15 :surface :well)))
           (with-widget-clip (c (+ x start) y (max 1 (- w badge-w start 14)) 32)
             (canvas-draw-text c (ui-label-text node) (+ x start) (+ y 10) fg :font :ui-bold))
           (when badge
             (let ((bx (- (+ x w) badge-w 10))
                   (by (+ y 10)))
               (multiple-value-bind (pfg pbg pbd) (%pill-colors theme (role node) :well)
                 (draw-aa-pill c theme bx by badge-w 20 badge pfg pbg :dot-p t :border-rgba pbd))))
           (with-widget-clip (c (+ x start) (+ y 32) (max 1 (- w start 12)) 24)
             (canvas-draw-text c (detail node) (+ x start) (+ y 35) muted :font :mono-small))
           (canvas-fill-rect c x (+ y h -1) w 1 (mix-rgba bg fg (if light-p 0.16f0 0.14f0))))))
      (when (eq node (ui-focused-node root))
        (draw-reticle c (+ x 2) (+ y 2) (- w 4) (- h 4) fg)))))

;;; ---------------------------------------------------------------------------
;;; Crisp AA Vector Flow Connector Arrow
;;; ---------------------------------------------------------------------------

(defclass link-arrow (ui-node) ((reverse :initarg :reverse :reader arrow-reversed-p)))
(defmethod ui-measure ((arrow link-arrow) w h)
  (declare (ignore w h)) (values 64 42))

(defmethod ui-render ((arrow link-arrow) c theme root)
  (let* ((x (+ 3 (ui-draw-x arrow root))) (w (max 16 (- (ui-w arrow) 6)))
         (y (+ (ui-draw-y arrow root) (floor (ui-h arrow) 2) -10))
         (fg (theme-semantic-fg theme :muted))
         (bg (theme-well-base theme))
         (label (ui-label-text arrow))
         (rev (arrow-reversed-p arrow)))
    (when (plusp (length label))
      (let* ((pw (min (+ w 4) (+ 16 (canvas-measure-text c label :font :mono-small))))
             (px (+ x (floor (- w pw) 2))))
        (draw-aa-pill c theme px (- y 25) pw 17 label fg (mix-rgba bg fg 0.10f0)
                      :border-rgba (mix-rgba bg fg 0.25f0)))
      ;; Shaft (dashed for fork, solid 2px for pull/parent/save/clone)
      (if (equal label "fork")
          (let ((sx (if rev (+ x 8) x))
                (ex (if rev (+ x w) (+ x w -8))))
            (loop for dot from sx below ex by 8
                  do (canvas-fill-rect c dot y (min 4 (- ex dot)) 2 fg)))
          (let ((sx (if rev (+ x 7) x))
                (ex (if rev (+ x w) (+ x w -7))))
            (canvas-fill-rect c sx y (max 1 (- ex sx)) 2 fg)))
      ;; Razor-sharp HiDPI AA filled arrowhead
      (draw-epoch-icon c theme (if rev :arrow-left :arrow-right)
                       (if rev (+ x 5) (+ x w -5)) (+ y 1)
                       :size 12 :surface :well :accent fg))))

(defun arrow (text &optional reverse)
  (make-instance 'link-arrow :label text :reverse reverse))

;;; ---------------------------------------------------------------------------
;;; Desktop <-> OS Relationship Bridge Strip (:os-link)
;;; ---------------------------------------------------------------------------

(defclass link-bridge (ui-button)
  ((status-role :initarg :status-role :initform :muted :reader bridge-role)
   (sublabel :initarg :sublabel :initform nil :reader bridge-sublabel)))

(defmethod ui-measure ((node link-bridge) w h)
  (declare (ignore w h))
  (values 140 30))

(defmethod ui-render ((node link-bridge) c theme root)
  (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root))
         (w (ui-w node)) (h (ui-h node))
         (bg (theme-well-base theme))
         (fg (theme-well-fg theme))
         (muted (theme-semantic-fg theme :muted))
         (accent (theme-semantic-fg theme (bridge-role node)))
         (selected (ui-button-latched-p node))
         (active (or (eq node (ui-hovered-node root)) (ui-pressed-p node)))
         (fill (cond (active (mix-rgba bg accent 0.16f0))
                     (selected (mix-rgba bg accent 0.12f0))
                     (t (mix-rgba bg fg 0.05f0))))
         (border (if (or selected active) accent (mix-rgba bg fg 0.20f0)))
         (mid-x (+ x (floor w 2)))
         (mid-y (+ y (floor h 2))))
    (with-widget-clip (c x y w h)
      (canvas-fill-rect c x y w h fill)
      (canvas-stroke-rect c x y w h 1 border)
      ;; Subtle 3px left semantic rail
      (canvas-fill-rect c x y 3 h accent)
      ;; Subtle vertical bridge connection ticks at horizontal center
      (canvas-fill-rect c mid-x y 1 4 accent)
      (canvas-fill-rect c mid-x (+ y h -4) 1 4 accent)
      ;; Status LED dot + primary link label
      (canvas-fill-disc c (+ x 14) mid-y 3 accent)
      (let* ((lbl (ui-label-text node))
             (sub (bridge-sublabel node))
             (sub-w (if (and sub (> w 380)) (+ 18 (canvas-measure-text c sub :font :mono-small)) 0)))
        (with-widget-clip (c (+ x 24) y (max 1 (- w sub-w 30)) h)
          (canvas-draw-text c lbl (+ x 24) (+ y 7)
                            (if (eq (bridge-role node) :muted) fg accent) :font :ui-bold))
        (when (plusp sub-w)
          (canvas-draw-text c sub (- (+ x w) sub-w -4) (+ y 8) muted :font :mono-small)))
      (when (eq node (ui-focused-node root))
        (draw-reticle c (+ x 2) (+ y 2) (- w 4) (- h 4) fg)))))

;;; ---------------------------------------------------------------------------
;;; High-Visibility Semantic Trial Alert Banner (:trial-banner / :os-banner)
;;; ---------------------------------------------------------------------------

(defclass alert-banner (ui-button)
  ((role :initarg :role :initform :warn :reader banner-role)))

(defmethod ui-measure ((node alert-banner) w h)
  (declare (ignore w h))
  (values 140 34))

(defmethod ui-render ((node alert-banner) c theme root)
  (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root))
         (w (ui-w node)) (h (ui-h node))
         (bg (theme-well-base theme))
         (fg (theme-well-fg theme))
         (accent (theme-semantic-fg theme (banner-role node)))
         (active (or (eq node (ui-hovered-node root)) (ui-pressed-p node)))
         (fill (mix-rgba bg accent (if active 0.24f0 0.16f0)))
         (cue "Inspect →")
         (cue-w (+ 16 (canvas-measure-text c cue :font :mono-small))))
    (with-widget-clip (c x y w h)
      (canvas-fill-rect c x y w h fill)
      (canvas-stroke-rect c x y w h 1 accent)
      (canvas-fill-rect c x y 4 h accent)
      (draw-epoch-icon c theme :status-trial (+ x 20) (+ y (floor h 2))
                       :size 18 :surface :well :accent accent)
      (with-widget-clip (c (+ x 34) y (max 1 (- w cue-w 40)) h)
        (canvas-draw-text c (ui-label-text node) (+ x 34) (+ y 9) fg :font :ui-bold))
      (when (> w 240)
        (canvas-draw-text c cue (- (+ x w) cue-w) (+ y 10) accent :font :mono-small))
      (when (eq node (ui-focused-node root))
        (draw-reticle c (+ x 2) (+ y 2) (- w 4) (- h 4) fg)))))

;;; ---------------------------------------------------------------------------
;;; Standard Epoch Controls & Layout Helpers
;;; ---------------------------------------------------------------------------

(defun action (app id text fn &key primary selected hint (enabled t) (weight 0))
  (ui-btn text (lambda () (when enabled (guarded app fn)))
          :id id :weight weight :min-h (if primary 34 29)
          :font (if primary '(:ui-bold . 15) '(:ui . 14))
          :hint hint :tooltip hint :primary primary :latched selected
          :enabled-p enabled :align :center))

(defun paragraph (text &optional role (font :ui))
  (make-instance 'ui-wrapped-label :text text :font (if (eq font :ui) '(:ui . 14) font)
                 :color-role role :tooltip text))

(defun heading (text)
  (ui-lbl text :font :mono-bold :color-role :accent :shrink-p t))

(defun lane-heading (title &optional scope-hint right-widget)
  "Render a crisp section lane header with optional plain-language scope hint or action."
  (ui-row :padding 0 :gap 6 :align :center
    (ui-lbl title :font :mono-bold :color-role :accent :weight (if (or scope-hint right-widget) 0 1))
    (when scope-hint
      (ui-lbl scope-hint :font :mono-small :color-role :muted :align :right :shrink-p t :weight 1))
    right-widget))

(defun datum (key value &optional role)
  (let ((text (if (null value) "—" (format nil "~A" value))))
    (ui-row :padding 0 :gap 4
      (ui-lbl key :font :ui :color-role :muted :min-w 96 :shrink-p t :tooltip key)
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

(defun entry (app kind id symbol title detail badge role &optional action marked)
  (tile app kind :entry symbol title detail role
        (or action (lambda () (select-object app kind id)))
        :selected (selected-p app kind id) :extra badge :marked marked))

(defclass inspector-heading (ui-node)
  ((kind :initarg :kind :reader glyph)
   (caption :initarg :caption :reader caption)
   (badge :initarg :badge :initform nil :reader heading-badge)
   (badge-role :initarg :badge-role :initform :ok :reader heading-badge-role)))

(defun object-heading (kind caption title &key badge (badge-role :ok))
  (make-instance 'inspector-heading :kind kind :label title :caption caption
                 :badge badge :badge-role badge-role :tooltip title))

(defmethod ui-measure ((n inspector-heading) w h)
  (declare (ignore w h))
  (values 120 60))

(defmethod ui-render ((n inspector-heading) c theme root)
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root))
         (w (ui-w n)) (h (ui-h n))
         (ink (bevel-ramp-fg (theme-chrome-ramp theme)))
         (muted (theme-chrome-muted-fg theme))
         (rule (theme-rule-muted theme))
         (badge (heading-badge n)))
    (with-widget-clip (c x y w h)
      ;; Surface-aware HiDPI vector emblem rendered specifically for :chrome!
      (draw-epoch-icon c theme (glyph n) (+ x 26) (+ y 27) :size 46 :surface :chrome)
      (canvas-draw-text c (caption n) (+ x 60) (+ y 5) muted :font :mono-bold)
      (when (and badge (> w 200))
        (let* ((bw (+ 24 (canvas-measure-text c badge :font :mono-small)))
               (bx (- (+ x w) bw 2)))
          (when (> bx (+ x 60 (canvas-measure-text c (caption n) :font :mono-bold) 8))
            (multiple-value-bind (pfg pbg pbd) (%pill-colors theme (heading-badge-role n) :chrome)
              (draw-aa-pill c theme bx (+ y 3) bw 18 badge pfg pbg :dot-p t :border-rgba pbd)))))
      (with-widget-clip (c (+ x 60) (+ y 20) (max 1 (- w 62)) 32)
        (canvas-draw-text c (ui-label-text n) (+ x 60) (+ y 21) ink :font '(:ui-bold . 21)))
      ;; Crisp bottom structural rule separating header from details
      (canvas-fill-rect c x (+ y h -1) w 1 rule))))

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
  (let* ((count (length (ui-children n)))
         (cols (if (< width (threshold n)) (max 1 (ceiling count 2)) (max 1 count)))
         (rows (max 1 (ceiling count cols))))
    (values 0 (+ (* (1- rows) 3) (* rows (row-height n))))))
(defmethod ui-layout ((n tile-grid) x y w h)
  (declare (ignore h))
  (let* ((count (length (ui-children n)))
         (cols (if (< w (threshold n)) (max 1 (ceiling count 2)) (max 1 count))))
    (loop for child in (ui-children n) for i from 0 for col = (mod i cols)
          for begin = (floor (* col (+ w 3)) cols)
          for end = (floor (* (1+ col) (+ w 3)) cols)
          do (ui-layout child (+ x begin) (+ y (* (floor i cols) (+ 3 (row-height n))))
                        (max 0 (- end begin 3)) (row-height n)))))

(defclass package-search (ui-text-input) ())

(defmethod ui-render :after ((input package-search) c theme root)
  (when (and (zerop (length (ui-value input))) (not (eq input (ui-focused-node root))))
    (let ((x (ui-draw-x input root)) (y (ui-draw-y input root)))
      (with-widget-clip (c (+ x 5) y (max 0 (- (ui-w input) 10)) (ui-h input))
        (canvas-draw-text c (if (> (ui-w input) 205) "App, version or description" "Search")
                          (+ x 6) (+ y (floor (- (ui-h input) 13) 2))
                          (theme-semantic-fg theme :muted) :font :mono-small)))))

(defclass package-viewport (ui-scroll-view)
  ((position :initarg :position :reader package-position)))

(defmethod ui-layout :before ((view package-viewport) x y w h)
  (declare (ignore x y w))
  ;; The compact layout stacks the inspector below a much shorter tree.
  ;; Reveal the selected item on layout, leaving wheel scrolling independent.
  (when (package-position view)
    (let* ((rh (table-row-height (first (ui-children view))))
           (top (* rh (package-position view)))
           (height (max rh (- h 14)))
           (offset (ui-scroll-y view)))
      (cond ((< top offset) (setf (ui-scroll-y view) top))
            ((> (+ top rh) (+ offset height))
             (setf (ui-scroll-y view) (- (+ top rh) height)))))))

(defun draw-package-summary (c text x y w color)
  ;; Draw a measured prefix without allocating a substring on each paint.
  (if (<= (canvas-measure-text c text :font :mono-small) w)
      (canvas-draw-text c text x y color :font :mono-small)
      (let ((lo 0) (hi (length text))
            (limit (- w (canvas-measure-text c "..." :font :mono-small))))
        (loop while (> (- hi lo) 1) for mid = (floor (+ lo hi) 2)
              do (if (<= (canvas-measure-text c text :end mid :font :mono-small) limit)
                     (setf lo mid) (setf hi mid)))
        (let ((width (canvas-draw-text c text x y color :end lo :font :mono-small)))
          (canvas-draw-text c "..." (+ x width) y color :font :mono-small)))))

(defun paint-package-row (c theme x y w h item selected)
  ;; The table owns hover, hit testing, and its recycled row pool. Keep the
  ;; tree gutter and the right-hand status visible even with long descriptions.
  (let* ((child (pkg-item-version item))
         (mid (+ y (floor h 2)))
         (base (theme-well-base theme))
         (fg (theme-well-fg theme))
         (muted (theme-semantic-fg theme :muted))
         (accent (theme-semantic-fg theme :accent))
         (left (+ x (if child 75 53)))
         (badge (pkg-item-badge item))
         (bw (min (floor w 2) (+ 22 (canvas-measure-text c badge :font :mono-small))))
         (bx (- (+ x w) bw 9)))
    (when selected
      (canvas-fill-rect c x y w h (mix-rgba base accent 0.12f0))
      (canvas-fill-rect c x y 3 h accent)
      (canvas-stroke-rect c x y w h 1 accent))
    (if child
        (progn
          (canvas-fill-rect c (+ x 35) y 1 h (theme-hairline theme))
          (canvas-fill-rect c (+ x 35) mid 12 1 (theme-hairline theme))
          (canvas-fill-disc c (+ x 55) mid 3 (theme-semantic-fg theme (pkg-item-role item))))
        (progn
          (when (pkg-item-children item)
            (canvas-draw-triangle c (+ x 13) mid 4 (if (pkg-item-open-p item) :down :right) accent))
          (draw-epoch-icon c theme (if (pkg-item-local item) :package :package-remote)
                           (+ x 35) mid :size 27 :surface :well)))
    (with-widget-clip (c left y (max 0 (- bx left 9)) h)
      (let ((width (canvas-draw-text c (pkg-item-title item) left (- mid 17) fg :font :ui-bold)))
        (when (and (not child) (> (- bx left width) 95))
          (canvas-draw-text c (pkg-item-count-label item) (+ left width 12) (- mid 16)
                            muted :font :mono-small)))
      (draw-package-summary c (pkg-item-detail item) left (+ mid 2) (- bx left 9) muted))
    (multiple-value-bind (ink bg border) (%pill-colors theme (pkg-item-role item))
      (draw-aa-pill c theme bx (- mid 10) bw 20 badge ink bg :dot-p t :border-rgba border))
    t))
