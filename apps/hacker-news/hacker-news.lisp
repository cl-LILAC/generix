;;;; Generix Hacker News — Native Motif/CDE × Genera split-pane desktop reader.
;;;;
;;;; Features:
;;;;   - Feed tabs (Top, Best, New, Ask, Show, Saved) + live Algolia search (/)
;;;;   - Live Lisp filter/boost predicates (*HN-MUTE-DOMAINS*, *HN-BOOST-PREDICATES*)
;;;;   - Ranked 2-line story list with orange score badges, boost pills, ★ saved,
;;;;     read dimming, and +N new comment deltas. Toggle with s for full-width reading.
;;;;   - Foldable nested comment tree with color-coded depth bars, [OP] badges,
;;;;     collapsed child counts [+N], and tinted code blocks
;;;;   - Default browser (o / O), SilverBullet Notes clipping (c), present-to-agent (a),
;;;;     Object Inspector (i), and strictly 0 B steady-state / idle allocations.

(in-package #:generix.hacker-news)

;;; ---------------------------------------------------------------------------
;;; 1. Visual Constants & Theme-Adaptive Palette Helpers (0 B at render time)
;;; ---------------------------------------------------------------------------

(defconstant +hn-orange-bg+       #xD45B1AFF)
(defconstant +hn-orange-fg+       #xFFF8F0FF)
(defconstant +hn-gold-fg+         #xF5C542FF)
(defconstant +hn-gold-light-fg+   #x9E6B00FF)
(defconstant +hn-op-bg+           #xB84A12FF)
(defconstant +hn-op-fg+           #xFFF8F0FF)

(defparameter +depth-bar-dark+
  #(#xE06C28FF #x6EC8E8FF #x95D68DFF #xE6B86AFF #xD492E8FF #x8AA8F2FF))

(defparameter +depth-bar-light+
  #(#xB84B10FF #x0E6B8AFF #x1E7538FF #x9E6700FF #x7A3299FF #x264BB5FF))

(defun %depth-bar-color (theme depth)
  (let ((pal (if (theme-well-light-p theme) +depth-bar-light+ +depth-bar-dark+)))
    (svref pal (mod (max 0 depth) (length pal)))))

(defun %boost-pill-colors (theme tag)
  "Return (VALUES BG-RGBA FG-RGBA) for a boost badge TAG without allocating."
  (let ((light (theme-well-light-p theme)))
    (cond
      ((and (stringp tag) (string-equal tag "LISP"))
       (if light (values #xD4EEF7FF #x09526BFF) (values #x1B4354FF #x8CE6FFFF)))
      ((and (stringp tag) (string-equal tag "SYS"))
       (if light (values #xF5E6C8FF #x7A4B00FF) (values #x453314FF #xFFD27DFF)))
      ((and (stringp tag) (string-equal tag "SHOW"))
       (if light (values #xD4F0DEFF #x145E2BFF) (values #x1A3D28FF #x9BF0B4FF)))
      (t
       (if light (values #xE4DCF7FF #x4C248FFF) (values #x33244DFF #xD5B8FFFF))))))

(defun %splice-object-to-repl (obj)
  "Insert the numeric item ID in Workbench without assuming a global backend."
  (let* ((id (typecase obj (hn-story (story-id obj)) (hn-comment (comment-id obj))))
         (pkg (find-package :generix.workbench))
         (open-sym (and pkg (find-symbol "OPEN-WORKBENCH-SHELL" pkg))))
    (when (and (typep id '(integer 1 *)) open-sym (find-command open-sym))
      (let ((w (ignore-errors (invoke-command open-sym nil))))
        (when w
          (let* ((wapp (win:native-window-app w))
                 (shell-fn (find-symbol "SHELL-MODEL" pkg))
                 (model (and shell-fn (fboundp shell-fn) (funcall shell-fn wapp)))
                 (field (and model (generix.shell::shell-field model))))
            (when field
              (ui-text-insert field (format nil "~D" id))
              (setf (generix.shell:shell-app-input-buffer model) (ui-value field))
              (ui-focus (ui-app-root wapp) field)
              w)))))))

(defun %inspect-hn-object (obj)
  (when (and obj session:*active-session*)
    (when (find-command 'open-inspector)
      (ignore-errors (invoke-command 'open-inspector nil)))
    (when (find-command 'inspect-anything)
      (ignore-errors (invoke-command 'inspect-anything obj)))
    obj))

;;; ---------------------------------------------------------------------------
;;; 2. Zero-Allocation Ranked Story List Widget (HN-STORY-LIST)
;;; ---------------------------------------------------------------------------

(defconstant +story-row-h+ 54)

(defstruct (hn-story-row (:conc-name srow-))
  story
  (rank-str "" :type string)
  (score-str "" :type string)
  (score-w 30 :type fixnum)
  (boost-str nil)
  (boost-w 0 :type fixnum)
  (title-str "" :type string)
  (domain-str "" :type string)
  (domain-w 0 :type fixnum)
  (meta-str "" :type string)
  (meta-w 0 :type fixnum)
  (delta-str nil)
  (delta-w 0 :type fixnum)
  (saved-p nil)
  (read-p nil))

(defclass hn-story-list (ui-node)
  ((rows :initform #() :accessor s-list-rows)
   (selected-index :initform 0 :accessor s-list-selected-index)
   (hovered-index :initform -1 :accessor s-list-hovered-index)
   (last-click-idx :initform -1 :accessor s-list-last-click-idx)
   (last-click-ms :initform 0 :accessor s-list-last-click-ms)
   (on-select :initarg :on-select :initform nil :accessor s-list-on-select)
   (on-activate :initarg :on-activate :initform nil :accessor s-list-on-activate))
  (:default-initargs :focusable-p t :min-w 260 :min-h 120)
  (:documentation "Two-line ranked Hacker News story list with 0 B steady-state rendering."))

(defun %now-ms ()
  (values (floor (get-internal-real-time)
                 (load-time-value (max 1 (floor internal-time-units-per-second 1000))))))

(defun hn-story-list-selected (widget)
  (let ((rows (s-list-rows widget))
        (idx (s-list-selected-index widget)))
    (when (and (<= 0 idx) (< idx (length rows)))
      (srow-story (svref rows idx)))))

(defun hn-story-list-rebuild-cache (widget stories &key (keep-story-id nil))
  "Pre-compute all row strings and badge widths for STORIES so UI-RENDER allocates 0 B."
  (let* ((now (hn-now-unix))
         (n (length stories))
         (vec (make-array n))
         (new-sel 0))
    (loop for s in stories for i from 0 do
      (when (and keep-story-id (eql (story-id s) keep-story-id))
        (setf new-sel i))
      (let* ((rank-str (format nil "~2,'0D" (1+ i)))
             (score-str (format nil "~D" (story-score s)))
             (score-w (max 34 (+ 10 (measure-text score-str :font :mono-bold))))
             (btag (story-boost-tag s))
             (boost-str (when btag (format nil "[~A]" btag)))
             (boost-w (if boost-str (+ 8 (measure-text boost-str :font :mono-small)) 0))
             (dom (story-domain s))
             (dom-str (if (plusp (length dom)) (format nil "(~A)" dom) ""))
             (dom-w (if (plusp (length dom-str)) (measure-text dom-str :font :mono-small) 0))
             (age (hn-format-age (story-time s) now))
             (meta-str (format nil "by ~A  •  ~A  •  ~D comments"
                               (story-by s) (if (plusp (length age)) age "now")
                               (story-descendants s)))
             (meta-w (measure-text meta-str :font :mono-small))
             (delta (story-new-comments-delta s))
             (delta-str (when (plusp delta) (format nil "+~D new" delta)))
             (delta-w (if delta-str (+ 10 (measure-text delta-str :font :mono-small)) 0)))
        (setf (svref vec i)
              (make-hn-story-row
               :story s
               :rank-str rank-str
               :score-str score-str
               :score-w score-w
               :boost-str boost-str
               :boost-w boost-w
               :title-str (story-title s)
               :domain-str dom-str
               :domain-w dom-w
               :meta-str meta-str
               :meta-w meta-w
               :delta-str delta-str
               :delta-w delta-w
               :saved-p (not (null (story-saved-p s)))
               :read-p (not (null (story-read-p s)))))))
    (setf (s-list-rows widget) vec
          (s-list-selected-index widget)
          (if (zerop n) -1 (max 0 (min new-sel (1- n)))))
    (ui-invalidate widget :layout t)))

(defun hn-story-list-select-index (widget idx &key notify)
  (let* ((rows (s-list-rows widget))
         (n (length rows)))
    (when (plusp n)
      (let ((clamped (max 0 (min idx (1- n)))))
        (setf (s-list-selected-index widget) clamped)
        (ui-invalidate widget)
        (when (and notify (s-list-on-select widget))
          (funcall (s-list-on-select widget) (srow-story (svref rows clamped))))
        clamped))))

(defmethod ui-measure ((w hn-story-list) width height)
  (declare (ignore height))
  (let ((n (length (s-list-rows w))))
    (values (max (ui-min-w w) width)
            (max (ui-min-h w) (max 60 (* n +story-row-h+))))))

(defmethod ui-render ((w hn-story-list) c theme root)
  ;; Strictly zero allocations: reads only pre-cached strings and widths from s-list-rows.
  (let* ((x (ui-draw-x w root))
         (y (ui-draw-y w root))
         (ww (ui-w w))
         (wh (ui-h w))
         (rows (s-list-rows w))
         (count (length rows))
         (sel (s-list-selected-index w))
         (hov (s-list-hovered-index w))
         (focused (eq w (ui-focused-node root)))
         (well-bg (theme-well-base theme))
         (cur-bg (theme-cur-line-bg theme))
         (dim-bg (theme-well-dim-bg theme))
         (fg-unread (theme-well-fg theme))
         (fg-read (theme-muted-fg theme))
         (kw-fg (theme-syn-kw theme))
         (ok-bg (theme-ok-bg theme))
         (ok-fg (theme-ok-fg theme))
         (hair (theme-hairline theme))
         (gold (if (theme-well-light-p theme) +hn-gold-light-fg+ +hn-gold-fg+))
         (accent (if focused +hn-orange-bg+ (theme-active-base theme))))
    (canvas-fill-rect c x y ww wh well-bg)
    (when (zerop count)
      (canvas-draw-text c "No stories match the current feed/filter."
                        (+ x 14) (+ y 18) fg-read :font :ui)
      (return-from ui-render nil))
    (dotimes (i count)
      (let* ((row (svref rows i))
             (ry (+ y (* i +story-row-h+))))
        (when (and (< ry (+ y wh)) (> (+ ry +story-row-h+) y))
          (cond
            ((= i sel)
             (canvas-fill-rect c x ry ww +story-row-h+ cur-bg)
             (canvas-fill-rect c x ry 3 +story-row-h+ accent))
            ((= i hov)
             (canvas-fill-rect c x ry ww +story-row-h+ dim-bg)))
          ;; Line 1: Rank, orange score pill, optional boost pill, optional ★, title
          (let ((cx (+ x 8))
                (ly1 (+ ry 7)))
            (canvas-draw-text c (srow-rank-str row) cx (+ ly1 2) fg-read :font :mono-small)
            (incf cx 22)
            ;; Score badge
            (let ((sw (srow-score-w row)))
              (canvas-fill-rect c cx (- ly1 1) sw 18 +hn-orange-bg+)
              (canvas-draw-text c (srow-score-str row) (+ cx 5) (+ ly1 1) +hn-orange-fg+ :font :mono-bold)
              (incf cx (+ sw 6)))
            ;; Boost pill
            (when (srow-boost-str row)
              (let ((bw (srow-boost-w row)))
                (multiple-value-bind (bbg bfg) (%boost-pill-colors theme (story-boost-tag (srow-story row)))
                  (canvas-fill-rect c cx (- ly1 1) bw 18 bbg)
                  (canvas-draw-text c (srow-boost-str row) (+ cx 4) (+ ly1 2) bfg :font :mono-small))
                (incf cx (+ bw 6))))
            ;; Saved star
            (when (srow-saved-p row)
              (canvas-draw-text c "★" cx ly1 gold :font :ui-bold)
              (incf cx 15))
            ;; Story title (clipped to remaining row width)
            (let ((rem-w (max 0 (- (+ x ww -8) cx))))
              (when (plusp rem-w)
                (with-widget-clip (c cx (- ly1 2) rem-w 22)
                  (canvas-draw-text c (srow-title-str row) cx ly1
                                    (if (srow-read-p row) fg-read fg-unread)
                                    :font (if (srow-read-p row) :ui :ui-bold))))))
          ;; Line 2: Domain, author/age/comments meta, +N new badge
          (let ((cx (+ x 30))
                (ly2 (+ ry 30)))
            (with-widget-clip (c cx (- ly2 1) (max 0 (- ww 38)) 20)
              (when (plusp (srow-domain-w row))
                (canvas-draw-text c (srow-domain-str row) cx (+ ly2 1) kw-fg :font :mono-small)
                (incf cx (+ (srow-domain-w row) 8)))
              (canvas-draw-text c (srow-meta-str row) cx (+ ly2 1) fg-read :font :mono-small)
              (incf cx (+ (srow-meta-w row) 8))
              (when (srow-delta-str row)
                (let ((dw (srow-delta-w row)))
                  (canvas-fill-rect c cx (- ly2 1) dw 16 ok-bg)
                  (canvas-draw-text c (srow-delta-str row) (+ cx 5) (+ ly2 1) ok-fg :font :mono-small)))))
          ;; Subtle 1px row divider
          (canvas-fill-rect c (+ x 6) (+ ry +story-row-h+ -1) (max 0 (- ww 12)) 1 hair))))))

(defmethod ui-pointer-action ((w hn-story-list) (button (eql 272)))
  (values :select "Select story (double-click to open)"))
(defmethod ui-pointer-action ((w hn-story-list) (button (eql 274)))
  (values :splice "Splice story ID into Workbench REPL"))
(defmethod ui-pointer-action ((w hn-story-list) (button (eql 273)))
  (values :inspect "Inspect HN-STORY presentation"))

(defmethod ui-handle-pointer ((w hn-story-list) phase x y button mods)
  (declare (ignore x mods))
  (let* ((rows (s-list-rows w))
         (n (length rows))
         (idx (if (plusp n) (floor (- y (ui-y w)) +story-row-h+) -1))
         (valid (and (<= 0 idx) (< idx n))))
    (case phase
      (:motion
       (let ((next (if valid idx -1)))
         (unless (= next (s-list-hovered-index w))
           (setf (s-list-hovered-index w) next)
           (ui-invalidate w)))
       t)
      (:press
       (when valid
         (let ((story (srow-story (svref rows idx))))
           (cond
             ((= button 272)
              (let ((now (%now-ms))
                    (same (= idx (s-list-last-click-idx w))))
                (hn-story-list-select-index w idx :notify t)
                (if (and same (< (- now (s-list-last-click-ms w)) 420))
                    (progn
                      (setf (s-list-last-click-idx w) -1)
                      (when (s-list-on-activate w)
                        (funcall (s-list-on-activate w) story)))
                    (setf (s-list-last-click-idx w) idx
                          (s-list-last-click-ms w) now)))
              t)
             ((= button 274)
              (%splice-object-to-repl story)
              t)
             ((= button 273)
              (%inspect-hn-object story)
              t))))))))

;;; ---------------------------------------------------------------------------
;;; 3. Zero-Allocation Foldable Comment Tree Widget (HN-COMMENT-TREE)
;;; ---------------------------------------------------------------------------

(defstruct (hn-comment-block (:conc-name cblk-))
  comment
  (depth 0 :type fixnum)
  (fold-str "[v]" :type string)
  (fold-w 24 :type fixnum)
  (author-str "" :type string)
  (author-w 40 :type fixnum)
  (op-p nil)
  (age-str "" :type string)
  (age-w 0 :type fixnum)
  (hidden-str nil)
  (hidden-w 0 :type fixnum)
  (lines #() :type simple-vector)
  (code-flags #() :type simple-vector)
  (y-offset 0 :type fixnum)
  (height 28 :type fixnum))

(defclass hn-comment-tree (ui-node)
  ((story-text :initform "" :accessor ctree-story-text)
   (self-lines :initform #() :accessor ctree-self-lines)
   (self-height :initform 0 :accessor ctree-self-height)
   (all-comments :initform nil :accessor ctree-all-comments)
   (blocks :initform #() :accessor ctree-blocks)
   (selected-index :initform 0 :accessor ctree-selected-index)
   (cached-width :initform -1 :accessor ctree-cached-width)
   (cached-gen :initform nil :accessor ctree-cached-gen)
   (line-h :initform 18 :accessor ctree-line-h)
   (total-h :initform 120 :accessor ctree-total-h)
   (on-select :initarg :on-select :initform nil :accessor ctree-on-select))
  (:default-initargs :focusable-p t :min-w 280 :min-h 120)
  (:documentation "Foldable nested Hacker News comment tree with color-coded depth bars and 0 B steady-state rendering."))

(defun hn-visible-comments (comments)
  "Return a list of (COMMENT . HIDDEN-DESCENDANT-COUNT) for every visible comment in COMMENTS."
  (let ((vec (coerce comments 'simple-vector))
        (n (length comments))
        (result nil)
        (i 0))
    (loop while (< i n) do
      (let* ((c (svref vec i))
             (d (comment-depth c)))
        (if (comment-collapsed-p c)
            (let ((hidden 0)
                  (j (1+ i)))
              (loop while (and (< j n) (> (comment-depth (svref vec j)) d))
                    do (incf hidden) (incf j))
              (push (cons c hidden) result)
              (setf i j))
            (progn
              (push (cons c 0) result)
              (incf i)))))
    (nreverse result)))

(defun %wrap-line-to-width (line max-w font)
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

(defun %wrap-comment-body (text max-w)
  "Wrap TEXT into (VALUES LINES-VECTOR CODE-FLAGS-VECTOR)."
  (if (or (null text) (zerop (length text)))
      (values #() #())
      (let ((lines nil)
            (flags nil))
        (dolist (raw-line (uiop:split-string text :separator '(#\Newline)))
          (let ((code-p (and (>= (length raw-line) 4)
                             (string= "    " raw-line :end2 4))))
            (if code-p
                (let ((trimmed (subseq raw-line 4)))
                  (dolist (wl (%wrap-line-to-width trimmed (max 60 (- max-w 12)) :mono-small))
                    (push wl lines)
                    (push t flags)))
                (dolist (wl (%wrap-line-to-width raw-line max-w :ui))
                  (push wl lines)
                  (push nil flags)))))
        (values (coerce (nreverse lines) 'simple-vector)
                (coerce (nreverse flags) 'simple-vector)))))

(defun hn-comment-tree-selected (widget)
  (let ((blocks (ctree-blocks widget))
        (idx (ctree-selected-index widget)))
    (when (and (<= 0 idx) (< idx (length blocks)))
      (cblk-comment (svref blocks idx)))))

(defun hn-comment-tree-rebuild (widget &key (width (max 320 (ui-w widget))) keep-comment-id)
  "Recompute visible comment blocks, wrapped text vectors, and vertical layout geometry."
  (let* ((w (max 240 width))
         (gen (theme-generation))
         (line-h (multiple-value-bind (_cw ch _asc) (font-metrics :font :ui)
                   (declare (ignore _cw _asc))
                   (max 16 (+ ch 4))))
         (y 8)
         (self-txt (ctree-story-text widget)))
    ;; Wrap optional story self-text (Ask HN / Show HN)
    (if (and (stringp self-txt) (plusp (length self-txt)))
        (multiple-value-bind (slines _flags) (%wrap-comment-body self-txt (- w 28))
          (declare (ignore _flags))
          (let ((sh (+ 16 (* line-h (max 1 (length slines))))))
            (setf (ctree-self-lines widget) slines
                  (ctree-self-height widget) sh)
            (incf y (+ sh 10))))
        (setf (ctree-self-lines widget) #()
              (ctree-self-height widget) 0))
    ;; Build visible comment blocks
    (let* ((vis (hn-visible-comments (ctree-all-comments widget)))
           (n (length vis))
           (vec (make-array n))
           (old-sel (ctree-selected-index widget))
           (new-sel (if (plusp n) (max 0 (min old-sel (1- n))) -1)))
      (loop for pair in vis for i from 0 do
        (let* ((c (car pair))
               (hidden (cdr pair))
               (depth (min 8 (max 0 (comment-depth c))))
               (indent (+ 10 (* depth 16)))
               (avail-w (max 120 (- w indent 14)))
               (collapsed (not (null (comment-collapsed-p c))))
               (fold-str (if collapsed "[>]" "[v]"))
               (fold-w (+ 6 (measure-text fold-str :font :mono-small)))
               (author-str (or (comment-by c) "[deleted]"))
               (author-w (+ 6 (measure-text author-str :font :mono-bold)))
               (age-str (hn-format-age (comment-time c)))
               (age-w (if (plusp (length age-str)) (+ 8 (measure-text age-str :font :mono-small)) 0))
               (hidden-str (when (and collapsed (plusp hidden))
                             (format nil "[+~D]" hidden)))
               (hidden-w (if hidden-str (+ 8 (measure-text hidden-str :font :mono-small)) 0)))
          (when (and keep-comment-id (eql (comment-id c) keep-comment-id))
            (setf new-sel i))
          (multiple-value-bind (lines flags)
              (if collapsed
                  (values #() #())
                  (%wrap-comment-body (comment-text c) avail-w))
            (let* ((header-h 22)
                   (body-h (if collapsed 0 (+ 6 (* (length lines) line-h))))
                   (block-h (+ header-h body-h 6)))
              (setf (svref vec i)
                    (make-hn-comment-block
                     :comment c
                     :depth depth
                     :fold-str fold-str
                     :fold-w fold-w
                     :author-str author-str
                     :author-w author-w
                     :op-p (not (null (comment-op-p c)))
                     :age-str age-str
                     :age-w age-w
                     :hidden-str hidden-str
                     :hidden-w hidden-w
                     :lines lines
                     :code-flags flags
                     :y-offset y
                     :height block-h))
              (incf y (+ block-h 4))))))
      (setf (ctree-blocks widget) vec
            (ctree-selected-index widget) new-sel
            (ctree-cached-width widget) w
            (ctree-cached-gen widget) gen
            (ctree-line-h widget) line-h
            (ctree-total-h widget) (max 80 (+ y 12)))
      (ui-invalidate widget :layout t))))

(defun hn-comment-tree-set-content (widget story comments)
  (setf (ctree-story-text widget) (if story (or (story-text story) "") "")
        (ctree-all-comments widget) comments
        (ctree-selected-index widget) 0)
  (hn-comment-tree-rebuild widget :width (max 320 (ui-w widget))))

(defun hn-comment-tree-select-index (widget idx &key notify)
  (let* ((blocks (ctree-blocks widget))
         (n (length blocks)))
    (when (plusp n)
      (let ((clamped (max 0 (min idx (1- n)))))
        (setf (ctree-selected-index widget) clamped)
        (ui-invalidate widget)
        (when (and notify (ctree-on-select widget))
          (funcall (ctree-on-select widget) (cblk-comment (svref blocks clamped))))
        clamped))))

(defmethod ui-measure ((w hn-comment-tree) width height)
  (declare (ignore height))
  (let ((avail (if (plusp width) width (max 320 (ui-min-w w)))))
    (when (or (/= avail (ctree-cached-width w))
              (not (eql (theme-generation) (ctree-cached-gen w))))
      (let ((cur (hn-comment-tree-selected w)))
        (hn-comment-tree-rebuild w :width avail :keep-comment-id (and cur (comment-id cur)))))
    (values (max (ui-min-w w) avail)
            (max (ui-min-h w) (ctree-total-h w)))))

(defmethod ui-render ((w hn-comment-tree) c theme root)
  ;; Strictly zero allocations: reads only pre-wrapped simple-vectors from ctree-blocks.
  (let* ((x (ui-draw-x w root))
         (y (ui-draw-y w root))
         (ww (ui-w w))
         (wh (ui-h w))
         (well-bg (theme-well-base theme))
         (cur-bg (theme-cur-line-bg theme))
         (gutter-bg (theme-gutter-bg theme))
         (fg (theme-well-fg theme))
         (muted (theme-muted-fg theme))
         (kw-fg (theme-syn-kw theme))
         (str-fg (theme-syn-str theme))
         (warn-bg (theme-warn-bg theme))
         (warn-fg (theme-warn-fg theme))
         (hair (theme-hairline theme))
         (lh (ctree-line-h w))
         (focused (eq w (ui-focused-node root)))
         (sel (ctree-selected-index w))
         (self-lines (ctree-self-lines w))
         (self-h (ctree-self-height w))
         (blocks (ctree-blocks w))
         (count (length blocks)))
    (canvas-fill-rect c x y ww wh well-bg)
    ;; Optional Ask HN / Show HN self-text box
    (when (and (plusp self-h) (plusp (length self-lines)))
      (let ((by (+ y 8)))
        (canvas-fill-rect c (+ x 8) by (max 4 (- ww 16)) self-h gutter-bg)
        (canvas-fill-rect c (+ x 8) by 3 self-h +hn-orange-bg+)
        (dotimes (li (length self-lines))
          (canvas-draw-text c (svref self-lines li) (+ x 18) (+ by 8 (* li lh)) fg :font :ui))))
    (when (and (zerop count) (zerop self-h))
      (canvas-draw-text c "No comments loaded yet." (+ x 14) (+ y 18) muted :font :ui)
      (return-from ui-render nil))
    (dotimes (i count)
      (let* ((blk (svref blocks i))
             (by (+ y (cblk-y-offset blk)))
             (bh (cblk-height blk)))
        (when (and (< by (+ y wh)) (> (+ by bh) y))
          (let* ((depth (cblk-depth blk))
                 (indent (+ 10 (* depth 16)))
                 (selected-p (= i sel)))
            ;; Color-coded ancestor depth guide bars
            (dotimes (d depth)
              (canvas-fill-rect c (+ x 10 (* d 16)) by 2 bh (%depth-bar-color theme d)))
            ;; Selected highlight + depth accent bar for this comment
            (when selected-p
              (canvas-fill-rect c (+ x indent) by (max 4 (- ww indent 6)) 22 cur-bg))
            (canvas-fill-rect c (+ x indent) by (if (and selected-p focused) 3 2) bh
                              (if (and selected-p focused) +hn-orange-bg+ (%depth-bar-color theme depth)))
            ;; Comment header line: [v]/[>] fold, author, [OP], age, [+N] hidden
            (let ((hx (+ x indent 7))
                  (hy (+ by 4)))
              (canvas-draw-text c (cblk-fold-str blk) hx hy muted :font :mono-small)
              (incf hx (cblk-fold-w blk))
              (canvas-draw-text c (cblk-author-str blk) hx (- hy 1)
                                (if (cblk-op-p blk) +hn-orange-bg+ kw-fg) :font :mono-bold)
              (incf hx (cblk-author-w blk))
              (when (cblk-op-p blk)
                (canvas-fill-rect c hx (- hy 2) 28 16 +hn-op-bg+)
                (canvas-draw-text c "OP" (+ hx 6) hy +hn-op-fg+ :font :mono-small)
                (incf hx 34))
              (when (plusp (cblk-age-w blk))
                (canvas-draw-text c (cblk-age-str blk) hx hy muted :font :mono-small)
                (incf hx (cblk-age-w blk)))
              (when (cblk-hidden-str blk)
                (let ((hw (cblk-hidden-w blk)))
                  (canvas-fill-rect c hx (- hy 2) hw 16 warn-bg)
                  (canvas-draw-text c (cblk-hidden-str blk) (+ hx 4) hy warn-fg :font :mono-small))))
            ;; Wrapped comment body lines
            (let ((lines (cblk-lines blk))
                  (flags (cblk-code-flags blk))
                  (bx (+ x indent 9))
                  (body-w (max 20 (- ww indent 18))))
              (dotimes (li (length lines))
                (let ((ly (+ by 24 (* li lh)))
                      (line (svref lines li))
                      (code-p (svref flags li)))
                  (when (and (< ly (+ y wh)) (> (+ ly lh) y))
                    (with-widget-clip (c bx (- ly 1) body-w (+ lh 2))
                      (if code-p
                          (progn
                            (canvas-fill-rect c bx (- ly 1) body-w lh gutter-bg)
                            (canvas-draw-text c line (+ bx 5) (+ ly 1) str-fg :font :mono-small))
                          (canvas-draw-text c line bx ly fg :font :ui)))))))
            ;; Subtle bottom divider for top-level threads
            (when (zerop depth)
              (canvas-fill-rect c (+ x 10) (+ by bh 1) (max 0 (- ww 20)) 1 hair))))))))

(defmethod ui-pointer-action ((w hn-comment-tree) (button (eql 272)))
  (values :select "Select comment (click [v]/[>] to fold)"))
(defmethod ui-pointer-action ((w hn-comment-tree) (button (eql 274)))
  (values :splice "Splice comment ID into Workbench REPL"))
(defmethod ui-pointer-action ((w hn-comment-tree) (button (eql 273)))
  (values :inspect "Inspect HN-COMMENT presentation"))

(defun %comment-block-at-y (widget rel-y)
  (let ((blocks (ctree-blocks widget)))
    (dotimes (i (length blocks))
      (let* ((blk (svref blocks i))
             (top (cblk-y-offset blk)))
        (when (and (<= top rel-y) (< rel-y (+ top (cblk-height blk) 4)))
          (return-from %comment-block-at-y i))))
    -1))

(defmethod ui-handle-pointer ((w hn-comment-tree) phase x y button mods)
  (declare (ignore mods))
  (when (eq phase :press)
    (let* ((rel-x (- x (ui-x w)))
           (rel-y (- y (ui-y w)))
           (idx (%comment-block-at-y w rel-y)))
      (when (<= 0 idx)
        (let* ((blk (svref (ctree-blocks w) idx))
               (comment (cblk-comment blk))
               (indent (+ 10 (* (cblk-depth blk) 16))))
          (cond
            ((= button 272)
             (hn-comment-tree-select-index w idx :notify t)
             ;; Clicking the [v]/[>] toggle zone folds/unfolds immediately
             (when (and (< (- rel-y (cblk-y-offset blk)) 24)
                        (<= indent rel-x (+ indent 44)))
               (setf (comment-collapsed-p comment) (not (comment-collapsed-p comment)))
               (hn-comment-tree-rebuild w :keep-comment-id (comment-id comment))
               (ui-play-sound :click))
             t)
            ((= button 274)
             (%splice-object-to-repl comment)
             t)
            ((= button 273)
             (%inspect-hn-object comment)
             t)))))))

;;; ---------------------------------------------------------------------------
;;; 4. Open links in the default browser
;;; ---------------------------------------------------------------------------

(defvar *hn-open-url-fn* nil
  "Optional test/override hook (URL &KEY TARGET) invoked when opening an article or thread URL.")

(defun %launch-default-browser (backend url)
  "Ask the desktop to open URL without waiting for the browser to exit."
  (let* ((xdg (find-executable-in-path "xdg-open"))
         (gio (unless xdg (find-executable-in-path "gio")))
         (argv (cond (xdg (list xdg url))
                     (gio (list gio "open" url)))))
    (when argv
      (sb-ext:run-program
       "/usr/bin/env"
       (generix.palette:build-desktop-env-args
        (and backend (generix.hal:backend-display-name backend))
        (and backend (generix.hal:backend-xwayland-display backend))
        argv)
       :wait nil :input nil :output nil :error nil))))

(defun %open-url-in-browser (url &key (target :article))
  "Hand a web link to the override hook or the default browser in interactive sessions."
  ;; Desktop openers also accept file paths and other protocols. Only pass web links.
  (unless (and (stringp url)
               (or (and (> (length url) 8) (string-equal "https://" url :end2 8))
                   (and (> (length url) 7) (string-equal "http://" url :end2 7)))
               (not (some (lambda (ch) (< (char-code ch) 32)) url)))
    (return-from %open-url-in-browser (values nil "Invalid web URL")))
  (let ((backend (and session:*active-session* (session:session-backend session:*active-session*))))
    (cond
      (*hn-open-url-fn*
       (funcall *hn-open-url-fn* url :target target)
       (values t "Opened URL"))
      ((and generix.settings:*auto-save-config-p*
            (ignore-errors (%launch-default-browser backend url)))
       (values t "Opening in browser"))
      ((generix.hal:copy-clipboard-text backend url)
       (values nil "Browser unavailable — URL copied to clipboard"))
      (t (values nil "Browser unavailable — URL copy failed")))))

;;; ---------------------------------------------------------------------------
;;; 5. Hacker News Desktop Application (HACKER-NEWS-APP)
;;; ---------------------------------------------------------------------------

(defvar *active-hn-apps* nil)
(defvar *hn-window* nil)
(defvar *initial-hn-backend* nil)
(defvar *initial-hn-feed* :top)

(defparameter +hn-feed-options+
  '((:top . "Top") (:best . "Best") (:new . "New")
    (:ask . "Ask") (:show . "Show") (:saved . "Saved")))

(defclass hacker-news-app (ui-window-app)
  ((backend :initarg :backend :initform nil :accessor hn-app-backend)
   (state :initarg :state :initform nil :accessor hn-app-state)
   (feed :initarg :feed :initform :top :accessor hn-app-feed)
   (raw-stories :initform nil :accessor %hn-raw-stories)
   (stories :initform nil :accessor hn-app-stories)
   (selected-story :initform nil :accessor hn-app-selected-story)
   (comments :initform nil :accessor hn-app-comments)
   ;; A completed thread may legitimately contain no replies.
   (comments-story-id :initform nil :accessor %hn-comments-story-id)
   (boosted-only-p :initform nil :accessor hn-app-boosted-only-p)
   (search-query :initform "" :accessor hn-app-search-query)
   (focus-pane :initform :stories :accessor hn-app-focus-pane)
   (inbox :initform (async:make-async-channel) :reader hn-app-inbox)
   (feed-seq :initform 0 :accessor %hn-feed-seq)
   (comments-seq :initform 0 :accessor %hn-comments-seq)
   (loading-p :initform nil :accessor %hn-loading-p)
   (closed-p :initform nil :accessor %hn-closed-p)
   ;; UI Widget references
   (feed-bar :accessor %hn-feed-bar)
   (search-input :accessor %hn-search-input)
   (boost-btn :accessor %hn-boost-btn)
   (status-label :accessor %hn-status-label)
   (split :accessor %hn-split)
   (story-scroll :accessor %hn-story-scroll)
   (story-list :accessor %hn-story-list)
   (story-pane-hdr :accessor %hn-story-pane-hdr)
   (detail-title :accessor %hn-detail-title)
   (detail-meta :accessor %hn-detail-meta)
   (detail-url :accessor %hn-detail-url)
   (save-btn :accessor %hn-save-btn)
   (comment-pane-hdr :accessor %hn-comment-pane-hdr)
   (comment-scroll :accessor %hn-comment-scroll)
   (comment-tree :accessor %hn-comment-tree))
  (:documentation "Native Generix Hacker News desktop reader application."))

(dolist (pair '((hn-app-backend . "Provider used to fetch stories and discussions.")
                (hn-app-state . "Reader's local bookmarks and read history.")
                (hn-app-feed . "Selected feed, also retained while searching.")
                (hn-app-stories . "Stories in display order after applying the current filters.")
                (hn-app-selected-story . "Story shown in the detail pane, or NIL for an empty list.")
                (hn-app-comments . "Loaded discussion, including replies hidden by folds.")
                (hn-app-boosted-only-p . "Whether the list shows only boosted stories.")
                (hn-app-search-query . "Submitted search text, or an empty string for a feed.")
                (hn-app-focus-pane . "Pane targeted by reader navigation, :STORIES or :COMMENTS.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defun %hn-thread-current-p (app)
  (let ((story (hn-app-selected-story app)))
    (and story (eql (story-id story) (%hn-comments-story-id app))
         (%hn-thread-matches-p story (hn-app-comments app)
                               (hn-comment-tree-selected (%hn-comment-tree app))))))

(defun hn-app-selected-comment (app)
  "Return the selected comment only for the current story's loaded thread."
  (when (%hn-thread-current-p app)
    (hn-comment-tree-selected (%hn-comment-tree app))))

(defmethod win:app-title ((app hacker-news-app))
  (declare (ignore app))
  "Hacker News")

(defun %hn-set-status (app text)
  (setf (ui-node-tooltip (%hn-status-label app)) text
        (ui-label-text (%hn-status-label app)) text))

(defun %hn-scroll-story-into-view (app idx)
  (let* ((sv (%hn-story-scroll app))
         (row-top (* idx +story-row-h+))
         (row-bot (+ row-top +story-row-h+))
         (cur-y (ui-scroll-y sv))
         (vh (max +story-row-h+ (- (ui-h sv) 16))))
    (cond
      ((< row-top cur-y) (ui-scroll-to sv :y row-top))
      ((> row-bot (+ cur-y vh)) (ui-scroll-to sv :y (- row-bot vh))))))

(defun %hn-scroll-comment-into-view (app idx)
  (let* ((ct (%hn-comment-tree app))
         (blocks (ctree-blocks ct))
         (sv (%hn-comment-scroll app)))
    (when (and (<= 0 idx) (< idx (length blocks)))
      (let* ((blk (svref blocks idx))
             (top (cblk-y-offset blk))
             (bot (+ top (min (cblk-height blk) 140)))
             (cur-y (ui-scroll-y sv))
             (vh (max 80 (- (ui-h sv) 16))))
        (cond
          ((< top cur-y) (ui-scroll-to sv :y (max 0 (- top 6))))
          ((> bot (+ cur-y vh)) (ui-scroll-to sv :y (max 0 (- bot vh)))))))))

(defun %hn-update-header-card (app story)
  (if story
      (let* ((age (hn-format-age (story-time story)))
             (delta (story-new-comments-delta story))
             (btag (story-boost-tag story)))
        (setf (ui-label-text (%hn-detail-title app)) (story-title story)
              (ui-label-text (%hn-detail-meta app))
              (format nil "~D pts  •  by ~A  •  ~A  •  ~D comments~@[ (+~D new)~]~@[  [~A]~]"
                      (story-score story) (story-by story)
                      (if (plusp (length age)) age "now")
                      (story-descendants story)
                      (when (plusp delta) delta)
                      btag)
              (ui-label-text (%hn-detail-url app))
              (or (story-url story) (hn-story-hn-url story))
              (ui-label-text (%hn-save-btn app))
              (if (story-saved-p story) "Saved ★ [b]" "Save ★ [b]")
              (ui-button-latched-p (%hn-save-btn app))
              (not (null (story-saved-p story)))))
      (setf (ui-label-text (%hn-detail-title app)) "Select a Hacker News story"
            (ui-label-text (%hn-detail-meta app)) "Press 1-6 to switch feeds or / to search"
            (ui-label-text (%hn-detail-url app)) ""
            (ui-label-text (%hn-save-btn app)) "Save ★ [b]"
            (ui-button-latched-p (%hn-save-btn app)) nil)))

(defun %hn-update-comment-header (app)
  (let* ((all (hn-app-comments app))
         (top-n (count 0 all :key #'comment-depth))
         (vis-n (length (ctree-blocks (%hn-comment-tree app)))))
    (setf (ui-label-text (%hn-comment-pane-hdr app))
          (format nil "COMMENTS  (~D/~D visible • ~D top-level)  [j/k, n/p, Space/z fold, Z all]"
                  vis-n (length all) top-n))))

(defun %hn-apply-and-render-stories (app raw-stories &key keep-story-id)
  (setf (%hn-raw-stories app) raw-stories)
  (dolist (s raw-stories)
    (hn-decorate-story-with-state (hn-app-state app) s))
  (let* ((filtered (hn-apply-filters raw-stories :boosted-only-p (hn-app-boosted-only-p app)))
         (boosted-n (count-if #'story-boosted-p filtered))
         (feed-lbl (or (cdr (assoc (hn-app-feed app) +hn-feed-options+)) "Feed")))
    (setf (hn-app-stories app) filtered)
    (hn-story-list-rebuild-cache (%hn-story-list app) filtered :keep-story-id keep-story-id)
    (setf (ui-label-text (%hn-story-pane-hdr app))
          (if (plusp (length (hn-app-search-query app)))
              (format nil "SEARCH \"~A\"  (~D hits)  [j/k, Tab]"
                      (hn-app-search-query app) (length filtered))
              (format nil "STORIES • ~A  (~D shown~:[~; • boosted only~])  [1-6, j/k, Tab]"
                      (string-upcase feed-lbl) (length filtered) (hn-app-boosted-only-p app))))
    (%hn-set-status app
      (if (plusp (length (hn-app-search-query app)))
          (format nil "Search: ~D hits (~D boosted)" (length filtered) boosted-n)
          (format nil "~A: ~D stories (~D boosted)" feed-lbl (length filtered) boosted-n)))
    (let ((sel (hn-story-list-selected (%hn-story-list app))))
      (if sel
          (hn-app-select-story app sel :mark-read nil)
          (progn
            (incf (%hn-comments-seq app))
            (setf (hn-app-selected-story app) nil
                  (%hn-comments-story-id app) nil
                  (%hn-loading-p app) nil
                  (hn-app-comments app) nil)
            (%hn-update-header-card app nil)
            (hn-comment-tree-set-content (%hn-comment-tree app) nil nil)
            (%hn-update-comment-header app))))))

(defun %hn-show-thread (app story comments)
  (setf (hn-app-comments app) comments)
  (hn-comment-tree-set-content (%hn-comment-tree app) story comments)
  (ui-scroll-to (%hn-comment-scroll app) :y 0)
  (%hn-update-comment-header app))

(defun %hn-comment-failure (app reason)
  (setf (ui-label-text (%hn-comment-pane-hdr app)) "COMMENTS  •  Click the story again to retry")
  (%hn-set-status app reason)
  nil)

(defun %hn-apply-comments (app story comments)
  (if (%hn-thread-matches-p story comments)
      (progn
        ;; The backend can fill missing self-text on the worker's private copy.
        (setf (story-text (hn-app-selected-story app)) (story-text story))
        (%hn-show-thread app story comments)
        (setf (%hn-comments-story-id app) (story-id story)))
      (%hn-comment-failure app "Wrong discussion received")))

(defvar *hn-submit-job* 'async:submit-async-job)

(defun %hn-submit-request (app kind seq subject fetch &optional keep-id)
  ;; Do not leave the last feed actionable while its replacement loads.
  (unless (eq kind :comments)
    (%hn-apply-and-render-stories app nil))
  (let ((inbox (hn-app-inbox app)))
    (setf (%hn-loading-p app) kind)
    (funcall *hn-submit-job*
             (lambda ()
               (handler-case
                   (let ((result (funcall fetch)))
                     (async:channel-post inbox (if (eq kind :comments)
                                                   (list kind seq subject result)
                                                   (list kind seq subject result keep-id))))
                 (serious-condition (e)
                   (async:channel-post inbox (list :request-error kind seq (princ-to-string e))))))
             :name (format nil "HN ~A" kind))))

(defun %hn-sync-backend-p (backend)
  (and (typep backend 'mock-hn-backend) (hn-backend-sync-p backend)))

(defun hn-app-select-story (app story &key (mark-read t))
  "Select STORY, optionally mark it read (persisting state), and load its comment tree."
  (when story
    (let* ((prev (hn-app-selected-story app))
           (same-p (and prev (eql (story-id prev) (story-id story)))))
      (setf (hn-app-selected-story app) story)
      (when mark-read
        (hn-mark-story-read (hn-app-state app) story)
        (hn-story-list-rebuild-cache (%hn-story-list app) (hn-app-stories app)
                                     :keep-story-id (story-id story)))
      (%hn-update-header-card app story)
      ;; Both clicks of a double-click select the row. Reuse its in-flight
      ;; request, but let another click retry after a reported failure.
      (unless (and same-p (or (eq :comments (%hn-loading-p app))
                              (%hn-thread-current-p app)))
        (let ((seq (incf (%hn-comments-seq app)))
              (backend (hn-app-backend app)))
          (setf (%hn-comments-story-id app) nil)
          (%hn-show-thread app story nil)
          (if (%hn-sync-backend-p backend)
              (%hn-apply-comments app story (hn-fetch-comments backend story))
              (let ((copy (%copy-story story)))
                (setf (ui-label-text (%hn-comment-pane-hdr app)) "COMMENTS  •  Loading…")
                (%hn-set-status app (format nil "Loading comments for #~A..." (story-id story)))
                (%hn-submit-request app :comments seq copy (lambda () (hn-fetch-comments backend copy))))))))
    (when mark-read (save-hn-state (hn-app-state app)))
    story))

(defun hn-app-select-feed (app feed &key (force nil))
  "Switch active feed tab to FEED (:top :best :new :ask :show :saved) and load stories."
  (when force (setf (%hn-comments-story-id app) nil))
  (let ((keep-id (and (eq feed (hn-app-feed app)) (zerop (length (hn-app-search-query app)))
                      (hn-app-selected-story app) (story-id (hn-app-selected-story app)))))
    (setf (%hn-loading-p app) nil
          (hn-app-feed app) feed
          (hn-app-search-query app) "")
    (setf (ui-value (%hn-feed-bar app)) feed)
    (when (plusp (length (ui-value (%hn-search-input app))))
      (setf (ui-value (%hn-search-input app)) ""))
    (let ((seq (incf (%hn-feed-seq app)))
          (backend (hn-app-backend app)))
      (cond
        ((eq feed :saved)
         (let ((saved (hn-saved-stories-list (hn-app-state app))))
           (%hn-apply-and-render-stories app saved :keep-story-id keep-id)))
        ((%hn-sync-backend-p backend)
         (let ((stories (hn-fetch-feed backend feed :limit 30)))
           (%hn-apply-and-render-stories app stories :keep-story-id keep-id)))
        (t
         (%hn-submit-request app :feed seq feed (lambda () (hn-fetch-feed backend feed :limit 30)) keep-id)
         (%hn-set-status app (format nil "Fetching ~A stories..." (string-downcase (symbol-name feed)))))))))

(defun hn-app-search (app query)
  "Search Hacker News stories via the active backend for QUERY."
  (let* ((q (string-trim '(#\Space #\Tab #\Newline) (or query "")))
         (keep-id (and (equal q (hn-app-search-query app)) (hn-app-selected-story app)
                       (story-id (hn-app-selected-story app)))))
    (if (zerop (length q))
        (hn-app-select-feed app (hn-app-feed app) :force t)
        (let ((seq (incf (%hn-feed-seq app)))
              (backend (hn-app-backend app)))
          (setf (hn-app-search-query app) q (%hn-loading-p app) nil)
          (if (%hn-sync-backend-p backend)
              (%hn-apply-and-render-stories app (hn-search backend q :limit 30) :keep-story-id keep-id)
              (progn
                (%hn-submit-request app :search seq q (lambda () (hn-search backend q :limit 30)) keep-id)
                (%hn-set-status app (format nil "Searching ~S..." q))))))))

(defun hn-app-toggle-boosted-only (app)
  "Toggle Boosted Only story filter and re-apply live Lisp predicates."
  (setf (hn-app-boosted-only-p app) (not (hn-app-boosted-only-p app)))
  ;; A pending list request will apply the new filter when it completes.
  (unless (member (%hn-loading-p app) '(:feed :search))
    (%hn-apply-and-render-stories app (%hn-raw-stories app)
                                  :keep-story-id (and (hn-app-selected-story app)
                                                      (story-id (hn-app-selected-story app)))))
  (ui-invalidate (%hn-boost-btn app))
  (hn-app-boosted-only-p app))

(defun hn-app-refresh (app)
  "Refresh current feed or re-run current search (re-evaluating live Lisp predicates)."
  (if (plusp (length (hn-app-search-query app)))
      (hn-app-search app (hn-app-search-query app))
      (hn-app-select-feed app (hn-app-feed app) :force t)))

(defun %hn-set-stories-collapsed (app collapsed)
  ;; The sash can reopen the pane itself. Keep the split as the only state.
  (let ((split (%hn-split app)))
    (unless (eq collapsed (split-collapsed-p split))
      (setf (split-collapsed-p split) collapsed)
      (ui-repair-root (ui-app-root app)))))

(defun hn-app-set-focus-pane (app pane)
  ;; Tab, Left and submitting a search all need a visible target.
  (when (eq pane :stories) (%hn-set-stories-collapsed app nil))
  (setf (hn-app-focus-pane app) pane)
  (let ((root (ui-app-root app)))
    (when root
      (ui-focus root (if (eq pane :comments) (%hn-comment-tree app) (%hn-story-list app)))))
  (ui-invalidate (%hn-story-list app))
  (ui-invalidate (%hn-comment-tree app))
  pane)

(defun hn-app-toggle-stories (app)
  "Toggle the story list in APP, focusing the revealed list or the full-width thread.
Return true when the list is visible."
  (let ((show (split-collapsed-p (%hn-split app))))
    (unless show (%hn-set-stories-collapsed app t))
    (hn-app-set-focus-pane app (if show :stories :comments))
    show))

(defun hn-app-toggle-collapse (app)
  "Collapse or expand the currently selected comment subtree."
  (let* ((ct (%hn-comment-tree app))
         (c (hn-comment-tree-selected ct)))
    (when c
      (setf (comment-collapsed-p c) (not (comment-collapsed-p c)))
      (hn-comment-tree-rebuild ct :keep-comment-id (comment-id c))
      (%hn-update-comment-header app)
      (ui-play-sound :click)
      (comment-collapsed-p c))))

(defun hn-app-toggle-collapse-all (app)
  "Toggle collapse-all / expand-all across the loaded comment tree."
  (let* ((ct (%hn-comment-tree app))
         (all (hn-app-comments app))
         (top-comments (remove-if-not (lambda (c) (zerop (comment-depth c))) all)))
    (when top-comments
      (let* ((any-expanded (some (lambda (c) (not (comment-collapsed-p c))) top-comments))
             (target-state any-expanded))
        (dolist (c all)
          (setf (comment-collapsed-p c) (and target-state (zerop (comment-depth c)))))
        (let ((cur (hn-comment-tree-selected ct)))
          (hn-comment-tree-rebuild ct :keep-comment-id (and cur (comment-id cur))))
        (%hn-update-comment-header app)
        (ui-play-sound :click)
        target-state))))

(defun hn-app-jump-top-level (app direction)
  "Jump to the next (+1) or previous (-1) top-level (depth 0) visible comment."
  (let* ((ct (%hn-comment-tree app))
         (blocks (ctree-blocks ct))
         (n (length blocks))
         (cur (ctree-selected-index ct)))
    (when (plusp n)
      (let ((next-idx
              (if (plusp direction)
                  (loop for i from (1+ cur) below n
                        when (zerop (cblk-depth (svref blocks i))) return i)
                  (loop for i from (1- cur) downto 0
                        when (zerop (cblk-depth (svref blocks i))) return i))))
        (when next-idx
          (hn-app-set-focus-pane app :comments)
          (hn-comment-tree-select-index ct next-idx :notify nil)
          (%hn-scroll-comment-into-view app next-idx)
          (cblk-comment (svref blocks next-idx)))))))

(defun hn-app-toggle-save (app)
  "Toggle bookmark/save state on the selected story and persist hn-state.sexp."
  (let ((story (hn-app-selected-story app)))
    (when story
      (let ((saved (hn-toggle-story-saved (hn-app-state app) story)))
        (save-hn-state (hn-app-state app))
        (if (eq (hn-app-feed app) :saved)
            (%hn-apply-and-render-stories app (hn-saved-stories-list (hn-app-state app)))
            (progn
              (hn-story-list-rebuild-cache (%hn-story-list app) (hn-app-stories app)
                                           :keep-story-id (story-id story))
              (%hn-update-header-card app story)))
        (%hn-set-status app (if saved "Saved story ★ (offline)" "Removed from Saved"))
        (ui-play-sound :click)
        saved))))

(defun hn-app-open-article (app)
  "Open the selected story's external article URL (or HN thread for self-posts) in the default browser."
  (let ((story (hn-app-selected-story app)))
    (when story
      (hn-mark-story-read (hn-app-state app) story)
      (save-hn-state (hn-app-state app))
      (hn-story-list-rebuild-cache (%hn-story-list app) (hn-app-stories app)
                                   :keep-story-id (story-id story))
      (let ((url (or (story-url story) (hn-story-hn-url story))))
        (multiple-value-bind (ok msg) (%open-url-in-browser url :target :article)
          (%hn-set-status app (format nil "~A: ~A" msg (story-domain story)))
          (values ok url))))))

(defun hn-app-open-thread (app)
  "Open the selected story's Hacker News discussion thread URL in the default browser."
  (let ((story (hn-app-selected-story app)))
    (when story
      (let ((url (hn-story-hn-url story)))
        (multiple-value-bind (ok msg) (%open-url-in-browser url :target :thread)
          (%hn-set-status app (format nil "~A: HN #~A" msg (story-id story)))
          (values ok url))))))

(defun hn-app-clip-notes (app &key directory)
  "Clip the selected story + selected comment thread to SilverBullet Notes and open in Editor."
  (let ((story (hn-app-selected-story app)))
    (when story
      (unless (%hn-thread-current-p app)
        (%hn-set-status app "No clip. Wait for comments or click the story again.")
        (return-from hn-app-clip-notes nil))
      (multiple-value-bind (path md)
          (hn-clip-story-to-notes story
                                  :comments (hn-app-comments app)
                                  :selected-comment (hn-app-selected-comment app)
                                  :directory (or directory (resolve-hn-notes-directory)))
        (when (and (null *hn-open-note-fn*) session:*active-session* (find-command 'edit-source))
          (ignore-errors (invoke-command 'edit-source path)))
        (%hn-set-status app (format nil "Clipped to Notes: ~A" (file-namestring path)))
        (ui-play-sound :click)
        (values path md)))))

(defun %hn-action-target (app)
  (if (eq (hn-app-focus-pane app) :comments)
      (or (hn-app-selected-comment app)
          (progn (%hn-set-status app "No comment selected. Left for story.") nil))
      (hn-app-selected-story app)))

(defun hn-app-send-to-agent (app)
  "Present the selected comment (when comment pane is focused) or story to Generix Agent Desk."
  (let ((target (%hn-action-target app)))
    (when target
      (let ((rec (ignore-errors (agent:present-to-agent target :notify nil))))
        (%hn-set-status app (format nil "Sent ~A to Agent Desk"
                                    (if (typep target 'hn-comment) "comment" "story")))
        (ui-play-sound :click)
        (values target rec)))))

(defun hn-app-inspect (app)
  "Open the Generix Object Inspector on the active HN-COMMENT or HN-STORY."
  (let ((target (%hn-action-target app)))
    (when target
      (%inspect-hn-object target)
      (%hn-set-status app (format nil "Inspecting ~A" (type-of target)))
      target)))

;;; ---------------------------------------------------------------------------
;;; 6. Async Mailbox Draining (0 B when idle!)
;;; ---------------------------------------------------------------------------

(defun %hn-drain-inbox (app)
  "Drain completed async fetch results for APP on the compositor thread.
Returns T if any state changed (window should be marked dirty), NIL if idle (0 B)."
  (let ((inbox (hn-app-inbox app)))
    (when (symbol-value inbox)
      (let ((changed nil))
        (dolist (msg (async:channel-drain inbox))
          (case (first msg)
            ((:feed :search)
             (destructuring-bind (_ seq subject stories &optional keep-id) msg
               (declare (ignore _ subject))
               (when (= seq (%hn-feed-seq app))
                 (setf (%hn-loading-p app) nil)
                 (%hn-apply-and-render-stories app stories :keep-story-id keep-id)
                 (setf changed t))))
            (:comments
             (destructuring-bind (_ seq story comments) msg
               (declare (ignore _))
               (when (and (= seq (%hn-comments-seq app))
                          (hn-app-selected-story app)
                          (eql (story-id story) (story-id (hn-app-selected-story app))))
                 (setf (%hn-loading-p app) nil)
                 (when (%hn-apply-comments app story comments)
                   (%hn-set-status app (format nil "Loaded ~D comments" (length comments))))
                 (setf changed t))))
            (:request-error
             (destructuring-bind (_ kind seq err) msg
               (declare (ignore _))
               (when (and (eq kind (%hn-loading-p app))
                          (= seq (if (eq kind :comments) (%hn-comments-seq app) (%hn-feed-seq app))))
                 (setf (%hn-loading-p app) nil)
                 (let ((msg (format nil "Error: ~A" (subseq err 0 (min 72 (length err))))))
                   (if (eq kind :comments)
                       (%hn-comment-failure app msg)
                       (%hn-set-status app msg)))
                 (setf changed t))))))
        changed))))

(defun poll-hacker-news (session)
  "Session poller draining async Hacker News mailboxes. Allocates 0 B when idle."
  (when *active-hn-apps*
    (dolist (app *active-hn-apps*)
      (when (and (not (%hn-closed-p app))
                 (symbol-value (hn-app-inbox app)))
        (when (%hn-drain-inbox app)
          (dolist (w (session:session-native-windows session))
            (when (eq app (win:native-window-app w))
              (setf (win:native-window-dirty-p w) t)
              (return))))))))

(defmethod win:app-window-closing :after ((app hacker-news-app) win)
  (setf (%hn-closed-p app) t
        *active-hn-apps* (remove app *active-hn-apps*))
  (when (eq win *hn-window*)
    (setf *hn-window* nil))
  (unless *active-hn-apps*
    (session:unregister-session-poller :hacker-news)))

;;; ---------------------------------------------------------------------------
;;; 7. App Construction & Keyboard Dispatch
;;; ---------------------------------------------------------------------------

(defclass hn-control-row (ui-hstack) ()
  (:default-initargs :padding 0 :gap 4)
  (:documentation "Keep two control groups together, stacking them when the pane is narrow."))

(defmethod ui-measure ((row hn-control-row) width height)
  (multiple-value-bind (w h) (call-next-method)
    (if (> w width) (values width (+ (* 2 h) 4)) (values w h))))

(defmethod ui-layout ((row hn-control-row) x y w h)
  (destructuring-bind (a b) (ui-children row)
    (if (<= (+ (ui-measure a w h) 4 (ui-measure b w h)) w)
        (call-next-method)
        (let ((half (max 0 (floor (- h 4) 2))))
          (ui-layout a x y w half)
          (ui-layout b x (+ y half 4) w half)))))

(defmethod initialize-instance :after ((app hacker-news-app) &key)
  (unless (hn-app-backend app)
    (setf (hn-app-backend app) (or *initial-hn-backend* *hn-backend* (make-instance 'firebase-hn-backend))))
  (unless (hn-app-state app)
    (setf (hn-app-state app) (load-hn-state)))
  (let* ((feed-bar (make-instance 'ui-segmented-bar
                     :id :hn-feed-bar
                     :options +hn-feed-options+
                     :value (hn-app-feed app)
                     :min-w 306 :weight 1
                     :hint "Switch Hacker News feed [1-6]"
                     :on-change (lambda (bar val)
                                  (declare (ignore bar))
                                  (hn-app-select-feed app val))))
         (search-in (make-instance 'ui-text-input
                      :id :hn-search-input
                      :min-w 140 :weight 1 :value ""
                      :action (lambda (inp)
                                (hn-app-search app (ui-value inp))
                                (hn-app-set-focus-pane app :stories))))
         (search-btn (make-instance 'ui-button
                       :id :hn-search-btn :text "Search"
                       :hint "Search HN stories via Algolia [/]"
                       :on-click (lambda ()
                                   (hn-app-search app (ui-value search-in))
                                   (hn-app-set-focus-pane app :stories))))
         (boost-btn (make-instance 'ui-button
                      :id :hn-boost-btn :text "Boosted"
                      :hint "Toggle Boosted Only filter [f]"
                      :active-fn (lambda () (hn-app-boosted-only-p app))
                      :on-click (lambda () (hn-app-toggle-boosted-only app))))
         (refresh-btn (make-instance 'ui-button
                        :id :hn-refresh-btn :text "Refresh"
                        :hint "Refresh feed & re-evaluate Lisp predicates [r]"
                        :on-click (lambda () (hn-app-refresh app))))
         (status-lbl (make-instance 'ui-label
                       :id :hn-status :font :mono-small :color-role :well
                       :text "Ready" :weight 1 :shrink-p t))
         (stories-btn (ui-btn "Stories [s]" (lambda () (hn-app-toggle-stories app))
                        :id :hn-toggle-stories
                        :hint "Show or hide the story list [s]"
                        :tooltip "Toggle the story list with s. Click the left sash to reopen it."
                        :active-fn (lambda () (not (split-collapsed-p (%hn-split app))))))
         (toolbar (ui-col :raised-p t :padding 4
                    (make-instance 'hn-control-row :children
                      (list (ui-row :padding 0 :gap 5 stories-btn feed-bar)
                            (ui-row :padding 0 :gap 5 :weight 1
                              (ui-lbl "/" :font :mono-bold) search-in search-btn boost-btn refresh-btn
                              (ui-status-bar :padding 2 :min-w 176 :weight 1 status-lbl))))))
         ;; Left pane: ranked story list
         (story-pane-hdr (make-instance 'ui-label
                           :id :hn-story-hdr :font :mono-small :color-role :kw
                           :text "STORIES  [1-6, j/k, Tab]"))
         (story-list (make-instance 'hn-story-list
                       :id :hn-story-list
                       :on-select (lambda (s)
                                    (setf (hn-app-focus-pane app) :stories)
                                    (hn-app-select-story app s :mark-read t))
                       :on-activate (lambda (s)
                                      (declare (ignore s))
                                      (hn-app-open-article app))))
         (story-scroll (make-instance 'ui-scroll-view
                         :id :hn-story-scroll :well-p t :shrink-p t :weight 1
                         :children (list story-list)))
         (left-pane (make-instance 'ui-vstack :gap 4 :padding 4 :min-w 340
                      :children (list (make-instance 'ui-hstack :well-p t :padding 4 :gap 4
                                        :children (list story-pane-hdr))
                                      story-scroll)))
         ;; Right pane: story header card + action bar + foldable comment tree
         (det-title (make-instance 'ui-wrapped-label
                      :id :hn-detail-title :font :ui-bold :color-role :well :text ""))
         (det-meta (make-instance 'ui-label
                     :id :hn-detail-meta :font :mono-small :color-role :num :text ""))
         (det-url (make-instance 'ui-label
                    :id :hn-detail-url :font :mono-small :color-role :kw :text ""))
         (header-card (make-instance 'ui-vstack :well-p t :gap 2 :padding 6
                        :children (list det-title det-meta det-url)))
         (save-btn (make-instance 'ui-button
                     :id :hn-btn-save :text "Save ★ [b]"
                     :hint "Bookmark story for offline Saved tab [b]"
                     :on-click (lambda () (hn-app-toggle-save app))))
         (actions-bar (make-instance 'hn-control-row :children
                        (list
                         (ui-row :padding 0
                           (ui-btn "Open in Browser [o]" (lambda () (hn-app-open-article app))
                                   :id :hn-btn-browser :primary t :hint "Open article URL in the default browser [o]")
                           (ui-btn "HN Thread [O]" (lambda () (hn-app-open-thread app))
                                   :id :hn-btn-thread :hint "Open HN discussion page in the default browser [O]")
                           save-btn)
                         (ui-row :padding 0
                           (ui-btn "Clip to Notes [c]" (lambda () (hn-app-clip-notes app))
                                   :id :hn-btn-clip :hint "Clip story + thread to SilverBullet Notes [c]")
                           (ui-btn "Send to Agent [a]" (lambda () (hn-app-send-to-agent app))
                                   :id :hn-btn-agent :hint "Present story/comment to Agent Desk [a]")
                           (ui-btn "Inspect [i]" (lambda () (hn-app-inspect app))
                                   :id :hn-btn-inspect :hint "Inspect CLOS presentation [i]")))))
         (comment-pane-hdr (make-instance 'ui-label
                             :id :hn-comment-hdr :font :mono-small :color-role :kw
                             :text "COMMENTS  [j/k, n/p, Space/z fold, Z all]"))
         (comment-tree (make-instance 'hn-comment-tree
                         :id :hn-comment-tree
                         :on-select (lambda (c)
                                      (declare (ignore c))
                                      (setf (hn-app-focus-pane app) :comments))))
         (comment-scroll (make-instance 'ui-scroll-view
                           :id :hn-comment-scroll :well-p t :shrink-p t :weight 1
                           :children (list comment-tree)))
         (right-pane (make-instance 'ui-vstack :gap 5 :padding 4 :min-w 420
                       :children (list header-card
                                       actions-bar
                                       (make-instance 'ui-hstack :well-p t :padding 4 :gap 4
                                         :children (list comment-pane-hdr))
                                       comment-scroll)))
         (split (make-instance 'ui-split-pane :id :hn-split :orientation :horizontal
                  :collapse-side :first :click-sash-to-reopen-p t
                  :ratio 0.43f0 :preserve-ratio-p t :weight 1
                  :children (list left-pane right-pane)))
         (root-stack (make-instance 'ui-vstack :gap 4 :padding 4
                       :children (list toolbar split))))
    (setf (%hn-split app) split
          (%hn-feed-bar app) feed-bar
          (%hn-search-input app) search-in
          (%hn-boost-btn app) boost-btn
          (%hn-status-label app) status-lbl
          (%hn-story-pane-hdr app) story-pane-hdr
          (%hn-story-list app) story-list
          (%hn-story-scroll app) story-scroll
          (%hn-detail-title app) det-title
          (%hn-detail-meta app) det-meta
          (%hn-detail-url app) det-url
          (%hn-save-btn app) save-btn
          (%hn-comment-pane-hdr app) comment-pane-hdr
          (%hn-comment-tree app) comment-tree
          (%hn-comment-scroll app) comment-scroll)
    (ui-attach (ui-app-root app) root-stack)
    (pushnew app *active-hn-apps*)
    (session:register-session-poller :hacker-news 'poll-hacker-news)
    (hn-app-select-feed app (hn-app-feed app))
    (hn-app-set-focus-pane app :stories)))

(defun %hn-move-selection (app delta)
  (if (eq (hn-app-focus-pane app) :comments)
      (let* ((ct (%hn-comment-tree app))
             (n (length (ctree-blocks ct))))
        (when (plusp n)
          (let ((next (max 0 (min (1- n) (+ (ctree-selected-index ct) delta)))))
            (hn-comment-tree-select-index ct next :notify nil)
            (%hn-scroll-comment-into-view app next)
            t)))
      (let* ((sl (%hn-story-list app))
             (n (length (s-list-rows sl))))
        (when (plusp n)
          (let ((next (max 0 (min (1- n) (+ (s-list-selected-index sl) delta)))))
            (hn-story-list-select-index sl next :notify t)
            (%hn-scroll-story-into-view app next)
            t)))))

(defmethod win:app-handle-key ((app hacker-news-app) win eng kc ks mods state)
  (let* ((root (ui-app-root app))
         (focused (ui-focused-node root)))
    ;; Escape exits search box cleanly
    (when (and (= state 1) (= ks #xff1b) (zerop (logand mods #x4c)))
      (when (eq focused (%hn-search-input app))
        (hn-app-set-focus-pane app (if (split-collapsed-p (%hn-split app)) :comments :stories))
        (return-from win:app-handle-key t)))
    ;; While typing in the search input, let ui-text-input handle keys normally
    (when (typep focused 'ui-text-input)
      (return-from win:app-handle-key (call-next-method)))
    ;; Keyboard-first navigation & reader shortcuts (ignore Ctrl/Alt/Super chords)
    (when (and (= state 1) (zerop (logand mods #x4c)))
      (cond
        ;; 1-6: Switch feed tabs
        ((and (<= #x31 ks) (<= ks #x36))
         (let ((feed (nth (- ks #x31) '(:top :best :new :ask :show :saved))))
           (hn-app-select-feed app feed)
           (ui-play-sound :click)
           (return-from win:app-handle-key t)))
        ;; '/' -> focus search box
        ((= ks #x2f)
         (ui-focus root (%hn-search-input app))
         (return-from win:app-handle-key t))
        ;; s -> toggle the story list independently of comment folds
        ((= ks #x73)
         (hn-app-toggle-stories app)
         (ui-play-sound :click)
         (return-from win:app-handle-key t))
        ;; Tab -> toggle focus between stories and comments panes
        ((= ks #xff09)
         (hn-app-set-focus-pane app (if (eq (hn-app-focus-pane app) :stories) :comments :stories))
         (return-from win:app-handle-key t))
        ;; h / Left -> focus stories pane; l / Right -> focus comments pane
        ((or (= ks #x68) (= ks #xff51))
         (hn-app-set-focus-pane app :stories)
         (return-from win:app-handle-key t))
        ((or (= ks #x6c) (= ks #xff53))
         (hn-app-set-focus-pane app :comments)
         (return-from win:app-handle-key t))
        ;; j / Down and k / Up -> navigate active pane
        ((or (= ks #x6a) (= ks #xff54))
         (%hn-move-selection app 1)
         (return-from win:app-handle-key t))
        ((or (= ks #x6b) (= ks #xff52))
         (%hn-move-selection app -1)
         (return-from win:app-handle-key t))
        ;; n / p -> jump next / previous top-level comment
        ((= ks #x6e)
         (hn-app-jump-top-level app 1)
         (return-from win:app-handle-key t))
        ((= ks #x70)
         (hn-app-jump-top-level app -1)
         (return-from win:app-handle-key t))
        ;; Space / z / Enter -> collapse/expand comment subtree (or focus comments from stories)
        ((or (= ks #x7a) (= ks #x20) (= ks #xff0d))
         (if (or (eq (hn-app-focus-pane app) :comments) (= ks #x7a))
             (hn-app-toggle-collapse app)
             (hn-app-set-focus-pane app :comments))
         (return-from win:app-handle-key t))
        ;; Z (Shift+z) -> collapse / expand all comments
        ((= ks #x5a)
         (hn-app-toggle-collapse-all app)
         (return-from win:app-handle-key t))
        ;; o -> open article URL
        ((= ks #x6f)
         (hn-app-open-article app)
         (return-from win:app-handle-key t))
        ;; O (Shift+o) -> open HN thread URL
        ((= ks #x4f)
         (hn-app-open-thread app)
         (return-from win:app-handle-key t))
        ;; b -> toggle bookmark / save
        ((= ks #x62)
         (hn-app-toggle-save app)
         (return-from win:app-handle-key t))
        ;; c -> clip story + selected thread to SilverBullet Notes
        ((= ks #x63)
         (hn-app-clip-notes app)
         (return-from win:app-handle-key t))
        ;; a -> present-to-agent
        ((= ks #x61)
         (hn-app-send-to-agent app)
         (return-from win:app-handle-key t))
        ;; i -> inspect
        ((= ks #x69)
         (hn-app-inspect app)
         (return-from win:app-handle-key t))
        ;; f -> toggle boosted-only filter
        ((= ks #x66)
         (hn-app-toggle-boosted-only app)
         (return-from win:app-handle-key t))
        ;; r -> refresh
        ((= ks #x72)
         (hn-app-refresh app)
         (ui-play-sound :click)
         (return-from win:app-handle-key t))))
    (call-next-method)))

;;; ---------------------------------------------------------------------------
;;; 8. Application Registration & Commands
;;; ---------------------------------------------------------------------------

(define-application hacker-news (:title "Hacker News" :default-activity :dev)
  "Native Hacker News desktop reader with presentations, live Lisp filters, and foldable threads."
  (make-instance 'hacker-news-app
    :backend (or *initial-hn-backend* *hn-backend* (make-instance 'firebase-hn-backend))
    :feed (or *initial-hn-feed* :top)))

(defun open-hacker-news (&key backend (feed :top))
  "Open or focus the native Hacker News Desktop Reader window."
  (let* ((*initial-hn-backend* backend)
         (*initial-hn-feed* feed)
         (win (session:open-session-tool 'hacker-news :existing *hn-window*)))
    (when (win:native-window-live-p win)
      (setf *hn-window* win)
      (let ((app (win:native-window-app win)))
        (when (and backend (not (eq backend (hn-app-backend app))))
          (setf (hn-app-backend app) backend)
          (hn-app-select-feed app feed :force t)))
      win)))

(define-command generix.front-panel::open-hacker-news ((object presentation-object)) ()
  "Open or focus the native Hacker News Desktop Reader."
  (declare (ignore object))
  (open-hacker-news))
