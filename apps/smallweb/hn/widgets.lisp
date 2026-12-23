;;;; Folio Hacker News list and discussion widgets.
(in-package #:generix.folio-hn)

(defparameter +depth-bar-dark+
  #(#xE06C28FF #x6EC8E8FF #x95D68DFF #xE6B86AFF #xD492E8FF #x8AA8F2FF))

(defparameter +depth-bar-light+
  #(#xB84B10FF #x0E6B8AFF #x1E7538FF #x9E6700FF #x7A3299FF #x264BB5FF))

(defun %depth-bar-color (theme depth)
  (let ((pal (if (theme-well-light-p theme) +depth-bar-light+ +depth-bar-dark+)))
    (svref pal (mod (max 0 depth) (length pal)))))

(defun %splice-object-to-repl (obj)
  "Insert the item ID in Workbench without assuming a global backend."
  (let* ((id (typecase obj (hn-story (story-id obj)) (hn-comment (comment-id obj))))
         (pkg (find-package :generix.workbench))
         (open-sym (and pkg (find-symbol "OPEN-WORKBENCH-SHELL" pkg))))
    (when (and (or (typep id '(integer 1 *)) (lobster-item-p id) (typep obj 'lemmy-item)) open-sym (find-command open-sym))
      (let ((w (ignore-errors (invoke-command open-sym nil))))
        (when w
          (let* ((wapp (win:native-window-app w))
                 (shell-fn (find-symbol "SHELL-MODEL" pkg))
                 (model (and shell-fn (fboundp shell-fn) (funcall shell-fn wapp)))
                 (field (and model (generix.shell::shell-field model))))
            (when field
              (ui-text-insert field (prin1-to-string id))
              (setf (generix.shell:shell-app-input-buffer model) (ui-value field))
              (ui-focus (ui-app-root wapp) field)
              w)))))))

;;; ---------------------------------------------------------------------------
;;; 2. Story List Widget (HN-STORY-LIST): one line per post, or titles over details
;;; ---------------------------------------------------------------------------

;; A new name, because a live update cannot change the layout of the earlier HN-STORY-ROW.
(defstruct (index-row (:conc-name srow-))
  story reply saved-p read-p boost delta
  from                                  ; what tells this post apart: community, author or site
  (lines nil) (footer "") (origin "")
  (score "") (score-w 0 :type fixnum) (replies "") (replies-w 0 :type fixnum) (age "") (age-w 0 :type fixnum)
  (boost-w 0 :type fixnum) (top 0 :type fixnum) (height 0 :type fixnum))

(defclass hn-story-list (ui-node)
  ((rows :initform #() :accessor s-list-rows)
   (selected-index :initform 0 :accessor s-list-selected-index)
   (hovered-index :initform -1 :accessor s-list-hovered-index)
   (width :initform -1 :accessor rows-width)
   (generation :initform nil :accessor rows-generation)
   (total-h :initform 0 :accessor rows-height)
   (on-select :initarg :on-select :initform nil :accessor s-list-on-select))
  (:default-initargs :focusable-p t :min-w 100 :min-h 1)
  (:documentation "Posts or saved replies. A wide list is a table with one line per post. A narrow one wraps titles."))

(defun row-object (row) (or (srow-reply row) (srow-story row)))
(defun item-id (item) (if (typep item 'hn-comment) (comment-id item) (story-id item)))

(defun hn-story-list-selected (widget)
  (let ((rows (s-list-rows widget))
        (idx (s-list-selected-index widget)))
    (when (and (<= 0 idx) (< idx (length rows)))
      (row-object (svref rows idx)))))

(defmethod f::selected-span ((w hn-story-list))
  (let ((rows (s-list-rows w)) (i (s-list-selected-index w)))
    (when (< -1 i (length rows))
      (values (+ (ui-y w) (srow-top (svref rows i))) (srow-height (svref rows i))))))

(declaim (ftype function post-origin))
(defun hn-story-list-rebuild-cache (widget stories &key keep-story-id replies by-author)
  "Cache the current listing and preserve its selected item across refresh."
  (let* ((n (length stories)) (vec (make-array n)) (new-sel 0))
    (loop for s in stories for i from 0 for reply = (pop replies)
          for tag = (story-boost-tag s) for delta = (story-new-comments-delta s) do
      (when (equal (item-id (or reply s)) keep-story-id) (setf new-sel i))
      (setf (svref vec i)
            (make-index-row :story s :reply reply :from (if by-author (story-by s) (post-origin s reply))
                               :boost (when tag (format nil "[~A]" tag))
                               :delta (when (plusp delta) (format nil "+~D new" delta))
                               :saved-p (story-saved-p s) :read-p (story-read-p s))))
    (setf (rows-width widget) -1)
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
          (funcall (s-list-on-select widget) (row-object (svref rows clamped))))
        clamped))))

(defmethod ui-pointer-action ((w hn-story-list) (button (eql 272)))
  (values :select "Open story or saved reply"))
(defmethod ui-pointer-action ((w hn-story-list) (button (eql 274)))
  (values :splice "Splice item ID into Workbench REPL"))
(defmethod ui-pointer-action ((w hn-story-list) (button (eql 273)))
  (values :inspect "Inspect story or saved reply"))

(defun row-at-y (w y)
  (let ((rows (s-list-rows w)))
    (dotimes (i (length rows) -1)
      (let ((row (svref rows i)))
        (when (and (<= (srow-top row) y) (< y (+ (srow-top row) (srow-height row)))) (return i))))))

(defmethod ui-handle-pointer ((w hn-story-list) phase x y button mods)
  (declare (ignore x mods))
  (let* ((rows (s-list-rows w)) (idx (row-at-y w (- y (ui-y w)))))
    (case phase
      (:motion
       (unless (= idx (s-list-hovered-index w))
         (setf (s-list-hovered-index w) idx)
         (ui-invalidate w))
       t)
      (:press
       (unless (minusp idx)
         (let ((story (row-object (svref rows idx))))
           (cond
             ((= button 272)
              (hn-story-list-select-index w idx :notify t)
              t)
             ((or (sensitive-p (srow-story (svref rows idx))) (reply-warning story))
              ;; A secondary click must go through the same reveal step.
              (hn-story-list-select-index w idx :notify t)
              t)
             ((= button 274)
              (%splice-object-to-repl story)
              t)
             ((= button 273)
              (f::inspect-presentation story)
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
  ((all-comments :initform nil :accessor ctree-all-comments)
   (blocks :initform #() :accessor ctree-blocks)
   (selected-index :initform 0 :accessor ctree-selected-index)
   (cached-width :initform -1 :accessor ctree-cached-width)
   (cached-gen :initform nil :accessor ctree-cached-gen)
   (line-h :initform 18 :accessor ctree-line-h)
   (total-h :initform 120 :accessor ctree-total-h)
   ;; (key label width) actions, drawn on the header line of the selected reply.
   (actions :initform nil :accessor ctree-actions)
   (hot :initform nil :accessor ctree-hot)
   (on-action :initarg :on-action :initform nil :accessor ctree-on-action)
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

(defun row-title (row)
  (let ((s (srow-story row)) (c (srow-reply row)))
    (cond ((and (sensitive-p s) (typep s 'lemmy-story)) "NSFW - open to reveal")
          ((sensitive-p s) (story-title s)) (c (reply-preview c)) (t (story-title s)))))

(defun post-origin (s c)
  "Return the community, author or site of post S, or the author of its saved reply C."
  (typecase s
    (mastodon-story (f::cat "@" (if c (comment-by c) (story-by s))))
    (lemmy-story (if c (comment-by c) (lemmy-community s)))
    (t (cond (c (comment-by c))
             ((typep s 'lobster-story) (format nil "~A   ~{#~A~^ ~}" (story-domain s) (story-tags s)))
             (t (or (f::nonempty (story-domain s)) (story-by s)))))))

(defun row-details (row)
  (let ((s (srow-story row)) (c (srow-reply row)))
    (cond (c (if (sensitive-p s) "Saved reply" (story-title s)))
          (t (format nil "~:[~;* ~]~@[~A ~]~@[~A ~]~:[~D · ~;~*~]~D repl~:@P~@[ · ~A~] · ~@[boosted by @~A · ~]~A"
                     (srow-saved-p row) (srow-boost row) (srow-delta row)
                     (typep s 'mastodon-story) (story-score s) (story-descendants s)
                     (f::nonempty (hn-format-age (story-time s)))
                     (when (typep s 'mastodon-story) (boosted-by s))
                     ;; The index and the open post name the server. Here it would push out the name.
                     (subseq (srow-from row) 0
                             (and (typep s 'federated-item) (position #\@ (srow-from row) :start 1))))))))

(defun row-face (row) (if (srow-read-p row) :ui :ui-bold))

(defun fit-row (row width)
  (let* ((label (row-title row)) (title (f::one-line label)) (s (srow-story row)))
    (if (f::table-p width)
        (multiple-value-bind (points replies left source age) (f::index-columns width)
          (declare (ignore points replies))
          (let* ((boost (srow-boost row)) (bw (if boost (+ 8 (measure-text boost :font :mono-small)) 0)))
            (flet ((wide (text) (measure-text text :font :mono-small)))
              (setf (srow-boost-w row) bw
                    (srow-lines row) (list (f::fit-label title (- source left bw 14) :font (row-face row)))
                    (srow-score row) (if (typep s 'mastodon-story) "" (princ-to-string (story-score s)))
                    (srow-replies row) (format nil "~@[~A  ~]~D"
                                               (when (srow-delta row) (format nil "+~D" (story-new-comments-delta s)))
                                               (story-descendants s))
                    (srow-age row) (hn-format-age (story-time s))
                    (srow-score-w row) (wide (srow-score row))
                    (srow-replies-w row) (wide (srow-replies row))
                    (srow-age-w row) (wide (srow-age row))
                    (srow-origin row) (f::fit-label (f::cat (if (srow-saved-p row) "* " "") (srow-from row))
                                                    (- age source (srow-age-w row) 14))
                    (srow-footer row) ""
                    (srow-height row) (f::line-height*)))))
        (let ((lines (f::two-lines title (- width 26) :ui-bold)))
          (setf (srow-lines row) lines
                (srow-footer row) (f::fit-label (row-details row) (- width 26))
                (srow-height row) (f::compact-height (length lines)))))))

;; Reflow on resize or font change, never in the steady-state paint path.
(defmethod ui-measure ((w hn-story-list) width height)
  (declare (ignore height))
  (unless (and (= width (rows-width w)) (eql (theme-generation) (rows-generation w)))
    (setf (rows-width w) width (rows-generation w) (theme-generation))
    (let ((y 0))
      (loop for row across (s-list-rows w) do
        (fit-row row width)
        (setf (srow-top row) y)
        (incf y (srow-height row)))
      (setf (rows-height w) y)))
  (values (max (ui-min-w w) width) (max (ui-min-h w) (rows-height w))))

(defmethod ui-render ((w hn-story-list) canvas theme root)
  (let* ((x (ui-draw-x w root)) (y (ui-draw-y w root)) (width (ui-w w)) (table (f::table-p width))
         (hover (if (eq w (ui-hovered-node root)) (s-list-hovered-index w) -1))
         (accent (theme-semantic-fg theme :accent)) (muted (theme-semantic-fg theme :muted))
         (fg (theme-well-fg theme)) (rule (theme-rule-muted theme)))
    (multiple-value-bind (points replies left source age) (f::index-columns width)
      (loop for row across (s-list-rows w) for i from 0
            for top = (+ y (srow-top row)) for h = (srow-height row)
            for selected = (= i (s-list-selected-index w))
            for ink = (if (and (srow-read-p row) (not selected)) muted fg)
            for face = (row-face row) do
        (with-widget-clip (canvas x top width h)
          (when (or selected (= i hover)) (canvas-fill-rect canvas x top width h (theme-well-dim-bg theme)))
          (when selected (canvas-fill-rect canvas x top 3 h accent))
          (if table
              (let ((ty (f::text-top top h)))
                (canvas-draw-text canvas (srow-score row) (- (+ x points) (srow-score-w row)) ty muted :font :mono-small)
                (canvas-draw-text canvas (srow-replies row) (- (+ x replies) (srow-replies-w row)) ty
                                  (if (srow-delta row) accent muted) :font :mono-small)
                (when (srow-boost row)
                  (canvas-draw-text canvas (srow-boost row) (+ x left) ty accent :font :mono-small))
                (canvas-draw-text canvas (first (srow-lines row)) (+ x left (srow-boost-w row)) ty ink :font face)
                (canvas-draw-text canvas (srow-origin row) (+ x source) ty muted :font :mono-small)
                (canvas-draw-text canvas (srow-age row) (- (+ x age) (srow-age-w row)) ty muted :font :mono-small))
              (let ((ty (+ top 5)))
                (dolist (line (srow-lines row))
                  (canvas-draw-text canvas line (+ x 12) ty ink :font face)
                  (incf ty (f::title-step)))
                (canvas-draw-text canvas (srow-footer row) (+ x 12) ty muted :font :mono-small)))
          (canvas-fill-rect canvas x (+ top h -1) width 1 rule))))))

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
                  (dolist (wl (f::wrap-line trimmed (max 60 (- max-w 12)) :mono-small))
                    (push wl lines)
                    (push t flags)))
                (dolist (wl (f::wrap-line raw-line max-w :ui))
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
         (y 8))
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
               (avail-w (max 48 (- w indent 22)))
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
          (when (and keep-comment-id (equal (comment-id c) keep-comment-id))
            (setf new-sel i))
          (multiple-value-bind (lines flags)
              (if collapsed
                  (values #() #())
                  (%wrap-comment-body (reply-display-text c) avail-w))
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
            (ctree-total-h widget) (max 80 (+ y 12))))))

(defun set-tree-actions (tree actions)
  "Offer (key label) ACTIONS on the selected reply. The first ones win when space is short."
  (unless (and (= (length actions) (length (ctree-actions tree)))
               (every (lambda (a b) (and (eq (first a) (first b)) (equal (second a) (second b))))
                      actions (ctree-actions tree)))
    (setf (ctree-actions tree)
          (loop for (key label) in actions
                collect (list key label (+ 12 (measure-text label :font :mono-small)))))
    (ui-invalidate tree)))

(defun header-end (block)
  "Return the x offset after the author, age and hidden count of BLOCK."
  (+ 10 (* (cblk-depth block) 16) 7 (cblk-fold-w block) (cblk-author-w block)
     (if (cblk-op-p block) 34 0) (cblk-age-w block) (cblk-hidden-w block)))
(defun actions-start (tree block)
  "Return the x offset of the first action beside BLOCK's header and the number that fit."
  (let ((room (- (ui-w tree) 10 (header-end block) 8)) (used 0) (count 0))
    (dolist (action (ctree-actions tree))
      (when (> (+ used (third action)) room) (return))
      (incf used (third action)) (incf count))
    (values (- (ui-w tree) 10 used) count)))
(defun action-at (tree rel-x rel-y)
  (let* ((blocks (ctree-blocks tree)) (i (ctree-selected-index tree))
         (block (when (< -1 i (length blocks)) (svref blocks i))))
    (when (and block (<= 0 (- rel-y (cblk-y-offset block)) 21))
      (multiple-value-bind (x count) (actions-start tree block)
        (loop for action in (ctree-actions tree) repeat count do
          (when (<= x rel-x (+ x (third action) -1)) (return (first action)))
          (incf x (third action)))))))

(defun refresh-folds (tree comment)
  ;; Only a user edit needs another layout. Measuring both possible scrollbar
  ;; widths must not keep scheduling a new layout on every idle frame.
  (hn-comment-tree-rebuild tree :keep-comment-id (comment-id comment))
  (ui-invalidate tree :layout t))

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
         (muted (theme-semantic-fg theme :muted))
         (kw-fg (theme-semantic-fg theme :kw))
         (accent (theme-semantic-fg theme :accent))
         (str-fg (theme-semantic-fg theme :str))
         (warn-bg (theme-warn-bg theme))
         (warn-fg (auto-contrast-fg warn-bg))
         (hair (theme-hairline theme))
         (lh (ctree-line-h w))
         (focused (eq w (ui-focused-node root)))
         (sel (ctree-selected-index w))
         (blocks (ctree-blocks w))
         (count (length blocks)))
    (canvas-fill-rect c x y ww wh well-bg)
    (when (zerop count)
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
                              (if (and selected-p focused) accent (%depth-bar-color theme depth)))
            ;; Comment header line: [v]/[>] fold, author, [OP], age, [+N] hidden
            (let ((hx (+ x indent 7))
                  (hy (+ by 4)))
              (canvas-draw-text c (cblk-fold-str blk) hx hy muted :font :mono-small)
              (incf hx (cblk-fold-w blk))
              (canvas-draw-text c (cblk-author-str blk) hx (- hy 1)
                                (if (cblk-op-p blk) accent kw-fg) :font :mono-bold)
              (incf hx (cblk-author-w blk))
              (when (cblk-op-p blk)
                (canvas-fill-rect c hx (- hy 2) 28 16 accent)
                (canvas-draw-text c "OP" (+ hx 6) hy (auto-contrast-fg accent) :font :mono-small)
                (incf hx 34))
              (when (plusp (cblk-age-w blk))
                (canvas-draw-text c (cblk-age-str blk) hx hy muted :font :mono-small)
                (incf hx (cblk-age-w blk)))
              (when (cblk-hidden-str blk)
                (let ((hw (cblk-hidden-w blk)))
                  (canvas-fill-rect c hx (- hy 2) hw 16 warn-bg)
                  (canvas-draw-text c (cblk-hidden-str blk) (+ hx 4) hy warn-fg :font :mono-small)))
              (when selected-p
                (multiple-value-bind (left count) (actions-start w blk)
                  (loop for (key label width) in (ctree-actions w) repeat count do
                    (let ((hot (and (eq key (ctree-hot w)) (eq w (ui-hovered-node root)))))
                      (canvas-draw-text c label (+ x left 6) hy (if hot accent fg) :font :mono-small)
                      (when hot (canvas-fill-rect c (+ x left 6) (+ by 18) (- width 12) 1 accent)))
                    (incf left width)))))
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
  (when (eq phase :motion)
    (let ((hot (action-at w (- x (ui-x w)) (- y (ui-y w)))))
      (unless (eq hot (ctree-hot w)) (setf (ctree-hot w) hot) (ui-invalidate w)))
    (return-from ui-handle-pointer t))
  (when (eq phase :press)
    (let* ((rel-x (- x (ui-x w)))
           (rel-y (- y (ui-y w)))
           (idx (%comment-block-at-y w rel-y))
           (action (when (= button 272) (action-at w rel-x rel-y))))
      (when (and action (ctree-on-action w))
        (ui-play-sound :click)
        (funcall (ctree-on-action w) action)
        (return-from ui-handle-pointer t))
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
               (refresh-folds w comment)
               (ui-play-sound :click))
             t)
            ((and (reply-warning comment) (not (reply-revealed-p comment)))
             (hn-comment-tree-select-index w idx :notify t)
             t)
            ((= button 274)
             (%splice-object-to-repl comment)
             t)
            ((= button 273)
             (f::inspect-presentation comment)
             t)))))))
