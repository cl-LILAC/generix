;;;; Reusable syntax-highlighted unified diff widget (generix.ui:ui-diff-view).
;;;;
;;;; Features:
;;;;  - Pre-baked display rows, pre-formatted gutter strings, pre-sliced syntax
;;;;    spans, and pre-measured intraline word-diff highlight rects -> strictly
;;;;    0 B allocation on steady-state ui-render frames!
;;;;  - Uses generix.theme:theme-diff-* tokens across all 8 Generix themes.
;;;;  - Collapsible hunks (TAB / click header / Shift+TAB all), j/k/n/p/[/]/g/G
;;;;    navigation, Evil Visual line selection (v / V / Esc), mouse wheel scroll,
;;;;    and live presentation hit-testing (git-hunk / git-file-diff).
;;;;  - Reusable across Git Workbench, Side2 Reviewer/Chat, and Epoch diffs.

(in-package #:generix.ui)

;;; ---------------------------------------------------------------------------
;;; 1. Coercion Protocol & Pre-Baked Display Row Structures
;;; ---------------------------------------------------------------------------

(defgeneric ui-diff-coerce-file (object)
  (:documentation "Convert OBJECT into a normalized file-diff plist for UI-DIFF-VIEW.
The plist supports :PATH, :OLD-PATH, :STATUS, :LANGUAGE, :STAGED-P, :BINARY-P,
:TRUNCATED-P, :ADDED, :DELETED, :OBJECT, :PTYPE, and :HUNKS (a list of hunk
plists with :HEADER, :CONTEXT, :OLD-START, :OLD-COUNT, :NEW-START, :NEW-COUNT,
:ADDED, :DELETED, :COLLAPSED-P, :OBJECT, :PTYPE, and :LINES)."))

(defmethod ui-diff-coerce-file ((spec list))
  spec)

(defstruct (diff-paint-span (:conc-name dps-))
  "One pre-sliced, pre-measured syntax token run for 0 B steady-state rendering."
  (x-off 0 :type fixnum)
  (text "" :type simple-string)
  (color 0 :type (unsigned-byte 32)))

(defstruct (diff-baked-row (:conc-name dbr-))
  "One flat pre-baked visible row inside UI-DIFF-VIEW (0 B read in ui-render)."
  (kind :ctx :type keyword) ; :file-hdr :hunk-hdr :ctx :add :del :notice
  (file-idx -1 :type fixnum)
  (hunk-idx -1 :type fixnum)
  (line-idx -1 :type fixnum)
  (old-no 0 :type fixnum)
  (new-no 0 :type fixnum)
  (old-no-str "" :type simple-string)
  (new-no-str "" :type simple-string)
  (sign-str " " :type simple-string)
  (header-left "" :type simple-string)
  (header-right "" :type simple-string)
  (header-right-w 0 :type fixnum)
  (spans #() :type simple-vector)
  (word-rects #() :type simple-vector) ; flat #(x0 w0 x1 w1 ...) fixnums
  (object nil)
  (ptype nil)
  (file-path "" :type simple-string))

(defstruct (diff-sbs-row (:conc-name dsr-))
  "One pre-baked side-by-side display row pairing an old (LEFT) and new (RIGHT)
DIFF-BAKED-ROW, or a full-width SPAN-ROW (:file-hdr, :hunk-hdr, :notice)."
  (span-row nil)
  (left nil)
  (right nil))

;;; ---------------------------------------------------------------------------
;;; 2. UI-DIFF-VIEW Widget Class
;;; ---------------------------------------------------------------------------

(defconstant +diff-gutter-old-w+ 44)
(defconstant +diff-gutter-new-w+ 44)
(defconstant +diff-gutter-sign-w+ 18)
(defconstant +diff-gutter-total-w+ 108)
(defconstant +diff-sbs-gutter-w+ 60)
(defconstant +diff-sbs-min-w+ 760)
(defconstant +diff-scrollbar-w+ 10)

(defclass ui-diff-view (ui-node)
  ((files :initarg :files :initform nil :reader diff-view-files
          :documentation "List of file-diff objects or plists currently displayed.")
   (mode :initarg :mode :initform :unified :reader diff-view-mode
         :documentation "Diff layout mode keyword: :UNIFIED or :SIDE-BY-SIDE (auto-falls back below 760px).")
   (normalized-files :initform #() :accessor %dv-norm-files)
   (collapsed-table :initform (make-hash-table :test #'equal) :reader %dv-collapsed)
   (rows :initform #() :accessor %dv-rows)
   (sbs-rows :initform #() :accessor %dv-sbs-rows)
   (row-h :initform 19 :accessor %dv-row-h)
   (scroll-y :initform 0 :accessor ui-scroll-y)
   (cursor-row :initform 0 :accessor diff-view-cursor-row
               :documentation "Zero-based index of the active cursor row in the diff view.")
   (hovered-row :initform -1 :accessor %dv-hovered-row)
   (visual-anchor :initform nil :accessor %dv-visual-anchor)
   (empty-text :initarg :empty-text :initform "No diff to display." :accessor diff-view-empty-text
               :documentation "Placeholder caption shown when no diff files or hunks are loaded.")
   (baked-dirty-p :initform t :accessor %dv-dirty-p)
   (baked-theme :initform nil :accessor %dv-baked-theme)
   (baked-tgen :initform -1 :accessor %dv-baked-tgen)
   (baked-scale-fp :initform 0 :accessor %dv-baked-scale-fp)
   (on-activate :initarg :on-activate :initform nil :accessor diff-view-on-activate
                :documentation "Optional callback (fn view row-object file-path target-line-1based) invoked on Enter.")
   (on-stage :initarg :on-stage :initform nil :accessor diff-view-on-stage
             :documentation "Optional callback (fn view hunk-object selected-line-indices file-object) invoked on `s`.")
   (on-unstage :initarg :on-unstage :initform nil :accessor diff-view-on-unstage
               :documentation "Optional callback (fn view hunk-object selected-line-indices file-object) invoked on `u`.")
   (on-discard :initarg :on-discard :initform nil :accessor diff-view-on-discard
               :documentation "Optional callback (fn view hunk-object selected-line-indices file-object) invoked on `x`.")
   (on-cursor-change :initarg :on-cursor-change :initform nil :accessor diff-view-on-cursor-change
                     :documentation "Optional callback (fn view row-object) invoked when cursor moves."))
  (:default-initargs :focusable-p t :weight 1 :min-w 200 :min-h 120)
  (:documentation "Reusable syntax-highlighted unified diff viewer with collapsible hunks,
intraline word-diff highlights, Evil visual line selection, and 0 B steady-state rendering."))

(eval-when (:load-toplevel :execute)
  (let ((cls (find-class 'ui-diff-view nil)))
    (when cls
      (dolist (slot (sb-mop:class-direct-slots cls))
        (let ((doc (documentation slot t)))
          (when doc
            (dolist (reader (sb-mop:slot-definition-readers slot))
              (unless (documentation reader 'function)
                (setf (documentation reader 'function) doc)))))))))

(defun %dv-sbs-active-p (view)
  (and (eq :side-by-side (diff-view-mode view))
       (>= (ui-w view) +diff-sbs-min-w+)
       (plusp (length (%dv-sbs-rows view)))))

(defmethod (setf diff-view-mode) (mode (view ui-diff-view))
  "Set VIEW's display mode to :UNIFIED or :SIDE-BY-SIDE, resetting scroll/visual state cleanly."
  (check-type mode (member :unified :side-by-side))
  (unless (eq mode (slot-value view 'mode))
    (setf (slot-value view 'mode) mode
          (%dv-visual-anchor view) nil
          (diff-view-cursor-row view) 0
          (ui-scroll-y view) 0)
    (ui-invalidate view))
  mode)

(defun diff-view-toggle-mode (view)
  "Toggle VIEW between :UNIFIED and :SIDE-BY-SIDE diff display modes."
  (setf (diff-view-mode view)
        (if (eq :side-by-side (diff-view-mode view)) :unified :side-by-side)))

(defun diff-view-row-count (view)
  "Return the number of currently visible baked display rows in VIEW."
  (if (%dv-sbs-active-p view)
      (length (%dv-sbs-rows view))
      (length (%dv-rows view))))

(defun %dv-logical-row-at (view idx)
  "Return the primary DIFF-BAKED-ROW at visible index IDX (handles both unified and SBS)."
  (if (%dv-sbs-active-p view)
      (let ((srows (%dv-sbs-rows view)))
        (when (and (<= 0 idx) (< idx (length srows)))
          (let ((sr (svref srows idx)))
            (or (dsr-span-row sr) (dsr-right sr) (dsr-left sr)))))
      (let ((rows (%dv-rows view)))
        (when (and (<= 0 idx) (< idx (length rows)))
          (svref rows idx)))))

(defun diff-view-visual-p (view)
  "Return T when Evil visual line-selection mode is active in VIEW."
  (not (null (%dv-visual-anchor view))))

(defun diff-view-clear-visual (view)
  "Clear any active visual line selection in VIEW."
  (when (%dv-visual-anchor view)
    (setf (%dv-visual-anchor view) nil)
    (ui-invalidate view))
  view)

(defun %dv-mark-dirty (view)
  (setf (%dv-dirty-p view) t)
  (ui-invalidate view))

(defmethod (setf diff-view-files) (files (view ui-diff-view))
  "Replace the file diffs displayed by VIEW, resetting scroll and visual selection."
  (setf (slot-value view 'files) files
        (%dv-norm-files view) (coerce (mapcar #'ui-diff-coerce-file files) 'simple-vector)
        (ui-scroll-y view) 0
        (diff-view-cursor-row view) 0
        (%dv-hovered-row view) -1
        (%dv-visual-anchor view) nil)
  (clrhash (%dv-collapsed view))
  ;; Honor initial :collapsed-p on any hunk
  (let ((nfiles (%dv-norm-files view)))
    (dotimes (fi (length nfiles))
      (let ((hunks (getf (svref nfiles fi) :hunks)))
        (loop for h in hunks for hi from 0 do
          (when (getf h :collapsed-p)
            (setf (gethash (cons fi hi) (%dv-collapsed view)) t))))))
  (%dv-mark-dirty view)
  files)

(defmethod initialize-instance :after ((view ui-diff-view) &key files)
  (when files
    (setf (diff-view-files view) files)))

;;; ---------------------------------------------------------------------------
;;; 3. Minimal Built-in Unified Text Parser (for Epoch / Side2 standalone use)
;;; ---------------------------------------------------------------------------

(defun %dv-split-lines (text)
  (if (or (null text) (zerop (length text)))
      nil
      (let ((len (length text)) (start 0) (out nil))
        (loop while (<= start len) do
          (let* ((nl (position #\Newline text :start start))
                 (end (or nl len))
                 (clean (if (and (> end start) (char= #\Return (char text (1- end)))) (1- end) end)))
            (unless (and (null nl) (= start len))
              (push (subseq text start clean) out))
            (if nl (setf start (1+ nl)) (return))))
        (nreverse out))))

(defun %dv-parse-simple-hunk-hdr (line)
  (when (and (>= (length line) 7) (string= line "@@ -" :end1 4))
    (let ((close (search " @@" line :start2 4)))
      (when close
        (let* ((mid (subseq line 4 close))
               (plus (position #\+ mid)))
          (when plus
            (flet ((pair (s)
                     (let ((c (position #\, s)))
                       (if c
                           (values (parse-integer s :end c :junk-allowed t)
                                   (parse-integer s :start (1+ c) :junk-allowed t))
                           (values (parse-integer s :junk-allowed t) 1)))))
              (multiple-value-bind (os oc) (pair (string-trim '(#\Space) (subseq mid 0 plus)))
                (multiple-value-bind (ns nc) (pair (string-trim '(#\Space) (subseq mid (1+ plus))))
                  (when (and os oc ns nc)
                    (values os oc ns nc
                            (let ((tail (+ close 3)))
                              (if (< tail (length line))
                                  (string-left-trim '(#\Space) (subseq line tail))
                                  "")))))))))))))

(defun diff-view-set-unified-text (view text &key path language staged-p)
  "Parse raw unified diff TEXT directly into VIEW without requiring generix/git-core.
Useful for Epoch generation comparisons and Side2 inline diff previews."
  (let ((lines (%dv-split-lines (or text "")))
        (files nil)
        (cur-path path)
        (cur-old nil)
        (cur-hunks nil)
        (cur-hunk nil)
        (cur-hlines nil)
        (cur-add 0) (cur-del 0)
        (f-add 0) (f-del 0)
        (old-ln 0) (new-ln 0))
    (labels ((flush-hunk ()
               (when cur-hunk
                 (setf (getf cur-hunk :lines) (coerce (nreverse cur-hlines) 'simple-vector)
                       (getf cur-hunk :added) cur-add
                       (getf cur-hunk :deleted) cur-del)
                 (incf f-add cur-add)
                 (incf f-del cur-del)
                 (push cur-hunk cur-hunks)
                 (setf cur-hunk nil cur-hlines nil cur-add 0 cur-del 0)))
             (flush-file ()
               (flush-hunk)
               (when (or cur-hunks cur-path)
                 (let ((eff-path (or cur-path cur-old "(diff)")))
                   (push (list :path eff-path
                               :old-path cur-old
                               :status :modified
                               :language (or language (generix.syntax:detect-language eff-path))
                               :staged-p staged-p
                               :added f-add :deleted f-del
                               :hunks (nreverse cur-hunks))
                         files))
                 (setf cur-path nil cur-old nil cur-hunks nil f-add 0 f-del 0))))
      (dolist (line lines)
        (cond
          ((uiop:string-prefix-p "diff --git " line)
           (when (or cur-hunks cur-path) (flush-file))
           (let ((sep (search " b/" line :start2 11)))
             (when sep
               (setf cur-old (subseq line 13 sep)
                     cur-path (subseq line (+ sep 3))))))
          ((and (null cur-hunk) (uiop:string-prefix-p "--- " line))
           (let ((p (subseq line 4)))
             (setf cur-old (cond ((string= p "/dev/null") nil)
                                 ((uiop:string-prefix-p "a/" p) (subseq p 2))
                                 (t p)))))
          ((and (null cur-hunk) (uiop:string-prefix-p "+++ " line))
           (let ((p (subseq line 4)))
             (setf cur-path (cond ((string= p "/dev/null") nil)
                                  ((uiop:string-prefix-p "b/" p) (subseq p 2))
                                  (t p)))))
          ((uiop:string-prefix-p "@@ -" line)
           (flush-hunk)
           (multiple-value-bind (os oc ns nc hdr) (%dv-parse-simple-hunk-hdr line)
             (when os
               (setf old-ln os new-ln ns
                     cur-hunk (list :old-start os :old-count oc
                                    :new-start ns :new-count nc
                                    :header hdr)))))
          (cur-hunk
           (cond
             ((string= line "\\ No newline at end of file") nil)
             ((and (plusp (length line)) (char= #\+ (char line 0)))
              (push (list :add (subseq line 1) nil new-ln nil) cur-hlines)
              (incf new-ln) (incf cur-add))
             ((and (plusp (length line)) (char= #\- (char line 0)))
              (push (list :del (subseq line 1) old-ln nil nil) cur-hlines)
              (incf old-ln) (incf cur-del))
             (t
              (let ((txt (if (and (plusp (length line)) (char= #\Space (char line 0)))
                             (subseq line 1) line)))
                (push (list :ctx txt old-ln new-ln nil) cur-hlines)
                (incf old-ln) (incf new-ln)))))))
      (flush-file))
    (setf (diff-view-files view) (nreverse files))
    view))

;;; ---------------------------------------------------------------------------
;;; 4. Pre-Baking Pipeline (Runs ONLY on Data / Fold / Theme / Scale Change)
;;; ---------------------------------------------------------------------------

(defun %dv-syntax-color (kind theme)
  (case kind
    ((:keyword :directive)                      (theme-syn-def theme))
    ((:function :constant :heading :link :bold) (theme-syn-kw theme))
    ((:type :number :checkbox-open)             (theme-syn-num theme))
    ((:string :checkbox-done)                   (theme-syn-str theme))
    (:comment                                   (theme-syn-com theme))
    ((:operator :punctuation)                   (theme-muted-fg theme))
    (otherwise                                  (theme-well-fg theme))))

(defun %dv-format-lineno (n)
  (if (and (integerp n) (plusp n))
      (format nil "~4D" n)
      "    "))

(defun %dv-bake-code-spans (canvas text raw-spans theme)
  "Pre-slice TEXT into simple-strings with pre-measured pixel offsets (0 B in ui-render)."
  (if (zerop (length text))
      #()
      (let ((out (make-array (max 1 (length raw-spans)) :adjustable t :fill-pointer 0))
            (x-px 0))
        (if raw-spans
            (dolist (sp raw-spans)
              (destructuring-bind (a z kind) sp
                (when (< a z)
                  (let* ((chunk (subseq text a z))
                         (cw (canvas-measure-text canvas chunk :font :mono-small))
                         (col (%dv-syntax-color kind theme)))
                    (vector-push-extend (make-diff-paint-span :x-off x-px :text chunk :color col) out)
                    (incf x-px cw)))))
            (vector-push-extend (make-diff-paint-span :x-off 0 :text (coerce text 'simple-string)
                                                      :color (theme-well-fg theme))
                                out))
        (coerce out 'simple-vector))))

(defun %dv-bake-word-rects (canvas text word-ranges)
  "Pre-measure intraline word-diff (START . END) column pairs into flat #(x0 w0 ...) fixnum vector."
  (if (or (null word-ranges) (zerop (length text)))
      #()
      (let ((len (length text))
            (out (make-array (* 2 (length word-ranges)) :adjustable t :fill-pointer 0)))
        (dolist (r word-ranges)
          (let* ((a (max 0 (min len (car r))))
                 (b (max a (min len (cdr r)))))
            (when (< a b)
              (let ((x0 (if (zerop a) 0 (canvas-measure-text canvas (subseq text 0 a) :font :mono-small)))
                    (w (canvas-measure-text canvas (subseq text a b) :font :mono-small)))
                (when (plusp w)
                  (vector-push-extend x0 out)
                  (vector-push-extend w out))))))
        (coerce out 'simple-vector))))

(defun %dv-bake-sbs-rows (unified-vec)
  "Pair contiguous :DEL and :ADD runs in UNIFIED-VEC into a flat vector of DIFF-SBS-ROWs."
  (let* ((n (length unified-vec))
         (out (make-array n :adjustable t :fill-pointer 0))
         (i 0))
    (loop while (< i n) do
      (let* ((r (svref unified-vec i))
             (kind (dbr-kind r)))
        (case kind
          ((:file-hdr :hunk-hdr :notice)
           (vector-push-extend (make-diff-sbs-row :span-row r) out)
           (incf i))
          (:ctx
           (vector-push-extend (make-diff-sbs-row :left r :right r) out)
           (incf i))
          (:del
           (let ((d0 i))
             (loop while (and (< i n) (eq :del (dbr-kind (svref unified-vec i)))) do (incf i))
             (let ((d1 i) (a0 i))
               (loop while (and (< i n) (eq :add (dbr-kind (svref unified-vec i)))) do (incf i))
               (let* ((a1 i)
                      (dn (- d1 d0))
                      (an (- a1 a0))
                      (m (max dn an)))
                 (dotimes (k m)
                   (vector-push-extend
                    (make-diff-sbs-row
                     :left (when (< k dn) (svref unified-vec (+ d0 k)))
                     :right (when (< k an) (svref unified-vec (+ a0 k))))
                    out))))))
          (:add
           (vector-push-extend (make-diff-sbs-row :left nil :right r) out)
           (incf i)))))
    (coerce out 'simple-vector)))

(defun %dv-bake-rows (view canvas theme)
  "Rebuild VIEW's flat pre-baked row vector for THEME and CANVAS scale."
  (multiple-value-bind (_cw ch _asc) (font-metrics :font :mono-small)
    (declare (ignore _cw _asc))
    (setf (%dv-row-h view) (max 17 (+ ch 4))))
  (let* ((nfiles (%dv-norm-files view))
         (collapsed (%dv-collapsed view))
         (rows (make-array 64 :adjustable t :fill-pointer 0)))
    (if (zerop (length nfiles))
        (vector-push-extend
         (make-diff-baked-row :kind :notice
                              :header-left (coerce (or (diff-view-empty-text view) "") 'simple-string))
         rows)
        (dotimes (fi (length nfiles))
          (let* ((fspec (svref nfiles fi))
                 (path (or (getf fspec :path) (getf fspec :old-path) "(unknown)"))
                 (old-path (getf fspec :old-path))
                 (status (or (getf fspec :status) :modified))
                 (lang (or (getf fspec :language) (generix.syntax:detect-language path)))
                 (staged-p (getf fspec :staged-p))
                 (binary-p (getf fspec :binary-p))
                 (truncated-p (getf fspec :truncated-p))
                 (f-add (or (getf fspec :added) 0))
                 (f-del (or (getf fspec :deleted) 0))
                 (f-obj (getf fspec :object))
                 (f-ptype (or (getf fspec :ptype) 'presentation-object))
                 (hunks (getf fspec :hunks))
                 (title-left (if (and old-path (not (string= old-path path)) (eq status :renamed))
                                 (format nil "~A -> ~A" old-path path)
                                 (coerce path 'simple-string)))
                 (title-right (if staged-p
                                  (format nil "STAGED  +~D / -~D" f-add f-del)
                                  (format nil "+~D / -~D" f-add f-del)))
                 (title-rw (canvas-measure-text canvas title-right :font :mono-small))
                 (syn-engine (unless (eq lang :plain)
                               (generix.syntax:make-syntax-engine lang :backend :pure))))
            ;; File header row
            (vector-push-extend
             (make-diff-baked-row :kind :file-hdr
                                  :file-idx fi
                                  :header-left (coerce title-left 'simple-string)
                                  :header-right title-right
                                  :header-right-w title-rw
                                  :object f-obj
                                  :ptype f-ptype
                                  :file-path (coerce path 'simple-string))
             rows)
            (when binary-p
              (vector-push-extend
               (make-diff-baked-row :kind :notice :file-idx fi
                                    :header-left "Binary file differs — text diff unavailable."
                                    :object f-obj :ptype f-ptype
                                    :file-path (coerce path 'simple-string))
               rows))
            (loop for hspec in hunks for hi from 0 do
              (let* ((is-collapsed (not (null (gethash (cons fi hi) collapsed))))
                     (os (or (getf hspec :old-start) 0))
                     (oc (or (getf hspec :old-count) 0))
                     (ns (or (getf hspec :new-start) 0))
                     (nc (or (getf hspec :new-count) 0))
                     (ctx-sym (or (getf hspec :context)
                                  (let ((raw (getf hspec :header)))
                                    (and (stringp raw) (plusp (length raw)) raw))))
                     (h-add (or (getf hspec :added) 0))
                     (h-del (or (getf hspec :deleted) 0))
                     (h-obj (or (getf hspec :object) f-obj))
                     (h-ptype (or (getf hspec :ptype) f-ptype))
                     (h-left (format nil "~A @@ -~D,~D +~D,~D @@~@[  ~A~]"
                                     (if is-collapsed ">" "v") os oc ns nc ctx-sym))
                     (h-right (if is-collapsed
                                  (format nil "FOLDED (+~D / -~D)" h-add h-del)
                                  (format nil "+~D / -~D" h-add h-del)))
                     (h-rw (canvas-measure-text canvas h-right :font :mono-small)))
                (vector-push-extend
                 (make-diff-baked-row :kind :hunk-hdr
                                      :file-idx fi :hunk-idx hi
                                      :old-no os :new-no ns
                                      :header-left h-left
                                      :header-right h-right
                                      :header-right-w h-rw
                                      :object h-obj :ptype h-ptype
                                      :file-path (coerce path 'simple-string))
                 rows)
                (unless is-collapsed
                  (let* ((raw-lines (getf hspec :lines))
                         (nlines (length raw-lines))
                         (text-vec (make-array nlines)))
                    (dotimes (li nlines)
                      (setf (svref text-vec li) (second (elt raw-lines li))))
                    (when syn-engine
                      (generix.syntax:syntax-invalidate syn-engine 0))
                    (dotimes (li nlines)
                      (destructuring-bind (lkind ltext lold lnew lwranges) (elt raw-lines li)
                        (let* ((syn-spans (when syn-engine
                                            (generix.syntax:syntax-highlight-line syn-engine text-vec li :fill t)))
                               (baked-spans (%dv-bake-code-spans canvas ltext syn-spans theme))
                               (baked-wrects (%dv-bake-word-rects canvas ltext lwranges)))
                          (vector-push-extend
                           (make-diff-baked-row
                            :kind lkind
                            :file-idx fi :hunk-idx hi :line-idx li
                            :old-no (or lold 0)
                            :new-no (or lnew 0)
                            :old-no-str (%dv-format-lineno lold)
                            :new-no-str (%dv-format-lineno lnew)
                            :sign-str (ecase lkind (:add "+") (:del "-") (:ctx " "))
                            :spans baked-spans
                            :word-rects baked-wrects
                            :object h-obj :ptype h-ptype
                            :file-path (coerce path 'simple-string))
                           rows))))))))
            (when truncated-p
              (vector-push-extend
               (make-diff-baked-row :kind :notice :file-idx fi
                                    :header-left "Diff output truncated at capture limit."
                                    :object f-obj :ptype f-ptype
                                    :file-path (coerce path 'simple-string))
               rows)))))
    (let* ((vec (coerce rows 'simple-vector))
           (sbs (%dv-bake-sbs-rows vec)))
      (setf (%dv-rows view) vec
            (%dv-sbs-rows view) sbs
            (%dv-dirty-p view) nil
            (%dv-baked-theme view) theme
            (%dv-baked-tgen view) (theme-generation)
            (%dv-baked-scale-fp view) (canvas-scale-fp canvas))
      ;; Clamp cursor and scroll
      (let ((cnt (diff-view-row-count view)))
        (setf (diff-view-cursor-row view)
              (if (zerop cnt) 0 (max 0 (min (1- cnt) (diff-view-cursor-row view))))))
      (%dv-clamp-scroll view)
      (%dv-sync-presentation-slot view (diff-view-cursor-row view))
      vec)))

(defun %dv-ensure-baked (view canvas theme)
  (when (or (%dv-dirty-p view)
            (not (eq theme (%dv-baked-theme view)))
            (not (eql (theme-generation) (%dv-baked-tgen view)))
            (not (= (canvas-scale-fp canvas) (%dv-baked-scale-fp view))))
    (%dv-bake-rows view canvas theme)))

(defun %dv-max-scroll (view)
  (let* ((total (* (diff-view-row-count view) (%dv-row-h view)))
         (vis (max 1 (- (ui-h view) 4))))
    (max 0 (- total vis))))

(defun %dv-clamp-scroll (view)
  (setf (ui-scroll-y view) (max 0 (min (%dv-max-scroll view) (ui-scroll-y view)))))

(defun %dv-reveal-cursor (view)
  (let* ((rh (%dv-row-h view))
         (row (diff-view-cursor-row view))
         (top (* row rh))
         (bot (+ top rh))
         (vis (max rh (- (ui-h view) 4)))
         (sy (ui-scroll-y view)))
    (cond
      ((< top sy) (setf (ui-scroll-y view) top))
      ((> bot (+ sy vis)) (setf (ui-scroll-y view) (- bot vis))))
    (%dv-clamp-scroll view)))

(defun %dv-sync-presentation-slot (view row-idx)
  (let ((r (%dv-logical-row-at view row-idx)))
    (when (and r (dbr-object r))
      (setf (slot-value view 'object) (dbr-object r)
            (slot-value view 'ptype) (dbr-ptype r)))))

;;; ---------------------------------------------------------------------------
;;; 5. Navigation, Folding & Visual Selection API
;;; ---------------------------------------------------------------------------

(defun %dv-visual-bounds (view)
  (let ((anc (%dv-visual-anchor view)))
    (if anc
        (let ((cur (diff-view-cursor-row view)))
          (values (min anc cur) (max anc cur)))
        (values -1 -1))))

(defun diff-view-selected-hunk-and-lines (view)
  "Return (VALUES HUNK-OBJECT SELECTED-LINE-INDICES-OR-NIL FILE-OBJECT) for VIEW.
When visual mode is active, SELECTED-LINE-INDICES is a sorted list of 0-based
hunk line indices covered by the visual range within the cursor's hunk.
When visual mode is inactive, SELECTED-LINE-INDICES is NIL (meaning whole hunk)."
  (let* ((cnt (diff-view-row-count view))
         (cur (diff-view-cursor-row view))
         (r (%dv-logical-row-at view cur)))
    (when (and (plusp cnt) r)
      (let* ((fi (dbr-file-idx r))
             (hi (dbr-hunk-idx r))
             (nfiles (%dv-norm-files view))
             (fspec (when (<= 0 fi (1- (length nfiles))) (svref nfiles fi)))
             (hspec (when (and fspec (>= hi 0)) (nth hi (getf fspec :hunks))))
             (fobj (and fspec (getf fspec :object)))
             (hobj (and hspec (getf hspec :object))))
        (if (and (%dv-visual-anchor view) (>= hi 0))
            (multiple-value-bind (lo hi-row) (%dv-visual-bounds view)
              (let ((indices nil))
                (if (%dv-sbs-active-p view)
                    (let ((srows (%dv-sbs-rows view)))
                      (loop for idx from (max 0 lo) to (min (1- cnt) hi-row) do
                        (let* ((sr (svref srows idx))
                               (lr (dsr-left sr))
                               (rr (dsr-right sr)))
                          (when (and lr (= (dbr-file-idx lr) fi) (= (dbr-hunk-idx lr) hi)
                                     (>= (dbr-line-idx lr) 0))
                            (pushnew (dbr-line-idx lr) indices))
                          (when (and rr (not (eq rr lr)) (= (dbr-file-idx rr) fi) (= (dbr-hunk-idx rr) hi)
                                     (>= (dbr-line-idx rr) 0))
                            (pushnew (dbr-line-idx rr) indices))))
                      (setf indices (sort indices #'<)))
                    (let ((rows (%dv-rows view)))
                      (loop for idx from (max 0 lo) to (min (1- cnt) hi-row) do
                        (let ((dr (svref rows idx)))
                          (when (and (= (dbr-file-idx dr) fi)
                                     (= (dbr-hunk-idx dr) hi)
                                     (>= (dbr-line-idx dr) 0))
                            (push (dbr-line-idx dr) indices))))
                      (setf indices (nreverse indices))))
                (values hobj indices fobj)))
            (values hobj nil fobj))))))

(defun diff-view-toggle-hunk (view &optional row-idx)
  "Toggle fold/collapse state of the hunk at ROW-IDX (default cursor row) in VIEW."
  (let* ((idx (or row-idx (diff-view-cursor-row view)))
         (r (%dv-logical-row-at view idx)))
    (when r
      (let ((fi (dbr-file-idx r))
            (hi (dbr-hunk-idx r)))
        (when (and (>= fi 0) (>= hi 0))
          (let* ((key (cons fi hi))
                 (tbl (%dv-collapsed view)))
            (if (gethash key tbl)
                (remhash key tbl)
                (setf (gethash key tbl) t))
            (setf (%dv-visual-anchor view) nil)
            ;; Move cursor onto the hunk header before rebaking
            (loop for j from idx downto 0
                  for jr = (%dv-logical-row-at view j)
                  when (and jr (eq :hunk-hdr (dbr-kind jr))
                            (= (dbr-file-idx jr) fi)
                            (= (dbr-hunk-idx jr) hi))
                    do (setf (diff-view-cursor-row view) j) (return))
            (%dv-mark-dirty view)
            t))))))

(defun diff-view-toggle-all-hunks (view)
  "Collapse all hunks if any hunk is expanded; otherwise expand all hunks in VIEW."
  (let* ((nfiles (%dv-norm-files view))
         (tbl (%dv-collapsed view))
         (any-open nil))
    (dotimes (fi (length nfiles))
      (dotimes (hi (length (getf (svref nfiles fi) :hunks)))
        (unless (gethash (cons fi hi) tbl)
          (setf any-open t))))
    (clrhash tbl)
    (when any-open
      (dotimes (fi (length nfiles))
        (dotimes (hi (length (getf (svref nfiles fi) :hunks)))
          (setf (gethash (cons fi hi) tbl) t))))
    (setf (%dv-visual-anchor view) nil)
    (%dv-mark-dirty view)
    any-open))

(defun diff-view-jump-hunk (view delta)
  "Jump cursor to the next (DELTA > 0) or previous (DELTA < 0) hunk header in VIEW."
  (let* ((cnt (diff-view-row-count view))
         (cur (diff-view-cursor-row view)))
    (when (plusp cnt)
      (if (plusp delta)
          (loop for i from (1+ cur) below cnt
                for r = (%dv-logical-row-at view i)
                when (and r (eq :hunk-hdr (dbr-kind r)))
                  do (setf (diff-view-cursor-row view) i)
                     (%dv-reveal-cursor view)
                     (%dv-sync-presentation-slot view i)
                     (ui-invalidate view)
                     (when (diff-view-on-cursor-change view)
                       (funcall (diff-view-on-cursor-change view) view (dbr-object r)))
                     (return t))
          (loop for i from (1- cur) downto 0
                for r = (%dv-logical-row-at view i)
                when (and r (eq :hunk-hdr (dbr-kind r)))
                  do (setf (diff-view-cursor-row view) i)
                     (%dv-reveal-cursor view)
                     (%dv-sync-presentation-slot view i)
                     (ui-invalidate view)
                     (when (diff-view-on-cursor-change view)
                       (funcall (diff-view-on-cursor-change view) view (dbr-object r)))
                     (return t))))))

(defun %dv-move-cursor (view target)
  (let ((cnt (diff-view-row-count view)))
    (when (plusp cnt)
      (let ((clamped (max 0 (min (1- cnt) target))))
        (unless (= clamped (diff-view-cursor-row view))
          (setf (diff-view-cursor-row view) clamped)
          (%dv-reveal-cursor view)
          (%dv-sync-presentation-slot view clamped)
          (ui-invalidate view)
          (when (diff-view-on-cursor-change view)
            (let ((r (%dv-logical-row-at view clamped)))
              (funcall (diff-view-on-cursor-change view) view (and r (dbr-object r))))))
        t))))

;;; ---------------------------------------------------------------------------
;;; 6. Retained Widget Protocol (Measure, Render [0 B], Pointer, Scroll, Key)
;;; ---------------------------------------------------------------------------

(defmethod ui-measure ((view ui-diff-view) w h)
  (declare (ignore w h))
  (values (ui-min-w view) (ui-min-h view)))

(defmethod ui-pointer-action ((view ui-diff-view) (button (eql 272)))
  (values :focus "Select line · Click @@ fold · v visual · s/u stage"))

(defmethod ui-mouse-doc ((view ui-diff-view))
  (let* ((rows (%dv-rows view))
         (idx (if (<= 0 (%dv-hovered-row view) (1- (length rows)))
                  (%dv-hovered-row view)
                  (diff-view-cursor-row view))))
    (if (and (plusp (length rows)) (<= 0 idx (1- (length rows))))
        (let ((r (svref rows idx)))
          (values (if (plusp (length (dbr-file-path r))) (dbr-file-path r) "Diff View")
                  (if (eq :hunk-hdr (dbr-kind r)) "Fold / Expand Hunk" "Select / Jump (Enter)")
                  "Splice into REPL"
                  "Stage / Unstage / Send to Agent"))
        (values "Diff View" "Focus Diff" "Splice" "Actions"))))

(defun %dv-render-sbs-cell (canvas row cell-x ry cell-w rh side-kind
                            gutter-bg muted-fg dim-bg add-bg add-fg add-wbg
                            del-bg del-fg del-wbg cur-bg sel-bg sel-fg hairline
                            focused is-cur is-vis)
  "Render one left (old) or right (new) Side-by-Side cell with 0 B allocation."
  (declare (type fixnum cell-x ry cell-w rh))
  (if (null row)
      ;; Filler cell for unmatched add/del partner
      (progn
        (canvas-fill-rect canvas cell-x ry +diff-sbs-gutter-w+ rh gutter-bg)
        (canvas-fill-rect canvas (+ cell-x +diff-sbs-gutter-w+) ry 1 rh hairline)
        (canvas-fill-rect canvas (+ cell-x +diff-sbs-gutter-w+ 1) ry
                          (max 0 (- cell-w +diff-sbs-gutter-w+ 1)) rh dim-bg))
      (let* ((kind (dbr-kind row))
             (row-bg (cond
                       (is-vis sel-bg)
                       ((eq kind :add) add-bg)
                       ((eq kind :del) del-bg)
                       ((and focused is-cur) cur-bg)
                       (t 0)))
             (wrect-bg (cond
                         (is-vis 0)
                         ((eq kind :add) add-wbg)
                         ((eq kind :del) del-wbg)
                         (t 0)))
             (sign-col (cond
                         (is-vis sel-fg)
                         ((eq kind :add) add-fg)
                         ((eq kind :del) del-fg)
                         (t muted-fg)))
             (ln-str (if (eq side-kind :left) (dbr-old-no-str row) (dbr-new-no-str row)))
             (code-x (+ cell-x +diff-sbs-gutter-w+ 4))
             (code-w (max 0 (- cell-w +diff-sbs-gutter-w+ 4))))
        (declare (type fixnum code-x code-w))
        (canvas-fill-rect canvas cell-x ry +diff-sbs-gutter-w+ rh gutter-bg)
        (canvas-fill-rect canvas (+ cell-x +diff-sbs-gutter-w+) ry 1 rh hairline)
        (unless (zerop row-bg)
          (canvas-fill-rect canvas (+ cell-x +diff-sbs-gutter-w+ 1) ry
                            (max 0 (- cell-w +diff-sbs-gutter-w+ 1)) rh row-bg))
        (when (and (eq side-kind :left) (or is-vis (and focused is-cur)))
          (canvas-fill-rect canvas cell-x ry 3 rh sel-bg))
        (canvas-draw-text canvas ln-str (+ cell-x 4) (+ ry 2) muted-fg :font :mono-small)
        (canvas-draw-text canvas (dbr-sign-str row) (+ cell-x 46) (+ ry 2) sign-col :font :mono-small)
        (with-widget-clip (canvas (+ cell-x +diff-sbs-gutter-w+ 1) ry (+ code-w 3) rh)
          (unless (zerop wrect-bg)
            (let* ((wrects (dbr-word-rects row))
                   (wn (length wrects)))
              (declare (type fixnum wn))
              (loop for wi fixnum from 0 below wn by 2 do
                (canvas-fill-rect canvas
                                  (+ code-x (the fixnum (svref wrects wi)))
                                  (+ ry 1)
                                  (the fixnum (svref wrects (1+ wi)))
                                  (max 1 (- rh 2))
                                  wrect-bg))))
          (let* ((spans (dbr-spans row))
                 (sn (length spans)))
            (declare (type fixnum sn))
            (dotimes (si sn)
              (let ((sp (svref spans si)))
                (canvas-draw-text canvas (dps-text sp)
                                  (+ code-x (dps-x-off sp))
                                  (+ ry 2)
                                  (if is-vis sel-fg (dps-color sp))
                                  :font :mono-small))))))))

(defmethod ui-render ((view ui-diff-view) canvas theme root)
  (%dv-ensure-baked view canvas theme)
  (let* ((x (ui-draw-x view root))
         (y (ui-draw-y view root))
         (w (ui-w view))
         (h (ui-h view))
         (r (theme-chrome-ramp theme))
         (well (theme-well-base theme))
         (gutter-bg (theme-gutter-bg theme))
         (dim-bg (theme-well-dim-bg theme))
         (muted-fg (theme-muted-fg theme))
         (add-bg (theme-diff-add-bg theme))
         (add-fg (theme-diff-add-fg theme))
         (add-wbg (theme-diff-add-word-bg theme))
         (del-bg (theme-diff-del-bg theme))
         (del-fg (theme-diff-del-fg theme))
         (del-wbg (theme-diff-del-word-bg theme))
         (hunk-bg (theme-diff-hunk-bg theme))
         (hunk-fg (theme-diff-hunk-fg theme))
         (cur-bg (theme-cur-line-bg theme))
         (sel-bg (bevel-ramp-base (theme-active-ramp theme)))
         (sel-fg (bevel-ramp-fg (theme-active-ramp theme)))
         (file-hdr-bg (theme-surface-0 theme))
         (file-hdr-fg (bevel-ramp-fg r))
         (file-hdr-muted-fg (theme-chrome-muted-fg theme))
         (hairline (theme-hairline theme))
         (sbs-p (%dv-sbs-active-p view))
         (rows (%dv-rows view))
         (srows (%dv-sbs-rows view))
         (cnt (if sbs-p (length srows) (length rows)))
         (rh (%dv-row-h view))
         (sy (ui-scroll-y view))
         (cur-row (diff-view-cursor-row view))
         (focused (eq view (ui-focused-node root)))
         (vis-p (not (null (%dv-visual-anchor view))))
         (vis-lo (if vis-p (min (%dv-visual-anchor view) cur-row) -1))
         (vis-hi (if vis-p (max (%dv-visual-anchor view) cur-row) -1))
         (inner-x (+ x 2))
         (inner-y (+ y 2))
         (inner-w (max 0 (- w 4)))
         (inner-h (max 0 (- h 4)))
         (total-h (* cnt rh))
         (need-sb (> total-h inner-h))
         (content-w (if need-sb (max 0 (- inner-w +diff-scrollbar-w+)) inner-w))
         (code-x (+ inner-x +diff-gutter-total-w+ 4)))
    (declare (type fixnum x y w h cnt rh sy cur-row vis-lo vis-hi
                   inner-x inner-y inner-w inner-h total-h content-w code-x))
    ;; Outer sunken well chrome
    (paint-bevel canvas x y w h well (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1 :sunken-p t)
    (with-widget-clip (canvas inner-x inner-y inner-w inner-h)
      (let* ((first-row (max 0 (floor sy rh)))
             (last-row (min cnt (+ first-row (ceiling inner-h rh) 2))))
        (declare (type fixnum first-row last-row))
        (if sbs-p
            ;; Side-by-side layout (0 B steady-state)
            (let* ((half-w (floor (- content-w 1) 2))
                   (mid-x (+ inner-x half-w))
                   (right-x (+ mid-x 1))
                   (right-w (max 0 (- content-w half-w 1))))
              (declare (type fixnum half-w mid-x right-x right-w))
              ;; Vertical split rule
              (canvas-fill-rect canvas mid-x inner-y 1 inner-h hairline)
              (loop for i fixnum from first-row below last-row
                    for sr = (svref srows i)
                    for span = (dsr-span-row sr)
                    for ry fixnum = (+ inner-y (- (* i rh) sy))
                    for is-cur = (= i cur-row)
                    for is-vis = (and vis-p (<= vis-lo i vis-hi))
                    do
                      (if span
                          (case (dbr-kind span)
                            (:file-hdr
                             (canvas-fill-rect canvas inner-x ry content-w rh file-hdr-bg)
                             (canvas-fill-rect canvas inner-x (+ ry rh -1) content-w 1 hairline)
                             (when (and focused is-cur)
                               (canvas-fill-rect canvas inner-x ry 3 rh sel-bg))
                             (canvas-draw-text canvas (dbr-header-left span) (+ inner-x 8) (+ ry 2)
                                               file-hdr-fg :font :ui-bold)
                             (let ((rx (- (+ inner-x content-w) (dbr-header-right-w span) 8)))
                               (when (> rx (+ inner-x 120))
                                 (canvas-draw-text canvas (dbr-header-right span) rx (+ ry 3)
                                                   file-hdr-muted-fg :font :mono-small))))
                            (:hunk-hdr
                             (canvas-fill-rect canvas inner-x ry content-w rh (if is-vis sel-bg hunk-bg))
                             (when (and focused is-cur)
                               (canvas-fill-rect canvas inner-x ry 3 rh sel-bg))
                             (canvas-draw-text canvas (dbr-header-left span) (+ inner-x 8) (+ ry 2)
                                               (if is-vis sel-fg hunk-fg) :font :mono-small)
                             (let ((rx (- (+ inner-x content-w) (dbr-header-right-w span) 8)))
                               (when (> rx (+ inner-x 140))
                                 (canvas-draw-text canvas (dbr-header-right span) rx (+ ry 2)
                                                   (if is-vis sel-fg hunk-fg) :font :mono-small))))
                            (otherwise
                             (canvas-draw-text canvas (dbr-header-left span) (+ inner-x 12) (+ ry 2)
                                               muted-fg :font :mono-small)))
                          (progn
                            (%dv-render-sbs-cell canvas (dsr-left sr) inner-x ry half-w rh :left
                                                 gutter-bg muted-fg dim-bg add-bg add-fg add-wbg
                                                 del-bg del-fg del-wbg cur-bg sel-bg sel-fg hairline
                                                 focused is-cur is-vis)
                            (%dv-render-sbs-cell canvas (dsr-right sr) right-x ry right-w rh :right
                                                 gutter-bg muted-fg dim-bg add-bg add-fg add-wbg
                                                 del-bg del-fg del-wbg cur-bg sel-bg sel-fg hairline
                                                 focused is-cur is-vis)))))
            ;; Unified layout (0 B steady-state)
            (progn
              (when (> content-w +diff-gutter-total-w+)
                (canvas-fill-rect canvas inner-x inner-y +diff-gutter-total-w+ inner-h gutter-bg)
                (canvas-fill-rect canvas (+ inner-x +diff-gutter-total-w+) inner-y 1 inner-h hairline))
              (loop for i fixnum from first-row below last-row
                    for row = (svref rows i)
                    for kind = (dbr-kind row)
                    for ry fixnum = (+ inner-y (- (* i rh) sy))
                    for is-cur = (= i cur-row)
                    for is-vis = (and vis-p (<= vis-lo i vis-hi))
                    do
                      (case kind
                        (:file-hdr
                         (canvas-fill-rect canvas inner-x ry content-w rh file-hdr-bg)
                         (canvas-fill-rect canvas inner-x (+ ry rh -1) content-w 1 hairline)
                         (when (and focused is-cur)
                           (canvas-fill-rect canvas inner-x ry 3 rh sel-bg))
                         (canvas-draw-text canvas (dbr-header-left row) (+ inner-x 8) (+ ry 2)
                                           file-hdr-fg :font :ui-bold)
                         (let ((rx (- (+ inner-x content-w) (dbr-header-right-w row) 8)))
                           (when (> rx (+ inner-x 120))
                             (canvas-draw-text canvas (dbr-header-right row) rx (+ ry 3)
                                               file-hdr-muted-fg :font :mono-small))))
                        (:hunk-hdr
                         (canvas-fill-rect canvas inner-x ry content-w rh (if is-vis sel-bg hunk-bg))
                         (when (and focused is-cur)
                           (canvas-fill-rect canvas inner-x ry 3 rh sel-bg))
                         (canvas-draw-text canvas (dbr-header-left row) (+ inner-x 8) (+ ry 2)
                                           (if is-vis sel-fg hunk-fg) :font :mono-small)
                         (let ((rx (- (+ inner-x content-w) (dbr-header-right-w row) 8)))
                           (when (> rx (+ inner-x 140))
                             (canvas-draw-text canvas (dbr-header-right row) rx (+ ry 2)
                                               (if is-vis sel-fg hunk-fg) :font :mono-small))))
                        (:notice
                         (canvas-draw-text canvas (dbr-header-left row) (+ inner-x 12) (+ ry 2)
                                           muted-fg :font :mono-small))
                        (otherwise
                         (let ((row-bg (cond
                                         (is-vis sel-bg)
                                         ((eq kind :add) add-bg)
                                         ((eq kind :del) del-bg)
                                         ((and focused is-cur) cur-bg)
                                         (t 0)))
                               (wrect-bg (cond
                                           (is-vis 0)
                                           ((eq kind :add) add-wbg)
                                           ((eq kind :del) del-wbg)
                                           (t 0)))
                               (sign-col (cond
                                           (is-vis sel-fg)
                                           ((eq kind :add) add-fg)
                                           ((eq kind :del) del-fg)
                                           (t muted-fg))))
                           (unless (zerop row-bg)
                             (canvas-fill-rect canvas (+ inner-x +diff-gutter-total-w+ 1) ry
                                               (max 0 (- content-w +diff-gutter-total-w+ 1)) rh row-bg))
                           (when (or is-vis (and focused is-cur))
                             (canvas-fill-rect canvas inner-x ry 3 rh sel-bg))
                           (unless (zerop wrect-bg)
                             (let* ((wrects (dbr-word-rects row))
                                    (wn (length wrects)))
                               (declare (type fixnum wn))
                               (loop for wi fixnum from 0 below wn by 2 do
                                 (canvas-fill-rect canvas
                                                   (+ code-x (the fixnum (svref wrects wi)))
                                                   (+ ry 1)
                                                   (the fixnum (svref wrects (1+ wi)))
                                                   (max 1 (- rh 2))
                                                   wrect-bg))))
                           (canvas-draw-text canvas (dbr-old-no-str row) (+ inner-x 4) (+ ry 2)
                                             muted-fg :font :mono-small)
                           (canvas-draw-text canvas (dbr-new-no-str row) (+ inner-x +diff-gutter-old-w+ 4) (+ ry 2)
                                             muted-fg :font :mono-small)
                           (canvas-draw-text canvas (dbr-sign-str row)
                                             (+ inner-x +diff-gutter-old-w+ +diff-gutter-new-w+ 5) (+ ry 2)
                                             sign-col :font :mono-small)
                           (let* ((spans (dbr-spans row))
                                  (sn (length spans)))
                             (declare (type fixnum sn))
                             (dotimes (si sn)
                               (let ((sp (svref spans si)))
                                 (canvas-draw-text canvas (dps-text sp)
                                                   (+ code-x (dps-x-off sp))
                                                   (+ ry 2)
                                                   (if is-vis sel-fg (dps-color sp))
                                                   :font :mono-small)))))))))))
      ;; Slim scrollbar thumb when content exceeds viewport
      (when need-sb
        (let* ((sb-x (+ inner-x content-w))
               (thumb-h (max 20 (floor (* inner-h inner-h) (max 1 total-h))))
               (max-sy (max 1 (- total-h inner-h)))
               (thumb-y (+ inner-y (floor (* sy (- inner-h thumb-h)) max-sy))))
          (canvas-fill-rect canvas sb-x inner-y +diff-scrollbar-w+ inner-h gutter-bg)
          (paint-bevel canvas (+ sb-x 1) thumb-y (- +diff-scrollbar-w+ 2) thumb-h
                       (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1)))))
  nil)

(defun %dv-row-at-y (view y)
  (let* ((rel (+ (- y (ui-y view) 2) (ui-scroll-y view)))
         (idx (floor rel (%dv-row-h view)))
         (cnt (diff-view-row-count view)))
    (if (and (plusp cnt) (<= 0 idx (1- cnt))) idx -1)))

(defmethod ui-handle-pointer ((view ui-diff-view) phase x y button mods)
  (declare (ignore x mods))
  (case phase
    (:motion
     (let ((row (%dv-row-at-y view y)))
       (unless (= row (%dv-hovered-row view))
         (setf (%dv-hovered-row view) row)
         (when (>= row 0) (%dv-sync-presentation-slot view row))))
     nil)
    (:press
     (when (= button 272)
       (let ((row (%dv-row-at-y view y)))
         (when (>= row 0)
           (%dv-move-cursor view row)
           (let ((r (%dv-logical-row-at view row)))
             (when (and r (eq :hunk-hdr (dbr-kind r)))
               (diff-view-toggle-hunk view row)))))
       (values t view)))
    (otherwise nil)))

(defmethod ui-handle-scroll ((view ui-diff-view) dx dy discrete)
  (declare (ignore dx))
  (let* ((rh (%dv-row-h view))
         (delta (if (zerop discrete) (round dy 2) (* 3 rh discrete)))
         (old (ui-scroll-y view)))
    (unless (zerop delta)
      (setf (ui-scroll-y view) (+ old delta))
      (%dv-clamp-scroll view)
      (unless (= old (ui-scroll-y view))
        (ui-invalidate view)
        t))))

(defun %dv-fire-action (view callback)
  (when callback
    (multiple-value-bind (hobj indices fobj) (diff-view-selected-hunk-and-lines view)
      (when (or hobj fobj)
        (funcall callback view hobj indices fobj)
        t))))

(defmethod ui-handle-key ((view ui-diff-view) kc ks mods state)
  (declare (ignore kc))
  (when (= state 1)
    (let* ((ctrl-p (logbitp 2 mods))
           (shift-p (logbitp 0 mods))
           (alt-p (logbitp 3 mods))
           (page-rows (max 4 (1- (floor (max 1 (- (ui-h view) 4)) (%dv-row-h view))))))
      (when alt-p (return-from ui-handle-key nil))
      (cond
        ;; Esc clears visual selection
        ((= ks #xff1b)
         (when (diff-view-visual-p view)
           (diff-view-clear-visual view)
           t))
        ;; Down / j
        ((or (= ks #xff54) (and (not ctrl-p) (= ks #x6a)))
         (%dv-move-cursor view (1+ (diff-view-cursor-row view))))
        ;; Up / k
        ((or (= ks #xff52) (and (not ctrl-p) (= ks #x6b)))
         (%dv-move-cursor view (1- (diff-view-cursor-row view))))
        ;; PageDown / Ctrl+D
        ((or (= ks #xff56) (and ctrl-p (= ks #x64)))
         (%dv-move-cursor view (+ (diff-view-cursor-row view) page-rows)))
        ;; PageUp / Ctrl+U
        ((or (= ks #xff55) (and ctrl-p (= ks #x75)))
         (%dv-move-cursor view (- (diff-view-cursor-row view) page-rows)))
        ;; Home / g
        ((or (= ks #xff50) (and (not ctrl-p) (= ks #x67)))
         (%dv-move-cursor view 0))
        ;; End / G
        ((or (= ks #xff57) (and (not ctrl-p) (= ks #x47)))
         (%dv-move-cursor view (max 0 (1- (diff-view-row-count view)))))
        ;; Next hunk: n / ]
        ((and (not ctrl-p) (member ks '(#x6e #x5d)))
         (diff-view-jump-hunk view 1))
        ;; Prev hunk: p / [
        ((and (not ctrl-p) (member ks '(#x70 #x5b)))
         (diff-view-jump-hunk view -1))
        ;; Shift+Tab / ISO_Left_Tab -> toggle all hunks
        ((or (= ks #xfe20) (and shift-p (= ks #xff09)))
         (diff-view-toggle-all-hunks view) t)
        ;; Tab -> fold/unfold current hunk
        ((= ks #xff09)
         (diff-view-toggle-hunk view) t)
        ;; v / V -> toggle visual line selection
        ((and (not ctrl-p) (member ks '(#x76 #x56)))
         (if (diff-view-visual-p view)
             (diff-view-clear-visual view)
             (progn
               (setf (%dv-visual-anchor view) (diff-view-cursor-row view))
               (ui-invalidate view)))
         t)
        ;; D -> toggle Unified vs Side-by-Side
        ((and (not ctrl-p) (= ks #x44))
         (diff-view-toggle-mode view) t)
        ;; Enter -> activate (jump to source)
        ((member ks '(#xff0d #xff8d))
         (when (and (diff-view-on-activate view) (plusp (diff-view-row-count view)))
           (let ((r (%dv-logical-row-at view (diff-view-cursor-row view))))
             (when r
               (let ((target-line (if (plusp (dbr-new-no r)) (dbr-new-no r) (max 1 (dbr-old-no r)))))
                 (funcall (diff-view-on-activate view) view (dbr-object r) (dbr-file-path r) target-line)
                 t)))))
        ;; s -> stage hunk or visual selection
        ((and (not ctrl-p) (= ks #x73))
         (%dv-fire-action view (diff-view-on-stage view)))
        ;; u -> unstage hunk or visual selection
        ((and (not ctrl-p) (= ks #x75))
         (%dv-fire-action view (diff-view-on-unstage view)))
        ;; x -> discard hunk or visual selection
        ((and (not ctrl-p) (= ks #x78))
         (%dv-fire-action view (diff-view-on-discard view)))
        (t nil)))))
