(in-package #:generix.sheet)

;;; ===========================================================================
;;; Lisp Sheet: Dual-Hosted Structured Data Explorer UI & Workbench Integration
;;; ===========================================================================

(defvar *live-sheet-apps* (make-hash-table :test #'eq :weakness :key)
  "Weak registry of live SHEET-APP instances (both standalone and Workbench-embedded).")

(defvar *workbench-sheet-hosts* (make-hash-table :test #'eq :weakness :key)
  "Weak map from WORKBENCH-APP -> SHEET-WORKBENCH-HOST for programmatic INSPECT-TABLE dispatch.")

;;; ---------------------------------------------------------------------------
;;; Retained View State & Zero-Alloc Row / Bar / Sparkline Caches
;;; ---------------------------------------------------------------------------

(defclass sheet-view-state ()
  ((source :initarg :source :initform nil :accessor sheet-source)
   (history :initform nil :accessor sheet-history)
   (pre-group-source :initform nil :accessor sheet-pre-group-source)
   (grouped-p :initform nil :accessor sheet-grouped-p)
   (filter-query :initform "" :accessor sheet-filter-query)
   (filter-note :initform "All rows" :accessor sheet-filter-note)
   (filter-error-p :initform nil :accessor sheet-filter-error-p)
   (eval-target :initform :sandbox :accessor sheet-eval-target)
   (sort-col :initform nil :accessor sheet-sort-col)
   (sort-asc :initform t :accessor sheet-sort-asc)
   (visible-indices :initform #() :accessor sheet-visible-indices)
   (entry-cache :initform nil :accessor %sheet-entry-cache)
   (raw-cache :initform nil :accessor %sheet-raw-cache)
   (bar-maxes :initform #() :accessor %sheet-bar-maxes)
   (bars-enabled-p :initform t :accessor sheet-bars-enabled-p)
   (selected-col :initform 0 :accessor sheet-selected-col)
   (stats :initform nil :accessor sheet-stats)
   (async-channel :initform (generix.async:make-async-channel) :reader sheet-async-channel)
   (status-text :initform "Ready" :accessor sheet-status-text))
  (:documentation "Retained state model and zero-alloc rendering caches for a Lisp Sheet view."))

(defun %coerce-single-float-series (val)
  "Convert numeric sequence VAL once into a (SIMPLE-ARRAY SINGLE-FLOAT (*)) for 0 B sparkline draws."
  (when (and (vectorp val) (not (stringp val)) (plusp (length val)))
    (let* ((n (length val))
           (out (make-array n :element-type 'single-float :initial-element 0.0f0)))
      (dotimes (i n out)
        (let ((v (aref val i)))
          (setf (aref out i) (if (realp v) (float v 1.0f0) 0.0f0)))))))

(defun %reset-sheet-caches (state)
  (let* ((src (sheet-source state))
         (n (if src (source-row-count src) 0)))
    (setf (%sheet-entry-cache state) (make-array n :initial-element nil)
          (%sheet-raw-cache state) (make-array n :initial-element nil))))

(defun %ensure-row-cached (state src-idx)
  "Populate cached display-string and raw-value arrays for source row SRC-IDX on first access (0 B thereafter)."
  (let* ((ecache (%sheet-entry-cache state))
         (existing (and ecache (< src-idx (length ecache)) (aref ecache src-idx))))
    (when existing
      (return-from %ensure-row-cached existing))
    (let* ((src (sheet-source state))
           (cols (source-columns src))
           (ncols (length cols))
           (row (source-row-at src src-idx))
           (obj (source-row-object src row))
           (strs (make-array ncols :initial-element ""))
           (raws (make-array ncols :initial-element nil)))
      (dotimes (c ncols)
        (let* ((col (aref cols c))
               (raw (if (column-sensitive-p col)
                        "[redacted]"
                        (source-cell-value src row col))))
          (setf (aref strs c) (format-cell-value raw col)
                (aref raws c) (if (column-sparkline-p col)
                                  (%coerce-single-float-series raw)
                                  raw))))
      (let ((entry (cons obj strs)))
        (when (and ecache (< src-idx (length ecache)))
          (setf (aref ecache src-idx) entry
                (aref (%sheet-raw-cache state) src-idx) raws))
        entry))))

(defun %recompute-bar-maxes (state)
  "Precompute per-column numeric scale maximums so inline bar-meter rendering allocates 0 B."
  (let* ((src (sheet-source state))
         (cols (if src (source-columns src) #()))
         (ncols (length cols))
         (idxs (sheet-visible-indices state))
         (maxes (make-array ncols :initial-element 1.0f0)))
    (dotimes (c ncols)
      (let* ((col (aref cols c))
             (bmax (column-bar-max col)))
        (cond
          ((and (realp bmax) (plusp bmax))
           (setf (aref maxes c) (float bmax 1.0f0)))
          ((eq bmax :auto)
           (let ((best 0.0f0))
             (loop for idx across idxs
                   for v = (source-cell-value src (source-row-at src idx) col)
                   when (and (realp v) (> v best))
                     do (setf best (float v 1.0f0)))
             (setf (aref maxes c) (max 1.0f0 best)))))))
    (setf (%sheet-bar-maxes state) maxes)))

(defun %recompute-view-indices (state)
  "Apply active filter and sort to SHEET-SOURCE into VISIBLE-INDICES without mutating source rows."
  (let ((src (sheet-source state)))
    (unless src
      (setf (sheet-visible-indices state) #()
            (sheet-stats state) nil)
      (return-from %recompute-view-indices nil))
    (multiple-value-bind (pred note err-p)
        (compile-sheet-filter (sheet-filter-query state) src)
      (setf (sheet-filter-note state) note
            (sheet-filter-error-p state) err-p)
      (let* ((filtered (apply-sheet-filter src pred))
             (sorted (if (sheet-sort-col state)
                         (sort-sheet-indices src filtered (sheet-sort-col state)
                                             :ascending (sheet-sort-asc state))
                         filtered)))
        (setf (sheet-visible-indices state) sorted)
        (%recompute-bar-maxes state)
        (let* ((cols (source-columns src))
               (scol (min (max 0 (or (sheet-selected-col state) 0))
                          (max 0 (1- (length cols))))))
          (setf (sheet-selected-col state) scol
                (sheet-stats state) (when (plusp (length cols))
                                      (compute-column-stats src sorted scol))))))))

;;; ---------------------------------------------------------------------------
;;; Agentic Context Serialization (Redaction & Budget Aware)
;;; ---------------------------------------------------------------------------

(defmethod generix.agentic:serialize-for-agent ((src tabular-source) &key detail-level)
  (let* ((rows (case detail-level (:brief 8) (:full 60) (otherwise 20)))
         (cols (source-columns src)))
    (generix.agentic:make-context-packet
     :table (source-title src)
     :fields (generix.agentic:context-fields
              "Rows" (source-row-count src)
              "Columns" (length cols)
              "Schema" (format nil "~{~A~^, ~}"
                               (loop for c across cols collect (column-label c))))
     :body (export-sheet-markdown src :max-rows rows)
     :language "markdown"
     :truncated-p (> (source-row-count src) rows))))

(defmethod generix.agentic:serialize-for-agent ((state sheet-view-state) &key detail-level)
  (let* ((src (sheet-source state))
         (idxs (sheet-visible-indices state))
         (rows (case detail-level (:brief 8) (:full 60) (otherwise 20)))
         (st (sheet-stats state)))
    (if (null src)
        (generix.agentic:make-context-packet :table "Empty Lisp Sheet")
        (generix.agentic:make-context-packet
         :table (source-title src)
         :fields (generix.agentic:context-fields
                  "Visible Rows" (format nil "~D / ~D" (length idxs) (source-row-count src))
                  "Filter" (if (plusp (length (sheet-filter-query state)))
                               (sheet-filter-query state)
                               "none")
                  "Eval Target" (sheet-eval-target state)
                  "Active Column" (when st
                                    (if (column-stats-numeric-p st)
                                        (format nil "~A (min=~A mean=~,2F max=~A)"
                                                (column-label (column-stats-column st))
                                                (column-stats-min st)
                                                (column-stats-mean st)
                                                (column-stats-max st))
                                        (format nil "~A (~D distinct)"
                                                (column-label (column-stats-column st))
                                                (column-stats-distinct st)))))
         :body (export-sheet-markdown src :indices idxs :max-rows rows)
         :language "markdown"
         :truncated-p (> (length idxs) rows)))))

;;; ---------------------------------------------------------------------------
;;; Retained Dual-Hosted Sheet Application (Standalone + Workbench Embedded)
;;; ---------------------------------------------------------------------------

(defclass sheet-body-container (ui-vstack)
  ((app :initarg :app :reader sheet-body-app))
  (:documentation "Root container for Lisp Sheet handling keyboard shortcuts without stealing text-input keys."))

(defclass sheet-app (ui-window-app)
  ((state :initform (make-instance 'sheet-view-state) :reader sheet-app-state)
   (embedded-p :initarg :embedded :initform nil :reader sheet-embedded-p)
   (workbench-app :initarg :workbench-app :initform nil :accessor sheet-workbench-app)
   (on-pop-out :initarg :on-pop-out :initform nil :reader sheet-on-pop-out)
   (body :initform nil :accessor sheet-body)
   (widgets :initform (make-hash-table :test #'eq) :reader sheet-widgets))
  (:default-initargs :title "Lisp Sheet")
  (:documentation "Dual-hosted Structured Data Explorer application (standalone window or Super-Workbench mode)."))

(defun %sw (app key) (gethash key (sheet-widgets app)))
(defun %reg-sw (app key node) (setf (gethash key (sheet-widgets app)) node))

(defun %set-sheet-status (app text)
  (let ((state (sheet-app-state app))
        (lbl (%sw app :status-label)))
    (unless (equal text (sheet-status-text state))
      (setf (sheet-status-text state) text)
      (when lbl (setf (ui-label-text lbl) text)))))

(defun %format-stats-readout (st)
  (if (null st)
      "Select a column for summary stats"
      (let ((col (column-stats-column st)))
        (if (column-stats-numeric-p st)
            (let ((fmt (lambda (v)
                         (cond ((null v) "—")
                               ((eq (column-type col) :bytes) (format-human-bytes v))
                               ((integerp v) (format nil "~D" v))
                               (t (format nil "~,2F" v))))))
              (format nil "~A  min ~A · med ~A · avg ~A · max ~A · sum ~A"
                      (column-label col)
                      (funcall fmt (column-stats-min st))
                      (funcall fmt (column-stats-median st))
                      (funcall fmt (column-stats-mean st))
                      (funcall fmt (column-stats-max st))
                      (funcall fmt (column-stats-sum st))))
            (format nil "~A  ~D non-null · ~D distinct · ~D empty"
                    (column-label col)
                    (column-stats-non-null st)
                    (column-stats-distinct st)
                    (column-stats-nulls st))))))

(defun %sync-stats-widgets (app)
  (let* ((state (sheet-app-state app))
         (src (sheet-source state))
         (idxs (sheet-visible-indices state))
         (st (sheet-stats state))
         (sum-lbl (%sw app :summary-label))
         (st-lbl (%sw app :stats-label))
         (spark (%sw app :stats-spark))
         (badge (%sw app :filter-badge)))
    (when sum-lbl
      (setf (ui-label-text sum-lbl)
            (if src
                (format nil "~D / ~D rows · ~D cols"
                        (length idxs) (source-row-count src) (length (source-columns src)))
                "0 rows")))
    (when st-lbl
      (setf (ui-label-text st-lbl) (%format-stats-readout st)))
    (when spark
      (let ((hist (and st (column-stats-histogram st))))
        (if hist
            (let ((mx 1.0f0))
              (dotimes (i (length hist))
                (when (> (aref hist i) mx) (setf mx (aref hist i))))
              (setf (ui-samples spark) hist
                    (spark-maximum spark) mx
                    (spark-title spark) (column-label (column-stats-column st))
                    (ui-visible-p spark) t))
            (setf (ui-samples spark) #()
                  (ui-visible-p spark) nil))))
    (when badge
      (setf (ui-badge-caption badge) (sheet-filter-note state)
            (ui-badge-color-role badge) (cond ((sheet-filter-error-p state) :warn)
                                              ((plusp (length (sheet-filter-query state))) :ok)
                                              (t :muted))))))

(defun %sheet-cell-renderer (app)
  "Return a 0 B steady-state custom cell painter for inline proportional bar meters and sparklines."
  (let ((state (sheet-app-state app)))
    (lambda (canvas theme cx cy cw ch cell col-idx row-idx selected-p)
      (declare (ignore cell))
      (let* ((src (sheet-source state))
             (cols (and src (source-columns src)))
             (idxs (sheet-visible-indices state)))
        (when (and cols (< col-idx (length cols)) (< row-idx (length idxs)))
          (let* ((col (aref cols col-idx))
                 (src-idx (aref idxs row-idx))
                 (rcache (%sheet-raw-cache state))
                 (raws (and rcache (< src-idx (length rcache)) (aref rcache src-idx)))
                 (raw (and raws (< col-idx (length raws)) (aref raws col-idx))))
            (cond
              ;; Inline sparkline cell for :series vectors.
              ((and (column-sparkline-p col)
                    (typep raw '(simple-array single-float (*)))
                    (plusp (length raw))
                    (> cw 16) (> ch 10))
               (let ((mx 1.0f0))
                 (dotimes (i (length raw))
                   (when (> (aref raw i) mx) (setf mx (aref raw i))))
                 (canvas-draw-sparkline canvas (+ cx 3) (+ cy 2) (- cw 6) (- ch 4)
                                        raw mx
                                        (if selected-p (theme-well-dim-bg theme) (theme-well-base theme))
                                        (theme-well-dim-bg theme)
                                        (theme-role-color theme (or (column-color-role col) :ok) :well)))
               t)
              ;; Inline proportional bar meter behind right-aligned numeric cell text.
              ((and (sheet-bars-enabled-p state)
                    (column-bar-max col)
                    (realp raw)
                    (> cw 28) (> ch 10))
               (let* ((maxes (%sheet-bar-maxes state))
                      (mv (if (< col-idx (length maxes)) (aref maxes col-idx) 1.0f0))
                      (bar-col (theme-role-color theme (or (column-bar-role col) :accent) :well))
                      (dim-col (theme-well-dim-bg theme))
                      (ecache (%sheet-entry-cache state))
                      (entry (and ecache (< src-idx (length ecache)) (aref ecache src-idx)))
                      (strs (and entry (cdr entry)))
                      (txt (if (and strs (< col-idx (length strs))) (aref strs col-idx) ""))
                      (fg (if selected-p
                              (if (litho-theme-p theme)
                                  (generix.ui::%litho-selection-fg theme)
                                  (bevel-ramp-fg (theme-active-ramp theme)))
                              (theme-well-fg theme))))
                 (canvas-draw-bar-meter canvas (+ cx 4) (+ cy (- ch 5)) (- cw 8) 3
                                        raw mv dim-col bar-col bar-col bar-col nil
                                        :fixed-rgba bar-col :proportional-p t)
                 (let ((tx (max (+ cx 4) (- (+ cx cw) 6 (measure-text txt :font :mono-small)))))
                   (canvas-draw-text canvas txt tx (+ cy (max 1 (floor (- ch 17) 2)))
                                     fg :font :mono-small)))
               t)
              (t nil))))))))

(defun %sync-sheet-table (app &key (reset-widths-p nil))
  "Bind SHEET-VIEW-STATE's filtered/sorted index vector to the virtualized UI-TABLE."
  (let* ((state (sheet-app-state app))
         (src (sheet-source state))
         (tbl (%sw app :table))
         (back-btn (%sw app :back-btn))
         (title-lbl (%sw app :title-label)))
    (when back-btn
      (setf (ui-enabled-p back-btn) (not (null (sheet-history state)))))
    (when title-lbl
      (setf (ui-label-text title-lbl) (if src (source-title src) "Lisp Sheet")))
    (when (and tbl src)
      (let* ((sc (%sw app :source-cycle))
             (matched-id (typecase src
                           (protocol-registry-source (protocol-source-registry src))
                           (process-table-source :processes)
                           (device-tree-source :devices)
                           (directory-table-source :directory)
                           (switchyard-table-source :switchyard)
                           (otherwise nil))))
        (when (and sc matched-id (not (eq matched-id (ui-value sc))))
          (setf (ui-value sc) matched-id)))
      (let* ((cols (source-columns src))
             (ncols (length cols))
             (headers (loop for c across cols collect (column-label c)))
             (sort-keys (loop for i below ncols collect i))
             (aligns (map 'vector #'column-align cols))
             (specs (map 'vector (lambda (c)
                                   (list :align (column-align c)
                                         :color-role (column-color-role c)))
                         cols))
             (idxs (sheet-visible-indices state)))
        (setf (table-headers tbl) headers
              (table-sort-keys tbl) sort-keys
              (table-sort-key tbl) (sheet-sort-col state)
              (table-sort-ascending tbl) (sheet-sort-asc state)
              (table-column-aligns tbl) aligns
              (table-column-specs tbl) specs
              (table-selected-column tbl) (sheet-selected-col state))
        (when (or reset-widths-p
                  (null (table-column-widths tbl))
                  (/= (length (table-column-widths tbl)) ncols))
          (setf (table-column-widths tbl) (map 'vector #'column-width cols)))
        (table-set-indexed-source
         tbl (length idxs)
         (lambda (vis-idx)
           (%ensure-row-cached state (aref idxs vis-idx)))
         :obj-fn (lambda (vis-idx)
                   (car (%ensure-row-cached state (aref idxs vis-idx)))))))
    (%sync-stats-widgets app)))

(defun sheet-load-source (app source &key (push-history-p nil) (reset-filter-p t))
  "Load TABULAR-SOURCE into SHEET-APP, optionally pushing the previous view onto the breadcrumb stack."
  (let ((state (sheet-app-state app)))
    (when (and push-history-p (sheet-source state))
      (push (list (sheet-source state) (sheet-filter-query state)
                  (sheet-sort-col state) (sheet-sort-asc state))
            (sheet-history state)))
    (setf (sheet-source state) source
          (sheet-grouped-p state) nil
          (sheet-pre-group-source state) nil
          (sheet-sort-col state) nil
          (sheet-sort-asc state) t
          (sheet-selected-col state) 0)
    (when reset-filter-p
      (setf (sheet-filter-query state) "")
      (let ((fi (%sw app :filter-input)))
        (when fi (setf (ui-value fi) ""))))
    (%reset-sheet-caches state)
    (%recompute-view-indices state)
    (%sync-sheet-table app :reset-widths-p t)
    (when (typep source 'switchyard-table-source)
      (source-refresh source :async-channel (sheet-async-channel state))
      (%set-sheet-status app "Fetching Switchyard inventory asynchronously..."))
    (unless (typep source 'switchyard-table-source)
      (%set-sheet-status app (format nil "Loaded ~A (~D rows)"
                                     (source-title source) (source-row-count source))))
    app))

(defun sheet-go-back (app)
  "Pop the previous sheet view from the drill-down breadcrumb stack."
  (let* ((state (sheet-app-state app))
         (prev (pop (sheet-history state))))
    (when prev
      (destructuring-bind (src fq sc sa) prev
        (setf (sheet-source state) src
              (sheet-filter-query state) fq
              (sheet-sort-col state) sc
              (sheet-sort-asc state) sa
              (sheet-grouped-p state) nil
              (sheet-pre-group-source state) nil)
        (let ((fi (%sw app :filter-input)))
          (when fi (setf (ui-value fi) fq)))
        (%reset-sheet-caches state)
        (%recompute-view-indices state)
        (%sync-sheet-table app :reset-widths-p t)
        (%set-sheet-status app (format nil "Returned to ~A" (source-title src)))
        t))))

(defun %sheet-selected-row-and-cell (app)
  "Return (VALUES ROW-OBJ CELL-VAL COLUMN-SPEC ROW-INDEX) for the current selection in SHEET-APP."
  (let* ((state (sheet-app-state app))
         (src (sheet-source state))
         (tbl (%sw app :table))
         (idxs (sheet-visible-indices state)))
    (when (and src tbl (plusp (length idxs)))
      (let* ((vis-idx (or (table-find-row-index tbl (ui-value tbl)) 0))
             (src-idx (aref idxs (min vis-idx (1- (length idxs)))))
             (row (source-row-at src src-idx))
             (cols (source-columns src))
             (col-idx (min (max 0 (or (sheet-selected-col state) 0)) (max 0 (1- (length cols)))))
             (col (when (plusp (length cols)) (aref cols col-idx)))
             (cell-val (when col (source-cell-value src row col))))
        (values (source-row-object src row) cell-val col src-idx row)))))

(defun %find-open-workbench ()
  "Return the currently live WORKBENCH-APP in the active desktop session, or NIL."
  (let* ((s generix.session:*active-session*)
         (win (and s (generix.session:session-workbench-win s))))
    (or (and win (generix.windows:native-window-live-p win)
             (generix.windows:native-window-app win))
        (maphash (lambda (wb ignored)
                   (declare (ignore ignored))
                   (return-from %find-open-workbench wb))
                 generix.workbench::*live-workbenches*)
        nil)))

(defun sheet-inspect-selected (app &key (cell-p nil))
  "Inspect the selected row (or cell when CELL-P is true) in Workbench's :INSPECT drawer or Object Inspector."
  (multiple-value-bind (row-obj cell-val col) (%sheet-selected-row-and-cell app)
    (let ((target (if (and cell-p col (not (column-sensitive-p col))) cell-val row-obj)))
      (when (or target cell-p)
        (let ((wb (or (sheet-workbench-app app) (%find-open-workbench))))
          (cond
            (wb
             (generix.workbench::inspect-value wb target)
             (%set-sheet-status app (format nil "Inspecting ~A" (if cell-p (column-label col) "row"))))
            (t
             (ignore-errors (invoke-command 'inspect-anything target))
             (%set-sheet-status app "Opened in Object Inspector"))))))))

(defun sheet-splice-selected (app &key (cell-p nil))
  "Splice the selected row or cell object into Workbench Editor/REPL or Presentation Listener."
  (multiple-value-bind (row-obj cell-val col) (%sheet-selected-row-and-cell app)
    (let ((target (if (and cell-p col (not (column-sensitive-p col))) cell-val row-obj)))
      (when (or target cell-p)
        (let ((wb (or (sheet-workbench-app app) (%find-open-workbench))))
          (cond
            (wb
             (generix.workbench::splice-doc-object wb target)
             (%set-sheet-status app "Spliced selection into Workbench"))
            (t
             (let* ((s generix.session:*active-session*)
                    (lwin (and s (generix.session::session-listener-win s)))
                    (lapp (and lwin (generix.windows:native-window-app lwin))))
               (when lapp
                 (ignore-errors
                   (generix.apps:listener-app-splice-object lapp target (format-cell-value target col)))))
             (%set-sheet-status app "Spliced selection into Listener"))))))))

(defun sheet-jump-to-source (app)
  "Jump to the Lisp/file source location of the selected row in Workbench Editor (M-. behavior)."
  (multiple-value-bind (row-obj cell-val col src-idx raw-row) (%sheet-selected-row-and-cell app)
    (declare (ignore row-obj cell-val col src-idx))
    (let* ((state (sheet-app-state app))
           (src (sheet-source state))
           (loc (and src raw-row (source-location-of-row src raw-row))))
      (if loc
          (let ((path (if (consp loc) (car loc) loc))
                (line (if (consp loc) (cdr loc) 1))
                (wb (or (sheet-workbench-app app) (%find-open-workbench))))
            (if wb
                (progn
                  (generix.workbench:open-file-at-line wb path line)
                  (%set-sheet-status app (format nil "Opened ~A" (file-namestring path))))
                (progn
                  (ignore-errors (invoke-command 'edit-source path))
                  (%set-sheet-status app (format nil "Edited ~A" (file-namestring path))))))
          (%set-sheet-status app "No source location for selected row")))))

(defun sheet-toggle-group (app)
  "Toggle group-by aggregation on the currently focused column."
  (let* ((state (sheet-app-state app))
         (src (sheet-source state)))
    (cond
      ((sheet-grouped-p state)
       (let ((orig (sheet-pre-group-source state)))
         (when orig
           (setf (sheet-grouped-p state) nil
                 (sheet-pre-group-source state) nil
                 (sheet-source state) orig)
           (%reset-sheet-caches state)
           (%recompute-view-indices state)
           (%sync-sheet-table app :reset-widths-p t)
           (%set-sheet-status app "Ungrouped"))))
      ((and src (plusp (length (source-columns src))))
       (let* ((col-idx (min (max 0 (or (sheet-selected-col state) 0))
                            (1- (length (source-columns src)))))
              (grouped (group-sheet-rows src (sheet-visible-indices state) col-idx)))
         (setf (sheet-pre-group-source state) src
               (sheet-grouped-p state) t
               (sheet-source state) grouped
               (sheet-sort-col state) 1
               (sheet-sort-asc state) nil)
         (%reset-sheet-caches state)
         (%recompute-view-indices state)
         (%sync-sheet-table app :reset-widths-p t)
         (%set-sheet-status app (format nil "Grouped by ~A (~D groups)"
                                        (column-label (aref (source-columns src) col-idx))
                                        (source-row-count grouped))))))))

(defun sheet-apply-derive-input (app)
  "Parse \"Name: (expr)\" or \"(expr)\" from the derived-column input and append a computed column."
  (let* ((inp (%sw app :derive-input))
         (raw (string-trim '(#\Space #\Tab) (if inp (ui-value inp) "")))
         (state (sheet-app-state app))
         (src (sheet-source state)))
    (when (and src (plusp (length raw)))
      (let* ((colon (position #\: raw))
             (has-name (and colon (> colon 0) (< colon (1- (length raw)))
                            (not (char= (char raw 0) #\())))
             (label (if has-name
                        (string-trim '(#\Space #\Tab) (subseq raw 0 colon))
                        (format nil "Calc ~D" (1+ (length (source-columns src))))))
             (expr (if has-name
                       (string-trim '(#\Space #\Tab) (subseq raw (1+ colon)))
                       raw)))
        (handler-case
            (progn
              (add-derived-column src label expr :target (sheet-eval-target state))
              (%reset-sheet-caches state)
              (%recompute-view-indices state)
              (%sync-sheet-table app :reset-widths-p nil)
              (when inp (setf (ui-value inp) ""))
              (%set-sheet-status app (format nil "Added derived column ~A (~A)"
                                             label (sheet-eval-target state))))
          (error (c)
            (%set-sheet-status app (format nil "Derive error: ~A" c))))))))

(defun sheet-export-action (app format-kind)
  "Export current filtered view as :CSV, :JSON, :SEXP, :MARKDOWN, or :NOTE."
  (let* ((state (sheet-app-state app))
         (src (sheet-source state))
         (idxs (sheet-visible-indices state)))
    (when src
      (handler-case
          (ecase format-kind
            (:note
             (let ((path (export-sheet-to-silverbullet-note
                          src :indices idxs
                              :filter-query (sheet-filter-query state)
                              :workbench-app (or (sheet-workbench-app app) (%find-open-workbench)))))
               (%set-sheet-status app (format nil "Saved note ~A" (file-namestring path)))))
            ((:csv :json :sexp :markdown)
             (let ((text (ecase format-kind
                           (:csv (export-sheet-csv src :indices idxs))
                           (:json (export-sheet-json src :indices idxs))
                           (:sexp (export-sheet-sexp src :indices idxs))
                           (:markdown (export-sheet-markdown src :indices idxs))))
                   (s generix.session:*active-session*))
               (when s
                 (ignore-errors
                   (generix.hal:copy-clipboard-text
                    (generix.tier1:engine-backend (generix.session:session-engine s))
                    text)))
               (%set-sheet-status app (format nil "Copied ~A (~D chars)"
                                              (string-upcase (symbol-name format-kind))
                                              (length text))))))
        (error (c)
          (%set-sheet-status app (format nil "Export error: ~A" c)))))))

(defun sheet-poll-async (app)
  "Drain async fetch completions for SHEET-APP with 0 B allocation when idle."
  (let* ((state (sheet-app-state app))
         (msgs (generix.async:channel-drain (sheet-async-channel state))))
    (when msgs
      (dolist (msg msgs)
        (let ((src (sheet-source state)))
          (when (typep src 'switchyard-table-source)
            (case (car msg)
              (:ok
               (%apply-sy-records src (second msg))
               (%reset-sheet-caches state)
               (%recompute-view-indices state)
               (%sync-sheet-table app :reset-widths-p t)
               (%set-sheet-status app (format nil "Synced ~A (~D rows)"
                                              (source-title src) (source-row-count src))))
              (:error
               (%set-sheet-status app (format nil "Switchyard error: ~A" (second msg))))))))
      t)))

(defmethod ui-handle-key ((body sheet-body-container) kc ks mods state)
  (declare (ignore kc))
  (let* ((app (sheet-body-app body))
         (root (ui-root-of body))
         (focused (and root (ui-focused-node root))))
    (when (and (= state 1) (not (typep focused 'ui-text-input)))
      (cond
        ;; Alt+. -> jump to source
        ((and (logtest mods #x08) (= ks #x2e))
         (sheet-jump-to-source app) t)
        ((zerop (logand mods #x4c))
         (case ks
           (#x69 (sheet-inspect-selected app) t)           ; i
           (#x49 (sheet-inspect-selected app :cell-p t) t) ; I
           (#x73 (sheet-splice-selected app) t)            ; s
           (#x53 (sheet-splice-selected app :cell-p t) t)  ; S
           (#x67 (sheet-toggle-group app) t)               ; g
           (#x72 (let ((src (sheet-source (sheet-app-state app))))
                   (when src
                     (source-refresh src :async-channel (sheet-async-channel (sheet-app-state app)))
                     (%reset-sheet-caches (sheet-app-state app))
                     (%recompute-view-indices (sheet-app-state app))
                     (%sync-sheet-table app)
                     (%set-sheet-status app "Refreshed")))
                 t)                                        ; r
           (#xff08 (when (sheet-go-back app) t))           ; BackSpace
           (otherwise nil)))))))

(defun %build-sheet-ui (app initial-source)
  (let* ((state (sheet-app-state app))
         (source-opts (loop for (id label) in *builtin-source-specs* collect (cons id label)))
         (source-cycle (%reg-sw app :source-cycle
                         (make-instance 'ui-cycle-button
                                        :prefix "Source: "
                                        :options source-opts
                                        :value :commands
                                        :hint "Left/Right click to cycle live Generix data sources"
                                        :on-change (lambda (btn val)
                                                     (declare (ignore btn))
                                                     (sheet-load-source app (open-builtin-source val))))))
         (back-btn (%reg-sw app :back-btn
                     (ui-btn "← Back" (lambda () (sheet-go-back app))
                             :enabled-p nil :hint "Return to parent table (BackSpace)")))
         (refresh-btn (ui-btn "Refresh"
                              (lambda ()
                                (let ((src (sheet-source state)))
                                  (when src
                                    (source-refresh src :async-channel (sheet-async-channel state))
                                    (%reset-sheet-caches state)
                                    (%recompute-view-indices state)
                                    (%sync-sheet-table app)
                                    (%set-sheet-status app "Refreshed"))))
                              :hint "Refresh live data source (r)"))
         (group-btn (%reg-sw app :group-btn
                      (ui-btn "Group" (lambda () (sheet-toggle-group app))
                              :active-fn (lambda () (sheet-grouped-p state))
                              :hint "Group rows by active column with numeric aggregates (g)")))
         (bars-btn (%reg-sw app :bars-btn
                     (ui-btn "Bars" (lambda ()
                                      (setf (sheet-bars-enabled-p state) (not (sheet-bars-enabled-p state)))
                                      (let ((tbl (%sw app :table)))
                                        (when tbl (ui-invalidate tbl))))
                             :active-fn (lambda () (sheet-bars-enabled-p state))
                             :hint "Toggle inline proportional bar meters on numeric columns")))
         (title-lbl (%reg-sw app :title-label
                      (ui-lbl "Lisp Sheet" :color-role :accent :font :ui-bold :weight 1 :shrink-p t)))
         (filter-input (%reg-sw app :filter-input
                         (make-instance 'ui-text-input
                                        :value ""
                                        :font :mono
                                        :weight 2
                                        :min-w 160
                                        :tooltip "Filter: plain text or safe Lisp form like (> rss 104857600)"
                                        :on-change (lambda (node val)
                                                     (declare (ignore node))
                                                     (setf (sheet-filter-query state) (or val ""))
                                                     (%recompute-view-indices state)
                                                     (%sync-sheet-table app)))))
         (target-cycle (%reg-sw app :target-cycle
                         (make-instance 'ui-cycle-button
                                        :options '((:sandbox . "SANDBOX") (:live . "LIVE"))
                                        :value :sandbox
                                        :hint "Toggle Tier 2 derived-column evaluator: SANDBOX worker vs bounded LIVE image"
                                        :on-change (lambda (btn val)
                                                     (declare (ignore btn))
                                                     (setf (sheet-eval-target state) val)
                                                     (%set-sheet-status app (format nil "Tier 2 target: ~A" val))))))
         (derive-input (%reg-sw app :derive-input
                         (make-instance 'ui-text-input
                                        :value ""
                                        :font :mono
                                        :weight 1
                                        :min-w 140
                                        :tooltip "Derived column: Label: (expr) e.g. MiB: (/ rss 1048576.0) — press Enter"
                                        :action (lambda (node)
                                                  (declare (ignore node))
                                                  (sheet-apply-derive-input app)))))
         (derive-btn (ui-btn "+ Col" (lambda () (sheet-apply-derive-input app))
                             :hint "Append read-only derived column using SANDBOX or LIVE evaluator"))
         (filter-badge (%reg-sw app :filter-badge
                         (make-instance 'ui-badge :caption "All rows" :surface :sunken-well
                                                  :color-role :muted :min-w 80)))
         (table (%reg-sw app :table
                  (make-instance 'ui-table
                                 :sticky-header-p t
                                 :resizable-columns-p t
                                 :virtualize-p t
                                 :cell-renderer (%sheet-cell-renderer app)
                                 :on-sort (lambda (col-idx)
                                            (if (eql col-idx (sheet-sort-col state))
                                                (setf (sheet-sort-asc state) (not (sheet-sort-asc state)))
                                                (setf (sheet-sort-col state) col-idx
                                                      (sheet-sort-asc state) t))
                                            (%recompute-view-indices state)
                                            (%sync-sheet-table app))
                                 :on-cell-select (lambda (tbl row-obj col-idx)
                                                   (declare (ignore tbl row-obj))
                                                   (unless (eql col-idx (sheet-selected-col state))
                                                     (setf (sheet-selected-col state) col-idx)
                                                     (let ((src (sheet-source state)))
                                                       (when src
                                                         (setf (sheet-stats state)
                                                               (compute-column-stats
                                                                src (sheet-visible-indices state) col-idx))
                                                         (%sync-stats-widgets app)))))
                                 :on-row-activate (lambda (tbl row-obj col-idx)
                                                    (declare (ignore tbl row-obj))
                                                    (multiple-value-bind (ro cv col src-idx raw-row)
                                                        (%sheet-selected-row-and-cell app)
                                                      (declare (ignore ro cv src-idx))
                                                      (let* ((src (sheet-source state))
                                                             (target-col (or col
                                                                             (when (and col-idx (< col-idx (length (source-columns src))))
                                                                               (aref (source-columns src) col-idx))))
                                                             (child (and src raw-row
                                                                         (source-drill-down src raw-row target-col))))
                                                        (if child
                                                            (sheet-load-source app child :push-history-p t)
                                                            (sheet-inspect-selected app))))))))
         (scroll (%reg-sw app :scroll (ui-scroll table :well-p t :weight 1 :shrink-p t)))
         (summary-lbl (%reg-sw app :summary-label (ui-lbl "0 rows" :font :mono-small :color-role :accent)))
         (stats-lbl (%reg-sw app :stats-label (ui-lbl "" :font :mono-small :color-role :well :weight 1 :shrink-p t)))
         (stats-spark (%reg-sw app :stats-spark
                        (make-instance 'ui-sparkline :min-w 108 :min-h 20 :visible-p nil :color-role :accent)))
         (status-lbl (%reg-sw app :status-label (ui-lbl "Ready" :font :mono-small :color-role :muted)))
         (top-bar (ui-toolbar back-btn source-cycle refresh-btn group-btn bars-btn title-lbl))
         (query-bar (ui-toolbar (ui-lbl "Filter" :font :mono-small :color-role :muted)
                                filter-input filter-badge
                                target-cycle
                                (ui-lbl "Derive" :font :mono-small :color-role :muted)
                                derive-input derive-btn))
         (action-bar (ui-toolbar
                      (ui-btn "Inspect" (lambda () (sheet-inspect-selected app)) :hint "Inspect row (i)")
                      (ui-btn "Cell" (lambda () (sheet-inspect-selected app :cell-p t)) :hint "Inspect cell value (I)")
                      (ui-btn "Splice" (lambda () (sheet-splice-selected app)) :hint "Splice row into Workbench (s)")
                      (ui-btn "Source" (lambda () (sheet-jump-to-source app)) :hint "Jump to source (Alt+.)")
                      (ui-btn "Agent" (lambda ()
                                        (generix.agentic:present-to-agent state)
                                        (%set-sheet-status app "Dispatched sheet packet to Agent"))
                              :hint "Send filtered table packet via present-to-agent")
                      (ui-lbl "Export:" :font :mono-small :color-role :muted)
                      (ui-btn "CSV" (lambda () (sheet-export-action app :csv)) :hint "Copy CSV to clipboard")
                      (ui-btn "JSON" (lambda () (sheet-export-action app :json)) :hint "Copy JSON to clipboard")
                      (ui-btn "S-exp" (lambda () (sheet-export-action app :sexp)) :hint "Copy S-exp to clipboard")
                      (ui-btn "MD" (lambda () (sheet-export-action app :markdown)) :hint "Copy Markdown table")
                      (ui-btn "→ Note" (lambda () (sheet-export-action app :note)) :hint "Write atomic SilverBullet Note")))
         (footer (ui-status-bar summary-lbl stats-lbl stats-spark status-lbl))
         (body (make-instance 'sheet-body-container
                              :app app :padding 0 :gap 2 :weight 1
                              :children (list top-bar query-bar action-bar scroll footer))))
    (setf (sheet-body app) body)
    (sheet-load-source app (or initial-source (open-builtin-source :commands)))
    body))

(defmethod initialize-instance :after ((app sheet-app) &key source)
  (let ((body (%build-sheet-ui app source)))
    (setf (gethash app *live-sheet-apps*) t)
    (unless (sheet-embedded-p app)
      (ui-attach (ui-app-root app) body))))

(defmethod app-window-closing :before ((app sheet-app) win)
  (declare (ignore win))
  (remhash app *live-sheet-apps*))

;;; ---------------------------------------------------------------------------
;;; Lazy Workbench Host Wrapper (Dual-Hosted Pattern matching Side2 & Switchyard)
;;; ---------------------------------------------------------------------------

(defclass sheet-workbench-host (ui-vstack)
  ((workbench-app :initarg :workbench-app :reader host-workbench-app)
   (sheet-app :initform nil :accessor host-sheet-app)
   (pending-source :initform nil :accessor host-pending-source))
  (:default-initargs :padding 0 :gap 0 :weight 1)
  (:documentation "Lazy container hosting an embedded SHEET-APP inside Super-Workbench's :SHEET mode."))

(defun %ensure-host-sheet (host)
  (or (host-sheet-app host)
      (let* ((wb (host-workbench-app host))
             (pending (shiftf (host-pending-source host) nil))
             (app (make-instance 'sheet-app
                                 :embedded t
                                 :workbench-app wb
                                 :source pending)))
        (setf (host-sheet-app host) app)
        (ui-rebuild-children host (list (sheet-body app)))
        app)))

(defmethod ui-layout :before ((host sheet-workbench-host) x y w h)
  (declare (ignore x y w h))
  (unless (host-sheet-app host)
    (%ensure-host-sheet host)))

(defun make-sheet-workbench-view (wb)
  "Construct and register a lazy SHEET-WORKBENCH-HOST for Super-Workbench instance WB."
  (let ((host (make-instance 'sheet-workbench-host :workbench-app wb)))
    (setf (gethash wb *workbench-sheet-hosts*) host)
    host))

;;; ---------------------------------------------------------------------------
;;; Standalone Application, Desktop Commands, REPL & Inspector Hooks
;;; ---------------------------------------------------------------------------

(define-application lisp-sheet (:title "Lisp Sheet" :default-activity :dev)
  "Structured Data Explorer and Tabular Inspector for live CL collections, CSV/JSON/S-exp files, and Generix system sources."
  (make-instance 'sheet-app))

(defun open-lisp-sheet (&key source title columns)
  "Open a standalone Lisp Sheet window, optionally seeded with SOURCE (any tabular object, file path, or built-in source keyword)."
  (let* ((win (generix.session:open-session-tool 'lisp-sheet))
         (app (and win (generix.windows:native-window-app win))))
    (when (and app source (typep app 'sheet-app))
      (let ((resolved (cond
                        ((typep source 'tabular-source) source)
                        ((keywordp source) (open-builtin-source source))
                        ((pathnamep source) (open-data-file source))
                        ((and (stringp source) (probe-file source)) (open-data-file source))
                        (t (make-tabular-source source :title title :columns columns)))))
        (sheet-load-source app resolved)))
    win))

(defun %open-in-workbench-sheet (object &key title columns (split-p :auto) app)
  (let* ((wb (or app (%find-open-workbench)
                 (let ((w (generix.session:open-session-tool 'generix.workbench::lisp-workbench)))
                   (and w (generix.windows:native-window-app w)))))
         (src (cond
                ((typep object 'tabular-source)
                 (when title (setf (%source-title object) title))
                 object)
                ((keywordp object) (open-builtin-source object))
                ((pathnamep object) (open-data-file object))
                ((and (stringp object) (probe-file object)) (open-data-file object))
                (t (make-tabular-source object :title title :columns columns)))))
    (cond
      (wb
       (let ((host (gethash wb *workbench-sheet-hosts*)))
         (if host
             (let ((sapp (%ensure-host-sheet host)))
               (sheet-load-source sapp src :push-history-p t))
             (progn
               ;; Ensure mode body is realized on Workbench first.
               (generix.workbench:select-mode wb :sheet)
               (let ((h2 (gethash wb *workbench-sheet-hosts*)))
                 (when h2 (sheet-load-source (%ensure-host-sheet h2) src))))))
       (let ((want-split (if (eq split-p :auto)
                             (eq (generix.workbench:workbench-mode wb) :repl)
                             split-p)))
         (if want-split
             (generix.workbench:workbench-split-open wb :sheet)
             (generix.workbench:select-mode wb :sheet)))
       src)
      (t
       (open-lisp-sheet :source src)
       src))))

(defun inspect-table (object &key title columns (split-p :auto) app)
  "Open OBJECT in Lisp Sheet inside Super-Workbench (marshalling safely onto the UI thread when called from a live REPL job).
When SPLIT-P is :AUTO (default) and Workbench is in :REPL mode, opens :SHEET side-by-side in the secondary split pane."
  (if generix.workbench-eval::*live-job*
      (progn
        (generix.workbench-eval:queue-desktop-command
         (lambda () (%open-in-workbench-sheet object :title title :columns columns :split-p split-p :app app)))
        object)
      (%open-in-workbench-sheet object :title title :columns columns :split-p split-p :app app)))

(generix.protocol::%register-command
 'inspect-table
 "Open a tabular Lisp object, collection, hash-table, or data file in Lisp Sheet."
 '((:var object :type presentation-object))
 nil
 #'inspect-table
 (or *compile-file-truename* *load-truename*))

;;; ---------------------------------------------------------------------------
;;; Super-Workbench Mode Registration, MCP Tools & Session Poller
;;; ---------------------------------------------------------------------------

(defun %poll-live-sheets (&optional session)
  (declare (ignore session))
  (maphash (lambda (app ignored)
             (declare (ignore ignored))
             (sheet-poll-async app))
           *live-sheet-apps*)
  nil)

(defun %register-sheet-workbench-integration ()
  (setf generix.workbench:*tabular-object-predicate* #'tabular-object-p
        generix.workbench:*inspect-table-fn*
        (lambda (obj &key title columns (split-p nil) app)
          (%open-in-workbench-sheet obj :title title :columns columns :split-p split-p :app app)))
  (generix.workbench:define-workbench-mode :sheet
    :label "Sheet"
    :order 35
    :key-chord "Ctrl+Alt+D"
    :icon :inspector
    :description "Ctrl+Alt+D · Lisp Sheet structured data explorer & tabular inspector"
    :header-builder (lambda (wb)
                      (ui-btn "Pop Out"
                              (lambda ()
                                (let* ((host (gethash wb *workbench-sheet-hosts*))
                                       (sapp (and host (host-sheet-app host)))
                                       (src (and sapp (sheet-source (sheet-app-state sapp)))))
                                  (open-lisp-sheet :source src)))
                              :hint "Open current sheet in a standalone Lisp Sheet window"))
    :body-builder #'make-sheet-workbench-view
    :on-enter (lambda (wb)
                (let ((host (gethash wb *workbench-sheet-hosts*)))
                  (when host (%ensure-host-sheet host))))
    :poll-fn (lambda (wb)
               (let* ((host (gethash wb *workbench-sheet-hosts*))
                      (sapp (and host (host-sheet-app host))))
                 (when sapp (sheet-poll-async sapp)))))
  ;; Register Workbench MCP tools for Lisp Sheet
  (when (fboundp 'generix.workbench:register-workbench-mcp-tool)
    (generix.workbench:register-workbench-mcp-tool
     "wb_open_table"
     "Open a built-in Generix live table (commands, settings, protocols, applications, keymaps, processes, devices, directory, switchyard) or a CSV/TSV/JSON/JSONL/S-exp file in Lisp Sheet."
     (json-object
      "type" "object"
      "properties" (json-object
                    "source" (json-object "type" "string"
                                          "description" "Built-in source name or absolute file path.")
                    "split" (json-object "type" "boolean"
                                         "description" "Open side-by-side in secondary split pane.")))
     (lambda (wb args)
       (let* ((raw (or (json-field args "source") "commands"))
              (split (json-truthy-p (json-field args "split")))
              (kw (find raw *builtin-source-specs*
                        :key (lambda (s) (string-downcase (symbol-name (first s))))
                        :test #'string-equal))
              (target (cond (kw (first kw))
                            ((probe-file raw) (pathname raw))
                            (t (error "Unknown table source or missing file: ~A" raw))))
              (src (%open-in-workbench-sheet target :split-p split :app wb)))
         (json-object "title" (source-title src)
                      "rows" (source-row-count src)
                      "columns" (map 'vector #'column-label (source-columns src))))))
    (generix.workbench:register-workbench-mcp-tool
     "wb_query_table"
     "Filter, sort, and query the currently open Lisp Sheet in Super-Workbench, returning JSON rows and column stats."
     (json-object
      "type" "object"
      "properties" (json-object
                    "filter" (json-object "type" "string"
                                          "description" "Plain text or safe Lisp filter expression.")
                    "sort_column" (json-object "type" "integer"
                                               "description" "0-based column index to sort by.")
                    "ascending" (json-object "type" "boolean"
                                             "description" "Sort ascending (default true).")
                    "limit" (json-object "type" "integer"
                                         "description" "Max rows returned (default 50).")))
     (lambda (wb args)
       (let* ((host (or (gethash wb *workbench-sheet-hosts*)
                        (progn (generix.workbench:select-mode wb :sheet)
                               (gethash wb *workbench-sheet-hosts*))))
              (sapp (and host (%ensure-host-sheet host)))
              (state (and sapp (sheet-app-state sapp)))
              (src (and state (sheet-source state))))
         (unless src (error "No table loaded in Lisp Sheet"))
         (let ((flt (json-field args "filter"))
               (scol (json-field args "sort_column"))
               (asc-raw (json-field args "ascending" :unset))
               (limit (max 1 (min 500 (or (json-field args "limit") 50)))))
           (when (stringp flt)
             (setf (sheet-filter-query state) flt)
             (let ((fi (%sw sapp :filter-input)))
               (when fi (setf (ui-value fi) flt))))
           (when (integerp scol)
             (setf (sheet-sort-col state) scol))
           (unless (eq asc-raw :unset)
             (setf (sheet-sort-asc state) (json-truthy-p asc-raw)))
           (%recompute-view-indices state)
           (%sync-sheet-table sapp)
           (let* ((idxs (sheet-visible-indices state))
                  (cols (source-columns src))
                  (n (min limit (length idxs)))
                  (out (make-array n)))
             (dotimes (i n)
               (let ((row (source-row-at src (aref idxs i)))
                     (ht (make-hash-table :test #'equal)))
                 (loop for c across cols do
                   (setf (gethash (column-label c) ht)
                         (if (column-sensitive-p c)
                             "[redacted]"
                             (format-cell-value (source-cell-value src row c) c :max-len 256))))
                 (setf (aref out i) ht)))
             (json-object "title" (source-title src)
                          "total_rows" (source-row-count src)
                          "matched_rows" (length idxs)
                          "filter_note" (sheet-filter-note state)
                          "rows" out)))))))
  ;; Register session poller for standalone Lisp Sheet windows.
  (when (fboundp 'generix.session:register-session-poller)
    (generix.session:register-session-poller 'sheet-async-poller #'%poll-live-sheets)))

(%register-sheet-workbench-integration)
