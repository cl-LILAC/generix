(in-package #:generix.sheet)

;;; ===========================================================================
;;; Two-Tier Live Query Engine, Sorting, Grouping, Derived Columns & Stats
;;; ===========================================================================

;;; ---------------------------------------------------------------------------
;;; Tier 1: Zero-Risk Instant AST Evaluator (Unifying File-Browser & Process-Inspector)
;;; ---------------------------------------------------------------------------

(defun %normalize-col-token (x)
  (string-upcase
   (substitute #\- #\_
               (substitute #\- #\Space
                           (cond ((stringp x) x)
                                 ((symbolp x) (symbol-name x))
                                 (t (princ-to-string x)))))))

(defun %build-column-lookup (columns)
  "Build an EQUAL hash table mapping normalized column names/keys -> COLUMN-SPEC."
  (let ((tbl (make-hash-table :test #'equal)))
    (loop for col across columns do
      (setf (gethash (%normalize-col-token (column-label col)) tbl) col)
      (when (or (symbolp (column-key col)) (stringp (column-key col)))
        (setf (gethash (%normalize-col-token (column-key col)) tbl) col)))
    tbl))

(defun eval-sheet-ast (expr source row col-lookup)
  "Evaluate a safe whitelisted AST expression EXPR against ROW of SOURCE.
Supports column symbol lookup (raw typed values), boolean/numeric/string ops, and
never invokes CL:EVAL or mutates state."
  (cond
    ((or (numberp expr) (stringp expr) (characterp expr) (eq expr t) (null expr) (keywordp expr))
     expr)
    ((symbolp expr)
     (let* ((name (%normalize-col-token (symbol-name expr)))
            (col (gethash name col-lookup)))
       (cond
         (col (source-cell-value source row col))
         ((string= name "TRUE") t)
         ((string= name "FALSE") :false)
         ((string= name "ROW") (source-row-object source row))
         (t (error "Unknown column ~A" name)))))
    ((consp expr)
     (let* ((head (car expr))
            (op (if (symbolp head) (string-upcase (symbol-name head)) ""))
            (args (cdr expr)))
       (flet ((ev (x) (eval-sheet-ast x source row col-lookup))
              (truthy (v) (and v (not (eq v :false)))))
         (cond
           ((string= op "AND") (every (lambda (a) (truthy (ev a))) args))
           ((string= op "OR") (some (lambda (a) (truthy (ev a))) args))
           ((string= op "NOT") (not (truthy (ev (first args)))))
           ((string= op "NULL") (let ((v (ev (first args)))) (or (null v) (equal v ""))))
           ((string= op "IF")
            (if (truthy (ev (first args))) (ev (second args)) (ev (third args))))
           ((string= op "WHEN") (when (truthy (ev (first args))) (ev (second args))))
           ((string= op "UNLESS") (unless (truthy (ev (first args))) (ev (second args))))
           ((string= op "=")
            (let ((vals (mapcar #'ev args)))
              (if (every #'realp vals)
                  (apply #'= vals)
                  (every (lambda (v) (equalp (first vals) v)) (rest vals)))))
           ((string= op "/=")
            (let ((vals (mapcar #'ev args)))
              (if (every #'realp vals)
                  (apply #'/= vals)
                  (not (every (lambda (v) (equalp (first vals) v)) (rest vals))))))
           ((string= op "<") (apply #'< (mapcar #'ev args)))
           ((string= op "<=") (apply #'<= (mapcar #'ev args)))
           ((string= op ">") (apply #'> (mapcar #'ev args)))
           ((string= op ">=") (apply #'>= (mapcar #'ev args)))
           ((string= op "+") (apply #'+ (mapcar #'ev args)))
           ((string= op "-") (apply #'- (mapcar #'ev args)))
           ((string= op "*") (apply #'* (mapcar #'ev args)))
           ((string= op "/") (let ((vals (mapcar #'ev args)))
                               (unless (some #'zerop (rest vals)) (apply #'/ vals))))
           ((string= op "MOD") (mod (ev (first args)) (ev (second args))))
           ((string= op "ABS") (abs (ev (first args))))
           ((string= op "MIN") (apply #'min (mapcar #'ev args)))
           ((string= op "MAX") (apply #'max (mapcar #'ev args)))
           ((string= op "LENGTH") (let ((v (ev (first args)))) (if (typep v 'sequence) (length v) 0)))
           ((string= op "NUMBERP") (numberp (ev (first args))))
           ((string= op "STRINGP") (stringp (ev (first args))))
           ((string= op "SEARCH")
            (let ((needle (ev (first args)))
                  (hay (ev (second args))))
              (not (null (search (princ-to-string needle) (princ-to-string hay) :test #'char-equal)))))
           ((string= op "STRING-EQUAL")
            (string-equal (princ-to-string (ev (first args))) (princ-to-string (ev (second args)))))
           ((string= op "STRING<")
            (string-lessp (princ-to-string (ev (first args))) (princ-to-string (ev (second args)))))
           ((string= op "STRING>")
            (string-greaterp (princ-to-string (ev (first args))) (princ-to-string (ev (second args)))))
           ((string= op "EQUAL") (equal (ev (first args)) (ev (second args))))
           ((string= op "EQUALP") (equalp (ev (first args)) (ev (second args))))
           ((string= op "COL")
            (let ((col (gethash (%normalize-col-token (ev (first args))) col-lookup)))
              (if col (source-cell-value source row col) (error "Unknown column"))))
           (t (error "Disallowed operator ~A in safe filter" op))))))
    (t nil)))

(defun %read-safe-expr (text)
  "Read exactly one expression from TEXT with *READ-EVAL* NIL and # dispatch disabled."
  (let ((*read-eval* nil)
        (*readtable* (%safe-sexp-readtable))
        (*package* (find-package '#:generix.sheet)))
    (multiple-value-bind (form end) (read-from-string text t nil)
      (when (< end (length text))
        (let ((tail (string-trim '(#\Space #\Tab #\Newline) (subseq text end))))
          (when (plusp (length tail))
            (error "Unexpected trailing tokens"))))
      form)))

(defun compile-sheet-filter (query source)
  "Compile QUERY for SOURCE into (VALUES PREDICATE-OF-ROW STATUS-NOTE ERROR-P).
Empty query passes all rows. Bare text matches substring across visible columns.
Parenthesized queries compile via the Tier 1 safe whitelisted AST evaluator."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline) (or query ""))))
    (cond
      ((zerop (length trimmed))
       (values (constantly t) "All rows" nil))
      ((char= (char trimmed 0) #\()
       (handler-case
           (let ((form (%read-safe-expr trimmed))
                 (lookup (%build-column-lookup (source-columns source))))
             (values (lambda (row)
                       (let ((v (ignore-errors (eval-sheet-ast form source row lookup))))
                         (and v (not (eq v :false)))))
                     "Safe Lisp filter"
                     nil))
         (error (c)
           (values (constantly t)
                   (format nil "Filter editing: ~A" c)
                   t))))
      (t
       (let ((cols (source-columns source)))
         (values (lambda (row)
                   (loop for col across cols
                         thereis (and (not (column-sensitive-p col))
                                      (search trimmed
                                              (format-cell-value (source-cell-value source row col) col)
                                              :test #'char-equal))))
                 (format nil "Text: ~A" trimmed)
                 nil))))))

;;; ---------------------------------------------------------------------------
;;; Tier 2: SANDBOX / LIVE Expression Evaluator (Derived Columns & Custom Transforms)
;;; ---------------------------------------------------------------------------

(defun %row->serializable-plist (source row)
  "Convert ROW into a plain readable plist (excluding sensitive columns) for :SANDBOX worker eval."
  (let ((out nil))
    (loop for col across (source-columns source)
          unless (column-sensitive-p col)
            do (let* ((kw (intern (%normalize-col-token (column-label col)) :keyword))
                      (raw (source-cell-value source row col))
                      (safe (cond
                              ((or (numberp raw) (stringp raw) (null raw) (eq raw t) (eq raw :false) (keywordp raw))
                               raw)
                              ((symbolp raw) (symbol-name raw))
                              (t (format-cell-value raw col)))))
                 (setf out (list* kw safe out))))
    out))

(defun compile-tier2-expression (expr-string source &key (target :sandbox))
  "Compile a Tier 2 Lisp expression EXPR-STRING for SOURCE under :SANDBOX or :LIVE target.
In :LIVE mode, returns a 1-arg function of ROW executed inside WITH-BOUNDED-INTERACTIVE-EVALUATION
with ROW bound to the live row object and (COL key) / column-name symbol macros bound to typed cell values.
In :SANDBOX mode, evaluates on serialized row plists in a bounded Tier-2 worker when invoked."
  (check-type expr-string string)
  (check-type target (member :sandbox :live))
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline) expr-string))
         (cols (source-columns source))
         (lookup (%build-column-lookup cols)))
    (when (zerop (length trimmed))
      (error "Empty expression"))
    (ecase target
      (:live
       (let* ((*read-eval* nil)
              (*package* (find-package '#:generix.sheet))
              (form (read-from-string trimmed))
              (col-vars nil)
              (col-specs-list nil))
         (loop for col across cols do
           (let ((sym (intern (%normalize-col-token (column-label col)) '#:generix.sheet)))
             (unless (member sym col-vars)
               (push sym col-vars)
               (push col col-specs-list))))
         (setf col-vars (nreverse col-vars)
               col-specs-list (nreverse col-specs-list))
         (let* ((fn-form
                  `(lambda (source-arg row-arg lookup-arg)
                     (let ((row (source-row-object source-arg row-arg))
                           ,@(loop for sym in col-vars
                                   for col in col-specs-list
                                   collect `(,sym (source-cell-value source-arg row-arg ,col))))
                       (declare (ignorable row ,@col-vars))
                       (flet ((col (key)
                                (let ((c (gethash (%normalize-col-token key) lookup-arg)))
                                  (if c (source-cell-value source-arg row-arg c) nil))))
                         (declare (ignorable #'col))
                         ,(if (and (consp form) (eq (car form) 'lambda))
                              `(funcall ,form row)
                              form)))))
                (compiled (compile nil fn-form)))
           (lambda (row)
             (generix.isolation:with-bounded-interactive-evaluation
               (funcall compiled source row lookup))))))
      (:sandbox
       ;; Pure safe worker evaluation on serialized row plists — never mutates desktop state.
       ;; Validate syntax first with *read-eval* nil and # disabled.
       (let ((form (%read-safe-expr trimmed)))
         (lambda (row)
           ;; Fast in-process safe AST eval when the form only uses whitelisted ops;
           ;; otherwise dispatch to an isolated Tier-2 SBCL worker over plain row plists.
           (handler-case
               (eval-sheet-ast form source row lookup)
             (error ()
               (let* ((plist (%row->serializable-plist source row))
                      (code (with-standard-io-syntax
                              (format nil "(let ((row '~S)) (flet ((col (k) (getf row (intern (string-upcase (substitute #\\- #\\_ (string k))) :keyword)))) (declare (ignorable #'col)) ~A))"
                                      plist trimmed)))
                      (worker (generix.worker:spawn-worker "SheetSandbox" :wait-p t :mode :bare)))
                 (unwind-protect
                      (let ((res (generix.worker:worker-eval-in-package-sync worker code "CL-USER" :timeout-sec 2.0)))
                        (if (generix.worker:worker-eval-result-ok-p res)
                            (let ((*read-eval* nil) (*readtable* (%safe-sexp-readtable)))
                              (or (ignore-errors (read-from-string (generix.worker:worker-eval-result-value-str res)))
                                  (generix.worker:worker-eval-result-value-str res)))
                            (error "~A" (generix.worker:worker-eval-result-value-str res))))
                   (generix.worker:destroy-worker worker)))))))))))

(defun add-derived-column (source label expr-string &key (target :live) (type :any))
  "Append a computed read-only derived column named LABEL using EXPR-STRING (:SANDBOX or :LIVE) to SOURCE.
Returns the newly appended COLUMN-SPEC."
  (check-type source tabular-source)
  (check-type label string)
  (let* ((fn (compile-tier2-expression expr-string source :target target))
         (n (source-row-count source))
         (samples (loop for i below (min n 32)
                        collect (ignore-errors (funcall fn (source-row-at source i)))))
         (inferred (if (eq type :any) (%infer-value-type samples) type))
         (col (make-column-spec
               :key (intern (%normalize-col-token label) :keyword)
               :label label
               :type inferred
               :align (if (member inferred '(:integer :float :bytes)) :right :left)
               :width (%default-col-width label inferred)
               :color-role :ok
               :derived-fn (lambda (row)
                             (handler-case (funcall fn row)
                               (error (c) (format nil "#ERR: ~A" c))))
               :derived-expr expr-string))
         (old (%source-columns source))
         (next (make-array (1+ (length old)))))
    (replace next old)
    (setf (aref next (length old)) col
          (%source-columns source) next)
    col))

;;; ---------------------------------------------------------------------------
;;; Filtering & Type-Aware Index Sorting (Zero Mutation of Source Rows)
;;; ---------------------------------------------------------------------------

(defun apply-sheet-filter (source predicate)
  "Return a simple-vector of matching 0-based row indices for PREDICATE over SOURCE."
  (let ((n (source-row-count source))
        (out (make-array 64 :adjustable t :fill-pointer 0)))
    (dotimes (i n)
      (when (funcall predicate (source-row-at source i))
        (vector-push-extend i out)))
    (coerce out 'simple-vector)))

(defun %value-rank (v)
  (cond ((null v) 3)
        ((realp v) 0)
        ((or (eq v t) (eq v :false)) 1)
        (t 2)))

(defun %cell-less-p (a b)
  (let ((ra (%value-rank a))
        (rb (%value-rank b)))
    (cond
      ((/= ra rb) (< ra rb))
      ((= ra 0) (< a b))
      ((= ra 1) (and (eq a :false) (eq b t)))
      ((= ra 3) nil)
      (t (string-lessp (princ-to-string a) (princ-to-string b))))))

(defun sort-sheet-indices (source indices col-index &key (ascending t))
  "Return a new simple-vector of INDICES stably sorted by COL-INDEX in SOURCE."
  (let* ((cols (source-columns source))
         (n (length indices)))
    (when (or (zerop n) (null col-index) (< col-index 0) (>= col-index (length cols)))
      (return-from sort-sheet-indices (copy-seq indices)))
    (let* ((col (aref cols col-index))
           (keys (make-array n)))
      ;; Precompute sort keys once (Schwartzian transform, O(N) cell reads).
      (dotimes (i n)
        (let ((idx (aref indices i)))
          (setf (aref keys i) (cons idx (source-cell-value source (source-row-at source idx) col)))))
      (stable-sort keys
                   (if ascending
                       (lambda (a b) (%cell-less-p (cdr a) (cdr b)))
                       (lambda (a b) (%cell-less-p (cdr b) (cdr a)))))
      (let ((out (make-array n)))
        (dotimes (i n out)
          (setf (aref out i) (car (aref keys i))))))))

;;; ---------------------------------------------------------------------------
;;; Grouping & Aggregation (With Drill-Down Into Group Rows)
;;; ---------------------------------------------------------------------------

(defclass grouped-sheet-source (collection-source)
  ((parent-source :initarg :parent-source :reader grouped-parent-source)
   (group-rows-map :initarg :group-rows-map :reader grouped-rows-map))
  (:documentation "Aggregated group-by TABULAR-SOURCE whose rows drill down to matching parent rows."))

(defmethod source-drill-down ((s grouped-sheet-source) row column)
  (declare (ignore column))
  (let* ((gkey (getf row :group))
         (members (gethash gkey (grouped-rows-map s))))
    (when members
      (make-instance 'collection-source
                     :title (format nil "~A [~A]" (source-title (grouped-parent-source s)) gkey)
                     :rows (coerce members 'vector)
                     :kind (if (typep (grouped-parent-source s) 'collection-source)
                               (collection-kind (grouped-parent-source s))
                               :object)
                     :columns (source-columns (grouped-parent-source s))))))

(defun group-sheet-rows (source indices col-index)
  "Group rows at INDICES in SOURCE by COL-INDEX, computing count and numeric sum/mean aggregates.
Returns a GROUPED-SHEET-SOURCE supporting drill-down into each group."
  (let* ((cols (source-columns source))
         (gcol (aref cols col-index))
         (buckets (make-hash-table :test #'equal))
         (order nil)
         (num-cols (loop for c across cols
                         when (and (not (eq c gcol))
                                   (member (column-type c) '(:integer :float :bytes)))
                           collect c)))
    (loop for idx across indices
          for row = (source-row-at source idx)
          for raw-k = (source-cell-value source row gcol)
          for k = (format-cell-value raw-k gcol)
          do (unless (nth-value 1 (gethash k buckets))
               (push k order))
             (push row (gethash k buckets)))
    (setf order (nreverse order))
    (let* ((summary-rows (make-array (length order)))
           (out-cols (list (make-column-spec :key :group :label (column-label gcol) :type :string :width 180 :color-role :accent)
                           (make-column-spec :key :count :label "Count" :type :integer :align :right :width 76 :bar-max :auto :bar-role :ok))))
      (dolist (nc (subseq num-cols 0 (min 3 (length num-cols))))
        (push (make-column-spec :key (intern (format nil "SUM-~A" (%normalize-col-token (column-label nc))) :keyword)
                                :label (format nil "Sum ~A" (column-label nc))
                                :type (column-type nc) :align :right :width 112)
              out-cols)
        (push (make-column-spec :key (intern (format nil "AVG-~A" (%normalize-col-token (column-label nc))) :keyword)
                                :label (format nil "Avg ~A" (column-label nc))
                                :type :float :align :right :width 96)
              out-cols))
      (setf out-cols (coerce (nreverse out-cols) 'vector))
      (loop for k in order for i from 0
            for members = (nreverse (gethash k buckets))
            do (setf (gethash k buckets) members)
               (let ((plist (list :group k :count (length members))))
                 (dolist (nc (subseq num-cols 0 (min 3 (length num-cols))))
                   (let ((sum 0) (cnt 0))
                     (dolist (m members)
                       (let ((v (source-cell-value source m nc)))
                         (when (realp v) (incf sum v) (incf cnt))))
                     (let ((sk (intern (format nil "SUM-~A" (%normalize-col-token (column-label nc))) :keyword))
                           (ak (intern (format nil "AVG-~A" (%normalize-col-token (column-label nc))) :keyword)))
                       (setf plist (append plist (list sk sum ak (if (plusp cnt) (/ (float sum 1.0d0) cnt) 0.0d0)))))))
                 (setf (aref summary-rows i) plist)))
      (make-instance 'grouped-sheet-source
                     :title (format nil "~A (by ~A)" (source-title source) (column-label gcol))
                     :rows summary-rows
                     :kind :plist
                     :columns out-cols
                     :parent-source source
                     :group-rows-map buckets))))

;;; ---------------------------------------------------------------------------
;;; Column Summary Statistics & 16-Bin Single-Float Histogram
;;; ---------------------------------------------------------------------------

(defstruct column-stats
  "Summary statistics and optional 16-bin distribution histogram for one table column."
  column
  (count 0 :type fixnum)
  (non-null 0 :type fixnum)
  (nulls 0 :type fixnum)
  (distinct 0 :type fixnum)
  (numeric-p nil :type boolean)
  (min nil)
  (max nil)
  (sum 0)
  (mean nil)
  (median nil)
  (histogram nil))

(setf (documentation 'column-stats-column 'function) "Return the COLUMN-SPEC summarized by COLUMN-STATS."
      (documentation 'column-stats-count 'function) "Return total row count inspected by COLUMN-STATS."
      (documentation 'column-stats-non-null 'function) "Return count of non-empty values in COLUMN-STATS."
      (documentation 'column-stats-nulls 'function) "Return count of NIL/empty values in COLUMN-STATS."
      (documentation 'column-stats-distinct 'function) "Return count of distinct values in COLUMN-STATS."
      (documentation 'column-stats-numeric-p 'function) "Return T when COLUMN-STATS contains numeric summary metrics."
      (documentation 'column-stats-min 'function) "Return minimum numeric value in COLUMN-STATS, or NIL."
      (documentation 'column-stats-max 'function) "Return maximum numeric value in COLUMN-STATS, or NIL."
      (documentation 'column-stats-sum 'function) "Return sum of numeric values in COLUMN-STATS."
      (documentation 'column-stats-mean 'function) "Return arithmetic mean of numeric values in COLUMN-STATS, or NIL."
      (documentation 'column-stats-median 'function) "Return median of numeric values in COLUMN-STATS, or NIL."
      (documentation 'column-stats-histogram 'function) "Return a 16-bin (SIMPLE-ARRAY SINGLE-FLOAT (16)) histogram vector for sparkline rendering, or NIL.")

(defun compute-column-stats (source indices col-index)
  "Compute summary statistics and a 16-bin single-float histogram for COL-INDEX across INDICES."
  (let* ((cols (source-columns source))
         (n (length indices)))
    (when (or (null col-index) (< col-index 0) (>= col-index (length cols)))
      (return-from compute-column-stats nil))
    (let* ((col (aref cols col-index))
           (seen (make-hash-table :test #'equal))
           (nums nil)
           (non-null 0)
           (nulls 0)
           (sum 0)
           (min-v nil)
           (max-v nil))
      (unless (column-sensitive-p col)
        (dotimes (i n)
          (let* ((idx (aref indices i))
                 (v (source-cell-value source (source-row-at source idx) col)))
            (if (or (null v) (and (stringp v) (zerop (length v))))
                (incf nulls)
                (progn
                  (incf non-null)
                  (setf (gethash v seen) t)
                  (when (realp v)
                    (push v nums)
                    (incf sum v)
                    (when (or (null min-v) (< v min-v)) (setf min-v v))
                    (when (or (null max-v) (> v max-v)) (setf max-v v))))))))
      (let* ((num-count (length nums))
             (num-p (plusp num-count))
             (mean (when num-p (/ (float sum 1.0d0) num-count)))
             (median (when num-p
                       (let* ((sorted (sort (coerce nums 'vector) #'<))
                              (mid (floor num-count 2)))
                         (if (oddp num-count)
                             (aref sorted mid)
                             (/ (+ (aref sorted (1- mid)) (aref sorted mid)) 2.0d0)))))
             (hist (when num-p
                     (let ((bins (make-array 16 :element-type 'single-float :initial-element 0.0f0))
                           (span (max 1.0d-9 (float (- max-v min-v) 1.0d0))))
                       (dolist (v nums)
                         (let ((b (min 15 (max 0 (floor (* 16.0d0 (- v min-v)) span)))))
                           (incf (aref bins b) 1.0f0)))
                       bins))))
        (make-column-stats
         :column col
         :count n
         :non-null non-null
         :nulls nulls
         :distinct (hash-table-count seen)
         :numeric-p num-p
         :min min-v
         :max max-v
         :sum sum
         :mean mean
         :median median
         :histogram hist)))))
