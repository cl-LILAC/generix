(in-package #:generix.sheet)

;;; ===========================================================================
;;; Tabular Source Protocol, Column Specs, Presentations & CL Collection Adapters
;;; ===========================================================================

(define-protocol tabular-source-protocol
  "CLOS protocol for live, typed, inspectable tabular data sources in Lisp Sheet."
  (:generic source-title (source)
   "Return a human-readable title string for tabular SOURCE.")
  (:generic source-columns (source)
   "Return a simple-vector of COLUMN-SPEC instances describing SOURCE's columns.")
  (:generic source-row-count (source)
   "Return the total logical row count of SOURCE as a non-negative fixnum.")
  (:generic source-row-at (source index)
   "Return the underlying row record at 0-based INDEX in SOURCE.")
  (:generic source-row-object (source row)
   "Return the live presentation object associated with ROW in SOURCE.")
  (:generic source-cell-value (source row column)
   "Return the raw typed Lisp value for (ROW, COLUMN) in SOURCE.")
  (:generic source-cell-object (source row column)
   "Return the presentation object for cell (ROW, COLUMN) in SOURCE.")
  (:generic source-refresh (source &key async-channel)
   "Refresh SOURCE in place (or asynchronously via ASYNC-CHANNEL). Return T if refreshed.")
  (:generic source-drill-down (source row column)
   "Return a child TABULAR-SOURCE when drilling into (ROW, COLUMN), or NIL.")
  (:generic source-editable-p (source)
   "Return T when SOURCE supports cell editing (always NIL in read-only v1).")
  (:generic source-set-cell (source row column value)
   "Optional v2 mutation hook for editable tabular sources (signals an error in read-only sources).")
  (:generic source-location-of-row (source row)
   "Return a pathname or (PATHNAME . LINE) source location for ROW, or NIL."))

;;; ---------------------------------------------------------------------------
;;; Column Specification
;;; ---------------------------------------------------------------------------

(defstruct (column-spec (:conc-name column-))
  "Schema descriptor for one column in a Lisp Sheet table."
  (key nil)
  (label "" :type string)
  (type :any :type keyword)
  (align :left :type keyword)
  (width 120 :type fixnum)
  (formatter nil)
  (bar-max nil)
  (bar-role nil)
  (sparkline-p nil :type boolean)
  (sensitive-p nil :type boolean)
  (color-role nil)
  (derived-fn nil)
  (derived-expr nil))

(setf (documentation 'make-column-spec 'function) "Construct a COLUMN-SPEC descriptor for a Lisp Sheet column."
      (documentation 'column-key 'function) "Return the lookup key (symbol, string, or integer index) of a COLUMN-SPEC."
      (documentation 'column-label 'function) "Return the display header text of a COLUMN-SPEC."
      (documentation 'column-type 'function) "Return the semantic type keyword (:STRING, :INTEGER, :FLOAT, :BYTES, :BOOLEAN, :SERIES, :ANY) of a COLUMN-SPEC."
      (documentation 'column-align 'function) "Return the alignment keyword (:LEFT, :RIGHT, :CENTER) of a COLUMN-SPEC."
      (documentation 'column-width 'function) "Return the default pixel width of a COLUMN-SPEC."
      (documentation 'column-formatter 'function) "Return the optional 1-arg display formatting function of a COLUMN-SPEC."
      (documentation 'column-bar-max 'function) "Return the numeric scale maximum (or :AUTO) for inline proportional bars on a COLUMN-SPEC."
      (documentation 'column-bar-role 'function) "Return the optional theme color role for inline bar meters on a COLUMN-SPEC."
      (documentation 'column-sparkline-p 'function) "Return whether numeric series values in this column render as inline sparklines."
      (documentation 'column-sensitive-p 'function) "Return whether values in this column must be redacted in display, export, and agent packets."
      (documentation 'column-color-role 'function) "Return the optional theme semantic color role for text in this column."
      (documentation 'column-derived-fn 'function) "Return the optional 1-arg function computing a derived column's value for a row."
      (documentation 'column-derived-expr 'function) "Return the source expression string for a derived column, or NIL.")

;;; ---------------------------------------------------------------------------
;;; Presentation Types
;;; ---------------------------------------------------------------------------

(define-presentation-type sheet-table (presentation-object)
  "A live tabular dataset open in Lisp Sheet.")

(define-presentation-type sheet-row (presentation-object)
  "A row presentation inside a Lisp Sheet table.")

(define-presentation-type sheet-cell (presentation-object)
  "A typed cell reference inside a Lisp Sheet table.")

(defstruct sheet-cell-ref
  "Typed reference to a single cell inside a Lisp Sheet table."
  source
  row
  column
  value
  (label "" :type string))

(setf (documentation 'sheet-cell-ref-source 'function) "Return the TABULAR-SOURCE owning a SHEET-CELL-REF."
      (documentation 'sheet-cell-ref-row 'function) "Return the row object referenced by a SHEET-CELL-REF."
      (documentation 'sheet-cell-ref-column 'function) "Return the COLUMN-SPEC referenced by a SHEET-CELL-REF."
      (documentation 'sheet-cell-ref-value 'function) "Return the raw typed Lisp value of a SHEET-CELL-REF."
      (documentation 'sheet-cell-ref-label 'function) "Return the formatted display label of a SHEET-CELL-REF.")

(defmethod present-object ((ref sheet-cell-ref))
  (values 'sheet-cell (format nil "#<CELL ~A=~A>"
                              (if (sheet-cell-ref-column ref)
                                  (column-label (sheet-cell-ref-column ref))
                                  "?")
                              (sheet-cell-ref-label ref))))

;;; ---------------------------------------------------------------------------
;;; Base Tabular Source Class & Default Methods
;;; ---------------------------------------------------------------------------

(defclass tabular-source ()
  ((title :initarg :title :initform "Sheet" :accessor %source-title)
   (columns :initarg :columns :initform #() :accessor %source-columns))
  (:documentation "Base class implementing TABULAR-SOURCE-PROTOCOL defaults."))

(defmethod source-title ((s tabular-source)) (%source-title s))
(defmethod source-columns ((s tabular-source)) (%source-columns s))
(defmethod source-row-count ((s tabular-source)) 0)
(defmethod source-row-at ((s tabular-source) idx) (declare (ignore idx)) nil)
(defmethod source-row-object ((s tabular-source) row) row)
(defmethod source-cell-object ((s tabular-source) row column)
  (source-cell-value s row column))
(defmethod source-refresh ((s tabular-source) &key async-channel)
  (declare (ignore async-channel))
  nil)
(defmethod source-drill-down ((s tabular-source) row column)
  (declare (ignore row column))
  nil)
(defmethod source-editable-p ((s tabular-source)) nil)
(defmethod source-set-cell ((s tabular-source) row column value)
  (declare (ignore row column value))
  (error "Source ~A is read-only." (source-title s)))
(defmethod source-location-of-row ((s tabular-source) row)
  (let ((obj (source-row-object s row)))
    (cond
      ((typep obj 'command-descriptor) (command-source-location obj))
      ((typep obj 'protocol-descriptor) (protocol-source-location obj))
      ((typep obj 'setting-descriptor) (setting-source-location obj))
      ((typep obj 'application-descriptor) (application-source-location obj))
      ((typep obj 'presentation-type-descriptor) (presentation-type-source-location obj))
      ((typep obj 'keymap-descriptor) (generix.protocol::keymap-source-location obj))
      ((typep obj 'pathname) obj)
      ((and (symbolp obj) (fboundp obj))
       (let ((src (ignore-errors (sb-introspect:find-definition-source (fdefinition obj)))))
         (and src (sb-introspect:definition-source-pathname src))))
      ((typep obj 'standard-object)
       (let* ((cls (class-of obj))
              (src (ignore-errors (sb-introspect:find-definition-source cls))))
         (and src (sb-introspect:definition-source-pathname src))))
      (t nil))))

(defmethod present-object ((s tabular-source))
  (values 'sheet-table (format nil "#<SHEET ~S (~D rows)>" (source-title s) (source-row-count s))))

;;; ---------------------------------------------------------------------------
;;; Sensitivity Redaction & Safe Cell Formatting
;;; ---------------------------------------------------------------------------

(defparameter *sensitive-column-fragments*
  '("PASSWORD" "PASSPHRASE" "SECRET" "TOKEN" "API-KEY" "API_KEY" "CREDENTIAL" "PRIVATE-KEY" "STORAGE")
  "Case-insensitive key name substrings whose values are redacted in Lisp Sheet.")

(defun %sensitive-key-p (key)
  (let ((name (string-upcase (cond ((stringp key) key)
                                   ((symbolp key) (symbol-name key))
                                   (t "")))))
    (not (null (some (lambda (frag) (search frag name)) *sensitive-column-fragments*)))))

(defun %sensitive-slot-p (object slot-name)
  (or (and (typep object 'ui-secret-input) (string-equal (symbol-name slot-name) "STORAGE"))
      (and (typep object 'setting-descriptor)
           (sensitive-setting-p object)
           (member (symbol-name slot-name) '("VALUE" "DEFAULT-VALUE") :test #'string-equal))
      (%sensitive-key-p slot-name)))

(defun format-human-bytes (bytes)
  "Format integer BYTES into a compact human-readable string (e.g. \"1.4 MiB\")."
  (cond
    ((not (realp bytes)) "")
    ((< bytes 1024) (format nil "~D B" (round bytes)))
    ((< bytes (* 1024 1024)) (format nil "~,1F KiB" (/ bytes 1024.0)))
    ((< bytes (* 1024 1024 1024)) (format nil "~,1F MiB" (/ bytes (* 1024.0 1024.0))))
    (t (format nil "~,2F GiB" (/ bytes (* 1024.0 1024.0 1024.0))))))

(defun format-cell-value (value column &key (max-len 96))
  "Format raw VALUE for display in COLUMN with bounded length and sensitive redaction."
  (when (and column (column-sensitive-p column))
    (return-from format-cell-value "[redacted]"))
  (let ((fmt (and column (column-formatter column))))
    (when fmt
      (let ((res (ignore-errors (funcall fmt value))))
        (when (stringp res)
          (return-from format-cell-value
            (if (> (length res) max-len)
                (concatenate 'string (subseq res 0 (1- max-len)) "…")
                res))))))
  (let ((s (cond
             ((null value) "")
             ((eq value :false) "false")
             ((eq value t) "true")
             ((stringp value) value)
             ((and column (eq (column-type column) :bytes) (realp value))
              (format-human-bytes value))
             ((integerp value) (format nil "~D" value))
             ((floatp value) (format nil "~,2F" value))
             ((rationalp value) (format nil "~A" value))
             ((keywordp value) (string-downcase (symbol-name value)))
             ((symbolp value) (symbol-name value))
             ((pathnamep value) (namestring value))
             ((and (vectorp value) (not (stringp value)))
              (format nil "#(~D items)" (length value)))
             (t
              (let ((*print-circle* t) (*print-level* 2) (*print-length* 4))
                (or (ignore-errors (princ-to-string value)) "#<unprintable>"))))))
    (if (> (length s) max-len)
        (concatenate 'string (subseq s 0 (1- max-len)) "…")
        s)))

;;; ---------------------------------------------------------------------------
;;; Row Shape Introspection & MOP Discovery
;;; ---------------------------------------------------------------------------

(defun %plist-row-p (obj)
  (and (consp obj)
       (let ((len (ignore-errors (list-length obj))))
         (and len (>= len 2) (evenp len)
              (loop for k in obj by #'cddr always (keywordp k))))))

(defun %alist-row-p (obj)
  (and (consp obj)
       (let ((len (ignore-errors (list-length obj))))
         (and len (plusp len)
              (every (lambda (pair)
                       (and (consp pair)
                            (or (stringp (car pair))
                                (and (symbolp (car pair)) (not (null (car pair)))))))
                     obj)))))

(defun %object-slots (obj)
  "Return MOP slots for STANDARD-OBJECT or STRUCTURE-OBJECT OBJ safely."
  (let ((cls (class-of obj)))
    (unless (sb-mop:class-finalized-p cls)
      (ignore-errors (sb-mop:finalize-inheritance cls)))
    (ignore-errors (sb-mop:class-slots cls))))

(defun %infer-value-type (vals)
  "Infer column type keyword from a sample list of raw values VALS."
  (let ((non-nil (remove nil vals)))
    (cond
      ((null non-nil) :any)
      ((every #'integerp non-nil) :integer)
      ((every #'realp non-nil) :float)
      ((every (lambda (v) (or (eq v t) (eq v :false) (null v))) vals) :boolean)
      ((every (lambda (v) (and (vectorp v) (not (stringp v)) (plusp (length v))
                               (every #'realp v)))
              non-nil)
       :series)
      ((every #'stringp non-nil) :string)
      (t :any))))

(defun %default-col-width (label type)
  (let ((base (max 64 (+ 28 (* 8 (length label))))))
    (case type
      (:integer (max base 76))
      (:float (max base 82))
      (:bytes (max base 92))
      (:boolean (max base 64))
      (:series (max base 110))
      (otherwise (min 220 (max base 120))))))

(defun %key->label (key)
  (cond
    ((stringp key) key)
    ((symbolp key)
     (string-capitalize (substitute #\Space #\- (symbol-name key))))
    (t (princ-to-string key))))

(defun %make-inferred-column (key sample-vals)
  (let* ((type (%infer-value-type sample-vals))
         (lbl (%key->label key))
         (sens (%sensitive-key-p key)))
    (make-column-spec
     :key key
     :label lbl
     :type type
     :align (if (member type '(:integer :float :bytes)) :right :left)
     :width (%default-col-width lbl type)
     :sparkline-p (eq type :series)
     :sensitive-p sens)))

;;; ---------------------------------------------------------------------------
;;; Generic Collection Source (Lists / Vectors of Objects, Hash-Tables, Alists, Plists, Arrays)
;;; ---------------------------------------------------------------------------

(defclass collection-source (tabular-source)
  ((rows :initarg :rows :initform #() :accessor collection-rows)
   (kind :initarg :kind :initform :scalar :reader collection-kind)
   (refresh-fn :initarg :refresh-fn :initform nil :reader collection-refresh-fn))
  (:documentation "Tabular adapter over a vector of Lisp records (CLOS/structs, hash-tables, plists, alists, row-vectors, or scalars)."))

(defmethod source-row-count ((s collection-source))
  (length (collection-rows s)))

(defmethod source-row-at ((s collection-source) idx)
  (aref (collection-rows s) idx))

(defmethod source-refresh ((s collection-source) &key async-channel)
  (declare (ignore async-channel))
  (let ((fn (collection-refresh-fn s)))
    (when fn
      (let ((new-rows (funcall fn)))
        (setf (collection-rows s) (coerce new-rows 'vector))
        t))))

(defun %read-object-slot-safe (obj slot-name)
  (cond
    ((%sensitive-slot-p obj slot-name) "[redacted]")
    ((and (typep obj 'setting-descriptor) (string-equal (symbol-name slot-name) "VALUE"))
     (setting-display-value obj))
    ((slot-exists-p obj slot-name)
     (if (slot-boundp obj slot-name)
         (slot-value obj slot-name)
         :unbound))
    (t nil)))

(defmethod source-cell-value ((s collection-source) row column)
  (let ((dfn (column-derived-fn column)))
    (when dfn
      (return-from source-cell-value (funcall dfn row))))
  (let ((key (column-key column)))
    (ecase (collection-kind s)
      (:object
       (cond
         ((or (typep row 'standard-object) (typep row 'structure-object))
          (%read-object-slot-safe row key))
         (t nil)))
      (:hash-table
       (when (hash-table-p row)
         (multiple-value-bind (v found) (gethash key row)
           (if found v nil))))
      (:plist
       (when (listp row) (getf row key)))
      (:alist
       (when (listp row)
         (cdr (assoc key row :test #'equal))))
      (:vector
       (cond
         ((and (vectorp row) (integerp key) (< key (length row))) (aref row key))
         ((and (listp row) (integerp key)) (nth key row))
         (t nil)))
      (:scalar
       (case key
         (:index (car row))
         (:value (cdr row))
         (:type (type-of (cdr row)))
         (otherwise nil))))))

(defmethod source-row-object ((s collection-source) row)
  (if (eq (collection-kind s) :scalar)
      (cdr row)
      row))

(defmethod source-drill-down ((s collection-source) row column)
  (let* ((cell-val (when column (source-cell-value s row column)))
         (row-obj (source-row-object s row)))
    (cond
      ((and cell-val (tabular-object-p cell-val))
       (make-tabular-source cell-val :title (format nil "~A → ~A" (source-title s) (column-label column))))
      ((and row-obj (not (eq row-obj cell-val)) (tabular-object-p row-obj)
            (not (eq (collection-kind s) :object)))
       (make-tabular-source row-obj :title (format nil "~A [row]" (source-title s))))
      (t nil))))

;;; ---------------------------------------------------------------------------
;;; Single Hash-Table Adapter
;;; ---------------------------------------------------------------------------

(defclass hash-table-source (tabular-source)
  ((table :initarg :table :reader hash-source-table)
   (entries :initform #() :accessor hash-source-entries))
  (:documentation "Tabular adapter displaying a Common Lisp HASH-TABLE as Key / Value / Type rows."))

(defun %refresh-hash-entries (src)
  (let ((pairs nil))
    (maphash (lambda (k v) (push (cons k v) pairs)) (hash-source-table src))
    (setf (hash-source-entries src)
          (coerce (sort pairs #'string-lessp :key (lambda (p) (princ-to-string (car p)))) 'vector))))

(defmethod initialize-instance :after ((s hash-table-source) &key)
  (setf (%source-columns s)
        (vector (make-column-spec :key :key :label "Key" :type :any :width 180)
                (make-column-spec :key :value :label "Value" :type :any :width 280)
                (make-column-spec :key :type :label "Type" :type :string :width 130)))
  (%refresh-hash-entries s))

(defmethod source-row-count ((s hash-table-source)) (length (hash-source-entries s)))
(defmethod source-row-at ((s hash-table-source) idx) (aref (hash-source-entries s) idx))
(defmethod source-row-object ((s hash-table-source) row) (cdr row))
(defmethod source-cell-value ((s hash-table-source) row column)
  (let ((dfn (column-derived-fn column)))
    (when dfn (return-from source-cell-value (funcall dfn row))))
  (case (column-key column)
    (:key (car row))
    (:value (if (%sensitive-key-p (car row)) "[redacted]" (cdr row)))
    (:type (string-downcase (princ-to-string (type-of (cdr row)))))
    (otherwise nil)))
(defmethod source-refresh ((s hash-table-source) &key async-channel)
  (declare (ignore async-channel))
  (%refresh-hash-entries s)
  t)
(defmethod source-drill-down ((s hash-table-source) row column)
  (declare (ignore column))
  (let ((val (cdr row)))
    (when (tabular-object-p val)
      (make-tabular-source val :title (format nil "~A[~A]" (source-title s) (car row))))))

;;; ---------------------------------------------------------------------------
;;; TABULAR-OBJECT-P & MAKE-TABULAR-SOURCE Auto-Detection
;;; ---------------------------------------------------------------------------

(defun tabular-object-p (object)
  "Return T when OBJECT can be meaningfully viewed as a structured table in Lisp Sheet."
  (cond
    ((typep object 'tabular-source) t)
    ((hash-table-p object) (plusp (hash-table-count object)))
    ((and (arrayp object) (= 2 (array-rank object)))
     (plusp (array-dimension object 0)))
    ((and (vectorp object) (not (stringp object)))
     (plusp (length object)))
    ((consp object)
     (let ((len (ignore-errors (list-length object))))
       (and len (plusp len)
            (or (> len 1)
                (let ((first (car object)))
                  (or (hash-table-p first)
                      (typep first 'standard-object)
                      (typep first 'structure-object)
                      (%plist-row-p first)
                      (%alist-row-p first)
                      (and (vectorp first) (not (stringp first)))))))))
    (t nil)))

(defun %detect-collection-kind (vec)
  (let* ((n (length vec))
         (sample-n (min n 32)))
    (if (zerop n)
        :scalar
        (let ((first (aref vec 0)))
          (cond
            ((or (typep first 'standard-object) (typep first 'structure-object)) :object)
            ((hash-table-p first) :hash-table)
            ((%plist-row-p first) :plist)
            ((%alist-row-p first) :alist)
            ((and (vectorp first) (not (stringp first))) :vector)
            ((and (consp first)
                  (loop for i below sample-n
                        for el = (aref vec i)
                        always (and (consp el) (ignore-errors (list-length el)))))
             :vector)
            (t :scalar))))))

(defun %discover-columns (vec kind)
  (let* ((n (length vec))
         (sample-n (min n 64)))
    (ecase kind
      (:object
       (let ((keys nil) (seen (make-hash-table :test #'eq)))
         (dotimes (i sample-n)
           (let ((el (aref vec i)))
             (when (or (typep el 'standard-object) (typep el 'structure-object))
               (dolist (slot (%object-slots el))
                 (let ((sn (sb-mop:slot-definition-name slot)))
                   (unless (gethash sn seen)
                     (setf (gethash sn seen) t)
                     (push sn keys)))))))
         (setf keys (nreverse keys))
         (coerce
          (loop for k in keys
                for vals = (loop for i below sample-n
                                 for el = (aref vec i)
                                 when (or (typep el 'standard-object) (typep el 'structure-object))
                                   collect (%read-object-slot-safe el k))
                collect (%make-inferred-column k vals))
          'vector)))
      (:hash-table
       (let ((keys nil) (seen (make-hash-table :test #'equal)))
         (dotimes (i sample-n)
           (let ((el (aref vec i)))
             (when (hash-table-p el)
               (maphash (lambda (k v)
                          (declare (ignore v))
                          (unless (gethash k seen)
                            (setf (gethash k seen) t)
                            (push k keys)))
                        el))))
         (setf keys (nreverse keys))
         (coerce
          (loop for k in keys
                for vals = (loop for i below sample-n
                                 for el = (aref vec i)
                                 when (hash-table-p el)
                                   collect (gethash k el))
                collect (%make-inferred-column k vals))
          'vector)))
      (:plist
       (let ((keys nil) (seen (make-hash-table :test #'eq)))
         (dotimes (i sample-n)
           (let ((el (aref vec i)))
             (when (%plist-row-p el)
               (loop for k in el by #'cddr
                     unless (gethash k seen)
                       do (setf (gethash k seen) t) (push k keys)))))
         (setf keys (nreverse keys))
         (coerce
          (loop for k in keys
                for vals = (loop for i below sample-n
                                 for el = (aref vec i)
                                 when (listp el) collect (getf el k))
                collect (%make-inferred-column k vals))
          'vector)))
      (:alist
       (let ((keys nil) (seen (make-hash-table :test #'equal)))
         (dotimes (i sample-n)
           (let ((el (aref vec i)))
             (when (%alist-row-p el)
               (dolist (pair el)
                 (let ((k (car pair)))
                   (unless (gethash k seen)
                     (setf (gethash k seen) t)
                     (push k keys)))))))
         (setf keys (nreverse keys))
         (coerce
          (loop for k in keys
                for vals = (loop for i below sample-n
                                 for el = (aref vec i)
                                 when (listp el) collect (cdr (assoc k el :test #'equal)))
                collect (%make-inferred-column k vals))
          'vector)))
      (:vector
       (let ((max-cols 0))
         (dotimes (i sample-n)
           (setf max-cols (max max-cols (length (aref vec i)))))
         (coerce
          (loop for c below max-cols
                for vals = (loop for i below sample-n
                                 for el = (aref vec i)
                                 when (< c (length el))
                                   collect (if (vectorp el) (aref el c) (nth c el)))
                for col = (%make-inferred-column c vals)
                do (setf (column-label col) (format nil "Col ~D" c))
                collect col)
          'vector)))
      (:scalar
       (vector (make-column-spec :key :index :label "#" :type :integer :align :right :width 56)
               (make-column-spec :key :value :label "Value" :type :any :width 260)
               (make-column-spec :key :type :label "Type" :type :string :width 140))))))

(defgeneric make-tabular-source (object &key title columns)
  (:documentation "Wrap OBJECT in a TABULAR-SOURCE adapter with optional TITLE and explicit COLUMNS."))

(defmethod make-tabular-source ((s tabular-source) &key title columns)
  (when title (setf (%source-title s) title))
  (when columns (setf (%source-columns s) (coerce columns 'vector)))
  s)

(defmethod make-tabular-source ((ht hash-table) &key title columns)
  (let ((src (make-instance 'hash-table-source
                            :table ht
                            :title (or title (format nil "Hash Table (~D)" (hash-table-count ht))))))
    (when columns (setf (%source-columns src) (coerce columns 'vector)))
    src))

(defmethod make-tabular-source ((arr array) &key title columns)
  (cond
    ((stringp arr)
     (error "Cannot open plain string directly as a table; use OPEN-DATA-FILE or PARSE-CSV-STRING."))
    ((= 2 (array-rank arr))
     (let* ((nrows (array-dimension arr 0))
            (ncols (array-dimension arr 1))
            (rows (make-array nrows)))
       (dotimes (r nrows)
         (let ((rv (make-array ncols)))
           (dotimes (c ncols) (setf (aref rv c) (aref arr r c)))
           (setf (aref rows r) rv)))
       (make-instance 'collection-source
                      :title (or title (format nil "2D Array (~Dx~D)" nrows ncols))
                      :rows rows
                      :kind :vector
                      :columns (or (and columns (coerce columns 'vector))
                                   (%discover-columns rows :vector)))))
    (t
     (let* ((vec (if (vectorp arr)
                     (coerce arr 'vector)
                     (let* ((n (array-total-size arr))
                            (v (make-array n)))
                       (dotimes (i n v) (setf (aref v i) (row-major-aref arr i))))))
            (kind (%detect-collection-kind vec))
            (final-rows (if (eq kind :scalar)
                            (let ((out (make-array (length vec))))
                              (dotimes (i (length vec) out)
                                (setf (aref out i) (cons i (aref vec i)))))
                            vec)))
       (make-instance 'collection-source
                      :title (or title (format nil "Vector (~D rows)" (length vec)))
                      :rows final-rows
                      :kind kind
                      :columns (or (and columns (coerce columns 'vector))
                                   (%discover-columns vec kind)))))))

(defmethod make-tabular-source ((seq list) &key title columns)
  (cond
    ;; Single alist (not a list of plists or list of alists) -> Key/Value rows
    ((and (consp seq) (%alist-row-p seq)
          (not (every #'%plist-row-p seq))
          (not (every #'%alist-row-p seq)))
     (let ((rows (make-array (length seq))))
       (loop for pair in seq for i from 0
             do (setf (aref rows i) (list (cons :key (car pair)) (cons :value (cdr pair)))))
       (make-instance 'collection-source
                      :title (or title (format nil "Alist (~D entries)" (length seq)))
                      :rows rows
                      :kind :alist
                      :columns (or (and columns (coerce columns 'vector))
                                   (vector (make-column-spec :key :key :label "Key" :width 160)
                                           (make-column-spec :key :value :label "Value" :width 280))))))
    ((and (consp seq) (%plist-row-p seq))
     (let* ((count (floor (length seq) 2))
            (rows (make-array count)))
       (loop for (k v) on seq by #'cddr for i from 0
             do (setf (aref rows i) (list :key k :value v)))
       (make-instance 'collection-source
                      :title (or title (format nil "Plist (~D entries)" count))
                      :rows rows
                      :kind :plist
                      :columns (or (and columns (coerce columns 'vector))
                                   (vector (make-column-spec :key :key :label "Key" :width 160)
                                           (make-column-spec :key :value :label "Value" :width 280))))))
    (t
     (let* ((vec (coerce seq 'vector))
            (kind (%detect-collection-kind vec))
            (final-rows (if (eq kind :scalar)
                            (let ((out (make-array (length vec))))
                              (dotimes (i (length vec) out)
                                (setf (aref out i) (cons i (aref vec i)))))
                            vec)))
       (make-instance 'collection-source
                      :title (or title (format nil "List (~D rows)" (length vec)))
                      :rows final-rows
                      :kind kind
                      :columns (or (and columns (coerce columns 'vector))
                                   (%discover-columns vec kind)))))))

(defmethod make-tabular-source (object &key title columns)
  (cond
    ((or (typep object 'standard-object) (typep object 'structure-object))
     (make-tabular-source (list object)
                          :title (or title (format nil "~A" (class-name (class-of object))))
                          :columns columns))
    (t
     (make-tabular-source (list object)
                          :title (or title "Value")
                          :columns columns))))
