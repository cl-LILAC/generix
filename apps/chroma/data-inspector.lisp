;;;; Live Data-Table Inspector for CHROMA (Wave 5 Track 4).
;;;;
;;;; Provides declarative typed record table schemas (for economy commodities,
;;;; star systems, shmup wave tables, item/enemy tables), live zero-reset memory
;;;; reading & cell patching across :BUS, :WRAM, and :ROM (plus auto-inspection
;;;; of active CHROMA program-structs and program-entities), a Motif spreadsheet
;;;; & live value-nudger widget (`ui-chroma-data-inspector`, 0 B idle), and the
;;;; `chroma_inspect_table` MCP tool.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Data-Table Schema Registry (*CHROMA-TABLE-SCHEMAS*, DEFDATA-TABLE)
;;; ---------------------------------------------------------------------------

(defvar *chroma-table-schemas*
  (make-hash-table :test #'equal)
  "Registry of declared CHROMA-TABLE-SCHEMA objects keyed by uppercased table name.")

(defstruct (chroma-table-schema
            (:conc-name table-)
            (:constructor %make-chroma-table-schema))
  (name         ""    :type string)
  (base-address nil)            ; integer address/offset, or NIL if resolved via :LABEL
  (label        nil)            ; optional symbol/string label resolved via program/machine symbols
  (count        1     :type fixnum)
  (stride       0     :type fixnum)
  (region       :bus  :type keyword) ; :bus | :wram | :rom
  (bank         0     :type fixnum)
  (fields       nil   :type list))   ; list of CHROMA-FIELD-SCHEMA structs

(defun %di-kw (x)
  (if (keywordp x)
      x
      (intern (string-upcase (normalize-symbol-name x)) :keyword)))

(defun %di-unquote (x)
  (if (and (consp x) (eq (car x) 'quote) (consp (cdr x)) (null (cddr x)))
      (second x)
      x))

(defun %di-normalize-enum-alist (items)
  "Normalize an enum/bits spec list into an alist ((:kw . int) ...)."
  (let ((unq (%di-unquote items)))
    (loop for elem in unq
          for idx from 0
          collect (if (and (consp elem) (not (consp (cdr elem))) (integerp (cdr elem)))
                      (cons (%di-kw (car elem)) (cdr elem))
                      (cons (%di-kw elem) idx)))))

(defun %parse-table-field-spec (spec default-offset)
  "Parse a single DEFDATA-TABLE field specification into a CHROMA-FIELD-SCHEMA.
Accepted shapes:
  - Existing CHROMA-FIELD-SCHEMA struct (copied/preserved)
  - (name :u8|:s8|:u16|:s16|:fixed8.8 [&key offset init])
  - (name :ascii [:size N] [&key offset init]) or (name (:ascii N) [&key offset init])
  - (name :enum (v0 v1 ...) [&key offset init]) or (name (:enum v0 v1 ...) ...) or (name :enum :values (...))
  - (name :bits (f0 f1 ...) [&key offset init]) or (name (:bits f0 f1 ...) ...) or (name :bits :flags (...))"
  (when (typep spec 'chroma-field-schema)
    (return-from %parse-table-field-spec spec))
  (unless (and (consp spec) (>= (length spec) 2))
    (error 'chroma-error
           :format-control "Invalid data-table field specification: ~S"
           :format-arguments (list spec)))
  (let* ((raw-name (first spec))
         (type-raw (second spec))
         (tail (cddr spec))
         (fname (normalize-symbol-name raw-name)))
    (cond
      ;; 1-byte numeric
      ((member type-raw '(:u8 :s8))
       (let ((off (or (getf tail :offset) default-offset))
             (init (getf tail :init 0)))
         (make-chroma-field-schema
          :name fname :type type-raw :offset off :size 1 :init init)))
      ;; 2-byte numeric / fixed8.8
      ((member type-raw '(:u16 :s16 :fixed8.8))
       (let ((off (or (getf tail :offset) default-offset))
             (init (getf tail :init 0)))
         (make-chroma-field-schema
          :name fname :type type-raw :offset off :size 2 :init init)))
      ;; Fixed-length ASCII string: (:name :ascii :size 8) or (:name (:ascii 8))
      ((or (eq type-raw :ascii)
           (and (consp type-raw) (eq (car type-raw) :ascii)))
       (let* ((sz (if (consp type-raw)
                      (or (second type-raw) 8)
                      (or (getf tail :size)
                          (when (and tail (integerp (first tail))) (first tail))
                          8)))
              (plist (if (and (not (consp type-raw)) tail (integerp (first tail)))
                         (cdr tail)
                         tail))
              (off (or (getf plist :offset) default-offset))
              (init (getf plist :init "")))
         (unless (and (integerp sz) (plusp sz))
           (error 'chroma-error
                  :format-control ":ascii field ~A requires positive :size, got ~S."
                  :format-arguments (list fname sz)))
         (make-chroma-field-schema
          :name fname :type :ascii :offset off :size sz :init init)))
      ;; Enum: (:volatility :enum (:low :med :high)) or (:volatility (:enum :low :med :high))
      ((or (eq type-raw :enum)
           (and (consp type-raw) (eq (car type-raw) :enum)))
       (let* ((vals-raw (cond
                          ((consp type-raw) (cdr type-raw))
                          ((and tail (consp (first tail))) (first tail))
                          (t (getf tail :values))))
              (plist (cond
                       ((consp type-raw) tail)
                       ((and tail (consp (first tail))) (cdr tail))
                       (t tail)))
              (alist (%di-normalize-enum-alist vals-raw))
              (off (or (getf plist :offset) default-offset))
              (init (getf plist :init (and alist (caar alist)))))
         (unless alist
           (error 'chroma-error
                  :format-control ":enum field ~A requires a non-empty list of enum values."
                  :format-arguments (list fname)))
         (make-chroma-field-schema
          :name fname :type :enum :offset off :size 1 :init init :enum-values alist)))
      ;; Bitfield: (:flags :bits (:docked :wanted)) or (:flags (:bits :docked :wanted))
      ((or (eq type-raw :bits)
           (and (consp type-raw) (eq (car type-raw) :bits)))
       (let* ((flags-raw (cond
                           ((consp type-raw) (cdr type-raw))
                           ((and tail (consp (first tail))) (first tail))
                           (t (or (getf tail :flags) (getf tail :values)))))
              (plist (cond
                       ((consp type-raw) tail)
                       ((and tail (consp (first tail))) (cdr tail))
                       (t tail)))
              (alist (%di-normalize-enum-alist flags-raw))
              (off (or (getf plist :offset) default-offset))
              (init (getf plist :init 0)))
         (when (> (length alist) 8)
           (error 'chroma-error
                  :format-control ":bits field ~A supports at most 8 flags, got ~D."
                  :format-arguments (list fname (length alist))))
         (make-chroma-field-schema
          :name fname :type :bits :offset off :size 1 :init init :bit-names alist)))
      (t
       (error 'chroma-error
              :format-control "Unsupported data-table field type ~S for field ~A."
              :format-arguments (list type-raw fname))))))

(defun %parse-table-fields (field-specs)
  "Parse FIELD-SPECS into (VALUES parsed-fields computed-record-size)."
  (let ((off 0)
        (out nil)
        (max-end 0))
    (dolist (sp field-specs (values (nreverse out) max-end))
      (let* ((f (%parse-table-field-spec sp off))
             (f-end (+ (field-offset f) (field-size f))))
        (push f out)
        (setf off f-end
              max-end (max max-end f-end))))))

(defun make-chroma-table-schema (&key (name "UNNAMED") base-address label
                                      (count 1) stride (region :bus) (bank 0) fields)
  "Construct a CHROMA-TABLE-SCHEMA describing a typed record array in GBC memory.
REGION is one of :BUS, :WRAM, or :ROM. STRIDE defaults to the packed record size."
  (let ((norm-region (%di-kw region)))
    (unless (member norm-region '(:bus :wram :rom))
      (error 'chroma-error
             :format-control "Table region must be :bus, :wram, or :rom, got ~S."
             :format-arguments (list region)))
    (unless (and (integerp count) (>= count 0))
      (error 'chroma-error
             :format-control "Table count must be a non-negative integer, got ~S."
             :format-arguments (list count)))
    (multiple-value-bind (parsed-fields rec-size)
        (%parse-table-fields fields)
      (let ((eff-stride (if (and stride (integerp stride) (plusp stride))
                            stride
                            (max 1 rec-size))))
        (%make-chroma-table-schema
         :name (normalize-symbol-name name)
         :base-address base-address
         :label (and label (normalize-symbol-name label))
         :count count
         :stride eff-stride
         :region norm-region
         :bank (or bank 0)
         :fields parsed-fields)))))

(defun %register-table-schema (schema)
  (setf (gethash (string-upcase (table-name schema)) *chroma-table-schemas*) schema)
  schema)

(defun find-table-schema (name)
  "Look up a declared CHROMA-TABLE-SCHEMA by NAME (or return NAME if already a schema)."
  (cond
    ((typep name 'chroma-table-schema) name)
    ((null name) nil)
    (t (gethash (string-upcase (normalize-symbol-name name)) *chroma-table-schemas*))))

(defmacro defdata-table (name (&key base-address label (count 1) stride (region :bus) (bank 0) fields)
                         &body field-specs)
  "Declare and register a typed GBC data-table schema in *CHROMA-TABLE-SCHEMAS*.
Example:
  (defdata-table commodities (:base-address #xC200 :count 6 :stride 12 :region :wram)
    (:name :ascii :size 8)
    (:price :u16)
    (:stock :u8)
    (:volatility :enum (:low :med :high)))"
  (let ((all-fields (if field-specs `',field-specs fields))
        (label-expr (cond
                      ((null label) nil)
                      ((and (consp label) (eq (car label) 'quote)) label)
                      ((stringp label) label)
                      ((symbolp label) `',label)
                      (t label))))
    `(%register-table-schema
      (make-chroma-table-schema
       :name ',name
       :base-address ,base-address
       :label ,label-expr
       :count ,count
       :stride ,stride
       :region ,region
       :bank ,bank
       :fields ,all-fields))))

;;; ---------------------------------------------------------------------------
;;; 2. Live Memory Access & Field Encoding/Decoding (:bus, :wram, :rom, :ascii)
;;; ---------------------------------------------------------------------------

(defun %di-resolve-table-base (machine schema program)
  "Resolve (VALUES base-address bank) for SCHEMA on MACHINE/PROGRAM."
  (cond
    ((integerp (table-base-address schema))
     (values (table-base-address schema) (table-bank schema)))
    ((table-label schema)
     (let* ((lbl (table-label schema))
            (prog (or program *active-chroma-program*)))
       ;; 1. Try CHROMA program symbol table
       (when prog
         (multiple-value-bind (addr bank) (%sym-address prog lbl)
           (when addr
             (return-from %di-resolve-table-base
               (values addr (or bank (table-bank schema)))))))
       ;; 2. Fallback to machine's loaded CHROMA Studio symbol table
       (let ((mtab (and machine (gbc:gbc-symbol-table machine))))
         (when (and mtab (fboundp 'gbc:resolve-symbol-by-name))
           (let ((sym (funcall 'gbc:resolve-symbol-by-name mtab lbl)))
             (when sym
               (return-from %di-resolve-table-base
                 (values (gbc:sym-address sym) (max 0 (gbc:sym-bank sym))))))))
       (error 'chroma-error
              :format-control "Could not resolve label ~A for data table ~A."
              :format-arguments (list lbl (table-name schema)))))
    (t
     (error 'chroma-error
            :format-control "Data table ~A has neither :base-address nor :label."
            :format-arguments (list (table-name schema))))))

(defun %di-rom-file-offset (bank addr)
  (if (and (plusp bank) (<= #x4000 addr #x7FFF))
      (+ (* bank #x4000) (- addr #x4000))
      addr))

(defun %di-read-bytes (machine region bank addr count)
  "Read COUNT bytes from REGION (:bus|:wram|:rom) at (BANK, ADDR) into a simple u8 vector."
  (let ((out (make-array count :element-type '(unsigned-byte 8) :initial-element 0)))
    (ecase region
      (:bus
       (dotimes (i count out)
         (setf (aref out i) (gbc:gbc-read-u8 machine (logand (+ addr i) #xFFFF)))))
      (:wram
       (if (>= addr #xC000)
           (dotimes (i count out)
             (setf (aref out i) (%read-wram-byte machine bank (+ addr i))))
           (let ((buf (gbc:gbc-read-region machine :wram addr count)))
             (replace out buf :end1 (min count (length buf)))
             out)))
      (:rom
       (let* ((off (%di-rom-file-offset bank addr))
              (buf (gbc:gbc-read-region machine :rom off count)))
         (replace out buf :end1 (min count (length buf)))
         out)))))

(defun %di-write-bytes (machine region bank addr octets)
  "Write OCTETS into REGION (:bus|:wram|:rom) at (BANK, ADDR) with zero reset."
  (let ((n (length octets)))
    (ecase region
      (:bus
       (dotimes (i n n)
         (gbc:gbc-write-u8 machine (logand (+ addr i) #xFFFF) (aref octets i))))
      (:wram
       (if (>= addr #xC000)
           (dotimes (i n n)
             (%write-wram-byte machine bank (+ addr i) (aref octets i)))
           (gbc:gbc-write-region machine :wram addr octets)))
      (:rom
       (let ((off (%di-rom-file-offset bank addr)))
         (gbc:gbc-write-region machine :rom off octets))))))

(defun %di-decode-ascii (octets)
  "Decode fixed-length ASCII byte vector into a trimmed Lisp string (stopping at NUL)."
  (let ((raw (with-output-to-string (s)
               (loop for i from 0 below (length octets)
                     for b = (aref octets i)
                     until (zerop b)
                     do (write-char (if (<= 32 b 126) (code-char b) #\Space) s)))))
    (string-right-trim '(#\Space #\Nul) raw)))

(defun %di-encode-ascii (value size)
  "Encode string/symbol VALUE into a SIZE-byte zero-padded ASCII u8 vector."
  (let* ((str (etypecase value
                (string value)
                (symbol (symbol-name value))
                (t (princ-to-string value))))
         (buf (make-array size :element-type '(unsigned-byte 8) :initial-element 0))
         (n (min size (length str))))
    (dotimes (i n buf)
      (let ((code (char-code (char str i))))
        (setf (aref buf i) (if (<= 0 code 127) code 32))))))

(defun %di-read-field (machine region bank row-addr field)
  "Read and decode FIELD at (+ ROW-ADDR (FIELD-OFFSET FIELD))."
  (let* ((addr (+ row-addr (field-offset field)))
         (sz (field-size field))
         (bytes (%di-read-bytes machine region bank addr sz)))
    (if (eq (field-type field) :ascii)
        (%di-decode-ascii bytes)
        (let ((raw (if (= sz 2)
                       (logior (aref bytes 0) (ash (aref bytes 1) 8))
                       (aref bytes 0))))
          (decode-field-value field raw)))))

(defun %di-normalize-write-value (field value)
  "Normalize Lisp/JSON VALUE for FIELD (handles vector->list for :bits and ':foo' strings for :enum/:bits)."
  (flet ((strip-colon (x)
           (if (and (stringp x) (> (length x) 1) (char= (char x 0) #\:))
               (subseq x 1)
               x)))
    (case (field-type field)
      (:enum (strip-colon value))
      (:bits
       (cond
         ((and (vectorp value) (not (stringp value)))
          (map 'list #'strip-colon value))
         ((listp value)
          (mapcar #'strip-colon value))
         (t (strip-colon value))))
      (otherwise value))))

(defun %di-write-field (machine region bank row-addr field value)
  "Encode VALUE according to FIELD and write it live into MACHINE with zero reset."
  (let ((addr (+ row-addr (field-offset field)))
        (sz (field-size field)))
    (cond
      ((eq (field-type field) :ascii)
       (let ((buf (%di-encode-ascii value sz)))
         (%di-write-bytes machine region bank addr buf)
         (%di-decode-ascii buf)))
      (t
       (let* ((norm (%di-normalize-write-value field value))
              (raw (encode-field-value field norm))
              (buf (make-array sz :element-type '(unsigned-byte 8))))
         (setf (aref buf 0) (ldb (byte 8 0) raw))
         (when (= sz 2)
           (setf (aref buf 1) (ldb (byte 8 8) raw)))
         (%di-write-bytes machine region bank addr buf)
         (decode-field-value field raw))))))

;;; ---------------------------------------------------------------------------
;;; 3. Public Table Read / Write API (+ Auto-Support for Structs & Entities)
;;; ---------------------------------------------------------------------------

(defun %di-resolve-target (table-or-name program)
  "Resolve TABLE-OR-NAME into (VALUES kind schema effective-program).
KIND is one of :TABLE, :ENTITY, or :STRUCT."
  (let ((prog (or program *active-chroma-program*)))
    (cond
      ((typep table-or-name 'chroma-table-schema)
       (values :table table-or-name prog))
      ((typep table-or-name 'chroma-entity-schema)
       (values :entity table-or-name prog))
      ((typep table-or-name 'chroma-struct-schema)
       (values :struct table-or-name prog))
      (t
       (let ((tbl (find-table-schema table-or-name)))
         (when tbl
           (return-from %di-resolve-target (values :table tbl prog))))
       (when prog
         (let ((ent (find-entity-schema table-or-name prog)))
           (when ent
             (return-from %di-resolve-target (values :entity ent prog))))
         (let ((st (find-struct-schema table-or-name prog)))
           (when st
             (return-from %di-resolve-target (values :struct st prog)))))
       (error 'chroma-error
              :format-control "Unknown CHROMA data-table, entity, or struct schema: ~S"
              :format-arguments (list table-or-name))))))

(defun %di-read-table-row (machine schema base bank row-index)
  (let* ((region (table-region schema))
         (row-addr (+ base (* row-index (table-stride schema))))
         (pairs (loop for f in (table-fields schema)
                      collect (cons (%di-kw (field-name f))
                                    (%di-read-field machine region bank row-addr f)))))
    (list :index row-index
          :address row-addr
          :fields pairs)))

(defun %di-entity-base-addr (program entity-schema)
  (let ((first-f (first (entity-fields entity-schema))))
    (if first-f
        (or (ignore-errors (nth-value 0 (%resolve-entity-field-addrs program entity-schema first-f)))
            0)
        0)))

(defun %di-entity-entry->row (entry base-addr)
  (let ((idx (getf entry :index))
        (fields (loop for f in (getf entry :fields)
                      collect (cons (first f) (getf (rest f) :value)))))
    (list :index idx
          :address (+ base-addr idx)
          :fields fields)))

(defun %di-struct-result->row (res)
  (list :index 0
        :address (getf res :base-address)
        :fields (loop for f in (getf res :fields)
                      collect (cons (first f) (getf (rest f) :value)))))

(defun chroma-read-table (machine table-or-name &key program)
  "Decode every row of TABLE-OR-NAME on live MACHINE into a list of plists:
  (:INDEX i :ADDRESS addr :FIELDS ((:field-name . decoded-value) ...)).
Automatically supports registered DEFDATA-TABLE schemas as well as PROGRAM-ENTITIES
and PROGRAM-STRUCTS on PROGRAM (or *ACTIVE-CHROMA-PROGRAM*)."
  (multiple-value-bind (kind schema prog)
      (%di-resolve-target table-or-name program)
    (ecase kind
      (:table
       (multiple-value-bind (base bank) (%di-resolve-table-base machine schema prog)
         (loop for i from 0 below (table-count schema)
               collect (%di-read-table-row machine schema base bank i))))
      (:entity
       (let ((base (%di-entity-base-addr prog schema))
             (entries (chroma-read-entities machine prog (entity-name schema) :active-only nil)))
         (mapcar (lambda (e) (%di-entity-entry->row e base)) entries)))
      (:struct
       (list (%di-struct-result->row (chroma-read-struct machine prog (struct-name schema))))))))

(defun %di-find-table-field (schema field-name)
  (let ((key (normalize-symbol-name field-name)))
    (find key (table-fields schema) :key #'field-name :test #'string-equal)))

(defun chroma-write-table-cell (machine table-or-name row-index field-name value &key program)
  "Encode VALUE for FIELD-NAME at ROW-INDEX of TABLE-OR-NAME and patch it directly
into live MACHINE memory with zero reset. Returns the updated decoded row plist:
  (:INDEX row-index :ADDRESS addr :FIELDS ((:field-name . decoded-value) ...))."
  (multiple-value-bind (kind schema prog)
      (%di-resolve-target table-or-name program)
    (ecase kind
      (:table
       (unless (and (integerp row-index) (<= 0 row-index (1- (table-count schema))))
         (error 'chroma-error
                :format-control "Row index ~S out of range (0..~D) for table ~A."
                :format-arguments (list row-index (1- (table-count schema)) (table-name schema))))
       (let ((field (%di-find-table-field schema field-name)))
         (unless field
           (error 'chroma-error
                  :format-control "Unknown field ~S in data table ~A."
                  :format-arguments (list field-name (table-name schema))))
         (multiple-value-bind (base bank) (%di-resolve-table-base machine schema prog)
           (let ((row-addr (+ base (* row-index (table-stride schema)))))
             (%di-write-field machine (table-region schema) bank row-addr field value)
             (%notify-studio-after-hot-patch
              machine
              (format nil "Patched ~A[~D].~A = ~A"
                      (table-name schema) row-index (field-name field) value))
             (%di-read-table-row machine schema base bank row-index)))))
      (:entity
       (let ((pool (entity-pool-size schema)))
         (unless (and (integerp row-index) (<= 0 row-index (1- pool)))
           (error 'chroma-error
                  :format-control "Entity slot ~S out of range (0..~D) for ~A."
                  :format-arguments (list row-index (1- pool) (entity-name schema))))
         (let ((field (find-field-schema schema field-name)))
           (unless field
             (error 'chroma-error
                    :format-control "Unknown field ~S in entity ~A."
                    :format-arguments (list field-name (entity-name schema))))
           (cond
             ((and (string-equal (field-name field) "STATE")
                   (not (integerp value))
                   (find-state-schema schema value))
              (chroma-force-entity-state machine prog (entity-name schema) row-index value))
             (t
              (multiple-value-bind (lo hi) (%resolve-entity-field-addrs prog schema field)
                (let* ((bank (entity-bank schema))
                       (norm (if (and (eq (field-type field) :bits)
                                      (vectorp value)
                                      (not (stringp value)))
                                 (coerce value 'list)
                                 value))
                       (raw (encode-field-value field norm)))
                  (if (= (field-size field) 2)
                      (progn
                        (%write-wram-byte machine bank (+ lo row-index) (ldb (byte 8 0) raw))
                        (%write-wram-byte machine bank (+ hi row-index) (ldb (byte 8 8) raw)))
                      (%write-wram-byte machine bank (+ lo row-index) raw))))))
           (%notify-studio-after-hot-patch
            machine
            (format nil "Patched ~A[~D].~A = ~A"
                    (entity-name schema) row-index (field-name field) value))
           (nth row-index (chroma-read-table machine schema :program prog)))))
      (:struct
       (unless (eql row-index 0)
         (error 'chroma-error
                :format-control "Struct ~A has only row 0, got row index ~S."
                :format-arguments (list (struct-name schema) row-index)))
       (chroma-write-struct-field machine prog (struct-name schema) field-name value)
       (%notify-studio-after-hot-patch
        machine
        (format nil "Patched ~A.~A = ~A"
                (struct-name schema) (normalize-symbol-name field-name) value))
       (first (chroma-read-table machine schema :program prog))))))

;;; ---------------------------------------------------------------------------
;;; 4. Motif UI Widget: UI-CHROMA-DATA-INSPECTOR (0-B Idle)
;;; ---------------------------------------------------------------------------

(defparameter *%di-nudge-deltas* #(-10 -1 1 10))
(defparameter *%di-nudge-labels* #("-10" "-1" "+1" "+10"))

(defclass ui-chroma-data-inspector (generix.ui:ui-node)
  ((app              :initarg :app      :initform nil :reader data-inspector-app)
   (machine          :initarg :machine  :initform nil :accessor data-inspector-machine)
   (program          :initarg :program  :initform nil :accessor data-inspector-program)
   (selected-table   :initarg :table    :initform nil :accessor data-inspector-selected-table)
   (selected-row     :initarg :row      :initform 0   :accessor data-inspector-selected-row)
   (selected-col     :initarg :col      :initform 0   :accessor data-inspector-selected-col)
   (scroll-row       :initform 0        :accessor data-inspector-scroll-row)
   (on-change        :initarg :on-change :initform nil :accessor data-inspector-on-change)
   ;; Cached view state (refreshed ONLY when dirty-p or studio revision changes -> 0-B idle!)
   (dirty-p          :initform t        :accessor %di-dirty-p)
   (cached-rev       :initform -1       :accessor %di-cached-rev)
   (cached-tables    :initform #()      :accessor %di-cached-tables)
   (cached-col-names :initform #()      :accessor %di-cached-col-names)
   (cached-col-kws   :initform #()      :accessor %di-cached-col-kws)
   (cached-col-fields :initform #()     :accessor %di-cached-col-fields)
   (cached-rows      :initform nil      :accessor %di-cached-rows)
   (cached-row-lbls  :initform #()      :accessor %di-cached-row-lbls)
   (cached-cell-strs :initform #()      :accessor %di-cached-cell-strs)
   (cached-sel-str   :initform "No table selected" :accessor %di-cached-sel-str)
   (status-text      :initform "Select a table cell and nudge live (-10/-1/+1/+10)"
                     :accessor data-inspector-status-text))
  (:default-initargs :focusable-p t :min-w 360 :min-h 240 :weight 1)
  (:documentation "Motif live data-table spreadsheet inspector with table pills,
clickable cells, -10/-1/+1/+10 live value nudger buttons, and 0-B idle allocation."))

(defun %di-widget-machine (node)
  (or (data-inspector-machine node)
      (let ((app (data-inspector-app node)))
        (when (and app (fboundp 'gbc:studio-machine))
          (gbc:studio-machine app)))
      (%editor-resolve-machine nil)))

(defun %di-widget-program (node)
  (or (data-inspector-program node) *active-chroma-program*))

(defun %di-widget-rev (node)
  (let ((app (data-inspector-app node)))
    (if (and app (find-symbol "%STUDIO-STATE-REVISION" :generix.gbc-studio)
             (fboundp (find-symbol "%STUDIO-STATE-REVISION" :generix.gbc-studio)))
        (funcall (find-symbol "%STUDIO-STATE-REVISION" :generix.gbc-studio) app)
        (%di-cached-rev node))))

(defun %di-list-available-table-names (program)
  "Return ordered list of all inspectable table/entity/struct names."
  (let ((names nil)
        (seen (make-hash-table :test #'equalp)))
    ;; 1. Declared defdata-tables (sorted deterministically)
    (let ((declared nil))
      (maphash (lambda (k v)
                 (declare (ignore k))
                 (push (table-name v) declared))
               *chroma-table-schemas*)
      (dolist (n (sort declared #'string-lessp))
        (unless (gethash n seen)
          (setf (gethash n seen) t)
          (push n names))))
    ;; 2. Active program entities & structs
    (when program
      (dolist (e (program-entities program))
        (let ((n (entity-name e)))
          (unless (gethash n seen)
            (setf (gethash n seen) t)
            (push n names))))
      (dolist (s (program-structs program))
        (let ((n (struct-name s)))
          (unless (gethash n seen)
            (setf (gethash n seen) t)
            (push n names)))))
    (nreverse names)))

(defun %di-format-cell-value (val)
  (cond
    ((stringp val) val)
    ((keywordp val) (string-upcase (symbol-name val)))
    ((floatp val) (format nil "~,2F" val))
    ((listp val)
     (if val
         (format nil "~{~A~^,~}" (mapcar (lambda (x) (if (keywordp x) (symbol-name x) x)) val))
         "-"))
    (t (princ-to-string val))))

(defun %di-truncate-str (s max-chars)
  (if (> (length s) max-chars)
      (subseq s 0 (max 1 max-chars))
      s))

(defun %di-target-fields-vector (table-name program)
  (multiple-value-bind (kind schema prog)
      (ignore-errors (%di-resolve-target table-name program))
    (declare (ignore prog))
    (case kind
      (:table  (coerce (table-fields schema) 'vector))
      (:entity (coerce (entity-fields schema) 'vector))
      (:struct (coerce (struct-fields schema) 'vector))
      (otherwise #()))))

(defun %di-update-selected-summary (node)
  (let* ((rows (%di-cached-rows node))
         (col-names (%di-cached-col-names node))
         (cell-strs (%di-cached-cell-strs node))
         (r (data-inspector-selected-row node))
         (c (data-inspector-selected-col node))
         (tbl (data-inspector-selected-table node)))
    (setf (%di-cached-sel-str node)
          (if (and tbl rows (< r (length cell-strs)) (< c (length col-names)))
              (format nil "~A[~D].~A = ~A"
                      tbl r (aref col-names c) (aref (aref cell-strs r) c))
              (if tbl
                  (format nil "~A (empty)" tbl)
                  "No table selected")))))

(defun %data-inspector-ensure-cache (node)
  "Refresh cached table list and spreadsheet strings ONLY when dirty or revision changed.
Allocates 0 bytes when cached and unchanged."
  (let ((rev (%di-widget-rev node)))
    (when (or (%di-dirty-p node)
              (not (eql rev (%di-cached-rev node))))
      (let* ((m (%di-widget-machine node))
             (prog (%di-widget-program node))
             (names (%di-list-available-table-names prog))
             (tvec (coerce names 'vector))
             (cur (data-inspector-selected-table node)))
        (when (and cur (not (stringp cur)))
          (setf cur (normalize-symbol-name cur)))
        (when (or (null cur)
                  (not (find cur names :test #'string-equal)))
          (setf cur (first names)
                (data-inspector-selected-table node) cur
                (data-inspector-selected-row node) 0
                (data-inspector-selected-col node) 0))
        (setf (%di-cached-tables node) tvec)
        (if (and cur m (gbc:gbc-open-p m))
            (let* ((rows (ignore-errors (chroma-read-table m cur :program prog)))
                   (fvec (%di-target-fields-vector cur prog))
                   (ncols (if (plusp (length fvec))
                              (length fvec)
                              (if rows (length (getf (first rows) :fields)) 0)))
                   (cnames (make-array ncols))
                   (ckws (make-array ncols))
                   (nrows (length rows))
                   (rlbls (make-array nrows))
                   (cstrs (make-array nrows)))
              (dotimes (c ncols)
                (cond
                  ((< c (length fvec))
                   (let ((fn (string-upcase (field-name (aref fvec c)))))
                     (setf (aref cnames c) fn
                           (aref ckws c) (%di-kw fn))))
                  (rows
                   (let ((kw (car (nth c (getf (first rows) :fields)))))
                     (setf (aref cnames c) (string-upcase (symbol-name kw))
                           (aref ckws c) kw)))))
              (loop for row in rows
                    for r from 0
                    do (setf (aref rlbls r) (format nil "#~2,'0D" (getf row :index)))
                       (let ((rvec (make-array ncols :initial-element ""))
                             (fpairs (getf row :fields)))
                         (dotimes (c ncols)
                           (let ((pair (assoc (aref ckws c) fpairs)))
                             (setf (aref rvec c)
                                   (%di-format-cell-value (and pair (cdr pair))))))
                         (setf (aref cstrs r) rvec)))
              (setf (%di-cached-col-names node) cnames
                    (%di-cached-col-kws node) ckws
                    (%di-cached-col-fields node) fvec
                    (%di-cached-rows node) rows
                    (%di-cached-row-lbls node) rlbls
                    (%di-cached-cell-strs node) cstrs
                    (data-inspector-selected-row node)
                    (if (plusp nrows)
                        (max 0 (min (1- nrows) (data-inspector-selected-row node)))
                        0)
                    (data-inspector-selected-col node)
                    (if (plusp ncols)
                        (max 0 (min (1- ncols) (data-inspector-selected-col node)))
                        0)))
            (setf (%di-cached-col-names node) #()
                  (%di-cached-col-kws node) #()
                  (%di-cached-col-fields node) #()
                  (%di-cached-rows node) nil
                  (%di-cached-row-lbls node) #()
                  (%di-cached-cell-strs node) #()))
        (%di-update-selected-summary node)
        (setf (%di-cached-rev node) rev
              (%di-dirty-p node) nil))))
  nil)

(defun %data-inspector-pill-rect (node index)
  "Node-local (VALUES x y w h) for table selector pill INDEX."
  (let* ((tables (%di-cached-tables node))
         (cnt (max 1 (length tables)))
         (pad 8)
         (gap 4)
         (avail (max 160 (- (generix.ui:ui-w node) (* 2 pad))))
         (pill-w (max 56 (min 116 (floor (- avail (* (1- cnt) gap)) cnt)))))
    (values (+ pad (* index (+ pill-w gap))) 6 pill-w 20)))

(defun %data-inspector-nudge-rect (node index)
  "Node-local (VALUES x y w h) for live value nudger button INDEX (0..3 -> -10, -1, +1, +10)."
  (let* ((w (max 240 (generix.ui:ui-w node)))
         (btn-w 36)
         (gap 4)
         (total-w (+ (* 4 btn-w) (* 3 gap)))
         (x0 (max 8 (- w total-w 8))))
    (values (+ x0 (* index (+ btn-w gap))) 32 btn-w 20)))

(defun %data-inspector-grid-metrics (node)
  "Return (VALUES grid-x grid-y idx-w col-w row-h visible-rows ncols)."
  (let* ((w (max 200 (generix.ui:ui-w node)))
         (h (max 140 (generix.ui:ui-h node)))
         (pad 8)
         (idx-w 36)
         (ncols (max 1 (length (%di-cached-col-names node))))
         (col-w (max 44 (floor (- w (* 2 pad) idx-w) ncols)))
         (row-h 18)
         (grid-y 78)
         (avail-h (max 0 (- h grid-y 24)))
         (vis-rows (max 1 (floor avail-h row-h))))
    (values pad grid-y idx-w col-w row-h vis-rows ncols)))

(defun %data-inspector-cell-rect (node row-idx col-idx)
  "Node-local (VALUES x y w h) for spreadsheet cell (ROW-IDX, COL-IDX)."
  (multiple-value-bind (gx gy idx-w col-w row-h vis-rows ncols)
      (%data-inspector-grid-metrics node)
    (declare (ignore vis-rows ncols))
    (let ((rel-row (- row-idx (data-inspector-scroll-row node))))
      (values (+ gx idx-w (* col-idx col-w))
              (+ gy (* rel-row row-h))
              col-w
              row-h))))

(defun %di-compute-nudged-value (field cur-val delta entity-schema)
  "Compute the new semantic value when nudging FIELD from CUR-VAL by DELTA."
  (let ((ftype (if field (field-type field) :u8)))
    (ecase ftype
      (:u8       (max 0 (min 255 (+ (if (numberp cur-val) (truncate cur-val) 0) delta))))
      (:s8       (max -128 (min 127 (+ (if (numberp cur-val) (truncate cur-val) 0) delta))))
      (:u16      (max 0 (min 65535 (+ (if (numberp cur-val) (truncate cur-val) 0) delta))))
      (:s16      (max -32768 (min 32767 (+ (if (numberp cur-val) (truncate cur-val) 0) delta))))
      (:fixed8.8 (max -128.0d0 (min 127.996d0 (+ (if (numberp cur-val) (float cur-val 1.0d0) 0.0d0)
                                                 (float delta 1.0d0)))))
      (:enum
       (let* ((vals (or (and field (mapcar #'car (field-enum-values field)))
                        (and entity-schema (string-equal (field-name field) "STATE")
                             (mapcar #'state-name (entity-states entity-schema)))))
              (n (length vals)))
         (if (plusp n)
             (let ((pos (or (position cur-val vals :test #'eq) 0)))
               (nth (mod (+ pos delta) n) vals))
             (max 0 (min 255 (+ (if (integerp cur-val) cur-val 0) delta))))))
      (:bits
       (let ((mask (if field (encode-field-value field cur-val) 0)))
         (logand (+ mask delta) #xFF)))
      (:ascii
       :uneditable))))

(defun %data-inspector-nudge-selected (node delta)
  "Nudge the currently selected table cell by DELTA and live-patch emulator memory."
  (%data-inspector-ensure-cache node)
  (let* ((m (%di-widget-machine node))
         (prog (%di-widget-program node))
         (tbl (data-inspector-selected-table node))
         (rows (%di-cached-rows node))
         (ckws (%di-cached-col-kws node))
         (cfields (%di-cached-col-fields node))
         (r (data-inspector-selected-row node))
         (c (data-inspector-selected-col node)))
    (unless (and m (gbc:gbc-open-p m) tbl rows (< r (length rows)) (< c (length ckws)))
      (return-from %data-inspector-nudge-selected nil))
    (let* ((row (nth r rows))
           (fkw (aref ckws c))
           (field (and (< c (length cfields)) (aref cfields c)))
           (pair (assoc fkw (getf row :fields)))
           (cur-val (and pair (cdr pair)))
           (ent-schema (and prog (find-entity-schema tbl prog)))
           (next-val (%di-compute-nudged-value field cur-val delta ent-schema)))
      (when (eq next-val :uneditable)
        (setf (data-inspector-status-text node) "ASCII cell: edit string via chroma-write-table-cell / MCP")
        (generix.ui:ui-invalidate node)
        (return-from %data-inspector-nudge-selected nil))
      (let ((updated (chroma-write-table-cell m tbl r fkw next-val :program prog)))
        (setf (%di-dirty-p node) t
              (data-inspector-status-text node)
              (format nil "Patched ~A[~D].~A = ~A"
                      tbl r (symbol-name fkw)
                      (%di-format-cell-value (cdr (assoc fkw (getf updated :fields))))))
        (%data-inspector-ensure-cache node)
        (when (data-inspector-on-change node)
          (funcall (data-inspector-on-change node) node tbl r fkw next-val))
        (generix.ui:ui-invalidate node)
        updated))))

(defmethod generix.ui:ui-render ((node ui-chroma-data-inspector) canvas theme root)
  (%data-inspector-ensure-cache node)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (ar (generix.theme:theme-active-ramp theme))
         (fg (generix.theme:theme-well-fg theme))
         (tables (%di-cached-tables node))
         (cur-tbl (data-inspector-selected-table node))
         (cnames (%di-cached-col-names node))
         (rlbls (%di-cached-row-lbls node))
         (cstrs (%di-cached-cell-strs node))
         (sel-r (data-inspector-selected-row node))
         (sel-c (data-inspector-selected-col node))
         (scroll (data-inspector-scroll-row node)))
    ;; Outer sunken Motif well
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme)
     (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
     :bevel 2 :sunken-p t)
    ;; 1. Table selector pills
    (if (zerop (length tables))
        (generix.canvas:canvas-draw-text
         canvas "No tables declared (defdata-table / defwram / defentity)"
         (+ dx 10) (+ dy 10) (generix.theme:theme-warn-fg theme) :font :ui-small)
        (dotimes (i (length tables))
          (multiple-value-bind (px py pw ph) (%data-inspector-pill-rect node i)
            (let* ((tname (aref tables i))
                   (active-p (and cur-tbl (string-equal tname cur-tbl)))
                   (bg (if active-p
                           (generix.theme:bevel-ramp-base ar)
                           (generix.theme:bevel-ramp-base cr)))
                   (bfg (if active-p
                            (generix.theme:bevel-ramp-fg ar)
                            (generix.theme:bevel-ramp-fg cr))))
              (when (< (+ px pw) (- w 4))
                (generix.canvas:canvas-fill-bevel-rect
                 canvas (+ dx px) (+ dy py) pw ph bg
                 (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
                 :bevel 1)
                (generix.canvas:canvas-draw-text
                 canvas tname (+ dx px 5) (+ dy py 3) bfg :font :ui-small))))))
    ;; 2. Selected-cell readout + live nudger bar (-10, -1, +1, +10)
    (generix.canvas:canvas-draw-text
     canvas (%di-cached-sel-str node)
     (+ dx 10) (+ dy 35) (generix.theme:theme-syn-def theme) :font :mono-small)
    (dotimes (i 4)
      (multiple-value-bind (bx by bw bh) (%data-inspector-nudge-rect node i)
        (generix.canvas:canvas-fill-bevel-rect
         canvas (+ dx bx) (+ dy by) bw bh (generix.theme:bevel-ramp-base cr)
         (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
         :bevel 1)
        (generix.canvas:canvas-draw-text
         canvas (svref *%di-nudge-labels* i)
         (+ dx bx 6) (+ dy by 3) (generix.theme:bevel-ramp-fg cr) :font :mono-small)))
    ;; 3. Spreadsheet header & rows
    (multiple-value-bind (gx gy idx-w col-w row-h vis-rows ncols)
        (%data-inspector-grid-metrics node)
      (declare (ignore ncols))
      (let ((hdr-y (+ dy 58))
            (grid-w (max 40 (- w (* 2 gx)))))
        (generix.canvas:canvas-fill-rect canvas (+ dx gx) hdr-y grid-w 18 #x202834FF)
        (generix.canvas:canvas-draw-text
         canvas "ROW" (+ dx gx 4) (+ hdr-y 3) (generix.theme:theme-syn-kw theme) :font :mono-bold)
        (dotimes (c (length cnames))
          (generix.canvas:canvas-draw-text
           canvas (aref cnames c)
           (+ dx gx idx-w (* c col-w) 4) (+ hdr-y 3)
           (generix.theme:theme-syn-kw theme) :font :mono-bold))
        ;; Data rows
        (let* ((nrows (length cstrs))
               (end-r (min nrows (+ scroll vis-rows))))
          (loop for r from scroll below end-r
                for vis-i from 0
                for ry = (+ dy gy (* vis-i row-h))
                for row-bg = (cond
                               ((= r sel-r) #x2A3B52FF)
                               ((oddp vis-i) #x171D26FF)
                               (t #x1C232EFF))
                do (generix.canvas:canvas-fill-rect canvas (+ dx gx) ry grid-w row-h row-bg)
                   (generix.canvas:canvas-draw-text
                    canvas (aref rlbls r) (+ dx gx 4) (+ ry 3)
                    (generix.theme:theme-syn-num theme) :font :mono-small)
                   (let ((rvec (aref cstrs r)))
                     (dotimes (c (length rvec))
                       (let ((cx (+ dx gx idx-w (* c col-w))))
                         (when (and (= r sel-r) (= c sel-c))
                           (generix.canvas:canvas-stroke-rect
                            canvas cx ry col-w row-h 1 (generix.theme:theme-warn-fg theme)))
                         (generix.canvas:canvas-draw-text
                          canvas (aref rvec c) (+ cx 4) (+ ry 3) fg :font :mono-small))))))))
    ;; 4. Footer status bar
    (generix.canvas:canvas-fill-rect
     canvas (+ dx 4) (+ dy h -20) (max 1 (- w 8)) 1 (generix.theme:bevel-ramp-lo cr))
    (generix.canvas:canvas-draw-text
     canvas (data-inspector-status-text node) (+ dx 8) (+ dy h -16) fg :font :mono-small)))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-data-inspector) (button (eql 272)))
  (values :edit "Click table pill, spreadsheet cell, or -10/-1/+1/+10 live nudger"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-data-inspector) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (%data-inspector-ensure-cache node)
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      ;; 1. Table selector pills
      (let ((tables (%di-cached-tables node)))
        (dotimes (i (length tables))
          (multiple-value-bind (px py pw ph) (%data-inspector-pill-rect node i)
            (when (and (<= px lx) (< lx (+ px pw)) (<= py ly) (< ly (+ py ph)))
              (setf (data-inspector-selected-table node) (aref tables i)
                    (data-inspector-selected-row node) 0
                    (data-inspector-selected-col node) 0
                    (data-inspector-scroll-row node) 0
                    (%di-dirty-p node) t)
              (%data-inspector-ensure-cache node)
              (generix.ui:ui-invalidate node)
              (return-from generix.ui:ui-handle-pointer t)))))
      ;; 2. Live value nudger buttons (-10, -1, +1, +10)
      (dotimes (i 4)
        (multiple-value-bind (bx by bw bh) (%data-inspector-nudge-rect node i)
          (when (and (<= bx lx) (< lx (+ bx bw)) (<= by ly) (< ly (+ by bh)))
            (%data-inspector-nudge-selected node (svref *%di-nudge-deltas* i))
            (return-from generix.ui:ui-handle-pointer t))))
      ;; 3. Spreadsheet cells
      (multiple-value-bind (gx gy idx-w col-w row-h vis-rows ncols)
          (%data-inspector-grid-metrics node)
        (let* ((nrows (length (%di-cached-cell-strs node)))
               (scroll (data-inspector-scroll-row node)))
          (when (and (plusp nrows) (>= ly gy) (< ly (+ gy (* vis-rows row-h))))
            (let ((row-i (+ scroll (floor (- ly gy) row-h))))
              (when (and (<= 0 row-i) (< row-i nrows))
                (let ((col-i (if (>= lx (+ gx idx-w))
                                 (min (1- ncols) (floor (- lx (+ gx idx-w)) col-w))
                                 (data-inspector-selected-col node))))
                  (setf (data-inspector-selected-row node) row-i
                        (data-inspector-selected-col node) (max 0 col-i))
                  (%di-update-selected-summary node)
                  (generix.ui:ui-invalidate node)
                  (return-from generix.ui:ui-handle-pointer t))))))))))

;;; ---------------------------------------------------------------------------
;;; 5. MCP Tool Registration: chroma_inspect_table
;;; ---------------------------------------------------------------------------

(defparameter *%chroma-data-mcp-tool-names* '("chroma_inspect_table"))

(defun %di-jobj (&rest kvs)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr
          do (setf (gethash k ht) v))
    ht))

(defun %di-jarr (&rest elems)
  (coerce elems 'vector))

(defun %di-schema-obj (properties &key required)
  (let ((ht (%di-jobj "type" "object" "properties" properties)))
    (when required
      (setf (gethash "required" ht) (coerce required 'vector)))
    ht))

(defun %di-arg (args key &optional (default nil))
  (if (hash-table-p args)
      (multiple-value-bind (val present-p) (gethash key args)
        (values (if present-p val default) present-p))
      (values default nil)))

(defun %di-value->json (v)
  (cond
    ((null v) :null)
    ((eq v t) t)
    ((eq v :false) :false)
    ((or (integerp v) (floatp v) (stringp v)) v)
    ((keywordp v) (string-downcase (symbol-name v)))
    ((symbolp v) (string-downcase (symbol-name v)))
    ((listp v) (coerce (mapcar #'%di-value->json v) 'vector))
    ((vectorp v) (coerce (loop for x across v collect (%di-value->json x)) 'vector))
    (t (princ-to-string v))))

(defun %di-row->json (row)
  (let ((fobj (make-hash-table :test #'equal))
        (addr (getf row :address)))
    (dolist (pair (getf row :fields))
      (setf (gethash (string-downcase (symbol-name (car pair))) fobj)
            (%di-value->json (cdr pair))))
    (%di-jobj "index" (getf row :index)
              "address" addr
              "address_hex" (format nil "$~4,'0X" (logand (or addr 0) #xFFFF))
              "fields" fobj)))

(defun %di-resolve-mcp-program (prog-name)
  (cond
    ((null prog-name) *active-chroma-program*)
    ((typep prog-name 'chroma-program) prog-name)
    ((and (stringp prog-name) (fboundp '%resolve-chroma-program))
     (ignore-errors (funcall '%resolve-chroma-program prog-name :rebuild-if-builder t)))
    (t *active-chroma-program*)))

(defun %mcp-chroma-inspect-table (machine args)
  (let* ((table-name (%di-arg args "table" nil))
         (row-arg (%di-arg args "row" nil))
         (field-arg (%di-arg args "field" nil))
         (prog-arg (%di-arg args "program" nil))
         (prog (%di-resolve-mcp-program prog-arg)))
    (multiple-value-bind (val-arg has-value-p) (%di-arg args "value" nil)
      (cond
        ;; Mode 1: List all inspectable tables, entities, and structs
        ((or (null table-name) (and (stringp table-name) (zerop (length table-name))))
         (let ((declared nil)
               (entities (when prog (mapcar #'entity-name (program-entities prog))))
               (structs (when prog (mapcar #'struct-name (program-structs prog)))))
           (maphash (lambda (k v)
                      (declare (ignore k))
                      (push (table-name v) declared))
                    *chroma-table-schemas*)
           (setf declared (sort declared #'string-lessp))
           (%di-jobj "tables" (coerce declared 'vector)
                     "entities" (coerce (or entities nil) 'vector)
                     "structs" (coerce (or structs nil) 'vector)
                     "count" (+ (length declared) (length entities) (length structs)))))

        ;; Mode 2: Live cell write (when value & field are provided)
        ((and has-value-p field-arg)
         (let* ((ridx (if (integerp row-arg) row-arg 0))
                (updated (chroma-write-table-cell machine table-name ridx field-arg val-arg
                                                  :program prog)))
           (%di-jobj "table" (normalize-symbol-name table-name)
                     "patched" t
                     "row" ridx
                     "field" (normalize-symbol-name field-arg)
                     "updated_row" (%di-row->json updated))))

        ;; Mode 3: Read full table or single row
        (t
         (let* ((rows (chroma-read-table machine table-name :program prog))
                (filtered (if (integerp row-arg)
                              (let ((match (find row-arg rows :key (lambda (r) (getf r :index)))))
                                (unless match
                                  (error "Row ~D not found in table ~A." row-arg table-name))
                                (list match))
                              rows)))
           (%di-jobj "table" (normalize-symbol-name table-name)
                     "patched" :false
                     "row_count" (length filtered)
                     "rows" (coerce (mapcar #'%di-row->json filtered) 'vector))))))))

(defun register-chroma-data-mcp-tools ()
  "Register the Wave 5 Track 4 MCP tool `chroma_inspect_table`."
  (when (fboundp 'gbc:register-gbc-mcp-tool)
    (gbc:register-gbc-mcp-tool
     "chroma_inspect_table"
     "Inspect or live-patch typed GBC data tables (defdata-table economy commodities, star systems, shmup waves, or active CHROMA program structs/entities) with zero reset."
     (%di-schema-obj
      (%di-jobj "table" (%di-jobj "type" "string"
                                  "description" "Table, struct, or entity name (omit to list all available tables).")
                "row" (%di-jobj "type" "integer" "minimum" 0
                                "description" "Optional 0-based row index to inspect or patch.")
                "field" (%di-jobj "type" "string"
                                  "description" "Field name to patch when 'value' is supplied.")
                "value" (%di-jobj "description" "New value (integer, float, string, enum, or flag array) to live-patch into (table, row, field).")
                "program" (%di-jobj "type" "string"
                                    "description" "Optional CHROMA program name; defaults to *ACTIVE-CHROMA-PROGRAM*.")))
     #'%mcp-chroma-inspect-table))
  *%chroma-data-mcp-tool-names*)

(defun unregister-chroma-data-mcp-tools ()
  "Unregister the Wave 5 Track 4 `chroma_inspect_table` MCP tool."
  (when (fboundp 'gbc:unregister-gbc-mcp-tool)
    (dolist (name *%chroma-data-mcp-tool-names*)
      (gbc:unregister-gbc-mcp-tool name)))
  t)

(when (fboundp 'gbc:register-gbc-mcp-tool)
  (register-chroma-data-mcp-tools))
