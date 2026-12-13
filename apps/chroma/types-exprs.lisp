;;;; CHROMA Phase 2B Track 1: Typed WRAM Structs & Static-Lisp Gameplay Expression Compiler.
;;;;
;;;; Provides:
;;;;   - DEFWRAM: declarative typed WRAM structs (:u8 :s8 :u16 :s16 :fixed8.8 :enum :bits)
;;;;   - EMIT-INIT-STRUCT: emits SM83 initialization code for all fields of a struct
;;;;   - GOAL / COMPILE-GOAL-BODY / COMPILE-GOAL-FORM: typed 8-bit/16-bit gameplay
;;;;     expression, place, test, and control-flow compiler targeting Layer 1 SM83.
;;;;
;;;; Register Convention:
;;;;   - 8-bit expression result: register A
;;;;   - 16-bit expression result: register HL
;;;;   - CRITICAL INVARIANT: Register C (current entity slot index inside DEFENTITY)
;;;;     is STRICTLY preserved across every compiled expression, place access, test,
;;;;     loop, and statement. Temporaries use A, B, D, E, H, L, and the stack.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Typed WRAM Structs (DEFWRAM & EMIT-INIT-STRUCT)
;;; ---------------------------------------------------------------------------

(defun %to-keyword (designator)
  (if (keywordp designator)
      designator
      (intern (string-upcase (normalize-symbol-name designator)) :keyword)))

(defun %unwrap-quote (form)
  (if (and (consp form) (eq (car form) 'quote) (consp (cdr form)) (null (cddr form)))
      (second form)
      form))

(defun %op-name (sym)
  (when (symbolp sym)
    (string-upcase (symbol-name sym))))

(defun %parse-field-type (type-spec)
  "Parse a CHROMA field type specification into (VALUES type-kw size enum-alist bit-alist)."
  (cond
    ((member type-spec '(:u8 :s8))
     (values type-spec 1 nil nil))
    ((member type-spec '(:u16 :s16 :fixed8.8))
     (values type-spec 2 nil nil))
    ((and (consp type-spec) (eq (car type-spec) :enum))
     (let ((members (cdr type-spec)))
       (when (null members)
         (%asm-error "(:enum ...) field type requires at least one enum keyword."))
       (when (> (length members) 256)
         (%asm-error "(:enum ...) field type exceeds 256 members."))
       (values :enum 1
               (loop for m in members
                     for i from 0
                     collect (cons (%to-keyword m) i))
               nil)))
    ((and (consp type-spec) (eq (car type-spec) :bits))
     (let ((flags (cdr type-spec)))
       (when (> (length flags) 8)
         (%asm-error "(:bits ...) field type supports at most 8 bitflags, got ~D."
                     (length flags)))
       (values :bits 1 nil
               (loop for fl in flags
                     for i from 0
                     collect (cons (%to-keyword fl) i)))))
    (t
     (%asm-error "Unsupported CHROMA field type: ~S" type-spec))))

(defun %define-wram-struct (name &key (bank 0) fixed-address field-specs)
  (unless *current-program*
    (%asm-error "DEFWRAM ~A requires an active *CURRENT-PROGRAM*." name))
  (let* ((sname (normalize-symbol-name name))
         (sec-kind (if (or (null bank) (eql bank 0)) :wram0 :wramx))
         (sec-bank (if (or (null bank) (eql bank 0)) 0 bank))
         (offset 0)
         (fields nil))
    (dolist (spec field-specs)
      (destructuring-bind (fname type-spec &key (init nil init-p)) spec
        (multiple-value-bind (ftype fsize enums bits) (%parse-field-type type-spec)
          (let* ((fn-str (normalize-symbol-name fname))
                 (flabel (format nil "~A.~A" sname fn-str))
                 (default-init (cond
                                 (init-p init)
                                 ((and (eq ftype :enum) enums) (caar enums))
                                 (t 0)))
                 (fschema (make-chroma-field-schema
                           :name fn-str
                           :type ftype
                           :offset offset
                           :size fsize
                           :init default-init
                           :enum-values enums
                           :bit-names bits
                           :label flabel
                           :hi-label nil)))
            ;; Validate init value eagerly at build time
            (encode-field-value fschema default-init)
            (push fschema fields)
            (incf offset fsize)))))
    (setf fields (nreverse fields))
    (with-section (sname :kind sec-kind
                         :bank sec-bank
                         :fixed-address fixed-address
                         :metadata (list :struct t :total-size offset))
      (emit-label sname)
      (dolist (f fields)
        (emit-label (field-label f))
        (emit-space (field-size f) 0)))
    (let ((schema (make-chroma-struct-schema
                   :name sname
                   :bank sec-bank
                   :base-label sname
                   :fields fields
                   :total-size offset
                   :fixed-address fixed-address)))
      (setf (program-structs *current-program*)
            (append (remove sname (program-structs *current-program*)
                            :key #'struct-name :test #'string-equal)
                    (list schema)))
      schema)))

(defmacro defwram (name (&key (bank 0) fixed-address) &body field-specs)
  "Declare a typed WRAM struct NAME with FIELD-SPECS of the form (fname type &key init).
Emits WRAM0 (bank 0) or WRAMX (bank 1..7) labels <NAME> and <NAME>.<FIELD> and registers
a CHROMA-STRUCT-SCHEMA on *CURRENT-PROGRAM*."
  (let ((compiled-specs
          (mapcar (lambda (spec)
                    (destructuring-bind (fname type-spec &key (init nil init-p)) spec
                      (if init-p
                          (let ((init-form (if (and (consp init) (keywordp (car init)))
                                               `',init
                                               init)))
                            `(list ',fname ',type-spec :init ,init-form))
                          `(list ',fname ',type-spec))))
                  field-specs)))
    `(%define-wram-struct ',name
                          :bank ,bank
                          :fixed-address ,fixed-address
                          :field-specs (list ,@compiled-specs))))

(defun %emit-load-a-imm (byte-val)
  (let ((b (logand byte-val #xFF)))
    (if (zerop b)
        (emit-asm :xor :a)
        (emit-asm :ld :a b))))

(defun emit-init-struct (struct-name)
  "Emit SM83 code initializing every field of typed WRAM struct STRUCT-NAME to its :init value.
Preserves register C."
  (let* ((name (%unwrap-quote struct-name))
         (schema (find-struct-schema name)))
    (unless schema
      (%asm-error "Unknown WRAM struct schema in emit-init-struct: ~S" name))
    (dolist (f (struct-fields schema) schema)
      (let ((encoded (encode-field-value f (field-init f))))
        (if (= (field-size f) 1)
            (progn
              (%emit-load-a-imm encoded)
              (emit-asm :ld (list :@ (field-label f)) :a))
            (let ((lo (logand encoded #xFF))
                  (hi (logand (ash encoded -8) #xFF)))
              (emit-asm :ld :hl (field-label f))
              (%emit-load-a-imm lo)
              (emit-asm :ld '(:hl+) :a)
              (unless (= hi lo)
                (%emit-load-a-imm hi))
              (emit-asm :ld '(:hl) :a)))))))

;;; ---------------------------------------------------------------------------
;;; 2. GOAL Place Resolution & Register-C-Safe Memory Accessors
;;; ---------------------------------------------------------------------------

(defstruct (goal-place (:conc-name gp-))
  ;; :struct-field, :self-field, :var8, :var16, :io
  (kind :var8 :type keyword)
  (size 1 :type fixnum)
  (label nil)
  (hi-label nil)
  (field-schema nil)
  (signed-p nil :type boolean))

(defun %resolve-io-reg (expr)
  (let ((e (%unwrap-quote expr)))
    (cond
      ((integerp e) e)
      ((and (symbolp e) (not (keywordp e)) (constantp e))
       (symbol-value e))
      (t e))))

(defun %resolve-place (form &key error-p)
  "Resolve a GOAL place form into a GOAL-PLACE struct, or return NIL if not a place."
  (when (consp form)
    (let ((head (car form))
          (name (%op-name (car form))))
      (cond
        ;; (field struct-name field-name)
        ((string= name "FIELD")
         (unless (= (length form) 3)
           (%asm-error "Invalid (field struct field) place: ~S" form))
         (let* ((sname (%unwrap-quote (second form)))
                (fname (%unwrap-quote (third form)))
                (schema (find-struct-schema sname)))
           (unless schema
             (%asm-error "Unknown WRAM struct ~S in place ~S" sname form))
           (let ((f (find-field-schema schema fname)))
             (unless f
               (%asm-error "Unknown field ~S in struct ~A" fname (struct-name schema)))
             (return-from %resolve-place
               (make-goal-place :kind :struct-field
                                :size (field-size f)
                                :label (field-label f)
                                :hi-label nil
                                :field-schema f
                                :signed-p (not (null (member (field-type f)
                                                             '(:s8 :s16 :fixed8.8)))))))))

        ;; (self field-name)
        ((string= name "SELF")
         (unless (= (length form) 2)
           (%asm-error "Invalid (self field) place: ~S" form))
         (unless *current-entity-schema*
           (%asm-error "(self ~S) used outside a DEFENTITY state body." (second form)))
         (let* ((fname (%unwrap-quote (second form)))
                (f (find-field-schema *current-entity-schema* fname)))
           (unless f
             (%asm-error "Unknown field ~S on entity ~A"
                         fname (entity-name *current-entity-schema*)))
           (return-from %resolve-place
             (make-goal-place :kind :self-field
                              :size (field-size f)
                              :label (field-label f)
                              :hi-label (when (= (field-size f) 2)
                                          (or (field-hi-label f)
                                              (format nil "~A_HI" (field-label f))))
                              :field-schema f
                              :signed-p (not (null (member (field-type f)
                                                           '(:s8 :s16 :fixed8.8))))))))

        ;; (:var sym)
        ((eq head :var)
         (unless (= (length form) 2)
           (%asm-error "Invalid (:var sym) place: ~S" form))
         (return-from %resolve-place
           (make-goal-place :kind :var8 :size 1 :label (%unwrap-quote (second form)))))

        ;; (:var16 sym)
        ((eq head :var16)
         (unless (= (length form) 2)
           (%asm-error "Invalid (:var16 sym) place: ~S" form))
         (return-from %resolve-place
           (make-goal-place :kind :var16 :size 2 :label (%unwrap-quote (second form)))))

        ;; (:io reg)
        ((eq head :io)
         (unless (= (length form) 2)
           (%asm-error "Invalid (:io reg) place: ~S" form))
         (return-from %resolve-place
           (make-goal-place :kind :io :size 1 :label (%resolve-io-reg (second form))))))))
  (when error-p
    (%asm-error "Expected a GOAL place (field/self/:var/:var16/:io), got ~S" form))
  nil)

(defun %emit-addr-place-hl (place &key high-byte)
  "Load address of PLACE into HL without touching A, B, or C. (Clobbers DE for :self-field)."
  (ecase (gp-kind place)
    ((:struct-field :var8 :var16)
     (emit-asm :ld :hl (if high-byte
                           (list '+ (gp-label place) 1)
                           (gp-label place))))
    (:self-field
     (emit-asm :ld :hl (if high-byte (gp-hi-label place) (gp-label place)))
     (emit-asm :ld :d 0)
     (emit-asm :ld :e :c)
     (emit-asm :add :hl :de))
    (:io
     (%asm-error "Cannot take 16-bit HL address of (:io ~S)." (gp-label place)))))

(defun %emit-read-place-u8 (place)
  "Read 8-bit PLACE into A. Preserves B and C."
  (ecase (gp-kind place)
    ((:struct-field :var8)
     (emit-asm :ld :a (list :@ (gp-label place))))
    (:var16
     (emit-asm :ld :a (list :@ (gp-label place))))
    (:self-field
     (%emit-addr-place-hl place)
     (emit-asm :ld :a '(:hl)))
    (:io
     (emit-asm :ldh :a (list :ff00+ (gp-label place))))))

(defun %emit-write-place-u8 (place)
  "Write A into 8-bit PLACE. Preserves A, B, and C."
  (ecase (gp-kind place)
    ((:struct-field :var8 :var16)
     (emit-asm :ld (list :@ (gp-label place)) :a))
    (:self-field
     (%emit-addr-place-hl place)
     (emit-asm :ld '(:hl) :a))
    (:io
     (emit-asm :ldh (list :ff00+ (gp-label place)) :a))))

(defun %emit-read-high16 (place)
  "Read high byte of 16-bit PLACE into A. Preserves B and C."
  (unless (= (gp-size place) 2)
    (%asm-error "high16 requires a 16-bit place, got ~S" place))
  (ecase (gp-kind place)
    ((:struct-field :var16)
     (emit-asm :ld :a (list :@ (list '+ (gp-label place) 1))))
    (:self-field
     (%emit-addr-place-hl place :high-byte t)
     (emit-asm :ld :a '(:hl)))))

(defun %emit-read-low16 (place)
  "Read low byte of 16-bit PLACE into A. Preserves B and C."
  (unless (= (gp-size place) 2)
    (%asm-error "low16 requires a 16-bit place, got ~S" place))
  (ecase (gp-kind place)
    ((:struct-field :var16)
     (emit-asm :ld :a (list :@ (gp-label place))))
    (:self-field
     (%emit-addr-place-hl place :high-byte nil)
     (emit-asm :ld :a '(:hl)))))

(defun %emit-read-place-u16-hl (place)
  "Read 16-bit PLACE into HL. Preserves B and C."
  (ecase (gp-kind place)
    ((:struct-field :var16)
     (emit-asm :ld :hl (gp-label place))
     (emit-asm :ld :a '(:hl+))
     (emit-asm :ld :h '(:hl))
     (emit-asm :ld :l :a))
    (:self-field
     (emit-asm :ld :d 0)
     (emit-asm :ld :e :c)
     (emit-asm :ld :hl (gp-label place))
     (emit-asm :add :hl :de)
     (emit-asm :ld :a '(:hl))
     (emit-asm :ld :hl (gp-hi-label place))
     (emit-asm :add :hl :de)
     (emit-asm :ld :h '(:hl))
     (emit-asm :ld :l :a))
    ((:var8 :io)
     (%asm-error "Cannot read 16-bit value from 8-bit place ~S" place))))

(defun %emit-write-place-u16-hl (place)
  "Write 16-bit HL into PLACE. Preserves B and C."
  (ecase (gp-kind place)
    ((:struct-field :var16)
     (emit-asm :ld :a :l)
     (emit-asm :ld (list :@ (gp-label place)) :a)
     (emit-asm :ld :a :h)
     (emit-asm :ld (list :@ (list '+ (gp-label place) 1)) :a))
    (:self-field
     ;; Save HL on stack; use DE = 0:C to index both SoA arrays without touching B or C
     (emit-asm :push :hl)
     (emit-asm :ld :a :l)
     (emit-asm :ld :d 0)
     (emit-asm :ld :e :c)
     (emit-asm :ld :hl (gp-label place))
     (emit-asm :add :hl :de)
     (emit-asm :ld '(:hl) :a)
     (emit-asm :ld :hl (gp-hi-label place))
     (emit-asm :add :hl :de)
     (emit-asm :pop :de)
     (emit-asm :ld '(:hl) :d))
    ((:var8 :io)
     (%asm-error "Cannot write 16-bit value to 8-bit place ~S" place))))

;;; ---------------------------------------------------------------------------
;;; 3. Typed Constants & Expression Compiler (8-bit -> A, 16-bit -> HL)
;;; ---------------------------------------------------------------------------

(defun %try-const-value (expr &optional target-field)
  "If EXPR is a compile-time literal (int, float, enum kw, bitflag kw/list, or constant sym),
return (VALUES encoded-int T); otherwise return (VALUES NIL NIL)."
  (let ((e (%unwrap-quote expr)))
    (cond
      ((and target-field
            (or (numberp e)
                (keywordp e)
                (and (listp e)
                     (eq (field-type target-field) :bits)
                     (every (lambda (x) (or (keywordp x) (symbolp x))) e))))
       (values (encode-field-value target-field e) t))
      ((integerp e)
       (values e t))
      ((floatp e)
       (values (logand (round (* e 256.0d0)) #xFFFF) t))
      ((and (symbolp e) (not (keywordp e)) (not (null e)) (not (eq e t))
            (constantp e) (boundp e) (numberp (symbol-value e)))
       (let ((v (symbol-value e)))
         (values (if target-field (encode-field-value target-field v) v) t)))
      (t
       (values nil nil)))))

(defun %resolve-bit-index (place flag-or-bit)
  (let ((spec (%unwrap-quote flag-or-bit)))
    (cond
      ((and (integerp spec) (<= 0 spec 7)) spec)
      ((and place (gp-field-schema place)
            (eq (field-type (gp-field-schema place)) :bits))
       (let* ((kw (%to-keyword spec))
              (pair (assoc kw (field-bit-names (gp-field-schema place)))))
         (unless pair
           (%asm-error "Unknown bitflag ~S for field ~A (valid: ~S)"
                       spec (field-name (gp-field-schema place))
                       (mapcar #'car (field-bit-names (gp-field-schema place)))))
         (cdr pair)))
      (t
       (%asm-error "Cannot resolve bit index ~S for place ~S" flag-or-bit place)))))

(defun %expr-is-16bit-p (expr)
  (let ((p (%resolve-place expr)))
    (and p (= (gp-size p) 2))))

(defun %compile-expr-u8 (expr &optional target-field)
  "Compile 8-bit GOAL expression EXPR leaving its result in register A. Preserves C."
  (multiple-value-bind (cval ok) (%try-const-value expr target-field)
    (when ok
      (%emit-load-a-imm cval)
      (return-from %compile-expr-u8 (values))))
  (let ((place (%resolve-place expr)))
    (when place
      (%emit-read-place-u8 place)
      (return-from %compile-expr-u8 (values))))
  (unless (consp expr)
    (%asm-error "Invalid 8-bit GOAL expression: ~S" expr))
  (let ((op (car expr))
        (opn (%op-name (car expr)))
        (args (cdr expr)))
    (cond
      ;; (high16 place-or-expr)
      ((string= opn "HIGH16")
       (unless (= (length args) 1)
         (%asm-error "high16 expects 1 argument, got ~S" expr))
       (let ((p (%resolve-place (first args))))
         (if (and p (= (gp-size p) 2))
             (%emit-read-high16 p)
             (progn
               (%compile-expr-u16 (first args))
               (emit-asm :ld :a :h)))))

      ;; (low16 place-or-expr)
      ((string= opn "LOW16")
       (unless (= (length args) 1)
         (%asm-error "low16 expects 1 argument, got ~S" expr))
       (let ((p (%resolve-place (first args))))
         (if (and p (= (gp-size p) 2))
             (%emit-read-low16 p)
             (progn
               (%compile-expr-u16 (first args))
               (emit-asm :ld :a :l)))))

      ;; Unary negation: (- x)
      ((and (member op '(- cl:-)) (= (length args) 1))
       (%compile-expr-u8 (first args))
       (emit-asm :cpl)
       (emit-asm :inc :a))

      ;; Constant shift: (ash x n)
      ((and (member op '(ash cl:ash)) (= (length args) 2))
       (multiple-value-bind (shift ok) (%try-const-value (second args))
         (unless (and ok (integerp shift) (<= -7 shift 7))
           (%asm-error "GOAL (ash x n) requires constant shift -7..7, got ~S" expr))
         (%compile-expr-u8 (first args))
         (cond
           ((= shift 4)
            (emit-asm :swap :a)
            (emit-asm :and #xF0))
           ((= shift -4)
            (emit-asm :swap :a)
            (emit-asm :and #x0F))
           ((> shift 0)
            (dotimes (i shift) (emit-asm :sla :a)))
           ((< shift 0)
            (dotimes (i (- shift)) (emit-asm :srl :a))))))

      ;; Binary / n-ary 8-bit ALU ops
      ((member op '(+ cl:+ - cl:- logand cl:logand logior cl:logior logxor cl:logxor))
       (when (< (length args) 2)
         (%asm-error "GOAL ALU op ~S requires at least 2 operands: ~S" op expr))
       (let ((alu-kw (case op
                       ((+ cl:+) :add)
                       ((- cl:-) :sub)
                       ((logand cl:logand) :and)
                       ((logior cl:logior) :or)
                       ((logxor cl:logxor) :xor))))
         (%compile-expr-u8 (first args) target-field)
         (dolist (rhs (rest args))
           (multiple-value-bind (rval rok) (%try-const-value rhs target-field)
             (if rok
                 (emit-asm alu-kw (logand rval #xFF))
                 (let ((rp (%resolve-place rhs)))
                   (if (and rp (member (gp-kind rp) '(:struct-field :var8)))
                       (progn
                         (emit-asm :ld :hl (gp-label rp))
                         (emit-asm alu-kw '(:hl)))
                       (progn
                         (emit-asm :push :af)
                         (%compile-expr-u8 rhs target-field)
                         (emit-asm :ld :d :a)
                         (emit-asm :pop :af)
                         (emit-asm alu-kw :d)))))))))

      (t
       (%asm-error "Unsupported 8-bit GOAL expression: ~S" expr)))))

(defun %compile-expr-u16 (expr &optional target-field)
  "Compile 16-bit GOAL expression EXPR leaving its result in register HL. Preserves C."
  (multiple-value-bind (cval ok) (%try-const-value expr target-field)
    (when ok
      (emit-asm :ld :hl (logand cval #xFFFF))
      (return-from %compile-expr-u16 (values))))
  (let ((place (%resolve-place expr)))
    (when place
      (if (= (gp-size place) 2)
          (%emit-read-place-u16-hl place)
          (progn
            (%emit-read-place-u8 place)
            (if (gp-signed-p place)
                ;; Branchless SM83 sign-extension of A into HL
                (progn
                  (emit-asm :ld :l :a)
                  (emit-asm :add :a :a)
                  (emit-asm :sbc :a :a)
                  (emit-asm :ld :h :a))
                (progn
                  (emit-asm :ld :l :a)
                  (emit-asm :ld :h 0)))))
      (return-from %compile-expr-u16 (values))))
  (unless (consp expr)
    (%asm-error "Invalid 16-bit GOAL expression: ~S" expr))
  (let ((op (car expr))
        (args (cdr expr)))
    (cond
      ((and (member op '(+ cl:+)) (>= (length args) 2))
       (%compile-expr-u16 (first args) target-field)
       (dolist (rhs (rest args))
         (emit-asm :push :hl)
         (%compile-expr-u16 rhs target-field)
         (emit-asm :pop :de)
         (emit-asm :add :hl :de)))

      ((and (member op '(- cl:-)) (= (length args) 2))
       (%compile-expr-u16 (first args) target-field)
       (emit-asm :push :hl)
       (%compile-expr-u16 (second args) target-field)
       (emit-asm :ld :d :h)
       (emit-asm :ld :e :l)
       (emit-asm :pop :hl)
       (emit-asm :ld :a :l)
       (emit-asm :sub :e)
       (emit-asm :ld :l :a)
       (emit-asm :ld :a :h)
       (emit-asm :sbc :a :d)
       (emit-asm :ld :h :a))

      (t
       ;; Fallback: evaluate 8-bit expression and zero-extend to HL
       (%compile-expr-u8 expr target-field)
       (emit-asm :ld :l :a)
       (emit-asm :ld :h 0)))))

;;; ---------------------------------------------------------------------------
;;; 4. Boolean Test Compiler (Short-Circuiting, Preserves C)
;;; ---------------------------------------------------------------------------

(defun %emit-cmp-u8 (lhs rhs &optional target-field)
  "Compare 8-bit LHS vs RHS via CP, leaving SM83 Z and C flags set for (LHS - RHS). Preserves C."
  (%compile-expr-u8 lhs target-field)
  (multiple-value-bind (rval rok) (%try-const-value rhs target-field)
    (if rok
        (emit-asm :cp (logand rval #xFF))
        (let ((rp (%resolve-place rhs)))
          (if (and rp (member (gp-kind rp) '(:struct-field :var8)))
              (progn
                (emit-asm :ld :hl (gp-label rp))
                (emit-asm :cp '(:hl)))
              (progn
                (emit-asm :push :af)
                (%compile-expr-u8 rhs target-field)
                (emit-asm :ld :d :a)
                (emit-asm :pop :af)
                (emit-asm :cp :d)))))))

(defun %emit-load-u16-pair (lhs rhs target-field)
  "Load 16-bit LHS into HL and 16-bit RHS into DE. Preserves C."
  (%compile-expr-u16 lhs target-field)
  (emit-asm :push :hl)
  (%compile-expr-u16 rhs target-field)
  (emit-asm :ld :d :h)
  (emit-asm :ld :e :l)
  (emit-asm :pop :hl))

(defun %compile-cmp-16-branch (op lhs rhs target-field jump-if-true target-lbl)
  "Emit unsigned 16-bit comparison branch (HL vs DE) for =, /=, <, <=, >, >=. Preserves C."
  ;; Normalize all 6 ops to = or < BEFORE emitting operand loads so we never double-emit!
  (case op
    ((> cl:>)
     (return-from %compile-cmp-16-branch
       (%compile-cmp-16-branch '< rhs lhs target-field jump-if-true target-lbl)))
    ((<= cl:<=)
     (return-from %compile-cmp-16-branch
       (%compile-cmp-16-branch '< rhs lhs target-field (not jump-if-true) target-lbl)))
    ((/= cl:/=)
     (return-from %compile-cmp-16-branch
       (%compile-cmp-16-branch '= lhs rhs target-field (not jump-if-true) target-lbl)))
    ((>= cl:>=)
     (return-from %compile-cmp-16-branch
       (%compile-cmp-16-branch '< lhs rhs target-field (not jump-if-true) target-lbl))))
  (%emit-load-u16-pair lhs rhs target-field)
  (ecase op
    ((= cl:=)
     (if jump-if-true
         (let ((skip (%gen-local-label "EQ16_NO")))
           (emit-asm :ld :a :h)
           (emit-asm :cp :d)
           (emit-asm :jp :nz skip)
           (emit-asm :ld :a :l)
           (emit-asm :cp :e)
           (emit-asm :jp :z target-lbl)
           (emit-local-label skip))
         (progn
           (emit-asm :ld :a :h)
           (emit-asm :cp :d)
           (emit-asm :jp :nz target-lbl)
           (emit-asm :ld :a :l)
           (emit-asm :cp :e)
           (emit-asm :jp :nz target-lbl))))
    ((< cl:<)
     (if jump-if-true
         ;; Jump if HL < DE
         (let ((skip (%gen-local-label "LT16_NO")))
           (emit-asm :ld :a :h)
           (emit-asm :cp :d)
           (emit-asm :jp :c target-lbl)
           (emit-asm :jp :nz skip)
           (emit-asm :ld :a :l)
           (emit-asm :cp :e)
           (emit-asm :jp :c target-lbl)
           (emit-local-label skip))
         ;; Jump if NOT (HL < DE), i.e., HL >= DE
         (let ((pass (%gen-local-label "LT16_YES")))
           (emit-asm :ld :a :h)
           (emit-asm :cp :d)
           (emit-asm :jp :c pass)
           (emit-asm :jp :nz target-lbl)
           (emit-asm :ld :a :l)
           (emit-asm :cp :e)
           (emit-asm :jp :nc target-lbl)
           (emit-local-label pass))))))

(defun %button-bit-index (button-kw)
  (let* ((kw (%to-keyword (%unwrap-quote button-kw)))
         (pair (assoc kw gbc:*gbc-key-names*)))
    (unless pair
      (%asm-error "Unknown GBC button ~S (valid: ~S)"
                  button-kw (mapcar #'car gbc:*gbc-key-names*)))
    (1- (integer-length (cdr pair)))))

(defun %compile-branch (test jump-if-true target-lbl)
  "Emit code jumping to TARGET-LBL iff TEST evaluates to JUMP-IF-TRUE. Preserves C."
  (unless (consp test)
    ;; Bare place/expression treated as nonzero?
    (return-from %compile-branch
      (%compile-branch (list 'nonzero? test) jump-if-true target-lbl)))
  (let ((op (car test))
        (opn (%op-name (car test)))
        (args (cdr test)))
    (cond
      ;; (not sub)
      ((member op '(not cl:not))
       (unless (= (length args) 1)
         (%asm-error "(not ...) expects 1 test, got ~S" test))
       (%compile-branch (first args) (not jump-if-true) target-lbl))

      ;; (and t1 t2 ...)
      ((member op '(and cl:and))
       (cond
         ((null args)
          (when jump-if-true (emit-asm :jp target-lbl)))
         ((= (length args) 1)
          (%compile-branch (first args) jump-if-true target-lbl))
         (jump-if-true
          (let ((skip (%gen-local-label "AND_NO")))
            (dolist (sub (butlast args))
              (%compile-branch sub nil skip))
            (%compile-branch (car (last args)) t target-lbl)
            (emit-local-label skip)))
         (t
          (dolist (sub args)
            (%compile-branch sub nil target-lbl)))))

      ;; (or t1 t2 ...)
      ((member op '(or cl:or))
       (cond
         ((null args)
          (unless jump-if-true (emit-asm :jp target-lbl)))
         ((= (length args) 1)
          (%compile-branch (first args) jump-if-true target-lbl))
         (jump-if-true
          (dolist (sub args)
            (%compile-branch sub t target-lbl)))
         (t
          (let ((pass (%gen-local-label "OR_YES")))
            (dolist (sub (butlast args))
              (%compile-branch sub t pass))
            (%compile-branch (car (last args)) nil target-lbl)
            (emit-local-label pass)))))

      ;; (zero? x) / (nonzero? x)
      ((or (string= opn "ZERO?") (string= opn "NONZERO?"))
       (unless (= (length args) 1)
         (%asm-error "~A expects 1 operand, got ~S" op test))
       (let* ((want-zero (if (string= opn "ZERO?") jump-if-true (not jump-if-true)))
              (p (%resolve-place (first args))))
         (if (and p (= (gp-size p) 2))
             (progn
               (%emit-read-place-u16-hl p)
               (emit-asm :ld :a :h)
               (emit-asm :or :l))
             (progn
               (%compile-expr-u8 (first args))
               (emit-asm :or :a)))
         (emit-asm :jp (if want-zero :z :nz) target-lbl)))

      ;; (flag? place :flag-name)
      ((string= opn "FLAG?")
       (unless (= (length args) 2)
         (%asm-error "(flag? place flag) expects 2 operands, got ~S" test))
       (let* ((place (%resolve-place (first args) :error-p t))
              (bit (%resolve-bit-index place (second args))))
         (if (eq (gp-kind place) :io)
             (progn
               (emit-asm :ldh :a (list :ff00+ (gp-label place)))
               (emit-asm :bit bit :a))
             (progn
               (%emit-addr-place-hl place)
               (emit-asm :bit bit '(:hl))))
         (emit-asm :jp (if jump-if-true :nz :z) target-lbl)))

      ;; (bit-set? expr bit-idx)
      ((string= opn "BIT-SET?")
       (unless (= (length args) 2)
         (%asm-error "(bit-set? expr bit-idx) expects 2 operands, got ~S" test))
       (multiple-value-bind (bit ok) (%try-const-value (second args))
         (unless (and ok (integerp bit) (<= 0 bit 7))
           (%asm-error "bit-set? bit index must be constant 0..7, got ~S" (second args)))
         (%compile-expr-u8 (first args))
         (emit-asm :bit bit :a)
         (emit-asm :jp (if jump-if-true :nz :z) target-lbl)))

      ;; (state=? place :enum-kw)
      ((string= opn "STATE=?")
       (unless (= (length args) 2)
         (%asm-error "(state=? place enum-kw) expects 2 operands, got ~S" test))
       (let* ((place (%resolve-place (first args) :error-p t))
              (f (gp-field-schema place)))
         (unless f
           (%asm-error "state=? requires a typed struct or entity field, got ~S" (first args)))
         (let ((id (encode-field-value f (%unwrap-quote (second args)))))
           (%emit-read-place-u8 place)
           (emit-asm :cp id)
           (emit-asm :jp (if jump-if-true :z :nz) target-lbl))))

      ;; (button-held? :right &optional (joy-place '(:var wJoypadState)))
      ((string= opn "BUTTON-HELD?")
       (unless (<= 1 (length args) 2)
         (%asm-error "(button-held? button [joy-place]) expects 1 or 2 args, got ~S" test))
       (let ((bit (%button-bit-index (first args)))
             (joy (if (= (length args) 2) (second args) '(:var wJoypadState))))
         (%compile-expr-u8 joy)
         (emit-asm :bit bit :a)
         (emit-asm :jp (if jump-if-true :nz :z) target-lbl)))

      ;; Comparisons: = /= < <= > >=
      ((member op '(= cl:= /= cl:/= < cl:< <= cl:<= > cl:> >= cl:>=))
       (unless (= (length args) 2)
         (%asm-error "Comparison ~S expects 2 operands, got ~S" op test))
       (let* ((lhs (first args))
              (rhs (second args))
              (lp (%resolve-place lhs))
              (rp (%resolve-place rhs))
              (tf (or (and lp (gp-field-schema lp))
                      (and rp (gp-field-schema rp)))))
         (if (or (%expr-is-16bit-p lhs) (%expr-is-16bit-p rhs))
             (%compile-cmp-16-branch op lhs rhs tf jump-if-true target-lbl)
             ;; 8-bit unsigned comparison
             (ecase op
               ((= cl:=)
                (%emit-cmp-u8 lhs rhs tf)
                (emit-asm :jp (if jump-if-true :z :nz) target-lbl))
               ((/= cl:/=)
                (%emit-cmp-u8 lhs rhs tf)
                (emit-asm :jp (if jump-if-true :nz :z) target-lbl))
               ((< cl:<)
                (%emit-cmp-u8 lhs rhs tf)
                (emit-asm :jp (if jump-if-true :c :nc) target-lbl))
               ((>= cl:>=)
                (%emit-cmp-u8 lhs rhs tf)
                (emit-asm :jp (if jump-if-true :nc :c) target-lbl))
               ((> cl:>)
                ;; a > b  <=>  b < a
                (%emit-cmp-u8 rhs lhs tf)
                (emit-asm :jp (if jump-if-true :c :nc) target-lbl))
               ((<= cl:<=)
                ;; a <= b  <=>  b >= a
                (%emit-cmp-u8 rhs lhs tf)
                (emit-asm :jp (if jump-if-true :nc :c) target-lbl))))))

      (t
       ;; Any other expression treated as nonzero?
       (%compile-expr-u8 test)
       (emit-asm :or :a)
       (emit-asm :jp (if jump-if-true :nz :z) target-lbl)))))

;;; ---------------------------------------------------------------------------
;;; 5. Statement Compiler (COMPILE-GOAL-FORM, COMPILE-GOAL-BODY, GOAL)
;;; ---------------------------------------------------------------------------

(defun %compile-clamp (place min-expr max-expr)
  (let ((f (gp-field-schema place)))
    (if (= (gp-size place) 1)
        (multiple-value-bind (min-v min-ok) (%try-const-value min-expr f)
          (multiple-value-bind (max-v max-ok) (%try-const-value max-expr f)
            (unless (and min-ok max-ok)
              (%asm-error "clamp! bounds must be compile-time constants, got ~S .. ~S"
                          min-expr max-expr))
            (let ((lo (logand min-v #xFF))
                  (hi (logand max-v #xFF))
                  (chk-max (%gen-local-label "CLAMP_MAX"))
                  (store   (%gen-local-label "CLAMP_ST"))
                  (done    (%gen-local-label "CLAMP_END")))
              (%emit-read-place-u8 place)
              (emit-asm :cp lo)
              (emit-asm :jr :nc chk-max)
              (%emit-load-a-imm lo)
              (emit-asm :jr store)
              (emit-local-label chk-max)
              (emit-asm :cp hi)
              (emit-asm :jr :c done)
              (emit-asm :jr :z done)
              (%emit-load-a-imm hi)
              (emit-local-label store)
              (%emit-write-place-u8 place)
              (emit-local-label done))))
        ;; 16-bit unsigned clamp (supports :u16 and positive :fixed8.8 ranges)
        (multiple-value-bind (min-v min-ok) (%try-const-value min-expr f)
          (multiple-value-bind (max-v max-ok) (%try-const-value max-expr f)
            (unless (and min-ok max-ok)
              (%asm-error "16-bit clamp! bounds must be compile-time constants, got ~S .. ~S"
                          min-expr max-expr))
            (let* ((lo16 (logand min-v #xFFFF))
                   (hi16 (logand max-v #xFFFF))
                   (chk-max (%gen-local-label "CLAMP16_MAX"))
                   (lt-min  (%gen-local-label "CLAMP16_LO"))
                   (gt-max  (%gen-local-label "CLAMP16_HI"))
                   (done    (%gen-local-label "CLAMP16_END")))
              (%emit-read-place-u16-hl place)
              ;; Check HL < lo16
              (emit-asm :ld :a :h)
              (emit-asm :cp (logand (ash lo16 -8) #xFF))
              (emit-asm :jr :c lt-min)
              (emit-asm :jr :nz chk-max)
              (emit-asm :ld :a :l)
              (emit-asm :cp (logand lo16 #xFF))
              (emit-asm :jr :nc chk-max)
              (emit-local-label lt-min)
              (emit-asm :ld :hl lo16)
              (%emit-write-place-u16-hl place)
              (emit-asm :jr done)
              ;; Check HL > hi16  <=>  hi16 < HL
              (emit-local-label chk-max)
              (emit-asm :ld :a (logand (ash hi16 -8) #xFF))
              (emit-asm :cp :h)
              (emit-asm :jr :c gt-max)
              (emit-asm :jr :nz done)
              (emit-asm :ld :a (logand hi16 #xFF))
              (emit-asm :cp :l)
              (emit-asm :jr :nc done)
              (emit-local-label gt-max)
              (emit-asm :ld :hl hi16)
              (%emit-write-place-u16-hl place)
              (emit-local-label done)))))))

(defun %needs-far-call-p (proc-name)
  (when (and *current-program* (fboundp 'emit-far-call))
    (let ((target-sec (find-section proc-name *current-program*)))
      (when (and target-sec (eq (section-kind target-sec) :romx))
        (let ((cur-sec *current-section*))
          (or (null cur-sec)
              (not (eq (section-kind cur-sec) :romx))
              (eq (section-bank target-sec) :auto)
              (eq (section-bank cur-sec) :auto)
              (not (eql (section-bank target-sec) (section-bank cur-sec)))))))))

(defun compile-goal-form (form)
  "Compile a single GOAL statement FORM into Layer 1 SM83 IR items in *CURRENT-SECTION*.
Strictly preserves register C (entity slot index) across all operations."
  (when (null form)
    (return-from compile-goal-form (values)))
  (unless (consp form)
    (%asm-error "Invalid GOAL statement: ~S" form))
  (let ((op (car form))
        (opn (%op-name (car form)))
        (args (cdr form)))
    (cond
      ;; (progn ...)
      ((member op '(progn cl:progn))
       (compile-goal-body args))

      ;; (asm ...)
      ((string= opn "ASM")
       (eval (cons 'asm args)))

      ;; (emit-init-struct name)
      ((string= opn "EMIT-INIT-STRUCT")
       (unless (= (length args) 1)
         (%asm-error "emit-init-struct expects 1 argument, got ~S" form))
       (emit-init-struct (first args)))

      ;; (set! place expr)
      ((string= opn "SET!")
       (unless (= (length args) 2)
         (%asm-error "(set! place expr) expects 2 arguments, got ~S" form))
       (let ((place (%resolve-place (first args) :error-p t)))
         (if (= (gp-size place) 1)
             (progn
               (%compile-expr-u8 (second args) (gp-field-schema place))
               (%emit-write-place-u8 place))
             (progn
               (%compile-expr-u16 (second args) (gp-field-schema place))
               (%emit-write-place-u16-hl place)))))

      ;; (inc! place &optional (delta 1)) / (dec! place &optional (delta 1))
      ((or (string= opn "INC!") (string= opn "DEC!"))
       (unless (<= 1 (length args) 2)
         (%asm-error "~A expects 1 or 2 arguments, got ~S" op form))
       (let* ((dec-p (string= opn "DEC!"))
              (place (%resolve-place (first args) :error-p t))
              (delta-expr (if (= (length args) 2) (second args) 1))
              (f (gp-field-schema place)))
         (cond
           ;; Fast 8-bit inc/dec by 1 directly in memory via (HL)
           ((and (= (gp-size place) 1)
                 (eql delta-expr 1)
                 (not (eq (gp-kind place) :io)))
            (%emit-addr-place-hl place)
            (emit-asm (if dec-p :dec :inc) '(:hl)))
           ;; Fast 16-bit integer inc/dec by 1 (not fixed8.8)
           ((and (= (gp-size place) 2)
                 (eql delta-expr 1)
                 (not (and f (eq (field-type f) :fixed8.8))))
            (%emit-read-place-u16-hl place)
            (emit-asm (if dec-p :dec :inc) :hl)
            (%emit-write-place-u16-hl place))
           (t
            (compile-goal-form (list (if dec-p 'sub! 'add!) (first args) delta-expr))))))

      ;; (add! place expr) / (sub! place expr)
      ((or (string= opn "ADD!") (string= opn "SUB!"))
       (unless (= (length args) 2)
         (%asm-error "~A expects 2 arguments, got ~S" op form))
       (let* ((sub-p (string= opn "SUB!"))
              (place (%resolve-place (first args) :error-p t))
              (expr (list (if sub-p '- '+) (first args) (second args))))
         (if (= (gp-size place) 1)
             (progn
               (%compile-expr-u8 expr (gp-field-schema place))
               (%emit-write-place-u8 place))
             (progn
               (%compile-expr-u16 expr (gp-field-schema place))
               (%emit-write-place-u16-hl place)))))

      ;; (neg! place)
      ((string= opn "NEG!")
       (unless (= (length args) 1)
         (%asm-error "(neg! place) expects 1 argument, got ~S" form))
       (let ((place (%resolve-place (first args) :error-p t)))
         (if (= (gp-size place) 1)
             (progn
               (%emit-read-place-u8 place)
               (emit-asm :cpl)
               (emit-asm :inc :a)
               (%emit-write-place-u8 place))
             (progn
               (%emit-read-place-u16-hl place)
               (emit-asm :xor :a)
               (emit-asm :sub :l)
               (emit-asm :ld :l :a)
               (emit-asm :sbc :a :a)
               (emit-asm :sub :h)
               (emit-asm :ld :h :a)
               (%emit-write-place-u16-hl place)))))

      ;; (clamp! place min-val max-val)
      ((string= opn "CLAMP!")
       (unless (= (length args) 3)
         (%asm-error "(clamp! place min max) expects 3 arguments, got ~S" form))
       (%compile-clamp (%resolve-place (first args) :error-p t)
                       (second args) (third args)))

      ;; (set-flag! place :flag) / (clear-flag! place :flag)
      ((or (string= opn "SET-FLAG!") (string= opn "CLEAR-FLAG!"))
       (unless (= (length args) 2)
         (%asm-error "~A expects 2 arguments (place flag), got ~S" op form))
       (let* ((set-p (string= opn "SET-FLAG!"))
              (place (%resolve-place (first args) :error-p t))
              (bit (%resolve-bit-index place (second args))))
         (if (eq (gp-kind place) :io)
             (progn
               (emit-asm :ldh :a (list :ff00+ (gp-label place)))
               (emit-asm (if set-p :set :res) bit :a)
               (emit-asm :ldh (list :ff00+ (gp-label place)) :a))
             (progn
               (%emit-addr-place-hl place)
               (emit-asm (if set-p :set :res) bit '(:hl))))))

      ;; (gwhen test &body body)
      ((string= opn "GWHEN")
       (when (null args)
         (%asm-error "(gwhen test &body body) requires a test expression."))
       (let ((end-lbl (%gen-local-label "GWHEN_END")))
         (%compile-branch (first args) nil end-lbl)
         (compile-goal-body (rest args))
         (emit-local-label end-lbl)))

      ;; (gunless test &body body)
      ((string= opn "GUNLESS")
       (when (null args)
         (%asm-error "(gunless test &body body) requires a test expression."))
       (let ((end-lbl (%gen-local-label "GUNLESS_END")))
         (%compile-branch (first args) t end-lbl)
         (compile-goal-body (rest args))
         (emit-local-label end-lbl)))

      ;; (gif test then &optional else)
      ((string= opn "GIF")
       (unless (<= 2 (length args) 3)
         (%asm-error "(gif test then [else]) expects 2 or 3 arguments, got ~S" form))
       (if (= (length args) 2)
           (compile-goal-form (list 'gwhen (first args) (second args)))
           (let ((else-lbl (%gen-local-label "GIF_ELSE"))
                 (end-lbl  (%gen-local-label "GIF_END")))
             (%compile-branch (first args) nil else-lbl)
             (compile-goal-form (second args))
             (emit-asm :jp end-lbl)
             (emit-local-label else-lbl)
             (compile-goal-form (third args))
             (emit-local-label end-lbl))))

      ;; (gwhile test &body body)
      ((string= opn "GWHILE")
       (when (null args)
         (%asm-error "(gwhile test &body body) requires a test expression."))
       (let ((top-lbl (%gen-local-label "GWHILE_TOP"))
             (end-lbl (%gen-local-label "GWHILE_END")))
         (emit-local-label top-lbl)
         (%compile-branch (first args) nil end-lbl)
         (compile-goal-body (rest args))
         (emit-asm :jp top-lbl)
         (emit-local-label end-lbl)))

      ;; (gtimes (count) &body body)  (also accepts bare count)
      ((string= opn "GTIMES")
       (when (null args)
         (%asm-error "(gtimes (count) &body body) requires a count."))
       (let* ((hdr (first args))
              (count-expr (if (and (consp hdr) (= (length hdr) 1)
                                   (not (%resolve-place hdr))
                                   (not (member (car hdr) '(+ - logand logior logxor ash high16 low16))))
                              (first hdr)
                              hdr))
              (top-lbl (%gen-local-label "GTIMES_TOP"))
              (end-lbl (%gen-local-label "GTIMES_END")))
         (%compile-expr-u8 count-expr)
         (emit-asm :or :a)
         (emit-asm :jp :z end-lbl)
         (emit-local-label top-lbl)
         (emit-asm :push :af)
         (compile-goal-body (rest args))
         (emit-asm :pop :af)
         (emit-asm :dec :a)
         (emit-asm :jp :nz top-lbl)
         (emit-local-label end-lbl)))

      ;; (gcall proc-name)
      ((string= opn "GCALL")
       (unless (= (length args) 1)
         (%asm-error "(gcall proc-name) expects 1 argument, got ~S" form))
       (let ((target (%unwrap-quote (first args))))
         (if (%needs-far-call-p target)
             (funcall 'emit-far-call target)
             (emit-asm :call target))))

      ;; (go-state :state-kw)
      ((string= opn "GO-STATE")
       (unless (= (length args) 1)
         (%asm-error "(go-state state-kw) expects 1 argument, got ~S" form))
       (unless *current-entity-schema*
         (%asm-error "(go-state ~S) used outside a DEFENTITY state body." (first args)))
       (let* ((st-name (%unwrap-quote (first args)))
              (st (find-state-schema *current-entity-schema* st-name)))
         (unless st
           (%asm-error "Unknown state ~S on entity ~A (valid: ~S)"
                       st-name (entity-name *current-entity-schema*)
                       (mapcar #'state-name (entity-states *current-entity-schema*))))
         (%emit-load-a-imm (state-id st))
         (emit-asm :call (entity-go-state-label *current-entity-schema*))))

      (t
       (%asm-error "Unsupported GOAL statement: ~S" form)))))

(defun compile-goal-body (forms)
  "Compile a list of GOAL statement FORMS into *CURRENT-SECTION*."
  (dolist (f forms (values))
    (compile-goal-form f)))

(defmacro goal (&body forms)
  "Compile typed static-Lisp GOAL gameplay statements into the current CHROMA section.
Top-level (asm ...) forms expand directly so lexical variables work; all GOAL forms
are compiled identically to COMPILE-GOAL-BODY."
  `(progn
     ,@(mapcar (lambda (f)
                 (if (and (consp f) (string= (%op-name (car f)) "ASM"))
                     `(asm ,@(cdr f))
                     `(compile-goal-form ',f)))
               forms)))

;; Thin convenience macros so GOAL statements also work directly inside DEFPROC without (GOAL ...)
(defmacro %define-goal-stmt-macro (name)
  `(defmacro ,name (&rest args)
     (list 'compile-goal-form (list 'quote (cons ',name args)))))

(%define-goal-stmt-macro set!)
(%define-goal-stmt-macro inc!)
(%define-goal-stmt-macro dec!)
(%define-goal-stmt-macro add!)
(%define-goal-stmt-macro sub!)
(%define-goal-stmt-macro neg!)
(%define-goal-stmt-macro clamp!)
(%define-goal-stmt-macro set-flag!)
(%define-goal-stmt-macro clear-flag!)
(%define-goal-stmt-macro gwhen)
(%define-goal-stmt-macro gunless)
(%define-goal-stmt-macro gif)
(%define-goal-stmt-macro gwhile)
(%define-goal-stmt-macro gtimes)
(%define-goal-stmt-macro gcall)
