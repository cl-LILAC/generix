;;;; CHROMA Sharp SM83 Instruction Encoder & Assembly DSL.
;;;;
;;;; Encodes every valid Sharp SM83 primary and 0xCB-prefixed instruction into
;;;; CHROMA-INSN IR structs with exact byte encodings, lengths, T-cycle timings,
;;;; symbolic fixups, and RGBDS-compatible assembly text.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Operand Tables & Classifiers
;;; ---------------------------------------------------------------------------

(defun %asm-error (fmt &rest args)
  (error 'chroma-assembly-error :format-control fmt :format-arguments args))

(defparameter *reg8-names*  #("b" "c" "d" "e" "h" "l" "[hl]" "a"))
(defparameter *rp-names*    #("bc" "de" "hl" "sp"))
(defparameter *rp2-names*   #("bc" "de" "hl" "af"))
(defparameter *cc-names*    #("nz" "z" "nc" "c"))
(defparameter *alu-names*   #("add a, " "adc a, " "sub " "sbc a, " "and " "xor " "or " "cp "))
(defparameter *cb-rot-names* #("rlc" "rrc" "rl" "rr" "sla" "sra" "swap" "srl"))

(defparameter *indirect-tags*
  '(:hl :bc :de :hl+ :hli :hl- :hld :c :ff00+c :@ :ff00+ :sp+))

(defun %reg8-index (op)
  (case op
    (:b 0) (:c 1) (:d 2) (:e 3) (:h 4) (:l 5) (:a 7)
    (otherwise nil)))

(defun %hl-indirect-p (op)
  (and (consp op) (eq (car op) :hl) (null (cdr op))))

(defun %reg8-or-hl-index (op)
  (if (%hl-indirect-p op) 6 (%reg8-index op)))

(defun %rp-index (op)
  (case op (:bc 0) (:de 1) (:hl 2) (:sp 3) (otherwise nil)))

(defun %rp2-index (op)
  (case op (:bc 0) (:de 1) (:hl 2) (:af 3) (otherwise nil)))

(defun %cc-index (op)
  (case op (:nz 0) (:z 1) (:nc 2) (:c 3) (otherwise nil)))

(defun %bc-indirect-p (op)
  (and (consp op) (eq (car op) :bc) (null (cdr op))))

(defun %de-indirect-p (op)
  (and (consp op) (eq (car op) :de) (null (cdr op))))

(defun %hli-indirect-p (op)
  (and (consp op) (member (car op) '(:hl+ :hli)) (null (cdr op))))

(defun %hld-indirect-p (op)
  (and (consp op) (member (car op) '(:hl- :hld)) (null (cdr op))))

(defun %c-indirect-p (op)
  (and (consp op) (member (car op) '(:c :ff00+c)) (null (cdr op))))

(defun %at-indirect-p (op)
  (and (consp op) (eq (car op) :@) (consp (cdr op)) (null (cddr op))))

(defun %ff00-indirect-p (op)
  (and (consp op) (eq (car op) :ff00+) (consp (cdr op)) (null (cddr op))))

(defun %sp-plus-p (op)
  (and (consp op) (eq (car op) :sp+) (consp (cdr op)) (null (cddr op))))

(defun %immediate-expr-p (op)
  "True when OP is a valid integer or symbolic CHROMA expression (not a register/indirect/flag)."
  (cond
    ((integerp op) t)
    ((stringp op) t)
    ((eq op :@) t)
    ((or (null op) (eq op t) (keywordp op)) nil)
    ((symbolp op) t)
    ((consp op) (not (member (car op) *indirect-tags*)))
    (t nil)))

;;; ---------------------------------------------------------------------------
;;; 2. RGBDS Text Formatting Helpers
;;; ---------------------------------------------------------------------------

(defun %format-expr-text (expr &key (width 16) signed)
  (cond
    ((integerp expr)
     (cond
       (signed
        (if (< expr 0)
            (format nil "-$~2,'0X" (- expr))
            (format nil "+$~2,'0X" expr)))
       ((= width 8)
        (format nil "$~2,'0X" (logand expr #xFF)))
       (t
        (format nil "$~4,'0X" (logand expr #xFFFF)))))
    ((eq expr :@) "@")
    ((stringp expr) expr)
    ((symbolp expr) (symbol-name expr))
    ((consp expr)
     (let ((op (car expr))
           (args (cdr expr)))
       (case op
         ((bank :bank) (format nil "BANK(~A)" (%format-expr-text (first args))))
         ((low :low)   (format nil "LOW(~A)" (%format-expr-text (first args))))
         ((high :high) (format nil "HIGH(~A)" (%format-expr-text (first args))))
         ((+ cl:+ - cl:- * cl:* / cl:/ logand logior logxor)
          (let ((sym (case op
                       ((+ cl:+) "+") ((- cl:-) "-") ((* cl:*) "*") ((/ cl:/) "/")
                       (logand "&") (logior "|") (logxor "^"))))
            (if (and (member op '(- cl:-)) (= (length args) 1))
                (format nil "(-~A)" (%format-expr-text (first args)))
                (format nil "(~{~A~^ ~A ~})"
                        (loop for a in args
                              for first-p = t then nil
                              unless first-p collect sym
                              collect (%format-expr-text a))))))
         (otherwise (princ-to-string expr)))))
    (t (princ-to-string expr))))

(defun %format-ff00-text (expr)
  (if (integerp expr)
      (format nil "[$FF~2,'0X]" (logand expr #xFF))
      (format nil "[~A]" (%format-expr-text expr))))

;;; ---------------------------------------------------------------------------
;;; 3. Immediate / Fixup Resolution Helpers
;;; ---------------------------------------------------------------------------

(defun %resolve-u8 (expr offset)
  (cond
    ((integerp expr)
     (unless (<= -128 expr 255)
       (%asm-error "8-bit immediate ~D out of range (-128..255)." expr))
     (values (logand expr #xFF) nil))
    ((%immediate-expr-p expr)
     (values 0 (make-chroma-fixup :kind :u8 :offset offset :expr expr :origin-delta 0)))
    (t
     (%asm-error "Invalid 8-bit immediate operand: ~S" expr))))

(defun %resolve-s8 (expr offset)
  (cond
    ((integerp expr)
     (unless (<= -128 expr 127)
       (%asm-error "Signed 8-bit immediate ~D out of range (-128..127)." expr))
     (values (logand expr #xFF) nil))
    ((%immediate-expr-p expr)
     (values 0 (make-chroma-fixup :kind :u8 :offset offset :expr expr :origin-delta 0)))
    (t
     (%asm-error "Invalid signed 8-bit operand: ~S" expr))))

(defun %resolve-u16 (expr offset)
  (cond
    ((integerp expr)
     (unless (<= -32768 expr #xFFFF)
       (%asm-error "16-bit immediate ~D out of range (0..$FFFF)." expr))
     (values (logand expr #xFF) (logand (ash expr -8) #xFF) nil))
    ((%immediate-expr-p expr)
     (values 0 0 (make-chroma-fixup :kind :u16 :offset offset :expr expr :origin-delta 0)))
    (t
     (%asm-error "Invalid 16-bit immediate operand: ~S" expr))))

(defun %resolve-ff00+n (expr offset)
  (cond
    ((integerp expr)
     (unless (or (<= 0 expr #xFF) (<= #xFF00 expr #xFFFF))
       (%asm-error "High-RAM LDH offset $~X out of range ($00..$FF or $FF00..$FFFF)." expr))
     (values (logand expr #xFF) nil))
    ((%immediate-expr-p expr)
     (values 0 (make-chroma-fixup :kind :ff00+n :offset offset :expr expr :origin-delta 0)))
    (t
     (%asm-error "Invalid high-RAM LDH operand: ~S" expr))))

(defun %resolve-jr-rel (expr offset)
  (cond
    ((integerp expr)
     (unless (<= -128 expr 127)
       (%asm-error "JR relative displacement ~D out of range (-128..127)." expr))
     (values (logand expr #xFF) nil))
    ((%immediate-expr-p expr)
     (values 0 (make-chroma-fixup :kind :s8-rel :offset offset :expr expr :origin-delta 2)))
    (t
     (%asm-error "Invalid JR target operand: ~S" expr))))

;;; ---------------------------------------------------------------------------
;;; 4. Core SM83 Instruction Encoder
;;; ---------------------------------------------------------------------------

(defun %mk-insn (op operands bytes cycles asm-text &optional fixup)
  (make-chroma-insn :op op
                    :operands operands
                    :bytes bytes
                    :size (length bytes)
                    :cycles cycles
                    :fixup fixup
                    :asm-text asm-text))

(defun %encode-ld (operands)
  (unless (= (length operands) 2)
    (%asm-error "LD requires exactly 2 operands, got ~S." operands))
  (let ((dst (first operands))
        (src (second operands)))
    (cond
      ;; Reject LD (HL), (HL) which would collide with HALT ($76)
      ((and (%hl-indirect-p dst) (%hl-indirect-p src))
       (%asm-error "Invalid instruction (LD (:HL) (:HL)); use HALT ($76) explicitly."))

      ;; LD SP, HL
      ((and (eq dst :sp) (eq src :hl))
       (%mk-insn :ld operands (vector #xF9) 8 "ld sp, hl"))

      ;; LD HL, SP+e8
      ((and (eq dst :hl) (%sp-plus-p src))
       (let ((expr (second src)))
         (multiple-value-bind (b1 fix) (%resolve-s8 expr 1)
           (%mk-insn :ld operands (vector #xF8 b1) 12
                     (format nil "ld hl, sp~A"
                             (if (integerp expr)
                                 (%format-expr-text expr :signed t)
                                 (format nil "+~A" (%format-expr-text expr))))
                     fix))))

      ;; LD (nn), SP
      ((and (%at-indirect-p dst) (eq src :sp))
       (let ((expr (second dst)))
         (multiple-value-bind (lo hi fix) (%resolve-u16 expr 1)
           (%mk-insn :ld operands (vector #x08 lo hi) 20
                     (format nil "ld [~A], sp" (%format-expr-text expr))
                     fix))))

      ;; LD A, (BC)/(DE)/(HL+)/(HL-)/(C)/(nn)/(ff00+n)
      ((and (eq dst :a) (%bc-indirect-p src))
       (%mk-insn :ld operands (vector #x0A) 8 "ld a, [bc]"))
      ((and (eq dst :a) (%de-indirect-p src))
       (%mk-insn :ld operands (vector #x1A) 8 "ld a, [de]"))
      ((and (eq dst :a) (%hli-indirect-p src))
       (%mk-insn :ld operands (vector #x2A) 8 "ld a, [hl+]"))
      ((and (eq dst :a) (%hld-indirect-p src))
       (%mk-insn :ld operands (vector #x3A) 8 "ld a, [hl-]"))
      ((and (eq dst :a) (%c-indirect-p src))
       (%mk-insn :ld operands (vector #xF2) 8 "ldh a, [c]"))
      ((and (eq dst :a) (%at-indirect-p src))
       (let ((expr (second src)))
         (multiple-value-bind (lo hi fix) (%resolve-u16 expr 1)
           (%mk-insn :ld operands (vector #xFA lo hi) 16
                     (format nil "ld a, [~A]" (%format-expr-text expr))
                     fix))))
      ((and (eq dst :a) (%ff00-indirect-p src))
       (let ((expr (second src)))
         (multiple-value-bind (b1 fix) (%resolve-ff00+n expr 1)
           (%mk-insn :ld operands (vector #xF0 b1) 12
                     (format nil "ldh a, ~A" (%format-ff00-text expr))
                     fix))))

      ;; LD (BC)/(DE)/(HL+)/(HL-)/(C)/(nn)/(ff00+n), A
      ((and (%bc-indirect-p dst) (eq src :a))
       (%mk-insn :ld operands (vector #x02) 8 "ld [bc], a"))
      ((and (%de-indirect-p dst) (eq src :a))
       (%mk-insn :ld operands (vector #x12) 8 "ld [de], a"))
      ((and (%hli-indirect-p dst) (eq src :a))
       (%mk-insn :ld operands (vector #x22) 8 "ld [hl+], a"))
      ((and (%hld-indirect-p dst) (eq src :a))
       (%mk-insn :ld operands (vector #x32) 8 "ld [hl-], a"))
      ((and (%c-indirect-p dst) (eq src :a))
       (%mk-insn :ld operands (vector #xE2) 8 "ldh [c], a"))
      ((and (%at-indirect-p dst) (eq src :a))
       (let ((expr (second dst)))
         (multiple-value-bind (lo hi fix) (%resolve-u16 expr 1)
           (%mk-insn :ld operands (vector #xEA lo hi) 16
                     (format nil "ld [~A], a" (%format-expr-text expr))
                     fix))))
      ((and (%ff00-indirect-p dst) (eq src :a))
       (let ((expr (second dst)))
         (multiple-value-bind (b1 fix) (%resolve-ff00+n expr 1)
           (%mk-insn :ld operands (vector #xE0 b1) 12
                     (format nil "ldh ~A, a" (%format-ff00-text expr))
                     fix))))

      ;; LD r8/(HL), r8/(HL)
      ((and (%reg8-or-hl-index dst) (%reg8-or-hl-index src))
       (let ((di (%reg8-or-hl-index dst))
             (si (%reg8-or-hl-index src)))
         (%mk-insn :ld operands
                   (vector (logior #x40 (ash di 3) si))
                   (if (or (= di 6) (= si 6)) 8 4)
                   (format nil "ld ~A, ~A" (svref *reg8-names* di) (svref *reg8-names* si)))))

      ;; LD r8/(HL), n8
      ((and (%reg8-or-hl-index dst) (%immediate-expr-p src))
       (let ((di (%reg8-or-hl-index dst)))
         (multiple-value-bind (b1 fix) (%resolve-u8 src 1)
           (%mk-insn :ld operands
                     (vector (logior #x06 (ash di 3)) b1)
                     (if (= di 6) 12 8)
                     (format nil "ld ~A, ~A" (svref *reg8-names* di)
                             (%format-expr-text src :width 8))
                     fix))))

      ;; LD r16, nn
      ((and (%rp-index dst) (%immediate-expr-p src))
       (let ((p (%rp-index dst)))
         (multiple-value-bind (lo hi fix) (%resolve-u16 src 1)
           (%mk-insn :ld operands
                     (vector (logior #x01 (ash p 4)) lo hi)
                     12
                     (format nil "ld ~A, ~A" (svref *rp-names* p)
                             (%format-expr-text src :width 16))
                     fix))))

      (t
       (%asm-error "Invalid LD operands: ~S" operands)))))

(defun %encode-ldh (operands)
  (unless (= (length operands) 2)
    (%asm-error "LDH requires exactly 2 operands, got ~S." operands))
  (let ((dst (first operands))
        (src (second operands)))
    (cond
      ((and (eq dst :a) (%c-indirect-p src))
       (%mk-insn :ldh operands (vector #xF2) 8 "ldh a, [c]"))
      ((and (%c-indirect-p dst) (eq src :a))
       (%mk-insn :ldh operands (vector #xE2) 8 "ldh [c], a"))
      ((and (eq dst :a) (or (%ff00-indirect-p src) (%at-indirect-p src)))
       (let ((expr (second src)))
         (multiple-value-bind (b1 fix) (%resolve-ff00+n expr 1)
           (%mk-insn :ldh operands (vector #xF0 b1) 12
                     (format nil "ldh a, ~A" (%format-ff00-text expr))
                     fix))))
      ((and (or (%ff00-indirect-p dst) (%at-indirect-p dst)) (eq src :a))
       (let ((expr (second dst)))
         (multiple-value-bind (b1 fix) (%resolve-ff00+n expr 1)
           (%mk-insn :ldh operands (vector #xE0 b1) 12
                     (format nil "ldh ~A, a" (%format-ff00-text expr))
                     fix))))
      (t
       (%asm-error "Invalid LDH operands: ~S" operands)))))

(defun %encode-alu (op alu-idx operands)
  (cond
    ;; ADD HL, r16
    ((and (= alu-idx 0) (= (length operands) 2)
          (eq (first operands) :hl) (%rp-index (second operands)))
     (let ((p (%rp-index (second operands))))
       (%mk-insn op operands (vector (logior #x09 (ash p 4))) 8
                 (format nil "add hl, ~A" (svref *rp-names* p)))))
    ;; ADD SP, e8
    ((and (= alu-idx 0) (= (length operands) 2)
          (eq (first operands) :sp) (%immediate-expr-p (second operands)))
     (let ((expr (second operands)))
       (multiple-value-bind (b1 fix) (%resolve-s8 expr 1)
         (%mk-insn op operands (vector #xE8 b1) 16
                   (format nil "add sp, ~A" (%format-expr-text expr :signed t))
                   fix))))
    ;; 8-bit ALU: (op rhs) or (op :a rhs)
    (t
     (let ((rhs (cond
                  ((= (length operands) 1) (first operands))
                  ((and (= (length operands) 2) (eq (first operands) :a)) (second operands))
                  (t (%asm-error "Invalid ~A operands: ~S" op operands)))))
       (let ((z (%reg8-or-hl-index rhs)))
         (cond
           (z
            (%mk-insn op operands
                      (vector (logior #x80 (ash alu-idx 3) z))
                      (if (= z 6) 8 4)
                      (format nil "~A~A" (svref *alu-names* alu-idx) (svref *reg8-names* z))))
           ((%immediate-expr-p rhs)
            (multiple-value-bind (b1 fix) (%resolve-u8 rhs 1)
              (%mk-insn op operands
                        (vector (logior #xC6 (ash alu-idx 3)) b1)
                        8
                        (format nil "~A~A" (svref *alu-names* alu-idx)
                                (%format-expr-text rhs :width 8))
                        fix)))
           (t
            (%asm-error "Invalid ~A operand: ~S" op rhs))))))))

(defun %encode-inc-dec (op dec-p operands)
  (unless (= (length operands) 1)
    (%asm-error "~A requires exactly 1 operand, got ~S." op operands))
  (let* ((arg (first operands))
         (mnem (if dec-p "dec" "inc"))
         (y (%reg8-or-hl-index arg))
         (p (%rp-index arg)))
    (cond
      (y
       (%mk-insn op operands
                 (vector (logior (if dec-p #x05 #x04) (ash y 3)))
                 (if (= y 6) 12 4)
                 (format nil "~A ~A" mnem (svref *reg8-names* y))))
      (p
       (%mk-insn op operands
                 (vector (logior (if dec-p #x0B #x03) (ash p 4)))
                 8
                 (format nil "~A ~A" mnem (svref *rp-names* p))))
      (t
       (%asm-error "Invalid ~A operand: ~S" op arg)))))

(defun %encode-push-pop (op push-p operands)
  (unless (= (length operands) 1)
    (%asm-error "~A requires exactly 1 operand, got ~S." op operands))
  (let* ((arg (first operands))
         (p (%rp2-index arg)))
    (unless p
      (%asm-error "Invalid ~A register ~S (must be :bc, :de, :hl, or :af)." op arg))
    (%mk-insn op operands
              (vector (logior (if push-p #xC5 #xC1) (ash p 4)))
              (if push-p 16 12)
              (format nil "~A ~A" (if push-p "push" "pop") (svref *rp2-names* p)))))

(defun %encode-jp (operands)
  (cond
    ((and (= (length operands) 1)
          (or (eq (first operands) :hl) (%hl-indirect-p (first operands))))
     (%mk-insn :jp operands (vector #xE9) 4 "jp hl"))
    ((and (= (length operands) 1) (%immediate-expr-p (first operands)))
     (let ((expr (first operands)))
       (multiple-value-bind (lo hi fix) (%resolve-u16 expr 1)
         (%mk-insn :jp operands (vector #xC3 lo hi) 16
                   (format nil "jp ~A" (%format-expr-text expr))
                   fix))))
    ((and (= (length operands) 2)
          (%cc-index (first operands))
          (%immediate-expr-p (second operands)))
     (let ((cc (%cc-index (first operands)))
           (expr (second operands)))
       (multiple-value-bind (lo hi fix) (%resolve-u16 expr 1)
         (%mk-insn :jp operands (vector (logior #xC2 (ash cc 3)) lo hi) 16
                   (format nil "jp ~A, ~A" (svref *cc-names* cc) (%format-expr-text expr))
                   fix))))
    (t
     (%asm-error "Invalid JP operands: ~S" operands))))

(defun %encode-jr (operands)
  (cond
    ((and (= (length operands) 1) (%immediate-expr-p (first operands)))
     (let ((expr (first operands)))
       (multiple-value-bind (b1 fix) (%resolve-jr-rel expr 1)
         (%mk-insn :jr operands (vector #x18 b1) 12
                   (format nil "jr ~A"
                           (if (integerp expr)
                               (%format-expr-text expr :signed t)
                               (%format-expr-text expr)))
                   fix))))
    ((and (= (length operands) 2)
          (%cc-index (first operands))
          (%immediate-expr-p (second operands)))
     (let ((cc (%cc-index (first operands)))
           (expr (second operands)))
       (multiple-value-bind (b1 fix) (%resolve-jr-rel expr 1)
         (%mk-insn :jr operands (vector (logior #x20 (ash cc 3)) b1) 12
                   (format nil "jr ~A, ~A" (svref *cc-names* cc)
                           (if (integerp expr)
                               (%format-expr-text expr :signed t)
                               (%format-expr-text expr)))
                   fix))))
    (t
     (%asm-error "Invalid JR operands: ~S" operands))))

(defun %encode-call (op operands)
  (cond
    ((and (= (length operands) 1) (%immediate-expr-p (first operands)))
     (let ((expr (first operands)))
       (multiple-value-bind (lo hi fix) (%resolve-u16 expr 1)
         (%mk-insn op operands (vector #xCD lo hi) 24
                   (format nil "call ~A" (%format-expr-text expr))
                   fix))))
    ((and (= (length operands) 2)
          (%cc-index (first operands))
          (%immediate-expr-p (second operands)))
     (let ((cc (%cc-index (first operands)))
           (expr (second operands)))
       (multiple-value-bind (lo hi fix) (%resolve-u16 expr 1)
         (%mk-insn op operands (vector (logior #xC4 (ash cc 3)) lo hi) 24
                   (format nil "call ~A, ~A" (svref *cc-names* cc) (%format-expr-text expr))
                   fix))))
    (t
     (%asm-error "Invalid CALL operands: ~S" operands))))

(defun %encode-ret (operands)
  (cond
    ((null operands)
     (%mk-insn :ret nil (vector #xC9) 16 "ret"))
    ((and (= (length operands) 1) (%cc-index (first operands)))
     (let ((cc (%cc-index (first operands))))
       (%mk-insn :ret operands (vector (logior #xC0 (ash cc 3))) 20
                 (format nil "ret ~A" (svref *cc-names* cc)))))
    (t
     (%asm-error "Invalid RET operands: ~S" operands))))

(defun %encode-rst (operands)
  (unless (= (length operands) 1)
    (%asm-error "RST requires exactly 1 operand, got ~S." operands))
  (let ((vec (first operands)))
    (unless (and (integerp vec) (<= 0 vec #x38) (zerop (logand vec #x07)))
      (%asm-error "Invalid RST vector ~S (must be $00/$08/$10/$18/$20/$28/$30/$38)." vec))
    (%mk-insn :rst operands (vector (logior #xC7 vec)) 16
              (format nil "rst $~2,'0X" vec))))

(defun %encode-cb-rot (op rot-idx operands)
  (unless (= (length operands) 1)
    (%asm-error "~A requires exactly 1 operand, got ~S." op operands))
  (let ((z (%reg8-or-hl-index (first operands))))
    (unless z
      (%asm-error "Invalid ~A operand: ~S" op (first operands)))
    (%mk-insn op operands
              (vector #xCB (logior (ash rot-idx 3) z))
              (if (= z 6) 16 8)
              (format nil "~A ~A" (svref *cb-rot-names* rot-idx) (svref *reg8-names* z)))))

(defun %encode-cb-bit (op base mnem hl-cycles operands)
  (unless (= (length operands) 2)
    (%asm-error "~A requires exactly 2 operands (bit reg), got ~S." op operands))
  (let ((bit (first operands))
        (z (%reg8-or-hl-index (second operands))))
    (unless (and (integerp bit) (<= 0 bit 7))
      (%asm-error "Invalid ~A bit index ~S (must be integer 0..7)." op bit))
    (unless z
      (%asm-error "Invalid ~A target register: ~S" op (second operands)))
    (%mk-insn op operands
              (vector #xCB (logior base (ash bit 3) z))
              (if (= z 6) hl-cycles 8)
              (format nil "~A ~D, ~A" mnem bit (svref *reg8-names* z)))))

(defun %normalize-op-keyword (op)
  (cond
    ((keywordp op) op)
    ((symbolp op) (intern (string-upcase (symbol-name op)) :keyword))
    ((stringp op) (intern (string-upcase op) :keyword))
    (t (%asm-error "Invalid SM83 opcode designator: ~S" op))))

(defun %expect-no-operands (op operands)
  (when operands
    (%asm-error "~A takes no operands, got ~S." op operands)))

(defun encode-sm83 (op &rest operands)
  "Encode Sharp SM83 instruction OP with OPERANDS into a CHROMA-INSN struct.
Signals CHROMA-ASSEMBLY-ERROR on invalid opcodes or operand combinations."
  (let ((k (%normalize-op-keyword op)))
    (case k
      ;; Loads
      (:ld         (%encode-ld operands))
      (:ldh        (%encode-ldh operands))
      (:ld-hl-sp+
       (unless (= (length operands) 1)
         (%asm-error "LD-HL-SP+ requires 1 signed 8-bit operand, got ~S." operands))
       (%encode-ld (list :hl (list :sp+ (first operands)))))

      ;; Stack
      ((:push :push-r) (%encode-push-pop :push t operands))
      ((:pop  :pop-r)  (%encode-push-pop :pop nil operands))

      ;; ALU
      (:add         (%encode-alu :add 0 operands))
      (:adc         (%encode-alu :adc 1 operands))
      (:sub         (%encode-alu :sub 2 operands))
      (:sbc         (%encode-alu :sbc 3 operands))
      ((:and :and-a) (%encode-alu :and 4 operands))
      ((:xor :xor-a) (%encode-alu :xor 5 operands))
      ((:or  :or-a)  (%encode-alu :or  6 operands))
      ((:cp  :cp-a)  (%encode-alu :cp  7 operands))

      ;; Inc / Dec
      (:inc         (%encode-inc-dec :inc nil operands))
      (:dec         (%encode-inc-dec :dec t operands))

      ;; Zero-operand misc & accumulator rotates
      (:nop   (%expect-no-operands :nop operands)  (%mk-insn :nop nil (vector #x00) 4 "nop"))
      (:rlca  (%expect-no-operands :rlca operands) (%mk-insn :rlca nil (vector #x07) 4 "rlca"))
      (:rrca  (%expect-no-operands :rrca operands) (%mk-insn :rrca nil (vector #x0F) 4 "rrca"))
      (:stop
       (unless (or (null operands) (equal operands '(0)))
         (%asm-error "STOP takes no operands (or 0), got ~S." operands))
       (%mk-insn :stop operands (vector #x10 #x00) 4 "stop"))
      (:rla   (%expect-no-operands :rla operands)  (%mk-insn :rla nil (vector #x17) 4 "rla"))
      (:rra   (%expect-no-operands :rra operands)  (%mk-insn :rra nil (vector #x1F) 4 "rra"))
      (:daa   (%expect-no-operands :daa operands)  (%mk-insn :daa nil (vector #x27) 4 "daa"))
      (:cpl   (%expect-no-operands :cpl operands)  (%mk-insn :cpl nil (vector #x2F) 4 "cpl"))
      (:scf   (%expect-no-operands :scf operands)  (%mk-insn :scf nil (vector #x37) 4 "scf"))
      (:ccf   (%expect-no-operands :ccf operands)  (%mk-insn :ccf nil (vector #x3F) 4 "ccf"))
      (:halt  (%expect-no-operands :halt operands) (%mk-insn :halt nil (vector #x76) 4 "halt"))
      (:reti  (%expect-no-operands :reti operands) (%mk-insn :reti nil (vector #xD9) 16 "reti"))
      (:di    (%expect-no-operands :di operands)   (%mk-insn :di nil (vector #xF3) 4 "di"))
      (:ei    (%expect-no-operands :ei operands)   (%mk-insn :ei nil (vector #xFB) 4 "ei"))

      ;; Control flow
      (:jp             (%encode-jp operands))
      (:jr             (%encode-jr operands))
      ((:call :call-sub) (%encode-call :call operands))
      (:ret            (%encode-ret operands))
      (:rst            (%encode-rst operands))

      ;; CB-prefixed rotates / shifts / bit operations
      (:rlc  (%encode-cb-rot :rlc  0 operands))
      (:rrc  (%encode-cb-rot :rrc  1 operands))
      (:rl   (%encode-cb-rot :rl   2 operands))
      (:rr   (%encode-cb-rot :rr   3 operands))
      (:sla  (%encode-cb-rot :sla  4 operands))
      (:sra  (%encode-cb-rot :sra  5 operands))
      (:swap (%encode-cb-rot :swap 6 operands))
      (:srl  (%encode-cb-rot :srl  7 operands))

      ((:bit :bit-op) (%encode-cb-bit :bit #x40 "bit" 12 operands))
      ((:res :res-op) (%encode-cb-bit :res #x80 "res" 16 operands))
      ((:set :set-op) (%encode-cb-bit :set #xC0 "set" 16 operands))

      (otherwise
       (%asm-error "Unknown Sharp SM83 instruction: ~S" op)))))

;;; ---------------------------------------------------------------------------
;;; 5. Section Emitters (Instructions, Data, Labels, Padding)
;;; ---------------------------------------------------------------------------

(defun emit-asm (op &rest operands)
  "Encode OP with OPERANDS via ENCODE-SM83 and emit into *CURRENT-SECTION*."
  (emit-item (apply #'encode-sm83 op operands)))

(defun emit-bytes (&rest values)
  "Emit raw bytes (accepting integers, byte vectors/lists, and ASCII strings) into *CURRENT-SECTION*."
  (let ((acc (make-array 16 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (labels ((push-val (v)
               (etypecase v
                 (integer
                  (vector-push-extend (logand v #xFF) acc))
                 (string
                  (loop for ch across v do (vector-push-extend (logand (char-code ch) #xFF) acc)))
                 (vector
                  (loop for elem across v do (push-val elem)))
                 (list
                  (dolist (elem v) (push-val elem))))))
      (dolist (v values)
        (push-val v)))
    (let ((vec (make-array (length acc) :element-type '(unsigned-byte 8))))
      (replace vec acc)
      (emit-item (make-chroma-bytes :data vec)))))

(defun emit-word (expr)
  "Emit a 16-bit little-endian integer or symbolic expression into *CURRENT-SECTION*."
  (emit-item (make-chroma-word :expr expr)))

(defun emit-words (&rest exprs)
  "Emit one or more 16-bit words into *CURRENT-SECTION*."
  (mapcar #'emit-word exprs))

(defun emit-space (count &optional (fill 0))
  "Reserve COUNT bytes filled with FILL in *CURRENT-SECTION*."
  (unless (and (integerp count) (>= count 0))
    (%asm-error "emit-space count must be a non-negative integer, got ~S." count))
  (emit-item (make-chroma-space :count count :fill (logand fill #xFF))))

(defun emit-align (boundary &optional (fill 0))
  "Align the current offset in *CURRENT-SECTION* to BOUNDARY bytes."
  (unless (and (integerp boundary) (plusp boundary))
    (%asm-error "emit-align boundary must be a positive integer, got ~S." boundary))
  (emit-item (make-chroma-align :boundary boundary :fill (logand fill #xFF))))

(defun emit-label (name)
  "Emit a global label (or local label if NAME starts with '.') into *CURRENT-SECTION*."
  (let ((s (normalize-symbol-name name)))
    (when (and (plusp (length s)) (char= (char s 0) #\.))
      (return-from emit-label (emit-local-label s)))
    (when *current-program*
      (setf (%program-last-parent-label *current-program*) s))
    (emit-item (make-chroma-label :name s :local-p nil :parent nil))))

(defun emit-local-label (name)
  "Emit a local label scoped to the most recent global label in *CURRENT-PROGRAM*."
  (let* ((raw (normalize-symbol-name name))
         (s (if (and (plusp (length raw)) (char= (char raw 0) #\.))
                raw
                (concatenate 'string "." raw)))
         (parent (and *current-program* (%program-last-parent-label *current-program*))))
    (emit-item (make-chroma-label :name s :local-p t :parent parent))))

(defun %current-section-byte-offset (&optional (section *current-section*))
  "Compute the current byte offset within SECTION (assuming base 0 or fixed-address)."
  (unless section
    (%asm-error "No active CHROMA section for computing byte offset."))
  (let ((base (or (section-fixed-address section) 0))
        (off 0))
    (loop for item across (section-items section)
          do (etypecase item
               (chroma-label nil)
               (chroma-insn  (incf off (insn-size item)))
               (chroma-bytes (incf off (length (bytes-data item))))
               (chroma-word  (incf off 2))
               (chroma-space (incf off (space-count item)))
               (chroma-align
                (let* ((b (max 1 (align-boundary item)))
                       (rem (mod (+ base off) b)))
                  (unless (zerop rem)
                    (incf off (- b rem)))))))
    off))

(defun %emit-org-pad (target-address &optional (fill 0))
  (unless *current-section*
    (%asm-error "No active CHROMA section for org-pad."))
  (let* ((base (or (section-fixed-address *current-section*) 0))
         (cur (+ base (%current-section-byte-offset *current-section*)))
         (delta (- target-address cur)))
    (when (< delta 0)
      (%asm-error "org-pad target $~4,'0X is behind current address $~4,'0X."
                  target-address cur))
    (when (plusp delta)
      (emit-space delta fill))))

;;; ---------------------------------------------------------------------------
;;; 6. Ergonomic Operand & Expression Compiler for DSL Macros
;;; ---------------------------------------------------------------------------

(defun %chroma-runtime-expr (op &rest args)
  "Fold integer-only CHROMA arithmetic at build time; preserve symbolic trees for the linker."
  (cond
    ((member op '(bank :bank))
     (list 'bank (first args)))
    ((every #'integerp args)
     (eval-chroma-expr (cons op args) nil))
    (t
     (cons op args))))

(defun %lexical-var-p (sym env)
  (declare (ignorable sym env))
  #+sbcl
  (and env
       (ignore-errors
        (not (null (assoc sym (sb-c::lexenv-vars env))))))
  #-sbcl
  nil)

(defun %compile-chroma-expr (form env)
  "Compile an assembly operand expression FORM in lexical ENV.
Constants, lexical variables, special variables, and arbitrary Lisp calls evaluate normally;
unbound symbols and compound CHROMA expressions build link-time expression trees."
  (cond
    ((or (integerp form) (stringp form) (keywordp form)) form)
    ((and (consp form) (eq (car form) 'quote)) form)
    ((symbolp form)
     (cond
       ((or (null form) (eq form t)) form)
       ((char= (char (symbol-name form) 0) #\.) `',form)
       ((constantp form env) form)
       ((%lexical-var-p form env) form)
       ((boundp form) form)
       (t `',form)))
    ((consp form)
     (let ((op (car form))
           (args (cdr form)))
       (cond
         ((member op '(bank :bank))
          `(list 'bank ,(%compile-chroma-expr (first args) env)))
         ((member op '(low :low high :high + - * / mod logand logior logxor ash << >>))
          `(%chroma-runtime-expr ',op ,@(mapcar (lambda (a) (%compile-chroma-expr a env)) args)))
         (t
          ;; Arbitrary Lisp form (e.g. function call, aref, etc.)
          form))))
    (t form)))

(defun %compile-sm83-operand (form env)
  "Compile a single SM83 operand FORM for mnemonic macros."
  (cond
    ((or (integerp form) (stringp form) (keywordp form)) form)
    ((and (consp form) (eq (car form) 'quote)) form)
    ((and (consp form) (member (car form) '(:hl :bc :de :hl+ :hli :hl- :hld :c :ff00+c))
          (null (cdr form)))
     `',form)
    ((and (consp form) (member (car form) '(:@ :ff00+ :sp+))
          (consp (cdr form)) (null (cddr form)))
     `(list ,(car form) ,(%compile-chroma-expr (second form) env)))
    (t
     (%compile-chroma-expr form env))))

;;; ---------------------------------------------------------------------------
;;; 7. Exported Mnemonic & Data Convenience Macros + (ASM ...) DSL
;;; ---------------------------------------------------------------------------

(defmacro %define-mnemonic-macro (macro-name op-kw)
  `(defmacro ,macro-name (&rest operands &environment env)
     (list* 'emit-asm ',op-kw
            (mapcar (lambda (o) (%compile-sm83-operand o env)) operands))))

(%define-mnemonic-macro ld        :ld)
(%define-mnemonic-macro ldh       :ldh)
(%define-mnemonic-macro ld-hl-sp+ :ld-hl-sp+)
(%define-mnemonic-macro push-r    :push)
(%define-mnemonic-macro pop-r     :pop)
(%define-mnemonic-macro add       :add)
(%define-mnemonic-macro adc       :adc)
(%define-mnemonic-macro sub       :sub)
(%define-mnemonic-macro sbc       :sbc)
(%define-mnemonic-macro and-a     :and)
(%define-mnemonic-macro xor-a     :xor)
(%define-mnemonic-macro or-a      :or)
(%define-mnemonic-macro cp-a      :cp)
(%define-mnemonic-macro inc       :inc)
(%define-mnemonic-macro dec       :dec)
(%define-mnemonic-macro daa       :daa)
(%define-mnemonic-macro cpl       :cpl)
(%define-mnemonic-macro scf       :scf)
(%define-mnemonic-macro ccf       :ccf)
(%define-mnemonic-macro nop       :nop)
(%define-mnemonic-macro halt      :halt)
(%define-mnemonic-macro stop      :stop)
(%define-mnemonic-macro di        :di)
(%define-mnemonic-macro ei        :ei)
(%define-mnemonic-macro rlca      :rlca)
(%define-mnemonic-macro rrca      :rrca)
(%define-mnemonic-macro rla       :rla)
(%define-mnemonic-macro rra       :rra)
(%define-mnemonic-macro jp        :jp)
(%define-mnemonic-macro jr        :jr)
(%define-mnemonic-macro call-sub  :call)
(%define-mnemonic-macro ret       :ret)
(%define-mnemonic-macro reti      :reti)
(%define-mnemonic-macro rst       :rst)
(%define-mnemonic-macro rlc       :rlc)
(%define-mnemonic-macro rrc       :rrc)
(%define-mnemonic-macro rl        :rl)
(%define-mnemonic-macro rr        :rr)
(%define-mnemonic-macro sla       :sla)
(%define-mnemonic-macro sra       :sra)
(%define-mnemonic-macro swap      :swap)
(%define-mnemonic-macro srl       :srl)
(%define-mnemonic-macro bit-op    :bit)
(%define-mnemonic-macro res-op    :res)
(%define-mnemonic-macro set-op    :set)

(defmacro db (&rest values)
  "Emit raw byte values into *CURRENT-SECTION*."
  `(emit-bytes ,@values))

(defmacro dw (&rest exprs &environment env)
  "Emit 16-bit little-endian words (integers or symbolic expressions) into *CURRENT-SECTION*."
  `(emit-words ,@(mapcar (lambda (e) (%compile-chroma-expr e env)) exprs)))

(defmacro ds (count &optional (fill 0))
  "Reserve COUNT bytes filled with FILL in *CURRENT-SECTION*."
  `(emit-space ,count ,fill))

(defmacro label (name)
  "Emit global label NAME (accepts unquoted symbol, quoted symbol, or string)."
  (cond
    ((and (consp name) (eq (car name) 'quote)) `(emit-label ,name))
    ((symbolp name) `(emit-label ',name))
    (t `(emit-label ,name))))

(defmacro local-label (name)
  "Emit local label NAME scoped to the current parent global label."
  (cond
    ((and (consp name) (eq (car name) 'quote)) `(emit-local-label ,name))
    ((symbolp name) `(emit-local-label ',name))
    (t `(emit-local-label ,name))))

(defmacro align-to (boundary &optional (fill 0))
  "Align current section offset to BOUNDARY bytes."
  `(emit-align ,boundary ,fill))

(defmacro org-pad (target-address &optional (fill 0))
  "Pad current fixed-address section forward to TARGET-ADDRESS with FILL."
  `(%emit-org-pad ,target-address ,fill))

(defun %rewrite-asm-form (form)
  "Allow short SM83 mnemonic names (push/pop/and/xor/or/cp/call/bit/res/set) inside (ASM ...)."
  (if (and (consp form) (symbolp (car form)))
      (let* ((head (car form))
             (name (string-upcase (symbol-name head)))
             (alias (cond
                      ((string= name "PUSH") 'push-r)
                      ((string= name "POP")  'pop-r)
                      ((string= name "AND")  'and-a)
                      ((string= name "XOR")  'xor-a)
                      ((string= name "OR")   'or-a)
                      ((string= name "CP")   'cp-a)
                      ((string= name "CALL") 'call-sub)
                      ((string= name "BIT")  'bit-op)
                      ((string= name "RES")  'res-op)
                      ((string= name "SET")  'set-op)
                      (t nil))))
        (if alias
            (cons alias (cdr form))
            form))
      form))

(defmacro asm (&body forms)
  "Emit a sequence of SM83 instructions, labels, data directives, structured macros, or Lisp forms."
  `(progn
     ,@(mapcar #'%rewrite-asm-form forms)))
