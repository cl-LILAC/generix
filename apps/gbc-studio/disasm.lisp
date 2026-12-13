;;;; Complete Sharp SM83 (Game Boy / Game Boy Color) Disassembler.
;;;;
;;;; Covers all 256 primary opcodes and all 256 0xCB-prefixed opcodes with exact
;;;; Game Boy instruction lengths, T-cycle timings, target address computation,
;;;; and optional symbol-table annotation.

(in-package #:generix.gbc-studio)

;;; ---------------------------------------------------------------------------
;;; SM83 Register / Condition / ALU Lookup Tables
;;; ---------------------------------------------------------------------------

(defparameter *sm83-reg8*   #("B" "C" "D" "E" "H" "L" "(HL)" "A"))
(defparameter *sm83-alu*    #("ADD A," "ADC A," "SUB " "SBC A," "AND " "XOR " "OR " "CP "))
(defparameter *sm83-cb-rot* #("RLC" "RRC" "RL" "RR" "SLA" "SRA" "SWAP" "SRL"))
(defparameter *sm83-cc*     #("NZ" "Z" "NC" "C"))
(defparameter *sm83-rp*     #("BC" "DE" "HL" "SP"))
(defparameter *sm83-rp2*    #("BC" "DE" "HL" "AF"))
(defparameter *sm83-misc0*  #("RLCA" "RRCA" "RLA" "RRA" "DAA" "CPL" "SCF" "CCF"))
(defparameter *sm83-ld-ind* #("LD (BC),A" "LD A,(BC)" "LD (DE),A" "LD A,(DE)"
                              "LD (HL+),A" "LD A,(HL+)" "LD (HL-),A" "LD A,(HL-)"))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun %u8->s8 (byte)
  (let ((b (logand byte #xFF)))
    (if (>= b #x80) (- b #x100) b)))

(defun %format-s8-hex (signed-val)
  "Format a signed 8-bit immediate offset as +$XX or -$XX."
  (if (< signed-val 0)
      (format nil "-$~2,'0X" (- signed-val))
      (format nil "+$~2,'0X" signed-val)))

(defun %make-insn-bytes (&rest octets)
  (let* ((len (length octets))
         (vec (make-array len :element-type '(unsigned-byte 8))))
    (loop for i from 0 below len
          for b in octets
          do (setf (aref vec i) (logand b #xFF)))
    vec))

(defun %decode-cb-opcode (cb)
  "Decode a 0xCB-prefixed SM83 opcode. Returns (VALUES mnemonic cycles)."
  (let* ((x (ldb (byte 2 6) cb))
         (y (ldb (byte 3 3) cb))
         (z (ldb (byte 3 0) cb))
         (reg (svref *sm83-reg8* z))
         (hl-p (= z 6)))
    (ecase x
      (0 (values (format nil "~A ~A" (svref *sm83-cb-rot* y) reg)
                 (if hl-p 16 8)))
      (1 (values (format nil "BIT ~D,~A" y reg)
                 (if hl-p 12 8)))
      (2 (values (format nil "RES ~D,~A" y reg)
                 (if hl-p 16 8)))
      (3 (values (format nil "SET ~D,~A" y reg)
                 (if hl-p 16 8))))))

(defun %annotate-target-symbol (symbol-table target-address insn-address bank)
  "Look up TARGET-ADDRESS in SYMBOL-TABLE and return an annotation string or NIL."
  (when (and symbol-table target-address)
    (let ((lookup-bank
            (cond
              ((<= #x4000 target-address #x7FFF)
               (when (and bank (> bank 0)) bank))
              ((<= #xD000 target-address #xDFFF)
               (when (and (<= #xD000 insn-address #xDFFF) bank (> bank 0)) bank))
              (t nil))))
      (multiple-value-bind (sym offset)
          (resolve-address symbol-table target-address :bank lookup-bank)
        (when sym
          (cond
            ((zerop offset) (sym-name sym))
            ((< offset #x100) (format nil "~A+$~2,'0X" (sym-name sym) offset))
            (t (format nil "~A+$~X" (sym-name sym) offset))))))))

;;; ---------------------------------------------------------------------------
;;; Core Disassembler
;;; ---------------------------------------------------------------------------

(defun disassemble-instruction (read-byte-fn address &key (bank 0) symbol-table)
  "Disassemble one Sharp SM83 instruction at 16-bit ADDRESS using READ-BYTE-FN.
Returns a GBC-INSTRUCTION with exact bytes, length, mnemonic, T-cycles,
computed target-address (for JP/CALL/JR/RST/LDH/LD (nn)), and optional symbol-note."
  (let ((addr (logand address #xFFFF)))
    (flet ((rd (off)
             (logand (funcall read-byte-fn (logand (+ addr off) #xFFFF)) #xFF)))
      (let* ((op (rd 0))
             (x (ldb (byte 2 6) op))
             (y (ldb (byte 3 3) op))
             (z (ldb (byte 3 0) op))
             (p (ash y -1))
             (q (logand y 1))
             (len 1)
             (cycles 4)
             (mnemonic "")
             (target nil)
             (bytes nil))
        (flet ((read-u8 ()
                 (let ((b1 (rd 1)))
                   (setf len 2 bytes (%make-insn-bytes op b1))
                   b1))
               (read-u16 ()
                 (let* ((lo (rd 1))
                        (hi (rd 2)))
                   (setf len 3 bytes (%make-insn-bytes op lo hi))
                   (logior lo (ash hi 8)))))
          (ecase x
            ;; Quadrant 0: $00-$3F
            (0
             (ecase z
               (0
                (case y
                  (0 (setf mnemonic "NOP" cycles 4))
                  (1 (let ((nn (read-u16)))
                       (setf mnemonic (format nil "LD ($~4,'0X),SP" nn)
                             cycles 20
                             target nn)))
                  (2 (read-u8)
                     (setf mnemonic "STOP 0" cycles 4))
                  (3 (let* ((e8 (%u8->s8 (read-u8)))
                            (dst (logand (+ addr 2 e8) #xFFFF)))
                       (setf mnemonic (format nil "JR $~4,'0X" dst)
                             cycles 12
                             target dst)))
                  (otherwise
                   (let* ((e8 (%u8->s8 (read-u8)))
                          (dst (logand (+ addr 2 e8) #xFFFF)))
                     (setf mnemonic (format nil "JR ~A,$~4,'0X" (svref *sm83-cc* (- y 4)) dst)
                           cycles 12
                           target dst)))))
               (1
                (if (zerop q)
                    (let ((nn (read-u16)))
                      (setf mnemonic (format nil "LD ~A,$~4,'0X" (svref *sm83-rp* p) nn)
                            cycles 12))
                    (setf mnemonic (format nil "ADD HL,~A" (svref *sm83-rp* p))
                          cycles 8)))
               (2
                (setf mnemonic (svref *sm83-ld-ind* y)
                      cycles 8))
               (3
                (setf mnemonic (format nil "~A ~A" (if (zerop q) "INC" "DEC") (svref *sm83-rp* p))
                      cycles 8))
               (4
                (setf mnemonic (format nil "INC ~A" (svref *sm83-reg8* y))
                      cycles (if (= y 6) 12 4)))
               (5
                (setf mnemonic (format nil "DEC ~A" (svref *sm83-reg8* y))
                      cycles (if (= y 6) 12 4)))
               (6
                (let ((n (read-u8)))
                  (setf mnemonic (format nil "LD ~A,$~2,'0X" (svref *sm83-reg8* y) n)
                        cycles (if (= y 6) 12 8))))
               (7
                (setf mnemonic (svref *sm83-misc0* y)
                      cycles 4))))

            ;; Quadrant 1: $40-$7F (LD r,r' and HALT)
            (1
             (if (= op #x76)
                 (setf mnemonic "HALT" cycles 4)
                 (setf mnemonic (format nil "LD ~A,~A" (svref *sm83-reg8* y) (svref *sm83-reg8* z))
                       cycles (if (or (= y 6) (= z 6)) 8 4))))

            ;; Quadrant 2: $80-$BF (8-bit ALU on A, r)
            (2
             (setf mnemonic (format nil "~A~A" (svref *sm83-alu* y) (svref *sm83-reg8* z))
                   cycles (if (= z 6) 8 4)))

            ;; Quadrant 3: $C0-$FF
            (3
             (ecase z
               (0
                (case y
                  ((0 1 2 3)
                   (setf mnemonic (format nil "RET ~A" (svref *sm83-cc* y))
                         cycles 20))
                  (4
                   (let* ((n (read-u8))
                          (io (+ #xFF00 n)))
                     (setf mnemonic (format nil "LDH ($FF00+$~2,'0X),A" n)
                           cycles 12
                           target io)))
                  (5
                   (let ((e8 (%u8->s8 (read-u8))))
                     (setf mnemonic (format nil "ADD SP,~A" (%format-s8-hex e8))
                           cycles 16)))
                  (6
                   (let* ((n (read-u8))
                          (io (+ #xFF00 n)))
                     (setf mnemonic (format nil "LDH A,($FF00+$~2,'0X)" n)
                           cycles 12
                           target io)))
                  (7
                   (let ((e8 (%u8->s8 (read-u8))))
                     (setf mnemonic (format nil "LD HL,SP~A" (%format-s8-hex e8))
                           cycles 12)))))
               (1
                (if (zerop q)
                    (setf mnemonic (format nil "POP ~A" (svref *sm83-rp2* p))
                          cycles 12)
                    (ecase p
                      (0 (setf mnemonic "RET" cycles 16))
                      (1 (setf mnemonic "RETI" cycles 16))
                      (2 (setf mnemonic "JP HL" cycles 4))
                      (3 (setf mnemonic "LD SP,HL" cycles 8)))))
               (2
                (case y
                  ((0 1 2 3)
                   (let ((nn (read-u16)))
                     (setf mnemonic (format nil "JP ~A,$~4,'0X" (svref *sm83-cc* y) nn)
                           cycles 16
                           target nn)))
                  (4 (setf mnemonic "LD ($FF00+C),A" cycles 8))
                  (5 (let ((nn (read-u16)))
                       (setf mnemonic (format nil "LD ($~4,'0X),A" nn)
                             cycles 16
                             target nn)))
                  (6 (setf mnemonic "LD A,($FF00+C)" cycles 8))
                  (7 (let ((nn (read-u16)))
                       (setf mnemonic (format nil "LD A,($~4,'0X)" nn)
                             cycles 16
                             target nn)))))
               (3
                (case y
                  (0 (let ((nn (read-u16)))
                       (setf mnemonic (format nil "JP $~4,'0X" nn)
                             cycles 16
                             target nn)))
                  (1 (let ((cb (read-u8)))
                       (multiple-value-bind (cb-mnem cb-cyc) (%decode-cb-opcode cb)
                         (setf mnemonic cb-mnem
                               cycles cb-cyc))))
                  (6 (setf mnemonic "DI" cycles 4))
                  (7 (setf mnemonic "EI" cycles 4))
                  ;; Illegal opcodes: $D3, $DB, $E3, $EB
                  (otherwise
                   (setf mnemonic (format nil "DB $~2,'0X" op)
                         cycles 4))))
               (4
                (if (< y 4)
                    (let ((nn (read-u16)))
                      (setf mnemonic (format nil "CALL ~A,$~4,'0X" (svref *sm83-cc* y) nn)
                            cycles 24
                            target nn))
                    ;; Illegal opcodes: $E4, $EC, $F4, $FC
                    (setf mnemonic (format nil "DB $~2,'0X" op)
                          cycles 4)))
               (5
                (if (zerop q)
                    (setf mnemonic (format nil "PUSH ~A" (svref *sm83-rp2* p))
                          cycles 16)
                    (if (zerop p)
                        (let ((nn (read-u16)))
                          (setf mnemonic (format nil "CALL $~4,'0X" nn)
                                cycles 24
                                target nn))
                        ;; Illegal opcodes: $DD, $ED, $FD
                        (setf mnemonic (format nil "DB $~2,'0X" op)
                              cycles 4))))
               (6
                (let ((n (read-u8)))
                  (setf mnemonic (format nil "~A$~2,'0X" (svref *sm83-alu* y) n)
                        cycles 8)))
               (7
                (let ((vec (* y 8)))
                  (setf mnemonic (format nil "RST $~2,'0X" vec)
                        cycles 16
                        target vec)))))))
        (unless bytes
          (setf bytes (%make-insn-bytes op)))
        (let ((note (%annotate-target-symbol symbol-table target addr bank)))
          (make-instance 'gbc-instruction
                         :address addr
                         :bank (or bank 0)
                         :bytes bytes
                         :length len
                         :mnemonic mnemonic
                         :cycles cycles
                         :target-address target
                         :symbol-note note))))))

;;; ---------------------------------------------------------------------------
;;; Range Disassembly & Formatting
;;; ---------------------------------------------------------------------------

(defun disassemble-range (machine address count &key symbol-table)
  "Disassemble COUNT consecutive SM83 instructions starting at ADDRESS on MACHINE
using GBC-READ-U8. Uses SYMBOL-TABLE if supplied, else (GBC-SYMBOL-TABLE MACHINE)."
  (let* ((n (max 0 count))
         (symtab (or symbol-table (gbc-symbol-table machine)))
         (cpu (gbc-snapshot-cpu machine))
         (rom0-bank (cpu-rom0-bank cpu))
         (romx-bank (cpu-rom-bank cpu))
         (wram-bank (cpu-wram-bank cpu))
         (pc (logand address #xFFFF))
         (reader (lambda (a) (gbc-read-u8 machine a)))
         (result nil))
    (loop repeat n
          for bank = (cond
                       ((<= #x0000 pc #x3FFF) rom0-bank)
                       ((<= #x4000 pc #x7FFF) romx-bank)
                       ((<= #xD000 pc #xDFFF) wram-bank)
                       (t 0))
          for insn = (disassemble-instruction reader pc :bank bank :symbol-table symtab)
          do (push insn result)
             (setf pc (logand (+ pc (insn-length insn)) #xFFFF)))
    (nreverse result)))

(defun format-instruction (insn)
  "Format a GBC-INSTRUCTION as a disassembly line, e.g.
`$0100: 3C        INC A` (appending ` ; symbol` when INSN-SYMBOL-NOTE is non-nil)."
  (let* ((bytes (insn-bytes insn))
         (hex-bytes (with-output-to-string (s)
                      (loop for i from 0 below (length bytes)
                            do (when (plusp i) (write-char #\Space s))
                               (format s "~2,'0X" (aref bytes i)))))
         (note (insn-symbol-note insn)))
    (if note
        (format nil "$~4,'0X: ~10A~A ; ~A"
                (insn-address insn) hex-bytes (insn-mnemonic insn) note)
        (format nil "$~4,'0X: ~10A~A"
                (insn-address insn) hex-bytes (insn-mnemonic insn)))))
