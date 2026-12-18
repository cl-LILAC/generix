;;;; Standalone test suite for CHROMA Track 1:
;;;; Sharp SM83 Instruction Encoder (sm83-asm.lisp) + GOAL Structured Macros (macros.lisp).
;;;;
;;;; Run standalone via:
;;;;   sbcl --noinform --non-interactive --load tests/test-chroma-asm.lisp

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix/core)
(if (asdf:find-system :generix/gbc-studio nil)
    (asdf:load-system :generix/gbc-studio)
    (progn
      (load (truename "apps/gbc-studio/package.lisp"))
      (load (truename "apps/gbc-studio/protocol.lisp"))
      (load (truename "apps/gbc-studio/disasm.lisp"))))
(if (asdf:find-system :generix/chroma nil)
    (asdf:load-system :generix/chroma)
    (progn
      (load (truename "apps/chroma/package.lisp"))
      (load (truename "apps/chroma/ir.lisp"))
      (load (truename "apps/chroma/sm83-asm.lisp"))
      (load (truename "apps/chroma/macros.lisp"))))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-asm-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)))
(in-package #:generix.chroma-asm-tests)

(defun %disasm-chroma-insn (insn &optional (addr #x0150))
  "Round-trip a CHROMA-INSN's bytes through GENERIX.GBC-STUDIO:DISASSEMBLE-INSTRUCTION."
  (let ((bytes (insn-bytes insn)))
    (gbc:disassemble-instruction
     (lambda (a)
       (let ((off (- a addr)))
         (if (and (>= off 0) (< off (length bytes)))
             (aref bytes off)
             0)))
     addr)))

(defun %roundtrip-ok-p (op operands expected-mnemonic &key (addr #x0150) expected-cycles)
  "Encode OP/OPERANDS, disassemble via oracle, and verify exact mnemonic, size, and cycles."
  (let* ((insn (apply #'encode-sm83 op operands))
         (dis (%disasm-chroma-insn insn addr)))
    (and (typep insn 'chroma-insn)
         (typep (insn-bytes insn) 'simple-vector)
         (= (insn-size insn) (length (insn-bytes insn)) (gbc:insn-length dis))
         (= (insn-cycles insn) (gbc:insn-cycles dis))
         (or (null expected-cycles) (= (insn-cycles insn) expected-cycles))
         (string= (gbc:insn-mnemonic dis) expected-mnemonic)
         (plusp (length (insn-asm-text insn))))))

(defun %signals-asm-error-p (thunk)
  (handler-case
      (progn (funcall thunk) nil)
    (chroma-assembly-error () t)))

(defun %section-local-labels (sec)
  (loop for item across (section-items sec)
        when (and (typep item 'chroma-label) (label-local-p item))
          collect (label-name item)))

(defun %section-all-insns-disassemble-p (sec)
  (loop for item across (section-items sec)
        always (or (not (typep item 'chroma-insn))
                   (let ((dis (%disasm-chroma-insn item #x0150)))
                     (and (= (insn-size item) (gbc:insn-length dis))
                          (= (insn-cycles item) (gbc:insn-cycles dis))
                          (not (and (>= (length (gbc:insn-mnemonic dis)) 3)
                                    (string= (subseq (gbc:insn-mnemonic dis) 0 3) "DB "))))))))

(with-checks ("chroma-asm")
  ;; -------------------------------------------------------------------------
  ;; 1. Full SM83 Opcode Round-Trip against CHROMA Studio Disassembler Oracle
  ;; -------------------------------------------------------------------------

  (run-check "all 63 valid 8-bit LD r,r' combinations round-trip identically"
    (let ((regs '((:b "B") (:c "C") (:d "D") (:e "E") (:h "H") (:l "L") ((:hl) "(HL)") (:a "A"))))
      (loop for (d dstr) in regs
            always (loop for (s sstr) in regs
                         always (or (and (equal d '(:hl)) (equal s '(:hl)))
                                    (%roundtrip-ok-p :ld (list d s)
                                                     (format nil "LD ~A,~A" dstr sstr)))))))

  (run-check "LD r8/(HL), n8 and LD r16, nn round-trip identically"
    (and (loop for (r rstr) in '((:b "B") (:c "C") (:d "D") (:e "E")
                                 (:h "H") (:l "L") ((:hl) "(HL)") (:a "A"))
               always (%roundtrip-ok-p :ld (list r #x5A) (format nil "LD ~A,$5A" rstr)))
         (loop for (rp rstr) in '((:bc "BC") (:de "DE") (:hl "HL") (:sp "SP"))
               always (%roundtrip-ok-p :ld (list rp #xBEEF) (format nil "LD ~A,$BEEF" rstr)
                                       :expected-cycles 12))))

  (run-check "all indirect LD, SP, LD HL,SP+e, and LDH variants round-trip"
    (and (%roundtrip-ok-p :ld '(:a (:bc))       "LD A,(BC)"      :expected-cycles 8)
         (%roundtrip-ok-p :ld '((:bc) :a)       "LD (BC),A"      :expected-cycles 8)
         (%roundtrip-ok-p :ld '(:a (:de))       "LD A,(DE)"      :expected-cycles 8)
         (%roundtrip-ok-p :ld '((:de) :a)       "LD (DE),A"      :expected-cycles 8)
         (%roundtrip-ok-p :ld '(:a (:hl+))      "LD A,(HL+)"     :expected-cycles 8)
         (%roundtrip-ok-p :ld '(:a (:hli))      "LD A,(HL+)"     :expected-cycles 8)
         (%roundtrip-ok-p :ld '((:hl+) :a)      "LD (HL+),A"     :expected-cycles 8)
         (%roundtrip-ok-p :ld '((:hli) :a)      "LD (HL+),A"     :expected-cycles 8)
         (%roundtrip-ok-p :ld '(:a (:hl-))      "LD A,(HL-)"     :expected-cycles 8)
         (%roundtrip-ok-p :ld '(:a (:hld))      "LD A,(HL-)"     :expected-cycles 8)
         (%roundtrip-ok-p :ld '((:hl-) :a)      "LD (HL-),A"     :expected-cycles 8)
         (%roundtrip-ok-p :ld '((:hld) :a)      "LD (HL-),A"     :expected-cycles 8)
         (%roundtrip-ok-p :ld '(:a (:@ #xC123)) "LD A,($C123)"   :expected-cycles 16)
         (%roundtrip-ok-p :ld '((:@ #xC123) :a) "LD ($C123),A"   :expected-cycles 16)
         (%roundtrip-ok-p :ld '(:sp :hl)        "LD SP,HL"       :expected-cycles 8)
         (%roundtrip-ok-p :ld '((:@ #xD000) :sp) "LD ($D000),SP" :expected-cycles 20)
         (%roundtrip-ok-p :ld '(:hl (:sp+ -4))  "LD HL,SP-$04"   :expected-cycles 12)
         (%roundtrip-ok-p :ld-hl-sp+ '(12)      "LD HL,SP+$0C"   :expected-cycles 12)
         (%roundtrip-ok-p :ldh '(:a (:ff00+ #x44))    "LDH A,($FF00+$44)" :expected-cycles 12)
         (%roundtrip-ok-p :ldh '(:a (:ff00+ #xFF44))  "LDH A,($FF00+$44)" :expected-cycles 12)
         (%roundtrip-ok-p :ldh (list (list :ff00+ +rLCDC+) :a) "LDH ($FF00+$40),A" :expected-cycles 12)
         (%roundtrip-ok-p :ldh '(:a (:c))             "LD A,($FF00+C)"    :expected-cycles 8)
         (%roundtrip-ok-p :ldh '((:ff00+c) :a)        "LD ($FF00+C),A"    :expected-cycles 8)))

  (run-check "all PUSH/POP and 8-bit/16-bit ALU + INC/DEC ops round-trip"
    (let ((regs '((:b "B") (:c "C") (:d "D") (:e "E") (:h "H") (:l "L") ((:hl) "(HL)") (:a "A")))
          (alus '((:add "ADD A,") (:adc "ADC A,") (:sub "SUB ") (:sbc "SBC A,")
                  (:and "AND ") (:xor "XOR ") (:or "OR ") (:cp "CP "))))
      (and (loop for (rp rstr) in '((:bc "BC") (:de "DE") (:hl "HL") (:af "AF"))
                 always (and (%roundtrip-ok-p :push (list rp) (format nil "PUSH ~A" rstr) :expected-cycles 16)
                             (%roundtrip-ok-p :pop  (list rp) (format nil "POP ~A" rstr)  :expected-cycles 12)))
           (loop for (op pfx) in alus
                 always (and (loop for (r rstr) in regs
                                   always (and (%roundtrip-ok-p op (list r) (format nil "~A~A" pfx rstr))
                                               (%roundtrip-ok-p op (list :a r) (format nil "~A~A" pfx rstr))))
                             (%roundtrip-ok-p op (list #x7F) (format nil "~A$7F" pfx) :expected-cycles 8)
                             (%roundtrip-ok-p op (list :a #x7F) (format nil "~A$7F" pfx) :expected-cycles 8)))
           (loop for (rp rstr) in '((:bc "BC") (:de "DE") (:hl "HL") (:sp "SP"))
                 always (and (%roundtrip-ok-p :add (list :hl rp) (format nil "ADD HL,~A" rstr) :expected-cycles 8)
                             (%roundtrip-ok-p :inc (list rp) (format nil "INC ~A" rstr) :expected-cycles 8)
                             (%roundtrip-ok-p :dec (list rp) (format nil "DEC ~A" rstr) :expected-cycles 8)))
           (%roundtrip-ok-p :add '(:sp -8) "ADD SP,-$08" :expected-cycles 16)
           (%roundtrip-ok-p :add '(:sp 16) "ADD SP,+$10" :expected-cycles 16)
           (loop for (r rstr) in regs
                 always (and (%roundtrip-ok-p :inc (list r) (format nil "INC ~A" rstr))
                             (%roundtrip-ok-p :dec (list r) (format nil "DEC ~A" rstr)))))))

  (run-check "all misc, JP, JR, CALL, RET, RETI, and RST ops round-trip"
    (let ((ccs '((:nz "NZ") (:z "Z") (:nc "NC") (:c "C"))))
      (and (%roundtrip-ok-p :nop  nil "NOP"    :expected-cycles 4)
           (%roundtrip-ok-p :halt nil "HALT"   :expected-cycles 4)
           (%roundtrip-ok-p :stop nil "STOP 0" :expected-cycles 4)
           (%roundtrip-ok-p :di   nil "DI"     :expected-cycles 4)
           (%roundtrip-ok-p :ei   nil "EI"     :expected-cycles 4)
           (%roundtrip-ok-p :daa  nil "DAA"    :expected-cycles 4)
           (%roundtrip-ok-p :cpl  nil "CPL"    :expected-cycles 4)
           (%roundtrip-ok-p :scf  nil "SCF"    :expected-cycles 4)
           (%roundtrip-ok-p :ccf  nil "CCF"    :expected-cycles 4)
           (%roundtrip-ok-p :rlca nil "RLCA"   :expected-cycles 4)
           (%roundtrip-ok-p :rrca nil "RRCA"   :expected-cycles 4)
           (%roundtrip-ok-p :rla  nil "RLA"    :expected-cycles 4)
           (%roundtrip-ok-p :rra  nil "RRA"    :expected-cycles 4)
           (%roundtrip-ok-p :jp '(#x1234) "JP $1234" :expected-cycles 16)
           (%roundtrip-ok-p :jp '(:hl)    "JP HL"    :expected-cycles 4)
           (%roundtrip-ok-p :jp '((:hl))  "JP HL"    :expected-cycles 4)
           (%roundtrip-ok-p :jr '(4)  "JR $0156" :addr #x0150 :expected-cycles 12)
           (%roundtrip-ok-p :jr '(-4) "JR $014E" :addr #x0150 :expected-cycles 12)
           (%roundtrip-ok-p :call '(#x4000) "CALL $4000" :expected-cycles 24)
           (%roundtrip-ok-p :ret  nil "RET"  :expected-cycles 16)
           (%roundtrip-ok-p :reti nil "RETI" :expected-cycles 16)
           (loop for (cc cstr) in ccs
                 always (and (%roundtrip-ok-p :jp (list cc #x2345) (format nil "JP ~A,$2345" cstr) :expected-cycles 16)
                             (%roundtrip-ok-p :jr (list cc 6) (format nil "JR ~A,$0158" cstr) :addr #x0150 :expected-cycles 12)
                             (%roundtrip-ok-p :call (list cc #x3456) (format nil "CALL ~A,$3456" cstr) :expected-cycles 24)
                             (%roundtrip-ok-p :ret (list cc) (format nil "RET ~A" cstr) :expected-cycles 20)))
           (loop for vec from 0 to #x38 by 8
                 always (%roundtrip-ok-p :rst (list vec) (format nil "RST $~2,'0X" vec) :expected-cycles 16)))))

  (run-check "all 256 0xCB-prefixed rotate/shift/BIT/RES/SET opcodes round-trip"
    (let ((regs '((:b "B") (:c "C") (:d "D") (:e "E") (:h "H") (:l "L") ((:hl) "(HL)") (:a "A")))
          (rots '((:rlc "RLC") (:rrc "RRC") (:rl "RL") (:rr "RR")
                  (:sla "SLA") (:sra "SRA") (:swap "SWAP") (:srl "SRL"))))
      (and (loop for (op mnem) in rots
                 always (loop for (r rstr) in regs
                              always (%roundtrip-ok-p op (list r) (format nil "~A ~A" mnem rstr))))
           (loop for bit from 0 below 8
                 always (loop for (r rstr) in regs
                              always (and (%roundtrip-ok-p :bit (list bit r) (format nil "BIT ~D,~A" bit rstr))
                                          (%roundtrip-ok-p :res (list bit r) (format nil "RES ~D,~A" bit rstr))
                                          (%roundtrip-ok-p :set (list bit r) (format nil "SET ~D,~A" bit rstr))))))))

  ;; -------------------------------------------------------------------------
  ;; 2. Symbolic Operands & Fixup Metadata
  ;; -------------------------------------------------------------------------

  (run-check "symbolic operands emit exact :u8, :u16, :s8-rel, and :ff00+n fixups"
    (let* ((i-u8   (encode-sm83 :ld :a '(low Table)))
           (i-bank (encode-sm83 :ld :a '(bank SpriteData)))
           (i-u16  (encode-sm83 :jp 'MainLoop))
           (i-expr (encode-sm83 :ld :hl '(+ wVar 2)))
           (i-rel  (encode-sm83 :jr :nz '.loop))
           (i-ldh  (encode-sm83 :ldh '(:ff00+ hTemp) :a))
           (i-ldh-imm (encode-sm83 :ldh '(:ff00+ #xFF44) :a)))
      (and (eq (fixup-kind (insn-fixup i-u8)) :u8)
           (= (fixup-offset (insn-fixup i-u8)) 1)
           (equal (fixup-expr (insn-fixup i-u8)) '(low Table))
           (eq (fixup-kind (insn-fixup i-bank)) :u8)
           (equal (fixup-expr (insn-fixup i-bank)) '(bank SpriteData))
           (eq (fixup-kind (insn-fixup i-u16)) :u16)
           (= (fixup-offset (insn-fixup i-u16)) 1)
           (= (insn-size i-u16) 3)
           (eq (fixup-kind (insn-fixup i-expr)) :u16)
           (equal (fixup-expr (insn-fixup i-expr)) '(+ wVar 2))
           (eq (fixup-kind (insn-fixup i-rel)) :s8-rel)
           (= (fixup-offset (insn-fixup i-rel)) 1)
           (= (fixup-origin-delta (insn-fixup i-rel)) 2)
           (eq (fixup-kind (insn-fixup i-ldh)) :ff00+n)
           (= (fixup-offset (insn-fixup i-ldh)) 1)
           (null (insn-fixup i-ldh-imm))
           (= (aref (insn-bytes i-ldh-imm) 1) #x44))))

  ;; -------------------------------------------------------------------------
  ;; 3. Invalid Instruction & Operand Error Signaling
  ;; -------------------------------------------------------------------------

  (run-check "invalid opcodes and operands signal CHROMA-ASSEMBLY-ERROR"
    (and (%signals-asm-error-p (lambda () (encode-sm83 :ld '(:hl) '(:hl))))
         (%signals-asm-error-p (lambda () (encode-sm83 :rst #x07)))
         (%signals-asm-error-p (lambda () (encode-sm83 :rst #x40)))
         (%signals-asm-error-p (lambda () (encode-sm83 :bit 8 :a)))
         (%signals-asm-error-p (lambda () (encode-sm83 :bit -1 :a)))
         (%signals-asm-error-p (lambda () (encode-sm83 :push :sp)))
         (%signals-asm-error-p (lambda () (encode-sm83 :pop :sp)))
         (%signals-asm-error-p (lambda () (encode-sm83 :ldh '(:ff00+ #xC000) :a)))
         (%signals-asm-error-p (lambda () (encode-sm83 :jr 128)))
         (%signals-asm-error-p (lambda () (encode-sm83 :jr -129)))
         (%signals-asm-error-p (lambda () (encode-sm83 :nop :a)))
         (%signals-asm-error-p (lambda () (encode-sm83 :not-an-opcode :a)))))

  ;; -------------------------------------------------------------------------
  ;; 4. GOAL Structured Macros, Hardware Helpers & Nested Label Hygiene
  ;; -------------------------------------------------------------------------

  (run-check "defproc, defwram-var, defhram-var, definterrupt, and defdata build valid IR"
    (let ((prog
            (with-chroma-program (p 'TestMacroProg :title "CHROMA1")
              (defwram-var wFrameCounter 1 :fixed-address #xC000)
              (defwram-var wBankedBuf 32 :bank 1)
              (defhram-var hDmaRoutine 10 :fixed-address #xFF80)
              (definterrupt +vec-vblank+ VBlankISR
                (push :af)
                (ld :a 1)
                (ld (:@ wFrameCounter) :a)
                (pop :af)
                (reti))
              (defdata PalTable (:bank :rom0)
                (db #xFF #x7F #x00 #x00)
                (dw 'Start))
              (defproc Start (:bank :rom0 :fixed-address #x0150)
                (di)
                (lcd-off-safe)
                (install-oam-dma-hram #xFF80)
                (with-vram-bank 1
                  (fill-bytes +vram-map0+ 0 64))
                (with-wram-bank 2
                  (copy-bytes PalTable +wramx-base+ 4))
                (with-rom-bank 2
                  (nop))
                (load-cgb-bg-palettes PalTable 8 0)
                (load-cgb-obj-palettes PalTable 8 0)
                (lcd-on #x93)
                (read-joypad-mask wFrameCounter)
                (trigger-oam-dma #xC0 #xFF80)
                (ret)))))
      (let ((s-wram (find-section 'wFrameCounter prog))
            (s-wramx (find-section 'wBankedBuf prog))
            (s-hram (find-section 'hDmaRoutine prog))
            (s-isr  (find-section 'VBlankISR prog))
            (s-data (find-section 'PalTable prog))
            (s-start (find-section 'Start prog)))
        (and s-wram (eq (section-kind s-wram) :wram0) (= (section-fixed-address s-wram) #xC000)
             s-wramx (eq (section-kind s-wramx) :wramx) (= (section-bank s-wramx) 1)
             s-hram (eq (section-kind s-hram) :hram) (= (section-fixed-address s-hram) #xFF80)
             s-isr (eq (section-kind s-isr) :rom0) (= (section-fixed-address s-isr) +vec-vblank+)
             s-data (eq (section-kind s-data) :rom0)
             s-start (not (null (section-source-form s-start)))
             (%section-all-insns-disassemble-p s-isr)
             (%section-all-insns-disassemble-p s-start)))))

  (run-check "nested control-flow macros emit collision-free local labels and valid SM83"
    (let ((prog
            (with-chroma-program (p 'NestedFlowTest)
              (defproc NestedTest (:bank :rom0)
                (with-saved-regs (:bc :de :hl)
                  (repeat-b 4
                    (cp-a 10)
                    (if-flag :z
                             (asm
                               (when-flag :nc
                                 (inc :a))
                               (unless-flag :c
                                 (dec :a)))
                             (asm
                               (repeat-bc 300
                                 (nop)))))
                  (wait-vblank))
                (ret)))))
      (let* ((sec (find-section 'NestedTest prog))
             (locals (%section-local-labels sec))
             (unique (remove-duplicates locals :test #'string=)))
        (and (> (length locals) 5)
             (= (length locals) (length unique))
             (%section-all-insns-disassemble-p sec)))))

  (run-check "defchroma-program defines callable builder and registers in *chroma-programs*"
    (eval '(defchroma-program chroma-w1-smoke-prog (:title "SMOKE")
             (defproc Main (:bank :rom0)
               (nop)
               (ret))))
    (let ((fn (find-chroma-program 'chroma-w1-smoke-prog))
          (prog (funcall 'chroma-w1-smoke-prog)))
      (and (functionp fn)
           (typep prog 'chroma-program)
           (string= (program-title prog) "SMOKE")
           (not (null (find-section 'Main prog)))))))
