;;;; Standalone test suite for CHROMA Phase 2B Track 1:
;;;; Typed WRAM Structs (defwram / emit-init-struct) & Static-Lisp Gameplay
;;;; Expression Compiler (goal / compile-goal-form / compile-goal-body).
;;;;
;;;; Run standalone via:
;;;;   sbcl --noinform --non-interactive --load tests/test-chroma-exprs.lisp

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix/core)
(if (asdf:find-system :generix/gbc-studio nil)
    (asdf:load-system :generix/gbc-studio)
    (progn
      (load (truename "apps/gbc-studio/package.lisp"))
      (load (truename "apps/gbc-studio/protocol.lisp"))
      (load (truename "apps/gbc-studio/sameboy-backend.lisp"))
      (load (truename "apps/gbc-studio/symbols.lisp"))
      (load (truename "apps/gbc-studio/disasm.lisp"))))
(if (asdf:find-system :generix/chroma nil)
    (progn
      (asdf:load-system :generix/chroma)
      (unless (fboundp 'chroma:compile-goal-form)
        (load (truename "apps/chroma/types-exprs.lisp"))))
    (progn
      (load (truename "apps/chroma/package.lisp"))
      (load (truename "apps/chroma/ir.lisp"))
      (load (truename "apps/chroma/sm83-asm.lisp"))
      (load (truename "apps/chroma/macros.lisp"))
      (load (truename "apps/chroma/linker.lisp"))
      (load (truename "apps/chroma/types-exprs.lisp"))))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-exprs-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)))
(in-package #:generix.chroma-exprs-tests)

(defun %disasm-insn-mnemonic (insn)
  (let ((bytes (insn-bytes insn)))
    (gbc:insn-mnemonic
     (gbc:disassemble-instruction
      (lambda (a)
        (let ((off (- a #x0150)))
          (if (and (>= off 0) (< off (length bytes)))
              (aref bytes off)
              0)))
      #x0150))))

(defun %insn-clobbers-c-p (mnemonic)
  "True if SM83 disassembly MNEMONIC directly writes to register C."
  (or (and (>= (length mnemonic) 5) (string= (subseq mnemonic 0 5) "LD C,"))
      (string= mnemonic "INC C")
      (string= mnemonic "DEC C")
      (and (>= (length mnemonic) 6) (string= (subseq mnemonic 0 6) "LD BC,"))
      (string= mnemonic "INC BC")
      (string= mnemonic "DEC BC")
      (string= mnemonic "POP BC")
      (and (>= (length mnemonic) 2)
           (let ((tail (subseq mnemonic (- (length mnemonic) 2))))
             (and (or (string= tail ",C") (string= tail " C"))
                  (or (search "RLC " mnemonic) (search "RRC " mnemonic)
                      (search "RL " mnemonic)  (search "RR " mnemonic)
                      (search "SLA " mnemonic) (search "SRA " mnemonic)
                      (search "SWAP " mnemonic) (search "SRL " mnemonic)
                      (search "RES " mnemonic) (search "SET " mnemonic)))))))

(defun %build-expr-test-rom ()
  "Build and assemble a complete GBC test ROM exercising DEFWRAM + GOAL statements."
  (let ((prog
          (with-chroma-program (p 'ChromaExprTest :title "CHROMA2B" :cgb-mode :cgb-only :mbc :mbc5)
            (defwram hero (:bank 0 :fixed-address #xC000)
              (x         :fixed8.8 :init 48.0)
              (y         :fixed8.8 :init 64.0)
              (hp        :u8       :init 10)
              (vx        :s8       :init -3)
              (score     :u16      :init 250)
              (temp      :s16      :init -12)
              (state     (:enum :idle :move :dash) :init :idle)
              (flags     (:bits :facing-left :dashing :invuln) :init '(:facing-left))
              (px        :u8       :init 0)
              (loop-sum  :u8       :init 0)
              (while-cnt :u8       :init 0)
              (done      :u8       :init 0))

            (defproc EntryPoint (:bank :rom0 :fixed-address #x0100)
              (nop)
              (jp Start))

            (defproc Start (:bank :rom0 :fixed-address #x0150)
              (di)
              (ld :sp #xFFFE)
              (emit-init-struct 'hero)
              (goal
                ;; 16-bit fixed8.8 math + high16 extraction
                (add! (field hero x) 1.5)
                (add! (field hero x) 1.5)          ; 48.0 + 3.0 = 51.0 ($3300)
                (sub! (field hero y) 2.25)         ; 64.0 - 2.25 = 61.75 ($3DC0)
                (set! (field hero px) (high16 (field hero x))) ; 51

                ;; 8-bit & 16-bit arithmetic, neg!, clamp!
                (inc! (field hero hp))             ; 11
                (add! (field hero hp) 20)          ; 31
                (clamp! (field hero hp) 5 25)      ; 25
                (neg! (field hero vx))             ; -3 -> +3
                (inc! (field hero score))          ; 251
                (add! (field hero score) 10)       ; 261 ($0105)

                ;; Bitflags, enums, gwhen, gunless, gif (with 16-bit compare!)
                (set-flag! (field hero flags) :dashing)
                (clear-flag! (field hero flags) :facing-left)
                (gwhen (and (flag? (field hero flags) :dashing)
                            (state=? (field hero state) :idle))
                  (set! (field hero state) :dash))
                (gunless (flag? (field hero flags) :facing-left)
                  (set-flag! (field hero flags) :invuln))
                (gif (> (field hero x) 50.0)
                     (add! (field hero score) 4)   ; 265 ($0109)
                     (sub! (field hero score) 4))

                ;; Loops: gtimes and gwhile
                (gtimes (5)
                  (add! (field hero loop-sum) 3))  ; 15
                (gwhile (< (field hero while-cnt) 4)
                  (inc! (field hero while-cnt)))   ; 4

                ;; Raw ASM escape hatch
                (asm
                  (ld :a #xA5)
                  (ld (:@ "HERO.DONE") :a)))

              (label .haltLoop)
              (nop)
              (jr .haltLoop)))))
    (assemble-program prog)))

(with-checks ("chroma-exprs")
  ;; -------------------------------------------------------------------------
  ;; 1. DEFWRAM Schema Layout & All 7 Field Types
  ;; -------------------------------------------------------------------------

  (run-check "defwram registers exact field offsets, sizes, labels, and schema metadata"
    (let* ((prog (with-chroma-program (p 'SchemaTest)
                   (defwram hero (:bank 0 :fixed-address #xC000)
                     (x      :fixed8.8 :init 48.0)
                     (y      :fixed8.8 :init 64.0)
                     (hp     :u8       :init 10)
                     (vx     :s8       :init -3)
                     (score  :u16      :init 250)
                     (temp   :s16      :init -12)
                     (state  (:enum :idle :move :dash) :init :idle)
                     (flags  (:bits :facing-left :dashing :invuln) :init '(:facing-left)))))
           (schema (find-struct-schema 'hero prog)))
      (and schema
           (string-equal (struct-name schema) "HERO")
           (= (struct-total-size schema) 12)
           (= (struct-fixed-address schema) #xC000)
           (let ((fx (find-field-schema schema 'x))
                 (fy (find-field-schema schema 'y))
                 (fhp (find-field-schema schema 'hp))
                 (fvx (find-field-schema schema 'vx))
                 (fsc (find-field-schema schema 'score))
                 (ftm (find-field-schema schema 'temp))
                 (fst (find-field-schema schema 'state))
                 (ffl (find-field-schema schema 'flags)))
             (and (= (field-offset fx) 0)  (= (field-size fx) 2) (string= (field-label fx) "HERO.X")
                  (= (field-offset fy) 2)  (= (field-size fy) 2) (string= (field-label fy) "HERO.Y")
                  (= (field-offset fhp) 4) (= (field-size fhp) 1)
                  (= (field-offset fvx) 5) (= (field-size fvx) 1)
                  (= (field-offset fsc) 6) (= (field-size fsc) 2)
                  (= (field-offset ftm) 8) (= (field-size ftm) 2)
                  (= (field-offset fst) 10) (= (field-size fst) 1)
                  (equal (field-enum-values fst) '((:idle . 0) (:move . 1) (:dash . 2)))
                  (= (field-offset ffl) 11) (= (field-size ffl) 1)
                  (equal (field-bit-names ffl) '((:facing-left . 0) (:dashing . 1) (:invuln . 2))))))))

  (run-check "encode-field-value and decode-field-value round-trip all 7 field types"
    (let* ((prog (with-chroma-program (p 'CodecTest)
                   (defwram rec ()
                     (u8f  :u8)
                     (s8f  :s8)
                     (u16f :u16)
                     (s16f :s16)
                     (fp   :fixed8.8)
                     (en   (:enum :idle :move :dash))
                     (bf   (:bits :facing-left :dashing :invuln)))))
           (s (find-struct-schema 'rec prog))
           (f-u8  (find-field-schema s 'u8f))
           (f-s8  (find-field-schema s 's8f))
           (f-u16 (find-field-schema s 'u16f))
           (f-s16 (find-field-schema s 's16f))
           (f-fp  (find-field-schema s 'fp))
           (f-en  (find-field-schema s 'en))
           (f-bf  (find-field-schema s 'bf)))
      (and (= (decode-field-value f-u8 (encode-field-value f-u8 200)) 200)
           (= (decode-field-value f-s8 (encode-field-value f-s8 -42)) -42)
           (= (decode-field-value f-u16 (encode-field-value f-u16 50000)) 50000)
           (= (decode-field-value f-s16 (encode-field-value f-s16 -1234)) -1234)
           (= (encode-field-value f-fp 1.5) #x0180)
           (= (encode-field-value f-fp -1.5) #xFE80)
           (< (abs (- (decode-field-value f-fp #x3180) 49.5d0)) 1.0d-6)
           (< (abs (- (decode-field-value f-fp #xFE80) -1.5d0)) 1.0d-6)
           (= (encode-field-value f-en :dash) 2)
           (eq (decode-field-value f-en 2) :dash)
           (= (encode-field-value f-bf '(:facing-left :invuln)) 5)
           (equal (decode-field-value f-bf 5) '(:facing-left :invuln)))))

  ;; -------------------------------------------------------------------------
  ;; 2. Register C Preservation Invariant inside DEFENTITY (self / go-state)
  ;; -------------------------------------------------------------------------

  (run-check "compile-goal-body strictly preserves register C across (self ...), loops, and (go-state ...)"
    (let* ((prog (with-chroma-program (p 'EntityRegCTest)
                   (let* ((ent-schema
                            (make-chroma-entity-schema
                             :name "SLIME"
                             :pool-size 4
                             :bank 0
                             :fields (list (make-chroma-field-schema
                                            :name "X" :type :fixed8.8 :offset 0 :size 2
                                            :label "SLIME.X" :hi-label "SLIME.X_HI")
                                           (make-chroma-field-schema
                                            :name "TIMER" :type :u8 :offset 2 :size 1
                                            :label "SLIME.TIMER")
                                           (make-chroma-field-schema
                                            :name "VX" :type :s8 :offset 3 :size 1
                                            :label "SLIME.VX")
                                           (make-chroma-field-schema
                                            :name "FLAGS" :type :bits :offset 4 :size 1
                                            :bit-names '((:hopping . 0) (:angry . 1))
                                            :label "SLIME.FLAGS"))
                             :states (list (make-chroma-state-schema :name :patrol :id 0)
                                           (make-chroma-state-schema :name :hop :id 1))
                             :go-state-label "SLIME_GO_STATE"))
                          (*current-entity-schema* ent-schema))
                     (defproc SlimeTickMock (:bank :rom0)
                       (compile-goal-body
                        '((inc! (self timer))
                          (add! (self x) 1.25)
                          (add! (self x) (self vx))
                          (set-flag! (self flags) :hopping)
                          (gtimes (3)
                            (inc! (self timer)))
                          (gwhen (and (flag? (self flags) :hopping)
                                      (>= (self timer) 12))
                            (set! (self timer) 0)
                            (go-state :hop))
                          (asm (ret))))))))
           (sec (find-section 'SlimeTickMock prog))
           (insns (loop for item across (section-items sec)
                        when (typep item 'chroma-insn) collect item))
           (clobbers (loop for i in insns
                           for m = (%disasm-insn-mnemonic i)
                           when (%insn-clobbers-c-p m)
                             collect m)))
      (and (> (length insns) 25)
           (null clobbers))))

  ;; -------------------------------------------------------------------------
  ;; 3. Full Assembly & Live SameBoy Hardware Execution Proof
  ;; -------------------------------------------------------------------------

  (let ((prog (%build-expr-test-rom)))
    (run-check "GOAL test ROM assembles cleanly via assemble-program"
      (and (typep prog 'chroma-program)
           (>= (length (program-rom-octets prog)) 32768)
           (gethash "HERO.X" (program-symbols prog))
           (gethash "HERO.DONE" (program-symbols prog))))

    (if (not (gbc:sameboy-available-p))
        (run-check "SameBoy shim not built; skipping live WRAM execution check cleanly" t)
        (let ((m (gbc:make-sameboy-machine :model :cgb-e)))
          (unwind-protect
              (progn
                (gbc:gbc-load-rom-octets m (program-rom-octets prog) :title "CHROMA2B")
                (let ((booted (loop repeat 240
                                    do (gbc:gbc-step-frame m)
                                    when (= (gbc:gbc-read-u8 m #xC00F) #xA5)
                                      return t
                                    finally (return nil))))
                  (run-check "compiled GOAL ROM executes on SameBoy and reaches done marker ($A5)"
                    booted)
                  (when booted
                    (let* ((s (find-struct-schema 'hero prog))
                           (rd8  (lambda (addr) (gbc:gbc-read-u8 m addr)))
                           (rd16 (lambda (addr) (gbc:gbc-read-u16 m addr)))
                           (x-val     (decode-field-value (find-field-schema s 'x) (funcall rd16 #xC000)))
                           (y-val     (decode-field-value (find-field-schema s 'y) (funcall rd16 #xC002)))
                           (hp-val    (decode-field-value (find-field-schema s 'hp) (funcall rd8 #xC004)))
                           (vx-val    (decode-field-value (find-field-schema s 'vx) (funcall rd8 #xC005)))
                           (score-val (decode-field-value (find-field-schema s 'score) (funcall rd16 #xC006)))
                           (temp-val  (decode-field-value (find-field-schema s 'temp) (funcall rd16 #xC008)))
                           (state-val (decode-field-value (find-field-schema s 'state) (funcall rd8 #xC00A)))
                           (flags-val (decode-field-value (find-field-schema s 'flags) (funcall rd8 #xC00B)))
                           (px-val    (funcall rd8 #xC00C))
                           (sum-val   (funcall rd8 #xC00D))
                           (whl-val   (funcall rd8 #xC00E)))
                      (run-check "live SameBoy WRAM matches exact fixed8.8, arithmetic, clamp, neg, enum, bits, and loop results"
                        (and (< (abs (- x-val 51.0d0)) 1.0d-6)
                             (< (abs (- y-val 61.75d0)) 1.0d-6)
                             (= px-val 51)
                             (= hp-val 25)
                             (= vx-val 3)
                             (= score-val 265)
                             (= temp-val -12)
                             (eq state-val :dash)
                             (equal flags-val '(:dashing :invuln))
                             (= sum-val 15)
                             (= whl-val 4)))))))
            (gbc:gbc-close m))))))
