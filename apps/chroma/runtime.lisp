;;;; CHROMA Phase 2B GBC Runtime Helpers.
;;;;
;;;; Provides ergonomic, rock-solid SM83 runtime primitives:
;;;;   - Shared ROM0 helpers: `ChromaJumpHL` (`jp hl`) and `ChromaNoopRet` (`ret`)
;;;;   - MBC5 far-call trampoline (`emit-far-call-trampoline`, `emit-far-call`)
;;;;   - VBlank VRAM write queue (`define-vblank-queue`, `emit-vblank-queue-*`)

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Shared 1-Instruction ROM0 Helpers (Idempotent)
;;; ---------------------------------------------------------------------------

(defun %ensure-jump-hl-helper ()
  "Ensure ROM0 1-byte `ChromaJumpHL: jp hl` helper exists in *CURRENT-PROGRAM*."
  (unless *current-program*
    (error 'chroma-error :format-control "No active CHROMA program for ChromaJumpHL."))
  (unless (find-section "ChromaJumpHL" *current-program*)
    (with-section ("ChromaJumpHL" :kind :rom0 :bank 0 :metadata '(:runtime t))
      (emit-label "ChromaJumpHL")
      (emit-asm :jp :hl)))
  "ChromaJumpHL")

(defun %ensure-noop-ret-helper ()
  "Ensure ROM0 1-byte `ChromaNoopRet: ret` helper exists in *CURRENT-PROGRAM*."
  (unless *current-program*
    (error 'chroma-error :format-control "No active CHROMA program for ChromaNoopRet."))
  (unless (find-section "ChromaNoopRet" *current-program*)
    (with-section ("ChromaNoopRet" :kind :rom0 :bank 0 :metadata '(:runtime t))
      (emit-label "ChromaNoopRet")
      (emit-asm :ret)))
  "ChromaNoopRet")

;;; ---------------------------------------------------------------------------
;;; 2. MBC5 Far-Call Trampoline (ROM0 <-> ROMX Banked Calls)
;;; ---------------------------------------------------------------------------

(defun emit-far-call-trampoline (&key (bank-hram-var 'hCurrentRomBank))
  "Emit HRAM bank tracker BANK-HRAM-VAR and ROM0 trampoline `ChromaFarCall`.
Idempotent: records `:far-call` in `(program-far-trampolines *current-program*)`.

Calling convention for `ChromaFarCall`:
  - Input:  A = target MBC5 ROM bank (1..255), HL = target address ($4000..$7FFF)
  - Output: preserves callee's return value in A and preserves caller's BC (incl. C)
  - Behavior: saves caller's bank (defaulting 0 -> 1) on stack, switches $2000,
              calls HL via `ChromaJumpHL`, restores caller's bank & $2000, returns."
  (unless *current-program*
    (error 'chroma-error :format-control "No active CHROMA program for emit-far-call-trampoline."))
  (when (member :far-call (program-far-trampolines *current-program*))
    (return-from emit-far-call-trampoline "ChromaFarCall"))
  (let ((hram-name (normalize-symbol-name bank-hram-var))
        (have-bank-lbl (%gen-local-label "FAR_OLD_OK")))
    ;; Ensure 1-byte HRAM bank tracker exists
    (unless (find-section hram-name *current-program*)
      (with-section (hram-name :kind :hram :bank 0 :metadata '(:var t :runtime t))
        (emit-label hram-name)
        (emit-space 1 0)))
    ;; Ensure `ChromaJumpHL: jp hl` exists in ROM0
    (%ensure-jump-hl-helper)
    ;; Emit `ChromaFarCall` in ROM0
    (with-section ("ChromaFarCall" :kind :rom0 :bank 0 :metadata '(:runtime t))
      (emit-label "ChromaFarCall")
      ;; Save target bank in D; read caller's bank from HRAM (default 0 -> 1)
      (emit-asm :ld :d :a)
      (emit-asm :ldh :a (list :ff00+ hram-name))
      (emit-asm :or :a)
      (emit-asm :jr :nz have-bank-lbl)
      (emit-asm :inc :a)
      (emit-local-label have-bank-lbl)
      ;; Push caller's bank onto stack (high byte of pushed AF)
      (emit-asm :push :af)
      ;; Activate target bank
      (emit-asm :ld :a :d)
      (emit-asm :ldh (list :ff00+ hram-name) :a)
      (emit-asm :ld (list :@ +mbc5-rom-bank-lo+) :a)
      ;; Call HL (callee's RET returns right below)
      (emit-asm :call "ChromaJumpHL")
      ;; Restore caller's bank into D without clobbering callee's return value in A
      (emit-asm :pop :de)
      (emit-asm :ld :e :a)
      (emit-asm :ld :a :d)
      (emit-asm :ldh (list :ff00+ hram-name) :a)
      (emit-asm :ld (list :@ +mbc5-rom-bank-lo+) :a)
      (emit-asm :ld :a :e)
      (emit-asm :ret))
    (pushnew :far-call (program-far-trampolines *current-program*))
    "ChromaFarCall"))

(defun emit-far-call (target-label)
  "Emit a banked MBC5 far call to TARGET-LABEL via `ChromaFarCall`.
Automatically emits `ChromaFarCall` in ROM0 if not yet present in *CURRENT-PROGRAM*."
  (unless *current-program*
    (error 'chroma-error :format-control "No active CHROMA program for emit-far-call."))
  (unless *current-section*
    (error 'chroma-assembly-error :format-control "No active CHROMA section for emit-far-call."))
  (emit-far-call-trampoline)
  (let ((sym (normalize-symbol-name target-label)))
    (emit-asm :ld :a (list 'bank sym))
    (emit-asm :ld :hl sym)
    (emit-asm :call "ChromaFarCall")))

;;; ---------------------------------------------------------------------------
;;; 3. VBlank VRAM Write Queue (3-Byte Entries: addr-lo, addr-hi, value)
;;; ---------------------------------------------------------------------------

(defun %vblank-queue-labels (name)
  (let ((base (normalize-symbol-name name)))
    (values base
            (format nil "~A_BUF" base)
            (format nil "~A_COUNT" base)
            (format nil "~A_DATA" base)
            (format nil "~A_INIT" base)
            (format nil "~A_PUSH" base)
            (format nil "~A_FLUSH" base))))

(defun define-vblank-queue (name &key (capacity 16) (bank 0))
  "Allocate a VBlank VRAM write queue in WRAM and emit ROM0 procs:
  - `<NAME>_INIT`  : resets count to 0
  - `<NAME>_PUSH`  : pushes (HL=addr, A=byte) if count < capacity (preserves BC)
  - `<NAME>_FLUSH` : drains all queued bytes to their target addresses & zeroes count

CAPACITY must be in 1..85 (each entry is 3 bytes: addr-lo, addr-hi, value)."
  (unless *current-program*
    (error 'chroma-error :format-control "No active CHROMA program for define-vblank-queue."))
  (unless (and (integerp capacity) (<= 1 capacity 85))
    (error 'chroma-error
           :format-control "VBlank queue ~A capacity ~S must be an integer in 1..85."
           :format-arguments (list name capacity)))
  (multiple-value-bind (base buf-sec cnt-lbl dat-lbl init-lbl push-lbl flush-lbl)
      (%vblank-queue-labels name)
    (let ((wram-kind (if (or (null bank) (eql bank 0)) :wram0 :wramx))
          (wram-bank (if (or (null bank) (eql bank 0)) 0 bank)))
      ;; 1. WRAM storage: 1-byte count + (capacity * 3)-byte entry buffer
      (with-section (buf-sec :kind wram-kind :bank wram-bank :metadata '(:vblank-queue t))
        (emit-label cnt-lbl)
        (emit-space 1 0)
        (emit-label dat-lbl)
        (emit-space (* capacity 3) 0))

      ;; 2. <NAME>_INIT (ROM0)
      (with-section (init-lbl :kind :rom0 :bank 0 :metadata '(:runtime t :vblank-queue t))
        (emit-label init-lbl)
        (flet ((body ()
                 (emit-asm :xor :a)
                 (emit-asm :ld (list :@ cnt-lbl) :a)))
          (if (plusp wram-bank)
              (with-wram-bank wram-bank (body))
              (body)))
        (emit-asm :ret))

      ;; 3. <NAME>_PUSH (ROM0) — Input: HL = target addr, A = value; preserves BC
      (with-section (push-lbl :kind :rom0 :bank 0 :metadata '(:runtime t :vblank-queue t))
        (emit-label push-lbl)
        (let ((full-lbl (%gen-local-label "VBQ_FULL"))
              (no-carry-lbl (%gen-local-label "VBQ_NC")))
          (emit-asm :push :bc)
          (emit-asm :ld :d :h)
          (emit-asm :ld :e :l)
          (emit-asm :ld :b :a)
          (flet ((body ()
                   (emit-asm :ld :a (list :@ cnt-lbl))
                   (emit-asm :cp capacity)
                   (emit-asm :jr :nc full-lbl)
                   (emit-asm :ld :c :a)
                   (emit-asm :add :a :a)
                   (emit-asm :add :a :c)
                   (emit-asm :ld :hl dat-lbl)
                   (emit-asm :add :a :l)
                   (emit-asm :ld :l :a)
                   (emit-asm :jr :nc no-carry-lbl)
                   (emit-asm :inc :h)
                   (emit-local-label no-carry-lbl)
                   (emit-asm :ld '(:hl) :e)
                   (emit-asm :inc :hl)
                   (emit-asm :ld '(:hl) :d)
                   (emit-asm :inc :hl)
                   (emit-asm :ld '(:hl) :b)
                   (emit-asm :ld :a :c)
                   (emit-asm :inc :a)
                   (emit-asm :ld (list :@ cnt-lbl) :a)
                   (emit-local-label full-lbl)))
            (if (plusp wram-bank)
                (with-wram-bank wram-bank (body))
                (body)))
          (emit-asm :pop :bc)
          (emit-asm :ret)))

      ;; 4. <NAME>_FLUSH (ROM0) — Drains all queued entries into VRAM/WRAM and clears count
      (with-section (flush-lbl :kind :rom0 :bank 0 :metadata '(:runtime t :vblank-queue t))
        (emit-label flush-lbl)
        (let ((loop-lbl (%gen-local-label "VBQ_FLUSH_LOOP"))
              (done-lbl (%gen-local-label "VBQ_FLUSH_DONE")))
          (flet ((body ()
                   (emit-asm :ld :a (list :@ cnt-lbl))
                   (emit-asm :or :a)
                   (emit-asm :jr :z done-lbl)
                   (emit-asm :ld :b :a)
                   (emit-asm :ld :hl dat-lbl)
                   (emit-local-label loop-lbl)
                   (emit-asm :ld :e '(:hl))
                   (emit-asm :inc :hl)
                   (emit-asm :ld :d '(:hl))
                   (emit-asm :inc :hl)
                   (emit-asm :ld :a '(:hl+))
                   (emit-asm :ld '(:de) :a)
                   (emit-asm :dec :b)
                   (emit-asm :jr :nz loop-lbl)
                   (emit-asm :xor :a)
                   (emit-asm :ld (list :@ cnt-lbl) :a)
                   (emit-local-label done-lbl)))
            (if (plusp wram-bank)
                (with-wram-bank wram-bank (body))
                (body)))
          (emit-asm :ret)))

      ;; Record queue metadata on *CURRENT-PROGRAM*
      (let ((meta (list :name base
                        :capacity capacity
                        :bank wram-bank
                        :count-label cnt-lbl
                        :data-label dat-lbl
                        :init-label init-lbl
                        :push-label push-lbl
                        :flush-label flush-lbl)))
        (setf (program-vblank-queues *current-program*)
              (append (remove base (program-vblank-queues *current-program*)
                              :key (lambda (q) (getf q :name)) :test #'string-equal)
                      (list meta)))
        meta))))

(defun emit-vblank-queue-init (name)
  "Emit `call <NAME>_INIT` into *CURRENT-SECTION*."
  (emit-asm :call (format nil "~A_INIT" (normalize-symbol-name name))))

(defun emit-vblank-queue-push (name)
  "Emit `call <NAME>_PUSH` (expects HL=addr, A=byte) into *CURRENT-SECTION*."
  (emit-asm :call (format nil "~A_PUSH" (normalize-symbol-name name))))

(defun emit-vblank-queue-flush (name)
  "Emit `call <NAME>_FLUSH` into *CURRENT-SECTION*."
  (emit-asm :call (format nil "~A_FLUSH" (normalize-symbol-name name))))
