;;;; CHROMA GOAL-Style Structured Control Flow & GBC Hardware Macros.
;;;;
;;;; Provides high-level program/section/variable declarations, nestable
;;;; flag-driven control flow with collision-free local labels, and Game Boy
;;;; Color hardware idioms (VBlank, safe LCD off/on, bank switching, bulk
;;;; memory copy/fill, CGB palette DMA, OAM DMA in HRAM, and joypad reading).

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Unique Local Label Generator & Flag Helpers
;;; ---------------------------------------------------------------------------

(defvar *chroma-label-counter* 0
  "Monotonic counter ensuring nested structured macros emit unique local labels.")

(defun %gen-local-label (prefix)
  "Generate a collision-free local label string starting with '.'."
  (format nil ".~A_~D" prefix (incf *chroma-label-counter*)))

(defun %invert-flag (cc)
  "Invert a Sharp SM83 branch condition keyword."
  (ecase cc
    (:z  :nz)
    (:nz :z)
    (:c  :nc)
    (:nc :c)))

(defun %parse-var-args (args)
  "Parse DEFWRAM-VAR / DEFHRAM-VAR arguments in any supported style:
  () -> (1 0 nil)
  (size &key bank fixed-address)
  (:bank ... :fixed-address ... :size ...)
  ((size &key bank fixed-address))"
  (let ((unpacked (if (and (= (length args) 1)
                           (consp (first args))
                           (not (keywordp (first args))))
                      (first args)
                      args)))
    (if (and unpacked (not (keywordp (first unpacked))))
        (destructuring-bind (size &key (bank 0) fixed-address) unpacked
          (values size bank fixed-address))
        (destructuring-bind (&key (size 1) (bank 0) fixed-address) unpacked
          (values size bank fixed-address)))))

;;; ---------------------------------------------------------------------------
;;; 2. Program, Procedure, Interrupt, Data & RAM Variable Macros
;;; ---------------------------------------------------------------------------

(defmacro defchroma-program (name (&key title (cgb-mode :cgb-only) (mbc :mbc5) (ram-size 0)) &body body)
  "Define a zero-arg CHROMA program builder function NAME and register it in *CHROMA-PROGRAMS*.
When ASSEMBLE-PROGRAM is loaded (Track 2), assembles the program before returning it."
  (let ((prog-var (gensym "PROG")))
    `(progn
       (defun ,name ()
         (with-chroma-program (,prog-var ',name
                               :title ,title
                               :cgb-mode ,cgb-mode
                               :mbc ,mbc
                               :ram-size ,ram-size)
           ,@body
           (when (fboundp 'assemble-program)
             (funcall 'assemble-program ,prog-var))))
       (register-chroma-program ',name #',name)
       ',name)))

(defmacro defproc (name (&key (bank :rom0) fixed-address align) &body body)
  "Open a code section for NAME, record its source form, emit global label NAME, and assemble BODY."
  (let ((src `(defproc ,name (:bank ,bank :fixed-address ,fixed-address :align ,align) ,@body))
        (bank-var (gensym "BANK"))
        (kind-var (gensym "KIND"))
        (sec-bank-var (gensym "SEC-BANK")))
    `(let* ((,bank-var ,bank)
            (,kind-var (if (or (eq ,bank-var :rom0) (eql ,bank-var 0)) :rom0 :romx))
            (,sec-bank-var (if (integerp ,bank-var)
                               ,bank-var
                               (when (eq ,bank-var :auto) :auto))))
       (with-section (',name :kind ,kind-var
                             :bank ,sec-bank-var
                             :fixed-address ,fixed-address
                             :align (or ,align 1)
                             :source-form ',src)
         (emit-label ',name)
         (asm ,@body)))))

(defmacro definterrupt (vector-addr name &body body)
  "Open a fixed-address ROM0 interrupt vector section at VECTOR-ADDR with global label NAME."
  (let ((src `(definterrupt ,vector-addr ,name ,@body)))
    `(with-section (',name :kind :rom0
                           :bank 0
                           :fixed-address ,vector-addr
                           :source-form ',src
                           :metadata '(:interrupt t))
       (emit-label ',name)
       (asm ,@body))))

(defmacro defdata (name (&key (bank :rom0) fixed-address align) &body body)
  "Open a data section for NAME, emit global label NAME, and emit data forms in BODY."
  (let ((src `(defdata ,name (:bank ,bank :fixed-address ,fixed-address :align ,align) ,@body))
        (bank-var (gensym "BANK"))
        (kind-var (gensym "KIND"))
        (sec-bank-var (gensym "SEC-BANK")))
    `(let* ((,bank-var ,bank)
            (,kind-var (if (or (eq ,bank-var :rom0) (eql ,bank-var 0)) :rom0 :romx))
            (,sec-bank-var (if (integerp ,bank-var)
                               ,bank-var
                               (when (eq ,bank-var :auto) :auto))))
       (with-section (',name :kind ,kind-var
                             :bank ,sec-bank-var
                             :fixed-address ,fixed-address
                             :align (or ,align 1)
                             :source-form ',src
                             :metadata '(:data t))
         (emit-label ',name)
         (asm ,@body)))))

(defmacro defwram-var (name &rest args)
  "Reserve a WRAM0 (bank 0) or WRAMX (bank 1..7) variable under global label NAME.
Syntax: (defwram-var name [size] [&key (bank 0) fixed-address])."
  (multiple-value-bind (size bank fixed-address) (%parse-var-args args)
    (let ((bank-var (gensym "WRAM-BANK"))
          (kind-var (gensym "KIND"))
          (sec-bank-var (gensym "SEC-BANK")))
      `(let* ((,bank-var ,bank)
              (,kind-var (if (or (null ,bank-var) (eql ,bank-var 0)) :wram0 :wramx))
              (,sec-bank-var (if (or (null ,bank-var) (eql ,bank-var 0)) 0 ,bank-var)))
         (with-section (',name :kind ,kind-var
                               :bank ,sec-bank-var
                               :fixed-address ,fixed-address
                               :metadata '(:var t))
           (emit-label ',name)
           (emit-space ,size 0))))))

(defmacro defhram-var (name &rest args)
  "Reserve an HRAM ($FF80..$FFFE) variable under global label NAME.
Syntax: (defhram-var name [size] [&key fixed-address])."
  (multiple-value-bind (size bank fixed-address) (%parse-var-args args)
    (declare (ignore bank))
    `(with-section (',name :kind :hram
                          :bank 0
                          :fixed-address ,fixed-address
                          :metadata '(:var t))
       (emit-label ',name)
       (emit-space ,size 0))))

;;; ---------------------------------------------------------------------------
;;; 3. Structured Control-Flow Macros (Collision-Free Nested Local Labels)
;;; ---------------------------------------------------------------------------

(defmacro when-flag (cc &body body)
  "Execute BODY only when SM83 condition CC (:z :nz :c :nc) holds."
  (let ((end-var (gensym "END")))
    `(let ((,end-var (%gen-local-label "WHEN_END")))
       (emit-asm :jr (%invert-flag ,cc) ,end-var)
       (asm ,@body)
       (emit-local-label ,end-var))))

(defmacro unless-flag (cc &body body)
  "Execute BODY only when SM83 condition CC (:z :nz :c :nc) does NOT hold."
  (let ((end-var (gensym "END")))
    `(let ((,end-var (%gen-local-label "UNLESS_END")))
       (emit-asm :jr ,cc ,end-var)
       (asm ,@body)
       (emit-local-label ,end-var))))

(defmacro if-flag (cc then-form &optional else-form)
  "Branch on SM83 condition CC: execute THEN-FORM if true, else ELSE-FORM."
  (if (null else-form)
      `(when-flag ,cc ,then-form)
      (let ((else-var (gensym "ELSE"))
            (end-var  (gensym "END")))
        `(let ((,else-var (%gen-local-label "IF_ELSE"))
               (,end-var  (%gen-local-label "IF_END")))
           (emit-asm :jr (%invert-flag ,cc) ,else-var)
           (asm ,then-form)
           (emit-asm :jr ,end-var)
           (emit-local-label ,else-var)
           (asm ,else-form)
           (emit-local-label ,end-var)))))

(defmacro loop-while-flag (cc &body body)
  "Repeat BODY while SM83 condition CC holds at the bottom of the loop."
  (let ((top-var (gensym "LOOP")))
    `(let ((,top-var (%gen-local-label "LOOP")))
       (emit-local-label ,top-var)
       (asm ,@body)
       (emit-asm :jr ,cc ,top-var))))

(defmacro repeat-b (count &body body)
  "Repeat BODY COUNT times using register B as loop counter (COUNT=256 encodes as 0; NIL uses current B)."
  (let ((top-var (gensym "REP-B"))
        (cnt-var (gensym "CNT")))
    `(let ((,top-var (%gen-local-label "REP_B"))
           (,cnt-var ,count))
       (when ,cnt-var
         (emit-asm :ld :b (if (eql ,cnt-var 256) 0 ,cnt-var)))
       (emit-local-label ,top-var)
       (asm ,@body)
       (emit-asm :dec :b)
       (emit-asm :jr :nz ,top-var))))

(defmacro repeat-bc (count &body body)
  "Repeat BODY COUNT times using 16-bit register BC as loop counter (NIL uses current BC).
Note: Clobbers A at the bottom of each iteration to test B|C."
  (let ((top-var (gensym "REP-BC"))
        (cnt-var (gensym "CNT")))
    `(let ((,top-var (%gen-local-label "REP_BC"))
           (,cnt-var ,count))
       (when ,cnt-var
         (emit-asm :ld :bc ,cnt-var))
       (emit-local-label ,top-var)
       (asm ,@body)
       (emit-asm :dec :bc)
       (emit-asm :ld :a :b)
       (emit-asm :or :c)
       (emit-asm :jr :nz ,top-var))))

(defmacro with-saved-regs ((&rest regs) &body body)
  "PUSH REGS on entry and POP them in reverse order on exit."
  `(progn
     ,@(loop for r in regs collect `(emit-asm :push ,r))
     (asm ,@body)
     ,@(loop for r in (reverse regs) collect `(emit-asm :pop ,r))))

;;; ---------------------------------------------------------------------------
;;; 4. Game Boy Color Hardware Idiom Macros
;;; ---------------------------------------------------------------------------

(defmacro wait-vblank ()
  "Spin until PPU scanline LY reaches 144 (VBlank start). Clobbers A."
  `(loop-while-flag :c
     (ldh :a (:ff00+ +rLY+))
     (cp-a 144)))

(defmacro lcd-off-safe ()
  "Safely disable the LCD: checks LCDC bit 7 first; if enabled, waits for VBlank before clearing LCDC. Clobbers A."
  `(progn
     (ldh :a (:ff00+ +rLCDC+))
     (bit-op 7 :a)
     (when-flag :nz
       (wait-vblank)
       (xor-a :a)
       (ldh (:ff00+ +rLCDC+) :a))))

(defmacro lcd-on (&optional (flags #x93))
  "Enable the LCD with LCDC FLAGS (default $93: LCD on, $8000 tiles, OBJ on, BG on). Clobbers A."
  `(progn
     (emit-asm :ld :a ,flags)
     (emit-asm :ldh (list :ff00+ +rLCDC+) :a)))

(defmacro with-vram-bank (bank &body body)
  "Switch CGB VRAM bank (VBK $FF4F) to BANK for BODY, restoring the previous bank on exit. Clobbers A."
  `(progn
     (emit-asm :ldh :a (list :ff00+ +rVBK+))
     (emit-asm :push :af)
     (emit-asm :ld :a ,bank)
     (emit-asm :ldh (list :ff00+ +rVBK+) :a)
     (asm ,@body)
     (emit-asm :pop :af)
     (emit-asm :ldh (list :ff00+ +rVBK+) :a)))

(defmacro with-wram-bank (bank &body body)
  "Switch CGB WRAMX bank (SVBK $FF70) to BANK for BODY, restoring the previous bank on exit. Clobbers A."
  `(progn
     (emit-asm :ldh :a (list :ff00+ +rSVBK+))
     (emit-asm :push :af)
     (emit-asm :ld :a ,bank)
     (emit-asm :ldh (list :ff00+ +rSVBK+) :a)
     (asm ,@body)
     (emit-asm :pop :af)
     (emit-asm :ldh (list :ff00+ +rSVBK+) :a)))

(defmacro with-rom-bank (bank &body body &environment env)
  "Switch MBC5 ROMX bank ($2000) to BANK for BODY and restore bank 1 on exit. Clobbers A."
  (let ((bank-expr (%compile-chroma-expr bank env))
        (bvar (gensym "ROM-BANK")))
    `(let ((,bvar ,bank-expr))
       (cond
         ((and (integerp ,bvar) (> ,bvar 255))
          (emit-asm :ld :a (logand ,bvar #xFF))
          (emit-asm :ld (list :@ +mbc5-rom-bank-lo+) :a)
          (emit-asm :ld :a (logand (ash ,bvar -8) 1))
          (emit-asm :ld (list :@ +mbc5-rom-bank-hi+) :a))
         (t
          (emit-asm :ld :a ,bvar)
          (emit-asm :ld (list :@ +mbc5-rom-bank-lo+) :a)))
       (asm ,@body)
       (emit-asm :ld :a 1)
       (emit-asm :ld (list :@ +mbc5-rom-bank-lo+) :a)
       (when (and (integerp ,bvar) (> ,bvar 255))
         (emit-asm :xor :a)
         (emit-asm :ld (list :@ +mbc5-rom-bank-hi+) :a)))))

(defun %emit-copy-bytes (src dst count)
  (when (eql count 0)
    (return-from %emit-copy-bytes nil))
  (emit-asm :ld :hl src)
  (emit-asm :ld :de dst)
  (if (and (integerp count) (<= 1 count 256))
      (let ((lbl (%gen-local-label "COPY_B")))
        (emit-asm :ld :b (if (= count 256) 0 count))
        (emit-local-label lbl)
        (emit-asm :ld :a '(:hl+))
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :dec :b)
        (emit-asm :jr :nz lbl))
      (let ((lbl (%gen-local-label "COPY_BC")))
        (emit-asm :ld :bc count)
        (emit-local-label lbl)
        (emit-asm :ld :a '(:hl+))
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :dec :bc)
        (emit-asm :ld :a :b)
        (emit-asm :or :c)
        (emit-asm :jr :nz lbl))))

(defmacro copy-bytes (src dst count &environment env)
  "Copy COUNT bytes from SRC (HL) to DST (DE), using an 8-bit B loop for 1..256 or a 16-bit BC loop otherwise."
  `(%emit-copy-bytes ,(%compile-chroma-expr src env)
                     ,(%compile-chroma-expr dst env)
                     ,(%compile-chroma-expr count env)))

(defun %emit-fill-bytes (dst value count)
  (when (eql count 0)
    (return-from %emit-fill-bytes nil))
  (emit-asm :ld :hl dst)
  (if (and (integerp count) (<= 1 count 256))
      (let ((lbl (%gen-local-label "FILL_B")))
        (emit-asm :ld :b (if (= count 256) 0 count))
        (if (eql value 0)
            (emit-asm :xor :a)
            (emit-asm :ld :a value))
        (emit-local-label lbl)
        (emit-asm :ld '(:hl+) :a)
        (emit-asm :dec :b)
        (emit-asm :jr :nz lbl))
      (let ((lbl (%gen-local-label "FILL_BC")))
        (emit-asm :ld :bc count)
        (emit-asm :ld :d value)
        (emit-local-label lbl)
        (emit-asm :ld :a :d)
        (emit-asm :ld '(:hl+) :a)
        (emit-asm :dec :bc)
        (emit-asm :ld :a :b)
        (emit-asm :or :c)
        (emit-asm :jr :nz lbl))))

(defmacro fill-bytes (dst value count &environment env)
  "Fill COUNT bytes starting at DST (HL) with VALUE, using B for 1..256 or BC (+ D) otherwise."
  `(%emit-fill-bytes ,(%compile-chroma-expr dst env)
                     ,(%compile-chroma-expr value env)
                     ,(%compile-chroma-expr count env)))

(defun %emit-load-cgb-palettes (ps-reg pd-reg src count-bytes start-index)
  (let ((lbl (%gen-local-label "CGB_PAL")))
    (emit-asm :ld :a (logior #x80 (logand start-index #x3F)))
    (emit-asm :ldh (list :ff00+ ps-reg) :a)
    (emit-asm :ld :hl src)
    (emit-asm :ld :b (if (eql count-bytes 256) 0 count-bytes))
    (emit-local-label lbl)
    (emit-asm :ld :a '(:hl+))
    (emit-asm :ldh (list :ff00+ pd-reg) :a)
    (emit-asm :dec :b)
    (emit-asm :jr :nz lbl)))

(defmacro load-cgb-bg-palettes (src count-bytes &optional (start-index 0) &environment env)
  "Load COUNT-BYTES of CGB RGB555 palette data from SRC into BG palette RAM starting at byte START-INDEX."
  `(%emit-load-cgb-palettes +rBCPS+ +rBCPD+
                            ,(%compile-chroma-expr src env)
                            ,(%compile-chroma-expr count-bytes env)
                            ,start-index))

(defmacro load-cgb-obj-palettes (src count-bytes &optional (start-index 0) &environment env)
  "Load COUNT-BYTES of CGB RGB555 palette data from SRC into OBJ palette RAM starting at byte START-INDEX."
  `(%emit-load-cgb-palettes +rOCPS+ +rOCPD+
                            ,(%compile-chroma-expr src env)
                            ,(%compile-chroma-expr count-bytes env)
                            ,start-index))

(defun %emit-install-oam-dma-hram (hram-addr)
  ;; Standard 10-byte OAM DMA HRAM routine (2-byte load or 8-byte arg-in-A + 2 NOPs):
  ;;   ldh [$FF46], a   ; E0 46
  ;;   ld  a, $28       ; 3E 28  (40 iterations * 4 M-cycles = 160 M-cycles)
  ;; .wait:
  ;;   dec a            ; 3D
  ;;   jr  nz, .wait    ; 20 FD
  ;;   ret              ; C9
  ;;   nop              ; 00  (pad to 10 bytes for classic HRAM slot convention)
  ;;   nop              ; 00
  (let ((code-lbl (%gen-local-label "DMA_CODE"))
        (copy-lbl (%gen-local-label "DMA_COPY"))
        (done-lbl (%gen-local-label "DMA_DONE"))
        (c-init (if (integerp hram-addr)
                    (logand hram-addr #xFF)
                    (list 'low hram-addr))))
    (emit-asm :ld :hl code-lbl)
    (emit-asm :ld :c c-init)
    (emit-asm :ld :b 10)
    (emit-local-label copy-lbl)
    (emit-asm :ld :a '(:hl+))
    (emit-asm :ldh '(:c) :a)
    (emit-asm :inc :c)
    (emit-asm :dec :b)
    (emit-asm :jr :nz copy-lbl)
    (emit-asm :jr done-lbl)
    (emit-local-label code-lbl)
    (emit-bytes #xE0 #x46 #x3E #x28 #x3D #x20 #xFD #xC9 #x00 #x00)
    (emit-local-label done-lbl)))

(defmacro install-oam-dma-hram (&optional (hram-addr +hram-base+) &environment env)
  "Copy the 10-byte OAM DMA wait routine into HRAM at HRAM-ADDR (default $FF80).
Call via TRIGGER-OAM-DMA with shadow OAM high-byte page in A."
  `(%emit-install-oam-dma-hram ,(%compile-chroma-expr hram-addr env)))

(defun %emit-trigger-oam-dma (shadow-oam hram-addr)
  (let ((page-expr (cond
                     ((integerp shadow-oam)
                      (if (>= shadow-oam #x100)
                          (logand (ash shadow-oam -8) #xFF)
                          (logand shadow-oam #xFF)))
                     (t
                      (list 'high shadow-oam)))))
    (emit-asm :ld :a page-expr)
    (emit-asm :call hram-addr)))

(defmacro trigger-oam-dma (&optional (shadow-oam #xC0) (hram-addr +hram-base+) &environment env)
  "Trigger OAM DMA from SHADOW-OAM (high byte page like $C0, address like $C000, or symbol) via HRAM-ADDR."
  `(%emit-trigger-oam-dma ,(%compile-chroma-expr shadow-oam env)
                          ,(%compile-chroma-expr hram-addr env)))

(defun %emit-read-joypad-mask (dest-addr)
  ;; Active-high bitmask matching SameBoy GB_key_mask_t:
  ;;   bit0=Right, bit1=Left, bit2=Up, bit3=Down,
  ;;   bit4=A, bit5=B, bit6=Select, bit7=Start
  ;; Select D-pad (P14 low = $20)
  (emit-asm :ld :a #x20)
  (emit-asm :ldh (list :ff00+ +rJOYP+) :a)
  (emit-asm :ldh :a (list :ff00+ +rJOYP+))
  (emit-asm :ldh :a (list :ff00+ +rJOYP+))
  (emit-asm :ldh :a (list :ff00+ +rJOYP+))
  (emit-asm :cpl)
  (emit-asm :and #x0F)
  (emit-asm :ld :b :a)

  ;; Select action buttons (P15 low = $10)
  (emit-asm :ld :a #x10)
  (emit-asm :ldh (list :ff00+ +rJOYP+) :a)
  (emit-asm :ldh :a (list :ff00+ +rJOYP+))
  (emit-asm :ldh :a (list :ff00+ +rJOYP+))
  (emit-asm :ldh :a (list :ff00+ +rJOYP+))
  (emit-asm :cpl)
  (emit-asm :and #x0F)
  (emit-asm :swap :a)
  (emit-asm :or :b)
  (emit-asm :ld :b :a)

  ;; Deselect both joypad lines ($30) and return mask in A
  (emit-asm :ld :a #x30)
  (emit-asm :ldh (list :ff00+ +rJOYP+) :a)
  (emit-asm :ld :a :b)

  (when dest-addr
    (if (and (integerp dest-addr) (<= #xFF00 dest-addr #xFFFF))
        (emit-asm :ldh (list :ff00+ dest-addr) :a)
        (emit-asm :ld (list :@ dest-addr) :a))))

(defmacro read-joypad-mask (&optional dest-addr &environment env)
  "Read D-pad and buttons into an active-high mask in A (matching GB_key_mask_t:
bit0=R, 1=L, 2=U, 3=D, 4=A, 5=B, 6=Sel, 7=Start). Optionally stores to DEST-ADDR. Clobbers A, B."
  `(%emit-read-joypad-mask ,(if dest-addr (%compile-chroma-expr dest-addr env) nil)))
