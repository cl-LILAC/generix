;;;; Standalone test suite for CHROMA Phase 2A Track 2:
;;;; MBC5 Bank Packer, Two-Pass Linker, Live Patcher & RGBDS Exporter.
;;;;
;;;; Builds IR programs directly (zero dependency on Track 1 files).
;;;; Run with:
;;;;   sbcl --noinform --non-interactive --load tests/test-chroma-linker.lisp

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(let* ((root (make-pathname :name nil :type nil :version nil
                            :directory (butlast (pathname-directory *load-truename*))
                            :defaults *load-truename*)))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system "generix/gbc-studio")
  (dolist (rel '("apps/chroma/package.lisp"
                 "apps/chroma/ir.lisp"
                 "apps/chroma/linker.lisp"
                 "apps/chroma/rgbds-export.lisp"))
    (load (merge-pathnames rel root))))

(defpackage #:generix.chroma-linker-tests
  (:use #:cl #:generix.test-helpers #:generix.chroma)
  (:local-nicknames (#:gbc #:generix.gbc-studio)))

(in-package #:generix.chroma-linker-tests)

;;; ---------------------------------------------------------------------------
;;; Direct IR Builders (Track-1-Independent Helpers)
;;; ---------------------------------------------------------------------------

(defun ir-label (name &key local-p parent)
  (emit-item (make-chroma-label :name (normalize-symbol-name name)
                                :local-p (and local-p t)
                                :parent parent)))

(defun ir-insn (bytes asm-text &key (cycles 4) op fixup)
  (let ((vec (coerce bytes 'simple-vector)))
    (emit-item (make-chroma-insn :op op
                                 :bytes vec
                                 :size (length vec)
                                 :cycles cycles
                                 :fixup fixup
                                 :asm-text asm-text))))

(defun ir-bytes (octets)
  (let ((arr (make-array (length octets) :element-type '(unsigned-byte 8)
                                         :initial-contents octets)))
    (emit-item (make-chroma-bytes :data arr))))

(defun ir-word (expr)
  (emit-item (make-chroma-word :expr expr)))

(defun ir-space (count &optional (fill 0))
  (emit-item (make-chroma-space :count count :fill fill)))

(defun ir-align (boundary &optional (fill 0))
  (emit-item (make-chroma-align :boundary boundary :fill fill)))

(defun u16-le (rom off)
  (logior (aref rom off) (ash (aref rom (1+ off)) 8)))

(defun u16-be (rom off)
  (logior (ash (aref rom off) 8) (aref rom (1+ off))))

(defun signals-link-error-p (thunk)
  (handler-case
      (progn (funcall thunk) nil)
    (chroma-link-error () t)))

;;; ---------------------------------------------------------------------------
;;; 1. ROM Sizing, Header, Logo, Auto-Entry Stub & Checksums
;;; ---------------------------------------------------------------------------

(defun test-rom-sizes-and-header ()
  (run-check "valid-rom-size-bytes maps minimums to exact power-of-two MBC5 ROM sizes"
    (and (= (valid-rom-size-bytes 0)       32768)
         (= (valid-rom-size-bytes 32768)   32768)
         (= (valid-rom-size-bytes 32769)   65536)
         (= (valid-rom-size-bytes 49152)   65536)
         (= (valid-rom-size-bytes 65536)   65536)
         (= (valid-rom-size-bytes 131072)  131072)
         (= (valid-rom-size-bytes 8388608) 8388608)
         (signals-link-error-p (lambda () (valid-rom-size-bytes 8388609)))))

  (let ((prog (with-chroma-program (p "HeaderTest" :title "chroma-test"
                                                   :cgb-mode :cgb-only
                                                   :mbc :mbc5+ram+battery
                                                   :ram-size 32768)
                ;; Fixed VBlank vector at $0040
                (with-section ("VBlankVec" :kind :rom0 :fixed-address +vec-vblank+)
                  (ir-label "VBlankHandler")
                  (ir-insn '(#xD9) "reti" :cycles 16 :op :reti))
                ;; Floating ROM0 Start section -> placed at $0150
                (with-section ("StartSec" :kind :rom0)
                  (ir-label "Start")
                  (ir-insn '(#x3E #x42) "ld a, $42" :cycles 8 :op :ld)
                  (ir-insn '(#xE0 #x00) "ldh [$FF00+hScratch], a"
                           :cycles 12 :op :ldh
                           :fixup (make-chroma-fixup :kind :ff00+n :offset 1 :expr "hScratch"))
                  (ir-insn '(#x18 #x00) "jr .halt"
                           :cycles 12 :op :jr
                           :fixup (make-chroma-fixup :kind :s8-rel :offset 1 :expr ".halt" :origin-delta 2))
                  (ir-label ".halt" :local-p t)
                  (ir-insn '(#x76) "halt" :cycles 4 :op :halt))
                ;; HRAM variable at $FF80
                (with-section ("HramVars" :kind :hram)
                  (ir-label "hScratch")
                  (ir-space 1))
                ;; WRAM0 variable at $C000
                (with-section ("WramVars" :kind :wram0)
                  (ir-label "wFrame")
                  (ir-space 2)))))
    (assemble-program prog)
    (let ((rom (program-rom-octets prog)))
      (run-check "ROM size is 32 KiB, unallocated bytes filled with $FF, compile-time-ms recorded"
        (and (= (length rom) 32768)
             (= (aref rom #x0000) #xFF)
             (= (aref rom #x7FFF) #xFF)
             (>= (program-compile-time-ms prog) 0.0d0)))
      (run-check "Fixed VBlank vector placed at $0040 and floating Start placed at $0150"
        (and (= (aref rom #x0040) #xD9)
             (= (section-resolved-address (find-section "StartSec" prog)) #x0150)
             (= (aref rom #x0150) #x3E)
             (= (aref rom #x0151) #x42)))
      (run-check "Auto-emitted $0100 entry stub is `NOP; JP $0150`"
        (and (= (aref rom #x0100) #x00)
             (= (aref rom #x0101) #xC3)
             (= (u16-le rom #x0102) #x0150)))
      (run-check "LDH :ff00+n fixup resolved hScratch ($FF80) to $80"
        (and (= (aref rom #x0152) #xE0)
             (= (aref rom #x0153) #x80)))
      (run-check "Nintendo logo at $0104..$0133 matches +nintendo-logo-bytes+ byte-for-byte"
        (loop for i from 0 below 48
              always (= (aref rom (+ #x0104 i)) (aref +nintendo-logo-bytes+ i))))
      (run-check "Header title, CGB flag ($C0), MBC5+RAM+BATTERY ($1B), ROM code (0), RAM code (3)"
        (and (string= (coerce (loop for i from 0 below 11
                                    collect (code-char (aref rom (+ #x0134 i))))
                              'string)
                      "CHROMA-TEST")
             (= (aref rom (+ #x0134 11)) 0)
             (= (aref rom #x0143) #xC0)
             (= (aref rom #x0147) #x1B)
             (= (aref rom #x0148) #x00)
             (= (aref rom #x0149) #x03)))
      (run-check "Header checksum ($014D) and big-endian global checksum ($014E..$014F) match exact formulas"
        (and (= (aref rom #x014D) (compute-header-checksum rom))
             (= (u16-be rom #x014E) (compute-global-checksum rom))))))

  ;; Explicit fixed $0100 entry suppresses auto-stub
  (let ((prog2 (with-chroma-program (p "CustomEntry" :title "CUSTOM")
                 (with-section ("Entry" :kind :rom0 :fixed-address #x0100)
                   (ir-insn '(#xF3) "di" :op :di)
                   (ir-insn '(#xC3 #x00 #x00) "jp RealMain"
                            :cycles 16 :op :jp
                            :fixup (make-chroma-fixup :kind :u16 :offset 1 :expr "RealMain")))
                 (with-section ("Code" :kind :rom0 :align 16)
                   (ir-label "RealMain")
                   (ir-insn '(#x00) "nop" :op :nop)
                   (ir-align 16 #xAA)
                   (ir-label "AlignedAfter")
                   (ir-insn '(#xC9) "ret" :cycles 16 :op :ret)))))
    (link-program prog2)
    (let ((rom (program-rom-octets prog2))
          (sym-aligned (gethash "AlignedAfter" (program-symbols prog2))))
      (run-check "Explicit $0100 entry section overrides auto-stub and chroma-align pads cleanly"
        (and (= (aref rom #x0100) #xF3)
             (= (aref rom #x0101) #xC3)
             (= (u16-le rom #x0102) #x0150)
             sym-aligned
             (= (csym-address sym-aligned) #x0160)
             (= (aref rom #x0151) #xAA)
             (= (aref rom #x015F) #xAA)
             (= (aref rom #x0160) #xC9))))))

;;; ---------------------------------------------------------------------------
;;; 2. MBC5 Auto-Packing Across Banks, Relocation & Overlap/Capacity Errors
;;; ---------------------------------------------------------------------------

(defun test-mbc5-auto-packing-and-errors ()
  (let ((prog (with-chroma-program (p "MultiBank" :title "MULTIBANK" :mbc :mbc5)
                (with-section ("Main" :kind :rom0)
                  (ir-label "Start")
                  ;; LD A, BANK(BigB) via :bank fixup
                  (ir-insn '(#x3E #x00) "ld a, BANK(BigB)"
                           :cycles 8 :op :ld
                           :fixup (make-chroma-fixup :kind :bank :offset 1 :expr "BigB"))
                  ;; LD A, (:bank BigC) via :u8 expression
                  (ir-insn '(#x3E #x00) "ld a, BANK(BigC)"
                           :cycles 8 :op :ld
                           :fixup (make-chroma-fixup :kind :u8 :offset 1 :expr '(:bank "BigC")))
                  ;; Pointer table using chroma-word + (:bank ...)
                  (ir-word "BigA")
                  (ir-word "BigB")
                  (ir-word '(:bank "BigB")))
                ;; 4 auto-packed ROMX sections totaling 29 KiB -> must pack into 2 ROMX banks
                ;; BFD order: 10000 (bank 1, free 6384), 9000 (bank 2, free 7384),
                ;; 6000 (best fit -> bank 1: 10000+6000=16000, free 384 < 1384),
                ;; 4000 (bank 2: 9000+4000=13000, free 3384) -> 2 ROMX banks = 3 total banks -> 64 KiB ROM!
                (with-section ("SecBigA" :kind :romx :bank :auto)
                  (ir-label "BigA")
                  (ir-space 10000 #x11))
                (with-section ("SecBigB" :kind :romx :bank :auto)
                  (ir-label "BigB")
                  (ir-space 9000 #x22))
                (with-section ("SecBigC" :kind :romx :bank :auto)
                  (ir-label "BigC")
                  (ir-space 6000 #x33))
                (with-section ("SecBigD" :kind :romx :bank :auto)
                  (ir-label "BigD")
                  (ir-space 4000 #x44))
                ;; WRAMX auto-banked sections
                (with-section ("WramBuf1" :kind :wramx :bank :auto)
                  (ir-label "wBuf1")
                  (ir-space 3000))
                (with-section ("WramBuf2" :kind :wramx :bank :auto)
                  (ir-label "wBuf2")
                  (ir-space 3000)))))
    (assemble-program prog)
    (let* ((rom (program-rom-octets prog))
           (sa (find-section "SecBigA" prog))
           (sb (find-section "SecBigB" prog))
           (sc (find-section "SecBigC" prog))
           (sd (find-section "SecBigD" prog))
           (wb1 (find-section "WramBuf1" prog))
           (wb2 (find-section "WramBuf2" prog))
           (report (program-bank-report prog)))
      (run-check "MBC5 BFD auto-packer packs 29 KiB into 2 ROMX banks -> 64 KiB ROM (size code 1)"
        (and (= (length rom) 65536)
             (= (aref rom #x0148) 1)
             (= (section-resolved-bank sa) 1)
             (= (section-resolved-bank sb) 2)
             (= (section-resolved-bank sc) 1)
             (= (section-resolved-bank sd) 2)))
      (run-check "Auto-packed sections in same bank do not overlap and bytes land at exact ROM offsets"
        (let* ((a-start (section-resolved-address sa))
               (c-start (section-resolved-address sc))
               (b-start (section-resolved-address sb))
               (d-start (section-resolved-address sd))
               (off-b (+ (* (section-resolved-bank sb) 16384) (- b-start #x4000)))
               (off-c (+ (* (section-resolved-bank sc) 16384) (- c-start #x4000))))
          (and (<= #x4000 a-start)
               (<= (+ a-start 10000) c-start)
               (<= (+ c-start 6000) #x8000)
               (<= (+ b-start 9000) d-start)
               (<= (+ d-start 4000) #x8000)
               (= (aref rom off-b) #x22)
               (= (aref rom off-c) #x33))))
      (run-check "(bank sym) fixup and chroma-word expressions resolve to assigned MBC5 bank numbers"
        (and (= (aref rom #x0151) (section-resolved-bank sb))
             (= (aref rom #x0153) (section-resolved-bank sc))
             (= (u16-le rom #x0154) (section-resolved-address sa))
             (= (u16-le rom #x0156) (section-resolved-address sb))
             (= (u16-le rom #x0158) (section-resolved-bank sb))))
      (run-check "WRAMX :auto splits two 3000-byte buffers into WRAM banks 1 and 2"
        (and (= (section-resolved-bank wb1) 1)
             (= (section-resolved-bank wb2) 2)
             (= (section-resolved-address wb1) #xD000)
             (= (section-resolved-address wb2) #xD000)))
      (run-check "program-bank-report accurately reports banks 0..3 with used+free=16384"
        (let ((b0 (nth 0 report))
              (b1 (nth 1 report))
              (b2 (nth 2 report))
              (b3 (nth 3 report)))
          (and (= (length report) 4)
               (= (getf b0 :bank) 0) (= (+ (getf b0 :used) (getf b0 :free)) 16384)
               (= (getf b1 :bank) 1) (= (getf b1 :used) 16000) (= (getf b1 :free) 384)
               (= (getf b2 :bank) 2) (= (getf b2 :used) 13000) (= (getf b2 :free) 3384)
               (= (getf b3 :bank) 3) (= (getf b3 :used) 0)     (= (getf b3 :free) 16384)
               (member "SecBigA" (getf b1 :sections) :test #'string=)
               (member "SecBigC" (getf b1 :sections) :test #'string=)
               (member "SecBigB" (getf b2 :sections) :test #'string=)
               (member "SecBigD" (getf b2 :sections) :test #'string=))))))

  ;; Error checks: section > 16384 bytes, overlapping fixed sections, bad LDH address
  (run-check "Section larger than 16384 bytes signals chroma-link-error"
    (signals-link-error-p
     (lambda ()
       (let ((p (with-chroma-program (pr "TooBig")
                  (with-section ("Giant" :kind :romx :bank :auto)
                    (ir-space 16385)))))
         (assemble-program p)))))

  (run-check "Overlapping fixed sections signal chroma-link-error"
    (signals-link-error-p
     (lambda ()
       (let ((p (with-chroma-program (pr "Overlap")
                  (with-section ("Fix1" :kind :romx :bank 1 :fixed-address #x4000)
                    (ir-space 16))
                  (with-section ("Fix2" :kind :romx :bank 1 :fixed-address #x4008)
                    (ir-space 16)))))
         (assemble-program p)))))

  (run-check "Out-of-range :ff00+n LDH operand signals chroma-link-error"
    (signals-link-error-p
     (lambda ()
       (let ((p (with-chroma-program (pr "BadLdh")
                  (with-section ("Main" :kind :rom0)
                    (ir-insn '(#xE0 #x00) "ldh [$C000], a"
                             :fixup (make-chroma-fixup :kind :ff00+n :offset 1 :expr #xC000))))))
         (assemble-program p))))))

;;; ---------------------------------------------------------------------------
;;; 3. Relative JR Fixups (Forward, Backward, Local Labels & Out-of-Range)
;;; ---------------------------------------------------------------------------

(defun test-relative-jr-and-local-labels ()
  (let ((prog (with-chroma-program (p "JrTest" :title "JRTEST")
                (with-section ("Main" :kind :rom0)
                  (ir-label "FuncA")
                  (ir-label ".loop" :local-p t)
                  (ir-insn '(#x3C) "inc a" :op :inc)
                  ;; Forward jump over 1 byte (NOP) -> delta = +1
                  (ir-insn '(#x28 #x00) "jr z, .done"
                           :cycles 12 :op :jr
                           :fixup (make-chroma-fixup :kind :s8-rel :offset 1 :expr ".done" :origin-delta 2))
                  (ir-insn '(#x00) "nop" :op :nop)
                  (ir-label ".done" :local-p t)
                  ;; Backward jump from $0156 (next PC) to $0150 -> delta = -6 = #xFA
                  (ir-insn '(#x18 #x00) "jr .loop"
                           :cycles 12 :op :jr
                           :fixup (make-chroma-fixup :kind :s8-rel :offset 1 :expr ".loop" :origin-delta 2))
                  ;; Second function with its own `.loop` local label (must not collide!)
                  (ir-label "FuncB")
                  (ir-label ".loop" :local-p t)
                  ;; Tight infinite loop: next PC = self + 2, target = self -> delta = -2 = #xFE
                  (ir-insn '(#x18 #x00) "jr .loop"
                           :cycles 12 :op :jr
                           :fixup (make-chroma-fixup :kind :s8-rel :offset 1 :expr ".loop" :origin-delta 2))))))
    (assemble-program prog)
    (let ((rom (program-rom-octets prog)))
      (run-check "Forward and backward JR fixups and scoped .local labels encode exact signed deltas"
        (and (= (aref rom #x0151) #x28)
             (= (aref rom #x0152) #x01)   ; +1 forward to .done
             (= (aref rom #x0154) #x18)
             (= (aref rom #x0155) #xFA)   ; -6 backward to FuncA.loop
             (= (aref rom #x0156) #x18)
             (= (aref rom #x0157) #xFE)   ; -2 backward to FuncB.loop
             (= (csym-address (gethash "FuncA.loop" (program-symbols prog))) #x0150)
             (= (csym-address (gethash "FuncB.loop" (program-symbols prog))) #x0156)))))

  (run-check "Out-of-range forward JR (delta = +128) signals chroma-link-error"
    (signals-link-error-p
     (lambda ()
       (let ((p (with-chroma-program (pr "JrFarFwd")
                  (with-section ("Main" :kind :rom0)
                    (ir-insn '(#x18 #x00) "jr Far"
                             :fixup (make-chroma-fixup :kind :s8-rel :offset 1 :expr "Far" :origin-delta 2))
                    (ir-space 128 #x00)
                    (ir-label "Far")
                    (ir-insn '(#x00) "nop")))))
         (assemble-program p)))))

  (run-check "Out-of-range backward JR (delta = -129) signals chroma-link-error"
    (signals-link-error-p
     (lambda ()
       (let ((p (with-chroma-program (pr "JrFarBack")
                  (with-section ("Main" :kind :rom0)
                    (ir-label "Back")
                    (ir-space 127 #x00)
                    (ir-insn '(#x18 #x00) "jr Back"
                             :fixup (make-chroma-fixup :kind :s8-rel :offset 1 :expr "Back" :origin-delta 2))))))
         (assemble-program p))))))

;;; ---------------------------------------------------------------------------
;;; 4. `.sym` Round-Trip via `generix.gbc-studio` & File Emission
;;; ---------------------------------------------------------------------------

(defun test-sym-roundtrip-and-write-files ()
  (let ((prog (with-chroma-program (p "SymRoundTrip" :title "SYMTEST")
                (with-section ("Main" :kind :rom0)
                  (ir-label "Start")
                  (ir-insn '(#x00) "nop")
                  (ir-label ".inner" :local-p t)
                  (ir-insn '(#xC9) "ret"))
                (with-section ("Bank2Code" :kind :romx :bank 2)
                  (ir-label "UpdatePlayer")
                  (ir-insn '(#x3C) "inc a")
                  (ir-insn '(#xC9) "ret"))
                (with-section ("Wram0" :kind :wram0)
                  (ir-label "wScore")
                  (ir-space 2)))))
    (assemble-program prog)
    (let* ((sym-text (program-sym-text prog))
           (live-tab (program-symbol-table prog))
           (parsed-tab (with-input-from-string (in sym-text)
                         (gbc:parse-sym-stream in))))
      (run-check "program-symbol-table is a live gbc-symbol-table resolving ROM0, local, ROMX, and WRAM symbols"
        (let ((s-start (gbc:resolve-symbol-by-name live-tab "Start"))
              (s-inner (gbc:resolve-symbol-by-name live-tab "Start.inner"))
              (s-upd   (gbc:resolve-symbol-by-name live-tab "UpdatePlayer"))
              (s-score (gbc:resolve-symbol-by-name live-tab "wScore")))
          (and (typep live-tab 'gbc:gbc-symbol-table)
               s-start (= (gbc:sym-bank s-start) 0) (= (gbc:sym-address s-start) #x0150)
               s-inner (= (gbc:sym-bank s-inner) 0) (= (gbc:sym-address s-inner) #x0151)
               s-upd   (= (gbc:sym-bank s-upd)   2) (= (gbc:sym-address s-upd)   #x4000)
               s-score (= (gbc:sym-address s-score) #xC000))))
      (run-check "program-sym-text round-trips cleanly through generix.gbc-studio:parse-sym-stream"
        (and (= (gbc:symbol-table-count parsed-tab) (gbc:symbol-table-count live-tab))
             (multiple-value-bind (sym off) (gbc:resolve-address parsed-tab #x4001 :bank 2)
               (and sym (string= (gbc:sym-name sym) "UpdatePlayer") (= off 1))))))

    (with-temp-dir (dir "chroma-write-test-")
      (let ((rom-path (merge-pathnames "out.gbc" dir)))
        (multiple-value-bind (rp sp) (write-rom-files prog rom-path)
          (run-check "write-rom-files emits .gbc binary and sibling .sym text file"
            (and (probe-file rp)
                 (probe-file sp)
                 (= (with-open-file (in rp :element-type '(unsigned-byte 8)) (file-length in))
                    (length (program-rom-octets prog)))
                 (not (null (gbc:resolve-symbol-by-name (gbc:load-symbol-file sp) "UpdatePlayer"))))))))))

;;; ---------------------------------------------------------------------------
;;; 5. Live Incremental Hot-Patch (`try-patch-section`)
;;; ---------------------------------------------------------------------------

(defun test-try-patch-section ()
  (let ((prog (with-chroma-program (p "PatchTest" :title "PATCHTEST")
                (with-section ("Main" :kind :rom0)
                  (ir-label "Start")
                  ;; 6 bytes total -> slot capacity = 6
                  (ir-insn '(#x3E #x01) "ld a, $01")
                  (ir-insn '(#xEA #x00 #xC0) "ld [$C000], a")
                  (ir-insn '(#xC9) "ret"))
                (with-section ("Helper" :kind :romx :bank 2)
                  (ir-label "Bank2Helper")
                  ;; 8 bytes total -> slot capacity = 8
                  (ir-insn '(#x3E #x10) "ld a, $10")
                  (ir-insn '(#x06 #x04) "ld b, $04")
                  (ir-insn '(#x80) "add a, b")
                  (ir-insn '(#xEA #x01 #xC0) "ld [$C001], a")))))
    (assemble-program prog)
    ;; Patch 1: smaller replacement (3 bytes into 6-byte ROM0 slot) -> succeeds + 3 NOP slack bytes
    (let ((small-main (make-chroma-section "Main" :kind :rom0)))
      (let ((*current-section* small-main))
        (ir-label "Start")
        (ir-insn '(#x3E #x99) "ld a, $99")
        (ir-insn '(#xC9) "ret"))
      (multiple-value-bind (patched off bank addr ok)
          (try-patch-section prog "Main" small-main)
        (let ((rom (program-rom-octets prog)))
          (run-check "try-patch-section succeeds in ROM0 when <= slot capacity, pads NOPs, updates checksum"
            (and ok
                 (= bank 0)
                 (= addr #x0150)
                 (= off #x0150)
                 (= (length patched) 6)
                 (equal (coerce patched 'list) '(#x3E #x99 #xC9 #x00 #x00 #x00))
                 (= (aref rom #x0150) #x3E)
                 (= (aref rom #x0151) #x99)
                 (= (aref rom #x0152) #xC9)
                 (= (aref rom #x0153) #x00)
                 (= (aref rom #x0155) #x00)
                 (= (u16-be rom #x014E) (compute-global-checksum rom)))))))

    ;; Patch 2: banked ROMX patch referencing ROM0 symbol + local label
    (let ((new-helper (make-chroma-section "Helper" :kind :romx :bank 2)))
      (let ((*current-section* new-helper))
        (ir-label "Bank2Helper")
        (ir-label ".top" :local-p t)
        (ir-insn '(#xCD #x00 #x00) "call Start"
                 :fixup (make-chroma-fixup :kind :u16 :offset 1 :expr "Start"))
        (ir-insn '(#x18 #x00) "jr .top"
                 :fixup (make-chroma-fixup :kind :s8-rel :offset 1 :expr ".top" :origin-delta 2)))
      (multiple-value-bind (patched off bank addr ok)
          (try-patch-section prog "Helper" new-helper)
        (let ((rom (program-rom-octets prog)))
          (run-check "try-patch-section computes banked ROM file offset and resolves cross-section + local fixups"
            (and ok
                 (= bank 2)
                 (= addr #x4000)
                 (= off 32768) ; 2 * 16384 + ($4000 - $4000)
                 (= (length patched) 8)
                 ;; CD 50 01 (call $0150), 18 FB (jr -5 to $4000), 00 00 00 (NOP pad)
                 (equal (coerce patched 'list) '(#xCD #x50 #x01 #x18 #xFB #x00 #x00 #x00))
                 (= (aref rom 32768) #xCD)
                 (= (u16-le rom 32769) #x0150)
                 (= (u16-be rom #x014E) (compute-global-checksum rom)))))))

    ;; Patch 3: overflow (> slot capacity = 6) -> returns NILs without mutating ROM
    (let ((too-big (make-chroma-section "Main" :kind :rom0))
          (before-byte (aref (program-rom-octets prog) #x0151)))
      (let ((*current-section* too-big))
        (ir-space 7 #x77))
      (multiple-value-bind (patched off bank addr ok)
          (try-patch-section prog "Main" too-big)
        (run-check "try-patch-section returns all NILs without mutation when overflowing slot capacity"
          (and (null ok) (null patched) (null off) (null bank) (null addr)
               (= (aref (program-rom-octets prog) #x0151) before-byte)))))))

;;; ---------------------------------------------------------------------------
;;; 6. RGBDS `.asm` Exporter
;;; ---------------------------------------------------------------------------

(defun test-rgbds-exporter ()
  (let ((prog (with-chroma-program (p "ExportDemo" :title "EXPORTDEMO")
                (with-section ("Boot" :kind :rom0)
                  (ir-label "Start")
                  (ir-insn '(#x3E #x80) "ld a, $80")
                  (ir-label ".loop" :local-p t)
                  (ir-insn '(#x18 #xFE) "jr .loop")
                  (ir-bytes '(#xDE #xAD #xBE #xEF))
                  (ir-word "Bank1Data"))
                (with-section ("DataBank1" :kind :romx :bank 1)
                  (ir-label "Bank1Data")
                  (ir-space 4 #x55))
                (with-section ("WramState" :kind :wram0)
                  (ir-label "wTick")
                  (ir-space 2))
                (with-section ("HramState" :kind :hram)
                  (ir-label "hDma")
                  (ir-space 10)))))
    (assemble-program prog)
    (let ((asm (export-program-to-rgbds prog)))
      (run-check "export-program-to-rgbds emits SECTION headers, labels, instructions, db/dw/ds, and bank summary"
        (and (stringp asm)
             (not (null (search "SECTION \"Boot\", ROM0[$0150]" asm)))
             (not (null (search "SECTION \"DataBank1\", ROMX, BANK[1]" asm)))
             (not (null (search "SECTION \"WramState\", WRAM0" asm)))
             (not (null (search "SECTION \"HramState\", HRAM" asm)))
             (not (null (search "Start:" asm)))
             (not (null (search ".loop:" asm)))
             (not (null (search "ld a, $80" asm)))
             (not (null (search "db $DE, $AD, $BE, $EF" asm)))
             (not (null (search "dw Bank1Data" asm)))
             (not (null (search "ds 4, $55" asm)))
             (not (null (search "ds 10" asm)))
             (not (null (search "Bank Usage Summary" asm))))))

    (with-temp-dir (dir "chroma-rgbds-test-")
      (let ((out-path (merge-pathnames "export.asm" dir)))
        (write-rgbds-file prog out-path)
        (run-check "write-rgbds-file writes non-empty .asm file to disk"
          (and (probe-file out-path)
               (> (with-open-file (in out-path) (file-length in)) 100)))))))

;;; ---------------------------------------------------------------------------
;;; Entry Point
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-linker-and-rgbds-export")
  (test-rom-sizes-and-header)
  (test-mbc5-auto-packing-and-errors)
  (test-relative-jr-and-local-labels)
  (test-sym-roundtrip-and-write-files)
  (test-try-patch-section)
  (test-rgbds-exporter))
