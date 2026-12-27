;;;; Native CHROMA Studio UI, Custom Motif Widgets & Genera Presentations.
;;;;
;;;; Loads cleanly on top of generix/core + apps/gbc-studio/package.lisp +
;;;; apps/gbc-studio/protocol.lisp. Optional Track 2 (symbols/disasm) and
;;;; Track 4 (agentic) integrations are resolved dynamically via FBOUNDP/FUNCALL
;;;; with clean standalone fallbacks.

(in-package #:generix.gbc-studio)

;;; ---------------------------------------------------------------------------
;;; 1. Global State & Constants
;;; ---------------------------------------------------------------------------

(defvar *active-gbc-studio* nil
  "The most recently created or focused GBC-STUDIO-APP instance.")

(defvar *gbc-studios* nil
  "List of all currently open GBC-STUDIO-APP instances.")

(defvar *gbc-studio-recent-roms* nil
  "MRU list of recently loaded .gb/.gbc ROM paths (most recent first, max 16).")

(defparameter *gbc-studio-rom-directories*
  '(("HOMEBREW" . "~/Repos/homebrew-dev/")
    ("GBC"      . "~/syncthing/roms/gbc/")
    ("GB"       . "~/syncthing/roms/gb/")
    ("BUILD"    . "build/")
    ("HOME"     . "~/"))
  "Quick-place (LABEL . DIRECTORY) pairs offered in the CHROMA Studio ROM picker.")

(defparameter *studio-view-modes* #(:debug :play :blinkenlights)
  "Ordered CHROMA Studio display modes: full debugger, expanded play view, and Blinkenlights live front panel.")

(defparameter *studio-tabs* #(:cpu :vram :oam :memory :breaks :search :cdl :diff :link)
  "Ordered LAB inspector tab keywords matching the 9-tab UI-TAB-VIEW.")

(defparameter *studio-tab-titles* '("CPU" "VRAM" "OAM" "Memory" "Breaks" "RAM" "CDL" "DIFF" "LINK")
  "Display titles for the 9 LAB inspector tabs.")

(defparameter *studio-make-tabs* #(:cart :spr :pal :map :sfx :uge :data)
  "Ordered MAKE toolkit tab keywords matching the 7-tab CHROMA Studio maker deck.")

(defparameter *studio-make-tab-titles* '("CART" "SPR" "PAL" "MAP/UI" "SFX" ".UGE" "DATA")
  "Display titles for the 7 MAKE toolkit tabs.")

(defparameter *studio-hack-tabs* #(:code :lift :patch :diff)
  "Ordered HACK ROM-hacking & disassembly tab keywords matching the 4-tab CHROMA Studio hack deck.")

(defparameter *studio-hack-tab-titles* '("CODE" "LIFT" "PATCH" "DIFF")
  "Display titles for the 4 HACK ROM-hacking & disassembly tabs.")

(defparameter *studio-palette-modes* #(:auto :grayscale :bg :obj)
  "Tileset preview palette modes cycled by the VRAM header button.")

(defconstant +gbc-frame-interval-ticks+
  (max 1 (round (* internal-time-units-per-second 10000) 597275))
  "Exact Game Boy Color 59.7275 Hz frame period in internal-time units.")

;;; ---------------------------------------------------------------------------
;;; 2. Formatting, Color & Optional Cross-Track Helpers
;;; ---------------------------------------------------------------------------

(declaim (inline %bgra32->rgba32))
(defun %bgra32->rgba32 (bgra)
  "Convert protocol 0xAARRGGBB (little-endian BGRA32) to Generix canvas 0xRRGGBBAA."
  (declare (type (unsigned-byte 32) bgra))
  (let ((a (ldb (byte 8 24) bgra))
        (r (ldb (byte 8 16) bgra))
        (g (ldb (byte 8 8) bgra))
        (b (ldb (byte 8 0) bgra)))
    (logior (ash r 24) (ash g 16) (ash b 8) a)))

(defun %bgra32->hex-rgb (bgra)
  (format nil "#~2,'0X~2,'0X~2,'0X"
          (ldb (byte 8 16) bgra)
          (ldb (byte 8 8) bgra)
          (ldb (byte 8 0) bgra)))

(defun %format-cpu-flags (cpu)
  (format nil "~C~C~C~C"
          (if (cpu-flag-z-p cpu) #\Z #\-)
          (if (cpu-flag-n-p cpu) #\N #\-)
          (if (cpu-flag-h-p cpu) #\H #\-)
          (if (cpu-flag-c-p cpu) #\C #\-)))

(defun %format-sprite-flags (sp)
  (format nil "~C~C~C"
          (if (sprite-bg-priority-p sp) #\P #\-)
          (if (sprite-x-flip-p sp) #\X #\-)
          (if (sprite-y-flip-p sp) #\Y #\-)))

(defun %parse-hex-address (text)
  "Parse \"$C000\", \"0xC000\", or \"C000\" into a 16-bit integer, or NIL."
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) (or text "")))
         (hex (cond ((and (plusp (length trimmed)) (char= (char trimmed 0) #\$))
                     (subseq trimmed 1))
                    ((and (>= (length trimmed) 2)
                          (string-equal (subseq trimmed 0 2) "0x"))
                     (subseq trimmed 2))
                    (t trimmed))))
    (when (<= 1 (length hex) 4)
      (multiple-value-bind (val end)
          (parse-integer hex :radix 16 :junk-allowed t)
        (when (and val (= end (length hex)) (<= 0 val #xFFFF))
          val)))))

(defun %safe-fcall (sym &rest args)
  "Call SYM if FBOUNDP, else return NIL."
  (when (fboundp sym)
    (apply (fdefinition sym) args)))

(defun %chroma-sym (name)
  "Resolve exported/internal symbol NAME in :GENERIX.CHROMA if loaded, else NIL."
  (let ((pkg (find-package :generix.chroma)))
    (and pkg (find-symbol name pkg))))

(defun %chroma-fcall (name &rest args)
  "Call function NAME in :GENERIX.CHROMA if loaded and FBOUNDP, else return NIL."
  (let ((sym (%chroma-sym name)))
    (when (and sym (fboundp sym))
      (apply (fdefinition sym) args))))

(defun %fallback-disassemble-one (machine addr bank)
  "Minimal standalone SM83 instruction decoder used when Track 2 disasm.lisp is not loaded."
  (let* ((a (logand addr #xFFFF))
         (op (gbc-read-u8 machine a)))
    (flet ((u8 (off) (gbc-read-u8 machine (logand (+ a off) #xFFFF)))
           (u16 (off) (gbc-read-u16 machine (logand (+ a off) #xFFFF)))
           (make-insn (len mnem &optional (cycles 4) target)
             (let ((bytes (make-array len :element-type '(unsigned-byte 8))))
               (dotimes (i len)
                 (setf (aref bytes i) (gbc-read-u8 machine (logand (+ a i) #xFFFF))))
               (make-instance 'gbc-instruction
                              :address a :bank bank :bytes bytes :length len
                              :mnemonic mnem :cycles cycles :target-address target))))
      (case op
        (#x00 (make-insn 1 "NOP" 4))
        (#x01 (make-insn 3 (format nil "LD BC, $~4,'0X" (u16 1)) 12))
        (#x06 (make-insn 2 (format nil "LD B, $~2,'0X" (u8 1)) 8))
        (#x0E (make-insn 2 (format nil "LD C, $~2,'0X" (u8 1)) 8))
        (#x11 (make-insn 3 (format nil "LD DE, $~4,'0X" (u16 1)) 12))
        (#x18 (let* ((e (u8 1))
                     (signed (if (>= e 128) (- e 256) e))
                     (target (logand (+ a 2 signed) #xFFFF)))
                (make-insn 2 (format nil "JR $~4,'0X" target) 12 target)))
        (#x21 (make-insn 3 (format nil "LD HL, $~4,'0X" (u16 1)) 12))
        (#x31 (make-insn 3 (format nil "LD SP, $~4,'0X" (u16 1)) 12))
        (#x3C (make-insn 1 "INC A" 4))
        (#x3D (make-insn 1 "DEC A" 4))
        (#x3E (make-insn 2 (format nil "LD A, $~2,'0X" (u8 1)) 8))
        (#x76 (make-insn 1 "HALT" 4))
        (#xAF (make-insn 1 "XOR A" 4))
        (#xC3 (let ((target (u16 1)))
                (make-insn 3 (format nil "JP $~4,'0X" target) 16 target)))
        (#xC9 (make-insn 1 "RET" 16))
        (#xCD (let ((target (u16 1)))
                (make-insn 3 (format nil "CALL $~4,'0X" target) 24 target)))
        (#xE0 (let ((imm (u8 1)))
                (make-insn 2 (format nil "LDH ($FF~2,'0X), A" imm) 12 (+ #xFF00 imm))))
        (#xEA (let ((target (u16 1)))
                (make-insn 3 (format nil "LD ($~4,'0X), A" target) 16 target)))
        (#xF0 (let ((imm (u8 1)))
                (make-insn 2 (format nil "LDH A, ($FF~2,'0X)" imm) 12 (+ #xFF00 imm))))
        (#xF3 (make-insn 1 "DI" 4))
        (#xFA (let ((target (u16 1)))
                (make-insn 3 (format nil "LD A, ($~4,'0X)" target) 16 target)))
        (#xFB (make-insn 1 "EI" 4))
        (otherwise (make-insn 1 (format nil "DB $~2,'0X" op) 4))))))

(defun %studio-disassemble-range (machine start-pc count)
  "Disassemble COUNT instructions from START-PC using Track 2 if loaded, else fallback."
  (if (fboundp 'disassemble-range)
      (funcall 'disassemble-range machine start-pc count
               :symbol-table (gbc-symbol-table machine))
      (let ((bank (cpu-rom-bank (gbc-snapshot-cpu machine)))
            (pc (logand start-pc #xFFFF))
            (out nil))
        (loop repeat count do
          (let ((insn (%fallback-disassemble-one machine pc bank)))
            (push insn out)
            (setf pc (logand (+ pc (max 1 (insn-length insn))) #xFFFF))))
        (nreverse out))))

(defun %studio-format-instruction (insn)
  (if (fboundp 'format-instruction)
      (funcall 'format-instruction insn)
      (let* ((bytes (insn-bytes insn))
             (hex (with-output-to-string (s)
                    (dotimes (i (length bytes))
                      (when (plusp i) (write-char #\Space s))
                      (format s "~2,'0X" (aref bytes i))))))
        (format nil "$~4,'0X: ~9A ~A~@[ ; ~A~]"
                (insn-address insn) hex (insn-mnemonic insn) (insn-symbol-note insn)))))

(defun %studio-format-addr-with-symbol (machine addr &optional bank)
  (let ((symtab (gbc-symbol-table machine)))
    (if (and symtab (fboundp 'format-address-with-symbol))
        (funcall 'format-address-with-symbol symtab addr :bank bank)
        (format nil "$~4,'0X" (logand addr #xFFFF)))))

(defun %tile-2bpp-ascii-rows (pixels)
  "Render 16 bytes of 2bpp Game Boy tile data into 8 readable 8-char ASCII lines."
  (when (and (vectorp pixels) (>= (length pixels) 16))
    (let ((shades " .+#"))
      (loop for row from 0 below 8
            for lo = (aref pixels (* row 2))
            for hi = (aref pixels (1+ (* row 2)))
            collect (with-output-to-string (out)
                      (format out "Row ~D: " row)
                      (loop for bit from 7 downto 0
                            for color = (logior (if (logbitp bit lo) 1 0)
                                                (if (logbitp bit hi) 2 0))
                            do (write-char (char shades color) out)
                               (write-char (char shades color) out)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Genera Presentations & Object Inspector Methods
;;; ---------------------------------------------------------------------------

(define-presentation-type gbc-machine (presentation-object)
  "A live Game Boy Color emulator machine instance.")
(define-presentation-type gbc-cpu-state (presentation-object)
  "A snapshot of the SM83 CPU registers, flags, banks, and PPU/interrupt state.")
(define-presentation-type gbc-oam-sprite (presentation-object)
  "One of the 40 hardware OAM sprite entries on the Game Boy Color.")
(define-presentation-type gbc-vram-tile (presentation-object)
  "An 8x8 2bpp Game Boy Color VRAM tile in bank 0 or bank 1.")
(define-presentation-type gbc-palette (presentation-object)
  "A 4-color Game Boy Color BG or OBJ RGB555 hardware palette.")
(define-presentation-type gbc-breakpoint (presentation-object)
  "A GBC execution breakpoint or memory watchpoint.")
(define-presentation-type gbc-symbol (presentation-object)
  "A named ROM/RAM symbol loaded from a .sym, .noi, or .map file.")
(define-presentation-type gbc-stop-event (presentation-object)
  "The most recent execution stop event returned by the GBC backend.")
(define-presentation-type gbc-save-slot (presentation-object)
  "An in-memory emulator save-state snapshot slot.")

(defmethod present-object ((m gbc-machine))
  (let ((title (if (plusp (length (gbc-rom-title m))) (gbc-rom-title m) "NO-ROM"))
        (state (if (gbc-running-p m) "RUN" "PAUSED")))
    (values 'gbc-machine
            (format nil "#<GBC-MACHINE ~A (~A) [~A]>" title (gbc-model m) state))))

(defmethod present-object ((cpu gbc-cpu-state))
  (values 'gbc-cpu-state
          (format nil "#<GBC-CPU PC=$~4,'0X AF=$~4,'0X [~A] LY=~D>"
                  (cpu-pc cpu) (cpu-af cpu) (%format-cpu-flags cpu) (cpu-ly cpu))))

(defmethod present-object ((sp gbc-oam-sprite))
  (values 'gbc-oam-sprite
          (format nil "#<OAM #~D (~D,~D) tile=$~2,'0X B~D P~D>"
                  (sprite-index sp) (- (sprite-x sp) 8) (- (sprite-y sp) 16)
                  (sprite-tile sp) (sprite-vram-bank sp) (sprite-palette-index sp))))

(defmethod present-object ((tile gbc-vram-tile))
  (values 'gbc-vram-tile
          (format nil "#<VRAM-TILE B~D:$~3,'0X @$~4,'0X>"
                  (tile-bank tile) (tile-index tile) (tile-address tile))))

(defmethod present-object ((pal gbc-palette))
  (values 'gbc-palette
          (format nil "#<GBC-PALETTE ~A #~D>" (palette-kind pal) (palette-index pal))))

(defmethod present-object ((bp gbc-breakpoint))
  (values 'gbc-breakpoint
          (format nil "#<~A #~D $~4,'0X~@[ (~A)~]>"
                  (if (eq (bp-kind bp) :watch) "WATCHPOINT" "BREAKPOINT")
                  (bp-id bp) (bp-address bp) (bp-symbol-name bp))))

(defmethod present-object ((sym gbc-symbol))
  (values 'gbc-symbol
          (format nil "#<SYM ~A ~@[~2,'0X:~]$~4,'0X>"
                  (sym-name sym) (%specified-bank (sym-bank sym)) (sym-address sym))))

(defmethod present-object ((ev gbc-stop-event))
  (values 'gbc-stop-event
          (format nil "#<GBC-STOP ~A PC=$~4,'0X CYC=~D>"
                  (stop-reason ev) (stop-pc ev) (stop-cycles-run ev))))

(defmethod present-object ((slot gbc-save-slot))
  (values 'gbc-save-slot
          (format nil "#<SAVE-SLOT ~A F~D>" (slot-name slot) (slot-frame-count slot))))

(defmethod describe-pointer-actions ((m gbc-machine))
  (values (nth-value 1 (present-object m))
          "Inspect GBC Machine" "Splice Machine into Listener" "Context Actions"))

(defmethod describe-pointer-actions ((cpu gbc-cpu-state))
  (values (nth-value 1 (present-object cpu))
          "Inspect CPU Registers" "Splice CPU Snapshot" "Context Actions"))

(defmethod describe-pointer-actions ((sp gbc-oam-sprite))
  (values (nth-value 1 (present-object sp))
          "Select / Inspect Sprite" "Splice Sprite into Listener" "Context Actions"))

(defmethod describe-pointer-actions ((tile gbc-vram-tile))
  (values (nth-value 1 (present-object tile))
          "Inspect VRAM Tile" "Splice Tile into Listener" "Context Actions"))

(defmethod describe-pointer-actions ((pal gbc-palette))
  (values (nth-value 1 (present-object pal))
          "Inspect CGB Palette" "Splice Palette into Listener" "Context Actions"))

(defmethod describe-pointer-actions ((bp gbc-breakpoint))
  (values (nth-value 1 (present-object bp))
          "Inspect Breakpoint" "Splice Breakpoint into Listener" "Context Actions"))

(defmethod describe-pointer-actions ((sym gbc-symbol))
  (values (nth-value 1 (present-object sym))
          "Inspect Symbol" "Splice Symbol into Listener" "Context Actions"))

(defmethod describe-pointer-actions ((ev gbc-stop-event))
  (values (nth-value 1 (present-object ev))
          "Inspect Stop Event" "Splice Event into Listener" "Context Actions"))

(defmethod inspect-object ((m gbc-machine) (body generix.apps::item-list))
  (let* ((cpu (gbc-snapshot-cpu m))
         (stop (gbc-last-stop m))
         (bps (gbc-list-breakpoints m))
         (wps (gbc-list-watchpoints m))
         (slots (gbc-list-save-slots m))
         (visible-sprites (remove-if-not #'sprite-visible-p (gbc-oam-entries m))))
    (generix.apps::show-rows body
      (append
       (list (format nil "ROM   ~A   CRC32 $~8,'0X"
                     (if (plusp (length (gbc-rom-title m))) (gbc-rom-title m) "(none)")
                     (gbc-rom-crc32 m))
             (format nil "Path  ~A" (or (gbc-rom-path m) "(in-memory / mock)"))
             (format nil "Model ~(~A~)   State ~A   Open ~:[NO~;YES~]"
                     (gbc-model m) (if (gbc-running-p m) "RUNNING" "PAUSED") (gbc-open-p m))
             (format nil "Frame ~D   Cycles ~D   Keys $~2,'0X"
                     (cpu-frame-count cpu) (cpu-total-cycles cpu) (gbc-key-mask m))
             (format nil "Breakpoints ~D   Watchpoints ~D   Save slots ~D"
                     (length bps) (length wps) (length slots))
             (generix.apps::item (nth-value 1 (present-object cpu)) cpu 'gbc-cpu-state 'inspect-anything)
             (generix.apps::item (nth-value 1 (present-object stop)) stop 'gbc-stop-event 'inspect-anything))
       (loop for sp in visible-sprites repeat 8
             collect (generix.apps::item (nth-value 1 (present-object sp))
                                         sp 'gbc-oam-sprite 'inspect-anything))))))

(defmethod inspect-object ((cpu gbc-cpu-state) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "PC=$~4,'0X  SP=$~4,'0X  AF=$~4,'0X  BC=$~4,'0X  DE=$~4,'0X  HL=$~4,'0X"
                  (cpu-pc cpu) (cpu-sp cpu) (cpu-af cpu) (cpu-bc cpu) (cpu-de cpu) (cpu-hl cpu))
          (format nil "A=$~2,'0X F=$~2,'0X  B=$~2,'0X C=$~2,'0X  D=$~2,'0X E=$~2,'0X  H=$~2,'0X L=$~2,'0X"
                  (cpu-a cpu) (cpu-f cpu) (cpu-b cpu) (cpu-c cpu)
                  (cpu-d cpu) (cpu-e cpu) (cpu-h cpu) (cpu-l cpu))
          (format nil "Flags [~A]   IME=~:[0~;1~]   HALT=~:[0~;1~]   Mode=~A~:[~; 2x~]"
                  (%format-cpu-flags cpu) (cpu-ime-p cpu) (cpu-halted-p cpu)
                  (if (cpu-cgb-mode-p cpu) "CGB" "DMG") (cpu-double-speed-p cpu))
          (format nil "Banks  ROM0=~D  ROMX=~D  VRAM=~D  WRAM=~D  SRAM=~D"
                  (cpu-rom0-bank cpu) (cpu-rom-bank cpu) (cpu-vram-bank cpu)
                  (cpu-wram-bank cpu) (cpu-sram-bank cpu))
          (format nil "PPU  LY=~D  LCDC=$~2,'0X  STAT=$~2,'0X  SCX=$~2,'0X  SCY=$~2,'0X  WX=$~2,'0X  WY=$~2,'0X"
                  (cpu-ly cpu) (cpu-lcdc cpu) (cpu-stat cpu)
                  (cpu-scx cpu) (cpu-scy cpu) (cpu-wx cpu) (cpu-wy cpu))
          (format nil "IRQ  IF=$~2,'0X  IE=$~2,'0X" (cpu-if cpu) (cpu-ie cpu))
          (format nil "Timing  Frame=~D  Cycles=~D  CPU=~,1F% (1s ~,1F%)"
                  (cpu-frame-count cpu) (cpu-total-cycles cpu)
                  (cpu-frame-usage cpu) (cpu-second-usage cpu)))))

(defmethod inspect-object ((sp gbc-oam-sprite) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "OAM Sprite #~D   OAM Addr $~4,'0X" (sprite-index sp) (sprite-oam-addr sp))
          (format nil "Screen Pos (~D, ~D)   Raw OAM (X=~D, Y=~D)   Size 8x~D"
                  (- (sprite-x sp) 8) (- (sprite-y sp) 16)
                  (sprite-x sp) (sprite-y sp) (sprite-height sp))
          (format nil "Tile $~2,'0X   VRAM Bank ~D   Palette OBJ~D"
                  (sprite-tile sp) (sprite-vram-bank sp) (sprite-palette-index sp))
          (format nil "Flags $~2,'0X   BG-Pri=~:[NO~;YES~]  X-Flip=~:[NO~;YES~]  Y-Flip=~:[NO~;YES~]"
                  (sprite-flags sp) (sprite-bg-priority-p sp)
                  (sprite-x-flip-p sp) (sprite-y-flip-p sp))
          (format nil "Visible=~:[NO~;YES~]   Obscured=~:[NO~;YES~]"
                  (sprite-visible-p sp) (sprite-obscured-p sp)))))

(defmethod inspect-object ((tile gbc-vram-tile) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (append
     (list (format nil "VRAM Tile #$~3,'0X (~D)   Bank ~D   Addr $~4,'0X"
                   (tile-index tile) (tile-index tile) (tile-bank tile) (tile-address tile))
           (format nil "Pixel data: ~:[not loaded~;16 bytes (8x8 2bpp)~]"
                   (and (vectorp (tile-pixels tile)) (>= (length (tile-pixels tile)) 16))))
     (%tile-2bpp-ascii-rows (tile-pixels tile)))))

(defmethod inspect-object ((pal gbc-palette) (body generix.apps::item-list))
  (let ((bgra (palette-colors-bgra pal))
        (rgb5 (palette-colors-rgb555 pal)))
    (generix.apps::show-rows body
      (cons (format nil "CGB ~A Palette #~D" (palette-kind pal) (palette-index pal))
            (loop for c from 0 below 4
                  for b = (if (< c (length bgra)) (aref bgra c) #xFF000000)
                  for r5 = (if (< c (length rgb5)) (aref rgb5 c) 0)
                  collect (format nil "Color ~D: ~A   RGB555 $~4,'0X  (R5=~2D G5=~2D B5=~2D)"
                                  c (%bgra32->hex-rgb b) r5
                                  (ldb (byte 5 0) r5) (ldb (byte 5 5) r5) (ldb (byte 5 10) r5)))))))

(defmethod inspect-object ((bp gbc-breakpoint) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "~A #~D   State ~:[DISABLED~;ENABLED~]"
                  (if (eq (bp-kind bp) :watch) "Watchpoint" "Breakpoint")
                  (bp-id bp) (bp-enabled-p bp))
          (format nil "Address $~4,'0X   Bank ~A   Length ~D"
                  (bp-address bp)
                  (if (minusp (bp-bank bp)) "ANY" (format nil "~2,'0X" (bp-bank bp)))
                  (bp-length bp))
          (format nil "Flags ~S   Symbol ~A"
                  (bp-flags bp) (or (bp-symbol-name bp) "(none)")))))

(defmethod inspect-object ((sym gbc-symbol) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Symbol  ~A" (sym-name sym))
          (format nil "Address ~@[~2,'0X:~]$~4,'0X   Kind ~(~A~)"
                  (%specified-bank (sym-bank sym)) (sym-address sym) (sym-kind sym))
          (format nil "Source  ~A~@[:~D~]"
                  (or (sym-source-file sym) "(unknown)") (sym-source-line sym)))))

(defmethod inspect-object ((ev gbc-stop-event) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Stop Reason  ~A" (stop-reason ev))
          (format nil "PC $~4,'0X   Addr $~4,'0X   Bank $~2,'0X   Value $~2,'0X"
                  (stop-pc ev) (stop-addr ev) (stop-bank ev) (stop-value ev))
          (format nil "Breakpoint ID ~D   Cycles Run ~D"
                  (stop-bp-id ev) (stop-cycles-run ev)))))

;;; ---------------------------------------------------------------------------
;;; 4. Studio App Class & Forward Declarations
;;; ---------------------------------------------------------------------------

(defclass gbc-studio-app (ui-window-app)
  ((machine             :initarg :machine :initform nil :accessor studio-machine)
   (owns-machine-p      :initarg :owns-machine-p :initform nil :accessor %studio-owns-machine-p)
   (active-deck         :initarg :deck :initform :lab :accessor studio-deck)
   (active-tab          :initarg :active-tab :initform :cpu :accessor studio-active-tab)
   (active-make-tab     :initarg :active-make-tab :initform :cart :accessor %studio-active-make-tab)
   (active-hack-tab     :initarg :active-hack-tab :initform :code :accessor %studio-active-hack-tab)
   (selected-object     :initform nil :accessor studio-selected-object)
   (selected-tile-rect  :initform nil :accessor %studio-selected-tile-rect)
   (scale               :initarg :scale :initform 3 :accessor studio-scale)
   (saved-debug-scale   :initform 3 :accessor %studio-saved-debug-scale)
   (view-mode           :initarg :view-mode :initform :debug :accessor studio-view-mode)
   (prev-non-play-mode  :initform :debug :accessor %studio-prev-non-play-mode)
   (rom-path            :initarg :rom-path :initform nil :accessor studio-rom-path)
   (status-message      :initarg :status-message :initform "Ready" :accessor studio-status-message)
   ;; Internal cached state for zero-allocation idle frames
   (state-revision      :initform 0 :accessor %studio-state-revision)
   (memory-base         :initform #x0100 :accessor %studio-memory-base)
   (symbol-filter       :initform "" :accessor %studio-symbol-filter)
   (cached-cpu          :initform nil :accessor %studio-cached-cpu)
   (cached-cpu-rev      :initform -1 :accessor %studio-cached-cpu-rev)
   (cached-oam          :initform nil :accessor %studio-cached-oam)
   (cached-oam-rev      :initform -1 :accessor %studio-cached-oam-rev)
   (synced-oam-rev      :initform -1 :accessor %studio-synced-oam-rev)
   (synced-breaks-rev   :initform -1 :accessor %studio-synced-breaks-rev)
   (synced-syms-key     :initform nil :accessor %studio-synced-syms-key)
   (last-tick-time      :initform nil :accessor %studio-last-tick-time)
   (status-cache-rom    :initform nil :accessor %studio-status-cache-rom)
   (status-cache-run    :initform :unset :accessor %studio-status-cache-run)
   (status-cache-msg    :initform nil :accessor %studio-status-cache-msg)
   ;; Inline ROM File Picker state (hidden by default; 0 B on idle frames)
   (picker-open-p       :initform nil :accessor gbc-studio-picker-open-p)
   (picker-directory    :initform nil :accessor %studio-picker-directory)
   (picker-filter       :initform ""  :accessor %studio-picker-filter)
   (picker-mode         :initform :files :accessor %studio-picker-mode)
   (picker-show-all-p   :initform nil :accessor %studio-picker-show-all-p)
   (picker-entries      :initform nil :accessor gbc-studio-picker-entries)
   (picker-scan-cache-key :initform nil :accessor %studio-picker-scan-cache-key)
   (picker-scan-cache   :initform nil :accessor %studio-picker-scan-cache)
   (picker-selected     :initform nil :accessor %studio-picker-selected)
   (picker-last-clicked :initform nil :accessor %studio-picker-last-clicked)
   ;; Rewind ring buffer, fast-forward, file-watcher & Linux evdev gamepad state (0 B when paused/idle)
   (rewind-buffer       :initform nil :accessor studio-rewind-buffer)
   (file-watcher        :initform nil :accessor %studio-file-watcher)
   (fast-forward-rate   :initform 1   :accessor %studio-fast-forward-rate)
   (kbd-key-mask        :initform 0   :accessor %studio-kbd-key-mask)
   (pad-key-mask        :initform 0   :accessor %studio-pad-key-mask)
   (tabs-syncing-p      :initform nil :accessor %studio-tabs-syncing-p)
   ;; Wave 7 Connected Studio shared patch ledger & per-ROM bookmarks
   (patch-ledger        :initform nil :accessor studio-patch-ledger)
   (bookmarks           :initform nil :accessor studio-bookmarks))
  (:default-initargs :title "CHROMA Studio"))

(declaim (ftype function %studio-sync %studio-select-object %studio-toggle-bp-at-pc
                         %studio-toggle-bp-at-addr %studio-jump-memory
                         %studio-apply-symbol-filter %studio-handle-shortcut
                         %studio-rewind-step %studio-cycle-fast-forward
                         %studio-toggle-watch %studio-export-cart
                         gbc-studio-select-deck gbc-studio-select-make-tab
                         gbc-studio-select-hack-tab gbc-studio-send-to-code
                         gbc-studio-open-sprite-in-spr gbc-studio-open-palette-in-pal
                         gbc-studio-save-session gbc-studio-load-session
                         gbc-studio-open-rom-picker gbc-studio-close-rom-picker
                         gbc-studio-picker-navigate gbc-studio-picker-select
                         gbc-studio-set-view-mode gbc-studio-cycle-view-mode))

(defun %studio-widget (app id)
  "Look up a named widget in APP by ID (O(1) hash table, fallback UI-FIND-NODE)."
  (ui-widget app id))

(defun %studio-register-widget (app node)
  (when (ui-id node)
    (ui-register-widget app (ui-id node) node))
  node)

(defun %studio-bump-revision (app)
  (incf (%studio-state-revision app)))

(defun %studio-cpu (app)
  "Return the cached GBC-CPU-STATE for APP's current revision (0 B when unchanged)."
  (let ((rev (%studio-state-revision app)))
    (if (and (%studio-cached-cpu app) (eql rev (%studio-cached-cpu-rev app)))
        (%studio-cached-cpu app)
        (let ((cpu (gbc-snapshot-cpu (studio-machine app))))
          (setf (%studio-cached-cpu app) cpu
                (%studio-cached-cpu-rev app) rev)
          cpu))))

(defun %studio-oam (app)
  "Return the cached 40-entry OAM list for APP's current revision (0 B when unchanged)."
  (let ((rev (%studio-state-revision app)))
    (if (and (%studio-cached-oam app) (eql rev (%studio-cached-oam-rev app)))
        (%studio-cached-oam app)
        (let ((oam (gbc-oam-entries (studio-machine app))))
          (setf (%studio-cached-oam app) oam
                (%studio-cached-oam-rev app) rev)
          oam))))

(defmethod win:app-title ((app gbc-studio-app))
  (let* ((m (studio-machine app))
         (rom (and m (gbc-rom-title m))))
    (if (and rom (plusp (length rom)))
        (format nil "CHROMA Studio — ~A" rom)
        "CHROMA Studio")))

;;; ---------------------------------------------------------------------------
;;; 6. Custom Widget 1: UI-GBC-SCREEN (160x144 LCD + Reticle + Joypad + Click)
;;; ---------------------------------------------------------------------------

(defclass ui-gbc-vsep (ui-node) ()
  (:default-initargs :min-w 6 :min-h 18 :weight 0)
  (:documentation "Zero-alloc vertical Motif groove divider for Option A grouped toolbar."))

(defmethod ui-render ((n ui-gbc-vsep) c theme root)
  (let* ((dx (+ (ui-draw-x n root) (floor (ui-w n) 2)))
         (dy (+ (ui-draw-y n root) 2))
         (dh (max 4 (- (ui-h n) 4)))
         (r (theme-chrome-ramp theme)))
    (canvas-fill-rect c (1- dx) dy 1 dh (bevel-ramp-lo r))
    (canvas-fill-rect c dx dy 1 dh (bevel-ramp-hi r))))

(defclass ui-gbc-screen (ui-node)
  ((app             :initarg :app :reader screen-app)
   (blit-x          :initform 4 :accessor %screen-blit-x)
   (blit-y          :initform 4 :accessor %screen-blit-y)
   (blit-w          :initform +gbc-screen-width+ :accessor %screen-blit-w)
   (blit-h          :initform +gbc-screen-height+ :accessor %screen-blit-h)
   (blit-scale      :initform 1 :accessor %screen-blit-scale)
   (last-click-time :initform 0 :accessor %screen-last-click-time)
   (last-click-gx   :initform -999 :accessor %screen-last-click-gx)
   (last-click-gy   :initform -999 :accessor %screen-last-click-gy))
  (:default-initargs :focusable-p t :min-w 168 :min-h 152 :weight 1)
  (:documentation "Motif-framed 160x144 GBC LCD widget with integer scaling, sprite/tile click & double-click-to-SPR hit-testing, and keyboard joypad input."))

(defun %screen-blit-rect (node)
  "Compute node-local (VALUES BX BY BW BH SCALE) for the centered integer-scaled GBC LCD."
  (let* ((app (screen-app node))
         (inner-w (max +gbc-screen-width+ (- (ui-w node) 12)))
         (inner-h (max +gbc-screen-height+ (- (ui-h node) 12)))
         (max-cap (if (and app (eq (studio-view-mode app) :play)) 8 6))
         (max-fit (max 1 (min max-cap
                              (floor inner-w +gbc-screen-width+)
                              (floor inner-h +gbc-screen-height+))))
         (req (and app (studio-scale app)))
         (sc (if (integerp req)
                 (max 1 (min max-cap req max-fit))
                 max-fit))
         (bw (* +gbc-screen-width+ sc))
         (bh (* +gbc-screen-height+ sc))
         (bx (max 4 (floor (- (ui-w node) bw) 2)))
         (by (max 4 (floor (- (ui-h node) bh) 2))))
    (setf (%screen-blit-x node) bx
          (%screen-blit-y node) by
          (%screen-blit-w node) bw
          (%screen-blit-h node) bh
          (%screen-blit-scale node) sc)
    (values bx by bw bh sc)))

(defmethod ui-layout :after ((node ui-gbc-screen) x y w h)
  (declare (ignore x y w h))
  (%screen-blit-rect node))

(defun %studio-blit-bgra-hidpi (src-octets src-w src-h canvas dst-x dst-y dst-w dst-h)
  "Nearest-neighbor HiDPI BGRA8888 blit from SRC-OCTETS into physical backing of CANVAS (0 B GC)."
  (declare (type (simple-array (unsigned-byte 8) (*)) src-octets)
           (type fixnum src-w src-h dst-x dst-y dst-w dst-h)
           (optimize (speed 3) (safety 1)))
  (let* ((sap (canvas-sap canvas))
         (sfp (canvas-scale-fp canvas))
         (pw (the fixnum (canvas-pixel-width canvas)))
         (ph (the fixnum (canvas-pixel-height canvas)))
         (px0 (canvas-scale-px dst-x sfp))
         (py0 (canvas-scale-px dst-y sfp))
         (px1 (canvas-scale-px (the fixnum (+ dst-x dst-w)) sfp))
         (py1 (canvas-scale-px (the fixnum (+ dst-y dst-h)) sfp))
         (prw (the fixnum (- px1 px0)))
         (prh (the fixnum (- py1 py0))))
    (declare (type (unsigned-byte 32) sfp)
             (type fixnum pw ph px0 py0 px1 py1 prw prh))
    (when (and (plusp prw) (plusp prh))
      (multiple-value-bind (cx0 cy0 cx1 cy1) (generix.canvas::%physical-clip-bounds canvas)
        (declare (type fixnum cx0 cy0 cx1 cy1))
        (let ((x0 (max 0 cx0 px0))
              (y0 (max 0 cy0 py0))
              (x1 (min pw cx1 px1))
              (y1 (min ph cy1 py1)))
          (declare (type fixnum x0 y0 x1 y1))
          (loop for py fixnum from y0 below y1
                for sy fixnum = (min (1- src-h) (the fixnum (floor (the fixnum (* (- py py0) src-h)) prh)))
                for src-row fixnum = (the fixnum (* sy src-w 4))
                for dst-row fixnum = (the fixnum (* py pw 4))
                do (loop for px fixnum from x0 below x1
                         for sx fixnum = (min (1- src-w) (the fixnum (floor (the fixnum (* (- px px0) src-w)) prw)))
                         for si fixnum = (the fixnum (+ src-row (the fixnum (* sx 4))))
                         for di fixnum = (the fixnum (+ dst-row (the fixnum (* px 4))))
                         do (setf (sb-sys:sap-ref-8 sap (+ di 0)) (aref src-octets (+ si 0))
                                  (sb-sys:sap-ref-8 sap (+ di 1)) (aref src-octets (+ si 1))
                                  (sb-sys:sap-ref-8 sap (+ di 2)) (aref src-octets (+ si 2))
                                  (sb-sys:sap-ref-8 sap (+ di 3)) (aref src-octets (+ si 3))))))))))

(defun %studio-blit-sap-hidpi (src-sap src-w src-h canvas dst-x dst-y dst-w dst-h)
  "Nearest-neighbor HiDPI BGRA8888 blit from off-heap SRC-SAP into physical backing of CANVAS (0 B GC)."
  (declare (type sb-sys:system-area-pointer src-sap)
           (type fixnum src-w src-h dst-x dst-y dst-w dst-h)
           (optimize (speed 3) (safety 1)))
  (let* ((sap (canvas-sap canvas))
         (sfp (canvas-scale-fp canvas))
         (pw (the fixnum (canvas-pixel-width canvas)))
         (ph (the fixnum (canvas-pixel-height canvas)))
         (px0 (canvas-scale-px dst-x sfp))
         (py0 (canvas-scale-px dst-y sfp))
         (px1 (canvas-scale-px (the fixnum (+ dst-x dst-w)) sfp))
         (py1 (canvas-scale-px (the fixnum (+ dst-y dst-h)) sfp))
         (prw (the fixnum (- px1 px0)))
         (prh (the fixnum (- py1 py0))))
    (declare (type (unsigned-byte 32) sfp)
             (type fixnum pw ph px0 py0 px1 py1 prw prh))
    (when (and (plusp prw) (plusp prh))
      (multiple-value-bind (cx0 cy0 cx1 cy1) (generix.canvas::%physical-clip-bounds canvas)
        (declare (type fixnum cx0 cy0 cx1 cy1))
        (let ((x0 (max 0 cx0 px0))
              (y0 (max 0 cy0 py0))
              (x1 (min pw cx1 px1))
              (y1 (min ph cy1 py1)))
          (declare (type fixnum x0 y0 x1 y1))
          (loop for py fixnum from y0 below y1
                for sy fixnum = (min (1- src-h) (the fixnum (floor (the fixnum (* (- py py0) src-h)) prh)))
                for src-row fixnum = (the fixnum (* sy src-w))
                for dst-row fixnum = (the fixnum (* py pw))
                do (loop for px fixnum from x0 below x1
                         for sx fixnum = (min (1- src-w) (the fixnum (floor (the fixnum (* (- px px0) src-w)) prw)))
                         do (setf (sb-sys:sap-ref-32 sap (the fixnum (ash (the fixnum (+ dst-row px)) 2)))
                                  (sb-sys:sap-ref-32 src-sap (the fixnum (ash (the fixnum (+ src-row sx)) 2)))))))))))

(defclass ui-link-lcd (ui-node)
  ((machine :initarg :machine :reader %lcd-owner)
   (side :initarg :side :reader %lcd-side)))

(defmethod ui-render ((node ui-link-lcd) canvas theme root)
  (let* ((pair (%cable (%lcd-owner node)))
         (x (ui-draw-x node root)) (y (ui-draw-y node root))
         (w (ui-w node)) (h (ui-h node))
         (scale (max 1 (min (floor w 160) (floor h 144)))))
    (with-widget-clip (canvas x y w h)
      (canvas-fill-rect canvas x y w h (theme-well-base theme))
      (when pair
        (let ((core (if (eq (%lcd-side node) :a) (cable-a pair) (cable-b pair))))
          (%studio-blit-sap-hidpi (%sameboy-fb-sap core) 160 144 canvas
                                  (+ x (floor (- w (* scale 160)) 2))
                                  (+ y (floor (- h (* scale 144)) 2))
                                  (* scale 160) (* scale 144)))))))

(defmethod ui-render ((node ui-gbc-screen) canvas theme root)
  (let* ((app (screen-app node))
         (m (studio-machine app))
         (dx (ui-draw-x node root))
         (dy (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (cr (theme-chrome-ramp theme))
         (ar (theme-active-ramp theme)))
    ;; Outer sunken Motif bezel well
    (paint-bevel canvas dx dy w h #x101418FF
                 (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                 :bevel 2 :sunken-p t)
    (multiple-value-bind (bx by bw bh sc) (%screen-blit-rect node)
      (let ((sx (+ dx bx))
            (sy (+ dy by)))
        ;; Inner LCD surround border (highlights with active accent when running)
        (canvas-stroke-rect canvas (1- sx) (1- sy) (+ bw 2) (+ bh 2) 1
                            (if (and m (gbc-running-p m))
                                (bevel-ramp-base ar)
                                (bevel-ramp-hi cr)))
        (when (and m (gbc-open-p m))
          ;; Zero-consing integer-scaled LCD blit (HiDPI-aware)
          (let ((sfp (canvas-scale-fp canvas)))
            (cond
              ((<= sfp +canvas-scale-fp-one+)
               (gbc-blit-screen m canvas sx sy sc))
              ((and (typep m 'sameboy-machine) (%sameboy-fb-sap m))
               (let ((fb-sap (%sameboy-fb-sap m)))
                 (if (zerop (logand sfp #xFFFF))
                     (let ((psx (canvas-scale-px sx sfp))
                           (psy (canvas-scale-px sy sfp))
                           (psc (* (max 1 sc) (ash sfp -16)))
                           (pw (canvas-pixel-width canvas))
                           (ph (canvas-pixel-height canvas)))
                       (multiple-value-bind (cx0 cy0 cx1 cy1) (generix.canvas::%physical-clip-bounds canvas)
                         (%gx-gbc-blit-scaled fb-sap +gbc-screen-width+ +gbc-screen-height+
                                              (canvas-sap canvas) pw ph psx psy psc cx0 cy0 cx1 cy1)))
                     (%studio-blit-sap-hidpi fb-sap +gbc-screen-width+ +gbc-screen-height+
                                             canvas sx sy bw bh))))
              (t
               (%studio-blit-bgra-hidpi (gbc-framebuffer-octets m)
                                        +gbc-screen-width+ +gbc-screen-height+
                                        canvas sx sy bw bh))))
          ;; Crisp selection reticle over selected OAM sprite or clicked BG tile
          (let ((sel (studio-selected-object app)))
            (with-widget-clip (canvas sx sy bw bh)
              (cond
                ((typep sel 'gbc-oam-sprite)
                 (let* ((ox (- (sprite-x sel) 8))
                        (oy (- (sprite-y sel) 16))
                        (rx (+ sx (* ox sc)))
                        (ry (+ sy (* oy sc)))
                        (rw (* 8 sc))
                        (rh (* (sprite-height sel) sc)))
                   (canvas-stroke-rect canvas (1- rx) (1- ry) (+ rw 2) (+ rh 2) 1 #x101418FF)
                   (canvas-stroke-rect canvas rx ry rw rh (max 1 (min 2 sc)) (theme-warn-fg theme))
                   (draw-reticle canvas (- rx 2) (- ry 2) (+ rw 4) (+ rh 4) (theme-ok-fg theme))))
                ((and (typep sel 'gbc-vram-tile) (%studio-selected-tile-rect app))
                 (destructuring-bind (tx ty tw th) (%studio-selected-tile-rect app)
                   (let ((rx (+ sx (* tx sc)))
                         (ry (+ sy (* ty sc)))
                         (rw (* tw sc))
                         (rh (* th sc)))
                     (canvas-stroke-rect canvas (1- rx) (1- ry) (+ rw 2) (+ rh 2) 1 #x101418FF)
                     (canvas-stroke-rect canvas rx ry rw rh 1 (theme-syn-kw theme))
                     (draw-reticle canvas (- rx 1) (- ry 1) (+ rw 2) (+ rh 2) (theme-syn-kw theme)))))))))))))

(defmethod ui-pointer-action ((node ui-gbc-screen) (button (eql 272)))
  (values :select "Click sprite or BG tile to inspect"))

(defun %screen-local->gbc-pixel (node local-x local-y)
  (multiple-value-bind (bx by bw bh sc) (%screen-blit-rect node)
    (declare (ignore bw bh))
    (let ((gx (floor (- local-x bx) sc))
          (gy (floor (- local-y by) sc)))
      (when (and (<= 0 gx (1- +gbc-screen-width+))
                 (<= 0 gy (1- +gbc-screen-height+)))
        (values gx gy)))))

(defmethod ui-handle-pointer ((node ui-gbc-screen) phase x y button mods)
  (declare (ignore mods))
  (let* ((app (screen-app node))
         (lx (- x (ui-x node)))
         (ly (- y (ui-y node))))
    (case phase
      (:press
       (multiple-value-bind (gx gy) (%screen-local->gbc-pixel node lx ly)
         (cond
           ((and (= button 272) gx gy)
            (let* ((now (get-internal-real-time))
                   (prev (%screen-last-click-time node))
                   (dbl-thresh (max 1 (floor (* internal-time-units-per-second 45) 100)))
                   (dbl-p (and (plusp prev)
                               (<= (- now prev) dbl-thresh)
                               (<= (abs (- gx (%screen-last-click-gx node))) 8)
                               (<= (abs (- gy (%screen-last-click-gy node))) 8)))
                   (hit (gbc-studio-hit-test-screen app gx gy :select t)))
              (when hit (setf (ui-object node) hit))
              (cond
                ((and dbl-p (or (typep hit 'gbc-oam-sprite) (typep hit 'gbc-vram-tile)))
                 (setf (%screen-last-click-time node) 0)
                 (gbc-studio-open-sprite-in-spr app hit))
                (t
                 (setf (%screen-last-click-time node) now
                       (%screen-last-click-gx node) gx
                       (%screen-last-click-gy node) gy))))
            t)
           ((and gx gy)
            (let ((hit (gbc-studio-hit-test-screen app gx gy :select nil)))
              (setf (ui-object node) (or hit (studio-machine app))))
            nil)
           (t (setf (ui-object node) (studio-machine app))
              (= button 272)))))
      (otherwise nil))))

(defun %keysym->gbc-button (ks)
  "Map XKB keysym to a GBC joypad button keyword, or NIL."
  (case ks
    ((#xFF52 #x77 #x57) :up)        ; Up, w, W
    ((#xFF54 #x73 #x53) :down)      ; Down, s, S
    ((#xFF51 #x61 #x41) :left)      ; Left, a, A
    ((#xFF53 #x64 #x44) :right)     ; Right, d, D
    ((#x7A #x5A #x6A #x4A) :a)      ; z, Z, j, J
    ((#x78 #x58 #x6B #x4B) :b)      ; x, X, k, K
    (#xFF0D :start)                 ; Return
    ((#xFF08 #xFFE2) :select)       ; BackSpace, Shift_R
    (otherwise nil)))

(defun %studio-handle-shortcut (app ks mods)
  "Handle global CHROMA Studio debugger/transport shortcuts (key press only). Return T if consumed."
  (cond
    ((and (gbc-studio-picker-open-p app) (= ks #xFF1B)) ; Escape closes ROM picker
     (gbc-studio-close-rom-picker app) t)
    ((and (logbitp 2 mods) (member ks '(#x6F #x4F))) ; Ctrl+O toggles ROM picker
     (if (gbc-studio-picker-open-p app)
         (gbc-studio-close-rom-picker app)
         (gbc-studio-open-rom-picker app))
     t)
    ((gbc-studio-picker-open-p app) nil)
    ((and (zerop (logand mods #x4C)) (= ks #xFFC2)) ; F5
     (gbc-studio-toggle-run app) t)
    ((and (zerop (logand mods #x4C)) (= ks #xFFC3)) ; F6
     (gbc-studio-step-frame app) t)
    ((and (zerop (logand mods #x4C)) (= ks #xFFC4)) ; F7
     (gbc-studio-step-instruction app) t)
    ((and (zerop (logand mods #x4C)) (= ks #xFFC6)) ; F9
     (%studio-toggle-bp-at-pc app) t)
    ((and (logbitp 2 mods) (member ks '(#x72 #x52))) ; Ctrl+R
     (gbc-studio-reload-rom app) t)
    ((and (zerop (logand mods #x4C)) (= ks #xFFC8)) ; F11 toggles Play Mode
     (gbc-studio-set-view-mode
      app (if (eq (studio-view-mode app) :play)
              (%studio-prev-non-play-mode app)
              :play))
     t)
    ((and (logbitp 2 mods) (= ks #x31)) ; Ctrl+1 -> Debug
     (gbc-studio-set-view-mode app :debug) t)
    ((and (logbitp 2 mods) (= ks #x32)) ; Ctrl+2 -> Play
     (gbc-studio-set-view-mode app :play) t)
    ((and (logbitp 2 mods) (= ks #x33)) ; Ctrl+3 -> Blinkenlights
     (gbc-studio-set-view-mode app :blinkenlights) t)
    ((and (logbitp 2 mods) (member ks '(#x6C #x4C))) ; Ctrl+L -> LAB deck
     (unless (eq (studio-view-mode app) :debug)
       (gbc-studio-set-view-mode app :debug))
     (gbc-studio-select-deck app :lab) t)
    ((and (logbitp 2 mods) (member ks '(#x65 #x45))) ; Ctrl+E -> MAKE deck
     (unless (eq (studio-view-mode app) :debug)
       (gbc-studio-set-view-mode app :debug))
     (gbc-studio-select-deck app :make) t)
    ((and (logbitp 2 mods) (member ks '(#x68 #x48))) ; Ctrl+H -> HACK deck
     (unless (eq (studio-view-mode app) :debug)
       (gbc-studio-set-view-mode app :debug))
     (gbc-studio-select-deck app :hack) t)
    ((let ((focused (ui-focused-node (ui-app-root app))))
       (and focused (or (typep focused 'ui-text-input)
                        (typep focused 'generix.editor:ui-editor-view))))
     ;; Do not hijack single-key editing keys (Backspace/Tab/etc.) while typing in an input or embedded editor
     nil)
    ((and (logbitp 2 mods) (member ks '(#x6D #x4D))) ; Ctrl+M -> Toggle Audio Mute
     (let* ((m (studio-machine app))
            (next (not (gbc-audio-muted-p m))))
       (setf (gbc-audio-muted-p m) next
             (studio-status-message app) (if next "Audio muted" "Audio unmuted"))
       (%studio-sync app))
     t)
    ((and (zerop (logand mods #x4C)) (= ks #xFF08)) ; Backspace -> Rewind one snapshot
     (%studio-rewind-step app) t)
    ((and (zerop (logand mods #x4C)) (= ks #xFF09)) ; Tab -> Cycle Fast-Forward (1x/2x/4x)
     (%studio-cycle-fast-forward app) t)
    (t nil)))

(defmethod ui-repeatable-key-p ((node ui-gbc-screen) ks mods)
  (declare (ignore ks mods))
  nil)

(defmethod ui-handle-key ((node ui-gbc-screen) kc ks mods state)
  (declare (ignore kc))
  (let* ((app (screen-app node))
         (m (studio-machine app)))
    (when (and (= state 1) (%studio-handle-shortcut app ks mods))
      (return-from ui-handle-key t))
    (let ((btn (%keysym->gbc-button ks)))
      (when (and btn m (gbc-open-p m)
                 (or (= ks #xFFE2) (zerop (logand mods #x4C))))
        (let* ((pressed (/= state 0))
               (bit (or (cdr (assoc btn *gbc-key-names*)) 0))
               (km (%studio-kbd-key-mask app)))
          (setf (%studio-kbd-key-mask app)
                (if pressed (logior km bit) (logand km (lognot bit))))
          (gbc-set-button m btn pressed))
        (ui-invalidate node)
        t))))

;;; ---------------------------------------------------------------------------
;;; 7. Custom Widget 2: UI-GBC-TILESET (256x192 CGB 2-Bank VRAM Tileset)
;;; ---------------------------------------------------------------------------

(defclass ui-gbc-tileset (ui-node)
  ((app           :initarg :app :reader tileset-app)
   (palette-mode  :initarg :palette-mode :initform :auto :accessor tileset-palette-mode)
   (palette-index :initarg :palette-index :initform 0 :accessor tileset-palette-index)
   (cached-octets :initform nil :accessor %tileset-cached-octets)
   (cached-rev    :initform -1 :accessor %tileset-cached-rev)
   (cached-pmode  :initform nil :accessor %tileset-cached-pmode)
   (blit-x        :initform 4 :accessor %tileset-blit-x)
   (blit-y        :initform 4 :accessor %tileset-blit-y)
   (blit-scale    :initform 1 :accessor %tileset-blit-scale))
  (:default-initargs :focusable-p t :min-w 264 :min-h 200 :weight 1)
  (:documentation "256x192 CGB 2-bank VRAM tileset viewer with cached BGRA octets and click-to-inspect tiles."))

(defun %tileset-ensure-cache (node)
  (let* ((app (tileset-app node))
         (rev (%studio-state-revision app))
         (pmode (tileset-palette-mode node))
         (m (studio-machine app)))
    (when (and m (gbc-open-p m)
               (or (null (%tileset-cached-octets node))
                   (/= rev (%tileset-cached-rev node))
                   (not (eq pmode (%tileset-cached-pmode node)))))
      (setf (%tileset-cached-octets node)
            (gbc-render-tileset m :palette-mode pmode
                                  :palette-index (tileset-palette-index node))
            (%tileset-cached-rev node) rev
            (%tileset-cached-pmode node) pmode))
    (%tileset-cached-octets node)))

(defun %tileset-blit-rect (node)
  (let* ((inner-w (max +gbc-tileset-width+ (- (ui-w node) 8)))
         (inner-h (max +gbc-tileset-height+ (- (ui-h node) 8)))
         (sc (max 1 (min 2
                         (floor inner-w +gbc-tileset-width+)
                         (floor inner-h +gbc-tileset-height+))))
         (bw (* +gbc-tileset-width+ sc))
         (bh (* +gbc-tileset-height+ sc))
         (bx (max 4 (floor (- (ui-w node) bw) 2)))
         (by (max 4 (floor (- (ui-h node) bh) 2))))
    (setf (%tileset-blit-x node) bx
          (%tileset-blit-y node) by
          (%tileset-blit-scale node) sc)
    (values bx by bw bh sc)))

(defmethod ui-render ((node ui-gbc-tileset) canvas theme root)
  (let* ((app (tileset-app node))
         (dx (ui-draw-x node root))
         (dy (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (cr (theme-chrome-ramp theme))
         (octets (%tileset-ensure-cache node)))
    (paint-bevel canvas dx dy w h (theme-well-base theme)
                 (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                 :bevel 2 :sunken-p t)
    (multiple-value-bind (bx by bw bh sc) (%tileset-blit-rect node)
      (let ((sx (+ dx bx))
            (sy (+ dy by)))
        (when octets
          (if (<= (canvas-scale-fp canvas) +canvas-scale-fp-one+)
              (%pure-lisp-blit-bgra octets +gbc-tileset-width+ +gbc-tileset-height+
                                    canvas sx sy sc)
              (%studio-blit-bgra-hidpi octets +gbc-tileset-width+ +gbc-tileset-height+
                                       canvas sx sy bw bh)))
        ;; Bank 0 | Bank 1 center divider
        (canvas-fill-rect canvas (+ sx (* 128 sc)) sy 1 bh (theme-warn-fg theme))
        (canvas-stroke-rect canvas (1- sx) (1- sy) (+ bw 2) (+ bh 2) 1 (bevel-ramp-hi cr))
        ;; Highlight selected VRAM tile
        (let ((sel (studio-selected-object app)))
          (when (and (typep sel 'gbc-vram-tile)
                     (<= 0 (tile-index sel) 383))
            (let* ((col (+ (if (plusp (tile-bank sel)) 16 0)
                           (mod (tile-index sel) 16)))
                   (row (floor (tile-index sel) 16))
                   (rx (+ sx (* col 8 sc)))
                   (ry (+ sy (* row 8 sc)))
                   (sz (* 8 sc)))
              (canvas-stroke-rect canvas rx ry sz sz (max 1 sc) (theme-ok-fg theme)))))))))

(defmethod ui-pointer-action ((node ui-gbc-tileset) (button (eql 272)))
  (values :select "Click 8x8 tile to inspect VRAM tile"))

(defun %tileset-hit-tile (node local-x local-y)
  (multiple-value-bind (bx by bw bh sc) (%tileset-blit-rect node)
    (declare (ignore bw bh))
    (let ((px (floor (- local-x bx) sc))
          (py (floor (- local-y by) sc)))
      (when (and (<= 0 px (1- +gbc-tileset-width+))
                 (<= 0 py (1- +gbc-tileset-height+)))
        (let* ((col (ash px -3))
               (row (ash py -3))
               (bank (if (>= col 16) 1 0))
               (tile-idx (+ (* row 16) (mod col 16)))
               (addr (+ #x8000 (* tile-idx 16)))
               (vram-off (+ (* bank #x2000) (* tile-idx 16)))
               (m (studio-machine (tileset-app node)))
               (pixels (and m (gbc-read-region m :vram vram-off 16))))
          (make-instance 'gbc-vram-tile
                         :bank bank :index tile-idx :address addr :pixels pixels))))))

(defmethod ui-handle-pointer ((node ui-gbc-tileset) phase x y button mods)
  (declare (ignore mods))
  (when (eq phase :press)
    (let ((tile (%tileset-hit-tile node (- x (ui-x node)) (- y (ui-y node)))))
      (when tile
        (setf (ui-object node) tile)
        (when (= button 272)
          (setf (%studio-selected-tile-rect (tileset-app node)) nil)
          (%studio-select-object (tileset-app node) tile)
          t)))))

;;; ---------------------------------------------------------------------------
;;; 8. Custom Widget 3: UI-GBC-PALETTES (8 BG + 8 OBJ CGB 4-Swatch Strips)
;;; ---------------------------------------------------------------------------

(defclass ui-gbc-palettes (ui-node)
  ((app        :initarg :app :reader palettes-app)
   (cached-bg  :initform nil :accessor %palettes-cached-bg)
   (cached-obj :initform nil :accessor %palettes-cached-obj)
   (cached-rev :initform -1 :accessor %palettes-cached-rev))
  (:default-initargs :focusable-p t :min-w 264 :min-h 188)
  (:documentation "Interactive 8 BG + 8 OBJ Game Boy Color palette swatch table."))

(defun %palettes-ensure-cache (node)
  (let* ((app (palettes-app node))
         (rev (%studio-state-revision app))
         (m (studio-machine app)))
    (when (and m (gbc-open-p m)
               (or (null (%palettes-cached-bg node))
                   (/= rev (%palettes-cached-rev node))))
      (multiple-value-bind (bg obj) (gbc-palettes m)
        (setf (%palettes-cached-bg node) bg
              (%palettes-cached-obj node) obj
              (%palettes-cached-rev node) rev)))
    (values (%palettes-cached-bg node) (%palettes-cached-obj node))))

(defun %palette-row-rect (node kind index)
  "Node-local (VALUES X Y W H) for palette KIND (:BG or :OBJ) row INDEX (0..7)."
  (let* ((w (ui-w node))
         (two-col (>= w 260))
         (pad 6)
         (hdr 18)
         (row-h 20))
    (if two-col
        (let* ((gap 10)
               (col-w (max 96 (floor (- w (* 2 pad) gap) 2)))
               (rx (if (eq kind :bg) pad (+ pad col-w gap)))
               (ry (+ pad hdr (* index row-h))))
          (values rx ry col-w (1- row-h)))
        (let* ((col-w (max 96 (- w (* 2 pad))))
               (ry (+ pad hdr (* (+ index (if (eq kind :obj) 9 0)) row-h))))
          (values pad ry col-w (1- row-h))))))

(defun %palette-at (node local-x local-y)
  (multiple-value-bind (bg obj) (%palettes-ensure-cache node)
    (loop for (kind . pals) in (list (cons :bg bg) (cons :obj obj)) do
      (loop for pal in pals for idx from 0 do
        (multiple-value-bind (rx ry rw rh) (%palette-row-rect node kind idx)
          (when (and (<= rx local-x) (< local-x (+ rx rw))
                     (<= ry local-y) (< local-y (+ ry rh)))
            (return-from %palette-at pal)))))
    nil))

(defparameter *bg-palette-labels* #("BG0" "BG1" "BG2" "BG3" "BG4" "BG5" "BG6" "BG7"))
(defparameter *obj-palette-labels* #("OB0" "OB1" "OB2" "OB3" "OB4" "OB5" "OB6" "OB7"))

(defmethod ui-render ((node ui-gbc-palettes) canvas theme root)
  (let* ((app (palettes-app node))
         (sel (studio-selected-object app))
         (dx (ui-draw-x node root))
         (dy (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (cr (theme-chrome-ramp theme))
         (ar (theme-active-ramp theme))
         (two-col (>= w 260))
         (pad 6)
         (gap 10)
         (col-w (if two-col (max 96 (floor (- w (* 2 pad) gap) 2)) (max 96 (- w (* 2 pad))))))
    (paint-bevel canvas dx dy w h (theme-well-base theme)
                 (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                 :bevel 2 :sunken-p t)
    ;; Column headers
    (canvas-draw-text canvas "BG Palettes (0-7)" (+ dx pad) (+ dy pad)
                      (theme-syn-kw theme) :font :ui-small)
    (when two-col
      (canvas-draw-text canvas "OBJ Palettes (0-7)" (+ dx pad col-w gap) (+ dy pad)
                        (theme-syn-def theme) :font :ui-small))
    (multiple-value-bind (bg obj) (%palettes-ensure-cache node)
      (dolist (group (list (list :bg *bg-palette-labels* bg)
                           (list :obj *obj-palette-labels* obj)))
        (destructuring-bind (kind labels pals) group
          (loop for pal in pals for idx from 0 do
            (multiple-value-bind (rx ry rw rh) (%palette-row-rect node kind idx)
              (let* ((px (+ dx rx))
                     (py (+ dy ry))
                     (selected-p (and (typep sel 'gbc-palette)
                                      (eq (palette-kind sel) kind)
                                      (= (palette-index sel) idx)))
                     (label-w 34)
                     (sw-area (max 40 (- rw label-w 6)))
                     (sw-w (max 8 (floor (- sw-area 12) 4)))
                     (sw-h (max 10 (- rh 4)))
                     (bgra-vec (palette-colors-bgra pal)))
                (when selected-p
                  (canvas-fill-rect canvas px py rw rh (bevel-ramp-sel ar))
                  (canvas-stroke-rect canvas px py rw rh 1 (theme-warn-fg theme)))
                (canvas-draw-text canvas (svref labels idx)
                                  (+ px 4) (+ py 3)
                                  (if selected-p (auto-contrast-fg (bevel-ramp-sel ar)) (theme-well-fg theme))
                                  :font :mono-small)
                (dotimes (c 4)
                  (let* ((sx (+ px label-w (* c (+ sw-w 3))))
                         (sy (+ py 2))
                         (col (if (< c (length bgra-vec))
                                  (%bgra32->rgba32 (aref bgra-vec c))
                                  #x000000FF)))
                    (paint-bevel canvas sx sy sw-w sw-h col
                                 (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                 :bevel 1)))))))))))

(defmethod ui-pointer-action ((node ui-gbc-palettes) (button (eql 272)))
  (values :select "Click palette row to inspect CGB palette"))

(defmethod ui-handle-pointer ((node ui-gbc-palettes) phase x y button mods)
  (declare (ignore mods))
  (when (eq phase :press)
    (let ((pal (%palette-at node (- x (ui-x node)) (- y (ui-y node)))))
      (when pal
        (setf (ui-object node) pal)
        (when (= button 272)
          (%studio-select-object (palettes-app node) pal)
          t)))))

;;; ---------------------------------------------------------------------------
;;; 9. CPU / Disassembly & Hex Memory Inspector Custom Views
;;; ---------------------------------------------------------------------------

(defclass ui-gbc-cpu-view (ui-node)
  ((app          :initarg :app :reader cpu-view-app)
   (cached-rev   :initform -1 :accessor %cpu-view-cached-rev)
   (cached-lines :initform nil :accessor %cpu-view-cached-lines)
   (disasm-y     :initform 138 :accessor %cpu-view-disasm-y))
  (:default-initargs :focusable-p t :min-w 320 :min-h 240 :weight 1))

(defun %cpu-view-ensure-disasm (node)
  (let* ((app (cpu-view-app node))
         (rev (%studio-state-revision app)))
    (unless (eql rev (%cpu-view-cached-rev node))
      (let* ((m (studio-machine app))
             (cpu (%studio-cpu app))
             (pc (cpu-pc cpu))
             (bps (gbc-list-breakpoints m))
             (insns (%studio-disassemble-range m pc 26)))
        (setf (%cpu-view-cached-lines node)
              (loop for insn in insns
                    for addr = (insn-address insn)
                    collect (list addr
                                  (%studio-format-instruction insn)
                                  (and (find addr bps :key #'bp-address) t)
                                  (= addr pc)))
              (%cpu-view-cached-rev node) rev)))
    (%cpu-view-cached-lines node)))

(defmethod ui-render ((node ui-gbc-cpu-view) canvas theme root)
  (let* ((app (cpu-view-app node))
         (m (studio-machine app))
         (cpu (%studio-cpu app))
         (dx (ui-draw-x node root))
         (dy (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (cr (theme-chrome-ramp theme))
         (hdr-h 124)
         (dis-y (+ hdr-h 6)))
    (setf (%cpu-view-disasm-y node) dis-y)
    ;; Top register & PPU well
    (paint-bevel canvas dx dy w hdr-h (theme-well-base theme)
                 (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                 :bevel 2 :sunken-p t)
    (let ((lx (+ dx 8))
          (y (+ dy 7))
          (fg (theme-well-fg theme))
          (kw (theme-syn-kw theme))
          (num (theme-syn-num theme)))
      (canvas-draw-text canvas
                        (format nil "PC:$~4,'0X  SP:$~4,'0X  AF:$~4,'0X (A:$~2,'0X F:$~2,'0X)"
                                (cpu-pc cpu) (cpu-sp cpu) (cpu-af cpu) (cpu-a cpu) (cpu-f cpu))
                        lx y (theme-syn-def theme) :font :mono)
      (incf y 18)
      (canvas-draw-text canvas
                        (format nil "BC:$~4,'0X  DE:$~4,'0X  HL:$~4,'0X   IME:~:[0~;1~] HALT:~:[0~;1~] ~A~:[~; 2x~]"
                                (cpu-bc cpu) (cpu-de cpu) (cpu-hl cpu)
                                (cpu-ime-p cpu) (cpu-halted-p cpu)
                                (if (cpu-cgb-mode-p cpu) "CGB" "DMG")
                                (cpu-double-speed-p cpu))
                        lx y fg :font :mono)
      (incf y 18)
      ;; Flags badges
      (canvas-draw-text canvas "FLAGS:" lx y kw :font :mono)
      (loop for (name active) in (list (list "Z" (cpu-flag-z-p cpu))
                                       (list "N" (cpu-flag-n-p cpu))
                                       (list "H" (cpu-flag-h-p cpu))
                                       (list "C" (cpu-flag-c-p cpu)))
            for fx from (+ lx 56) by 28 do
              (canvas-fill-rect canvas fx (1- y) 22 15
                                (if active (theme-cur-line-bg theme) (theme-gutter-bg theme)))
              (canvas-draw-text canvas name (+ fx 7) y
                                (if active (theme-ok-fg theme) (theme-muted-fg theme))
                                :font :mono-bold))
      (canvas-draw-text canvas
                        (format nil "LY:~3D  ROM0:~2,'0X ROMX:~2,'0X WRAM:~D VRAM:~D"
                                (cpu-ly cpu) (cpu-rom0-bank cpu) (cpu-rom-bank cpu)
                                (cpu-wram-bank cpu) (cpu-vram-bank cpu))
                        (+ lx 176) y num :font :mono-small)
      (incf y 20)
      (canvas-draw-text canvas
                        (format nil "LCDC:$~2,'0X STAT:$~2,'0X SCX:$~2,'0X SCY:$~2,'0X WX:$~2,'0X WY:$~2,'0X IF:$~2,'0X IE:$~2,'0X"
                                (cpu-lcdc cpu) (cpu-stat cpu) (cpu-scx cpu) (cpu-scy cpu)
                                (cpu-wx cpu) (cpu-wy cpu) (cpu-if cpu) (cpu-ie cpu))
                        lx y kw :font :mono-small)
      (incf y 18)
      (canvas-draw-text canvas
                        (format nil "Frame:~D  Cycles:~D  CPU:~,1F% (1s:~,1F%)  PC=~A"
                                (cpu-frame-count cpu) (cpu-total-cycles cpu)
                                (cpu-frame-usage cpu) (cpu-second-usage cpu)
                                (%studio-format-addr-with-symbol m (cpu-pc cpu) (cpu-rom-bank cpu)))
                        lx y (theme-muted-fg theme) :font :mono-small))
    ;; Bottom disassembly well
    (let ((dis-h (max 40 (- h dis-y))))
      (paint-bevel canvas dx (+ dy dis-y) w dis-h (theme-well-base theme)
                   (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                   :bevel 2 :sunken-p t)
      (canvas-draw-text canvas "SM83 Disassembly (click row to toggle BP)"
                        (+ dx 8) (+ dy dis-y 4) (theme-muted-fg theme) :font :ui-small)
      (let ((lines (%cpu-view-ensure-disasm node))
            (row-h 18)
            (start-y (+ dy dis-y 22))
            (max-y (+ dy dis-y dis-h -16)))
        (loop for (nil text bp-p pc-p) in lines
              for ry from start-y by row-h
              while (<= ry max-y) do
                (when pc-p
                  (canvas-fill-rect canvas (+ dx 3) (- ry 2) (- w 6) row-h (theme-cur-line-bg theme)))
                (when bp-p
                  (canvas-draw-text canvas "*" (+ dx 6) ry (theme-err-fg theme) :font :mono-bold))
                (when pc-p
                  (canvas-draw-text canvas ">" (+ dx 16) ry (theme-ok-fg theme) :font :mono-bold))
                (canvas-draw-text canvas text (+ dx 28) ry
                                  (cond (pc-p (theme-ok-fg theme))
                                        (bp-p (theme-err-fg theme))
                                        (t (theme-well-fg theme)))
                                  :font :mono-small))))))

(defmethod ui-pointer-action ((node ui-gbc-cpu-view) (button (eql 272)))
  (values :toggle "Click disassembly row to toggle breakpoint"))

(defmethod ui-handle-pointer ((node ui-gbc-cpu-view) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (let* ((ly (- y (ui-y node)))
           (rel (- ly (+ (%cpu-view-disasm-y node) 22))))
      (when (>= rel 0)
        (let* ((idx (floor rel 18))
               (entry (nth idx (%cpu-view-ensure-disasm node))))
          (when entry
            (%studio-toggle-bp-at-addr (cpu-view-app node) (first entry))
            t))))))

(defclass ui-gbc-hex-view (ui-node)
  ((app          :initarg :app :reader hex-view-app)
   (cached-rev   :initform -1 :accessor %hex-cached-rev)
   (cached-base  :initform -1 :accessor %hex-cached-base)
   (cached-lines :initform nil :accessor %hex-cached-lines))
  (:default-initargs :focusable-p t :min-w 320 :min-h 140 :weight 1))

(defun %hex-ensure-lines (node)
  (let* ((app (hex-view-app node))
         (rev (%studio-state-revision app))
         (base (%studio-memory-base app)))
    (unless (and (eql rev (%hex-cached-rev node))
                 (eql base (%hex-cached-base node)))
      (let ((m (studio-machine app))
            (rows nil))
        (dotimes (r 24)
          (let ((row-addr (logand (+ base (* r 16)) #xFFFF)))
            (push
             (with-output-to-string (out)
               (format out "$~4,'0X: " row-addr)
               (let ((ascii (make-string 16 :initial-element #\.)))
                 (dotimes (c 16)
                   (let ((b (gbc-read-u8 m (logand (+ row-addr c) #xFFFF))))
                     (format out "~2,'0X " b)
                     (when (= (mod c 4) 3) (write-char #\Space out))
                     (setf (char ascii c) (if (<= 32 b 126) (code-char b) #\.))))
                 (format out "|~A|" ascii)))
             rows)))
        (setf (%hex-cached-lines node) (nreverse rows)
              (%hex-cached-rev node) rev
              (%hex-cached-base node) base)))
    (%hex-cached-lines node)))

(defmethod ui-render ((node ui-gbc-hex-view) canvas theme root)
  (let* ((dx (ui-draw-x node root))
         (dy (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (cr (theme-chrome-ramp theme))
         (lines (%hex-ensure-lines node)))
    (paint-bevel canvas dx dy w h (theme-well-base theme)
                 (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                 :bevel 2 :sunken-p t)
    (loop for line in lines
          for ry from (+ dy 6) by 17
          while (<= (+ ry 15) (+ dy h -4)) do
            (canvas-draw-text canvas line (+ dx 8) ry (theme-well-fg theme) :font :mono-small))))

(defmethod ui-handle-scroll ((node ui-gbc-hex-view) dx dy discrete)
  (declare (ignore dx))
  (let ((steps (win:normalize-scroll-steps dy discrete)))
    (when (/= steps 0)
      (%studio-jump-memory (hex-view-app node)
                           (max 0 (min #xFF00 (+ (%studio-memory-base (hex-view-app node))
                                                 (* steps 16)))))
      t)))

(defmethod ui-handle-key ((node ui-gbc-hex-view) kc ks mods state)
  (declare (ignore kc mods))
  (when (= state 1)
    (let* ((app (hex-view-app node))
           (base (%studio-memory-base app))
           (next (case ks
                   (#xFF52 (max 0 (- base 16)))
                   (#xFF54 (min #xFF00 (+ base 16)))
                   (#xFF55 (max 0 (- base #x100)))
                   (#xFF56 (min #xFF00 (+ base #x100)))
                   (#xFF50 0)
                   (#xFF57 #xFF00))))
      (when next
        (%studio-jump-memory app next)
        t))))

;;; ---------------------------------------------------------------------------
;;; 9B. Custom Widget 5: UI-GBC-BLINKENLIGHTS (Live Mainframe CPU + Memory Panel)
;;; ---------------------------------------------------------------------------

(defparameter *blinken-heat-fg*
  #(#x485566FF #x88A0B8FF #xB87333FF #xCC7E2EFF
    #xDC8A2BFF #xE8982AFF #xF5A82EFF #xFF9428FF
    #xFF7C2CFF #xFF6438FF #xFF4C4CFF #xFF5C60FF
    #xFF7A68FF #xFFB068FF #xFFE08AFF #xFFF8D8FF)
  "16-level RGBA heat ramp for Blinkenlights mutated bytes (cold slate -> amber -> crimson -> white-gold).")

(defparameter *blinken-heat-bg*
  #(#x0B0F14FF #x10161EFF #x191815FF #x221B14FF
    #x2B1E14FF #x362115FF #x422416FF #x4D2418FF
    #x5A221BFF #x661F20FF #x731C24FF #x821E2AFF
    #x912630FF #xA03634FF #xAD562EFF #xB87A2AFF)
  "16-level RGBA cell background heat ramp for Blinkenlights memory grids.")

(defparameter *blinken-reg-names* #("AF" "BC" "DE" "HL" "SP" "PC"))
(defparameter *blinken-reg-base-colors*
  #(#xE6A23CFF #x5CB8D8FF #x6CC4A1FF #xB48EE6FF #xE05A6CFF #x4CE07AFF)
  "Steady-on LED colors for AF, BC, DE, HL, SP, PC.")

(defparameter *blinken-flag-labels* #("Z" "N" "H" "C" "IME" "HLT" "CGB" "2X"))
(defparameter *blinken-pad-labels*  #("R" "L" "U" "D" "A" "B" "SL" "ST"))
(defparameter *blinken-apu-labels*  #("CH1" "CH2" "CH3" "CH4"))
(defparameter *blinken-apu-colors*  #(#xE6A23CFF #x5CB8D8FF #x4CE07AFF #xE05A6CFF))
(defparameter *blinken-hex-chars*   "0123456789ABCDEF")

;; Compact 5x7 pixel bitmap font for hex digits 0..F (zero FreeType calls for 256-byte grid!)
(defparameter *blinken-hex-font-5x7*
  (make-array
   '(16 7)
   :element-type '(unsigned-byte 8)
   :initial-contents
   '((#b01110 #b10001 #b10011 #b10101 #b11001 #b10001 #b01110)  ; 0
     (#b00100 #b01100 #b00100 #b00100 #b00100 #b00100 #b01110)  ; 1
     (#b01110 #b10001 #b00001 #b00110 #b01000 #b10000 #b11111)  ; 2
     (#b11110 #b00001 #b00001 #b01110 #b00001 #b00001 #b11110)  ; 3
     (#b00010 #b00110 #b01010 #b10010 #b11111 #b00010 #b00010)  ; 4
     (#b11111 #b10000 #b11110 #b00001 #b00001 #b10001 #b01110)  ; 5
     (#b01110 #b10000 #b11110 #b10001 #b10001 #b10001 #b01110)  ; 6
     (#b11111 #b00001 #b00010 #b00100 #b01000 #b01000 #b01000)  ; 7
     (#b01110 #b10001 #b10001 #b01110 #b10001 #b10001 #b01110)  ; 8
     (#b01110 #b10001 #b10001 #b01111 #b00001 #b00010 #b01100)  ; 9
     (#b01110 #b10001 #b10001 #b11111 #b10001 #b10001 #b10001)  ; A
     (#b11110 #b10001 #b10001 #b11110 #b10001 #b10001 #b11110)  ; B
     (#b01110 #b10001 #b10000 #b10000 #b10000 #b10001 #b01110)  ; C
     (#b11100 #b10010 #b10001 #b10001 #b10001 #b10010 #b11100)  ; D
     (#b11111 #b10000 #b10000 #b11110 #b10000 #b10000 #b11111)  ; E
     (#b11111 #b10000 #b10000 #b11110 #b10000 #b10000 #b10000)))) ; F

(declaim (inline %blinken-draw-hex-digit %blinken-draw-hex-byte))
(defun %blinken-draw-hex-digit (sap cw left top right bottom x y nibble px32)
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum cw left top right bottom x y nibble)
           (type (unsigned-byte 32) px32)
           (optimize (speed 3) (safety 0)))
  (let ((font *blinken-hex-font-5x7*))
    (declare (type (simple-array (unsigned-byte 8) (16 7)) font))
    (dotimes (row 7)
      (let ((py (the fixnum (+ y row))))
        (when (and (>= py top) (< py bottom))
          (let ((bits (aref font nibble row))
                (row-off (the fixnum (ash (the fixnum (* py cw)) 2))))
            (declare (type (unsigned-byte 8) bits)
                     (type fixnum row-off))
            (dotimes (col 5)
              (when (logbitp (the (integer 0 4) (- 4 col)) bits)
                (let ((px (the fixnum (+ x col))))
                  (when (and (>= px left) (< px right))
                    (setf (sb-sys:sap-ref-32 sap (the fixnum (+ row-off (the fixnum (ash px 2)))))
                          px32)))))))))))

(defun %blinken-draw-hex-byte (sap cw left top right bottom x y byte px32)
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum cw left top right bottom x y byte)
           (type (unsigned-byte 32) px32)
           (optimize (speed 3) (safety 0)))
  (%blinken-draw-hex-digit sap cw left top right bottom x y (the fixnum (ash byte -4)) px32)
  (%blinken-draw-hex-digit sap cw left top right bottom (the fixnum (+ x 6)) y (logand byte #xF) px32))

(defun %blinken-draw-hex-digit-scaled (sap cw left top right bottom x y nibble px32 sfp)
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum cw left top right bottom x y nibble)
           (type (unsigned-byte 32) px32 sfp)
           (optimize (speed 3) (safety 1)))
  (let ((font *blinken-hex-font-5x7*))
    (declare (type (simple-array (unsigned-byte 8) (16 7)) font))
    (dotimes (row 7)
      (let* ((ry0 (max top (canvas-scale-px (the fixnum (+ y row)) sfp)))
             (ry1 (min bottom (canvas-scale-px (the fixnum (+ y row 1)) sfp))))
        (declare (type fixnum ry0 ry1))
        (when (< ry0 ry1)
          (let ((bits (aref font nibble row)))
            (declare (type (unsigned-byte 8) bits))
            (dotimes (col 5)
              (when (logbitp (the (integer 0 4) (- 4 col)) bits)
                (let* ((rx0 (max left (canvas-scale-px (the fixnum (+ x col)) sfp)))
                       (rx1 (min right (canvas-scale-px (the fixnum (+ x col 1)) sfp))))
                  (declare (type fixnum rx0 rx1))
                  (when (< rx0 rx1)
                    (loop for py fixnum from ry0 below ry1
                          for row-off fixnum = (the fixnum (ash (the fixnum (* py cw)) 2)) do
                            (loop for px fixnum from rx0 below rx1 do
                              (setf (sb-sys:sap-ref-32 sap (the fixnum (+ row-off (the fixnum (ash px 2)))))
                                    px32)))))))))))))

(defun %blinken-draw-hex-byte-scaled (sap cw left top right bottom x y byte px32 sfp)
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum cw left top right bottom x y byte)
           (type (unsigned-byte 32) px32 sfp))
  (%blinken-draw-hex-digit-scaled sap cw left top right bottom x y (ash byte -4) px32 sfp)
  (%blinken-draw-hex-digit-scaled sap cw left top right bottom (+ x 6) y (logand byte #xF) px32 sfp))

(defclass ui-gbc-blinkenlights (ui-node)
  ((app           :initarg :app :reader blinken-app)
   (mem-base      :initarg :mem-base :initform #xC000 :accessor blinken-mem-base)
   (cached-rev    :initform -1 :accessor %blinken-cached-rev)
   (initialized-p :initform nil :accessor %blinken-initialized-p)
   (prev-regs     :initform (make-array 6 :element-type '(unsigned-byte 16) :initial-element 0)
                  :reader %blinken-prev-regs)
   (curr-regs     :initform (make-array 6 :element-type '(unsigned-byte 16) :initial-element 0)
                  :reader %blinken-curr-regs)
   (reg-bit-heat  :initform (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0)
                  :reader %blinken-reg-bit-heat)
   (prev-wram     :initform (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)
                  :reader %blinken-prev-wram)
   (curr-wram     :initform (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)
                  :reader %blinken-curr-wram)
   (heat-wram     :initform (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)
                  :reader %blinken-heat-wram)
   (prev-oam      :initform (make-array 160 :element-type '(unsigned-byte 8) :initial-element 0)
                  :reader %blinken-prev-oam)
   (curr-oam      :initform (make-array 160 :element-type '(unsigned-byte 8) :initial-element 0)
                  :reader %blinken-curr-oam)
   (heat-oam      :initform (make-array 160 :element-type '(unsigned-byte 8) :initial-element 0)
                  :reader %blinken-heat-oam)
   (prev-io       :initform (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)
                  :reader %blinken-prev-io)
   (curr-io       :initform (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)
                  :reader %blinken-curr-io)
   (heat-io       :initform (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)
                  :reader %blinken-heat-io)
   (apu-levels    :initform (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)
                  :reader %blinken-apu-levels)
   (apu-peaks     :initform (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)
                  :reader %blinken-apu-peaks)
   (ascii-scratch :initform (make-string 16 :initial-element #\.)
                  :reader %blinken-ascii-scratch)
   (row-addr-strs :initform (make-array 16 :initial-element "")
                  :reader %blinken-row-addr-strs)
   (row-addr-base :initform -1 :accessor %blinken-row-addr-base)
   (last-disasm-pc :initform -1 :accessor %blinken-last-disasm-pc)
   (last-disasm-bk :initform -1 :accessor %blinken-last-disasm-bk)
   (cached-disasm :initform nil :accessor %blinken-cached-disasm)
   (active-wram-writes :initform 0 :accessor %blinken-wram-writes)
   (active-oam-writes  :initform 0 :accessor %blinken-oam-writes)
   (active-io-writes   :initform 0 :accessor %blinken-io-writes))
  (:default-initargs :focusable-p nil :min-w 340 :min-h 260 :weight 1)
  (:documentation "Live jart.dev/blinkenlights-inspired SM83 CPU register LED front panel, APU meters, and mutating memory heat visualizer."))

(defun %blinken-sample-range (machine base prev curr heat count init-p)
  "Bulk-read COUNT bus bytes from BASE into CURR (1 FFI call), diff against PREV, and update HEAT decay (0..15).
Returns number of bytes that changed on this sample."
  (declare (type (simple-array (unsigned-byte 8) (*)) prev curr heat)
           (type fixnum base count)
           (optimize (speed 3) (safety 1)))
  (gbc-read-bus-slice-into machine base curr count)
  (let ((writes 0))
    (declare (type fixnum writes))
    (dotimes (i count writes)
      (let ((b (aref curr i))
            (old (aref prev i))
            (h (aref heat i)))
        (cond
          ((not init-p)
           (setf (aref prev i) b
                 (aref heat i) 0))
          ((/= b old)
           (incf writes)
           (setf (aref prev i) b
                 (aref heat i) 15))
          ((plusp h)
           (setf (aref heat i) (1- h))))))))

(defun %blinken-ensure-sample (node)
  "Refresh Blinkenlights snapshots & heat decay once per studio revision (0 B when unchanged)."
  (let* ((app (blinken-app node))
         (rev (%studio-state-revision app)))
    (unless (eql rev (%blinken-cached-rev node))
      (let* ((m (studio-machine app))
             (cpu (%studio-cpu app))
             (init-p (%blinken-initialized-p node))
             (pregs (%blinken-prev-regs node))
             (cregs (%blinken-curr-regs node))
             (rheat (%blinken-reg-bit-heat node)))
        (when (and m (gbc-open-p m) cpu)
          (setf (aref cregs 0) (cpu-af cpu)
                (aref cregs 1) (cpu-bc cpu)
                (aref cregs 2) (cpu-de cpu)
                (aref cregs 3) (cpu-hl cpu)
                (aref cregs 4) (cpu-sp cpu)
                (aref cregs 5) (cpu-pc cpu))
          ;; Update 6x16 register bit flip lamps
          (dotimes (r 6)
            (let ((cur (aref cregs r))
                  (old (aref pregs r))
                  (base-idx (* r 16)))
              (dotimes (bit 16)
                (let* ((idx (+ base-idx bit))
                       (h (aref rheat idx))
                       (changed-p (and init-p
                                       (/= (logand (ash cur (- bit)) 1)
                                           (logand (ash old (- bit)) 1)))))
                  (cond
                    (changed-p (setf (aref rheat idx) 15))
                    ((plusp h) (setf (aref rheat idx) (1- h))))))
              (setf (aref pregs r) cur)))
          ;; Bulk sample WRAM page, OAM ($FE00), and IO+HRAM ($FF00) in 3 FFI calls (down from 672!)
          (setf (%blinken-wram-writes node)
                (%blinken-sample-range m (blinken-mem-base node)
                                       (%blinken-prev-wram node)
                                       (%blinken-curr-wram node)
                                       (%blinken-heat-wram node)
                                       256 init-p)
                (%blinken-oam-writes node)
                (%blinken-sample-range m #xFE00
                                       (%blinken-prev-oam node)
                                       (%blinken-curr-oam node)
                                       (%blinken-heat-oam node)
                                       160 init-p)
                (%blinken-io-writes node)
                (%blinken-sample-range m #xFF00
                                       (%blinken-prev-io node)
                                       (%blinken-curr-io node)
                                       (%blinken-heat-io node)
                                       256 init-p))
          ;; Live 4-channel APU levels + smooth peak decay
          (let ((lvls (%blinken-apu-levels node))
                (pks (%blinken-apu-peaks node)))
            (gbc-apu-levels-into m lvls)
            (dotimes (ch 4)
              (let ((cur (aref lvls ch))
                    (pk (aref pks ch)))
                (setf (aref pks ch) (if (>= cur pk) cur (max 0 (- pk 8)))))))
          ;; Refresh row address labels only when mem-base changes
          (unless (eql (blinken-mem-base node) (%blinken-row-addr-base node))
            (let ((strs (%blinken-row-addr-strs node))
                  (base (blinken-mem-base node)))
              (dotimes (row 16)
                (setf (aref strs row) (format nil "$~4,'0X" (logand (+ base (* row 16)) #xFFFF))))
              (setf (%blinken-row-addr-base node) base)))
          ;; Disassemble live PC trail only when PC or ROM bank changes
          (let ((pc (cpu-pc cpu))
                (bk (cpu-rom-bank cpu)))
            (unless (and (eql pc (%blinken-last-disasm-pc node))
                         (eql bk (%blinken-last-disasm-bk node)))
              (let ((insns (%studio-disassemble-range m pc 4)))
                (setf (%blinken-cached-disasm node)
                      (loop for insn in insns
                            collect (%studio-format-instruction insn))
                      (%blinken-last-disasm-pc node) pc
                      (%blinken-last-disasm-bk node) bk))))
          (setf (%blinken-initialized-p node) t
                (%blinken-cached-rev node) rev))))))

(defun %blinken-set-mem-base (node addr)
  (let ((a (logand (max 0 (min #xFF00 addr)) #xFF00)))
    (setf (blinken-mem-base node) a
          (%blinken-initialized-p node) nil
          (%blinken-cached-rev node) -1)
    (ui-invalidate node)))

(defmethod ui-render ((node ui-gbc-blinkenlights) canvas theme root)
  (%blinken-ensure-sample node)
  (let* ((app (blinken-app node))
         (m (studio-machine app))
         (cpu (%studio-cpu app))
         (dx (ui-draw-x node root))
         (dy (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (cr (theme-chrome-ramp theme))
         (cregs (%blinken-curr-regs node))
         (rheat (%blinken-reg-bit-heat node))
         (y (+ dy 6))
         (lx (+ dx 8)))
    ;; Deep obsidian operator console well
    (paint-bevel canvas dx dy w h #x090C11FF
                 (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                 :bevel 2 :sunken-p t)
    ;; Header strip
    (canvas-draw-text canvas
                      (format nil "SM83 FRONT PANEL  FR:~D  ROMX:$~2,'0X  WRAM:~D  VRAM:~D  ~A~:[~; 2x~]"
                              (cpu-frame-count cpu) (cpu-rom-bank cpu)
                              (cpu-wram-bank cpu) (cpu-vram-bank cpu)
                              (if (cpu-cgb-mode-p cpu) "CGB" "DMG")
                              (cpu-double-speed-p cpu))
                      lx y #xE6A23CFF :font :mono-small)
    (incf y 17)
    ;; 1. 6x16 Register Binary LED Bank
    (let* ((lamp-area (max 160 (- w 96)))
           (lamp-w (max 7 (min 15 (floor (- lamp-area 22) 16))))
           (lamp-h 11)
           (row-step 15)
           (lamps-x (+ lx 76)))
      (dotimes (r 6)
        (let ((val (aref cregs r))
              (base-col (aref *blinken-reg-base-colors* r))
              (base-idx (* r 16)))
          (canvas-draw-text canvas (aref *blinken-reg-names* r) lx y base-col :font :mono-bold)
          (canvas-draw-text canvas (format nil "$~4,'0X" val) (+ lx 22) y #xD6DFE8FF :font :mono-small)
          (dotimes (i 16)
            (let* ((bit (- 15 i))
                   (on-p (logbitp bit val))
                   (heat (aref rheat (+ base-idx bit)))
                   (nibble-gap (* (floor i 4) 5))
                   (byte-gap (if (>= i 8) 4 0))
                   (bx (+ lamps-x (* i (+ lamp-w 1)) nibble-gap byte-gap))
                   (fill (cond
                           ((and on-p (>= heat 10)) #xFFF6CCFF)
                           ((and on-p (>= heat 4))  #xFFB84DFF)
                           (on-p                    base-col)
                           ((>= heat 8)             #x4A2630FF)
                           ((>= heat 3)             #x272028FF)
                           (t                       #x161C24FF))))
              (canvas-fill-rect canvas bx y lamp-w lamp-h fill)
              (when on-p
                (canvas-fill-rect canvas (+ bx 1) (+ y 1) (max 1 (- lamp-w 2)) 2 #xFFFFFF55)))))
        (incf y row-step)))
    (incf y 4)
    ;; 2. CPU Flags + Joypad Live Lamps
    (let ((flag-bits (vector (cpu-flag-z-p cpu) (cpu-flag-n-p cpu) (cpu-flag-h-p cpu) (cpu-flag-c-p cpu)
                             (cpu-ime-p cpu) (cpu-halted-p cpu) (cpu-cgb-mode-p cpu) (cpu-double-speed-p cpu)))
          (pad-mask (if (and m (gbc-open-p m)) (gbc-key-mask m) 0))
          (fx lx))
      (dotimes (i 8)
        (let* ((lbl (aref *blinken-flag-labels* i))
               (on (aref flag-bits i))
               (bw (+ 10 (* (length lbl) 6))))
          (canvas-fill-rect canvas fx y bw 14 (if on #x2C4A34FF #x141A22FF))
          (canvas-stroke-rect canvas fx y bw 14 1 (if on #x5EE08AFF #x26303CFF))
          (canvas-draw-text canvas lbl (+ fx 5) (+ y 1)
                            (if on #xE8FFF0FF #x526072FF) :font :mono-small)
          (incf fx (+ bw 3))))
      (incf fx 6)
      (when (< (+ fx 160) (+ dx w -6))
        (dotimes (i 8)
          (let* ((lbl (aref *blinken-pad-labels* i))
                 (on (logbitp i pad-mask))
                 (bw (+ 6 (* (length lbl) 6))))
            (when (< (+ fx bw) (+ dx w -6))
              (canvas-fill-rect canvas fx y bw 14 (if on #x7A2432FF #x141A22FF))
              (canvas-stroke-rect canvas fx y bw 14 1 (if on #xFF6B7AFF #x26303CFF))
              (canvas-draw-text canvas lbl (+ fx 3) (+ y 1)
                                (if on #xFFF0F2FF #x526072FF) :font :mono-small)
              (incf fx (+ bw 2)))))))
    (incf y 18)
    ;; 2B. LY Scanline Gauge + 4-Channel Live APU Level Meters (CH1..CH4)
    (let* ((ly (cpu-ly cpu))
           (vblank-p (>= ly 144))
           (ly-bar-w (max 60 (min 150 (floor (- w 24) 4))))
           (ly-fill (min ly-bar-w (floor (* ly-bar-w ly) 153)))
           (apu-x (+ lx 56 ly-bar-w 12))
           (apu-avail (max 80 (- (+ dx w -8) apu-x)))
           (ch-slot-w (floor apu-avail 4))
           (lvls (%blinken-apu-levels node))
           (pks (%blinken-apu-peaks node)))
      (canvas-draw-text canvas (format nil "LY:~3D" ly) lx (- y 1)
                        (if vblank-p #xFF6070FF #x88A0B8FF) :font :mono-small)
      (canvas-fill-rect canvas (+ lx 52) (+ y 2) ly-bar-w 8 #x141A22FF)
      (canvas-fill-rect canvas (+ lx 52) (+ y 2) ly-fill 8 (if vblank-p #xE0485AFF #x46B8D8FF))
      (when (>= ch-slot-w 44)
        (dotimes (ch 4)
          (let* ((cx (+ apu-x (* ch ch-slot-w)))
                 (bw (max 14 (- ch-slot-w 30)))
                 (lvl (aref lvls ch))
                 (pk (aref pks ch))
                 (col (aref *blinken-apu-colors* ch))
                 (fw (floor (* bw lvl) 255))
                 (px-pk (floor (* bw pk) 255)))
            (canvas-draw-text canvas (aref *blinken-apu-labels* ch) cx (- y 1)
                              (if (plusp lvl) col #x485566FF) :font :mono-small)
            (canvas-fill-rect canvas (+ cx 24) (+ y 2) bw 8 #x141A22FF)
            (when (plusp fw)
              (canvas-fill-rect canvas (+ cx 24) (+ y 2) fw 8 col))
            (when (> px-pk 1)
              (canvas-fill-rect canvas (+ cx 24 (min (1- bw) px-pk)) (+ y 1) 2 10 #xFFF4D0FF))))))
    (incf y 15)
    ;; 3. Live OAM (40x4) + IO/HRAM (32x8) Activity Heat Matrices
    (let* ((mat-h 74)
           (oam-w (min 248 (floor (- w 24) 2)))
           (io-x (+ lx oam-w 12))
           (io-w (max 80 (- (+ dx w -8) io-x)))
           (oam-curr (%blinken-curr-oam node))
           (oam-heat (%blinken-heat-oam node))
           (io-curr (%blinken-curr-io node))
           (io-heat (%blinken-heat-io node)))
      (canvas-draw-text canvas (format nil "OAM $FE00 (~DΔ)" (%blinken-oam-writes node))
                        lx y #x6CC4A1FF :font :mono-small)
      (canvas-draw-text canvas (format nil "IO/HRAM $FF00 (~DΔ)" (%blinken-io-writes node))
                        io-x y #xB48EE6FF :font :mono-small)
      (incf y 14)
      (let ((cw (max 3 (floor (- oam-w 4) 20)))
            (ch 7))
        (dotimes (sp 40)
          (let* ((col (mod sp 20))
                 (row-grp (floor sp 20))
                 (sx (+ lx (* col cw)))
                 (sy (+ y (* row-grp (+ (* 4 ch) 4)))))
            (dotimes (b 4)
              (let* ((idx (+ (* sp 4) b))
                     (val (aref oam-curr idx))
                     (ht (aref oam-heat idx))
                     (col-c (cond
                              ((plusp ht) (aref *blinken-heat-fg* ht))
                              ((plusp val) #x2A5248FF)
                              (t #x141A22FF))))
                (canvas-fill-rect canvas sx (+ sy (* b ch)) (max 2 (1- cw)) (max 2 (1- ch)) col-c))))))
      (let ((cw (max 4 (floor (- io-w 4) 32)))
            (ch 7))
        (dotimes (i 256)
          (let* ((col (mod i 32))
                 (row (floor i 32))
                 (val (aref io-curr i))
                 (ht (aref io-heat i))
                 (col-c (cond
                          ((plusp ht) (aref *blinken-heat-fg* ht))
                          ((plusp val) (if (>= i #x80) #x3D3566FF #x26445CFF))
                          (t #x141A22FF))))
            (canvas-fill-rect canvas (+ io-x (* col cw)) (+ y (* row ch))
                              (max 2 (1- cw)) (max 2 (1- ch)) col-c))))
      (incf y (- mat-h 12)))
    ;; 4. Live Mutating Memory Hex + ASCII Dump (Zero-FreeType 5x7 Pixel Bitmap Renderer!)
    (let* ((mem-curr (%blinken-curr-wram node))
           (mem-heat (%blinken-heat-wram node))
           (addr-strs (%blinken-row-addr-strs node))
           (asc (%blinken-ascii-scratch node))
           (disasm-reserve 74)
           (max-hex-y (- (+ dy h) disasm-reserve))
           (row-h 15)
           (hex-x (+ lx 46))
           (cell-w (max 15 (min 21 (floor (- w 168) 16))))
           (ascii-x (+ hex-x (* 16 cell-w) 10))
           (sap (generix.canvas::canvas-sap canvas))
           (sfp (canvas-scale-fp canvas))
           (hi-p (> sfp +canvas-scale-fp-one+))
           (canvas-w (the fixnum (canvas-pixel-width canvas))))
      (canvas-draw-text canvas
                        (format nil "LIVE MEMORY $~4,'0X..$~4,'0X  (~DΔ/frame · scroll to pan)"
                                (blinken-mem-base node)
                                (logand (+ (blinken-mem-base node) #xFF) #xFFFF)
                                (%blinken-wram-writes node))
                        lx y #xE6A23CFF :font :mono-small)
      (incf y 15)
      (multiple-value-bind (cl ct cr-b cb)
          (if hi-p
              (generix.canvas::%physical-clip-bounds canvas)
              (generix.canvas::%clip-bounds canvas))
        (dotimes (row 16)
          (when (> (+ y row-h) max-hex-y)
            (return))
          (canvas-draw-text canvas (aref addr-strs row) lx y #x5C6E82FF :font :mono-small)
          (dotimes (col 16)
            (let* ((idx (+ (* row 16) col))
                   (b (aref mem-curr idx))
                   (ht (aref mem-heat idx))
                   (cx (+ hex-x (* col cell-w) (if (>= col 8) 4 0)))
                   (fg (cond
                         ((plusp ht) (aref *blinken-heat-fg* ht))
                         ((plusp b)  #x98B0C8FF)
                         (t          #x34404EFF))))
              (when (>= ht 2)
                (canvas-fill-rect canvas (- cx 1) (- y 1) (- cell-w 1) (- row-h 2)
                                  (aref *blinken-heat-bg* ht)))
              (if hi-p
                  (%blinken-draw-hex-byte-scaled sap canvas-w cl ct cr-b cb
                                                 (+ cx 1) (+ y 3) b
                                                 (generix.canvas::%rgba->premul-argb32 fg) sfp)
                  (%blinken-draw-hex-byte sap canvas-w cl ct cr-b cb
                                          (+ cx 1) (+ y 3) b
                                          (generix.canvas::%rgba->premul-argb32 fg)))))
          (when (< (+ ascii-x 96) (+ dx w -6))
            (dotimes (col 16)
              (let ((b (aref mem-curr (+ (* row 16) col))))
                (setf (char asc col) (if (<= 32 b 126) (code-char b) #\.))))
            (canvas-draw-text canvas asc ascii-x y #x687C94FF :font :mono-small))
          (incf y row-h)))
      ;; 5. Live PC Instruction Ticker (bottom strip)
      (let ((py (max (+ y 4) (- (+ dy h) 68))))
        (canvas-fill-rect canvas (+ dx 4) py (- w 8) 1 #x242E3AFF)
        (incf py 4)
        (loop for line in (%blinken-cached-disasm node)
              for idx from 0 below 4
              while (<= (+ py 13) (+ dy h -4)) do
                (when (zerop idx)
                  (canvas-fill-rect canvas (+ dx 4) (- py 1) (- w 8) 14 #x182C22FF))
                (canvas-draw-text canvas (if (zerop idx) ">" " ") lx py #x4CE07AFF :font :mono-bold)
                (canvas-draw-text canvas line (+ lx 10) py
                                  (if (zerop idx) #xA8FFB8FF #x7C90A6FF) :font :mono-small)
                (incf py 14))))))

(defmethod ui-handle-scroll ((node ui-gbc-blinkenlights) dx dy discrete)
  (declare (ignore dx))
  (let ((steps (win:normalize-scroll-steps dy discrete)))
    (when (/= steps 0)
      (%blinken-set-mem-base node (+ (blinken-mem-base node) (* steps #x100)))
      t)))

(defmethod ui-handle-pointer ((node ui-gbc-blinkenlights) phase x y button mods)
  (declare (ignore x y button mods))
  ;; Keep keyboard focus on :screen so the user can keep playing seamlessly!
  (when (eq phase :press)
    (let ((screen (%studio-widget (blinken-app node) :screen)))
      (when screen
        (ui-focus (ui-app-root (blinken-app node)) screen)))
    t))

;;; ---------------------------------------------------------------------------
;;; 10. Core Studio Actions & Public Control API
;;; ---------------------------------------------------------------------------

(defun %studio-select-object (app obj)
  "Select live GBC domain presentation OBJ on APP and refresh selection banner/screen."
  (setf (studio-selected-object app) obj)
  (let ((chip (%studio-widget app :selection-chip))
        (screen (%studio-widget app :screen)))
    (when chip
      (multiple-value-bind (pt lbl) (present-object obj)
        (setf (ui-object chip) obj
              (ui-ptype chip) (or pt 'presentation-object)
              (ui-label-text chip) (or lbl "Nothing selected"))))
    (when screen
      (setf (ui-object screen) (or obj (studio-machine app)))
      (ui-invalidate screen)))
  (let ((vram-detail (%studio-widget app :vram-detail))
        (tileset (%studio-widget app :tileset))
        (palettes (%studio-widget app :palettes)))
    (when vram-detail
      (setf (ui-label-text vram-detail)
            (if obj (or (nth-value 1 (present-object obj)) "") "Click a tile or palette to inspect")))
    (when tileset (ui-invalidate tileset))
    (when palettes (ui-invalidate palettes)))
  (let ((oam-table (%studio-widget app :oam-table)))
    (when (and oam-table (typep obj 'gbc-oam-sprite))
      (setf (ui-value oam-table) obj)
      (ui-invalidate oam-table)))
  (let ((sel-bar (%studio-widget app :selection-bar)))
    (when sel-bar (ui-invalidate sel-bar)))
  obj)

(defun gbc-studio-hit-test-screen (app px py &key (select t))
  "Hit-test GBC LCD pixel (PX, PY) in 0..159 x 0..143.
Checks visible OAM sprites first (screen-x = sprite-x - 8, screen-y = sprite-y - 16),
else resolves the BG tile under ((PX + SCX) mod 256, (PY + SCY) mod 256).
When SELECT is true (default), selects the hit live object on APP."
  (unless (and (integerp px) (integerp py)
               (<= 0 px (1- +gbc-screen-width+))
               (<= 0 py (1- +gbc-screen-height+)))
    (return-from gbc-studio-hit-test-screen nil))
  (let ((m (studio-machine app)))
    (unless (and m (gbc-open-p m))
      (return-from gbc-studio-hit-test-screen nil))
    ;; 1. Visible OAM sprites first (lowest OAM index has priority in CGB)
    (dolist (sp (%studio-oam app))
      (when (sprite-visible-p sp)
        (let ((sx (- (sprite-x sp) 8))
              (sy (- (sprite-y sp) 16))
              (h (sprite-height sp)))
          (when (and (<= sx px) (< px (+ sx 8))
                     (<= sy py) (< py (+ sy h)))
            (when select
              (setf (%studio-selected-tile-rect app) nil)
              (%studio-select-object app sp))
            (return-from gbc-studio-hit-test-screen sp)))))
    ;; 2. Background tile under (px + SCX, py + SCY)
    (let* ((cpu (%studio-cpu app))
           (lcdc (cpu-lcdc cpu))
           (scx (cpu-scx cpu))
           (scy (cpu-scy cpu))
           (map-x (logand (+ px scx) #xFF))
           (map-y (logand (+ py scy) #xFF))
           (tile-col (ash map-x -3))
           (tile-row (ash map-y -3))
           (map-vram-base (if (logbitp 3 lcdc) #x1C00 #x1800))
           (map-bus-base (if (logbitp 3 lcdc) #x9C00 #x9800))
           (map-idx (+ (* tile-row 32) tile-col))
           (map-off (+ map-vram-base map-idx))
           (tile-vec (gbc-read-region m :vram map-off 1))
           (raw-idx (if (plusp (length tile-vec))
                        (aref tile-vec 0)
                        (gbc-read-u8 m (+ map-bus-base map-idx))))
           (vram-size (gbc-region-size m :vram))
           (attr-vec (when (and (cpu-cgb-mode-p cpu) (>= vram-size #x4000))
                       (gbc-read-region m :vram (+ #x2000 map-off) 1)))
           (vram-bank (if (and attr-vec (plusp (length attr-vec)))
                          (ldb (byte 1 3) (aref attr-vec 0))
                          0))
           (unsigned-mode (logbitp 4 lcdc))
           (tile-addr (if unsigned-mode
                          (+ #x8000 (* raw-idx 16))
                          (if (< raw-idx 128)
                              (+ #x9000 (* raw-idx 16))
                              (+ #x8800 (* (- raw-idx 128) 16)))))
           (norm-idx (floor (- tile-addr #x8000) 16))
           (pixels (gbc-read-region m :vram (+ (* vram-bank #x2000) (- tile-addr #x8000)) 16))
           (tile (make-instance 'gbc-vram-tile
                                :bank vram-bank :index norm-idx
                                :address tile-addr :pixels pixels)))
      (when select
        ;; Align 8x8 BG tile reticle to screen space taking SCX/SCY offset into account
        (let ((rx (- px (logand map-x 7)))
              (ry (- py (logand map-y 7))))
          (setf (%studio-selected-tile-rect app) (list rx ry 8 8)))
        (%studio-select-object app tile))
      tile)))

(defun %studio-set-label (app id text)
  (let ((node (%studio-widget app id)))
    (when (and node (not (equal text (ui-label-text node))))
      (setf (ui-label-text node) text))))

(defun %studio-sync-oam-table (app)
  (let ((rev (%studio-state-revision app)))
    (unless (eql rev (%studio-synced-oam-rev app))
      (let* ((oam (%studio-oam app))
             (table (%studio-widget app :oam-table))
             (vis-count (count-if #'sprite-visible-p oam))
             (height (if (logbitp 2 (cpu-lcdc (%studio-cpu app))) 16 8)))
        (%studio-set-label app :oam-summary
                           (format nil "OAM Sprites: 40 total, ~D visible (8x~D mode)" vis-count height))
        (when table
          (setf (ui-rows table)
                (loop for sp in oam
                      for vis = (sprite-visible-p sp)
                      collect (list sp
                                    (format nil "~2D" (sprite-index sp))
                                    (format nil "~3D" (- (sprite-x sp) 8))
                                    (format nil "~3D" (- (sprite-y sp) 16))
                                    (format nil "$~2,'0X" (sprite-tile sp))
                                    (format nil "B~D" (sprite-vram-bank sp))
                                    (format nil "P~D" (sprite-palette-index sp))
                                    (%format-sprite-flags sp)
                                    (if vis "VIS" "OFF")))))
        (setf (%studio-synced-oam-rev app) rev)))))

(defun %studio-sync-breaks-tab (app)
  (let ((rev (%studio-state-revision app)))
    (unless (eql rev (%studio-synced-breaks-rev app))
      (let* ((m (studio-machine app))
             (bps (append (gbc-list-breakpoints m) (gbc-list-watchpoints m)))
             (table (%studio-widget app :breaks-table))
             (stop (gbc-last-stop m))
             (stop-chip (%studio-widget app :stop-event-chip)))
        (when table
          (setf (ui-rows table)
                (if bps
                    (loop for bp in bps
                          collect (list bp
                                        (format nil "#~D" (bp-id bp))
                                        (if (eq (bp-kind bp) :watch) "WP" "BP")
                                        (format nil "$~4,'0X" (bp-address bp))
                                        (if (>= (bp-bank bp) 0) (format nil "$~2,'0X" (bp-bank bp)) "ANY")
                                        (or (bp-symbol-name bp) "-")
                                        (if (bp-enabled-p bp) "ON" "OFF")))
                    (list (list m "-" "-" "-" "-" "No breakpoints" "-")))))
        (%studio-set-label app :stop-event-1
                           (format nil "Last Stop: ~A  PC=$~4,'0X  Addr=$~4,'0X  Bank=$~2,'0X"
                                   (stop-reason stop) (stop-pc stop)
                                   (stop-addr stop) (stop-bank stop)))
        (%studio-set-label app :stop-event-2
                           (format nil "BP ID: ~D   Val: $~2,'0X   Cycles Run: ~D   Slots: ~D"
                                   (stop-bp-id stop) (stop-value stop)
                                   (stop-cycles-run stop) (length (gbc-list-save-slots m))))
        (when stop-chip
          (setf (ui-object stop-chip) stop
                (ui-ptype stop-chip) 'gbc-stop-event
                (ui-label-text stop-chip) (nth-value 1 (present-object stop))))
        (setf (%studio-synced-breaks-rev app) rev)))))

(defun %studio-sync-symbols-table (app)
  (let* ((m (studio-machine app))
         (symtab (gbc-symbol-table m))
         (query (%studio-symbol-filter app))
         (key (list symtab query)))
    (unless (equal key (%studio-synced-syms-key app))
      (let ((table (%studio-widget app :symbol-table)))
        (when table
          (let ((syms (cond
                        ((and symtab (fboundp 'search-symbols))
                         (funcall 'search-symbols symtab query :limit 24))
                        ((and symtab (fboundp 'symbol-table-entries))
                         (let ((all (funcall 'symbol-table-entries symtab)))
                           (subseq all 0 (min 24 (length all)))))
                        (t nil))))
            (setf (ui-rows table)
                  (if syms
                      (loop for sym in syms
                            collect (list sym
                                          (sym-name sym)
                                          (if (>= (sym-bank sym) 0)
                                              (format nil "$~2,'0X" (sym-bank sym))
                                              "--")
                                          (format nil "$~4,'0X" (sym-address sym))))
                      (list (list m (cond ((null symtab) "(no symbols loaded — enter $ADDR to jump)")
                                        ((zerop (symbol-table-count symtab)) "(empty symbol table)")
                                        (t "(no matches — clear filter)"))
                                  "--"
                                  (format nil "$~4,'0X" (%studio-memory-base app))))))))
        (setf (%studio-synced-syms-key app) key)))))

(defun %studio-sync (app &key force)
  "Synchronize toolbar, CPU strips, and active inspector tab widgets with APP's machine."
  (let* ((m (studio-machine app))
         (cpu (%studio-cpu app))
         (running (and m (gbc-running-p m)))
         (rom (if (and m (plusp (length (gbc-rom-title m)))) (gbc-rom-title m) "NO-ROM"))
         (sc (studio-scale app)))
    (when (eq (studio-active-tab app) :link)
      (let ((tab (%studio-widget app :tab-link))) (when tab (ui-invalidate tab)))
      (let ((pair (%cable m)))
        (%studio-set-label app :link-plug
                           (if (and pair (not (cable-connected pair))) "Plug" "Unplug"))
        (%studio-set-label app :link-status
          (if pair
              (format nil "~A  ~DF  P1/P2 clocks: ~D / ~D bits"
                      (if (cable-connected pair) "Linked" "Unplugged")
                      (cable-elapsed pair) (%cable-bits (cable-a pair))
                      (%cable-bits (cable-b pair)))
              "Pair ROM boots two private copies."))))
    (%studio-set-label app :btn-run (if running "PAUSE" "RUN"))
    (let ((run-btn (%studio-widget app :btn-run)))
      (when run-btn
        (unless (eq (and running t) (ui-button-latched-p run-btn))
          (setf (ui-button-latched-p run-btn) (and running t)
                (ui-button-primary-p run-btn) (and running t)))))
    (%studio-set-label app :btn-scale (if (integerp sc) (format nil "~Dx" sc) "AUTO"))
    (%studio-set-label app :btn-mute (if (and m (gbc-audio-muted-p m)) "MUTE" "SFX"))
    (let* ((ff (or (%studio-fast-forward-rate app) 1))
           (ff-btn (%studio-widget app :btn-ff)))
      (%studio-set-label app :btn-ff (case ff (2 "2x") (4 "4x") (otherwise "1x")))
      (when (and ff-btn (not (eq (> ff 1) (ui-button-latched-p ff-btn))))
        (setf (ui-button-latched-p ff-btn) (> ff 1))))
    (let* ((mcp-srv (and (boundp '*gbc-mcp-server*) (symbol-value '*gbc-mcp-server*)))
           (mcp-live (and mcp-srv (fboundp 'mcp-server-running-p)
                          (funcall 'mcp-server-running-p mcp-srv)))
           (mcp-btn (%studio-widget app :btn-mcp)))
      (%studio-set-label app :btn-mcp (if mcp-live "MCP*" "MCP"))
      (when (and mcp-btn (not (eq (and mcp-live t) (ui-button-latched-p mcp-btn))))
        (setf (ui-button-latched-p mcp-btn) (and mcp-live t))))
    (%studio-set-label app :btn-mode
                       (case (studio-view-mode app)
                         (:play "PLAY")
                         (:blinkenlights "BLINK")
                         (otherwise "DEBUG")))
    (let* ((w (%studio-file-watcher app))
           (watch-on (and w (%chroma-fcall "WATCHER-ENABLED-P" w)))
           (watch-btn (%studio-widget app :btn-watch)))
      (%studio-set-label app :btn-watch (if watch-on "WATCH: ON" "WATCH"))
      (when (and watch-btn (not (eq (and watch-on t) (ui-button-latched-p watch-btn))))
        (setf (ui-button-latched-p watch-btn) (and watch-on t))))
    (let* ((deck (studio-deck app))
           (lab-btn (%studio-widget app :btn-deck-lab))
           (make-btn (%studio-widget app :btn-deck-make))
           (hack-btn (%studio-widget app :btn-deck-hack)))
      (when lab-btn
        (let ((on (eq deck :lab)))
          (unless (eq on (ui-button-latched-p lab-btn))
            (setf (ui-button-latched-p lab-btn) on
                  (ui-button-primary-p lab-btn) on))))
      (when make-btn
        (let ((on (eq deck :make)))
          (unless (eq on (ui-button-latched-p make-btn))
            (setf (ui-button-latched-p make-btn) on
                  (ui-button-primary-p make-btn) on))))
      (when hack-btn
        (let ((on (eq deck :hack)))
          (unless (eq on (ui-button-latched-p hack-btn))
            (setf (ui-button-latched-p hack-btn) on
                  (ui-button-primary-p hack-btn) on)))))
    (let ((msg (studio-status-message app)))
      (unless (and (equal rom (%studio-status-cache-rom app))
                   (eq (and running t) (%studio-status-cache-run app))
                   (equal msg (%studio-status-cache-msg app)))
        (let ((rom-or-run-changed
                (or (not (equal rom (%studio-status-cache-rom app)))
                    (not (eq (and running t) (%studio-status-cache-run app))))))
          (setf (%studio-status-cache-rom app) rom
                (%studio-status-cache-run app) (and running t)
                (%studio-status-cache-msg app) msg)
          (%studio-set-label app :toolbar-status
                             (format nil "[~A] ~A"
                                     (if running "RUN" "PAUSED") msg))
          (when rom-or-run-changed
            (let ((chip (%studio-widget app :selection-chip)))
              (when (and chip (eq (ui-object chip) m))
                (setf (ui-label-text chip) (nth-value 1 (present-object m)))
                (ui-invalidate chip)))))))
    (when (eq (studio-view-mode app) :debug)
      (%studio-set-label app :cpu-strip-1
                         (format nil "PC:$~4,'0X AF:$~4,'0X BC:$~4,'0X DE:$~4,'0X HL:$~4,'0X SP:$~4,'0X"
                                 (cpu-pc cpu) (cpu-af cpu) (cpu-bc cpu)
                                 (cpu-de cpu) (cpu-hl cpu) (cpu-sp cpu)))
      (%studio-set-label app :cpu-strip-2
                         (format nil "LY:~3,'0D ROM:~2,'0X WRAM:~D VRAM:~D [~A] FR:~D"
                                 (cpu-ly cpu) (cpu-rom-bank cpu) (cpu-wram-bank cpu)
                                 (cpu-vram-bank cpu) (%format-cpu-flags cpu)
                                 (cpu-frame-count cpu)))
      (let ((bs (%studio-widget app :budget-strip)))
        (when bs (ui-invalidate bs)))
      (let ((sb (%studio-widget app :selection-bar)))
        (when sb (ui-invalidate sb))))
    (let ((screen (%studio-widget app :screen)))
      (when screen (ui-invalidate screen)))
    (when (eq (studio-view-mode app) :blinkenlights)
      (let ((bl (%studio-widget app :blinken-view)))
        (when bl (ui-invalidate bl))))
    ;; Sync active LAB tab (or all tabs on :force t at startup)
    (when (or force (and (eq (studio-view-mode app) :debug) (eq (studio-deck app) :lab) (eq (studio-active-tab app) :cpu)))
      (let ((cv (%studio-widget app :cpu-view)))
        (when cv (ui-invalidate cv))))
    (when (or force (and (eq (studio-view-mode app) :debug) (eq (studio-deck app) :lab) (eq (studio-active-tab app) :vram)))
      (let ((ts (%studio-widget app :tileset))
            (pl (%studio-widget app :palettes)))
        (when ts (ui-invalidate ts))
        (when pl (ui-invalidate pl))))
    (when (or force (and (eq (studio-view-mode app) :debug) (eq (studio-deck app) :lab) (eq (studio-active-tab app) :oam)))
      (%studio-sync-oam-table app))
    (when (or force (and (eq (studio-view-mode app) :debug) (eq (studio-deck app) :lab) (eq (studio-active-tab app) :memory)))
      (%studio-sync-symbols-table app)
      (let ((hv (%studio-widget app :hex-view)))
        (when hv (ui-invalidate hv))))
    (when (or force (and (eq (studio-view-mode app) :debug) (eq (studio-deck app) :lab) (eq (studio-active-tab app) :breaks)))
      (%studio-sync-breaks-tab app))
    (when (or force (and (eq (studio-view-mode app) :debug) (eq (studio-deck app) :lab) (eq (studio-active-tab app) :search)))
      (let ((rv (%studio-widget app :ram-search-view)))
        (when rv (ui-invalidate rv))))
    (when (or force (and (eq (studio-view-mode app) :debug) (eq (studio-deck app) :lab) (eq (studio-active-tab app) :cdl)))
      (let ((cv (%studio-widget app :cdl-view)))
        (when cv (ui-invalidate cv))))
    (when (or force (and (eq (studio-view-mode app) :debug) (eq (studio-deck app) :lab) (eq (studio-active-tab app) :diff)))
      (let ((dv (%studio-widget app :state-diff-view)))
        (when dv (ui-invalidate dv))))
    ;; Sync active MAKE tab when MAKE deck is visible
    (when (and (eq (studio-view-mode app) :debug) (eq (studio-deck app) :make))
      (let ((mk-id (case (%studio-active-make-tab app)
                     (:cart :make-cart-view)
                     (:spr :make-spr-view)
                     (:pal :make-pal-view)
                     (:map :make-map-view)
                     (:sfx :make-sfx-view)
                     (:uge :make-uge-view)
                     (:data :make-data-view))))
        (when mk-id
          (let ((mv (%studio-widget app mk-id)))
            (when mv (ui-invalidate mv))))
        (case (%studio-active-make-tab app)
          (:spr (let ((cb (%studio-widget app :spr-commit-bar)))
                  (when cb (ui-invalidate cb))))
          (:pal (let ((cb (%studio-widget app :pal-commit-bar)))
                  (when cb (ui-invalidate cb)))))))
    ;; Sync active HACK tab when HACK deck is visible
    (when (and (eq (studio-view-mode app) :debug) (eq (studio-deck app) :hack))
      (let ((hk-id (case (%studio-active-hack-tab app)
                     (:code :hack-code-view)
                     (:lift :hack-lift-view)
                     (:patch :hack-patch-view)
                     (:diff :hack-diff-view))))
        (when hk-id
          (let ((hv (%studio-widget app hk-id)))
            (when hv (ui-invalidate hv)))))))
  app)

(defun gbc-studio-select-deck (app deck)
  "Switch the Always-Split IDE Deck right pane between :LAB (7 hardware debugger tabs),
:MAKE (6 CHROMA creation tabs), and :HACK (4 ROM-hacking, disassembly & embedded CHROMA editor tabs)."
  (unless (member deck '(:lab :make :hack))
    (error "Unknown CHROMA Studio deck: ~S (expected :LAB, :MAKE, or :HACK)" deck))
  (setf (studio-deck app) deck)
  (let ((tabs (%studio-widget app :inspector-tabs))
        (mtabs (%studio-widget app :maker-tabs))
        (htabs (%studio-widget app :hack-tabs))
        (rpane (%studio-widget app :right-pane)))
    (when (eq (studio-view-mode app) :debug)
      (when tabs (setf (ui-visible-p tabs) (eq deck :lab)))
      (when mtabs (setf (ui-visible-p mtabs) (eq deck :make)))
      (when htabs (setf (ui-visible-p htabs) (eq deck :hack)))
      (when rpane (ui-invalidate rpane :layout t))))
  (setf (studio-status-message app)
        (ecase deck
          (:lab  "LAB deck (CPU · VRAM · OAM · Memory · Breaks · RAM · CDL)")
          (:make "MAKE deck (SPR · PAL · MAP/UI · SFX · .UGE · DATA)")
          (:hack "HACK deck (CODE · LIFT · PATCH · DIFF)")))
  (%studio-sync app :force t)
  deck)

(defun gbc-studio-select-make-tab (app tab)
  "Select a MAKE deck tab (:SPR :PAL :MAP :SFX :UGE :DATA or index 0..5) and reveal the MAKE deck."
  (let* ((idx (etypecase tab
                (keyword (or (position tab *studio-make-tabs*)
                             (error "Unknown CHROMA Studio MAKE tab: ~S" tab)))
                (integer (if (<= 0 tab (1- (length *studio-make-tabs*)))
                             tab
                             (error "CHROMA Studio MAKE tab index out of range: ~D" tab)))))
         (kw (aref *studio-make-tabs* idx))
         (mtabs (%studio-widget app :maker-tabs)))
    (setf (%studio-active-make-tab app) kw)
    (unless (eq (studio-view-mode app) :debug)
      (gbc-studio-set-view-mode app :debug))
    (unless (eq (studio-deck app) :make)
      (gbc-studio-select-deck app :make))
    (when (and mtabs (/= idx (ui-selected-index mtabs)))
      (setf (ui-selected-index mtabs) idx))
    (%studio-sync app)
    kw))

(defun gbc-studio-open-sprite-in-spr (app &optional sprite-or-tile)
  "Pull SPRITE-OR-TILE (defaulting to selected LCD object) with real hardware palette into MAKE -> SPR."
  (let* ((target (or sprite-or-tile (studio-selected-object app)))
         (m (studio-machine app))
         (ed (%studio-widget app :make-spr-view)))
    (when (and target (or (typep target 'gbc-oam-sprite) (typep target 'gbc-vram-tile)))
      (when (and ed m)
        (%chroma-fcall "CHROMA-LOAD-SPRITE-INTO-EDITOR" ed m target))
      (gbc-studio-select-make-tab app :spr)
      (setf (studio-status-message app)
            (format nil "Loaded ~A into MAKE -> SPR (live VRAM hot-patch)"
                    (if (typep target 'gbc-oam-sprite)
                        (format nil "OAM #~D tile $~2,'0X" (sprite-index target) (sprite-tile target))
                        (format nil "VRAM B~D tile $~2,'0X" (tile-bank target) (tile-index target)))))
      (let ((cb (%studio-widget app :spr-commit-bar)))
        (when cb (ui-invalidate cb)))
      (%studio-sync app)
      t)))

(defun gbc-studio-open-palette-in-pal (app &optional palette)
  "Pull PALETTE (or the selected sprite's OBJ palette / BG pal 0) into MAKE -> PAL."
  (let* ((m (studio-machine app))
         (sel (or palette (studio-selected-object app)))
         (resolved
           (cond
             ((typep sel 'gbc-palette) sel)
             ((and (typep sel 'gbc-oam-sprite) m (gbc-open-p m))
              (multiple-value-bind (bg obj) (gbc-palettes m)
                (declare (ignore bg))
                (nth (min 7 (max 0 (sprite-palette-index sel))) obj)))
             ((and m (gbc-open-p m))
              (multiple-value-bind (bg obj) (gbc-palettes m)
                (declare (ignore obj))
                (first bg)))
             (t nil)))
         (ed (%studio-widget app :make-pal-view)))
    (when resolved
      (when (and ed m)
        (%chroma-fcall "CHROMA-LOAD-PALETTE-INTO-EDITOR" ed m resolved))
      (gbc-studio-select-make-tab app :pal)
      (setf (studio-status-message app)
            (format nil "Loaded ~A palette #~D into MAKE -> PAL (live hot-patch)"
                    (palette-kind resolved) (palette-index resolved)))
      (let ((cb (%studio-widget app :pal-commit-bar)))
        (when cb (ui-invalidate cb)))
      (%studio-sync app)
      t)))

(defun %studio-open-rename-bar (app)
  "Reveal the inline Rename Symbol bar in LAB -> CPU pre-populated with the symbol at PC."
  (let* ((bar (%studio-widget app :cpu-rename-bar))
         (inp (%studio-widget app :cpu-rename-input))
         (m (studio-machine app))
         (cpu (%studio-cpu app))
         (pc (if cpu (cpu-pc cpu) #x0100))
         (bank (if (and cpu (>= pc #x4000) (< pc #x8000)) (cpu-rom-bank cpu) 0))
         (existing (when (and m (gbc-symbol-table m) (fboundp 'resolve-address))
                     (multiple-value-bind (sym off)
                         (funcall 'resolve-address (gbc-symbol-table m) pc :bank bank)
                       (when (and sym (eql off 0)) (sym-name sym))))))
    (when bar
      (setf (ui-visible-p bar) t)
      (when inp
        (setf (ui-value inp) (or existing (format nil "fn_~4,'0X" pc)))
        (ui-focus (ui-app-root app) inp))
      (let ((tab (%studio-widget app :tab-cpu)))
        (when tab (ui-invalidate tab :layout t))))
    t))

(defun %studio-commit-rename-bar (app)
  "Apply the inline Rename Symbol bar input at current PC via CHROMA-RENAME-SYMBOL-LIVE."
  (let* ((bar (%studio-widget app :cpu-rename-bar))
         (inp (%studio-widget app :cpu-rename-input))
         (cpu (%studio-cpu app))
         (pc (if cpu (cpu-pc cpu) #x0100))
         (bank (if (and cpu (>= pc #x4000) (< pc #x8000)) (cpu-rom-bank cpu) 0))
         (raw (string-trim '(#\Space #\Tab #\Newline #\Return) (or (and inp (ui-value inp)) ""))))
    (when (plusp (length raw))
      (%chroma-fcall "CHROMA-RENAME-SYMBOL-LIVE" app pc raw :bank bank))
    (when bar
      (setf (ui-visible-p bar) nil)
      (let ((tab (%studio-widget app :tab-cpu)))
        (when tab (ui-invalidate tab :layout t))))
    (let ((screen (%studio-widget app :screen)))
      (when screen (ui-focus (ui-app-root app) screen)))
    (%studio-bump-revision app)
    (%studio-sync app :force t)
    t))

(defun %studio-add-pc-bookmark (app)
  "Bookmark the current PC (with bank and symbol label) via CHROMA-ADD-BOOKMARK and refresh the bookmark strip."
  (let* ((cpu (%studio-cpu app))
         (m (studio-machine app))
         (pc (if cpu (cpu-pc cpu) #x0100))
         (bank (if (and cpu (>= pc #x4000) (< pc #x8000)) (cpu-rom-bank cpu) 0))
         (sym-name (when (and m (gbc-symbol-table m) (fboundp 'resolve-address))
                     (multiple-value-bind (sym off)
                         (funcall 'resolve-address (gbc-symbol-table m) pc :bank bank)
                       (when (and sym (eql off 0)) (sym-name sym)))))
         (lbl (or sym-name (format nil "BM_$~4,'0X" pc))))
    (%chroma-fcall "CHROMA-ADD-BOOKMARK" app pc :bank bank :label lbl)
    (setf (studio-status-message app) (format nil "Bookmarked ~A ($~2,'0X:$~4,'0X)" lbl bank pc))
    (%studio-sync-bookmarks-strip app)
    (%studio-sync app)
    t))

(defun %studio-sync-bookmarks-strip (app)
  "Refresh the compact clickable Bookmarks strip in LAB -> CPU (hidden when empty, 0 B idle)."
  (let ((bar (%studio-widget app :cpu-bm-bar)))
    (when bar
      (let ((bms (%chroma-fcall "CHROMA-LIST-BOOKMARKS" app)))
        (if (null bms)
            (when (ui-visible-p bar)
              (setf (ui-visible-p bar) nil)
              (let ((tab (%studio-widget app :tab-cpu)))
                (when tab (ui-invalidate tab :layout t))))
            (let ((chips
                    (cons (make-instance 'ui-label :text "BM:" :shrink-p nil :min-w 24 :min-h 20)
                          (loop for bm in (subseq bms 0 (min 5 (length bms)))
                                collect (let ((addr (getf bm :address))
                                              (bank (or (getf bm :bank) -1))
                                              (lbl (or (getf bm :label) (format nil "$~4,'0X" (getf bm :address)))))
                                          (make-instance 'ui-button
                                                         :label (format nil "~A ($~4,'0X)" lbl addr)
                                                         :on-click (lambda ()
                                                                     (%studio-jump-memory app addr)
                                                                     (setf (studio-status-message app)
                                                                           (format nil "Bookmark ~A ($~2,'0X:$~4,'0X)"
                                                                                   lbl (max 0 bank) addr))
                                                                     (%studio-sync app))))))))
              (ui-rebuild-children bar chips)
              (setf (ui-visible-p bar) t)
              (let ((tab (%studio-widget app :tab-cpu)))
                (when tab (ui-invalidate tab :layout t)))))))))

(defun gbc-studio-save-session (app &key path)
  "Persist APP's symbols, patch ledger, DATA schemas, and bookmarks to a .chroma-session.sexp file."
  (let ((saved (%chroma-fcall "CHROMA-SAVE-STUDIO-SESSION" app :path path)))
    (when saved
      (setf (studio-status-message app)
            (format nil "Saved session: ~A" (file-namestring (pathname saved))))
      (%studio-sync app))
    saved))

(defun gbc-studio-load-session (app &key path (apply-patches-p t))
  "Restore APP's symbols, patch ledger, DATA schemas, and bookmarks from a .chroma-session.sexp file."
  (let ((res (%chroma-fcall "CHROMA-LOAD-STUDIO-SESSION" app :path path :apply-patches-p apply-patches-p)))
    (when (and (listp res) (getf res :loaded-p))
      (setf (studio-status-message app)
            (format nil "Restored session (~D sym, ~D patch, ~D bm)"
                    (or (getf res :symbols) 0)
                    (or (getf res :patches) 0)
                    (or (getf res :bookmarks) 0)))
      (%studio-sync-bookmarks-strip app)
      (%studio-bump-revision app)
      (%studio-sync app :force t))
    res))

(defun gbc-studio-select-hack-tab (app tab)
  "Select a HACK deck tab (:CODE :LIFT :PATCH :DIFF or index 0..3) and reveal the HACK deck."
  (let* ((idx (etypecase tab
                (keyword (or (position tab *studio-hack-tabs*)
                             (error "Unknown CHROMA Studio HACK tab: ~S" tab)))
                (integer (if (<= 0 tab (1- (length *studio-hack-tabs*)))
                             tab
                             (error "CHROMA Studio HACK tab index out of range: ~D" tab)))))
         (kw (aref *studio-hack-tabs* idx))
         (htabs (%studio-widget app :hack-tabs)))
    (setf (%studio-active-hack-tab app) kw)
    (unless (eq (studio-view-mode app) :debug)
      (gbc-studio-set-view-mode app :debug))
    (unless (eq (studio-deck app) :hack)
      (gbc-studio-select-deck app :hack))
    (when (and htabs (/= idx (ui-selected-index htabs)))
      (setf (ui-selected-index htabs) idx))
    (%studio-sync app)
    kw))

(defun gbc-studio-send-to-code (app text &key (name "*chroma*") pathname)
  "Switch APP to the HACK -> CODE embedded Workbench editor and load TEXT into its buffer."
  (gbc-studio-select-hack-tab app :code)
  (let ((cv (%studio-widget app :hack-code-view)))
    (when cv
      (%chroma-fcall "CODE-EDITOR-LOAD-TEXT" cv text :name name :pathname pathname)
      (let ((ev (%chroma-fcall "CODE-EDITOR-VIEW" cv)))
        (when ev (ui-focus (ui-app-root app) ev)))))
  (setf (studio-status-message app) (format nil "Loaded ~A into HACK -> CODE editor" name))
  (%studio-sync app)
  t)

(defun gbc-studio-set-view-mode (app mode)
  "Switch CHROMA Studio view mode between :DEBUG (Always-Split LAB/MAKE/HACK deck), :PLAY (expanded full-window LCD),
and :BLINKENLIGHTS (live play + mainframe CPU/memory front panel)."
  (unless (find mode *studio-view-modes*)
    (error "Unknown CHROMA Studio view mode: ~S (expected :DEBUG, :PLAY, or :BLINKENLIGHTS)" mode))
  (let* ((old (studio-view-mode app))
         (split (%studio-widget app :main-split))
         (deck-bar (%studio-widget app :deck-bar))
         (tabs (%studio-widget app :inspector-tabs))
         (mtabs (%studio-widget app :maker-tabs))
         (htabs (%studio-widget app :hack-tabs))
         (blink-panel (%studio-widget app :blinken-panel))
         (chip (%studio-widget app :selection-chip))
         (sel-bar (%studio-widget app :selection-bar))
         (strip1 (%studio-widget app :cpu-strip-1))
         (strip2 (%studio-widget app :cpu-strip-2))
         (budget (%studio-widget app :budget-strip))
         (screen (%studio-widget app :screen)))
    (unless (eq old :play)
      (setf (%studio-prev-non-play-mode app) old))
    (when (and (eq old :debug) (not (eq mode :debug)))
      (setf (%studio-saved-debug-scale app) (studio-scale app)))
    (setf (studio-view-mode app) mode)
    (case mode
      (:debug
       (setf (studio-scale app) (%studio-saved-debug-scale app))
       (when chip (setf (ui-visible-p chip) t))
       (when sel-bar (setf (ui-visible-p sel-bar) t))
       (when strip1 (setf (ui-visible-p strip1) t))
       (when strip2 (setf (ui-visible-p strip2) t))
       (when budget (setf (ui-visible-p budget) t))
       (when deck-bar (setf (ui-visible-p deck-bar) t))
       (when tabs (setf (ui-visible-p tabs) (eq (studio-deck app) :lab)))
       (when mtabs (setf (ui-visible-p mtabs) (eq (studio-deck app) :make)))
       (when htabs (setf (ui-visible-p htabs) (eq (studio-deck app) :hack)))
       (when blink-panel (setf (ui-visible-p blink-panel) nil))
       (when split
         (setf (split-collapsed-p split) nil)
         (ui-invalidate split :layout t))
       (setf (studio-status-message app) "Debug mode"))
      (:play
       ;; Maximize LCD cleanly to fit the whole window
       (setf (studio-scale app) nil)
       (when chip (setf (ui-visible-p chip) nil))
       (when sel-bar (setf (ui-visible-p sel-bar) nil))
       (when strip1 (setf (ui-visible-p strip1) nil))
       (when strip2 (setf (ui-visible-p strip2) nil))
       (when budget (setf (ui-visible-p budget) nil))
       (when deck-bar (setf (ui-visible-p deck-bar) nil))
       (when tabs (setf (ui-visible-p tabs) nil))
       (when mtabs (setf (ui-visible-p mtabs) nil))
       (when htabs (setf (ui-visible-p htabs) nil))
       (when blink-panel (setf (ui-visible-p blink-panel) nil))
       (when split
         (setf (split-collapsed-p split) t)
         (ui-invalidate split :layout t))
       (setf (studio-status-message app) "Play mode (F11 to exit)"))
      (:blinkenlights
       ;; Live play on the left + mainframe Blinkenlights panel on the right
       (setf (studio-scale app) nil)
       (when chip (setf (ui-visible-p chip) nil))
       (when sel-bar (setf (ui-visible-p sel-bar) nil))
       (when strip1 (setf (ui-visible-p strip1) nil))
       (when strip2 (setf (ui-visible-p strip2) nil))
       (when budget (setf (ui-visible-p budget) nil))
       (when deck-bar (setf (ui-visible-p deck-bar) nil))
       (when tabs (setf (ui-visible-p tabs) nil))
       (when mtabs (setf (ui-visible-p mtabs) nil))
       (when htabs (setf (ui-visible-p htabs) nil))
       (when blink-panel (setf (ui-visible-p blink-panel) t))
       (when split
         (setf (split-collapsed-p split) nil)
         (ui-invalidate split :layout t))
       (let ((bv (%studio-widget app :blinken-view)))
         (when bv
           (setf (%blinken-cached-rev bv) -1)
           (ui-invalidate bv)))
       (setf (studio-status-message app) "Blinkenlights mode")))
    (when (and screen (not (gbc-studio-picker-open-p app)))
      (ui-focus (ui-app-root app) screen))
    (%studio-sync app :force (eq mode :debug))
    mode))

(defun gbc-studio-cycle-view-mode (app)
  "Cycle CHROMA Studio view mode: :DEBUG -> :PLAY -> :BLINKENLIGHTS -> :DEBUG."
  (let* ((idx (or (position (studio-view-mode app) *studio-view-modes*) 0))
         (next (aref *studio-view-modes* (mod (1+ idx) (length *studio-view-modes*)))))
    (gbc-studio-set-view-mode app next)))

(defun gbc-studio-load-rom (app path &key sym-path)
  "Load a .gb/.gbc ROM from PATH into APP's machine, auto-loading adjacent symbols when available."
  (let* ((m (studio-machine app))
         (p (namestring (pathname path))))
    (setf (gbc-running-p m) nil)
    (gbc-load-rom m p)
    (ignore-errors (gbc-vram-prov-start m))
    (setf (studio-rom-path app) p)
    (setf *gbc-studio-recent-roms*
          (let ((dedup (cons p (remove p *gbc-studio-recent-roms* :test #'string=))))
            (subseq dedup 0 (min 16 (length dedup)))))
    (let ((resolved-sym (or sym-path (%safe-fcall 'auto-discover-symbol-file p))))
      (when (and resolved-sym (probe-file resolved-sym) (fboundp 'load-symbol-file))
        (setf (gbc-sym-path m) (namestring (pathname resolved-sym))
              (gbc-symbol-table m) (funcall 'load-symbol-file resolved-sym))))
    (setf (studio-status-message app)
          (format nil "Loaded ~A~@[ (+syms)~]"
                  (if (plusp (length (gbc-rom-title m))) (gbc-rom-title m) (pathname-name (pathname p)))
                  (and (gbc-symbol-table m) t))
          (%studio-selected-tile-rect app) nil)
    (when (and (studio-rewind-buffer app) (fboundp 'gbc-rewind-clear))
      (funcall 'gbc-rewind-clear (studio-rewind-buffer app)))
    (let ((w (%studio-file-watcher app)))
      (when w (%chroma-fcall "WATCHER-WATCH-PATH" w p)))
    ;; Auto-restore adjacent .chroma-session.sexp workspace if one exists
    (let ((spath (%chroma-fcall "CHROMA-SESSION-PATH-FOR-ROM" p
                                :rom-crc32 (gbc-rom-crc32 m)
                                :rom-title (gbc-rom-title m))))
      (when (and spath (probe-file spath))
        (ignore-errors (gbc-studio-load-session app :path spath))))
    (%studio-bump-revision app)
    (%studio-sync app :force t)
    app))

(defun %studio-toggle-watch (app)
  "Toggle live file-watcher auto-hot-reload for APP's loaded ROM/Lisp files."
  (let ((make-fn (%chroma-sym "MAKE-GBC-FILE-WATCHER"))
        (en-fn (%chroma-sym "WATCHER-ENABLED-P")))
    (cond
      ((and make-fn (fboundp make-fn) en-fn (fboundp en-fn))
       (let ((w (or (%studio-file-watcher app)
                    (setf (%studio-file-watcher app)
                          (funcall (fdefinition make-fn) :enabled-p nil)))))
         (let ((next (not (funcall (fdefinition en-fn) w))))
           (funcall (fdefinition `(setf ,en-fn)) next w)
           (when (and next (studio-rom-path app))
             (%chroma-fcall "WATCHER-WATCH-PATH" w (studio-rom-path app)))
           (setf (studio-status-message app)
                 (if next
                     (format nil "Watch ON~@[: ~A~]"
                             (and (studio-rom-path app) (file-namestring (pathname (studio-rom-path app)))))
                     "Watch OFF"))
           (%studio-sync app)
           next)))
      (t
       (setf (studio-status-message app) "File watcher requires generix/chroma")
       (%studio-sync app)
       nil))))

(defun %studio-export-cart (app)
  "Export active CHROMA program as primary .gbc ROM (+ .sym) and single-file .chroma.lisp cart."
  (let* ((prog-sym (%chroma-sym "*ACTIVE-CHROMA-PROGRAM*"))
         (prog (and prog-sym (boundp prog-sym) (symbol-value prog-sym)))
         (rom-fn (%chroma-sym "EXPORT-CHROMA-ROM-ARTIFACT"))
         (cart-fn (%chroma-sym "EXPORT-CHROMA-SINGLE-FILE-CART"))
         (name-fn (%chroma-sym "PROGRAM-NAME")))
    (cond
      ((and prog rom-fn (fboundp rom-fn) cart-fn (fboundp cart-fn))
       (handler-case
           (let* ((raw-name (if (and name-fn (fboundp name-fn))
                                (string-downcase (string (funcall (fdefinition name-fn) prog)))
                                "chroma-cart"))
                  (slug (substitute #\- #\Space raw-name))
                  (gbc-out (format nil "build/~A.gbc" slug))
                  (cart-out (format nil "build/~A.chroma.lisp" slug)))
             (ensure-directories-exist gbc-out)
             (funcall (fdefinition rom-fn) prog gbc-out)
             (funcall (fdefinition cart-fn) prog cart-out)
             (setf (studio-status-message app)
                   (format nil "Exported ~A + .chroma.lisp" gbc-out)))
         (error (c)
           (setf (studio-status-message app) (format nil "Export failed: ~A" c)))))
      (t
       (setf (studio-status-message app) "No active CHROMA program to export (OPEN -> CHROMA)")))
    (%studio-sync app)))

(defun %studio-rewind-step (app)
  "Step APP's machine back one snapshot in its rewind ring buffer."
  (let ((m (studio-machine app))
        (rb (studio-rewind-buffer app)))
    (cond
      ((and rb m (fboundp 'gbc-rewind-step-back)
            (funcall 'gbc-rewind-step-back rb m))
       (%studio-bump-revision app)
       (setf (studio-status-message app)
             (format nil "Rewound to frame ~D (~D left)"
                     (cpu-frame-count (%studio-cpu app))
                     (if (fboundp 'rewind-count) (funcall 'rewind-count rb) 0)))
       (%studio-sync app :force t)
       t)
      (t
       (setf (studio-status-message app) "Rewind buffer empty")
       (%studio-sync app)
       nil))))

(defun %studio-cycle-fast-forward (app)
  "Cycle fast-forward emulation rate across 1x -> 2x -> 4x."
  (let* ((cur (or (%studio-fast-forward-rate app) 1))
         (next (case cur (1 2) (2 4) (otherwise 1))))
    (setf (%studio-fast-forward-rate app) next
          (studio-status-message app) (if (> next 1) (format nil "Fast-Forward ~Dx" next) "Speed 1x"))
    (%studio-sync app)
    next))

(defun %studio-open-visual-editors ()
  "Open CHROMA Asset Editors if GENERIX.CHROMA is loaded."
  (let* ((pkg (find-package :generix.chroma))
         (fn (and pkg (find-symbol "OPEN-CHROMA-VISUAL-STUDIO" pkg))))
    (when (and fn (fboundp fn))
      (funcall fn))))

(defun gbc-studio-reload-rom (app &key restore-slot)
  "Reload the active ROM on APP's machine (or reset cleanly if no file path is attached)."
  (let ((m (studio-machine app)))
    (cond
      ((gbc-rom-path m)
       (gbc-reload-rom m :restore-slot restore-slot)
       (setf (studio-status-message app)
             (format nil "Reloaded ~A~@[ (slot ~A)~]" (gbc-rom-title m) restore-slot)))
      (t
       (gbc-reset m)
       (setf (studio-status-message app) "No ROM path — reset machine")))
    (when (and (studio-rewind-buffer app) (fboundp 'gbc-rewind-clear))
      (funcall 'gbc-rewind-clear (studio-rewind-buffer app)))
    (%studio-bump-revision app)
    (%studio-sync app :force t)
    app))

(defun gbc-studio-toggle-run (app)
  "Toggle running/paused execution state on APP's machine. Returns the new RUNNING-P."
  (let* ((m (studio-machine app))
         (next (not (gbc-running-p m))))
    (setf (gbc-running-p m) next
          (%studio-last-tick-time app) nil
          (studio-status-message app) (if next "Running" "Paused"))
    (if next
        (ignore-errors (gbc-audio-start m))
        (ignore-errors (gbc-audio-stop m)))
    (%studio-sync app)
    next))

(defun gbc-studio-step-frame (app)
  "Advance APP's machine by one video frame and refresh the Studio UI. Returns GBC-STOP-EVENT."
  (let ((m (studio-machine app)))
    (setf (gbc-running-p m) nil)
    (let ((ev (gbc-step-frame m)))
      (%studio-bump-revision app)
      (setf (studio-status-message app)
            (if (member (stop-reason ev) '(:breakpoint :watchpoint-read :watchpoint-write :error))
                (format nil "Stopped (~A) at $~4,'0X" (stop-reason ev) (stop-pc ev))
                (format nil "Frame ~D (PC=$~4,'0X)" (cpu-frame-count (%studio-cpu app)) (stop-pc ev))))
      (%studio-sync app)
      ev)))

(defun gbc-studio-step-instruction (app)
  "Advance APP's machine by one SM83 instruction and refresh the Studio UI. Returns GBC-STOP-EVENT."
  (let ((m (studio-machine app)))
    (setf (gbc-running-p m) nil)
    (let ((ev (gbc-step-instruction m)))
      (%studio-bump-revision app)
      (setf (studio-status-message app)
            (format nil "Step (~A) PC=$~4,'0X" (stop-reason ev) (stop-pc ev)))
      (%studio-sync app)
      ev)))

(defun gbc-studio-reset (app &key quick)
  "Reset APP's GBC machine and refresh all Studio views."
  (let ((m (studio-machine app)))
    (setf (gbc-running-p m) nil)
    (gbc-reset m :quick quick)
    (setf (%studio-selected-tile-rect app) nil
          (studio-status-message app) (if quick "Quick reset" "Reset"))
    (when (and (studio-rewind-buffer app) (fboundp 'gbc-rewind-clear))
      (funcall 'gbc-rewind-clear (studio-rewind-buffer app)))
    (%studio-bump-revision app)
    (%studio-sync app :force t)
    app))

(defun gbc-studio-select-tab (app tab)
  "Select a LAB inspector TAB on APP by keyword (including :LINK) or index 0..8."
  (let* ((idx (etypecase tab
                (keyword (or (position tab *studio-tabs*)
                             (error "Unknown CHROMA Studio tab: ~S" tab)))
                (integer (if (<= 0 tab (1- (length *studio-tabs*)))
                             tab
                             (error "CHROMA Studio tab index out of range: ~D" tab)))))
         (kw (aref *studio-tabs* idx))
         (tabs (%studio-widget app :inspector-tabs)))
    (setf (studio-active-tab app) kw)
    (when (and tabs (/= idx (ui-selected-index tabs)))
      (let ((prev (%studio-tabs-syncing-p app)))
        (unwind-protect
             (progn
               (setf (%studio-tabs-syncing-p app) t)
               (setf (ui-selected-index tabs) idx))
          (setf (%studio-tabs-syncing-p app) prev))))
    (%studio-sync app)
    kw))

(defmethod (setf studio-scale) :after (value (app gbc-studio-app))
  (declare (ignore value))
  (let ((screen (%studio-widget app :screen)))
    (when screen (ui-invalidate screen))))

(defun %studio-cycle-scale (app)
  (let* ((cur (studio-scale app))
         (next (case cur (1 2) (2 3) (3 4) (4 nil) (otherwise 1))))
    (setf (studio-scale app) next
          (studio-status-message app)
          (if next (format nil "Scale ~Dx" next) "Scale Auto"))
    (%studio-sync app)))

(defun %studio-save-slot (app slot-index)
  (let* ((name (format nil "slot-~D" slot-index))
         (slot (gbc-save-state (studio-machine app) name)))
    (setf (studio-status-message app)
          (format nil "Saved ~A (frame ~D)" (slot-name slot) (slot-frame-count slot)))
    (%studio-bump-revision app)
    (%studio-sync app)
    slot))

(defun %studio-load-slot (app slot-index)
  (let ((name (format nil "slot-~D" slot-index)))
    (handler-case
        (let ((slot (gbc-load-state (studio-machine app) name)))
          (setf (studio-status-message app)
                (format nil "Loaded ~A (frame ~D)" (slot-name slot) (slot-frame-count slot)))
          (%studio-bump-revision app)
          (%studio-sync app :force t)
          slot)
      (error (c)
        (setf (studio-status-message app) (format nil "Load ~A failed: ~A" name c))
        (%studio-sync app)
        nil))))

(defun %studio-toggle-bp-at-addr (app addr)
  (let* ((m (studio-machine app))
         (a (logand addr #xFFFF))
         (existing (find a (gbc-list-breakpoints m) :key #'bp-address)))
    (cond
      (existing
       (gbc-remove-breakpoint m (bp-id existing))
       (setf (studio-status-message app) (format nil "Removed BP #~D at $~4,'0X" (bp-id existing) a)))
      (t
       (let ((bp (gbc-add-breakpoint m a)))
         (setf (studio-status-message app) (format nil "Added BP #~D at $~4,'0X" (bp-id bp) a))
         (%studio-select-object app bp))))
    (%studio-bump-revision app)
    (%studio-sync app)))

(defun %studio-toggle-bp-at-pc (app)
  (%studio-toggle-bp-at-addr app (cpu-pc (%studio-cpu app))))

(defun %studio-add-watch-at-mem (app)
  (let* ((m (studio-machine app))
         (addr (%studio-memory-base app))
         (wp (gbc-add-watchpoint m addr :length 1 :flags '(:write))))
    (setf (studio-status-message app) (format nil "Added WP #~D at $~4,'0X" (bp-id wp) addr))
    (%studio-select-object app wp)
    (%studio-bump-revision app)
    (%studio-sync app)
    wp))

(defun %studio-clear-all-breaks (app)
  (let ((m (studio-machine app)))
    (gbc-clear-breakpoints m)
    (gbc-clear-watchpoints m)
    (setf (studio-status-message app) "Cleared all breakpoints & watchpoints")
    (%studio-bump-revision app)
    (%studio-sync app)))

(defun %studio-jump-memory (app addr)
  (let ((a (logand (max 0 (min #xFF00 addr)) #xFFF0)))
    (setf (%studio-memory-base app) a
          (studio-status-message app) (format nil "Memory view @ $~4,'0X" a))
    (let ((hv (%studio-widget app :hex-view)))
      (when hv (ui-invalidate hv)))
    (%studio-sync app)))

(defun %studio-apply-symbol-filter (app query)
  (let ((q (or query "")))
    (setf (%studio-symbol-filter app) q)
    (let ((parsed (%parse-hex-address q)))
      (when parsed
        (%studio-jump-memory app parsed)))
    (%studio-sync-symbols-table app)))

(defun %studio-send-to-agent (app)
  (cond
    ((fboundp 'present-gbc-state-to-agent)
     (handler-case
         (progn
           (funcall 'present-gbc-state-to-agent app)
           (setf (studio-status-message app) "Presented GBC state to Agent"))
       (error (c)
         (setf (studio-status-message app) (format nil "Agent error: ~A" c)))))
    (t
     (setf (studio-status-message app) "Agentic GBC bridge not loaded")))
  (%studio-sync app))

(defun %studio-cycle-tileset-palette (app)
  (let ((ts (%studio-widget app :tileset)))
    (when ts
      (let* ((cur (position (tileset-palette-mode ts) *studio-palette-modes*))
             (next (aref *studio-palette-modes*
                         (mod (1+ (or cur 0)) (length *studio-palette-modes*)))))
        (setf (tileset-palette-mode ts) next)
        (%studio-set-label app :btn-vram-pal (format nil "PAL: ~A" (string-upcase (symbol-name next))))
        (ui-invalidate ts)))))

;;; ---------------------------------------------------------------------------
;;; 10B. Inline ROM File Picker & Cartridge Header Inspector
;;; ---------------------------------------------------------------------------

(defparameter *rom-file-extensions* '("gbc" "gb" "sgb" "cgb")
  "Case-insensitive file extensions treated as Game Boy / Game Boy Color ROMs.")

(defun %rom-extension-p (path)
  (let ((ext (pathname-type (pathname path))))
    (and (stringp ext)
         (member ext *rom-file-extensions* :test #'string-equal)
         t)))

(defun %uge-extension-p (path)
  (let ((ext (pathname-type (pathname path))))
    (and (stringp ext) (string-equal ext "uge"))))

(defun %expand-picker-path (raw)
  "Expand leading ~/ against USER-HOMEDIR-PATHNAME."
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) (or raw ""))))
    (cond
      ((zerop (length s)) (user-homedir-pathname))
      ((and (>= (length s) 2) (string= (subseq s 0 2) "~/"))
       (merge-pathnames (subseq s 2) (user-homedir-pathname)))
      ((string= s "~") (user-homedir-pathname))
      (t (pathname s)))))

(defun %resolve-existing-dir (path)
  (handler-case
      (let ((p (%expand-picker-path (if (pathnamep path) (namestring path) path))))
        (or (uiop:directory-exists-p p)
            (let ((parent (make-pathname :name nil :type nil :defaults p)))
              (uiop:directory-exists-p parent))))
    (error () nil)))

(defun %default-picker-directory (app)
  "Choose the initial directory for APP's ROM picker."
  (or (and (studio-rom-path app) (%resolve-existing-dir (studio-rom-path app)))
      (and (%studio-picker-directory app) (%resolve-existing-dir (%studio-picker-directory app)))
      (loop for (nil . dir) in *gbc-studio-rom-directories*
            for resolved = (%resolve-existing-dir dir)
            when resolved return resolved)
      (uiop:getcwd)
      (user-homedir-pathname)))

(defun %format-human-bytes (n)
  (cond
    ((not (integerp n)) "-")
    ((>= n (* 1024 1024)) (format nil "~,1F MiB" (/ n 1048576.0)))
    ((>= n 1024) (format nil "~D KiB" (round n 1024)))
    (t (format nil "~D B" n))))

(defun %mbc-cart-type-name (code)
  (case code
    (#x00 "ROM ONLY")
    ((#x01 #x02 #x03) "MBC1")
    ((#x05 #x06) "MBC2")
    ((#x0F #x10 #x11 #x12 #x13) "MBC3")
    ((#x19 #x1A #x1B #x1C #x1D #x1E) "MBC5")
    (#x20 "MBC6")
    (#x22 "MBC7")
    (#xFC "CAMERA")
    (#xFD "TAMA5")
    (#xFE "HuC3")
    (#xFF "HuC1")
    (otherwise (format nil "TYPE $~2,'0X" code))))

(defun gbc-read-rom-header-summary (path)
  "Read the standard Game Boy cartridge header ($0104..$014F) from PATH.
Returns a plist (:TITLE :CGB-MODE :MBC :ROM-KIB :RAM-KIB :HEADER-OK-P :FILE-BYTES) or NIL."
  (handler-case
      (with-open-file (in path :direction :input :element-type '(unsigned-byte 8))
        (let* ((fsize (file-length in))
               (buf (make-array #x150 :element-type '(unsigned-byte 8) :initial-element 0))
               (n (read-sequence buf in)))
          (when (>= n #x14F)
            (let* ((cgb-byte (aref buf #x143))
                   (title-end (if (logbitp 7 cgb-byte) #x143 #x144))
                   (title (with-output-to-string (out)
                            (loop for i from #x134 below title-end
                                  for b = (aref buf i)
                                  until (zerop b)
                                  when (<= 32 b 126)
                                    do (write-char (code-char b) out))))
                   (cart-type (aref buf #x147))
                   (rom-code (aref buf #x148))
                   (ram-code (aref buf #x149))
                   (rom-kib (if (<= 0 rom-code 8) (ash 32 rom-code) (round fsize 1024)))
                   (ram-kib (case ram-code (0 0) (1 2) (2 8) (3 32) (4 128) (5 64) (otherwise 0)))
                   (csum 0))
              (loop for i from #x134 to #x14C
                    do (setf csum (logand (- csum (aref buf i) 1) #xFF)))
              (list :title (if (plusp (length title)) title (pathname-name (pathname path)))
                    :cgb-mode (cond ((= cgb-byte #xC0) :cgb-only)
                                    ((= cgb-byte #x80) :cgb-compat)
                                    (t :dmg))
                    :mbc (%mbc-cart-type-name cart-type)
                    :rom-kib rom-kib
                    :ram-kib ram-kib
                    :header-ok-p (= csum (aref buf #x14D))
                    :file-bytes fsize)))))
    (error () nil)))

(defun %chroma-builtin-program-entries ()
  "Return picker entries for built-in CHROMA programs when GENERIX.CHROMA is loaded."
  (let ((pkg (find-package :generix.chroma)))
    (when pkg
      (let ((compile-fn (find-symbol "CHROMA-COMPILE-AND-LOAD" pkg))
            (candidates '(("CHROMA-QUEST"       "CHROMA Quest (Layer 3 Two-Room Adventure)")
                          ("CHROMA-SLIME-ARENA" "Slime Arena (CHROMA Layer 2 GOAL Mini-Game)")
                          ("CHROMA-DEMO"        "CHROMA Demo (Layer 1 CGB Demo)"))))
        (when (and compile-fn (fboundp compile-fn))
          (loop for (sym-name desc) in candidates
                for sym = (find-symbol sym-name pkg)
                when sym
                  collect (list :kind :chroma
                                :symbol sym
                                :name desc
                                :type "CHROMA"
                                :size "LIVE"
                                :sym-note "AUTO")))))))

(defun %picker-file-size (path)
  "Return file size in bytes using stat(2) without opening the file."
  (handler-case (sb-posix:stat-size (sb-posix:stat (sb-ext:native-namestring path)))
    (error ()
      (handler-case
          (with-open-file (in path :element-type '(unsigned-byte 8))
            (file-length in))
        (error () nil)))))

(defun %picker-filter-entries (entries filter &key match-path-p)
  "Filter cached picker entry plists in memory without re-scanning the filesystem."
  (let ((q (string-trim '(#\Space #\Tab) (or filter ""))))
    (if (zerop (length q))
        entries
        (loop for e in entries
              for kind = (getf e :kind)
              for name = (or (getf e :name) "")
              when (or (and (eq kind :dir) (string= name "../"))
                       (search q (if (eq kind :dir) (string-right-trim "/" name) name) :test #'char-equal)
                       (and match-path-p (getf e :path)
                            (search q (namestring (getf e :path)) :test #'char-equal)))
                collect e))))

(defun %picker-scan-directory (dir &key filter show-all-p)
  "Scan DIR safely and return picker entry plists sorted (parent, dirs, matching files)."
  (let* ((resolved (or (%resolve-existing-dir dir) (user-homedir-pathname)))
         (q (string-trim '(#\Space #\Tab) (or filter "")))
         (parent (uiop:pathname-parent-directory-pathname resolved))
         (entries nil))
    (flet ((match-p (name)
             (or (zerop (length q))
                 (not (null (search q name :test #'char-equal))))))
      ;; Parent directory entry
      (unless (equal resolved parent)
        (push (list :kind :dir :path parent :name "../" :type "DIR" :size "" :sym-note "") entries))
      ;; Subdirectories
      (let ((subdirs (handler-case (uiop:subdirectories resolved) (error () nil))))
        (setf subdirs
              (sort (copy-list subdirs) #'string-lessp
                    :key (lambda (d) (or (car (last (pathname-directory d))) ""))))
        (dolist (d subdirs)
          (let ((name (car (last (pathname-directory d)))))
            (when (and name (not (and (plusp (length name)) (char= (char name 0) #\.)))
                       (match-p name))
              (push (list :kind :dir :path d :name (concatenate 'string name "/")
                          :type "DIR" :size "" :sym-note "")
                    entries)))))
      ;; Files
      (let ((files (handler-case (uiop:directory-files resolved) (error () nil))))
        (setf files (sort (copy-list files) #'string-lessp :key #'file-namestring))
        (dolist (f files)
          (let ((fname (file-namestring f)))
            (when (and fname (not (and (plusp (length fname)) (char= (char fname 0) #\.)))
                       (or show-all-p (%rom-extension-p f) (%uge-extension-p f))
                       (match-p fname))
              (let* ((fsize (%picker-file-size f))
                     (uge-p (%uge-extension-p f))
                     (ext (string-upcase (or (pathname-type f) "FILE")))
                     (sym (and (%rom-extension-p f)
                               (%safe-fcall 'auto-discover-symbol-file (namestring f)))))
                (push (list :kind (if uge-p :uge :file)
                            :path f
                            :name fname
                            :type ext
                            :file-bytes (or fsize 0)
                            :size (if (eql fsize 0) "0 B (EMPTY)" (%format-human-bytes fsize))
                            :sym-note (cond
                                        (uge-p "SONG")
                                        ((eql fsize 0) "STUB")
                                        ((and sym (probe-file sym)) "+sym")
                                        (t "-")))
                      entries)))))))
    (nreverse entries)))

(defun %picker-recent-entries (&key filter)
  (let ((q (string-trim '(#\Space #\Tab) (or filter ""))))
    (loop for p in *gbc-studio-recent-roms*
          for pn = (pathname p)
          for fname = (file-namestring pn)
          when (and (probe-file pn)
                    (or (zerop (length q))
                        (search q fname :test #'char-equal)
                        (search q p :test #'char-equal)))
            collect (let ((fsize (%picker-file-size pn))
                          (sym (%safe-fcall 'auto-discover-symbol-file p)))
                      (list :kind :file
                            :path pn
                            :name fname
                            :type (string-upcase (or (pathname-type pn) "ROM"))
                            :size (%format-human-bytes fsize)
                            :sym-note (if (and sym (probe-file sym)) "+sym" "-"))))))

(defun %studio-picker-update-status (app &optional custom-message)
  (let ((sel (%studio-picker-selected app)))
    (%studio-set-label
     app :picker-status
     (cond
       (custom-message custom-message)
       ((null sel)
        (format nil "~D item~:P in ~A  (click folder to enter; double-click ROM or press LOAD)"
                (length (gbc-studio-picker-entries app))
                (case (%studio-picker-mode app)
                  (:recent "Recent ROMs")
                  (:chroma "Built-in CHROMA Programs")
                  (otherwise (namestring (or (%studio-picker-directory app) (user-homedir-pathname)))))))
       ((eq (getf sel :kind) :chroma)
        (format nil "CHROMA Program: ~A  — click LOAD (or click row again) to compile & run live"
                (getf sel :name)))
       ((eq (getf sel :kind) :uge)
        (format nil "Thor Tracker Song (.uge): ~A  — click LOAD (or click row again) to audition live in SameBoy"
                (namestring (getf sel :path))))
       ((eq (getf sel :kind) :file)
        (let* ((p (namestring (getf sel :path)))
               (fbytes (getf sel :file-bytes))
               (hdr (gbc-read-rom-header-summary p)))
          (cond
            ((eql fbytes 0)
             (format nil "EMPTY 0 B PLACEHOLDER (shedded by rom-autoshed) — ~A  [try HOMEBREW or CHROMA]" p))
            (hdr
             (format nil "~A  [~A | ~A | ~D KiB~@[ | RAM ~D KiB~]~:[ | BAD HDR~;~]]  — ~A"
                     (getf hdr :title)
                     (string-upcase (symbol-name (getf hdr :cgb-mode)))
                     (getf hdr :mbc)
                     (getf hdr :rom-kib)
                     (when (plusp (getf hdr :ram-kib)) (getf hdr :ram-kib))
                     (getf hdr :header-ok-p)
                     p))
            (t (format nil "File: ~A" p)))))
       (t (format nil "Directory: ~A" (namestring (getf sel :path))))))))

(defun %studio-picker-refresh (app &key (rescan-p t))
  "Rebuild picker table rows and path bar for APP. When RESCAN-P is NIL and the
directory/mode cache key matches, filters the cached scan in memory without I/O."
  (let* ((mode (%studio-picker-mode app))
         (dir (or (%studio-picker-directory app) (%default-picker-directory app)))
         (filter (%studio-picker-filter app))
         (show-all (%studio-picker-show-all-p app))
         (cache-key (list mode (and dir (namestring dir)) show-all))
         (raw-entries
           (if (and (not rescan-p) (equal cache-key (%studio-picker-scan-cache-key app)))
               (%studio-picker-scan-cache app)
               (let ((scanned (case mode
                                (:recent (%picker-recent-entries :filter ""))
                                (:chroma (%chroma-builtin-program-entries))
                                (otherwise (%picker-scan-directory dir :filter "" :show-all-p show-all)))))
                 (setf (%studio-picker-scan-cache-key app) cache-key
                       (%studio-picker-scan-cache app) scanned)
                 scanned)))
         (entries (case mode
                    (:chroma raw-entries)
                    (:recent (%picker-filter-entries raw-entries filter :match-path-p t))
                    (otherwise (%picker-filter-entries raw-entries filter))))
         (table (%studio-widget app :picker-table))
         (dir-input (%studio-widget app :picker-dir-input))
         (all-btn (%studio-widget app :btn-picker-all)))
    (setf (%studio-picker-directory app) dir
          (gbc-studio-picker-entries app) entries
          (%studio-picker-last-clicked app) nil)
    (when (and dir-input (eq mode :files))
      (setf (ui-value dir-input) (namestring dir)))
    (when all-btn
      (%studio-set-label app :btn-picker-all
                         (if (%studio-picker-show-all-p app) "FILTER: ALL" "FILTER: ROMS")))
    (when table
      (setf (ui-rows table)
            (if entries
                (loop for e in entries
                      collect (list e
                                    (getf e :name)
                                    (getf e :type)
                                    (getf e :size)
                                    (getf e :sym-note)))
                (list (list nil
                            (case mode
                              (:recent "(no recent ROMs yet)")
                              (:chroma "(load :generix/chroma to compile built-in programs)")
                              (otherwise "(no .gb/.gbc ROMs in this folder)"))
                            "-" "-" "-")))))
    (%studio-picker-update-status app)
    entries))

(defun gbc-studio-picker-navigate (app dir)
  "Navigate APP's ROM picker to directory DIR (or load directly if DIR is an existing ROM file)."
  (let ((expanded (%expand-picker-path (if (pathnamep dir) (namestring dir) dir))))
    (cond
      ((and (probe-file expanded) (not (uiop:directory-exists-p expanded)))
       ;; User typed a direct file path in the path input
       (handler-case
           (progn
             (gbc-studio-load-rom app expanded)
             (gbc-studio-close-rom-picker app)
             t)
         (error (c)
           (%studio-picker-update-status app (format nil "Load failed: ~A" c))
           nil)))
      ((uiop:directory-exists-p expanded)
       (setf (%studio-picker-mode app) :files
             (%studio-picker-directory app) (truename (uiop:ensure-directory-pathname expanded))
             (%studio-picker-selected app) nil)
       (%studio-picker-refresh app)
       t)
      (t
       (%studio-picker-update-status app (format nil "Path not found: ~A" expanded))
       nil))))

(defun %studio-picker-activate-entry (app entry)
  "Execute ENTRY: enter directory, load ROM file, or compile & load CHROMA program."
  (when entry
    (case (getf entry :kind)
      (:dir
       (gbc-studio-picker-navigate app (getf entry :path)))
      (:file
       (handler-case
           (progn
             (gbc-studio-load-rom app (getf entry :path))
             (gbc-studio-close-rom-picker app)
             t)
         (error (c)
           (%studio-picker-update-status app (format nil "Load failed: ~A" c))
           nil)))
      (:uge
       (let ((fn (%chroma-sym "AUDITION-UGE-IN-STUDIO")))
         (if (and fn (fboundp fn))
             (handler-case
                 (let ((p (namestring (getf entry :path))))
                   (funcall (fdefinition fn) p :machine (studio-machine app))
                   (setf (studio-rom-path app) nil
                         (studio-status-message app)
                         (format nil "Auditioning .uge: ~A" (file-namestring (pathname p))))
                   (%studio-bump-revision app)
                   (%studio-sync app :force t)
                   (gbc-studio-close-rom-picker app)
                   t)
               (error (c)
                 (%studio-picker-update-status app (format nil ".uge audition failed: ~A" c))
                 nil))
             (progn
               (%studio-picker-update-status app ".uge audition requires generix/chroma")
               nil))))
      (:chroma
       (let* ((pkg (find-package :generix.chroma))
              (fn (and pkg (find-symbol "CHROMA-COMPILE-AND-LOAD" pkg)))
              (sym (getf entry :symbol)))
         (if (and fn (fboundp fn) sym)
             (handler-case
                 (progn
                   (funcall fn sym :machine (studio-machine app))
                   (setf (studio-rom-path app) nil
                         (studio-status-message app) (format nil "Compiled ~A" (symbol-name sym)))
                   (%studio-bump-revision app)
                   (%studio-sync app :force t)
                   (gbc-studio-close-rom-picker app)
                   t)
               (error (c)
                 (%studio-picker-update-status app (format nil "CHROMA compile failed: ~A" c))
                 nil))
             (progn
               (%studio-picker-update-status app "CHROMA compiler is not loaded")
               nil)))))))

(defun gbc-studio-picker-select (app entry-or-path &key activate)
  "Select ENTRY-OR-PATH in APP's ROM picker. When ACTIVATE is true (or clicking an
already-selected ROM row, or clicking any directory), loads or enters it."
  (let ((entry (cond
                 ((and (consp entry-or-path) (keywordp (car entry-or-path))) entry-or-path)
                 ((or (pathnamep entry-or-path) (stringp entry-or-path))
                  (let ((target (namestring (pathname entry-or-path))))
                    (or (find target (gbc-studio-picker-entries app)
                              :key (lambda (e) (and (getf e :path) (namestring (getf e :path))))
                              :test #'string=)
                        (list :kind (if (uiop:directory-exists-p target) :dir :file)
                              :path (pathname target)
                              :name (file-namestring (pathname target))))))
                 (t nil))))
    (when entry
      (let* ((is-dir (eq (getf entry :kind) :dir))
             (same-as-last (and (not is-dir) (equal entry (%studio-picker-last-clicked app)))))
        (setf (%studio-picker-selected app) entry
              (%studio-picker-last-clicked app) entry)
        (let ((tbl (%studio-widget app :picker-table)))
          (when tbl (setf (ui-value tbl) entry)))
        (when (and (eq (getf entry :kind) :file) (%studio-widget app :picker-dir-input))
          (setf (ui-value (%studio-widget app :picker-dir-input))
                (namestring (getf entry :path))))
        (cond
          ((or is-dir activate same-as-last)
           (%studio-picker-activate-entry app entry))
          (t
           (%studio-picker-update-status app)
           entry))))))

(defun gbc-studio-open-rom-picker (app &key directory (mode :files))
  "Open APP's inline Motif ROM File Picker (pausing emulation cleanly while browsing)."
  (let ((m (studio-machine app))
        (split (%studio-widget app :main-split))
        (panel (%studio-widget app :rom-picker-panel))
        (open-btn (%studio-widget app :btn-open))
        (filter-in (%studio-widget app :picker-filter-input)))
    (when (and m (gbc-running-p m))
      (setf (gbc-running-p m) nil)
      (ignore-errors (gbc-audio-stop m)))
    (setf (gbc-studio-picker-open-p app) t
          (%studio-picker-mode app) mode
          (%studio-picker-selected app) nil
          (%studio-picker-last-clicked app) nil)
    (when directory
      (let ((resolved (%resolve-existing-dir directory)))
        (when resolved
          (setf (%studio-picker-directory app) resolved))))
    (unless (%studio-picker-directory app)
      (setf (%studio-picker-directory app) (%default-picker-directory app)))
    (when split (setf (ui-visible-p split) nil))
    (when panel (setf (ui-visible-p panel) t))
    (when open-btn
      (%studio-set-label app :btn-open "CLOSE")
      (setf (ui-button-latched-p open-btn) t))
    (%studio-picker-refresh app)
    (when filter-in
      (ui-focus (ui-app-root app) filter-in))
    (%studio-sync app)
    app))

(defun gbc-studio-close-rom-picker (app)
  "Close APP's inline ROM File Picker and return to the LCD + Inspector split view."
  (let ((split (%studio-widget app :main-split))
        (panel (%studio-widget app :rom-picker-panel))
        (open-btn (%studio-widget app :btn-open))
        (screen (%studio-widget app :screen)))
    (setf (gbc-studio-picker-open-p app) nil
          (%studio-picker-last-clicked app) nil)
    (when panel (setf (ui-visible-p panel) nil))
    (when split (setf (ui-visible-p split) t))
    (when open-btn
      (%studio-set-label app :btn-open "OPEN")
      (setf (ui-button-latched-p open-btn) nil))
    (when screen
      (ui-focus (ui-app-root app) screen))
    (%studio-sync app)
    app))

;;; ---------------------------------------------------------------------------
;;; 11. Zero-Allocation Frame Tick & Session Poller
;;; ---------------------------------------------------------------------------

(defun %studio-tick-running (app m ticks)
  "Advance due frames on a running studio using a drift-free 59.7275 Hz fixed accumulator
(only called when GBC-RUNNING-P is true; 0 B when paused)."
  (let* ((now (or ticks (get-internal-real-time)))
         (next-due (%studio-last-tick-time app))
         (steps 0))
    (cond
      (ticks
       (when (or (null next-due) (/= now next-due))
         (setf (%studio-last-tick-time app) now
               steps 1)))
      ((null next-due)
       (setf (%studio-last-tick-time app) (+ now +gbc-frame-interval-ticks+)
             steps 1))
      ((>= now next-due)
       (let ((behind (- now next-due)))
         (if (> behind (* +gbc-frame-interval-ticks+ 3))
             ;; Snap cleanly after a long pause/drag without spiral-of-death
             (setf (%studio-last-tick-time app) (+ now +gbc-frame-interval-ticks+)
                   steps 1)
             (loop while (and (>= now next-due) (< steps 2)) do
               (incf next-due +gbc-frame-interval-ticks+)
               (incf steps)
               finally (setf (%studio-last-tick-time app) next-due))))))
    (when (plusp steps)
      (let ((stopped nil)
            (rewinding nil)
            (pad-ff nil)
            (rb (studio-rewind-buffer app)))
        ;; Poll optional Linux evdev gamepad (0 B allocation when absent/disabled)
        (when (and (fboundp 'gbc-gamepad-poll-mask) *gbc-gamepad-enabled-p*)
          (multiple-value-bind (pad-mask extra-mask) (gbc-gamepad-poll-mask)
            (let ((prev-pad (%studio-pad-key-mask app)))
              (when (/= pad-mask prev-pad)
                (setf (%studio-pad-key-mask app) pad-mask)
                (setf (gbc-key-mask m) (logior (%studio-kbd-key-mask app) pad-mask))))
            (when (logbitp 0 extra-mask)
              (setf rewinding t))
            (when (logbitp 1 extra-mask)
              (setf pad-ff t))))
        (let* ((ff (max (or (%studio-fast-forward-rate app) 1) (if pad-ff 2 1)))
               (run-steps (min 4 (* steps ff))))
          (if (and rewinding rb (fboundp 'gbc-rewind-step-back))
              (funcall 'gbc-rewind-step-back rb m)
              (dotimes (i run-steps)
                (let ((ev (gbc-step-frame m)))
                  (when (member (stop-reason ev) '(:breakpoint :watchpoint-read :watchpoint-write :error))
                    (setf (gbc-running-p m) nil
                          (studio-status-message app)
                          (format nil "Hit ~A at $~4,'0X" (stop-reason ev) (stop-pc ev))
                          stopped t)
                    (ignore-errors (gbc-audio-stop m))
                    (return))
                  (when (and rb (fboundp 'gbc-rewind-push))
                    (funcall 'gbc-rewind-push rb m))))))
        (%studio-bump-revision app)
        (%studio-sync app :force stopped)))))

(defun gbc-studio-tick (&optional ticks)
  "Advance any running CHROMA Studio instances. Allocates 0 bytes when all studios are paused/idle."
  (declare (optimize (speed 3) (safety 1)))
  (let ((studios *gbc-studios*))
    (when studios
      (dolist (app studios)
        (let ((m (studio-machine app)))
          (when (and m (gbc-open-p m))
            (when (gbc-running-p m)
              (%studio-tick-running app m ticks))
            (let ((w (%studio-file-watcher app)))
              (when w
                (let ((ev (%chroma-fcall "WATCHER-POLL" w m)))
                  (when ev
                    (setf (studio-status-message app)
                          (format nil "Auto-reloaded ~A"
                                  (file-namestring (pathname (getf ev :reloaded-path)))))
                    (%studio-bump-revision app)
                    (%studio-sync app :force t))))))))))
  nil)

(defun %poll-gbc-studios (session)
  (declare (ignore session) (optimize (speed 3) (safety 1)))
  (when *gbc-studios*
    (gbc-studio-tick nil))
  nil)

(defun %gbc-studio-running-any-p (session)
  (declare (ignore session) (optimize (speed 3) (safety 1)))
  (let ((studios *gbc-studios*))
    (when studios
      (dolist (app studios nil)
        (let ((m (studio-machine app)))
          (when (and m (gbc-running-p m) (gbc-open-p m))
            (return t)))))))

(let ((register (find-symbol "REGISTER-SESSION-POLLER" :generix.session)))
  (when (and register (fboundp register))
    (funcall register :gbc-studio '%poll-gbc-studios)))

(let ((register-hr (find-symbol "REGISTER-SESSION-HIGH-RATE-HOOK" :generix.session)))
  (when (and register-hr (fboundp register-hr))
    (funcall register-hr :gbc-studio '%gbc-studio-running-any-p)))

;;; ---------------------------------------------------------------------------
;;; 12. GBC-STUDIO-APP Construction, Key Dispatch & Lifecycle
;;; ---------------------------------------------------------------------------

(defmethod initialize-instance :after ((app gbc-studio-app) &key sym-path)
  (unless (studio-machine app)
    (setf (studio-machine app) (make-gbc-machine :backend :auto)
          (%studio-owns-machine-p app) t))
  (when (and (null (studio-rewind-buffer app)) (fboundp 'make-gbc-rewind-buffer))
    (setf (studio-rewind-buffer app) (funcall 'make-gbc-rewind-buffer :capacity 180 :interval-frames 4)))
  (when (null (studio-patch-ledger app))
    (let ((led (%chroma-fcall "MAKE-CHROMA-PATCH-LEDGER"
                              :rom-name (or (and (studio-machine app) (gbc-rom-title (studio-machine app))) ""))))
      (when led (setf (studio-patch-ledger app) led))))
  (let ((m (studio-machine app))
        (ledger (studio-patch-ledger app)))
    (setf (studio-selected-object app) m)
    (labels ((reg (node) (%studio-register-widget app node))
             (btn (id label thunk &rest initargs)
               (reg (apply #'make-instance 'ui-button :id id :label label
                           :on-click thunk initargs)))
             (vsep () (make-instance 'ui-gbc-vsep))
             (lbl (id text &rest initargs)
               (reg (apply #'make-instance 'ui-label :id id :text text
                           :shrink-p t :min-w 48 :min-h 24 initargs)))
             (strip (id text)
               (reg (make-instance 'ui-badge :id id :text text :surface :sunken-well
                                   :font :mono-small :color-role :well :min-w 120 :min-h 18)))
             (row (children &key (gap 4) (padding 0) (weight 0))
               (make-instance 'ui-hstack :gap gap :padding padding :weight weight :children children)))
      (let* (;; Top Toolbar — Option A Compact Single Grouped Bar (preserves all widget IDs!)
             (toolbar
               (row (list (btn :btn-open "OPEN"
                               (lambda ()
                                 (if (gbc-studio-picker-open-p app)
                                     (gbc-studio-close-rom-picker app)
                                     (gbc-studio-open-rom-picker app))))
                          (vsep)
                          (btn :btn-run "RUN" (lambda () (gbc-studio-toggle-run app)))
                          (btn :btn-frame "+1F" (lambda () (gbc-studio-step-frame app)))
                          (btn :btn-step "STEP" (lambda () (gbc-studio-step-instruction app)))
                          (btn :btn-reset "RST" (lambda () (gbc-studio-reset app)))
                          (btn :btn-reload "REL" (lambda () (gbc-studio-reload-rom app)))
                          (btn :btn-rewind "REW" (lambda () (%studio-rewind-step app)))
                          (btn :btn-ff "1x" (lambda () (%studio-cycle-fast-forward app)))
                          (vsep)
                          (btn :btn-mode "MODE: DEBUG" (lambda () (gbc-studio-cycle-view-mode app)))
                          (btn :btn-scale "3x" (lambda () (%studio-cycle-scale app)))
                          (btn :btn-mute "SFX"
                               (lambda ()
                                 (let* ((m (studio-machine app))
                                        (next (not (gbc-audio-muted-p m))))
                                   (setf (gbc-audio-muted-p m) next
                                         (studio-status-message app) (if next "Audio muted" "Audio unmuted"))
                                   (%studio-sync app))))
                          (vsep)
                          (btn :btn-save0 "S0" (lambda () (%studio-save-slot app 0)))
                          (btn :btn-load0 "L0" (lambda () (%studio-load-slot app 0)))
                          (btn :btn-editors "MAKE"
                               (lambda ()
                                 (unless (eq (studio-view-mode app) :debug)
                                   (gbc-studio-set-view-mode app :debug))
                                 (gbc-studio-select-deck
                                  app (if (eq (studio-deck app) :make) :lab :make))))
                          (btn :btn-watch "WATCH" (lambda () (%studio-toggle-watch app)))
                          (btn :btn-save-session "SAVE" (lambda () (gbc-studio-save-session app)))
                          (btn :btn-export "EXPORT" (lambda () (%studio-export-cart app)))
                          (btn :btn-mcp "MCP"
                               (lambda ()
                                 (let* ((srv (and (boundp '*gbc-mcp-server*) (symbol-value '*gbc-mcp-server*)))
                                        (live (and srv (fboundp 'mcp-server-running-p)
                                                   (funcall 'mcp-server-running-p srv))))
                                   (cond
                                     ((and live (fboundp 'stop-gbc-mcp-server))
                                      (funcall 'stop-gbc-mcp-server srv)
                                      (setf (studio-status-message app) "MCP server stopped"))
                                     ((fboundp 'start-gbc-mcp-server)
                                      (setf (studio-status-message app)
                                            (handler-case
                                                (let ((started (funcall 'start-gbc-mcp-server :machine (studio-machine app))))
                                                  (format nil "MCP live: ~A" (mcp-server-socket-path started)))
                                              (error (e) (format nil "MCP start failed: ~A" e)))))
                                     (t
                                      (setf (studio-status-message app) "MCP server not loaded")))
                                   (%studio-sync app))))
                          (btn :btn-agent "AGENT" (lambda () (%studio-send-to-agent app)))
                          (lbl :toolbar-status "Ready" :weight 1))
                    :gap 3 :padding 2))
             ;; Left Pane: LCD + Selection Chip + Contextual Action Strip + Quick CPU Strip + Budget
             (screen (reg (make-instance 'ui-gbc-screen :id :screen :app app :object m :ptype 'gbc-machine)))
             (sel-chip
               (reg (make-instance 'ui-presentation-chip
                                   :id :selection-chip
                                   :object m :ptype 'gbc-machine
                                   :label (nth-value 1 (present-object m))
                                   :action (lambda (node)
                                             (let ((obj (ui-object node)))
                                               (when (and obj (find-command 'inspect-anything))
                                                 (ignore-errors (invoke-command 'inspect-anything obj))))))))
             (sel-bar
               (let ((cls (%chroma-sym "UI-CHROMA-SELECTION-BAR")))
                 (when (and cls (find-class cls nil))
                   (reg (make-instance cls :id :selection-bar :app app :machine m)))))
             (cpu-strip-1 (strip :cpu-strip-1 ""))
             (cpu-strip-2 (strip :cpu-strip-2 ""))
             (budget-strip
               (let ((cls (%chroma-sym "UI-CHROMA-BUDGET-STRIP")))
                 (when (and cls (find-class cls nil))
                   (reg (make-instance cls :id :budget-strip :app app :machine m)))))
             (left-pane
               (reg (make-instance 'ui-vstack :id :left-pane :min-w 200 :padding 4 :gap 3
                                   :children (remove nil (list screen sel-chip sel-bar cpu-strip-1 cpu-strip-2 budget-strip)))))
             ;; Tab 1: :cpu (with inline Rename Symbol bar & Bookmarks jump bar — hidden when unused)
             (cpu-rename-input
               (reg (make-instance 'ui-text-input :id :cpu-rename-input :value "" :weight 1
                                   :action (lambda (fld)
                                             (declare (ignore fld))
                                             (%studio-commit-rename-bar app)))))
             (cpu-rename-bar
               (reg (make-instance 'ui-hstack :id :cpu-rename-bar :visible-p nil :gap 4 :padding 0 :weight 0
                                   :children (list (make-instance 'ui-label :text "Name @PC:")
                                                   cpu-rename-input
                                                   (btn :btn-cpu-rename-ok "APPLY"
                                                        (lambda () (%studio-commit-rename-bar app))
                                                        :primary t)
                                                   (btn :btn-cpu-rename-cancel "X"
                                                        (lambda ()
                                                          (let ((b (%studio-widget app :cpu-rename-bar)))
                                                            (when b (setf (ui-visible-p b) nil)))
                                                          (let ((tab (%studio-widget app :tab-cpu)))
                                                            (when tab (ui-invalidate tab :layout t)))))))))
             (cpu-bm-bar
               (reg (make-instance 'ui-hstack :id :cpu-bm-bar :visible-p nil :gap 4 :padding 0 :weight 0
                                   :children nil)))
             (tab-cpu
               (reg (make-instance 'ui-vstack :id :tab-cpu :padding 6 :gap 5
                                   :children
                                   (list (row (list (make-instance 'ui-label :text "SM83 CPU & Disassembly" :weight 1)
                                                    (btn :btn-cpu-bp "+/- BP @PC"
                                                         (lambda () (%studio-toggle-bp-at-pc app)))
                                                    (btn :btn-cpu-rename "RENAME"
                                                         (lambda () (%studio-open-rename-bar app)))
                                                    (btn :btn-cpu-bm "+BM"
                                                         (lambda () (%studio-add-pc-bookmark app))))
                                              :gap 4)
                                         cpu-rename-bar
                                         cpu-bm-bar
                                         (reg (make-instance 'ui-gbc-cpu-view :id :cpu-view :app app))))))
             ;; Tab 2: :vram
             (tab-vram
               (reg (make-instance 'ui-vstack :id :tab-vram :padding 6 :gap 5
                                   :children
                                   (list (row (list (lbl :vram-hdr "VRAM Bank 0 | Bank 1 (256x192)" :weight 1)
                                                    (btn :btn-vram-pal "PAL: AUTO"
                                                         (lambda () (%studio-cycle-tileset-palette app))))
                                              :gap 6)
                                         (reg (make-instance 'ui-gbc-tileset :id :tileset :app app))
                                         (make-instance 'ui-divider)
                                         (reg (make-instance 'ui-gbc-palettes :id :palettes :app app))
                                         (lbl :vram-detail "Click a tile or palette to inspect")))))
             ;; Tab 3: :oam
             (oam-table
               (reg (make-instance 'ui-table
                                   :id :oam-table
                                   :headers '("#" "X" "Y" "Tile" "Bank" "Pal" "Flags" "Status")
                                   :action (lambda (tbl)
                                             (let ((sp (ui-value tbl)))
                                               (when (typep sp 'gbc-oam-sprite)
                                                 (setf (%studio-selected-tile-rect app) nil)
                                                 (%studio-select-object app sp)))))))
             (tab-oam
               (reg (make-instance 'ui-vstack :id :tab-oam :padding 6 :gap 5
                                   :children
                                   (list (lbl :oam-summary "OAM Sprites (40)")
                                         (reg (make-instance 'ui-scroll-view :id :oam-scroll
                                                             :shrink-p t :weight 1 :min-w 80 :min-h 60
                                                             :children (list oam-table)))))))
             ;; Tab 4: :memory
             (sym-input
               (reg (make-instance 'ui-text-input
                                   :id :symbol-filter :value "" :weight 1
                                   :action (lambda (fld)
                                             (%studio-apply-symbol-filter app (ui-value fld))))))
             (sym-table
               (reg (make-instance 'ui-table
                                   :id :symbol-table
                                   :headers '("Symbol" "Bank" "Addr")
                                   :action (lambda (tbl)
                                             (let ((obj (ui-value tbl)))
                                               (when (typep obj 'gbc-symbol)
                                                 (%studio-select-object app obj)
                                                 (%studio-jump-memory app (sym-address obj))))))))
             (sym-scroll
               (reg (make-instance 'ui-scroll-view :id :sym-scroll
                                   :shrink-p t :weight 0 :min-w 80 :min-h 104
                                   :children (list sym-table))))
             (hex-view (reg (make-instance 'ui-gbc-hex-view :id :hex-view :app app)))
             (tab-memory
               (reg (make-instance 'ui-vstack :id :tab-memory :padding 6 :gap 5
                                   :children
                                   (list (row (list (btn :btn-mem-rom0 "ROM0" (lambda () (%studio-jump-memory app #x0000)))
                                                    (btn :btn-mem-romx "ROMX" (lambda () (%studio-jump-memory app #x4000)))
                                                    (btn :btn-mem-vram "VRAM" (lambda () (%studio-jump-memory app #x8000)))
                                                    (btn :btn-mem-wram "WRAM" (lambda () (%studio-jump-memory app #xC000)))
                                                    (btn :btn-mem-oam  "OAM"  (lambda () (%studio-jump-memory app #xFE00)))
                                                    (btn :btn-mem-io   "IO/HRAM" (lambda () (%studio-jump-memory app #xFF00)))
                                                    (btn :btn-mem-prev "-100" (lambda () (%studio-jump-memory app (- (%studio-memory-base app) #x100))))
                                                    (btn :btn-mem-next "+100" (lambda () (%studio-jump-memory app (+ (%studio-memory-base app) #x100)))))
                                              :gap 4)
                                         (row (list (make-instance 'ui-label :text "Filter/$Addr:")
                                                    sym-input
                                                    (btn :btn-sym-find "FIND"
                                                         (lambda () (%studio-apply-symbol-filter app (ui-value sym-input)))))
                                              :gap 4)
                                         sym-scroll
                                         hex-view))))
             ;; Tab 5: :breaks
             (breaks-table
               (reg (make-instance 'ui-table
                                   :id :breaks-table
                                   :headers '("ID" "Kind" "Addr" "Bank" "Symbol" "State")
                                   :action (lambda (tbl)
                                             (let ((bp (ui-value tbl)))
                                               (when (typep bp 'gbc-breakpoint)
                                                 (%studio-select-object app bp)))))))
             (slot-buttons
               (loop for i from 0 below 4
                     append (let ((idx i))
                              (list (btn (list :save-slot idx) (format nil "S~D" idx)
                                         (lambda () (%studio-save-slot app idx)))
                                    (btn (list :load-slot idx) (format nil "L~D" idx)
                                         (lambda () (%studio-load-slot app idx)))))))
             (stop-chip
               (reg (make-instance 'ui-presentation-chip
                                   :id :stop-event-chip
                                   :object (gbc-last-stop m) :ptype 'gbc-stop-event
                                   :label (nth-value 1 (present-object (gbc-last-stop m)))
                                   :action (lambda (node)
                                             (let ((obj (ui-object node)))
                                               (when (and obj (find-command 'inspect-anything))
                                                 (ignore-errors (invoke-command 'inspect-anything obj))))))))
             (tab-breaks
               (reg (make-instance 'ui-vstack :id :tab-breaks :padding 6 :gap 5
                                   :children
                                   (list (row (cons (make-instance 'ui-label :text "Slots:") slot-buttons) :gap 4)
                                         (row (list (btn :btn-add-bp "+BP @PC" (lambda () (%studio-toggle-bp-at-pc app)))
                                                    (btn :btn-add-wp "+WP @MEM" (lambda () (%studio-add-watch-at-mem app)))
                                                    (btn :btn-clr-bp "CLEAR ALL" (lambda () (%studio-clear-all-breaks app))))
                                              :gap 4)
                                         (reg (make-instance 'ui-scroll-view :id :breaks-scroll
                                                             :shrink-p t :weight 1 :min-w 80 :min-h 60
                                                             :children (list breaks-table)))
                                         (make-instance 'ui-divider)
                                         (strip :stop-event-1 "")
                                         (strip :stop-event-2 "")
                                         stop-chip))))
             ;; Tab 6: :search (RAM Search/Watch & PPU Layer Toggles)
             (tab-search
               (reg (make-instance 'ui-vstack :id :tab-search :padding 6 :gap 5
                                   :children
                                   (list (if (find-class 'ui-gbc-ram-search-view nil)
                                             (reg (make-instance 'ui-gbc-ram-search-view
                                                                 :id :ram-search-view :app app))
                                             (make-instance 'ui-label :text "Power Debugger not loaded"))))))
             ;; Tab 7: :cdl (Stage-1/2 Code/Data Logger & Lifter Workbench)
             (tab-cdl
               (reg (make-instance 'ui-vstack :id :tab-cdl :padding 6 :gap 5
                                   :children
                                   (list (if (find-class 'ui-gbc-cdl-view nil)
                                             (reg (make-instance 'ui-gbc-cdl-view
                                                                 :id :cdl-view :app app))
                                             (make-instance 'ui-label :text "CDL Lifter not loaded"))))))
             ;; Tab 8: :diff (Live WRAM/VRAM/OAM State Snapshot Diff — Wave 8)
             (tab-diff
               (let ((cls (%chroma-sym "UI-CHROMA-STATE-DIFF-VIEW")))
                 (reg (make-instance 'ui-vstack :id :tab-diff :padding 6 :gap 5
                                     :children
                                     (list (if (and cls (find-class cls nil))
                                               (reg (make-instance cls :id :state-diff-view :app app :machine m))
                                               (make-instance 'ui-label :text "State Diff requires generix/chroma")))))))
             ;; Right Pane Header: Grouped Always-Split IDE Deck Switcher ([LAB] [MAKE] [HACK])
             (deck-bar
               (reg (make-instance 'ui-hstack
                                   :id :deck-bar :gap 4 :padding 4 :weight 0
                                   :children
                                   (list (btn :btn-deck-lab "LAB"
                                              (lambda () (gbc-studio-select-deck app :lab))
                                              :primary t)
                                         (btn :btn-deck-make "MAKE"
                                              (lambda () (gbc-studio-select-deck app :make)))
                                         (btn :btn-deck-hack "HACK (CODE · LIFT · PATCH · DIFF)"
                                              (lambda () (gbc-studio-select-deck app :hack)))
                                         (make-instance 'ui-label :text "" :weight 1)))))
             ;; Right Pane A: 7-Tab LAB Inspector (visible in :debug + :lab deck)
             (tab-link
               (labels ((act (thunk)
                          (handler-case
                              (progn (funcall thunk)
                                     (%studio-bump-revision app)
                                     (%studio-sync app :force t))
                            (error (err) (%studio-set-label app :link-status (princ-to-string err)))))
                        (advance (n a b)
                          (act (lambda () (%step-cable (%require-cable m) n a b))))
                        (pad (side)
                          (flet ((tap (name mask)
                                   (btn (intern (format nil "LINK-~A-~A" side (string-upcase name)) :keyword) name
                                        (lambda ()
                                          (advance 3 (if (eq side :a) mask 0)
                                                     (if (eq side :b) mask 0))
                                          (advance 2 0 0)))))
                            (row (list (make-instance 'ui-label :text (if (eq side :a) "P1" "P2"))
                                       (tap "L" 2) (tap "R" 1) (tap "U" 4) (tap "D" 8)
                                       (tap "A" 16) (tap "B" 32) (tap "Sel" 64) (tap "Start" 128))
                                 :gap 2)))
                        (lcd (side)
                          (make-instance 'ui-link-lcd :machine m :side side
                                         :min-w 160 :min-h 144 :weight 1)))
                 (reg (make-instance 'ui-vstack :id :tab-link :gap 4 :padding 4
                        :children
                        (list
                         (row (list (btn :link-pair "Pair ROM" (lambda () (act (lambda () (%start-cable m)))))
                                    (btn :link-1 "+1F" (lambda () (advance 1 0 0)))
                                    (btn :link-15 "+15F" (lambda () (advance 15 0 0)))
                                    (btn :link-60 "+60F" (lambda () (advance 60 0 0)))
                                    (btn :link-plug "Unplug"
                                         (lambda ()
                                           (act (lambda ()
                                                  (let ((pair (%require-cable m)))
                                                    (setf (cable-connected pair)
                                                          (not (cable-connected pair))))))))
                                    (btn :link-close "Close" (lambda () (act (lambda () (%close-cable m))))))
                              :gap 2)
                         (lbl :link-status "Pair ROM boots two private copies.")
                         (row (list (lcd :a) (lcd :b)) :weight 1)
                         (pad :a) (pad :b))))))
             (tabs
               (reg (make-instance 'ui-tab-view
                                   :id :inspector-tabs :min-w 360 :weight 1
                                   :visible-p (eq (studio-deck app) :lab)
                                   :titles *studio-tab-titles*
                                   :selected-index (or (position (studio-active-tab app) *studio-tabs*) 0)
                                   :on-change (lambda (n old value)
                                                (declare (ignore n old))
                                                (when (and (not (%studio-tabs-syncing-p app))
                                                           (<= 0 value (1- (length *studio-tabs*))))
                                                  (let ((tab (aref *studio-tabs* value)))
                                                    (unless (eq tab (studio-active-tab app))
                                                      (setf (studio-active-tab app) tab)
                                                      (%studio-sync app)))))
                                   :children (list tab-cpu tab-vram tab-oam tab-memory tab-breaks tab-search tab-cdl tab-diff tab-link))))
             ;; Right Pane A2: 6-Tab MAKE Creation Deck (visible in :debug + :make deck)
             (make-tabs
               (labels ((chroma-tab (tab-id class-name widget-id fallback-text &key (pass-app t) commit-bar-id)
                          (let* ((sym (%chroma-sym class-name))
                                 (child (if (and sym (find-class sym nil))
                                            (reg (if pass-app
                                                     (make-instance sym :id widget-id :app app :machine m)
                                                     (make-instance sym :id widget-id :machine m)))
                                            (make-instance 'ui-label :text fallback-text)))
                                 (cbar-cls (and commit-bar-id (%chroma-sym "UI-CHROMA-COMMIT-BAR")))
                                 (cbar (when (and cbar-cls (find-class cbar-cls nil)
                                                  sym (find-class sym nil))
                                         (reg (make-instance cbar-cls
                                                             :id commit-bar-id
                                                             :app app :machine m
                                                             :editor child :ledger ledger)))))
                            (reg (make-instance 'ui-vstack :id tab-id :padding 6 :gap 5
                                                :children (remove nil (list child cbar)))))))
                 (reg (make-instance 'ui-tab-view
                                     :id :maker-tabs :min-w 360 :weight 1
                                     :visible-p (eq (studio-deck app) :make)
                                     :titles *studio-make-tab-titles*
                                     :selected-index (or (position (%studio-active-make-tab app) *studio-make-tabs*) 0)
                                     :on-change (lambda (n old value)
                                                  (declare (ignore n old))
                                                  (when (<= 0 value (1- (length *studio-make-tabs*)))
                                                    (setf (%studio-active-make-tab app)
                                                          (aref *studio-make-tabs* value))
                                                    (%studio-sync app)))
                                     :children
                                     (list (chroma-tab :tab-make-cart "UI-CHROMA-CART-WORKSPACE" :make-cart-view
                                                       "CART Workspace & Bank Map requires generix/chroma")
                                           (chroma-tab :tab-make-spr "UI-CHROMA-METASPRITE-EDITOR" :make-spr-view
                                                       "SPR Metasprite Editor requires generix/chroma"
                                                       :commit-bar-id :spr-commit-bar)
                                           (chroma-tab :tab-make-pal "UI-CHROMA-PALETTE-EDITOR" :make-pal-view
                                                       "PAL Palette Editor requires generix/chroma"
                                                       :pass-app nil :commit-bar-id :pal-commit-bar)
                                           (chroma-tab :tab-make-map "UI-CHROMA-LAYOUT-EDITOR" :make-map-view
                                                       "MAP/UI Layout Editor requires generix/chroma")
                                           (chroma-tab :tab-make-sfx "UI-CHROMA-SFX-LAB" :make-sfx-view
                                                       "4-Ch SFX Lab requires generix/chroma")
                                           (chroma-tab :tab-make-uge "UI-CHROMA-UGE-DECK" :make-uge-view
                                                       "External .uge Deck requires generix/chroma")
                                           (chroma-tab :tab-make-data "UI-CHROMA-DATA-INSPECTOR" :make-data-view
                                                       "Live Data-Table Inspector requires generix/chroma"))))))
             ;; Right Pane A3: 4-Tab HACK Disassembly, ROM-Hacking & Embedded CHROMA Editor Deck
             (hack-tabs
               (labels ((hack-tab (tab-id class-name widget-id fallback-text &key pass-ledger)
                          (let* ((sym (%chroma-sym class-name))
                                 (child (if (and sym (find-class sym nil))
                                            (reg (if (and pass-ledger ledger)
                                                     (make-instance sym :id widget-id :app app :machine m :ledger ledger)
                                                     (make-instance sym :id widget-id :app app :machine m)))
                                            (make-instance 'ui-label :text fallback-text))))
                            (reg (make-instance 'ui-vstack :id tab-id :padding 6 :gap 5
                                                :children (list child))))))
                 (reg (make-instance 'ui-tab-view
                                     :id :hack-tabs :min-w 360 :weight 1
                                     :visible-p (eq (studio-deck app) :hack)
                                     :titles *studio-hack-tab-titles*
                                     :selected-index (or (position (%studio-active-hack-tab app) *studio-hack-tabs*) 0)
                                     :on-change (lambda (n old value)
                                                  (declare (ignore n old))
                                                  (when (<= 0 value (1- (length *studio-hack-tabs*)))
                                                    (setf (%studio-active-hack-tab app)
                                                          (aref *studio-hack-tabs* value))
                                                    (%studio-sync app)))
                                     :children
                                     (list (hack-tab :tab-hack-code "UI-CHROMA-CODE-EDITOR" :hack-code-view
                                                     "Embedded CHROMA Code Editor requires generix/chroma")
                                           (hack-tab :tab-hack-lift "UI-CHROMA-HACK-LIFTER" :hack-lift-view
                                                     "ROM Disassembler & CHROMA Lifter requires generix/chroma")
                                           (hack-tab :tab-hack-patch "UI-CHROMA-ROM-PATCHER" :hack-patch-view
                                                     "Live SM83/IPS ROM Patcher requires generix/chroma"
                                                     :pass-ledger t)
                                           (hack-tab :tab-hack-diff "UI-CHROMA-LOCKSTEP-VIEW" :hack-diff-view
                                                     "Lockstep ROM Diff Workbench requires generix/chroma"))))))
             ;; Right Pane B: Blinkenlights Mainframe Front Panel (visible in :blinkenlights mode)
             (blinken-view
               (reg (make-instance 'ui-gbc-blinkenlights :id :blinken-view :app app)))
             (blinken-panel
               (reg (make-instance 'ui-vstack
                                   :id :blinken-panel
                                   :visible-p nil
                                   :weight 1
                                   :min-w 360
                                   :padding 4
                                   :gap 4
                                   :children
                                   (list (row (list (lbl :blinken-hdr "BLINKENLIGHTS" :weight 1)
                                                    (btn :btn-bl-c000 "$C000" (lambda () (%blinken-set-mem-base blinken-view #xC000)))
                                                    (btn :btn-bl-c100 "$C100" (lambda () (%blinken-set-mem-base blinken-view #xC100)))
                                                    (btn :btn-bl-d000 "$D000" (lambda () (%blinken-set-mem-base blinken-view #xD000)))
                                                    (btn :btn-bl-fe00 "OAM"   (lambda () (%blinken-set-mem-base blinken-view #xFE00)))
                                                    (btn :btn-bl-ff00 "IO/HR" (lambda () (%blinken-set-mem-base blinken-view #xFF00))))
                                              :gap 3)
                                         blinken-view))))
             (right-pane
               (reg (make-instance 'ui-vstack
                                   :id :right-pane
                                   :min-w 360
                                   :weight 1
                                   :padding 0
                                   :gap 0
                                   :children (list deck-bar tabs make-tabs hack-tabs blinken-panel))))
             ;; Inline ROM File Picker Panel (hidden by default; swaps with :main-split on OPEN / Ctrl+O)
             (picker-dir-input
               (reg (make-instance 'ui-text-input
                                   :id :picker-dir-input :value "" :weight 1
                                   :action (lambda (fld)
                                             (gbc-studio-picker-navigate app (ui-value fld))))))
             (picker-filter-input
               (reg (make-instance 'ui-text-input
                                   :id :picker-filter-input :value "" :weight 0 :min-w 160
                                   :on-change (lambda (fld text)
                                                (declare (ignore fld))
                                                (when (gbc-studio-picker-open-p app)
                                                  (let ((next (or text "")))
                                                    (unless (string= next (%studio-picker-filter app))
                                                      (setf (%studio-picker-filter app) next)
                                                      (%studio-picker-refresh app :rescan-p nil)))))
                                   :action (lambda (fld)
                                             (setf (%studio-picker-filter app) (or (ui-value fld) ""))
                                             (%studio-picker-refresh app)))))
             (picker-table
               (reg (make-instance 'ui-table
                                   :id :picker-table
                                   :headers '("Name" "Type" "Size" "Symbols")
                                   :column-weights '(5 1 1 1)
                                   :action (lambda (tbl)
                                             (let ((entry (ui-value tbl)))
                                               (when entry
                                                 (gbc-studio-picker-select app entry)))))))
             (picker-place-buttons
               (append
                (loop for (plabel . pdir) in *gbc-studio-rom-directories*
                      collect (let ((target pdir)
                                    (id (intern (format nil "BTN-PLACE-~A" plabel) :keyword)))
                                (btn id plabel
                                     (lambda ()
                                       (setf (%studio-picker-mode app) :files)
                                       (gbc-studio-picker-navigate app target)))))
                (list (btn :btn-picker-recent "RECENT"
                           (lambda ()
                             (setf (%studio-picker-mode app) :recent
                                   (%studio-picker-selected app) nil)
                             (%studio-picker-refresh app)))
                      (btn :btn-picker-chroma "CHROMA"
                           (lambda ()
                             (setf (%studio-picker-mode app) :chroma
                                   (%studio-picker-selected app) nil)
                             (%studio-picker-refresh app))))))
             (picker-panel
               (reg (make-instance 'ui-vstack
                                   :id :rom-picker-panel
                                   :visible-p nil
                                   :weight 1
                                   :padding 6
                                   :gap 5
                                   :children
                                   (list
                                    (row (append (list (lbl :picker-title "Open ROM (.gb / .gbc)" :weight 1))
                                                 picker-place-buttons
                                                 (list (btn :btn-picker-up "UP"
                                                            (lambda ()
                                                              (let* ((cur (or (%studio-picker-directory app)
                                                                              (%default-picker-directory app)))
                                                                     (par (uiop:pathname-parent-directory-pathname cur)))
                                                                (gbc-studio-picker-navigate app par))))
                                                       (btn :btn-picker-all "FILTER: ROMS"
                                                            (lambda ()
                                                              (setf (%studio-picker-show-all-p app)
                                                                    (not (%studio-picker-show-all-p app))
                                                                    (%studio-picker-mode app) :files)
                                                              (%studio-picker-refresh app)))
                                                       (btn :btn-picker-cancel "CANCEL"
                                                            (lambda () (gbc-studio-close-rom-picker app)))))
                                         :gap 4)
                                    (row (list (make-instance 'ui-label :text "Path:")
                                               picker-dir-input
                                               (btn :btn-picker-go "GO"
                                                    (lambda ()
                                                      (gbc-studio-picker-navigate app (ui-value picker-dir-input))))
                                               (make-instance 'ui-label :text "Filter:")
                                               picker-filter-input
                                               (btn :btn-picker-load "LOAD"
                                                    (lambda ()
                                                      (if (%studio-picker-selected app)
                                                          (%studio-picker-activate-entry app (%studio-picker-selected app))
                                                          (gbc-studio-picker-navigate app (ui-value picker-dir-input))))
                                                    :primary t))
                                         :gap 4)
                                    (reg (make-instance 'ui-scroll-view :id :picker-scroll
                                                        :shrink-p t :weight 1 :min-w 80 :min-h 60
                                                        :children (list picker-table)))
                                    (strip :picker-status "Select a ROM file or directory")))))
             ;; Main Split Pane
             (split
               (reg (make-instance 'ui-split-pane
                                   :id :main-split
                                   :orientation :horizontal
                                   :sash-position 504
                                   :weight 1
                                   :children (list left-pane right-pane)))))
        (ui-attach (ui-app-root app)
                   (make-instance 'ui-vstack :padding 6 :gap 5
                                  :children (list toolbar (make-instance 'ui-divider) picker-panel split)))
        (ui-focus (ui-app-root app) screen))))
  (pushnew app *gbc-studios*)
  (setf *active-gbc-studio* app)
  (when (and (studio-rom-path app) (probe-file (studio-rom-path app)))
    (gbc-studio-load-rom app (studio-rom-path app) :sym-path sym-path))
  (%studio-sync app :force t))

(defmethod win:app-handle-key ((app gbc-studio-app) win eng kc ks mods state)
  (when (and (= state 1) (%studio-handle-shortcut app ks mods))
    (return-from win:app-handle-key t))
  (or (call-next-method)
      (unless (gbc-studio-picker-open-p app)
        (let* ((root (ui-app-root app))
               (focused (ui-focused-node root))
               (screen (%studio-widget app :screen)))
          (when (and screen
                     (not (typep focused 'ui-text-input))
                     (not (typep focused 'generix.editor:ui-editor-view)))
            (ui-handle-key screen kc ks mods state))))))

(defun %machine-retained-externally-p (m)
  "True when M is still referenced by another open CHROMA Studio or a running MCP server."
  (or (some (lambda (other) (eq m (studio-machine other))) *gbc-studios*)
      (let ((srv (and (boundp '*gbc-mcp-server*) (symbol-value '*gbc-mcp-server*))))
        (and srv
             (fboundp 'mcp-server-running-p)
             (funcall 'mcp-server-running-p srv)
             (fboundp 'mcp-server-machine)
             (eq m (funcall 'mcp-server-machine srv))))))

(defmethod win:app-window-closing :after ((app gbc-studio-app) window)
  (declare (ignore window))
  ;; Auto-save workspace session if ROM has active patches/bookmarks or an existing sidecar
  (let* ((rp (studio-rom-path app))
         (m (studio-machine app))
         (led (studio-patch-ledger app))
         (has-patches (and led (plusp (length (or (%chroma-fcall "PATCH-LEDGER-ENTRIES" led) nil)))))
         (has-bms (plusp (length (or (%chroma-fcall "CHROMA-LIST-BOOKMARKS" app) nil))))
         (spath (and rp m (%chroma-fcall "CHROMA-SESSION-PATH-FOR-ROM" rp
                                         :rom-crc32 (gbc-rom-crc32 m)
                                         :rom-title (gbc-rom-title m)))))
    (when (and rp (or has-patches has-bms (and spath (probe-file spath))))
      (ignore-errors (gbc-studio-save-session app :path spath))))
  (setf *gbc-studios* (delete app *gbc-studios*))
  (when (eq *active-gbc-studio* app)
    (setf *active-gbc-studio* (first *gbc-studios*)))
  (when (and (studio-rewind-buffer app) (fboundp 'gbc-rewind-clear))
    (ignore-errors (funcall 'gbc-rewind-clear (studio-rewind-buffer app))))
  (let ((m (studio-machine app)))
    (when m
      (ignore-errors (gbc-save-battery m))
      (ignore-errors (gbc-audio-stop m))
      (when (gbc-running-p m)
        (setf (gbc-running-p m) nil))
      (when (and (gbc-open-p m)
                 (not (%machine-retained-externally-p m)))
        (ignore-errors (gbc-close m))))))

;;; ---------------------------------------------------------------------------
;;; 13. Application Registration, Command & Launch Helper
;;; ---------------------------------------------------------------------------

(define-application gbc-studio (:title "CHROMA Studio" :default-activity :dev)
  "Create, play and debug Game Boy Color games in CHROMA Studio."
  (make-instance 'gbc-studio-app))

(define-command open-gbc-studio ((object presentation-object)) ()
  "Open CHROMA Studio to play and debug Game Boy Color games in the current Activity."
  (declare (ignore object))
  (let ((session generix.session:*active-session*))
    (if session
        (let ((window (win:launch-application
                       'gbc-studio (generix.session:session-engine session))))
          (push window (generix.session:session-native-windows session))
          (invoke-command 'focus-window (win:window-entry window))
          window)
        (make-instance 'gbc-studio-app))))

(define-command open-chroma ((object presentation-object)) ()
  "Open CHROMA Studio to play and debug Game Boy Color games in the current Activity."
  (invoke-command 'open-gbc-studio object))

(defun launch-gbc-studio-with-rom (rom-path &key sym-path (backend :auto) (model :cgb-e))
  "Open a CHROMA Studio window (or standalone app if headless) with ROM-PATH loaded.
Returns (VALUES WINDOW APP)."
  (let* ((machine (make-gbc-machine :model model :backend backend))
         (app (make-instance 'gbc-studio-app :machine machine :owns-machine-p t))
         (session generix.session:*active-session*))
    (when rom-path
      (gbc-studio-load-rom app rom-path :sym-path sym-path))
    (if session
        (let* ((eng (generix.session:session-engine session))
               (window (win:make-native-lisp-window eng app
                                                    :title (win:app-title app)
                                                    :app-id "gbc-studio")))
          (push window (generix.session:session-native-windows session))
          (invoke-command 'focus-window (win:window-entry window))
          (values window app))
        (values nil app))))
