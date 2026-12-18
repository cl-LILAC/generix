;;;; Formal GBC Machine Protocol, Domain Model Objects, and Pure-Lisp Mock Backend.
;;;;
;;;; Keeps a strict HAL-style seam (GBC-MACHINE-PROTOCOL) between the emulator
;;;; backend (libsameboy today, optional pure-CL core later, mock for headless
;;;; tests) and the Generix UI, symbol/disasm, agentic, and MCP layers.

(in-package #:generix.gbc-studio)

;;; ---------------------------------------------------------------------------
;;; Constants
;;; ---------------------------------------------------------------------------

(defconstant +gbc-screen-width+   160)
(defconstant +gbc-screen-height+  144)
(defconstant +gbc-tileset-width+  256)
(defconstant +gbc-tileset-height+ 192)
(defconstant +gbc-tilemap-width+  256)
(defconstant +gbc-tilemap-height+ 256)
(defconstant +gbc-oam-count+      40)

(defconstant +gbc-key-right+  #x01)
(defconstant +gbc-key-left+   #x02)
(defconstant +gbc-key-up+     #x04)
(defconstant +gbc-key-down+   #x08)
(defconstant +gbc-key-a+      #x10)
(defconstant +gbc-key-b+      #x20)
(defconstant +gbc-key-select+ #x40)
(defconstant +gbc-key-start+  #x80)

(defparameter *gbc-key-names*
  '((:right  . #x01)
    (:left   . #x02)
    (:up     . #x04)
    (:down   . #x08)
    (:a      . #x10)
    (:b      . #x20)
    (:select . #x40)
    (:start  . #x80))
  "Mapping between keyword joypad button names and SameBoy bitmask bits.")

(defvar *default-boot-rom-dir* nil
  "Optional override directory containing cgb_boot_fast.bin / cgb_boot.bin / dmg_boot.bin.")

(defvar *gbc-shim-library-path* nil
  "Optional override path to libgenerix_gbc.so.")

;;; ---------------------------------------------------------------------------
;;; Domain Model Classes (Live Genera Presentations)
;;; ---------------------------------------------------------------------------

(defstruct (gbc-cpu-state (:conc-name cpu-))
  (af 0 :type (unsigned-byte 16))
  (bc 0 :type (unsigned-byte 16))
  (de 0 :type (unsigned-byte 16))
  (hl 0 :type (unsigned-byte 16))
  (sp #xFFFE :type (unsigned-byte 16))
  (pc #x0100 :type (unsigned-byte 16))
  (ime-p nil :type boolean)
  (halted-p nil :type boolean)
  (cgb-mode-p t :type boolean)
  (double-speed-p nil :type boolean)
  (rom-bank 1 :type (unsigned-byte 16))
  (rom0-bank 0 :type (unsigned-byte 16))
  (vram-bank 0 :type (unsigned-byte 8))
  (wram-bank 1 :type (unsigned-byte 8))
  (sram-bank 0 :type (unsigned-byte 8))
  (ly 0 :type (unsigned-byte 8))
  (lcdc #x91 :type (unsigned-byte 8))
  (stat 0 :type (unsigned-byte 8))
  (scx 0 :type (unsigned-byte 8))
  (scy 0 :type (unsigned-byte 8))
  (wx 0 :type (unsigned-byte 8))
  (wy 0 :type (unsigned-byte 8))
  (if 0 :type (unsigned-byte 8))
  (ie 0 :type (unsigned-byte 8))
  (total-cycles 0 :type (unsigned-byte 64))
  (frame-count 0 :type (unsigned-byte 64))
  (frame-usage 0.0d0 :type double-float)
  (second-usage 0.0d0 :type double-float))

(defun cpu-a (s) (ldb (byte 8 8) (cpu-af s)))
(defun cpu-f (s) (ldb (byte 8 0) (cpu-af s)))
(defun cpu-b (s) (ldb (byte 8 8) (cpu-bc s)))
(defun cpu-c (s) (ldb (byte 8 0) (cpu-bc s)))
(defun cpu-d (s) (ldb (byte 8 8) (cpu-de s)))
(defun cpu-e (s) (ldb (byte 8 0) (cpu-de s)))
(defun cpu-h (s) (ldb (byte 8 8) (cpu-hl s)))
(defun cpu-l (s) (ldb (byte 8 0) (cpu-hl s)))
(defun cpu-flag-z-p (s) (logbitp 7 (cpu-f s)))
(defun cpu-flag-n-p (s) (logbitp 6 (cpu-f s)))
(defun cpu-flag-h-p (s) (logbitp 5 (cpu-f s)))
(defun cpu-flag-c-p (s) (logbitp 4 (cpu-f s)))

(defclass gbc-oam-sprite ()
  ((index      :initarg :index      :initform 0   :reader sprite-index)
   (x          :initarg :x          :initform 0   :reader sprite-x)
   (y          :initarg :y          :initform 0   :reader sprite-y)
   (tile       :initarg :tile       :initform 0   :reader sprite-tile)
   (flags      :initarg :flags      :initform 0   :reader sprite-flags)
   (height     :initarg :height     :initform 8   :reader sprite-height)
   (obscured-p :initarg :obscured-p :initform nil :reader sprite-obscured-p)
   (oam-addr   :initarg :oam-addr   :initform #xFE00 :reader sprite-oam-addr)))

(defun sprite-palette-index (sp) (ldb (byte 3 0) (sprite-flags sp)))
(defun sprite-vram-bank (sp) (ldb (byte 1 3) (sprite-flags sp)))
(defun sprite-x-flip-p (sp) (logbitp 5 (sprite-flags sp)))
(defun sprite-y-flip-p (sp) (logbitp 6 (sprite-flags sp)))
(defun sprite-bg-priority-p (sp) (logbitp 7 (sprite-flags sp)))
(defun sprite-visible-p (sp)
  (let ((sx (- (sprite-x sp) 8))
        (sy (- (sprite-y sp) 16))
        (h  (sprite-height sp)))
    (and (> (+ sx 8) 0) (< sx +gbc-screen-width+)
         (> (+ sy h) 0) (< sy +gbc-screen-height+))))

(defmethod print-object ((sp gbc-oam-sprite) stream)
  (print-unreadable-object (sp stream :type t)
    (format stream "#~D (~D,~D) tile=$~2,'0X pal=~D"
            (sprite-index sp) (- (sprite-x sp) 8) (- (sprite-y sp) 16)
            (sprite-tile sp) (sprite-palette-index sp))))

(defclass gbc-vram-tile ()
  ((bank    :initarg :bank    :initform 0 :reader tile-bank)
   (index   :initarg :index   :initform 0 :reader tile-index)
   (address :initarg :address :initform #x8000 :reader tile-address)
   (pixels  :initarg :pixels  :initform nil :reader tile-pixels)))

(defmethod print-object ((tile gbc-vram-tile) stream)
  (print-unreadable-object (tile stream :type t)
    (format stream "bank=~D tile=$~2,'0X @$~4,'0X"
            (tile-bank tile) (tile-index tile) (tile-address tile))))

(defclass gbc-palette ()
  ((kind          :initarg :kind          :initform :bg :reader palette-kind)
   (index         :initarg :index         :initform 0   :reader palette-index)
   (colors-bgra   :initarg :colors-bgra   :initform #(0 0 0 0) :reader palette-colors-bgra)
   (colors-rgb555 :initarg :colors-rgb555 :initform #(0 0 0 0) :reader palette-colors-rgb555)))

(defmethod print-object ((pal gbc-palette) stream)
  (print-unreadable-object (pal stream :type t)
    (format stream "~A #~D" (palette-kind pal) (palette-index pal))))

(defclass gbc-breakpoint ()
  ((id          :initarg :id          :initform 0     :reader bp-id)
   (kind        :initarg :kind        :initform :exec :reader bp-kind)
   (address     :initarg :address     :initform 0     :reader bp-address)
   (bank        :initarg :bank        :initform -1    :reader bp-bank)
   (length      :initarg :length      :initform 1     :reader bp-length)
   (flags       :initarg :flags       :initform nil   :reader bp-flags)
   (symbol-name :initarg :symbol-name :initform nil   :accessor bp-symbol-name)
   (enabled-p   :initarg :enabled-p   :initform t     :accessor bp-enabled-p)))

(defmethod print-object ((bp gbc-breakpoint) stream)
  (print-unreadable-object (bp stream :type t)
    (format stream "#~D ~A $~4,'0X~@[ (~A)~]"
            (bp-id bp) (bp-kind bp) (bp-address bp) (bp-symbol-name bp))))

(defstruct (gbc-stop-event (:conc-name stop-))
  (reason :none)
  (bp-id -1 :type fixnum)
  (pc 0 :type (unsigned-byte 16))
  (addr 0 :type (unsigned-byte 16))
  (bank 0 :type (unsigned-byte 16))
  (value 0 :type (unsigned-byte 8))
  (cycles-run 0 :type (unsigned-byte 64)))

(defclass gbc-save-slot ()
  ((name        :initarg :name        :initform "slot-0" :reader slot-name)
   (bytes       :initarg :bytes       :initform nil      :reader slot-bytes)
   (frame-count :initarg :frame-count :initform 0        :reader slot-frame-count)
   (timestamp   :initarg :timestamp   :initform (get-universal-time) :reader slot-timestamp)))

(defclass gbc-symbol ()
  ((name        :initarg :name        :initform ""  :reader sym-name)
   (bank        :initarg :bank        :initform -1  :reader sym-bank)
   (address     :initarg :address     :initform 0   :reader sym-address)
   (kind        :initarg :kind        :initform :label :reader sym-kind)
   (source-file :initarg :source-file :initform nil :reader sym-source-file)
   (source-line :initarg :source-line :initform nil :reader sym-source-line)))

(defun %specified-bank (bank)
  "Return NIL for the unbanked/any sentinel and preserve bank zero."
  (unless (minusp bank) bank))

(defmethod print-object ((sym gbc-symbol) stream)
  (print-unreadable-object (sym stream :type t)
    (format stream "~A ~@[~2,'0X:~]$~4,'0X"
            (sym-name sym) (%specified-bank (sym-bank sym)) (sym-address sym))))

(defclass gbc-instruction ()
  ((address        :initarg :address        :initform 0   :reader insn-address)
   (bank           :initarg :bank           :initform 0   :reader insn-bank)
   (bytes          :initarg :bytes          :initform #() :reader insn-bytes)
   (length         :initarg :length         :initform 1   :reader insn-length)
   (mnemonic       :initarg :mnemonic       :initform "NOP" :reader insn-mnemonic)
   (cycles         :initarg :cycles         :initform 4   :reader insn-cycles)
   (target-address :initarg :target-address :initform nil :reader insn-target-address)
   (symbol-note    :initarg :symbol-note    :initform nil :accessor insn-symbol-note)))

(defmethod print-object ((insn gbc-instruction) stream)
  (print-unreadable-object (insn stream :type t)
    (format stream "$~4,'0X ~A" (insn-address insn) (insn-mnemonic insn))))

;;; ---------------------------------------------------------------------------
;;; Formal GBC Machine Protocol
;;; ---------------------------------------------------------------------------

(define-protocol gbc-machine-protocol
  "Hardware-abstraction seam between a Game Boy Color emulator backend
(libsameboy shim, pure-CL backend, or headless mock) and CHROMA Studio."
  (:generic gbc-close (machine) "Release native resources held by MACHINE.")
  (:generic gbc-open-p (machine) "Return true when MACHINE is active and usable.")
  (:generic gbc-backend (machine) "Identify the running backend as a keyword, independent of the hardware model.")
  (:generic gbc-load-rom (machine path) "Load a .gb/.gbc cartridge file from PATH.")
  (:generic gbc-load-rom-octets (machine octets &key title) "Load ROM bytes directly.")
  (:generic gbc-load-boot-rom (machine path) "Load an explicit boot ROM binary.")
  (:generic gbc-reset (machine &key quick) "Reset MACHINE.")
  (:generic gbc-switch-model (machine model) "Switch hardware model (:cgb-e :cgb-c :dmg-b :mgb :agb-a).")
  (:generic gbc-step-instruction (machine) "Execute one SM83 instruction; return GBC-STOP-EVENT.")
  (:generic gbc-step-frame (machine) "Execute until VBlank or breakpoint; return GBC-STOP-EVENT.")
  (:generic gbc-step-frames (machine count) "Execute COUNT frames (stopping early on break); return GBC-STOP-EVENT.")
  (:generic gbc-step-scanline (machine) "Execute until LY changes or breakpoint; return GBC-STOP-EVENT.")
  (:generic gbc-run-until-break (machine &key max-cycles) "Run until breakpoint/watchpoint or MAX-CYCLES.")
  (:generic gbc-key-mask (machine) "Return current 8-bit joypad mask.")
  (:generic (setf gbc-key-mask) (mask machine) "Set 8-bit joypad mask.")
  (:generic gbc-snapshot-cpu (machine) "Return a GBC-CPU-STATE snapshot.")
  (:generic gbc-read-u8 (machine address) "Side-effect-free byte read from 16-bit CPU bus.")
  (:generic gbc-write-u8 (machine address value) "Write byte to 16-bit CPU bus.")
  (:generic gbc-read-region (machine region offset length) "Read LENGTH bytes from REGION starting at OFFSET into a (simple-array (unsigned-byte 8) (*)).")
  (:generic gbc-write-region (machine region offset octets) "Write OCTETS to REGION starting at OFFSET.")
  (:generic gbc-region-size (machine region) "Return byte length of REGION.")
  (:generic gbc-framebuffer-octets (machine) "Return 160x144x4 BGRA8888 (simple-array (unsigned-byte 8) (*)).")
  (:generic gbc-blit-screen (machine canvas x y scale) "Blit the 160x144 screen onto Generix RGBA-CANVAS at (X,Y) with integer SCALE (0 B consing on fast path).")
  (:generic gbc-render-tileset (machine &key palette-mode palette-index) "Return 256x192x4 BGRA8888 tileset octets.")
  (:generic gbc-render-tilemap (machine &key palette-mode palette-index map-select tileset-select) "Return 256x256x4 BGRA8888 tilemap octets.")
  (:generic gbc-oam-entries (machine) "Return list of up to 40 GBC-OAM-SPRITE objects.")
  (:generic gbc-palettes (machine) "Return (VALUES bg-palettes obj-palettes), each a list of 8 GBC-PALETTE objects.")
  (:generic gbc-add-breakpoint (machine address &key bank symbol-name) "Add an execution breakpoint; return GBC-BREAKPOINT.")
  (:generic gbc-remove-breakpoint (machine id) "Remove breakpoint by ID.")
  (:generic gbc-clear-breakpoints (machine) "Remove all execution breakpoints.")
  (:generic gbc-add-watchpoint (machine address &key length flags symbol-name) "Add a memory watchpoint (:read :write); return GBC-BREAKPOINT.")
  (:generic gbc-remove-watchpoint (machine id) "Remove watchpoint by ID.")
  (:generic gbc-clear-watchpoints (machine) "Remove all memory watchpoints.")
  (:generic gbc-save-state (machine slot-name) "Snapshot MACHINE into named in-memory GBC-SAVE-SLOT.")
  (:generic gbc-load-state (machine slot-name) "Restore MACHINE from named in-memory GBC-SAVE-SLOT.")
  (:generic gbc-save-state-file (machine path) "Write save state to PATH.")
  (:generic gbc-load-state-file (machine path) "Load save state from PATH.")
  (:generic gbc-exec-debugger-cmd (machine command) "Run backend debugger command string; return captured output string.")
  (:generic gbc-drain-log (machine) "Return and clear buffered backend log text."))

;;; ---------------------------------------------------------------------------
;;; Base Machine Class & Convenience Helpers
;;; ---------------------------------------------------------------------------

(defclass gbc-machine ()
  ((model        :initarg :model        :initform :cgb-e :accessor gbc-model)
   (rom-path     :initarg :rom-path     :initform nil    :accessor gbc-rom-path)
   (rom-title    :initarg :rom-title    :initform ""     :accessor gbc-rom-title)
   (rom-crc32    :initarg :rom-crc32    :initform 0      :accessor gbc-rom-crc32)
   (sym-path     :initarg :sym-path     :initform nil    :accessor gbc-sym-path)
   (symbol-table :initarg :symbol-table :initform nil    :accessor gbc-symbol-table)
   (running-p    :initarg :running-p    :initform nil    :accessor gbc-running-p)
   (last-stop    :initarg :last-stop    :initform (make-gbc-stop-event) :accessor gbc-last-stop)
   (breakpoints  :initform nil          :accessor %machine-breakpoints)
   (watchpoints  :initform nil          :accessor %machine-watchpoints)
   (audio-muted  :initform nil          :accessor %machine-audio-muted)
   (save-slots   :initform (make-hash-table :test #'equal) :reader %machine-save-slots)
   (save-slot-lru :initform (make-hash-table :test #'equal) :reader %machine-save-slot-lru)
   (save-slot-clock :initform 0 :accessor %machine-save-slot-clock)))

;; An unrecognized implementation should never pass for an emulator.
(defmethod gbc-backend ((m gbc-machine)) :unknown)

(defparameter *gbc-max-save-slots* 32
  "Maximum number of in-memory save slots retained on a GBC-MACHINE.")
(defparameter *gbc-protected-save-slots* '("S0" "S1" "S2" "S3")
  "Quick-slot names preserved during LRU save-slot eviction.")

;;; Default fallback methods for bulk bus slice, audio, APU meters, and battery saves
(defgeneric gbc-read-bus-slice-into (machine start-addr dst-vec count)
  (:documentation "Read COUNT bus bytes from START-ADDR into pre-allocated DST-VEC (0 B alloc)."))

(defmethod gbc-read-bus-slice-into ((m gbc-machine) start-addr dst-vec count)
  (declare (type (simple-array (unsigned-byte 8) (*)) dst-vec)
           (type fixnum start-addr count))
  (dotimes (i count count)
    (setf (aref dst-vec i) (gbc-read-u8 m (logand (+ start-addr i) #xFFFF)))))

(defgeneric gbc-audio-start (machine))
(defmethod gbc-audio-start ((m gbc-machine)) nil)

(defgeneric gbc-audio-stop (machine))
(defmethod gbc-audio-stop ((m gbc-machine)) nil)

(defgeneric gbc-audio-running-p (machine))
(defmethod gbc-audio-running-p ((m gbc-machine)) nil)

(defgeneric gbc-audio-muted-p (machine))
(defmethod gbc-audio-muted-p ((m gbc-machine)) (%machine-audio-muted m))

(defgeneric (setf gbc-audio-muted-p) (muted machine))
(defmethod (setf gbc-audio-muted-p) (muted (m gbc-machine))
  (setf (%machine-audio-muted m) (and muted t)))

(defgeneric gbc-audio-available-frames (machine))
(defmethod gbc-audio-available-frames ((m gbc-machine)) 0)

(defgeneric gbc-audio-sample-rate (machine))
(defmethod gbc-audio-sample-rate ((m gbc-machine)) 48000)

(defgeneric gbc-drain-audio-into (machine dst-s16 &optional max-frames))
(defmethod gbc-drain-audio-into ((m gbc-machine) dst-s16 &optional max-frames)
  (declare (ignore dst-s16 max-frames))
  0)

(defgeneric gbc-clear-audio (machine))
(defmethod gbc-clear-audio ((m gbc-machine)) (values))

(defgeneric gbc-apu-levels-into (machine dst4))
(defmethod gbc-apu-levels-into ((m gbc-machine) dst4)
  (declare (type (simple-array (unsigned-byte 8) (*)) dst4))
  ;; Fallback heuristic from NR52/NRx2 IO registers for mock machines
  (let* ((nr52 (gbc-read-u8 m #xFF26))
         (on (logbitp 7 nr52)))
    (setf (aref dst4 0) (if (and on (logbitp 0 nr52)) (* 17 (ash (gbc-read-u8 m #xFF12) -4)) 0)
          (aref dst4 1) (if (and on (logbitp 1 nr52)) (* 17 (ash (gbc-read-u8 m #xFF17) -4)) 0)
          (aref dst4 2) (if (and on (logbitp 2 nr52)) (if (plusp (logand (gbc-read-u8 m #xFF1C) #x60)) 180 0) 0)
          (aref dst4 3) (if (and on (logbitp 3 nr52)) (* 17 (ash (gbc-read-u8 m #xFF21) -4)) 0)))
  dst4)

(defgeneric gbc-battery-size (machine))
(defmethod gbc-battery-size ((m gbc-machine)) 0)

(defgeneric gbc-load-battery (machine &optional path))
(defmethod gbc-load-battery ((m gbc-machine) &optional path)
  (declare (ignore path))
  nil)

(defgeneric gbc-save-battery (machine &optional path))
(defmethod gbc-save-battery ((m gbc-machine) &optional path)
  (declare (ignore path))
  nil)

;;; VRAM Tile Write-Provenance API (Wave 7)
(defgeneric gbc-vram-prov-start (machine)
  (:documentation "Enable VRAM tile write-provenance tracking (CPU/GDMA/HDMA) on MACHINE."))
(defmethod gbc-vram-prov-start ((m gbc-machine)) nil)

(defgeneric gbc-vram-prov-stop (machine)
  (:documentation "Disable VRAM tile write-provenance tracking on MACHINE."))
(defmethod gbc-vram-prov-stop ((m gbc-machine)) nil)

(defgeneric gbc-vram-prov-reset (machine)
  (:documentation "Clear recorded VRAM tile write-provenance entries on MACHINE."))
(defmethod gbc-vram-prov-reset ((m gbc-machine)) (values))

(defgeneric gbc-vram-prov-active-p (machine)
  (:documentation "Return T when VRAM tile write-provenance tracking is active on MACHINE."))
(defmethod gbc-vram-prov-active-p ((m gbc-machine)) nil)

(defgeneric gbc-vram-prov-entry (machine vram-bank tile-index)
  (:documentation "Return provenance plist (:VALID-P :KIND :PC :ROM-BANK :DMA-SRC) for VRAM tile (VRAM-BANK 0..1, TILE-INDEX 0..383)."))
(defmethod gbc-vram-prov-entry ((m gbc-machine) vram-bank tile-index)
  (declare (ignore vram-bank tile-index))
  (list :valid-p nil :kind :none :pc 0 :rom-bank 0 :dma-src 0))

(defgeneric gbc-vram-prov-record-mock (machine vram-bank tile-index &key kind pc rom-bank dma-src)
  (:documentation "Record a synthetic VRAM tile write-provenance entry (for mock machines / tests)."))
(defmethod gbc-vram-prov-record-mock ((m gbc-machine) vram-bank tile-index
                                      &key (kind :cpu) (pc #x0150) (rom-bank 0) (dma-src 0))
  (declare (ignore vram-bank tile-index kind pc rom-bank dma-src))
  nil)

(defmethod gbc-list-breakpoints ((m gbc-machine))
  (copy-list (%machine-breakpoints m)))

(defmethod gbc-list-watchpoints ((m gbc-machine))
  (copy-list (%machine-watchpoints m)))

(defmethod gbc-list-save-slots ((m gbc-machine))
  (sort (loop for slot being the hash-values of (%machine-save-slots m) collect slot)
        #'string-lessp :key #'slot-name))

(defmethod gbc-delete-save-slot ((m gbc-machine) slot-name)
  (let ((key (string slot-name)))
    (remhash key (%machine-save-slot-lru m))
    (remhash key (%machine-save-slots m))))

(defun %trim-machine-save-slots (m &optional keep-key)
  "Evict oldest non-protected save slots when (%MACHINE-SAVE-SLOTS M) exceeds *GBC-MAX-SAVE-SLOTS*."
  (let ((slots (%machine-save-slots m))
        (lru (%machine-save-slot-lru m))
        (cap (max 4 (or *gbc-max-save-slots* 32))))
    (loop while (> (hash-table-count slots) cap)
          do (let ((victim nil)
                   (min-tick most-positive-fixnum))
               (maphash (lambda (k slot)
                          (declare (ignore slot))
                          (unless (or (equal k keep-key)
                                      (member k *gbc-protected-save-slots* :test #'string=))
                            (let ((tick (or (gethash k lru) 0)))
                              (when (< tick min-tick)
                                (setf min-tick tick victim k)))))
                        slots)
               (unless victim (return))
               (remhash victim slots)
               (remhash victim lru)))))

(defmethod gbc-save-state :after ((m gbc-machine) slot-name)
  (let ((key (string slot-name)))
    (setf (gethash key (%machine-save-slot-lru m)) (incf (%machine-save-slot-clock m)))
    (%trim-machine-save-slots m key)))

(defmethod gbc-load-state :after ((m gbc-machine) slot-name)
  (let ((key (string slot-name)))
    (when (gethash key (%machine-save-slots m))
      (setf (gethash key (%machine-save-slot-lru m)) (incf (%machine-save-slot-clock m))))))

(defun gbc-set-button (machine button pressed-p)
  "Set or clear a single joypad BUTTON keyword (:a :b :start :select :up :down :left :right)."
  (let* ((pair (assoc button *gbc-key-names*))
         (bit (or (cdr pair) (error "Unknown GBC button: ~S" button)))
         (mask (gbc-key-mask machine)))
    (setf (gbc-key-mask machine)
          (if pressed-p (logior mask bit) (logand mask (lognot bit))))))

(defun gbc-read-u16 (machine address)
  "Little-endian 16-bit side-effect-free read."
  (let ((lo (gbc-read-u8 machine (logand address #xFFFF)))
        (hi (gbc-read-u8 machine (logand (1+ address) #xFFFF))))
    (logior lo (ash hi 8))))

(defun gbc-reload-rom (machine &key restore-slot)
  "Reload the currently loaded ROM (and its symbol file if set), optionally restoring RESTORE-SLOT."
  (let ((path (gbc-rom-path machine)))
    (unless path (error "No ROM path loaded on ~S" machine))
    (gbc-load-rom machine path)
    (when (and (gbc-sym-path machine) (fboundp 'load-symbol-file))
      (setf (gbc-symbol-table machine) (funcall 'load-symbol-file (gbc-sym-path machine))))
    (when restore-slot
      (gbc-load-state machine restore-slot))
    machine))

(defun sameboy-available-p ()
  "True when the libgenerix_gbc.so SameBoy shim is loaded and available."
  (and (fboundp '%sameboy-backend-available-p)
       (funcall '%sameboy-backend-available-p)))

(defun make-gbc-machine (&key (model :cgb-e) (backend :auto))
  "Create a GBC-MACHINE using :SAMEBOY, :MOCK, or :AUTO (SameBoy if built, else Mock)."
  (ecase backend
    (:mock (make-mock-gbc-machine :model model))
    (:sameboy
     (unless (fboundp 'make-sameboy-machine)
       (error "SameBoy backend is not loaded."))
     (funcall 'make-sameboy-machine :model model))
    (:auto
     (if (and (fboundp 'make-sameboy-machine) (sameboy-available-p))
         (funcall 'make-sameboy-machine :model model)
         (make-mock-gbc-machine :model model)))))

;;; ---------------------------------------------------------------------------
;;; Pure-Lisp Mock GBC Machine (for headless tests & hosts without libsameboy)
;;; ---------------------------------------------------------------------------

(defun %rgb555->bgra32 (rgb555)
  (let* ((r5 (ldb (byte 5 0) rgb555))
         (g5 (ldb (byte 5 5) rgb555))
         (b5 (ldb (byte 5 10) rgb555))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g5 3) (ash g5 -2)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (logior #xFF000000 (ash r 16) (ash g 8) b)))

(defclass mock-gbc-machine (gbc-machine)
  ((open-p      :initform t :accessor %mock-open-p)
   (key-mask    :initform 0 :accessor %mock-key-mask)
   (cpu         :initform (make-gbc-cpu-state :af #x1180 :bc #x0000 :de #xFF56
                                              :hl #x000D :sp #xFFFE :pc #x0100
                                              :cgb-mode-p t :rom-bank 1 :wram-bank 1
                                              :lcdc #x93 :stat #x85)
                :accessor %mock-cpu)
   (bus         :initform (make-array #x10000 :element-type '(unsigned-byte 8) :initial-element 0)
                :accessor %mock-bus)
   (rom         :initform (make-array #x8000 :element-type '(unsigned-byte 8) :initial-element 0)
                :accessor %mock-rom)
   (vram        :initform (make-array #x4000 :element-type '(unsigned-byte 8) :initial-element 0)
                :accessor %mock-vram)
   (wram        :initform (make-array #x8000 :element-type '(unsigned-byte 8) :initial-element 0)
                :accessor %mock-wram)
   (oam         :initform (make-array 160 :element-type '(unsigned-byte 8) :initial-element 0)
                :accessor %mock-oam)
   (bgp         :initform (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
                :accessor %mock-bgp)
   (obp         :initform (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
                :accessor %mock-obp)
   (fb          :initform (make-array (* +gbc-screen-width+ +gbc-screen-height+ 4)
                                      :element-type '(unsigned-byte 8) :initial-element 0)
                :accessor %mock-fb)
   (next-bp-id  :initform 1 :accessor %mock-next-bp-id)
   (log-buf     :initform "" :accessor %mock-log)
   (vram-prov   :initform (make-array 768 :initial-element nil) :accessor %mock-vram-prov)
   (vram-prov-active :initform nil :accessor %mock-vram-prov-active)))

(defun %mock-seed-defaults (m)
  "Populate deterministic test ROM opcodes, CGB palettes, 4 OAM sprites, and a color-bar framebuffer."
  (let ((bus (%mock-bus m))
        (oam (%mock-oam m))
        (bgp (%mock-bgp m))
        (obp (%mock-obp m)))
    ;; Small looping SM83 program at $0100: NOP; INC A; LD ($C000),A; JR -6
    (let ((code #(#x00 #x3C #xEA #x00 #xC0 #x18 #xF9))
          (rom (%mock-rom m)))
      (loop for i from 0 below (length code)
            do (setf (aref bus (+ #x0100 i)) (aref code i)
                     (aref rom (+ #x0100 i)) (aref code i))))
    ;; Seed 8 BG + 8 OBJ CGB palettes (RGB555 little-endian)
    (let ((pal-colors #(#x7FFF #x5AD6 #x294A #x0842
                        #x7FFF #x03FF #x027F #x001F
                        #x7FFF #x7FE0 #x5280 #x2100
                        #x7FFF #x7C1F #x4010 #x1004)))
      (dotimes (p 8)
        (dotimes (c 4)
          (let* ((rgb (aref pal-colors (+ (* (mod p 4) 4) c)))
                 (off (+ (* p 8) (* c 2))))
            (setf (aref bgp off) (ldb (byte 8 0) rgb)
                  (aref bgp (1+ off)) (ldb (byte 8 8) rgb)
                  (aref obp off) (ldb (byte 8 0) rgb)
                  (aref obp (1+ off)) (ldb (byte 8 8) rgb))))))
    ;; Seed 4 visible OAM sprites (Y, X, tile, flags)
    (let ((sprites '((48 40 #x01 #x00)
                     (48 56 #x02 #x01)
                     (80 88 #x04 #x02)
                     (100 120 #x08 #x23))))
      (loop for idx from 0
            for (sy sx tile flg) in sprites
            for base = (* idx 4)
            do (setf (aref oam (+ base 0)) sy
                     (aref oam (+ base 1)) sx
                     (aref oam (+ base 2)) tile
                     (aref oam (+ base 3)) flg
                     (aref bus (+ #xFE00 base 0)) sy
                     (aref bus (+ #xFE00 base 1)) sx
                     (aref bus (+ #xFE00 base 2)) tile
                     (aref bus (+ #xFE00 base 3)) flg)))
    (%mock-repaint-fb m)))

(defun %mock-repaint-fb (m)
  (let* ((fb (%mock-fb m))
         (frame (logand (cpu-frame-count (%mock-cpu m)) #xFF))
         (keys (%mock-key-mask m)))
    (dotimes (y +gbc-screen-height+)
      (dotimes (x +gbc-screen-width+)
        (let* ((idx (* (+ (* y +gbc-screen-width+) x) 4))
               (checker (logxor (ash x -3) (ash y -3)))
               (r (logand (+ (* (mod (+ x frame) 160) 1) (if (logtest keys +gbc-key-a+) 80 0)) #xFF))
               (g (logand (+ (if (evenp checker) 64 140) (if (logtest keys +gbc-key-b+) 60 0)) #xFF))
               (b (logand (+ (* y 1) 40) #xFF)))
          (setf (aref fb (+ idx 0)) b
                (aref fb (+ idx 1)) g
                (aref fb (+ idx 2)) r
                (aref fb (+ idx 3)) #xFF))))
    ;; Draw the 4 seeded sprites as crisp colored 8x8 blocks so click-to-inspect is visual
    (dotimes (s 4)
      (let* ((base (* s 4))
             (sy (- (aref (%mock-oam m) base) 16))
             (sx (- (aref (%mock-oam m) (+ base 1)) 8)))
        (dotimes (dy 8)
          (dotimes (dx 8)
            (let ((px (+ sx dx)) (py (+ sy dy)))
              (when (and (<= 0 px (1- +gbc-screen-width+))
                         (<= 0 py (1- +gbc-screen-height+)))
                (let ((idx (* (+ (* py +gbc-screen-width+) px) 4)))
                  (setf (aref fb (+ idx 0)) (if (oddp s) #xFF #x30)
                        (aref fb (+ idx 1)) #xD8
                        (aref fb (+ idx 2)) (if (evenp s) #xFF #x50)
                        (aref fb (+ idx 3)) #xFF))))))))))

(defun make-mock-gbc-machine (&key (model :cgb-e) (title "MOCK-GBC-TEST"))
  (let ((m (make-instance 'mock-gbc-machine :model model :rom-title title :rom-crc32 #xDEADBEEF)))
    (%mock-seed-defaults m)
    m))

(defmethod gbc-open-p ((m mock-gbc-machine)) (%mock-open-p m))
(defmethod gbc-backend ((m mock-gbc-machine)) :mock)
(defmethod gbc-close ((m mock-gbc-machine)) (setf (%mock-open-p m) nil) (values))

(defmethod gbc-load-rom ((m mock-gbc-machine) path)
  (let* ((p (pathname path))
         (bytes (with-open-file (in p :element-type '(unsigned-byte 8))
                  (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
                    (read-sequence buf in)
                    buf))))
    (setf (gbc-rom-path m) (namestring p))
    (gbc-load-rom-octets m bytes :title (pathname-name p))))

(defmethod gbc-load-rom-octets ((m mock-gbc-machine) octets &key title)
  (let* ((len (length octets))
         (rom-len (max #x8000 len))
         (rom (make-array rom-len :element-type '(unsigned-byte 8) :initial-element #xFF))
         (n (min len #x8000)))
    (replace rom octets :end1 len :end2 len)
    (setf (%mock-rom m) rom)
    (replace (%mock-bus m) octets :end1 n :end2 n)
    (setf (gbc-rom-title m)
          (or title
              (if (>= (length octets) #x0143)
                  (let ((chars (loop for i from #x0134 below #x0143
                                     for b = (aref octets i)
                                     while (<= 32 b 126) collect (code-char b))))
                    (if chars (coerce chars 'string) "UNNAMED"))
                  "UNNAMED"))
          (gbc-rom-crc32 m) (logand (reduce #'+ octets :initial-value 0) #xFFFFFFFF))
    (gbc-reset m)
    m))

(defmethod gbc-load-boot-rom ((m mock-gbc-machine) path)
  (declare (ignore path))
  m)

(defmethod gbc-reset ((m mock-gbc-machine) &key quick)
  (declare (ignore quick))
  (let ((cpu (%mock-cpu m)))
    (setf (cpu-pc cpu) #x0100
          (cpu-sp cpu) #xFFFE
          (cpu-ly cpu) 0
          (cpu-frame-count cpu) 0
          (cpu-total-cycles cpu) 0
          (gbc-last-stop m) (make-gbc-stop-event :reason :none :pc #x0100))
    (fill (%mock-vram-prov m) nil)
    (%mock-repaint-fb m)
    m))

(defmethod gbc-switch-model ((m mock-gbc-machine) model)
  (setf (gbc-model m) model
        (cpu-cgb-mode-p (%mock-cpu m)) (not (member model '(:dmg-b :mgb))))
  (gbc-reset m))

(defun %mock-find-bp (m pc)
  (find-if (lambda (bp)
             (and (bp-enabled-p bp)
                  (= (bp-address bp) pc)
                  (or (< (bp-bank bp) 0)
                      (= (bp-bank bp) (cpu-rom-bank (%mock-cpu m))))))
           (%machine-breakpoints m)))

(defmethod gbc-step-instruction ((m mock-gbc-machine))
  (let* ((cpu (%mock-cpu m))
         (pc (cpu-pc cpu))
         (op (aref (%mock-bus m) pc)))
    (incf (cpu-total-cycles cpu) 4)
    (setf (cpu-pc cpu) (logand (1+ pc) #xFFFF))
    (let* ((bp (%mock-find-bp m (cpu-pc cpu)))
           (ev (make-gbc-stop-event
                :reason (if bp :breakpoint :step)
                :bp-id (if bp (bp-id bp) -1)
                :pc (cpu-pc cpu) :addr (cpu-pc cpu)
                :bank (cpu-rom-bank cpu) :value op :cycles-run 4)))
      (setf (gbc-last-stop m) ev))))

(defmethod gbc-step-frame ((m mock-gbc-machine))
  (let ((cpu (%mock-cpu m)))
    (incf (cpu-frame-count cpu))
    (incf (cpu-total-cycles cpu) 140448)
    (setf (cpu-ly cpu) 144
          (cpu-af cpu) (logior (ash (logand (1+ (cpu-a cpu)) #xFF) 8) (cpu-f cpu))
          (aref (%mock-bus m) #xC000) (logand (cpu-frame-count cpu) #xFF)
          (aref (%mock-wram m) 0) (logand (cpu-frame-count cpu) #xFF))
    (%mock-repaint-fb m)
    (let* ((bp (%mock-find-bp m (cpu-pc cpu)))
           (ev (make-gbc-stop-event
                :reason (if bp :breakpoint :frame)
                :bp-id (if bp (bp-id bp) -1)
                :pc (cpu-pc cpu) :addr (cpu-pc cpu)
                :bank (cpu-rom-bank cpu) :cycles-run 140448)))
      (setf (gbc-last-stop m) ev))))

(defmethod gbc-step-frames ((m mock-gbc-machine) count)
  (let ((ev (make-gbc-stop-event :reason :frame)))
    (dotimes (i (max 0 count) ev)
      (setf ev (gbc-step-frame m))
      (when (member (stop-reason ev) '(:breakpoint :watchpoint-read :watchpoint-write :error))
        (return ev)))))

(defmethod gbc-step-scanline ((m mock-gbc-machine))
  (let ((cpu (%mock-cpu m)))
    (setf (cpu-ly cpu) (mod (1+ (cpu-ly cpu)) 154))
    (incf (cpu-total-cycles cpu) 912)
    (setf (gbc-last-stop m)
          (make-gbc-stop-event :reason :scanline :pc (cpu-pc cpu) :cycles-run 912))))

(defmethod gbc-run-until-break ((m mock-gbc-machine) &key (max-cycles 702240))
  (let ((ran 0))
    (loop while (< ran max-cycles) do
      (let ((ev (gbc-step-instruction m)))
        (incf ran (stop-cycles-run ev))
        (when (eq (stop-reason ev) :breakpoint)
          (return-from gbc-run-until-break ev))))
    (setf (gbc-last-stop m)
          (make-gbc-stop-event :reason :cycle-limit :pc (cpu-pc (%mock-cpu m)) :cycles-run ran))))

(defmethod gbc-key-mask ((m mock-gbc-machine)) (%mock-key-mask m))
(defmethod (setf gbc-key-mask) (mask (m mock-gbc-machine))
  (setf (%mock-key-mask m) (logand mask #xFF)))

(defmethod gbc-snapshot-cpu ((m mock-gbc-machine))
  (copy-gbc-cpu-state (%mock-cpu m)))

(defmethod gbc-read-u8 ((m mock-gbc-machine) address)
  (aref (%mock-bus m) (logand address #xFFFF)))

(defmethod gbc-write-u8 ((m mock-gbc-machine) address value)
  (let ((a (logand address #xFFFF))
        (v (logand value #xFF)))
    (setf (aref (%mock-bus m) a) v)
    (when (< a (length (%mock-rom m)))
      (setf (aref (%mock-rom m) a) v))
    (when (<= #xFE00 a #xFE9F)
      (setf (aref (%mock-oam m) (- a #xFE00)) v))
    (when (<= #xC000 a #xDFFF)
      (setf (aref (%mock-wram m) (- a #xC000)) v))
    (when (and (%mock-vram-prov-active m) (<= #x8000 a #x97FF))
      (let* ((vbank (logand (cpu-vram-bank (%mock-cpu m)) 1))
             (tidx (ash (- a #x8000) -4))
             (slot (+ (* vbank 384) tidx))
             (pc (cpu-pc (%mock-cpu m))))
        (setf (aref (%mock-vram-prov m) slot)
              (list :valid-p t :kind :cpu :pc pc
                    :rom-bank (if (< pc #x4000) 0 (cpu-rom-bank (%mock-cpu m)))
                    :dma-src 0))))
    v))

(defmethod gbc-vram-prov-start ((m mock-gbc-machine))
  (setf (%mock-vram-prov-active m) t))

(defmethod gbc-vram-prov-stop ((m mock-gbc-machine))
  (setf (%mock-vram-prov-active m) nil))

(defmethod gbc-vram-prov-reset ((m mock-gbc-machine))
  (fill (%mock-vram-prov m) nil)
  (values))

(defmethod gbc-vram-prov-active-p ((m mock-gbc-machine))
  (%mock-vram-prov-active m))

(defmethod gbc-vram-prov-record-mock ((m mock-gbc-machine) vram-bank tile-index
                                      &key (kind :cpu) (pc #x0150) (rom-bank 0) (dma-src 0))
  (when (and (integerp vram-bank) (<= 0 vram-bank 1)
             (integerp tile-index) (<= 0 tile-index 383))
    (let ((entry (list :valid-p t :kind kind
                       :pc (logand pc #xFFFF)
                       :rom-bank (logand rom-bank #xFFFF)
                       :dma-src (logand dma-src #xFFFF))))
      (setf (aref (%mock-vram-prov m) (+ (* vram-bank 384) tile-index)) entry)
      entry)))

(defmethod gbc-vram-prov-entry ((m mock-gbc-machine) vram-bank tile-index)
  (if (and (integerp vram-bank) (<= 0 vram-bank 1)
           (integerp tile-index) (<= 0 tile-index 383))
      (or (aref (%mock-vram-prov m) (+ (* vram-bank 384) tile-index))
          (list :valid-p nil :kind :none :pc 0 :rom-bank 0 :dma-src 0))
      (list :valid-p nil :kind :none :pc 0 :rom-bank 0 :dma-src 0)))

(defun %mock-region-vec (m region)
  (ecase region
    (:bus (%mock-bus m))
    (:rom (%mock-rom m))
    (:wram (%mock-wram m))
    (:vram (%mock-vram m))
    (:oam (%mock-oam m))
    (:hram (%mock-bus m))
    (:io (%mock-bus m))
    (:cart-ram (%mock-wram m))
    (:bgp (%mock-bgp m))
    (:obp (%mock-obp m))))

(defmethod gbc-region-size ((m mock-gbc-machine) region)
  (case region
    (:hram 127)
    (:io 128)
    (otherwise (length (%mock-region-vec m region)))))

(defmethod gbc-read-region ((m mock-gbc-machine) region offset length)
  (let* ((base (case region (:hram #xFF80) (:io #xFF00) (otherwise 0)))
         (vec (%mock-region-vec m region))
         (max-len (max 0 (- (gbc-region-size m region) offset)))
         (n (min length max-len))
         (out (make-array n :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace out vec :start2 (+ base offset) :end2 (+ base offset n))
    out))

(defmethod gbc-write-region ((m mock-gbc-machine) region offset octets)
  (let* ((base (case region (:hram #xFF80) (:io #xFF00) (otherwise 0)))
         (vec (%mock-region-vec m region))
         (max-len (max 0 (- (gbc-region-size m region) offset)))
         (n (min (length octets) max-len)))
    (replace vec octets :start1 (+ base offset) :end1 (+ base offset n) :end2 n)
    (when (and (eq region :rom) (< offset #x8000))
      (let ((bn (min n (- #x8000 offset))))
        (replace (%mock-bus m) octets :start1 offset :end1 (+ offset bn) :end2 bn)))
    n))

(defmethod gbc-framebuffer-octets ((m mock-gbc-machine))
  (%mock-fb m))

(defun %pure-lisp-blit-bgra (src-octets src-w src-h canvas dst-x dst-y scale)
  "Pure-Lisp clipped integer-scaled BGRA8888 blit into a Generix RGBA-CANVAS (0 B consing)."
  (declare (type (simple-array (unsigned-byte 8) (*)) src-octets)
           (type fixnum src-w src-h dst-x dst-y scale)
           (optimize (speed 3) (safety 0)))
  (let* ((sap (generix.canvas::canvas-sap canvas))
         (cw (generix.canvas::canvas-width canvas))
         (ch (generix.canvas::canvas-height canvas))
         (sc (max 1 scale)))
    (declare (type fixnum cw ch sc))
    (multiple-value-bind (cx0 cy0 cx1 cy1) (generix.canvas::%clip-bounds canvas)
      (declare (type fixnum cx0 cy0 cx1 cy1))
      (let* ((x0 (max 0 cx0 dst-x))
             (y0 (max 0 cy0 dst-y))
             (x1 (min cw cx1 (+ dst-x (* src-w sc))))
             (y1 (min ch cy1 (+ dst-y (* src-h sc)))))
        (declare (type fixnum x0 y0 x1 y1))
        (loop for py fixnum from y0 below y1
              for sy fixnum = (truncate (- py dst-y) sc)
              for src-row fixnum = (* sy src-w 4)
              for dst-row fixnum = (* py cw 4)
              do (loop for px fixnum from x0 below x1
                       for sx fixnum = (truncate (- px dst-x) sc)
                       for si fixnum = (+ src-row (* sx 4))
                       for di fixnum = (+ dst-row (* px 4))
                       do (setf (sb-sys:sap-ref-8 sap (+ di 0)) (aref src-octets (+ si 0))
                                (sb-sys:sap-ref-8 sap (+ di 1)) (aref src-octets (+ si 1))
                                (sb-sys:sap-ref-8 sap (+ di 2)) (aref src-octets (+ si 2))
                                (sb-sys:sap-ref-8 sap (+ di 3)) (aref src-octets (+ si 3)))))))))

(defmethod gbc-blit-screen ((m mock-gbc-machine) canvas x y scale)
  (%pure-lisp-blit-bgra (%mock-fb m) +gbc-screen-width+ +gbc-screen-height+ canvas x y scale))

(defmethod gbc-render-tileset ((m mock-gbc-machine) &key (palette-mode :auto) (palette-index 0))
  (declare (ignore palette-mode palette-index))
  (let ((out (make-array (* +gbc-tileset-width+ +gbc-tileset-height+ 4)
                         :element-type '(unsigned-byte 8) :initial-element #xFF)))
    (dotimes (y +gbc-tileset-height+)
      (dotimes (x +gbc-tileset-width+)
        (let* ((idx (* (+ (* y +gbc-tileset-width+) x) 4))
               (tx (ash x -3)) (ty (ash y -3))
               (shade (if (evenp (+ tx ty)) #x38 #x70)))
          (setf (aref out (+ idx 0)) shade
                (aref out (+ idx 1)) (if (>= x 128) (+ shade #x20) shade)
                (aref out (+ idx 2)) (if (< x 128) (+ shade #x30) shade)
                (aref out (+ idx 3)) #xFF))))
    out))

(defmethod gbc-render-tilemap ((m mock-gbc-machine) &key (palette-mode :auto) (palette-index 0)
                                                      (map-select :auto) (tileset-select :auto))
  (declare (ignore palette-mode palette-index map-select tileset-select))
  (let ((out (make-array (* +gbc-tilemap-width+ +gbc-tilemap-height+ 4)
                         :element-type '(unsigned-byte 8) :initial-element #xFF)))
    (dotimes (y +gbc-tilemap-height+)
      (dotimes (x +gbc-tilemap-width+)
        (let* ((idx (* (+ (* y +gbc-tilemap-width+) x) 4))
               (shade (if (evenp (+ (ash x -3) (ash y -3))) #x28 #x50)))
          (setf (aref out (+ idx 0)) (+ shade #x20)
                (aref out (+ idx 1)) shade
                (aref out (+ idx 2)) shade
                (aref out (+ idx 3)) #xFF))))
    out))

(defmethod gbc-oam-entries ((m mock-gbc-machine))
  (let ((oam (%mock-oam m))
        (h (if (logbitp 2 (cpu-lcdc (%mock-cpu m))) 16 8)))
    (loop for i from 0 below +gbc-oam-count+
          for base = (* i 4)
          collect (make-instance 'gbc-oam-sprite
                                 :index i
                                 :y (aref oam (+ base 0))
                                 :x (aref oam (+ base 1))
                                 :tile (aref oam (+ base 2))
                                 :flags (aref oam (+ base 3))
                                 :height h
                                 :obscured-p nil
                                 :oam-addr (+ #xFE00 base)))))

(defmethod gbc-palettes ((m mock-gbc-machine))
  (flet ((extract (raw kind)
           (loop for p from 0 below 8
                 for rgb555 = (make-array 4 :initial-element 0)
                 for bgra = (make-array 4 :initial-element #xFF000000)
                 do (dotimes (c 4)
                      (let* ((off (+ (* p 8) (* c 2)))
                             (val (logior (aref raw off) (ash (aref raw (1+ off)) 8))))
                        (setf (aref rgb555 c) val
                              (aref bgra c) (%rgb555->bgra32 val))))
                 collect (make-instance 'gbc-palette :kind kind :index p
                                        :colors-rgb555 rgb555 :colors-bgra bgra))))
    (values (extract (%mock-bgp m) :bg)
            (extract (%mock-obp m) :obj))))

(defmethod gbc-add-breakpoint ((m mock-gbc-machine) address &key (bank -1) symbol-name)
  (let ((bp (make-instance 'gbc-breakpoint
                           :id (prog1 (%mock-next-bp-id m) (incf (%mock-next-bp-id m)))
                           :kind :exec :address (logand address #xFFFF)
                           :bank bank :symbol-name symbol-name)))
    (push bp (%machine-breakpoints m))
    bp))

(defmethod gbc-remove-breakpoint ((m mock-gbc-machine) id)
  (setf (%machine-breakpoints m) (remove id (%machine-breakpoints m) :key #'bp-id))
  t)

(defmethod gbc-clear-breakpoints ((m mock-gbc-machine))
  (setf (%machine-breakpoints m) nil)
  t)

(defmethod gbc-add-watchpoint ((m mock-gbc-machine) address &key (length 1) (flags '(:write)) symbol-name)
  (let ((wp (make-instance 'gbc-breakpoint
                           :id (prog1 (%mock-next-bp-id m) (incf (%mock-next-bp-id m)))
                           :kind :watch :address (logand address #xFFFF)
                           :length (max 1 length) :flags flags :symbol-name symbol-name)))
    (push wp (%machine-watchpoints m))
    wp))

(defmethod gbc-remove-watchpoint ((m mock-gbc-machine) id)
  (setf (%machine-watchpoints m) (remove id (%machine-watchpoints m) :key #'bp-id))
  t)

(defmethod gbc-clear-watchpoints ((m mock-gbc-machine))
  (setf (%machine-watchpoints m) nil)
  t)

(defmethod gbc-save-state ((m mock-gbc-machine) slot-name)
  (let* ((key (string slot-name))
         (snap (list (copy-gbc-cpu-state (%mock-cpu m))
                     (copy-seq (%mock-bus m))
                     (copy-seq (%mock-wram m))
                     (copy-seq (%mock-vram m))
                     (copy-seq (%mock-oam m))))
         (slot (make-instance 'gbc-save-slot
                              :name key :bytes snap
                              :frame-count (cpu-frame-count (%mock-cpu m)))))
    (setf (gethash key (%machine-save-slots m)) slot)
    slot))

(defmethod gbc-load-state ((m mock-gbc-machine) slot-name)
  (let* ((key (string slot-name))
         (slot (gethash key (%machine-save-slots m))))
    (unless slot (error "No save slot named ~S" key))
    (destructuring-bind (cpu bus wram vram oam) (slot-bytes slot)
      (setf (%mock-cpu m) (copy-gbc-cpu-state cpu))
      (replace (%mock-bus m) bus)
      (replace (%mock-wram m) wram)
      (replace (%mock-vram m) vram)
      (replace (%mock-oam m) oam)
      (%mock-repaint-fb m))
    slot))

(defmethod gbc-save-state-file ((m mock-gbc-machine) path)
  (with-open-file (out path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (write-sequence (%mock-wram m) out))
  t)

(defmethod gbc-load-state-file ((m mock-gbc-machine) path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (read-sequence (%mock-wram m) in))
  t)

(defmethod gbc-exec-debugger-cmd ((m mock-gbc-machine) command)
  (format nil "[mock-debugger] ~A -> PC=$~4,'0X AF=$~4,'0X~%"
          command (cpu-pc (%mock-cpu m)) (cpu-af (%mock-cpu m))))

(defmethod gbc-drain-log ((m mock-gbc-machine))
  (prog1 (%mock-log m) (setf (%mock-log m) "")))
