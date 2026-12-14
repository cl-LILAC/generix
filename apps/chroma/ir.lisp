;;;; CHROMA Shared IR, Hardware Register Constants, and Expression Evaluator.
;;;; Locked contract file shared by all 4 Phase 2A parallel tracks.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Game Boy Color Hardware Register & Memory Map Constants
;;; ---------------------------------------------------------------------------

;; Joypad & Serial
(defconstant +rJOYP+  #xFF00)
(defconstant +rSB+    #xFF01)
(defconstant +rSC+    #xFF02)

;; Timer
(defconstant +rDIV+   #xFF04)
(defconstant +rTIMA+  #xFF05)
(defconstant +rTMA+   #xFF06)
(defconstant +rTAC+   #xFF07)
(defconstant +rIF+    #xFF0F)

;; APU
(defconstant +rNR10+  #xFF10)
(defconstant +rNR11+  #xFF11)
(defconstant +rNR12+  #xFF12)
(defconstant +rNR13+  #xFF13)
(defconstant +rNR14+  #xFF14)
(defconstant +rNR21+  #xFF16)
(defconstant +rNR22+  #xFF17)
(defconstant +rNR23+  #xFF18)
(defconstant +rNR24+  #xFF19)
(defconstant +rNR30+  #xFF1A)
(defconstant +rNR31+  #xFF1B)
(defconstant +rNR32+  #xFF1C)
(defconstant +rNR33+  #xFF1D)
(defconstant +rNR34+  #xFF1E)
(defconstant +rNR41+  #xFF20)
(defconstant +rNR42+  #xFF21)
(defconstant +rNR43+  #xFF22)
(defconstant +rNR44+  #xFF23)
(defconstant +rNR50+  #xFF24)
(defconstant +rNR51+  #xFF25)
(defconstant +rNR52+  #xFF26)

;; PPU & DMA
(defconstant +rLCDC+  #xFF40)
(defconstant +rSTAT+  #xFF41)
(defconstant +rSCY+   #xFF42)
(defconstant +rSCX+   #xFF43)
(defconstant +rLY+    #xFF44)
(defconstant +rLYC+   #xFF45)
(defconstant +rDMA+   #xFF46)
(defconstant +rBGP+   #xFF47)
(defconstant +rOBP0+  #xFF48)
(defconstant +rOBP1+  #xFF49)
(defconstant +rWY+    #xFF4A)
(defconstant +rWX+    #xFF4B)

;; CGB Registers
(defconstant +rKEY1+  #xFF4D)
(defconstant +rVBK+   #xFF4F)
(defconstant +rHDMA1+ #xFF51)
(defconstant +rHDMA2+ #xFF52)
(defconstant +rHDMA3+ #xFF53)
(defconstant +rHDMA4+ #xFF54)
(defconstant +rHDMA5+ #xFF55)
(defconstant +rRP+    #xFF56)
(defconstant +rBCPS+  #xFF68)
(defconstant +rBCPD+  #xFF69)
(defconstant +rOCPS+  #xFF6A)
(defconstant +rOCPD+  #xFF6B)
(defconstant +rOPRI+  #xFF6C)
(defconstant +rSVBK+  #xFF70)
(defconstant +rIE+    #xFFFF)

;; Memory Map Bases
(defconstant +rom0-base+  #x0000)
(defconstant +romx-base+  #x4000)
(defconstant +vram-tiles+ #x8000)
(defconstant +vram-map0+  #x9800)
(defconstant +vram-map1+  #x9C00)
(defconstant +sram-base+  #xA000)
(defconstant +wram0-base+ #xC000)
(defconstant +wramx-base+ #xD000)
(defconstant +oam-base+   #xFE00)
(defconstant +hram-base+  #xFF80)

;; MBC5 Control Registers
(defconstant +mbc5-ram-enable+  #x0000)
(defconstant +mbc5-rom-bank-lo+ #x2000)
(defconstant +mbc5-rom-bank-hi+ #x3000)
(defconstant +mbc5-ram-bank+    #x4000)

;; Interrupt Vectors
(defconstant +vec-vblank+ #x0040)
(defconstant +vec-stat+   #x0048)
(defconstant +vec-timer+  #x0050)
(defconstant +vec-serial+ #x0058)
(defconstant +vec-joypad+ #x0060)

;; Official 48-byte Nintendo logo required at $0104..$0133 for boot ROM verification
(defparameter +nintendo-logo-bytes+
  #(#xCE #xED #x66 #x66 #xCC #x0D #x00 #x0B #x03 #x73 #x00 #x83 #x00 #x0C #x00 #x0D
    #x00 #x08 #x11 #x1F #x88 #x89 #x00 #x0E #xDC #xCC #x6E #xE6 #xDD #xDD #xD9 #x99
    #xBB #xBB #x67 #x63 #x6E #x0E #xEC #xCC #xDD #xDC #x99 #x9F #xBB #xB9 #x33 #x3E))

;;; ---------------------------------------------------------------------------
;;; 2. Conditions
;;; ---------------------------------------------------------------------------

(define-condition chroma-error (simple-error) ())
(define-condition chroma-assembly-error (chroma-error) ())
(define-condition chroma-link-error (chroma-error) ())

;;; ---------------------------------------------------------------------------
;;; 3. IR Structs & Classes
;;; ---------------------------------------------------------------------------

(defun normalize-symbol-name (name)
  "Normalize a CHROMA label/section/symbol designator into a canonical string."
  (etypecase name
    (string name)
    (symbol (symbol-name name))))

(defstruct (chroma-fixup (:conc-name fixup-))
  ;; :u8, :u16, :s8-rel (JR relative to PC after instruction), :ff00+n (LDH), :bank
  (kind :u16 :type keyword)
  (offset 1 :type fixnum)       ; byte offset inside this instruction/word
  (expr nil)                    ; expression tree or symbol name
  (origin-delta 0 :type fixnum)) ; for :s8-rel, bytes from item start to PC-after-insn (typically 2)

(defstruct (chroma-label (:conc-name label-))
  (name "" :type string)
  (local-p nil :type boolean)
  (parent nil))

(defstruct (chroma-insn (:conc-name insn-))
  (op nil)
  (operands nil :type list)
  (bytes #() :type simple-vector)
  (size 1 :type fixnum)
  (cycles 4 :type fixnum)
  (fixup nil)                   ; NIL or CHROMA-FIXUP
  (asm-text "" :type string))

(defstruct (chroma-bytes (:conc-name bytes-))
  (data #() :type (simple-array (unsigned-byte 8) (*))))

(defstruct (chroma-word (:conc-name word-))
  (expr nil))

(defstruct (chroma-space (:conc-name space-))
  (count 0 :type fixnum)
  (fill 0 :type (unsigned-byte 8)))

(defstruct (chroma-align (:conc-name align-))
  (boundary 1 :type fixnum)
  (fill 0 :type (unsigned-byte 8)))

(defstruct (chroma-symbol-entry (:conc-name csym-))
  (name "" :type string)
  (bank 0 :type fixnum)
  (address 0 :type fixnum)
  (section nil)
  (kind :label :type keyword))

(defclass chroma-palette-asset ()
  ((name          :initarg :name          :initform ""   :reader palette-asset-name)
   (kind          :initarg :kind          :initform :bg  :reader palette-asset-kind)
   (index         :initarg :index         :initform 0    :reader palette-asset-index)
   (colors-rgb555 :initarg :colors-rgb555 :initform #()  :reader palette-asset-colors-rgb555)
   (label         :initarg :label         :initform nil  :reader palette-asset-label)))

(defclass chroma-tile-asset ()
  ((name  :initarg :name  :initform ""  :reader tile-asset-name)
   (bytes :initarg :bytes :initform #() :reader tile-asset-bytes)
   (count :initarg :count :initform 0   :reader tile-asset-count)
   (label :initarg :label :initform nil :reader tile-asset-label)))

(defclass chroma-metasprite-asset ()
  ((name    :initarg :name    :initform ""  :reader metasprite-asset-name)
   (entries :initarg :entries :initform nil :reader metasprite-asset-entries)
   (label   :initarg :label   :initform nil :reader metasprite-asset-label)))

(defclass chroma-blob-asset ()
  ((name  :initarg :name  :initform ""  :reader blob-asset-name)
   (bytes :initarg :bytes :initform #() :reader blob-asset-bytes)
   (label :initarg :label :initform nil :reader blob-asset-label)
   (bank  :initarg :bank  :initform nil :accessor blob-asset-bank)))

(defclass chroma-sfx-asset ()
  ((name    :initarg :name    :initform ""  :reader sfx-asset-name)
   (channel :initarg :channel :initform :ch1 :reader sfx-asset-channel)
   (regs    :initarg :regs    :initform #() :reader sfx-asset-regs)
   (label   :initarg :label   :initform nil :reader sfx-asset-label)))

(defclass chroma-song-asset ()
  ((name          :initarg :name          :initform ""  :reader song-asset-name)
   (title         :initarg :title         :initform ""  :reader song-asset-title)
   (artist        :initarg :artist        :initform ""  :reader song-asset-artist)
   (ticks-per-row :initarg :ticks-per-row :initform 6   :reader song-asset-ticks-per-row)
   (patterns      :initarg :patterns      :initform nil :reader song-asset-patterns)
   (orders        :initarg :orders        :initform nil :reader song-asset-orders)
   (instruments   :initarg :instruments   :initform nil :reader song-asset-instruments)
   (waves         :initarg :waves         :initform nil :reader song-asset-waves)
   (label         :initarg :label         :initform nil :reader song-asset-label)))

(defclass chroma-scene-asset ()
  ((name            :initarg :name            :initform ""  :reader scene-name)
   (width           :initarg :width           :initform 20  :reader scene-width)
   (height          :initarg :height          :initform 18  :reader scene-height)
   (tiles           :initarg :tiles           :initform #() :accessor scene-tiles)
   (collision       :initarg :collision       :initform #() :accessor scene-collision)
   (actors          :initarg :actors          :initform nil :accessor scene-actors)
   (triggers        :initarg :triggers        :initform nil :accessor scene-triggers)
   (dialogs         :initarg :dialogs         :initform nil :accessor scene-dialogs)
   (exits           :initarg :exits           :initform nil :accessor scene-exits)
   (label           :initarg :label           :initform nil :reader scene-label)
   (collision-label :initarg :collision-label :initform nil :reader scene-collision-label)))

(defclass chroma-section ()
  ((name             :initarg :name          :initform "UNNAMED" :reader section-name)
   ;; :rom0, :romx, :wram0, :wramx, :hram, :vram0, :vram1, :sram
   (kind             :initarg :kind          :initform :rom0     :reader section-kind)
   (bank             :initarg :bank          :initform nil       :accessor section-bank)
   (fixed-address    :initarg :fixed-address :initform nil       :accessor section-fixed-address)
   (align            :initarg :align         :initform 1         :accessor section-align)
   (items            :initarg :items         :initform (make-array 16 :adjustable t :fill-pointer 0)
                                                                 :accessor section-items)
   (resolved-bank    :initform 0             :accessor section-resolved-bank)
   (resolved-address :initform 0             :accessor section-resolved-address)
   (byte-length      :initform 0             :accessor section-byte-length)
   (slot-capacity    :initform 0             :accessor section-slot-capacity)
   (source-form      :initarg :source-form   :initform nil       :accessor section-source-form)
   (metadata         :initarg :metadata      :initform nil       :accessor section-metadata)))

(defun make-chroma-section (name &key (kind :rom0) bank fixed-address (align 1) source-form metadata)
  (make-instance 'chroma-section
                 :name (normalize-symbol-name name)
                 :kind kind
                 :bank bank
                 :fixed-address fixed-address
                 :align (max 1 align)
                 :source-form source-form
                 :metadata metadata))

(defclass chroma-program ()
  ((name            :initarg :name     :initform "CHROMA"   :accessor program-name)
   (title           :initarg :title    :initform "CHROMA"   :accessor program-title)
   ;; :cgb-only ($C0), :cgb-compat ($80), :dmg ($00)
   (cgb-mode        :initarg :cgb-mode :initform :cgb-only  :accessor program-cgb-mode)
   ;; :rom-only, :mbc1, :mbc3, :mbc5, :mbc5+ram, :mbc5+ram+battery
   (mbc             :initarg :mbc      :initform :mbc5      :accessor program-mbc)
   ;; 0, 8192, 32768, 131072
   (ram-size        :initarg :ram-size :initform 0          :accessor program-ram-size)
   (sections        :initform nil      :accessor program-sections)
   (symbols         :initform (make-hash-table :test #'equal) :accessor program-symbols)
   (placements      :initform nil      :accessor program-placements)
   (rom-octets      :initform nil      :accessor program-rom-octets)
   (sym-text        :initform ""       :accessor program-sym-text)
   (symbol-table    :initform nil      :accessor program-symbol-table)
   (palettes        :initform nil      :accessor program-palettes)
   (tiles           :initform nil      :accessor program-tiles)
   (metasprites     :initform nil      :accessor program-metasprites)
   (blobs           :initform nil      :accessor program-blobs)
   (structs         :initform nil      :accessor program-structs)
   (entities        :initform nil      :accessor program-entities)
   (vblank-queues   :initform nil      :accessor program-vblank-queues)
   (far-trampolines :initform nil      :accessor program-far-trampolines)
   (sfx             :initform nil      :accessor program-sfx)
   (songs           :initform nil      :accessor program-songs)
   (scenes          :initform nil      :accessor program-scenes)
   (bank-usage      :initform nil      :accessor program-bank-usage)
   (compile-time-ms :initform 0.0d0    :accessor program-compile-time-ms)
   (last-parent-lbl :initform nil      :accessor %program-last-parent-label)
   (list-tails      :initform (make-hash-table :test #'eq) :reader %program-list-tails)
   (section-map     :initform (make-hash-table :test #'equal) :reader %program-section-map)))

(defun %program-append-slot (program slot-name item)
  "Append ITEM to the end of SLOT-NAME on PROGRAM in O(1) time via tail tracking."
  (let* ((cell (list item))
         (cur (slot-value program slot-name))
         (tails (%program-list-tails program))
         (tail (gethash slot-name tails)))
    (cond
      ((null cur)
       (setf (slot-value program slot-name) cell
             (gethash slot-name tails) cell))
      ((and (consp tail) (null (cdr tail)))
       (setf (cdr tail) cell
             (gethash slot-name tails) cell))
      (t
       (let ((last-cell (last cur)))
         (setf (cdr last-cell) cell
               (gethash slot-name tails) cell))))
    item))

(defmethod (setf program-sections) :after (val (prog chroma-program))
  (declare (ignore val))
  (remhash 'sections (%program-list-tails prog))
  (clrhash (%program-section-map prog)))

(defmethod (setf program-palettes) :after (val (prog chroma-program))
  (declare (ignore val))
  (remhash 'palettes (%program-list-tails prog)))

(defmethod (setf program-tiles) :after (val (prog chroma-program))
  (declare (ignore val))
  (remhash 'tiles (%program-list-tails prog)))

(defmethod (setf program-metasprites) :after (val (prog chroma-program))
  (declare (ignore val))
  (remhash 'metasprites (%program-list-tails prog)))

(defmethod (setf program-blobs) :after (val (prog chroma-program))
  (declare (ignore val))
  (remhash 'blobs (%program-list-tails prog)))

(defvar *current-entity-schema* nil
  "Dynamically bound CHROMA-ENTITY-SCHEMA while compiling a DEFENTITY state body.")

(defvar *current-program* nil
  "Dynamically bound CHROMA-PROGRAM being constructed.")

(defvar *current-section* nil
  "Dynamically bound CHROMA-SECTION receiving emitted items.")

(defvar *chroma-programs* (make-hash-table :test #'equal)
  "Registry of named CHROMA program builders (name -> builder thunk or chroma-program).")

(defvar *active-chroma-program* nil
  "Most recently compiled/loaded CHROMA-PROGRAM in Generix GBC Studio.")

(defun make-chroma-program (name &key title (cgb-mode :cgb-only) (mbc :mbc5) (ram-size 0))
  (let ((n (normalize-symbol-name name)))
    (make-instance 'chroma-program
                   :name n
                   :title (or title (subseq n 0 (min 15 (length n))))
                   :cgb-mode cgb-mode
                   :mbc mbc
                   :ram-size ram-size)))

(defun register-chroma-program (name builder-fn)
  (setf (gethash (string-upcase (normalize-symbol-name name)) *chroma-programs*) builder-fn)
  name)

(defun find-chroma-program (name)
  (gethash (string-upcase (normalize-symbol-name name)) *chroma-programs*))

(defun list-chroma-programs ()
  (sort (loop for k being the hash-keys of *chroma-programs* collect k) #'string-lessp))

(defun find-section (name &optional (program *current-program*))
  (unless program (error 'chroma-error :format-control "No active CHROMA program."))
  (let* ((target (normalize-symbol-name name))
         (smap (%program-section-map program)))
    (or (gethash target smap)
        (let ((found (find target (program-sections program) :key #'section-name :test #'string=)))
          (when found (setf (gethash target smap) found))
          found))))

(defun in-section (name &key (kind :rom0) bank fixed-address (align 1) source-form metadata
                             (program *current-program*))
  "Select or create section NAME in PROGRAM and bind it as *CURRENT-SECTION*."
  (unless program (error 'chroma-error :format-control "No active CHROMA program."))
  (let ((existing (find-section name program)))
    (cond
      (existing
       (setf *current-section* existing))
      (t
       (let ((sec (make-chroma-section name :kind kind :bank bank
                                            :fixed-address fixed-address
                                            :align align
                                            :source-form source-form
                                            :metadata metadata)))
         (%program-append-slot program 'sections sec)
         (setf (gethash (section-name sec) (%program-section-map program)) sec
               *current-section* sec))))))

(defmacro with-section ((name &rest keys) &body body)
  "Create or select section NAME for the dynamic extent of BODY."
  `(let ((*current-section* (in-section ,name ,@keys)))
     ,@body
     *current-section*))

(defmacro with-chroma-program ((var name &rest keys) &body body)
  "Construct a CHROMA-PROGRAM bound to VAR and *CURRENT-PROGRAM* across BODY."
  `(let* ((,var (make-chroma-program ,name ,@keys))
          (*current-program* ,var)
          (*current-section* nil))
     ,@body
     ,var))

(defun emit-item (item &optional (section *current-section*))
  "Append an IR item to SECTION."
  (unless section
    (error 'chroma-assembly-error :format-control "No active CHROMA section for emitting ~S."
                                  :format-arguments (list item)))
  (vector-push-extend item (section-items section))
  item)

;;; ---------------------------------------------------------------------------
;;; 4. Symbolic Expression Evaluator (shared by Encoder & Linker)
;;; ---------------------------------------------------------------------------

(defun %lookup-symbol (name sym-table current-parent)
  (let* ((raw (normalize-symbol-name name))
         (qualified (if (and (> (length raw) 0)
                             (char= (char raw 0) #\.)
                             current-parent)
                        (concatenate 'string current-parent raw)
                        raw)))
    (or (gethash qualified sym-table)
        (gethash raw sym-table)
        ;; Case-insensitive fallback for Lisp-symbol ergonomics
        (loop for k being the hash-keys of sym-table using (hash-value v)
              when (or (string-equal k qualified) (string-equal k raw))
                return v))))

(defun eval-chroma-expr (expr sym-table &key current-address current-parent (allow-unresolved nil))
  "Evaluate a CHROMA constant/symbol expression against SYM-TABLE (hash-table of name -> CHROMA-SYMBOL-ENTRY).
Supports integers, label names (strings/symbols), local labels (\".loop\"), `:@` (current PC),
and compound forms: (+ a b ...), (- a b ...), (* a b), (/ a b), (mod a b),
(logand a b), (logior a b), (logxor a b), (ash a n),
(low x), (high x), (bank sym), (size-of section-name)."
  (labels ((ev (e)
             (cond
               ((integerp e) e)
               ((eq e :@)
                (or current-address
                    (if allow-unresolved (return-from eval-chroma-expr nil)
                        (error 'chroma-link-error :format-control "Current address :@ unavailable."))))
               ((or (stringp e) (and (symbolp e) (not (keywordp e))))
                (let ((entry (%lookup-symbol e sym-table current-parent)))
                  (if entry
                      (csym-address entry)
                      (if allow-unresolved
                          (return-from eval-chroma-expr nil)
                          (error 'chroma-link-error
                                 :format-control "Unresolved CHROMA symbol: ~A"
                                 :format-arguments (list e))))))
               ((consp e)
                (let ((op (car e))
                      (args (cdr e)))
                  (case op
                    ((+ cl:+) (reduce #'+ (mapcar #'ev args) :initial-value 0))
                    ((- cl:-) (if (= (length args) 1)
                                  (- (ev (first args)))
                                  (reduce #'- (mapcar #'ev args))))
                    ((* cl:*) (reduce #'* (mapcar #'ev args) :initial-value 1))
                    ((/ cl:/ truncate) (truncate (ev (first args)) (ev (second args))))
                    ((mod cl:mod) (mod (ev (first args)) (ev (second args))))
                    ((logand cl:logand &) (reduce #'logand (mapcar #'ev args)))
                    ((logior cl:logior \|) (reduce #'logior (mapcar #'ev args)))
                    ((logxor cl:logxor ^) (reduce #'logxor (mapcar #'ev args)))
                    ((ash cl:ash <<) (ash (ev (first args)) (ev (second args))))
                    ((>>) (ash (ev (first args)) (- (ev (second args)))))
                    ((low :low) (logand (ev (first args)) #xFF))
                    ((high :high) (logand (ash (ev (first args)) -8) #xFF))
                    ((bank :bank)
                     (let ((entry (%lookup-symbol (first args) sym-table current-parent)))
                       (if entry
                           (csym-bank entry)
                           (if allow-unresolved
                               (return-from eval-chroma-expr nil)
                               (error 'chroma-link-error
                                      :format-control "Unresolved symbol in (bank ~A)"
                                      :format-arguments (list (first args)))))))
                    (otherwise
                     (error 'chroma-link-error
                            :format-control "Unsupported CHROMA expression operator: ~S in ~S"
                            :format-arguments (list op e))))))
               (t
                (error 'chroma-link-error
                       :format-control "Invalid CHROMA expression: ~S"
                       :format-arguments (list e))))))
    (ev expr)))

;;; ---------------------------------------------------------------------------
;;; 5. Phase 2B Schema Registry (Typed Structs & GOAL SoA Entities)
;;; ---------------------------------------------------------------------------

(defstruct (chroma-field-schema (:conc-name field-))
  (name "" :type string)
  ;; :u8, :s8, :u16, :s16, :fixed8.8, :enum, :bits
  (type :u8 :type keyword)
  (offset 0 :type fixnum)
  (size 1 :type fixnum)
  (init 0)
  (enum-values nil :type list)   ; alist: ((:idle . 0) (:run . 1) ...)
  (bit-names nil :type list)     ; alist: ((:facing-left . 0) (:grounded . 1) ...)
  (label nil)                    ; global WRAM label for this field (or low-byte SoA array)
  (hi-label nil))                ; optional high-byte SoA array label for 16-bit entity fields

(defstruct (chroma-struct-schema (:conc-name struct-))
  (name "" :type string)
  (bank 0 :type fixnum)
  (base-label "" :type string)
  (fields nil :type list)
  (total-size 0 :type fixnum)
  (fixed-address nil))

(defstruct (chroma-state-schema (:conc-name state-))
  (name :idle :type keyword)
  (id 0 :type fixnum)
  (enter-label nil)
  (tick-label nil)
  (exit-label nil))

(defstruct (chroma-entity-schema (:conc-name entity-))
  (name "" :type string)
  (pool-size 8 :type fixnum)
  (bank 0 :type fixnum)
  (metasprite nil)
  (fields nil :type list)
  (states nil :type list)
  (soa-labels nil :type list)
  (init-label "" :type string)
  (spawn-label "" :type string)
  (despawn-label "" :type string)
  (go-state-label "" :type string)
  (tick-all-label "" :type string)
  (tick-table-label "" :type string))

(defun find-struct-schema (name &optional (program (or *current-program* *active-chroma-program*)))
  (when program
    (let ((key (normalize-symbol-name name)))
      (find key (program-structs program) :key #'struct-name :test #'string-equal))))

(defun find-entity-schema (name &optional (program (or *current-program* *active-chroma-program*)))
  (when program
    (let ((key (normalize-symbol-name name)))
      (find key (program-entities program) :key #'entity-name :test #'string-equal))))

(defun find-field-schema (schema field-name)
  (let ((key (normalize-symbol-name field-name))
        (fields (etypecase schema
                  (chroma-struct-schema (struct-fields schema))
                  (chroma-entity-schema (entity-fields schema)))))
    (find key fields :key #'field-name :test #'string-equal)))

(defun find-state-schema (entity-schema state-name)
  (let ((key (if (keywordp state-name)
                 state-name
                 (intern (string-upcase (normalize-symbol-name state-name)) :keyword))))
    (find key (entity-states entity-schema) :key #'state-name :test #'eq)))

(defun decode-field-value (field raw-int)
  "Decode RAW-INT (unsigned 8- or 16-bit integer) into its semantic Lisp value according to FIELD."
  (ecase (field-type field)
    (:u8 (logand raw-int #xFF))
    (:s8 (let ((b (logand raw-int #xFF)))
           (if (>= b 128) (- b 256) b)))
    (:u16 (logand raw-int #xFFFF))
    (:s16 (let ((w (logand raw-int #xFFFF)))
            (if (>= w 32768) (- w 65536) w)))
    (:fixed8.8
     (let* ((w (logand raw-int #xFFFF))
            (signed (if (>= w 32768) (- w 65536) w)))
       (/ (float signed 1.0d0) 256.0d0)))
    (:enum
     (let* ((b (logand raw-int #xFF))
            (pair (rassoc b (field-enum-values field))))
       (if pair (car pair) b)))
    (:bits
     (let ((b (logand raw-int #xFF)))
       (loop for (flag . bit) in (field-bit-names field)
             when (logbitp bit b) collect flag)))))

(defun encode-field-value (field value)
  "Encode semantic Lisp VALUE into an unsigned 8- or 16-bit integer according to FIELD."
  (ecase (field-type field)
    (:u8 (logand (truncate value) #xFF))
    (:s8 (logand (truncate value) #xFF))
    (:u16 (logand (truncate value) #xFFFF))
    (:s16 (logand (truncate value) #xFFFF))
    (:fixed8.8
     (let ((scaled (if (integerp value)
                       (if (> (abs value) 255) value (* value 256))
                       (round (* value 256.0d0)))))
       (logand scaled #xFFFF)))
    (:enum
     (cond
       ((integerp value) (logand value #xFF))
       (t
        (let* ((kw (if (keywordp value)
                       value
                       (intern (string-upcase (normalize-symbol-name value)) :keyword)))
               (pair (assoc kw (field-enum-values field))))
          (unless pair
            (error 'chroma-error :format-control "Unknown enum value ~S for field ~A (valid: ~S)"
                                 :format-arguments (list value (field-name field)
                                                         (mapcar #'car (field-enum-values field)))))
          (cdr pair)))))
    (:bits
     (cond
       ((integerp value) (logand value #xFF))
       ((listp value)
        (let ((mask 0))
          (dolist (flag value mask)
            (let* ((kw (if (keywordp flag)
                           flag
                           (intern (string-upcase (normalize-symbol-name flag)) :keyword)))
                   (pair (assoc kw (field-bit-names field))))
              (unless pair
                (error 'chroma-error :format-control "Unknown bitflag ~S for field ~A (valid: ~S)"
                                     :format-arguments (list flag (field-name field)
                                                             (mapcar #'car (field-bit-names field)))))
              (setf mask (logior mask (ash 1 (cdr pair))))))))
       ((or (keywordp value) (symbolp value) (stringp value))
        (encode-field-value field (list value)))
       (t (error 'chroma-error :format-control "Invalid bitfield value ~S" :format-arguments (list value)))))))

(defun find-scene-asset (name &optional (program *current-program*))
  (when program
    (let ((target (normalize-symbol-name name)))
      (find target (program-scenes program)
            :key #'scene-name :test #'string-equal))))
