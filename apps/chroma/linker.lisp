;;;; CHROMA Two-Pass Linker, MBC5 Bank Packer, Checksum Stamper & Live Patcher.
;;;;
;;;; Places fixed & floating sections across Game Boy Color memory regions
;;;; (ROM0, MBC5 ROMX banks 1..511, WRAM0, WRAMX 1..7, HRAM, VRAM0/1, SRAM),
;;;; resolves all CHROMA expressions and fixups, stamps Nintendo logo + header +
;;;; checksums, builds RGBDS `.sym` text + live `generix.gbc-studio:gbc-symbol-table`,
;;;; and supports slot-bounded incremental hot-patching via `try-patch-section`.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. ROM Size & Cartridge Header Constants
;;; ---------------------------------------------------------------------------

(defparameter +valid-rom-sizes+
  #(32768 65536 131072 262144 524288 1048576 2097152 4194304 8388608)
  "Valid power-of-two Game Boy / MBC5 ROM sizes in bytes (32 KiB .. 8 MiB).")

(defconstant +rom-bank-size+ 16384)
(defconstant +mbc5-max-romx-bank+ 511)
(defconstant +header-entry-start+ #x0100)
(defconstant +header-entry-end+   #x0104)
(defconstant +header-meta-start+  #x0104)
(defconstant +header-meta-end+    #x0150)

(defun valid-rom-size-bytes (min-bytes)
  "Return the smallest valid power-of-two GBC/MBC5 ROM size >= MIN-BYTES (32 KiB .. 8 MiB)."
  (let ((needed (max 0 min-bytes)))
    (loop for sz across +valid-rom-sizes+
          when (>= sz needed)
            return sz
          finally (error 'chroma-link-error
                         :format-control "ROM size ~D bytes exceeds MBC5 maximum of 8 MiB (8388608 bytes)."
                         :format-arguments (list needed)))))

(defun %rom-size-header-code (rom-bytes)
  (or (position rom-bytes +valid-rom-sizes+)
      (error 'chroma-link-error
             :format-control "Invalid ROM byte length ~D for header size code."
             :format-arguments (list rom-bytes))))

(defun %cgb-flag-byte (cgb-mode)
  (ecase cgb-mode
    (:cgb-only   #xC0)
    (:cgb-compat #x80)
    (:dmg        #x00)))

(defun %cartridge-type-byte (mbc)
  (ecase mbc
    (:rom-only         #x00)
    (:mbc1             #x01)
    (:mbc3             #x11)
    (:mbc5             #x19)
    (:mbc5+ram         #x1A)
    (:mbc5+ram+battery #x1B)))

(defun %ram-size-header-code (ram-size)
  (case ram-size
    ((nil 0)  #x00)
    (8192     #x02)
    (32768    #x03)
    (131072   #x04)
    (65536    #x05)
    (otherwise
     (error 'chroma-link-error
            :format-control "Unsupported cartridge RAM size: ~S (expected 0, 8192, 32768, or 131072)."
            :format-arguments (list ram-size)))))

(defun compute-header-checksum (rom)
  "Compute the exact 8-bit Game Boy cartridge header complement checksum over $0134..$014C."
  (let ((checksum 0))
    (loop for addr from #x0134 to #x014C
          do (setf checksum (logand (- checksum (aref rom addr) 1) #xFF)))
    checksum))

(defun compute-global-checksum (rom)
  "Compute the exact 16-bit Game Boy global ROM checksum (sum of all bytes except $014E..$014F)."
  (let ((sum 0)
        (len (length rom)))
    (loop for i from 0 below len
          unless (or (= i #x014E) (= i #x014F))
            do (setf sum (logand (+ sum (aref rom i)) #xFFFF)))
    sum))

(defun %stamp-cartridge-header (rom program)
  "Write Nintendo logo, title, CGB flag, cartridge type, ROM/RAM sizes, and checksums to $0104..$014F."
  ;; $0104..$0133: 48-byte Nintendo logo
  (loop for i from 0 below 48
        do (setf (aref rom (+ #x0104 i)) (aref +nintendo-logo-bytes+ i)))
  ;; $0134..$0142: uppercase ASCII title (15 bytes, zero-padded)
  (let* ((raw-title (string-upcase (or (program-title program) "")))
         (tlen (min 15 (length raw-title))))
    (loop for i from 0 below 15
          do (setf (aref rom (+ #x0134 i))
                   (if (< i tlen)
                       (let ((code (char-code (char raw-title i))))
                         (if (<= 32 code 126) code 32))
                       0))))
  ;; $0143..$014C: CGB flag, licensee, SGB, MBC, ROM/RAM size, destination, version
  (setf (aref rom #x0143) (%cgb-flag-byte (program-cgb-mode program))
        (aref rom #x0144) #x00
        (aref rom #x0145) #x00
        (aref rom #x0146) #x00
        (aref rom #x0147) (%cartridge-type-byte (program-mbc program))
        (aref rom #x0148) (%rom-size-header-code (length rom))
        (aref rom #x0149) (%ram-size-header-code (program-ram-size program))
        (aref rom #x014A) #x01
        (aref rom #x014B) #x33
        (aref rom #x014C) #x00)
  ;; $014D: header checksum
  (setf (aref rom #x014D) (compute-header-checksum rom))
  ;; $014E..$014F: big-endian 16-bit global checksum
  (let ((global (compute-global-checksum rom)))
    (setf (aref rom #x014E) (ldb (byte 8 8) global)
          (aref rom #x014F) (ldb (byte 8 0) global)))
  rom)

;;; ---------------------------------------------------------------------------
;;; 2. Region Geometry, Alignment & Free-Interval Bank Allocator
;;; ---------------------------------------------------------------------------

(defun %region-bounds (kind)
  "Return (VALUES base end max-bank default-bank) for section KIND."
  (ecase kind
    (:rom0  (values #x0000 #x4000 0 0))
    (:romx  (values #x4000 #x8000 +mbc5-max-romx-bank+ 1))
    (:wram0 (values #xC000 #xD000 0 0))
    (:wramx (values #xD000 #xE000 7 1))
    (:hram  (values #xFF80 #xFFFF 0 0))
    (:vram0 (values #x8000 #xA000 0 0))
    (:vram1 (values #x8000 #xA000 1 1))
    (:sram  (values #xA000 #xC000 15 0))))

(defun %align-up (addr boundary)
  (let ((b (max 1 boundary)))
    (if (= b 1)
        addr
        (let ((rem (mod addr b)))
          (if (zerop rem) addr (+ addr (- b rem)))))))

(defun %measure-section-at (section start-addr)
  "Compute exact byte length of SECTION when placed at START-ADDR (respecting CHROMA-ALIGN items)."
  (let ((pc start-addr))
    (loop for item across (section-items section)
          do (etypecase item
               (chroma-label nil)
               (chroma-insn  (incf pc (insn-size item)))
               (chroma-bytes (incf pc (length (bytes-data item))))
               (chroma-word  (incf pc 2))
               (chroma-space (incf pc (max 0 (space-count item))))
               (chroma-align (setf pc (%align-up pc (align-boundary item))))))
    (- pc start-addr)))

(defun %requested-slot-capacity (section)
  "Return any caller-requested minimum slot capacity (via metadata :slot-capacity), or 0."
  (let* ((meta (section-metadata section))
         (meta-cap (when (and (listp meta) (evenp (length meta)))
                     (getf meta :slot-capacity))))
    (max 0 (or meta-cap 0))))

(defstruct (%bank-space (:conc-name %bs-))
  (kind :romx :type keyword)
  (bank 0 :type fixnum)
  (base 0 :type fixnum)
  (end 0 :type fixnum)
  ;; List of (start end label) occupied intervals, sorted by start
  (occupied nil :type list)
  ;; List of placed CHROMA-SECTION objects in this bank
  (sections nil :type list))

(defun %bs-free-intervals (bs &key (min-start nil))
  "Return sorted list of (lo . hi) free intervals inside BS starting at >= (or MIN-START base)."
  (let* ((start-floor (max (%bs-base bs) (or min-start (%bs-base bs))))
         (limit (%bs-end bs))
         (cursor start-floor)
         (gaps nil))
    (dolist (occ (%bs-occupied bs))
      (let ((s (first occ))
            (e (second occ)))
        (when (> e cursor)
          (when (> s cursor)
            (push (cons cursor (min s limit)) gaps))
          (setf cursor (max cursor e)))))
    (when (< cursor limit)
      (push (cons cursor limit) gaps))
    (nreverse gaps)))

(defun %bs-total-free (bs &key (min-start nil))
  (loop for (lo . hi) in (%bs-free-intervals bs :min-start min-start)
        sum (- hi lo)))

(defun %bs-reserve (bs start end label)
  "Reserve [START, END) in BS, signaling CHROMA-LINK-ERROR on out-of-bounds or overlap."
  (when (or (< start (%bs-base bs)) (> end (%bs-end bs)))
    (error 'chroma-link-error
           :format-control "Section ~A [$~4,'0X..$~4,'0X) out of bounds for ~A bank ~D [$~4,'0X..$~4,'0X)."
           :format-arguments (list label start end (%bs-kind bs) (%bs-bank bs)
                                   (%bs-base bs) (%bs-end bs))))
  (dolist (occ (%bs-occupied bs))
    (let ((os (first occ))
          (oe (second occ))
          (ol (third occ)))
      (when (and (< start oe) (< os end))
        (error 'chroma-link-error
               :format-control "Section ~A [$~4,'0X..$~4,'0X) overlaps ~A [$~4,'0X..$~4,'0X) in ~A bank ~D."
               :format-arguments (list label start end ol os oe (%bs-kind bs) (%bs-bank bs))))))
  (when (> end start)
    (setf (%bs-occupied bs)
          (sort (cons (list start end label) (%bs-occupied bs))
                #'< :key #'first)))
  bs)

(defun %bs-find-fit (bs section &key (min-start nil))
  "Find the lowest free placement for SECTION inside BS.
Returns (VALUES start byte-len slot-cap remaining-gap) or NIL if it does not fit."
  (let ((align (max 1 (section-align section)))
        (req-cap (%requested-slot-capacity section)))
    (dolist (gap (%bs-free-intervals bs :min-start min-start) nil)
      (let* ((lo (car gap))
             (hi (cdr gap))
             (start (%align-up lo align)))
        (when (<= start hi)
          (let* ((len (%measure-section-at section start))
                 (cap (max len req-cap)))
            (when (<= (+ start cap) hi)
              (return (values start len cap (- hi (+ start cap)))))))))))

(defun %place-section-in-bank (bs section start len cap)
  (%bs-reserve bs start (+ start cap) (section-name section))
  (setf (section-resolved-bank section) (%bs-bank bs)
        (section-resolved-address section) start
        (section-byte-length section) len
        (section-slot-capacity section) cap)
  (push section (%bs-sections bs))
  section)

;;; ---------------------------------------------------------------------------
;;; 3. Pass 1: Section Placement, MBC5 Auto-Packing & Symbol Collection
;;; ---------------------------------------------------------------------------

(defun %section-occupies-entry-p (section)
  "True if SECTION is a fixed ROM0 section explicitly placed at $0100."
  (and (eq (section-kind section) :rom0)
       (eql (section-fixed-address section) +header-entry-start+)))

(defun %get-or-create-bank (table kind bank)
  (let ((key (cons kind bank)))
    (or (gethash key table)
        (multiple-value-bind (base end max-bank default-bank) (%region-bounds kind)
          (declare (ignore default-bank))
          (when (or (< bank (if (member kind '(:romx :wramx)) 1 0))
                    (> bank max-bank))
            (error 'chroma-link-error
                   :format-control "Invalid bank ~D for region ~A (valid range ~D..~D)."
                   :format-arguments (list bank kind
                                           (if (member kind '(:romx :wramx)) 1 0)
                                           max-bank)))
          (setf (gethash key table)
                (make-%bank-space :kind kind :bank bank :base base :end end))))))

(defun %label-is-local-p (lbl)
  (or (label-local-p lbl)
      (let ((n (label-name lbl)))
        (and (plusp (length n)) (char= (char n 0) #\.)))))

(defun %qualify-label-name (lbl current-parent)
  (let ((raw (label-name lbl)))
    (if (%label-is-local-p lbl)
        (let* ((parent (or (label-parent lbl) current-parent))
               (dot-name (if (and (plusp (length raw)) (char= (char raw 0) #\.))
                             raw
                             (concatenate 'string "." raw))))
          (if parent
              (concatenate 'string parent dot-name)
              dot-name))
        raw)))

(defun %symbol-kind-for-section (section local-p)
  (if local-p
      :local
      (case (section-kind section)
        ((:rom0 :romx) :label)
        ((:wram0 :wramx :sram) :data)
        (:hram :hram)
        ((:vram0 :vram1) :vram)
        (otherwise :label))))

(defun %collect-section-symbols (section sym-table &key (allow-overwrite nil))
  "Walk SECTION at its resolved address/bank and insert all labels into SYM-TABLE."
  (let ((pc (section-resolved-address section))
        (bank (section-resolved-bank section))
        (current-parent nil))
    (loop for item across (section-items section)
          do (etypecase item
               (chroma-label
                (let* ((local-p (%label-is-local-p item))
                       (full-name (%qualify-label-name item current-parent))
                       (kind (%symbol-kind-for-section section local-p)))
                  (unless local-p
                    (setf current-parent full-name))
                  (when (and (not allow-overwrite) (gethash full-name sym-table))
                    (error 'chroma-link-error
                           :format-control "Duplicate CHROMA symbol ~S (section ~A)."
                           :format-arguments (list full-name (section-name section))))
                  (setf (gethash full-name sym-table)
                        (make-chroma-symbol-entry
                         :name full-name
                         :bank bank
                         :address pc
                         :section section
                         :kind kind))))
               (chroma-insn  (incf pc (insn-size item)))
               (chroma-bytes (incf pc (length (bytes-data item))))
               (chroma-word  (incf pc 2))
               (chroma-space (incf pc (max 0 (space-count item))))
               (chroma-align (setf pc (%align-up pc (align-boundary item))))))))

(defun %pass1-place-all (program)
  "Place all sections across memory regions/banks and populate PROGRAM-SYMBOLS.
Returns (VALUES bank-spaces-table user-entry-p max-romx-bank)."
  (let ((banks (make-hash-table :test #'equal))
        (sections (program-sections program))
        (user-entry-p nil)
        (fixed-secs nil)
        (pinned-float-secs nil)
        (auto-romx-secs nil)
        (auto-wramx-secs nil))
    ;; Always create ROM0 bank 0 and reserve header $0104..$014F (plus $0100..$0103 if no user entry)
    (let ((rom0 (%get-or-create-bank banks :rom0 0)))
      (setf user-entry-p (some #'%section-occupies-entry-p sections))
      (%bs-reserve rom0 +header-meta-start+ +header-meta-end+ "<cartridge-header>")
      (unless user-entry-p
        (%bs-reserve rom0 +header-entry-start+ +header-entry-end+ "<auto-entry-stub>")))

    ;; Partition sections into fixed, bank-pinned floating, and auto-packed floating
    (dolist (sec sections)
      (let ((kind (section-kind sec))
            (bank (section-bank sec))
            (fixed (section-fixed-address sec)))
        ;; Sanity check single-section size against region capacity
        (multiple-value-bind (base end max-bank default-bank) (%region-bounds kind)
          (declare (ignore max-bank))
          (let* ((region-cap (- end base))
                 (probe-start (or fixed (%align-up base (section-align sec))))
                 (probe-len (%measure-section-at sec probe-start))
                 (probe-cap (max probe-len (%requested-slot-capacity sec))))
            (when (> probe-cap region-cap)
              (error 'chroma-link-error
                     :format-control "Section ~A (~D bytes) exceeds ~A capacity (~D bytes)."
                     :format-arguments (list (section-name sec) probe-cap kind region-cap))))
          (cond
            (fixed
             (push sec fixed-secs))
            ((and (eq kind :romx) (or (null bank) (eq bank :auto)))
             (push sec auto-romx-secs))
            ((and (eq kind :wramx) (eq bank :auto))
             (push sec auto-wramx-secs))
            (t
             ;; Ensure pinned bank defaults cleanly
             (let ((eff-bank (cond
                               ((integerp bank) bank)
                               (t default-bank))))
               (push (cons sec eff-bank) pinned-float-secs)))))))

    ;; 1. Place all fixed-address sections first (checking overlap)
    (dolist (sec (nreverse fixed-secs))
      (let* ((kind (section-kind sec))
             (fixed (section-fixed-address sec))
             (bank-spec (section-bank sec)))
        (multiple-value-bind (base end max-bank default-bank) (%region-bounds kind)
          (declare (ignore base end max-bank))
          (let* ((eff-bank (cond
                             ((integerp bank-spec) bank-spec)
                             ((eq bank-spec :auto) default-bank)
                             (t default-bank)))
                 (bs (%get-or-create-bank banks kind eff-bank))
                 (len (%measure-section-at sec fixed))
                 (cap (max len (%requested-slot-capacity sec))))
            (when (and (eq kind :rom0)
                       (eql fixed +header-entry-start+)
                       (> cap 4))
              (error 'chroma-link-error
                     :format-control "Entry section ~A at $0100 is ~D bytes (max 4 before Nintendo logo at $0104)."
                     :format-arguments (list (section-name sec) cap)))
            (%place-section-in-bank bs sec fixed len cap)))))

    ;; 2. Place floating sections pinned to a specific bank/region
    (dolist (pair (nreverse pinned-float-secs))
      (destructuring-bind (sec . eff-bank) pair
        (let* ((kind (section-kind sec))
               (bs (%get-or-create-bank banks kind eff-bank))
               ;; Floating ROM0 sections always start after header at $0150
               (min-start (if (eq kind :rom0) +header-meta-end+ nil)))
          (multiple-value-bind (start len cap rem) (%bs-find-fit bs sec :min-start min-start)
            (declare (ignore rem))
            (unless start
              (error 'chroma-link-error
                     :format-control "Section ~A does not fit in ~A bank ~D."
                     :format-arguments (list (section-name sec) kind eff-bank)))
            (%place-section-in-bank bs sec start len cap)))))

    ;; 3. Best-Fit-Decreasing (BFD) bin packing for :romx :bank :auto sections (banks 1..511)
    (when auto-romx-secs
      (let ((sorted-auto
              (sort (copy-list (nreverse auto-romx-secs))
                    (lambda (a b)
                      (let ((la (max (%measure-section-at a #x4000) (%requested-slot-capacity a)))
                            (lb (max (%measure-section-at b #x4000) (%requested-slot-capacity b))))
                        (if (/= la lb)
                            (> la lb)
                            (> (section-align a) (section-align b)))))))
            (open-romx-banks
              (sort (loop for k being the hash-keys of banks
                          when (eq (car k) :romx) collect (cdr k))
                    #'<)))
        (dolist (sec sorted-auto)
          (let ((best-bs nil)
                (best-start nil)
                (best-len 0)
                (best-cap 0)
                (best-leftover nil))
            ;; Try every already-open ROMX bank for best fit (smallest leftover free space)
            (dolist (b open-romx-banks)
              (let ((bs (gethash (cons :romx b) banks)))
                (multiple-value-bind (start len cap rem) (%bs-find-fit bs sec)
                  (declare (ignore rem))
                  (when start
                    (let ((leftover (- (%bs-total-free bs) cap)))
                      (when (or (null best-leftover)
                                (< leftover best-leftover))
                        (setf best-bs bs
                              best-start start
                              best-len len
                              best-cap cap
                              best-leftover leftover)))))))
            ;; If no open bank fits, allocate the lowest unused bank in 1..511
            (unless best-bs
              (let ((new-bank (loop for cand from 1 to +mbc5-max-romx-bank+
                                    unless (gethash (cons :romx cand) banks)
                                      return cand)))
                (unless new-bank
                  (error 'chroma-link-error
                         :format-control "Out of MBC5 ROMX banks (max ~D) while packing section ~A."
                         :format-arguments (list +mbc5-max-romx-bank+ (section-name sec))))
                (let ((bs (%get-or-create-bank banks :romx new-bank)))
                  (multiple-value-bind (start len cap rem) (%bs-find-fit bs sec)
                    (declare (ignore rem))
                    (unless start
                      (error 'chroma-link-error
                             :format-control "Section ~A exceeds 16 KiB ROMX bank capacity."
                             :format-arguments (list (section-name sec))))
                    (setf open-romx-banks (sort (cons new-bank open-romx-banks) #'<)
                          best-bs bs
                          best-start start
                          best-len len
                          best-cap cap)))))
            (%place-section-in-bank best-bs sec best-start best-len best-cap)))))

    ;; 4. Best-Fit-Decreasing for :wramx :bank :auto sections (banks 1..7)
    (when auto-wramx-secs
      (let ((sorted-wram
              (sort (copy-list (nreverse auto-wramx-secs))
                    (lambda (a b)
                      (> (%measure-section-at a #xD000) (%measure-section-at b #xD000)))))
            (open-wram-banks
              (sort (loop for k being the hash-keys of banks
                          when (eq (car k) :wramx) collect (cdr k))
                    #'<)))
        (dolist (sec sorted-wram)
          (let ((best-bs nil) (best-start nil) (best-len 0) (best-cap 0) (best-leftover nil))
            (dolist (b open-wram-banks)
              (let ((bs (gethash (cons :wramx b) banks)))
                (multiple-value-bind (start len cap rem) (%bs-find-fit bs sec)
                  (declare (ignore rem))
                  (when start
                    (let ((leftover (- (%bs-total-free bs) cap)))
                      (when (or (null best-leftover) (< leftover best-leftover))
                        (setf best-bs bs best-start start best-len len best-cap cap
                              best-leftover leftover)))))))
            (unless best-bs
              (let ((new-bank (loop for cand from 1 to 7
                                    unless (gethash (cons :wramx cand) banks)
                                      return cand)))
                (unless new-bank
                  (error 'chroma-link-error
                         :format-control "Out of CGB WRAMX banks (1..7) while packing section ~A."
                         :format-arguments (list (section-name sec))))
                (let ((bs (%get-or-create-bank banks :wramx new-bank)))
                  (multiple-value-bind (start len cap rem) (%bs-find-fit bs sec)
                    (declare (ignore rem))
                    (unless start
                      (error 'chroma-link-error
                             :format-control "Section ~A exceeds 4 KiB WRAMX bank capacity."
                             :format-arguments (list (section-name sec))))
                    (setf open-wram-banks (sort (cons new-bank open-wram-banks) #'<)
                          best-bs bs best-start start best-len len best-cap cap)))))
            (%place-section-in-bank best-bs sec best-start best-len best-cap)))))

    ;; 5. Collect symbols from every placed section
    (clrhash (program-symbols program))
    (dolist (sec sections)
      (%collect-section-symbols sec (program-symbols program)))

    ;; Update blob-asset-bank metadata for any registered blobs
    (dolist (blob (program-blobs program))
      (let* ((lbl (blob-asset-label blob))
             (entry (and lbl (%lookup-symbol lbl (program-symbols program) nil))))
        (when entry
          (setf (blob-asset-bank blob) (csym-bank entry)))))

    (let ((max-romx-bank (loop for k being the hash-keys of banks
                               when (eq (car k) :romx)
                               maximize (cdr k) into m
                               finally (return (or m 0)))))
      (values banks user-entry-p max-romx-bank))))

;;; ---------------------------------------------------------------------------
;;; 4. Pass 2: Section Encoding & Fixup Resolution
;;; ---------------------------------------------------------------------------

(defun %resolve-bank-fixup-expr (expr sym-table current-address current-parent)
  "Resolve a :BANK fixup expression (either a symbol name, integer, or (bank sym))."
  (cond
    ((integerp expr) expr)
    ((and (consp expr)
          (or (member (car expr) '(bank :bank))
              (and (symbolp (car expr)) (string-equal (symbol-name (car expr)) "BANK"))))
     (eval-chroma-expr (cons :bank (cdr expr)) sym-table
                       :current-address current-address
                       :current-parent current-parent))
    ((or (stringp expr) (and (symbolp expr) (not (keywordp expr))))
     (let ((entry (%lookup-symbol expr sym-table current-parent)))
       (unless entry
         (error 'chroma-link-error
                :format-control "Unresolved symbol in :bank fixup: ~A"
                :format-arguments (list expr)))
       (csym-bank entry)))
    (t
     (eval-chroma-expr expr sym-table
                       :current-address current-address
                       :current-parent current-parent))))

(defun %apply-fixup (buf base-idx insn item-pc sym-table current-parent)
  "Resolve INSN's CHROMA-FIXUP and patch BUF starting at BASE-IDX."
  (let* ((fixup (insn-fixup insn))
         (kind (fixup-kind fixup))
         (off (fixup-offset fixup))
         (expr (fixup-expr fixup))
         (pos (+ base-idx off)))
    (ecase kind
      (:u8
       (let ((val (eval-chroma-expr expr sym-table
                                    :current-address item-pc
                                    :current-parent current-parent)))
         (unless (<= -128 val 255)
           (error 'chroma-link-error
                  :format-control "8-bit immediate ~S evaluated to ~D (out of [-128..255]) at $~4,'0X."
                  :format-arguments (list expr val item-pc)))
         (setf (aref buf pos) (logand val #xFF))))
      (:u16
       (let ((val (eval-chroma-expr expr sym-table
                                    :current-address item-pc
                                    :current-parent current-parent)))
         (unless (<= -32768 val 65535)
           (error 'chroma-link-error
                  :format-control "16-bit value ~S evaluated to ~D (out of range) at $~4,'0X."
                  :format-arguments (list expr val item-pc)))
         (setf (aref buf pos) (ldb (byte 8 0) val)
               (aref buf (1+ pos)) (ldb (byte 8 8) val))))
      (:s8-rel
       (let* ((target (eval-chroma-expr expr sym-table
                                        :current-address item-pc
                                        :current-parent current-parent))
              (origin-delta (if (plusp (fixup-origin-delta fixup))
                                (fixup-origin-delta fixup)
                                (insn-size insn)))
              (origin (+ item-pc origin-delta))
              (delta (- target origin)))
         (unless (<= -128 delta 127)
           (error 'chroma-link-error
                  :format-control "Relative branch target ~S ($~4,'0X) out of signed 8-bit range from $~4,'0X (delta ~D)."
                  :format-arguments (list expr target origin delta)))
         (setf (aref buf pos) (logand delta #xFF))))
      (:ff00+n
       (let ((val (eval-chroma-expr expr sym-table
                                    :current-address item-pc
                                    :current-parent current-parent)))
         (cond
           ((<= #x00 val #xFF)
            (setf (aref buf pos) val))
           ((<= #xFF00 val #xFFFF)
            (setf (aref buf pos) (- val #xFF00)))
           (t
            (error 'chroma-link-error
                   :format-control "LDH high-RAM operand ~S evaluated to $~X (must be $00..$FF or $FF00..$FFFF) at $~4,'0X."
                   :format-arguments (list expr val item-pc))))))
      (:bank
       (let ((bval (%resolve-bank-fixup-expr expr sym-table item-pc current-parent)))
         (unless (<= 0 bval +mbc5-max-romx-bank+)
           (error 'chroma-link-error
                  :format-control "Bank fixup ~S evaluated to ~D (out of MBC5 range 0..~D) at $~4,'0X."
                  :format-arguments (list expr bval +mbc5-max-romx-bank+ item-pc)))
         (setf (aref buf pos) (logand bval #xFF)))))))

(defun %encode-section-bytes (section start-addr sym-table &key (slot-capacity nil) (pad-byte #x00))
  "Encode SECTION at START-ADDR against SYM-TABLE into a byte vector.
If SLOT-CAPACITY is given and >= encoded length, pads slack bytes with PAD-BYTE.
Returns (VALUES byte-vector encoded-length)."
  (let* ((encoded-len (%measure-section-at section start-addr))
         (total-len (if slot-capacity (max encoded-len slot-capacity) encoded-len))
         (buf (make-array total-len :element-type '(unsigned-byte 8) :initial-element (logand pad-byte #xFF)))
         (pc start-addr)
         (out 0)
         (current-parent nil))
    (loop for item across (section-items section)
          do (etypecase item
               (chroma-label
                (unless (%label-is-local-p item)
                  (setf current-parent (label-name item))))
               (chroma-insn
                (let* ((raw (insn-bytes item))
                       (sz (insn-size item)))
                  (dotimes (i sz)
                    (setf (aref buf (+ out i))
                          (if (< i (length raw)) (logand (aref raw i) #xFF) 0)))
                  (when (insn-fixup item)
                    (%apply-fixup buf out item pc sym-table current-parent))
                  (incf out sz)
                  (incf pc sz)))
               (chroma-bytes
                (let* ((data (bytes-data item))
                       (n (length data)))
                  (replace buf data :start1 out :end1 (+ out n))
                  (incf out n)
                  (incf pc n)))
               (chroma-word
                (let ((val (eval-chroma-expr (word-expr item) sym-table
                                             :current-address pc
                                             :current-parent current-parent)))
                  (unless (<= -32768 val 65535)
                    (error 'chroma-link-error
                           :format-control "16-bit word ~S evaluated to ~D (out of range) at $~4,'0X."
                           :format-arguments (list (word-expr item) val pc)))
                  (setf (aref buf out) (ldb (byte 8 0) val)
                        (aref buf (1+ out)) (ldb (byte 8 8) val))
                  (incf out 2)
                  (incf pc 2)))
               (chroma-space
                (let ((cnt (max 0 (space-count item)))
                      (fill (logand (space-fill item) #xFF)))
                  (dotimes (i cnt)
                    (setf (aref buf (+ out i)) fill))
                  (incf out cnt)
                  (incf pc cnt)))
               (chroma-align
                (let* ((aligned (%align-up pc (align-boundary item)))
                       (pad (- aligned pc))
                       (fill (logand (align-fill item) #xFF)))
                  (dotimes (i pad)
                    (setf (aref buf (+ out i)) fill))
                  (incf out pad)
                  (setf pc aligned)))))
    (values buf encoded-len)))

(defun %rom-file-offset (bank addr)
  "Translate (BANK, 16-bit CPU ADDR) in ROM0/ROMX into a byte offset inside the ROM image."
  (if (zerop bank)
      addr
      (+ (* bank +rom-bank-size+) (- addr #x4000))))

(defun %find-auto-entry-address (program)
  "Select the entry-point target address for the auto-generated $0100 `NOP; JP entry` stub."
  (let ((syms (program-symbols program)))
    ;; 1. Prefer well-known entry label names in ROM0
    (dolist (cand '("Start" "START" "Main" "MAIN" "_main" "Entry" "ENTRY"))
      (let ((e (%lookup-symbol cand syms nil)))
        (when (and e (zerop (csym-bank e)) (< (csym-address e) #x4000))
          (return-from %find-auto-entry-address (csym-address e)))))
    ;; 2. First global ROM0 label at >= $0150
    (let ((best-addr nil))
      (maphash (lambda (name entry)
                 (declare (ignore name))
                 (when (and (eq (csym-kind entry) :label)
                            (zerop (csym-bank entry))
                            (<= +header-meta-end+ (csym-address entry) #x3FFF)
                            (or (null best-addr) (< (csym-address entry) best-addr)))
                   (setf best-addr (csym-address entry))))
               syms)
      (when best-addr
        (return-from %find-auto-entry-address best-addr)))
    ;; 3. First ROM0 section at >= $0150
    (let ((sec (find-if (lambda (s)
                          (and (eq (section-kind s) :rom0)
                               (>= (section-resolved-address s) +header-meta-end+)))
                        (program-sections program))))
      (if sec
          (section-resolved-address sec)
          +header-meta-end+))))

;;; ---------------------------------------------------------------------------
;;; 5. Symbol Text, CHROMA Studio Symbol Table & Bank Usage Report
;;; ---------------------------------------------------------------------------

(defun %build-sym-text (program)
  "Generate RGBDS-format `.sym` text sorted by bank, address, and name."
  (let ((entries nil))
    (maphash (lambda (name entry)
               (declare (ignore name))
               (push entry entries))
             (program-symbols program))
    (setf entries
          (sort entries
                (lambda (a b)
                  (cond
                    ((/= (csym-bank a) (csym-bank b))
                     (< (csym-bank a) (csym-bank b)))
                    ((/= (csym-address a) (csym-address b))
                     (< (csym-address a) (csym-address b)))
                    (t (string-lessp (csym-name a) (csym-name b)))))))
    (with-output-to-string (out)
      (format out "; Generated by CHROMA (~A)~%" (program-name program))
      (dolist (e entries)
        (format out "~2,'0X:~4,'0X ~A~%"
                (max 0 (csym-bank e))
                (logand (csym-address e) #xFFFF)
                (csym-name e))))))

(defun %refresh-program-symbol-artifacts (program)
  "Rebuild PROGRAM-SYM-TEXT and live PROGRAM-SYMBOL-TABLE (generix.gbc-studio:gbc-symbol-table)."
  (let ((sym-text (%build-sym-text program)))
    (setf (program-sym-text program) sym-text
          (program-symbol-table program)
          (with-input-from-string (in sym-text)
            (gbc:parse-sym-stream in))))
  program)

(defun %build-bank-usage (banks rom-size-bytes user-entry-p)
  "Build per-ROM-bank usage plists: (:bank N :used B :free F :capacity 16384 :sections (...))."
  (let ((num-banks (truncate rom-size-bytes +rom-bank-size+))
        (report nil))
    (dotimes (b num-banks (nreverse report))
      (let* ((kind (if (zerop b) :rom0 :romx))
             (bs (gethash (cons kind b) banks))
             (secs (when bs
                     (sort (copy-list (%bs-sections bs))
                           #'< :key #'section-resolved-address)))
             (sec-bytes (loop for s in secs sum (section-slot-capacity s)))
             (header-overhead (if (zerop b)
                                  (if user-entry-p 76 80)
                                  0))
             (used (+ sec-bytes header-overhead))
             (free (max 0 (- +rom-bank-size+ used))))
        (push (list :bank b
                    :used used
                    :free free
                    :capacity +rom-bank-size+
                    :sections (mapcar #'section-name secs))
              report)))))

(defun %build-placements (program)
  (let ((secs (sort (copy-list (program-sections program))
                    (lambda (a b)
                      (cond
                        ((not (eq (section-kind a) (section-kind b)))
                         (string< (symbol-name (section-kind a))
                                  (symbol-name (section-kind b))))
                        ((/= (section-resolved-bank a) (section-resolved-bank b))
                         (< (section-resolved-bank a) (section-resolved-bank b)))
                        (t (< (section-resolved-address a) (section-resolved-address b))))))))
    (mapcar (lambda (s)
              (list :name (section-name s)
                    :kind (section-kind s)
                    :bank (section-resolved-bank s)
                    :address (section-resolved-address s)
                    :length (section-byte-length s)
                    :capacity (section-slot-capacity s)))
            secs)))

(defun program-bank-report (program)
  "Return per-bank usage plists `(:bank N :used B :free F :capacity 16384 :sections (...))`."
  (copy-list (program-bank-usage program)))

;;; ---------------------------------------------------------------------------
;;; 6. Top-Level Entry Points: ASSEMBLE-PROGRAM, LINK-PROGRAM, WRITE-ROM-FILES
;;; ---------------------------------------------------------------------------

(defun assemble-program (program)
  "Run the complete two-pass CHROMA linker & MBC5 bank packer on PROGRAM.
Populates ROM octets, cartridge header & checksums, `.sym` text, live CHROMA Studio
symbol table, bank usage report, placements, and compile time. Returns PROGRAM."
  (let ((t0 (get-internal-real-time)))
    (multiple-value-bind (banks user-entry-p max-romx-bank)
        (%pass1-place-all program)
      ;; Allocate ROM byte vector filled with $FF (standard unprogrammed ROM byte)
      (let* ((min-rom-bytes (* (max 2 (1+ max-romx-bank)) +rom-bank-size+))
             (rom-size (valid-rom-size-bytes min-rom-bytes))
             (rom (make-array rom-size :element-type '(unsigned-byte 8) :initial-element #xFF)))
        ;; Auto-emit standard $0100: NOP; JP entry when no user section owns $0100
        (unless user-entry-p
          (let ((entry (%find-auto-entry-address program)))
            (setf (aref rom #x0100) #x00
                  (aref rom #x0101) #xC3
                  (aref rom #x0102) (ldb (byte 8 0) entry)
                  (aref rom #x0103) (ldb (byte 8 8) entry))))
        ;; Pass 2: encode every ROM0/ROMX section into ROM
        (dolist (sec (program-sections program))
          (when (member (section-kind sec) '(:rom0 :romx))
            (let* ((addr (section-resolved-address sec))
                   (bank (section-resolved-bank sec))
                   (cap (section-slot-capacity sec))
                   (rom-off (%rom-file-offset bank addr)))
              (multiple-value-bind (bytes len)
                  (%encode-section-bytes sec addr (program-symbols program)
                                         :slot-capacity cap :pad-byte #x00)
                (setf (section-byte-length sec) len)
                (replace rom bytes :start1 rom-off :end1 (+ rom-off (length bytes)))))))
        ;; Stamp Nintendo logo, title, flags, header checksum & global checksum
        (%stamp-cartridge-header rom program)
        (setf (program-rom-octets program) rom
              (program-placements program) (%build-placements program)
              (program-bank-usage program) (%build-bank-usage banks rom-size user-entry-p))
        (%refresh-program-symbol-artifacts program)
        (let ((t1 (get-internal-real-time)))
          (setf (program-compile-time-ms program)
                (* 1000.0d0 (/ (float (- t1 t0) 0.0d0) internal-time-units-per-second))))
        program))))

(defun link-program (program)
  "Alias for ASSEMBLE-PROGRAM."
  (assemble-program program))

(defun write-rom-files (program rom-path &key (sym-path nil sym-path-supplied-p))
  "Write PROGRAM's compiled `.gbc` ROM image to ROM-PATH and RGBDS `.sym` file to
SYM-PATH (defaults to sibling `<rom>.sym`; pass `:sym-path NIL` to skip writing `.sym`).
Returns (VALUES rom-path effective-sym-path)."
  (unless (program-rom-octets program)
    (assemble-program program))
  (let* ((rp (pathname rom-path))
         (sp (if sym-path-supplied-p
                 (and sym-path (pathname sym-path))
                 (make-pathname :type "sym" :defaults rp))))
    (ensure-directories-exist rp)
    (with-open-file (out rp :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
      (write-sequence (program-rom-octets program) out))
    (when sp
      (ensure-directories-exist sp)
      (with-open-file (out sp :direction :output :if-exists :supersede
                              :external-format :utf-8)
        (write-string (program-sym-text program) out)))
    (values rp sp)))

;;; ---------------------------------------------------------------------------
;;; 7. Live Incremental Hot-Patching: TRY-PATCH-SECTION
;;; ---------------------------------------------------------------------------

(defun try-patch-section (program section-name new-section)
  "Attempt an in-place live hot-patch of SECTION-NAME in PROGRAM with NEW-SECTION.
Encodes NEW-SECTION at the existing section's exact resolved address and bank using
a merged symbol table (existing program symbols + NEW-SECTION's labels).
If NEW-SECTION fits within the existing section's slot capacity (and is ROM0/ROMX):
pads slack bytes with $00 (NOP), patches PROGRAM-ROM-OCTETS, recomputes the global
checksum, refreshes symbols, and returns (VALUES patched-bytes rom-file-offset bank addr T).
If the section is missing, non-ROM, or overflows its slot capacity, returns
(VALUES NIL NIL NIL NIL NIL) without mutating PROGRAM."
  (let ((old-sec (find-section section-name program))
        (rom (program-rom-octets program)))
    (unless (and old-sec rom (member (section-kind old-sec) '(:rom0 :romx)))
      (return-from try-patch-section (values nil nil nil nil nil)))
    (let* ((addr (section-resolved-address old-sec))
           (bank (section-resolved-bank old-sec))
           (cap (section-slot-capacity old-sec))
           (new-len (%measure-section-at new-section addr)))
      (when (> new-len cap)
        (return-from try-patch-section (values nil nil nil nil nil)))
      ;; Build merged symbol table: existing symbols minus old-sec's locals, plus new-section's labels
      (let ((merged-syms (make-hash-table :test #'equal)))
        (maphash (lambda (k v)
                   (unless (and (eq (csym-section v) old-sec)
                                (eq (csym-kind v) :local))
                     (setf (gethash k merged-syms) v)))
                 (program-symbols program))
        ;; Temporarily bind resolved placement on new-section to collect its labels
        (setf (section-resolved-address new-section) addr
              (section-resolved-bank new-section) bank
              (section-byte-length new-section) new-len
              (section-slot-capacity new-section) cap)
        (%collect-section-symbols new-section merged-syms :allow-overwrite t)
        ;; Encode new-section padded with $00 (NOP) to full slot capacity
        (multiple-value-bind (patched-bytes encoded-len)
            (%encode-section-bytes new-section addr merged-syms
                                   :slot-capacity cap :pad-byte #x00)
          (let ((rom-off (%rom-file-offset bank addr)))
            ;; Patch ROM octets in-place and recompute global checksum
            (replace rom patched-bytes :start1 rom-off :end1 (+ rom-off cap))
            (let ((global (compute-global-checksum rom)))
              (setf (aref rom #x014E) (ldb (byte 8 8) global)
                    (aref rom #x014F) (ldb (byte 8 0) global)))
            ;; Preserve slot capacity on old-sec while updating its items & symbols
            (setf (section-items old-sec) (section-items new-section)
                  (section-byte-length old-sec) encoded-len
                  (section-source-form old-sec) (or (section-source-form new-section)
                                                    (section-source-form old-sec)))
            ;; Re-point merged symbol entries from new-section to old-sec for future patches
            (maphash (lambda (k v)
                       (declare (ignore k))
                       (when (eq (csym-section v) new-section)
                         (setf (csym-section v) old-sec)))
                     merged-syms)
            (setf (program-symbols program) merged-syms)
            (%refresh-program-symbol-artifacts program)
            (values patched-bytes rom-off bank addr t)))))))
