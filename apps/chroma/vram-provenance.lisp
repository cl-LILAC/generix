;;;; CHROMA Wave 7 Track 1: VRAM/OAM -> ROM Provenance Resolver & Agent Edit-Intent Packet.
;;;;
;;;; Connects live Game Boy Color VRAM tiles, OAM sprites, palettes, symbols, and
;;;; breakpoints back to their true ROM offsets/banks (via exact byte scanning)
;;;; or their live CPU/GDMA/HDMA writer routines (via SameBoy VRAM provenance
;;;; tracking), and builds self-contained CHROMA + Agent edit-intent handoff packets.
;;;;
;;;; Exported API (#:generix.chroma):
;;;;   - CHROMA-SCAN-ROM-FOR-BYTES
;;;;   - CHROMA-RESOLVE-TILE-PROVENANCE
;;;;   - CHROMA-RESOLVE-SELECTION-PROVENANCE
;;;;   - CHROMA-FORMAT-TILE-ASCII
;;;;   - CHROMA-BUILD-EDIT-INTENT-PACKET
;;;;   - CHROMA-COPY-TO-CLIPBOARD

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Byte Vector Coercion, Hex Formatting & Clipboard State
;;; ---------------------------------------------------------------------------

(defvar *%last-clipboard-text* nil
  "Most recent text passed to CHROMA-COPY-TO-CLIPBOARD (verified by headless tests).")

(defun %prov-u8-vector-p (x)
  "True when X is a non-string vector."
  (and (vectorp x) (not (stringp x))))

(defun %prov-coerce-u8 (seq)
  "Coerce SEQ (a non-string byte vector or list of integers) into a
(SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)), or return NIL if SEQ is NIL."
  (cond
    ((null seq) nil)
    ((typep seq '(simple-array (unsigned-byte 8) (*)))
     seq)
    ((%prov-u8-vector-p seq)
     (let* ((len (length seq))
            (out (make-array len :element-type '(unsigned-byte 8))))
       (dotimes (i len out)
         (setf (aref out i) (logand (aref seq i) #xFF)))))
    ((listp seq)
     (let* ((len (length seq))
            (out (make-array len :element-type '(unsigned-byte 8))))
       (loop for b in seq for i from 0
             do (setf (aref out i) (logand b #xFF)))
       out))
    (t
     (error 'chroma-error
            :format-control "Expected byte vector or integer list, got ~S."
            :format-arguments (list seq)))))

(defun %prov-bytes->hex (bytes)
  "Format u8 vector BYTES as space-separated uppercase 2-digit hex bytes."
  (let ((vec (%prov-coerce-u8 bytes)))
    (if (or (null vec) (zerop (length vec)))
        ""
        (with-output-to-string (out)
          (dotimes (i (length vec))
            (when (plusp i) (write-char #\Space out))
            (format out "~2,'0X" (aref vec i)))))))

(defun %prov-rgb555->hex24 (rgb555)
  "Convert 15-bit RGB555 integer into \"#RRGGBB\"."
  (let* ((r5 (ldb (byte 5 0) rgb555))
         (g5 (ldb (byte 5 5) rgb555))
         (b5 (ldb (byte 5 10) rgb555))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g5 3) (ash g5 -2)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (format nil "#~2,'0X~2,'0X~2,'0X" r g b)))

;;; ---------------------------------------------------------------------------
;;; 2. Exact ROM Byte Scanner
;;; ---------------------------------------------------------------------------

(defun chroma-scan-rom-for-bytes (rom-octets pattern &key (max-matches 8))
  "Linearly scan ROM-OCTETS for exact byte matches of PATTERN (non-empty u8 vector).
Returns a list of up to MAX-MATCHES plists:
  ((:offset OFF :bank BANK :addr CPU-ADDR) ...)
where BANK = (floor OFF #x4000) and CPU-ADDR is in $0000..$3FFF for bank 0 or
$4000..$7FFF for bank >= 1."
  (let ((rom (%prov-coerce-u8 rom-octets))
        (pat (%prov-coerce-u8 pattern)))
    (when (or (null rom) (null pat)
              (zerop (length rom)) (zerop (length pat))
              (not (integerp max-matches)) (<= max-matches 0))
      (return-from chroma-scan-rom-for-bytes nil))
    (let* ((rlen (length rom))
           (plen (length pat))
           (limit (- rlen plen)))
      (declare (type fixnum rlen plen limit))
      (when (< limit 0)
        (return-from chroma-scan-rom-for-bytes nil))
      (let ((p0 (aref pat 0))
            (matches nil)
            (found 0))
        (declare (type (unsigned-byte 8) p0)
                 (type fixnum found))
        (loop for off fixnum from 0 to limit do
          (when (= (aref rom off) p0)
            (let ((ok t))
              (loop for j fixnum from 1 below plen do
                (unless (= (aref rom (+ off j)) (aref pat j))
                  (setf ok nil)
                  (return)))
              (when ok
                (multiple-value-bind (bank rem) (floor off #x4000)
                  (let ((addr (if (zerop bank) rem (+ #x4000 rem))))
                    (push (list :offset off :bank bank :addr addr) matches)
                    (incf found)
                    (when (>= found max-matches)
                      (return))))))))
        (nreverse matches)))))

;;; ---------------------------------------------------------------------------
;;; 3. Tile & Selection Provenance Resolvers
;;; ---------------------------------------------------------------------------

(defun %prov-resolve-writer-symbol (machine pc bank)
  "Look up PC (with optional BANK) in MACHINE's symbol table via GBC:RESOLVE-ADDRESS."
  (when (and machine
             (fboundp 'gbc:gbc-symbol-table)
             (fboundp 'gbc:resolve-address))
    (let ((symtab (gbc:gbc-symbol-table machine)))
      (when symtab
        (multiple-value-bind (sym off)
            (ignore-errors (gbc:resolve-address symtab pc :bank bank))
          (when (and sym (fboundp 'gbc:sym-name))
            (let ((sname (gbc:sym-name sym)))
              (if (and (integerp off) (plusp off))
                  (format nil "~A+$~X" sname off)
                  sname))))))))

(defun %prov-format-tile-summary (status vb ti matches writer-kind writer-bank writer-pc writer-sym dma-src)
  (ecase status
    (:exact-rom
     (let ((m (first matches)))
       (format nil "ROM $~2,'0X:$~4,'0X (off $~X)"
               (getf m :bank) (getf m :addr) (getf m :offset))))
    (:multi-rom
     (let ((m (first matches)))
       (format nil "ROM $~2,'0X:$~4,'0X (+~D)"
               (getf m :bank) (getf m :addr) (1- (length matches)))))
    (:compressed
     (format nil "GEN · ~A $~2,'0X:$~4,'0X~@[ (~A)~]~@[ src=$~4,'0X~]"
             (string-upcase (symbol-name (or writer-kind :cpu)))
             (or writer-bank 0)
             (or writer-pc 0)
             writer-sym
             (when (and (integerp dma-src) (plusp dma-src)) dma-src)))
    (:unknown
     (format nil "VRAM B~D #$~2,'0X @$~4,'0X (unmatched)"
             vb ti (+ #x8000 (* ti 16))))))

(defun chroma-resolve-tile-provenance (machine vram-bank tile-index &key (tile-count 1) (max-matches 8))
  "Resolve provenance for TILE-COUNT consecutive 8x8 tiles starting at (VRAM-BANK, TILE-INDEX)
on MACHINE: scans ROM for exact byte matches, queries SameBoy/mock VRAM writer provenance
via GBC:GBC-VRAM-PROV-ENTRY, and looks up any writer PC symbol via GBC:RESOLVE-ADDRESS.
Returns a structured provenance plist with :STATUS in (:EXACT-ROM :MULTI-ROM :COMPRESSED :UNKNOWN)."
  (let* ((vb (max 0 (min 1 (or vram-bank 0))))
         (ti (max 0 (min 383 (or tile-index 0))))
         (tc (max 1 (min (- 384 ti) (or tile-count 1))))
         (vram-off (+ (* vb #x2000) (* ti 16)))
         (vram-addr (+ #x8000 (* ti 16)))
         (tile-bytes (gbc:gbc-read-region machine :vram vram-off (* tc 16)))
         (rom-size (gbc:gbc-region-size machine :rom))
         (rom (if (plusp rom-size)
                  (gbc:gbc-read-region machine :rom 0 rom-size)
                  (make-array 0 :element-type '(unsigned-byte 8))))
         (matches (chroma-scan-rom-for-bytes rom tile-bytes :max-matches max-matches))
         (writer (if (fboundp 'gbc:gbc-vram-prov-entry)
                     (ignore-errors (gbc:gbc-vram-prov-entry machine vb ti))
                     nil))
         (writer-valid-p (and (listp writer) (getf writer :valid-p) t))
         (writer-kind (if writer-valid-p (or (getf writer :kind) :cpu) :none))
         (writer-pc (if writer-valid-p (or (getf writer :pc) 0) 0))
         (writer-bank (if writer-valid-p (or (getf writer :rom-bank) 0) 0))
         (dma-src (if writer-valid-p (or (getf writer :dma-src) 0) 0))
         (writer-sym (when writer-valid-p
                       (%prov-resolve-writer-symbol machine writer-pc writer-bank)))
         (status (cond
                   ((= (length matches) 1) :exact-rom)
                   ((> (length matches) 1) :multi-rom)
                   (writer-valid-p         :compressed)
                   (t                      :unknown)))
         (summary (%prov-format-tile-summary status vb ti matches
                                             writer-kind writer-bank writer-pc
                                             writer-sym dma-src)))
    (list :status status
          :vram-bank vb
          :tile-index ti
          :tile-count tc
          :vram-addr vram-addr
          :tile-bytes tile-bytes
          :matches matches
          :writer-valid-p writer-valid-p
          :writer-kind writer-kind
          :writer-pc writer-pc
          :writer-bank writer-bank
          :writer-symbol writer-sym
          :dma-src dma-src
          :summary summary)))

(defun chroma-resolve-selection-provenance (machine object)
  "Resolve provenance for a selected CHROMA Studio presentation object:
  - GBC:GBC-OAM-SPRITE -> resolves 1 tile (8x8) or 2 tiles (8x16, tile & #xFE)
  - GBC:GBC-VRAM-TILE  -> resolves 1 tile at (tile-bank, tile-index)
  - GBC:GBC-PALETTE    -> returns :STATUS :PALETTE descriptor
  - GBC:GBC-SYMBOL     -> returns :STATUS :SYMBOL descriptor
  - GBC:GBC-BREAKPOINT -> returns :STATUS :BREAKPOINT descriptor
  - otherwise NIL."
  (cond
    ((typep object 'gbc:gbc-oam-sprite)
     (let* ((vb (gbc:sprite-vram-bank object))
            (h16 (= (gbc:sprite-height object) 16))
            (ti (if h16 (logand (gbc:sprite-tile object) #xFE) (gbc:sprite-tile object)))
            (tc (if h16 2 1))
            (prov (chroma-resolve-tile-provenance machine vb ti :tile-count tc)))
       (append prov
               (list :selection-kind :sprite
                     :sprite-index (gbc:sprite-index object)
                     :sprite-height (gbc:sprite-height object)
                     :palette-index (gbc:sprite-palette-index object)))))
    ((typep object 'gbc:gbc-vram-tile)
     (let ((prov (chroma-resolve-tile-provenance machine
                                                 (gbc:tile-bank object)
                                                 (gbc:tile-index object)
                                                 :tile-count 1)))
       (append prov (list :selection-kind :tile))))
    ((typep object 'gbc:gbc-palette)
     (let ((kind (gbc:palette-kind object))
           (idx (gbc:palette-index object)))
       (list :status :palette
             :kind kind
             :index idx
             :colors-rgb555 (gbc:palette-colors-rgb555 object)
             :summary (format nil "PAL ~A #~D"
                              (string-upcase (symbol-name kind)) idx))))
    ((typep object 'gbc:gbc-symbol)
     (let ((name (gbc:sym-name object))
           (bank (gbc:sym-bank object))
           (addr (gbc:sym-address object)))
       (list :status :symbol
             :name name
             :bank bank
             :address addr
             :summary (format nil "SYM ~A ~:[~;$~2,'0X:~]$~4,'0X"
                              name (>= bank 0) (max 0 bank) addr))))
    ((typep object 'gbc:gbc-breakpoint)
     (let ((id (gbc:bp-id object))
           (addr (gbc:bp-address object))
           (bank (gbc:bp-bank object))
           (sname (gbc:bp-symbol-name object)))
       (list :status :breakpoint
             :id id
             :address addr
             :bank bank
             :summary (format nil "BP #~D ~:[~;$~2,'0X:~]$~4,'0X~@[ (~A)~]"
                              id (>= bank 0) (max 0 bank) addr sname))))
    (t nil)))

;;; ---------------------------------------------------------------------------
;;; 4. 2bpp Tile ASCII Formatter
;;; ---------------------------------------------------------------------------

(defun %prov-0123->dots (row-str)
  "Convert '0' pixels to '.' in a 2bpp decoded row string so output uses \".123\"."
  (substitute #\. #\0 row-str))

(defun chroma-format-tile-ascii (bytes &key (width 8 width-supplied-p))
  "Decode 16B (8x8), 32B (8x16), or 64B (16x16) 2bpp Game Boy tile bytes into a
list of ASCII row strings using \".123\" characters (via DECODE-TILE-2BPP)."
  (let ((vec (%prov-coerce-u8 bytes)))
    (unless (and vec (plusp (length vec)) (zerop (mod (length vec) 16)))
      (error 'chroma-error
             :format-control "CHROMA-FORMAT-TILE-ASCII requires a positive multiple of 16 bytes, got ~S."
             :format-arguments (list (and vec (length vec)))))
    (let* ((len (length vec))
           (ntiles (floor len 16))
           (eff-width (cond
                        (width-supplied-p (max 8 (* 8 (max 1 (floor width 8)))))
                        ((= len 64) 16)
                        (t 8)))
           (cols-in-tiles (max 1 (min ntiles (floor eff-width 8))))
           (tile-rows (ceiling ntiles cols-in-tiles))
           (decoded (loop for ti from 0 below ntiles
                          collect (mapcar #'%prov-0123->dots
                                          (decode-tile-2bpp vec :offset (* ti 16)))))
           (rows nil))
      (dotimes (ty tile-rows)
        (dotimes (py 8)
          (push (with-output-to-string (out)
                  (dotimes (tx cols-in-tiles)
                    (let ((tidx (+ (* ty cols-in-tiles) tx)))
                      (if (< tidx ntiles)
                          (write-string (nth py (nth tidx decoded)) out)
                          (write-string "........" out)))))
                rows)))
      (nreverse rows))))

;;; ---------------------------------------------------------------------------
;;; 5. Agent Edit-Intent Packet Builder
;;; ---------------------------------------------------------------------------

(defun %prov-disassemble-writer-snippet (machine pc &optional (count 8))
  "Disassemble up to COUNT SM83 instructions starting at writer PC on MACHINE."
  (when (and machine
             (integerp pc)
             (fboundp 'gbc:gbc-open-p) (gbc:gbc-open-p machine)
             (fboundp 'gbc:disassemble-range)
             (fboundp 'gbc:format-instruction))
    (ignore-errors
      (let* ((symtab (and (fboundp 'gbc:gbc-symbol-table) (gbc:gbc-symbol-table machine)))
             (insns (gbc:disassemble-range machine pc count :symbol-table symtab)))
        (mapcar #'gbc:format-instruction insns)))))

(defun %prov-emit-deftile-snippet (base-name bytes)
  "Emit one or more (DEFTILE ...) forms for 16*N byte vector BYTES."
  (let ((vec (%prov-coerce-u8 bytes)))
    (when (and vec (plusp (length vec)) (zerop (mod (length vec) 16)))
      (let ((ntiles (floor (length vec) 16)))
        (with-output-to-string (out)
          (dotimes (ti ntiles)
            (when (plusp ti) (terpri out))
            (let ((rows (mapcar #'%prov-0123->dots
                                (decode-tile-2bpp vec :offset (* ti 16))))
                  (tname (if (= ntiles 1)
                             base-name
                             (format nil "~A_T~D" base-name ti))))
              (format out "(deftile '~A~%  '(" tname)
              (loop for r in rows for ri from 0 do
                (when (plusp ri) (format out "~%    "))
                (format out "~S" r))
              (format out ")~%  :bank :rom0)"))))))))

(defun %prov-format-palette-specs (palette-rgb555)
  "Format PALETTE-RGB555 (vector or list of 4 RGB555 words) into descriptive strings."
  (when palette-rgb555
    (let ((vals (cond
                  ((%prov-u8-vector-p palette-rgb555) (coerce palette-rgb555 'list))
                  ((listp palette-rgb555) palette-rgb555)
                  (t nil))))
      (loop for c in vals
            for i from 0
            when (integerp c)
              collect (format nil "C~D=$~4,'0X (~A)" i (logand c #x7FFF)
                              (%prov-rgb555->hex24 (logand c #x7FFF)))))))

(defun chroma-build-edit-intent-packet (machine &key object orig-bytes edited-bytes
                                                     provenance palette-rgb555 notes)
  "Build a structured Agent Edit-Intent handoff packet for a live VRAM/sprite/tile edit.
Returns a plist (:PACKET PLIST :CHROMA-CODE STRING :PROMPT STRING) containing:
  - ROM title & CRC32
  - Target VRAM bank/tile/address + provenance status + exact ROM matches OR writer PC/bank/symbol
  - Before/After 2bpp ASCII art and hex bytes
  - Palette RGB555 values (when provided)
  - Ready-to-paste CHROMA (deftile ...) / (chroma-apply-rom-patch ...) snippet, or
    compressed-tile loader disassembly & repacking guidance when :STATUS is :COMPRESSED."
  (let* ((prov (or provenance
                   (and machine object (chroma-resolve-selection-provenance machine object))))
         (status (or (getf prov :status) :unknown))
         (vb (or (getf prov :vram-bank) 0))
         (ti (or (getf prov :tile-index) 0))
         (tc (or (getf prov :tile-count) 1))
         (vram-addr (or (getf prov :vram-addr) (+ #x8000 (* ti 16))))
         (matches (getf prov :matches))
         (writer-valid-p (getf prov :writer-valid-p))
         (writer-kind (getf prov :writer-kind))
         (writer-pc (or (getf prov :writer-pc) 0))
         (writer-bank (or (getf prov :writer-bank) 0))
         (writer-sym (getf prov :writer-symbol))
         (dma-src (or (getf prov :dma-src) 0))
         (orig (%prov-coerce-u8 (or orig-bytes (getf prov :tile-bytes))))
         (edited (%prov-coerce-u8 edited-bytes))
         (active-bytes (or edited orig))
         (rom-title (or (and machine (fboundp 'gbc:gbc-rom-title) (gbc:gbc-rom-title machine)) ""))
         (rom-crc32 (or (and machine (fboundp 'gbc:gbc-rom-crc32) (gbc:gbc-rom-crc32 machine)) 0))
         (orig-hex (%prov-bytes->hex orig))
         (edited-hex (%prov-bytes->hex edited))
         (orig-ascii (when (and orig (plusp (length orig)) (zerop (mod (length orig) 16)))
                       (chroma-format-tile-ascii orig)))
         (edited-ascii (when (and edited (plusp (length edited)) (zerop (mod (length edited) 16)))
                         (chroma-format-tile-ascii edited)))
         (pal-descs (%prov-format-palette-specs palette-rgb555))
         (loader-disasm (when (and (eq status :compressed) writer-valid-p)
                          (%prov-disassemble-writer-snippet machine writer-pc 8)))
         (tile-sym-name (format nil "EDITED_B~D_T~2,'0X" vb ti))
         (chroma-code
           (with-output-to-string (out)
             (format out ";;;; CHROMA Edit-Intent Snippet — ROM ~S (CRC32 $~8,'0X)~%"
                     rom-title rom-crc32)
             (format out ";;;; Target: VRAM Bank ~D Tile #$~2,'0X (@$~4,'0X, ~D tile~:P) | Status: ~S~%"
                     vb ti vram-addr tc status)
             (when active-bytes
               (let ((dt (%prov-emit-deftile-snippet tile-sym-name active-bytes)))
                 (when dt
                   (terpri out)
                   (write-string dt out)
                   (terpri out))))
             (cond
               ((and (member status '(:exact-rom :multi-rom)) matches)
                (let* ((m0 (first matches))
                       (mbank (getf m0 :bank))
                       (maddr (getf m0 :addr))
                       (moff (getf m0 :offset))
                       (patch-hex (if (plusp (length edited-hex)) edited-hex orig-hex)))
                  (format out "~%;; Direct ROM match at bank $~2,'0X addr $~4,'0X (file offset $~X)~%"
                          mbank maddr moff)
                  (when (> (length matches) 1)
                    (format out ";; Note: ~D identical matches exist in ROM; first match shown.~%"
                            (length matches)))
                  (format out "(chroma-apply-rom-patch ledger machine #x~4,'0X ~S :bank ~D :label ~S)~%"
                          maddr patch-hex mbank
                          (format nil "Tile B~D #$~2,'0X" vb ti))))
               ((eq status :compressed)
                (format out "~%;; COMPRESSED / GENERATED TILE — no uncompressed match in ROM.~%")
                (format out ";; Live writer: ~A at $~2,'0X:$~4,'0X~@[ (~A)~]~@[ dma-src=$~4,'0X~]~%"
                        (or writer-kind :cpu) writer-bank writer-pc writer-sym
                        (when (plusp dma-src) dma-src))
                (format out ";; Action: locate/repack compressed tile source or hook/patch the loader routine.~%")
                (when loader-disasm
                  (format out ";; Loader disassembly at $~2,'0X:$~4,'0X:~%" writer-bank writer-pc)
                  (dolist (line loader-disasm)
                    (format out ";;   ~A~%" line))))
               (t
                (format out "~%;; Unmatched VRAM tile (no exact ROM match or recorded writer yet).~%")
                (format out ";; Enable VRAM provenance tracking (gbc-vram-prov-start) and reload the screen.~%")))))
         (prompt
           (with-output-to-string (out)
             (format out "# CHROMA Edit-Intent Packet~%~%")
             (format out "- **ROM**: ~A (CRC32 `$~8,'0X`)~%"
                     (if (plusp (length rom-title)) rom-title "<untitled>")
                     rom-crc32)
             (format out "- **Target**: VRAM Bank ~D, Tile `#$~2,'0X` (`$~4,'0X`, ~D tile~:P)~%"
                     vb ti vram-addr tc)
             (format out "- **Provenance**: `~S` — ~A~%"
                     status (or (getf prov :summary) "unmatched"))
             (when matches
               (format out "- **ROM Matches (~D)**:~%" (length matches))
               (dolist (m matches)
                 (format out "  - Bank `$~2,'0X`, Addr `$~4,'0X`, Offset `$~X`~%"
                         (getf m :bank) (getf m :addr) (getf m :offset))))
             (when writer-valid-p
               (format out "- **VRAM Writer**: `~S` at `$~2,'0X:$~4,'0X`~@[ (`~A`)~]~@[ DMA src `$~4,'0X`~]~%"
                       writer-kind writer-bank writer-pc writer-sym
                       (when (plusp dma-src) dma-src)))
             (when pal-descs
               (format out "- **Palette RGB555**: ~{~A~^, ~}~%" pal-descs))
             (when (and notes (plusp (length (princ-to-string notes))))
               (format out "- **Notes**: ~A~%" notes))
             (when orig-ascii
               (format out "~%## Before (2bpp ASCII + Hex)~%```text~%~{~A~%~}```~%Hex: `~A`~%"
                       orig-ascii orig-hex))
             (when edited-ascii
               (format out "~%## After (2bpp ASCII + Hex)~%```text~%~{~A~%~}```~%Hex: `~A`~%"
                       edited-ascii edited-hex))
             (when (eq status :compressed)
               (format out "~%## Compressed / Generated Tile Guidance~%")
               (format out "This tile has no direct uncompressed match in ROM and was written by `~S` at `$~2,'0X:$~4,'0X`~@[ (`~A`)~]. Locate and repack the compressed source asset or patch the loader routine rather than overwriting raw ROM bytes blindly.~%"
                       writer-kind writer-bank writer-pc writer-sym)
               (when loader-disasm
                 (format out "~%```asm~%~{~A~%~}```~%" loader-disasm)))
             (format out "~%## CHROMA Snippet~%```lisp~%~A```~%" chroma-code)))
         (packet (list :rom-title rom-title
                       :rom-crc32 rom-crc32
                       :status status
                       :vram-bank vb
                       :tile-index ti
                       :tile-count tc
                       :vram-addr vram-addr
                       :matches matches
                       :writer (list :valid-p (and writer-valid-p t)
                                     :kind writer-kind
                                     :pc writer-pc
                                     :bank writer-bank
                                     :symbol writer-sym
                                     :dma-src dma-src)
                       :orig-hex orig-hex
                       :edited-hex edited-hex
                       :orig-ascii orig-ascii
                       :edited-ascii edited-ascii
                       :palette-rgb555 palette-rgb555
                       :loader-disasm loader-disasm
                       :notes notes
                       :provenance prov)))
    (list :packet packet
          :chroma-code chroma-code
          :prompt prompt)))

;;; ---------------------------------------------------------------------------
;;; 6. Safe Wayland Clipboard Copy with Headless Storage
;;; ---------------------------------------------------------------------------

(defun chroma-copy-to-clipboard (text)
  "Copy TEXT via wl-copy when WAYLAND_DISPLAY is active and wl-copy is available,
always storing the last copied string in *%LAST-CLIPBOARD-TEXT* for headless tests.
Returns T if wl-copy succeeded, or :STORED otherwise."
  (let ((str (cond
               ((null text) "")
               ((stringp text) text)
               (t (princ-to-string text)))))
    (setf *%last-clipboard-text* str)
    (let ((wl-disp (ignore-errors (uiop:getenv "WAYLAND_DISPLAY"))))
      (if (and wl-disp (plusp (length wl-disp)))
          (handler-case
              (with-input-from-string (in str)
                (let ((proc (sb-ext:run-program "wl-copy" nil
                                                :search t
                                                :input in
                                                :output nil
                                                :error nil
                                                :wait t)))
                  (if (and proc (zerop (sb-ext:process-exit-code proc)))
                      t
                      :stored)))
            (error () :stored))
          :stored))))
