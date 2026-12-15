;;;; CHROMA Wave 7 Track 2: Live LCD -> SPR/PAL Round-Trip & Closed-Loop Commit Bar.
;;;;
;;;; Provides:
;;;;   - CHROMA-LOAD-SPRITE-INTO-EDITOR  (pulls live 8x8/8x16 VRAM + real hardware palette into SPR)
;;;;   - CHROMA-LOAD-PALETTE-INTO-EDITOR (pulls live CGB palette into PAL without emulator reset)
;;;;   - CHROMA-EDITOR-SNAPSHOT-BYTES    (original u8 snapshot bytes: 16/32/64B SPR or 8B PAL)
;;;;   - CHROMA-EDITOR-MODIFIED-P        (zero-alloc comparison of live editor vs snapshot)
;;;;   - CHROMA-EDITOR-PROVENANCE        (cached ROM provenance plist)
;;;;   - CHROMA-REVERT-EDITOR-VRAM       (restores snapshot into editor + live VRAM/PAL, 0 reset)
;;;;   - CHROMA-COMMIT-EDITOR-TO-PATCH   (commits edited SPR/PAL to ROM patch ledger if matched)
;;;;   - CHROMA-EMIT-EDITOR-TO-CODE      (exports CHROMA Lisp & sends to HACK -> CODE)
;;;;   - CHROMA-HANDOFF-EDITOR-TO-AGENT  (builds edit-intent packet -> HACK -> CODE + clipboard)
;;;;   - UI-CHROMA-COMMIT-BAR            (single-row Motif bar with 4 actions, 0 B idle render)

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Editor Snapshot Registry & Guarded Track-1 Interop Fallbacks
;;; ---------------------------------------------------------------------------

(defvar *%chroma-editor-snapshots*
  (make-hash-table :test #'eq :weakness :key)
  "Weak map from visual editor instance (UI-CHROMA-METASPRITE-EDITOR or
UI-CHROMA-PALETTE-EDITOR) to its live-roundtrip snapshot plist.")

(defvar *%lr-last-clipboard-text* nil
  "Fallback clipboard cache used when Track 1 CHROMA-COPY-TO-CLIPBOARD is not loaded.")

(defun %lr-resolve-machine (explicit-machine &optional app editor)
  "Resolve live GBC machine from EXPLICIT-MACHINE, EDITOR, APP, or *ACTIVE-GBC-STUDIO*."
  (or explicit-machine
      (when editor
        (cond
          ((typep editor 'ui-chroma-metasprite-editor)
           (or (metasprite-editor-machine editor)
               (let ((eapp (metasprite-editor-app editor)))
                 (and eapp (typep eapp 'gbc:gbc-studio-app)
                      (fboundp 'gbc:studio-machine)
                      (gbc:studio-machine eapp)))))
          ((typep editor 'ui-chroma-palette-editor)
           (palette-editor-machine editor))))
      (and app
           (typep app 'gbc:gbc-studio-app)
           (fboundp 'gbc:studio-machine)
           (gbc:studio-machine app))
      (and (boundp 'gbc:*active-gbc-studio*)
           gbc:*active-gbc-studio*
           (fboundp 'gbc:studio-machine)
           (gbc:studio-machine gbc:*active-gbc-studio*))))

(defun %lr-resolve-ledger (explicit-ledger &optional app)
  "Resolve CHROMA-PATCH-LEDGER from EXPLICIT-LEDGER or APP's studio-patch-ledger."
  (or explicit-ledger
      (and app
           (typep app 'gbc:gbc-studio-app)
           (fboundp 'gbc:studio-patch-ledger)
           (funcall 'gbc:studio-patch-ledger app))))

(defun %lr-rgb555-vec->octets8 (rgb-vec)
  "Encode 4 RGB555 16-bit words into 8 little-endian (unsigned-byte 8) octets."
  (let ((out (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (i (min 4 (length rgb-vec)) out)
      (let ((w (logand (aref rgb-vec i) #x7FFF)))
        (setf (aref out (* i 2)) (logand w #xFF)
              (aref out (1+ (* i 2))) (logand (ash w -8) #xFF))))))

(defun %lr-copy-u8-vec (seq)
  (let* ((n (length seq))
         (out (make-array n :element-type '(unsigned-byte 8) :initial-element 0)))
    (if (listp seq)
        (loop for b in seq for i from 0 below n
              do (setf (aref out i) (logand b #xFF)))
        (dotimes (i n)
          (setf (aref out i) (logand (aref seq i) #xFF))))
    out))

(defun %lr-copy-rgb555-4 (seq)
  (let ((out (make-array 4 :element-type '(unsigned-byte 16) :initial-element 0)))
    (when seq
      (dotimes (i (min 4 (length seq)))
        (setf (aref out i) (logand (elt seq i) #x7FFF))))
    out))

(defun %lr-scan-rom-bytes (machine pattern &key (max-matches 8))
  "Scan MACHINE's ROM for exact occurrences of PATTERN, delegating to Track 1
CHROMA-SCAN-ROM-FOR-BYTES when fboundp, else using an identical linear scan."
  (when (and machine (gbc:gbc-open-p machine)
             (and (vectorp pattern) (not (stringp pattern)))
             (plusp (length pattern)))
    (let ((rom-sz (gbc:gbc-region-size machine :rom)))
      (when (>= rom-sz (length pattern))
        (let ((rom (gbc:gbc-read-region machine :rom 0 rom-sz)))
          (if (fboundp 'chroma-scan-rom-for-bytes)
              (funcall 'chroma-scan-rom-for-bytes rom pattern :max-matches max-matches)
              (let ((plen (length pattern))
                    (limit (- (length rom) (length pattern)))
                    (b0 (aref pattern 0))
                    (matches nil)
                    (count 0))
                (loop for off from 0 to limit
                      while (< count max-matches)
                      when (and (= (aref rom off) b0)
                                (loop for k from 1 below plen
                                      always (= (aref rom (+ off k)) (aref pattern k))))
                        do (let* ((bank (floor off #x4000))
                                  (addr (if (zerop bank)
                                            (mod off #x4000)
                                            (+ #x4000 (mod off #x4000)))))
                             (push (list :offset off :bank bank :addr addr) matches)
                             (incf count)))
                (nreverse matches))))))))

(defun %lr-resolve-tile-provenance (machine vram-bank tile-index tile-count &optional tile-bytes)
  "Resolve VRAM->ROM provenance, delegating to Track 1 CHROMA-RESOLVE-TILE-PROVENANCE
when fboundp, else computing the contract-compatible provenance plist directly."
  (if (fboundp 'chroma-resolve-tile-provenance)
      (funcall 'chroma-resolve-tile-provenance machine vram-bank tile-index
               :tile-count tile-count)
      (let* ((offset (+ (* vram-bank #x2000) (* tile-index 16)))
             (bytes (or tile-bytes
                        (gbc:gbc-read-region machine :vram offset (* tile-count 16))))
             (matches (%lr-scan-rom-bytes machine bytes :max-matches 8))
             (writer (when (and machine (fboundp 'gbc:gbc-vram-prov-entry))
                       (gbc:gbc-vram-prov-entry machine vram-bank tile-index)))
             (w-valid (and writer (getf writer :valid-p) t))
             (w-kind (or (and writer (getf writer :kind)) :none))
             (w-pc (or (and writer (getf writer :pc)) 0))
             (w-bank (or (and writer (getf writer :rom-bank)) 0))
             (w-dma (or (and writer (getf writer :dma-src)) 0))
             (w-sym (when (and w-valid (gbc:gbc-symbol-table machine)
                               (fboundp 'gbc:resolve-address))
                      (multiple-value-bind (sym off)
                          (gbc:resolve-address (gbc:gbc-symbol-table machine) w-pc :bank w-bank)
                        (declare (ignore off))
                        (when sym (gbc:sym-name sym)))))
             (status (cond
                       ((= (length matches) 1) :exact-rom)
                       ((> (length matches) 1) :multi-rom)
                       (w-valid :compressed)
                       (t :unknown)))
             (summary (case status
                        (:exact-rom
                         (let ((m0 (first matches)))
                           (format nil "ROM $~2,'0X:$~4,'0X" (getf m0 :bank) (getf m0 :addr))))
                        (:multi-rom
                         (let ((m0 (first matches)))
                           (format nil "ROM $~2,'0X:$~4,'0X (+~D)"
                                   (getf m0 :bank) (getf m0 :addr) (1- (length matches)))))
                        (:compressed
                         (format nil "COMPRESSED (~A $~2,'0X:$~4,'0X)" w-kind w-bank w-pc))
                        (otherwise "VRAM LIVE"))))
        (list :status status
              :vram-bank vram-bank
              :tile-index tile-index
              :tile-count tile-count
              :vram-addr (+ #x8000 (* tile-index 16))
              :tile-bytes (%lr-copy-u8-vec bytes)
              :matches matches
              :writer-valid-p w-valid
              :writer-kind w-kind
              :writer-pc w-pc
              :writer-bank w-bank
              :writer-symbol w-sym
              :dma-src w-dma
              :summary summary))))

(defun %lr-format-hex-bytes (octets)
  (with-output-to-string (out)
    (when (and octets (vectorp octets) (not (stringp octets)))
      (dotimes (i (length octets))
        (when (plusp i) (write-char #\Space out))
        (format out "~2,'0X" (aref octets i))))))

(defun %lr-fallback-build-edit-intent (machine &key object orig-bytes edited-bytes provenance
                                                    palette-rgb555 notes)
  "Contract-compatible fallback for CHROMA-BUILD-EDIT-INTENT-PACKET when Track 1 is not loaded."
  (let* ((title (or (and machine (gbc:gbc-rom-title machine)) "UNKNOWN"))
         (crc (or (and machine (gbc:gbc-rom-crc32 machine)) 0))
         (status (or (and provenance (getf provenance :status)) :unknown))
         (matches (and provenance (getf provenance :matches)))
         (m0 (first matches))
         (chroma-code
           (cond
             ((and m0 edited-bytes)
              (format nil "(chroma-apply-rom-patch ledger machine #x~4,'0X ~S :bank ~D :label \"live-edit\")"
                      (getf m0 :addr) (%lr-format-hex-bytes edited-bytes) (getf m0 :bank)))
             ((and edited-bytes (>= (length edited-bytes) 16))
              (format nil ";; Edited 2bpp tile bytes (~D B): ~A"
                      (length edited-bytes) (%lr-format-hex-bytes edited-bytes)))
             (t ";; Live CHROMA edit intent")))
         (prompt
           (with-output-to-string (out)
             (format out ";;;; CHROMA Edit-Intent Handoff~%")
             (format out ";;;; ROM: ~S (CRC32 #x~8,'0X)~%" title crc)
             (format out ";;;; Provenance: ~S (~A)~%"
                     status (or (and provenance (getf provenance :summary)) "LIVE"))
             (when (eq status :compressed)
               (format out ";;;; Note: Tile appears generated/compressed by writer ~A at $~2,'0X:$~4,'0X~@[ (~A)~].~%"
                       (getf provenance :writer-kind)
                       (or (getf provenance :writer-bank) 0)
                       (or (getf provenance :writer-pc) 0)
                       (getf provenance :writer-symbol)))
             (when orig-bytes
               (format out ";;;; Orig bytes:   ~A~%" (%lr-format-hex-bytes orig-bytes)))
             (when edited-bytes
               (format out ";;;; Edited bytes: ~A~%" (%lr-format-hex-bytes edited-bytes)))
             (when (and notes (plusp (length notes)))
               (format out ";;;; Notes: ~A~%" notes))
             (format out "~%~A~%" chroma-code)))
         (pkt (list :rom-title title
                    :rom-crc32 crc
                    :object object
                    :status status
                    :provenance provenance
                    :orig-bytes orig-bytes
                    :edited-bytes edited-bytes
                    :palette-rgb555 palette-rgb555
                    :notes notes)))
    (list :packet pkt :chroma-code chroma-code :prompt prompt)))

(defun %lr-copy-to-clipboard (text)
  "Copy TEXT via Track 1 CHROMA-COPY-TO-CLIPBOARD when fboundp, else store locally."
  (if (fboundp 'chroma-copy-to-clipboard)
      (funcall 'chroma-copy-to-clipboard text)
      (progn
        (setf *%lr-last-clipboard-text* text)
        :stored)))

;;; ---------------------------------------------------------------------------
;;; 2. Live Sprite & Palette Pull into Editors (Zero Reset)
;;; ---------------------------------------------------------------------------

(defun %lr-decode-tiles-into-frame-buf (frame-buf tile-bytes tile-count)
  "Decode TILE-COUNT (1 or 2) consecutive 16-byte 2bpp tiles into 16x16 FRAME-BUF."
  (fill frame-buf 0)
  (dotimes (ty (min 2 tile-count))
    (let* ((start (* ty 16))
           (end (+ start 16)))
      (when (<= end (length tile-bytes))
        (let ((rows (decode-tile-2bpp (subseq tile-bytes start end)))
              (oy (* ty 8)))
          (loop for row in rows
                for y from 0 below 8
                do (let ((row-off (* (+ oy y) 16)))
                     (dotimes (x 8)
                       (let* ((ch (char row x))
                              (ci (case ch (#\. 0) (#\1 1) (#\2 2) (#\3 3) (otherwise 0))))
                         (setf (aref frame-buf (+ row-off x)) ci)))))))))
  frame-buf)

(defun %lr-fetch-hardware-palette (machine pal-kind pal-idx)
  "Fetch 4 RGB555 words from MACHINE's hardware CGB palettes (BG or OBJ)."
  (when (and machine (gbc:gbc-open-p machine))
    (multiple-value-bind (bg-pals obj-pals) (gbc:gbc-palettes machine)
      (let* ((list (if (eq pal-kind :obj) obj-pals bg-pals))
             (pal (and (< pal-idx (length list)) (nth pal-idx list))))
        (when pal
          (%lr-copy-rgb555-4 (gbc:palette-colors-rgb555 pal)))))))

(defun chroma-load-sprite-into-editor (editor machine sprite-or-tile &key palette-rgb555)
  "Pull live 8x8 or 8x16 2bpp VRAM tile bytes and real hardware CGB palette from
MACHINE for SPRITE-OR-TILE (GBC:GBC-OAM-SPRITE or GBC:GBC-VRAM-TILE) into
UI-CHROMA-METASPRITE-EDITOR without resetting the emulator.
Records an original snapshot + ROM provenance and returns the snapshot plist."
  (check-type editor ui-chroma-metasprite-editor)
  (unless (and machine (gbc:gbc-open-p machine))
    (error 'chroma-error
           :format-control "CHROMA-LOAD-SPRITE-INTO-EDITOR requires an open GBC machine."))
  (multiple-value-bind (vram-bank tile-base size-mode tile-count pal-kind pal-idx spr-name)
      (etypecase sprite-or-tile
        (gbc:gbc-oam-sprite
         (let* ((h16 (= (gbc:sprite-height sprite-or-tile) 16))
                (raw-t (gbc:sprite-tile sprite-or-tile))
                (tbase (if h16 (logand raw-t #xFE) raw-t))
                (vbank (logand (or (gbc:sprite-vram-bank sprite-or-tile) 0) 1))
                (pidx (logand (or (gbc:sprite-palette-index sprite-or-tile) 0) 7)))
           (values vbank tbase (if h16 :8x16 :8x8) (if h16 2 1) :obj pidx
                   (format nil "oam~D-t~2,'0X" (gbc:sprite-index sprite-or-tile) tbase))))
        (gbc:gbc-vram-tile
         (let ((vbank (logand (or (gbc:tile-bank sprite-or-tile) 0) 1))
               (tbase (gbc:tile-index sprite-or-tile)))
           (values vbank tbase :8x8 1 :bg 0
                   (format nil "tile-b~D-~2,'0X" vbank tbase)))))
    (let* ((vram-off (+ (* vram-bank #x2000) (* tile-base 16)))
           (byte-len (* tile-count 16))
           (raw (gbc:gbc-read-region machine :vram vram-off byte-len))
           (orig-bytes (%lr-copy-u8-vec raw))
           (pal-rgb (if palette-rgb555
                        (%lr-copy-rgb555-4 palette-rgb555)
                        (or (%lr-fetch-hardware-palette machine pal-kind pal-idx)
                            (%lr-copy-rgb555-4 (metasprite-editor-palette editor)))))
           (frame0 (aref (metasprite-editor-frames editor) 0)))
      ;; Decode pixels and update editor slots WITHOUT triggering spurious VRAM write-back
      (%lr-decode-tiles-into-frame-buf frame0 orig-bytes tile-count)
      (setf (slot-value editor 'size-mode) size-mode
            (slot-value editor 'active-frame) 0
            (slot-value editor 'hitbox) (%metasprite-clamp-hitbox (slot-value editor 'hitbox) size-mode)
            (metasprite-editor-tile-base editor) tile-base
            (metasprite-editor-vram-bank editor) vram-bank
            (metasprite-editor-name editor) spr-name
            (metasprite-editor-obj-palette editor) pal-idx
            (metasprite-editor-palette editor) pal-rgb)
      (unless (metasprite-editor-machine editor)
        (setf (metasprite-editor-machine editor) machine))
      (%metasprite-refresh-cache editor)
      (generix.ui:ui-invalidate editor)
      ;; Resolve ROM provenance and store snapshot
      (let* ((prov (%lr-resolve-tile-provenance machine vram-bank tile-base tile-count orig-bytes))
             (snap (list :kind :sprite
                         :vram-bank vram-bank
                         :tile-base tile-base
                         :tile-count tile-count
                         :size-mode size-mode
                         :orig-bytes orig-bytes
                         :palette-rgb555 (%lr-copy-rgb555-4 pal-rgb)
                         :source-object sprite-or-tile
                         :provenance prov)))
        (setf (gethash editor *%chroma-editor-snapshots*) snap)
        snap))))

(defun chroma-load-palette-into-editor (editor machine palette)
  "Pull live CGB PALETTE (GBC:GBC-PALETTE) into UI-CHROMA-PALETTE-EDITOR without
resetting the emulator. Records an original snapshot and returns the snapshot plist."
  (check-type editor ui-chroma-palette-editor)
  (check-type palette gbc:gbc-palette)
  (let* ((pkind (gbc:palette-kind palette))
         (pidx (logand (gbc:palette-index palette) 7))
         (orig-rgb (%lr-copy-rgb555-4 (gbc:palette-colors-rgb555 palette)))
         (orig-bytes (%lr-rgb555-vec->octets8 orig-rgb))
         (pname (format nil "~A_PAL_~D" (if (eq pkind :obj) "OBJ" "BG") pidx))
         (matches (when (and machine (gbc:gbc-open-p machine))
                    (%lr-scan-rom-bytes machine orig-bytes :max-matches 8)))
         (prov (list :status (cond
                               ((= (length matches) 1) :exact-rom)
                               ((> (length matches) 1) :multi-rom)
                               (t :palette))
                     :kind pkind
                     :index pidx
                     :matches matches
                     :summary (if matches
                                  (let ((m0 (first matches)))
                                    (format nil "ROM $~2,'0X:$~4,'0X"
                                            (getf m0 :bank) (getf m0 :addr)))
                                  (format nil "PAL ~A #~D"
                                          (if (eq pkind :obj) "OBJ" "BG") pidx)))))
    (setf (palette-editor-name editor) pname
          (palette-editor-kind editor) pkind
          (palette-editor-index editor) pidx)
    (dotimes (i 4)
      (setf (aref (palette-editor-colors editor) i) (aref orig-rgb i)))
    (unless (palette-editor-machine editor)
      (setf (palette-editor-machine editor) machine))
    (generix.ui:ui-invalidate editor)
    (let ((snap (list :kind :palette
                      :pal-kind pkind
                      :pal-index pidx
                      :orig-rgb555 (%lr-copy-rgb555-4 orig-rgb)
                      :orig-bytes orig-bytes
                      :source-object palette
                      :provenance prov)))
      (setf (gethash editor *%chroma-editor-snapshots*) snap)
      snap)))

;;; ---------------------------------------------------------------------------
;;; 3. Snapshot Inspection, Zero-Alloc Modified Check & Live Revert
;;; ---------------------------------------------------------------------------

(defun chroma-editor-snapshot-bytes (editor)
  "Return a copy of EDITOR's original snapshot byte vector (16/32/64B for SPR,
8B little-endian RGB555 for PAL), or NIL if no snapshot has been loaded."
  (let* ((snap (and editor (gethash editor *%chroma-editor-snapshots*)))
         (bytes (and snap (getf snap :orig-bytes))))
    (when bytes
      (%lr-copy-u8-vec bytes))))

(defun chroma-editor-provenance (editor)
  "Return the cached provenance plist for EDITOR's loaded snapshot, or NIL."
  (let ((snap (and editor (gethash editor *%chroma-editor-snapshots*))))
    (and snap (getf snap :provenance))))

(defun %lr-editor-current-bytes (editor)
  "Encode EDITOR's live edited bytes into a fresh simple (unsigned-byte 8) vector."
  (etypecase editor
    (ui-chroma-metasprite-editor
     (let* ((mode (metasprite-editor-size-mode editor))
            (buf (%metasprite-active-buf editor)))
       (multiple-value-bind (sw sh tx-count ty-count) (%metasprite-mode-dims mode)
         (declare (ignore sw sh))
         (let* ((tcount (* tx-count ty-count))
                (out (make-array (* tcount 16) :element-type '(unsigned-byte 8) :initial-element 0))
                (tmp (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
           (dotimes (ty ty-count out)
             (dotimes (tx tx-count)
               (let ((sub-idx (%metasprite-subtile-index mode tx ty)))
                 (%metasprite-encode-subtile buf tx ty tmp)
                 (replace out tmp :start1 (* sub-idx 16) :end1 (+ (* sub-idx 16) 16)))))))))
    (ui-chroma-palette-editor
     (%lr-rgb555-vec->octets8 (palette-editor-colors editor)))))

(defun %lr-editor-modified-p-zero-alloc (editor scratch16)
  "Compare EDITOR's live pixels/colors against its stored snapshot with ZERO consing.
SCRATCH16 must be a pre-allocated 16-byte (unsigned-byte 8) array."
  (let ((snap (and editor (gethash editor *%chroma-editor-snapshots*))))
    (unless snap
      (return-from %lr-editor-modified-p-zero-alloc nil))
    (let ((orig (getf snap :orig-bytes)))
      (unless (and orig (vectorp orig) (not (stringp orig)))
        (return-from %lr-editor-modified-p-zero-alloc nil))
      (typecase editor
        (ui-chroma-metasprite-editor
         (let* ((mode (metasprite-editor-size-mode editor))
                (buf (%metasprite-active-buf editor)))
           (multiple-value-bind (sw sh tx-count ty-count) (%metasprite-mode-dims mode)
             (declare (ignore sw sh))
             (let ((tcount (* tx-count ty-count)))
               (when (/= (length orig) (* tcount 16))
                 (return-from %lr-editor-modified-p-zero-alloc t))
               (dotimes (ty ty-count nil)
                 (dotimes (tx tx-count)
                   (let* ((sub-idx (%metasprite-subtile-index mode tx ty))
                          (base (* sub-idx 16)))
                     (%metasprite-encode-subtile buf tx ty scratch16)
                     (dotimes (k 16)
                       (when (/= (aref scratch16 k) (aref orig (+ base k)))
                         (return-from %lr-editor-modified-p-zero-alloc t))))))))))
        (ui-chroma-palette-editor
         (let ((cols (palette-editor-colors editor)))
           (when (/= (length orig) 8)
             (return-from %lr-editor-modified-p-zero-alloc t))
           (dotimes (i 4 nil)
             (let ((w (logand (aref cols i) #x7FFF)))
               (when (or (/= (logand w #xFF) (aref orig (* i 2)))
                         (/= (logand (ash w -8) #xFF) (aref orig (1+ (* i 2)))))
                 (return-from %lr-editor-modified-p-zero-alloc t))))))
        (otherwise nil)))))

(defparameter *%lr-shared-scratch16*
  (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))

(defun chroma-editor-modified-p (editor)
  "Return T if EDITOR's current live pixels/colors differ from its stored snapshot,
or NIL if synced or no snapshot exists."
  (%lr-editor-modified-p-zero-alloc editor *%lr-shared-scratch16*))

(defun chroma-revert-editor-vram (editor machine)
  "Restore original snapshot bytes back into EDITOR and live into MACHINE
(via CHROMA-HOT-PATCH-TILE for SPR or CHROMA-HOT-PATCH-PALETTE for PAL) with
ZERO emulator reset. Returns T if reverted, NIL if no snapshot."
  (let ((snap (and editor (gethash editor *%chroma-editor-snapshots*))))
    (unless snap
      (return-from chroma-revert-editor-vram nil))
    (let ((m (%lr-resolve-machine machine nil editor)))
      (ecase (getf snap :kind)
        (:sprite
         (let* ((orig (getf snap :orig-bytes))
                (vbank (getf snap :vram-bank))
                (tbase (getf snap :tile-base))
                (tcount (getf snap :tile-count))
                (smode (or (getf snap :size-mode) (if (= tcount 2) :8x16 :8x8)))
                (frame0 (aref (metasprite-editor-frames editor) 0)))
           (%lr-decode-tiles-into-frame-buf frame0 orig tcount)
           (setf (slot-value editor 'size-mode) smode
                 (slot-value editor 'active-frame) 0
                 (metasprite-editor-tile-base editor) tbase
                 (metasprite-editor-vram-bank editor) vbank)
           (%metasprite-refresh-cache editor)
           (when (and m (gbc:gbc-open-p m))
             (dotimes (k tcount)
               (let ((slice (subseq orig (* k 16) (+ (* k 16) 16))))
                 (chroma-hot-patch-tile m (+ tbase k) slice :vram-bank vbank))))
           (generix.ui:ui-invalidate editor)
           t))
        (:palette
         (let ((orig-rgb (getf snap :orig-rgb555))
               (pkind (getf snap :pal-kind))
               (pidx (getf snap :pal-index)))
           (setf (palette-editor-kind editor) pkind
                 (palette-editor-index editor) pidx)
           (dotimes (i 4)
             (setf (aref (palette-editor-colors editor) i) (aref orig-rgb i)))
           (when (and m (gbc:gbc-open-p m))
             (chroma-hot-patch-palette m pkind pidx (palette-editor-colors editor)))
           (generix.ui:ui-invalidate editor)
           t))))))

;;; ---------------------------------------------------------------------------
;;; 4. Closed-Loop Commit to Patch Ledger, Emit to Code & Agent Handoff
;;; ---------------------------------------------------------------------------

(defun chroma-commit-editor-to-patch (editor ledger machine &key label)
  "Commit EDITOR's edited bytes into LEDGER and live MACHINE ROM:
  - UI-CHROMA-METASPRITE-EDITOR: uses cached/fresh VRAM->ROM provenance. When an
    exact or multi ROM match exists, applies CHROMA-APPLY-ROM-PATCH, advances
    snapshot baseline so CHROMA-EDITOR-MODIFIED-P clears, and returns
    (:OK T :ENTRY ENTRY :PROVENANCE PROV). Otherwise returns
    (:OK NIL :REASON :COMPRESSED :PROVENANCE PROV).
  - UI-CHROMA-PALETTE-EDITOR: searches ROM for original 8B little-endian RGB555
    bytes; if found, applies CHROMA-APPLY-ROM-PATCH and returns
    (:OK T :ENTRY ENTRY :MATCH MATCH), else (:OK NIL :REASON :NOT-FOUND-IN-ROM)."
  (unless ledger
    (error 'chroma-error :format-control "CHROMA-COMMIT-EDITOR-TO-PATCH requires a CHROMA-PATCH-LEDGER."))
  (let* ((m (%lr-resolve-machine machine nil editor))
         (snap (and editor (gethash editor *%chroma-editor-snapshots*))))
    (unless (and m (gbc:gbc-open-p m))
      (error 'chroma-error :format-control "CHROMA-COMMIT-EDITOR-TO-PATCH requires an open GBC machine."))
    (etypecase editor
      (ui-chroma-metasprite-editor
       (let* ((current-bytes (%lr-editor-current-bytes editor))
              (vbank (if snap (getf snap :vram-bank) (metasprite-editor-vram-bank editor)))
              (tbase (if snap (getf snap :tile-base) (metasprite-editor-tile-base editor)))
              (tcount (max 1 (truncate (length current-bytes) 16)))
              (prov (or (and snap (getf snap :provenance))
                        (%lr-resolve-tile-provenance m vbank tbase tcount
                                                     (or (and snap (getf snap :orig-bytes))
                                                         current-bytes))))
              (matches (getf prov :matches)))
         (if (and matches (consp matches))
             (let* ((m0 (first matches))
                    (bank (getf m0 :bank))
                    (addr (getf m0 :addr))
                    (patch-lbl (or label
                                   (format nil "SPR ~A ($~2,'0X:$~4,'0X)"
                                           (metasprite-editor-name editor) bank addr)))
                    (entry (chroma-apply-rom-patch ledger m addr current-bytes
                                                   :bank bank :label patch-lbl))
                    (new-orig (%lr-copy-u8-vec current-bytes)))
               (when snap
                 (setf (getf snap :orig-bytes) new-orig)
                 (setf (getf prov :tile-bytes) new-orig)
                 (setf (getf snap :provenance) prov))
               (generix.ui:ui-invalidate editor)
               (list :ok t :entry entry :provenance prov))
             (list :ok nil :reason :compressed :provenance prov))))
      (ui-chroma-palette-editor
       (let* ((orig-bytes (or (and snap (getf snap :orig-bytes))
                              (%lr-editor-current-bytes editor)))
              (current-bytes (%lr-editor-current-bytes editor))
              (matches (%lr-scan-rom-bytes m orig-bytes :max-matches 8)))
         (if (and matches (consp matches))
             (let* ((m0 (first matches))
                    (bank (getf m0 :bank))
                    (addr (getf m0 :addr))
                    (patch-lbl (or label
                                   (format nil "PAL ~A #~D ($~2,'0X:$~4,'0X)"
                                           (palette-editor-kind editor)
                                           (palette-editor-index editor)
                                           bank addr)))
                    (entry (chroma-apply-rom-patch ledger m addr current-bytes
                                                   :bank bank :label patch-lbl)))
               (when snap
                 (setf (getf snap :orig-bytes) (%lr-copy-u8-vec current-bytes)
                       (getf snap :orig-rgb555) (%lr-copy-rgb555-4 (palette-editor-colors editor))))
               (generix.ui:ui-invalidate editor)
               (list :ok t :entry entry :match m0))
             (list :ok nil :reason :not-found-in-rom)))))))

(defun chroma-emit-editor-to-code (editor &key app machine)
  "Export CHROMA Lisp source for EDITOR and pipe it into HACK -> CODE via
GBC:GBC-STUDIO-SEND-TO-CODE when APP is provided. Returns the CHROMA Lisp string."
  (declare (ignore machine))
  (let ((code (etypecase editor
                (ui-chroma-metasprite-editor (export-metasprite-lisp editor))
                (ui-chroma-palette-editor (export-palette-lisp editor))
                (ui-chroma-tile-editor (export-tile-lisp editor))
                (ui-chroma-room-editor (export-scene-lisp editor)))))
    (when (and app (fboundp 'gbc:gbc-studio-send-to-code))
      (funcall 'gbc:gbc-studio-send-to-code app code))
    code))

(defun chroma-handoff-editor-to-agent (editor &key app machine notes)
  "Build an edit-intent handoff packet for EDITOR, send its prompt/code to
HACK -> CODE (when APP is provided) and copy to Wayland clipboard. Never posts
to the Generix Agent Bus. Returns the packet plist."
  (let* ((m (%lr-resolve-machine machine app editor))
         (snap (and editor (gethash editor *%chroma-editor-snapshots*)))
         (orig-bytes (and snap (getf snap :orig-bytes)))
         (edited-bytes (%lr-editor-current-bytes editor))
         (prov (and snap (getf snap :provenance)))
         (pal-rgb (cond
                    ((typep editor 'ui-chroma-metasprite-editor)
                     (%lr-copy-rgb555-4 (metasprite-editor-palette editor)))
                    ((typep editor 'ui-chroma-palette-editor)
                     (%lr-copy-rgb555-4 (palette-editor-colors editor)))
                    (t nil)))
         (obj (and snap (getf snap :source-object)))
         (result (if (fboundp 'chroma-build-edit-intent-packet)
                     (funcall 'chroma-build-edit-intent-packet m
                              :object obj
                              :orig-bytes orig-bytes
                              :edited-bytes edited-bytes
                              :provenance prov
                              :palette-rgb555 pal-rgb
                              :notes notes)
                     (%lr-fallback-build-edit-intent m
                                                     :object obj
                                                     :orig-bytes orig-bytes
                                                     :edited-bytes edited-bytes
                                                     :provenance prov
                                                     :palette-rgb555 pal-rgb
                                                     :notes notes)))
         (text (or (getf result :prompt) (getf result :chroma-code) "")))
    (when (and app (fboundp 'gbc:gbc-studio-send-to-code))
      (funcall 'gbc:gbc-studio-send-to-code app text))
    (%lr-copy-to-clipboard text)
    result))

;;; ---------------------------------------------------------------------------
;;; 5. UI-CHROMA-COMMIT-BAR (Single-Row Motif Strip, Strictly 0-B Idle Render)
;;; ---------------------------------------------------------------------------

(defparameter *%cb-btn-labels*
  #("COMMIT->PATCH" "EMIT->CODE" "AGENT PROMPT" "REVERT"))

(defparameter *%cb-btn-keywords*
  #(:commit :emit :agent :revert))

(defconstant +%cb-color-synced+   #x228A52FF)
(defconstant +%cb-color-modified+ #xC87C20FF)
(defconstant +%cb-color-rom+      #x227A88FF)
(defconstant +%cb-color-comp+     #xB86E22FF)
(defconstant +%cb-color-live+     #x465264FF)

(defclass ui-chroma-commit-bar (generix.ui:ui-node)
  ((app              :initarg :app       :initform nil :accessor commit-bar-app)
   (machine          :initarg :machine   :initform nil :accessor commit-bar-machine)
   (editor           :initarg :editor    :initform nil :accessor commit-bar-editor)
   (ledger           :initarg :ledger    :initform nil :accessor commit-bar-ledger)
   (on-status        :initarg :on-status :initform nil :accessor commit-bar-on-status)
   (last-result      :initform nil       :accessor commit-bar-last-result)
   ;; Pre-allocated scratch & cache keys for STRICTLY 0-B idle ui-render!
   (tile-scratch     :initform (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
                     :reader %cb-tile-scratch)
   (cached-mod-p     :initform :unset    :accessor %cb-cached-mod-p)
   (cached-snap-ref  :initform :unset    :accessor %cb-cached-snap-ref)
   (cached-prov-ref  :initform :unset    :accessor %cb-cached-prov-ref)
   (cached-prov-str  :initform "LIVE"    :accessor %cb-cached-prov-str)
   (cached-prov-kind :initform :live     :accessor %cb-cached-prov-kind))
  (:default-initargs :focusable-p t :min-w 340 :min-h 32 :weight 0)
  (:documentation "Compact single-row Motif commit bar for SPR/PAL live round-trip (0 B idle)."))

(defun %cb-compute-prov-label (prov)
  "Compute (VALUES short-label kind-keyword) from provenance plist PROV (only called on change)."
  (let ((st (and prov (getf prov :status)))
        (matches (and prov (getf prov :matches))))
    (cond
      ((and (member st '(:exact-rom :multi-rom)) matches)
       (let ((m0 (first matches)))
         (values (format nil "ROM $~2,'0X:$~4,'0X" (getf m0 :bank) (getf m0 :addr))
                 :rom)))
      ((eq st :compressed)
       (values "COMPRESSED" :compressed))
      (t
       (values "LIVE" :live)))))

(defun %cb-sync-cache (bar)
  "Refresh cached status/provenance strings ONLY when modified state or snapshot changed.
Strictly 0 B allocated when unchanged!"
  (let* ((ed (commit-bar-editor bar))
         (mod-p (%lr-editor-modified-p-zero-alloc ed (%cb-tile-scratch bar)))
         (snap (and ed (gethash ed *%chroma-editor-snapshots*)))
         (prov (and snap (getf snap :provenance))))
    (unless (and (eq mod-p (%cb-cached-mod-p bar))
                 (eq snap (%cb-cached-snap-ref bar))
                 (eq prov (%cb-cached-prov-ref bar)))
      (multiple-value-bind (lbl kind) (%cb-compute-prov-label prov)
        (setf (%cb-cached-mod-p bar) mod-p
              (%cb-cached-snap-ref bar) snap
              (%cb-cached-prov-ref bar) prov
              (%cb-cached-prov-str bar) lbl
              (%cb-cached-prov-kind bar) kind))))
  nil)

(defun %cb-report-status (bar text)
  (when (commit-bar-on-status bar)
    (funcall (commit-bar-on-status bar) text))
  (let ((app (commit-bar-app bar)))
    (when (and app
               (typep app 'gbc:gbc-studio-app)
               (fboundp '(setf gbc:studio-status-message)))
      (funcall #'(setf gbc:studio-status-message) text app)))
  text)

(defun %commit-bar-button-rect (node idx)
  "Node-local (VALUES x y w h) for button IDX (0..3) on the right half of the bar.
Uses pure fixnum integer arithmetic (0 B allocated)."
  (let* ((w (max 340 (generix.ui:ui-w node)))
         (gap 4)
         (pad-r 6)
         (b0 104) (b1 82) (b2 98) (b3 58)
         (sum-b (+ b0 b1 b2 b3))
         (total (+ sum-b (* 3 gap)))
         (x0 (max 140 (- w pad-r total)))
         (avail (max 120 (- w x0 pad-r (* 3 gap))))
         (scale-p (< avail sum-b))
         (w0 (if scale-p (max 40 (floor (* b0 avail) sum-b)) b0))
         (w1 (if scale-p (max 36 (floor (* b1 avail) sum-b)) b1))
         (w2 (if scale-p (max 40 (floor (* b2 avail) sum-b)) b2))
         (w3 (if scale-p (max 32 (floor (* b3 avail) sum-b)) b3))
         (y 5)
         (h (max 18 (- (generix.ui:ui-h node) 10))))
    (ecase idx
      (0 (values x0 y w0 h))
      (1 (values (+ x0 w0 gap) y w1 h))
      (2 (values (+ x0 w0 gap w1 gap) y w2 h))
      (3 (values (+ x0 w0 gap w1 gap w2 gap) y w3 h)))))

(defmethod generix.ui:ui-render ((node ui-chroma-commit-bar) canvas theme root)
  (%cb-sync-cache node)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (hi (generix.theme:bevel-ramp-hi cr))
         (lo (generix.theme:bevel-ramp-lo cr))
         (mod-p (eq (%cb-cached-mod-p node) t))
         (pkind (%cb-cached-prov-kind node))
         (pstr (%cb-cached-prov-str node))
         (btn-h (max 18 (- h 10))))
    ;; Strip background
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme) hi lo
     :bevel 1 :sunken-p t)
    ;; Status pill: SYNCED vs VRAM MODIFIED
    (let ((pill-w (if mod-p 104 58))
          (pill-bg (if mod-p +%cb-color-modified+ +%cb-color-synced+))
          (pill-txt (if mod-p "VRAM MODIFIED" "SYNCED")))
      (generix.canvas:canvas-fill-bevel-rect
       canvas (+ dx 6) (+ dy 5) pill-w btn-h pill-bg hi lo :bevel 1)
      (generix.canvas:canvas-draw-text
       canvas pill-txt (+ dx 11) (+ dy 9) #xF8F8FFFF :font :mono-small)
      ;; Provenance summary pill (if width permits)
      (let* ((px (+ dx 6 pill-w 6))
             (b0x (+ dx (nth-value 0 (%commit-bar-button-rect node 0))))
             (avail (- b0x px 6)))
        (when (> avail 36)
          (let ((pbg (case pkind
                       (:rom +%cb-color-rom+)
                       (:compressed +%cb-color-comp+)
                       (otherwise +%cb-color-live+))))
            (generix.canvas:canvas-fill-bevel-rect
             canvas px (+ dy 5) (min 120 avail) btn-h pbg hi lo :bevel 1)
            (generix.canvas:canvas-draw-text
             canvas pstr (+ px 6) (+ dy 9) #xF8F8FFFF :font :mono-small)))))
    ;; 4 Action buttons
    (let ((btn-bg (generix.theme:bevel-ramp-base cr))
          (btn-fg (generix.theme:bevel-ramp-fg cr)))
      (dotimes (i 4)
        (multiple-value-bind (bx by bw bh) (%commit-bar-button-rect node i)
          (generix.canvas:canvas-fill-bevel-rect
           canvas (+ dx bx) (+ dy by) bw bh btn-bg hi lo :bevel 1)
          (generix.canvas:canvas-draw-text
           canvas (svref *%cb-btn-labels* i)
           (+ dx bx 6) (+ dy by 4) btn-fg :font :mono-small))))))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-commit-bar) (button (eql 272)))
  (values :select "Click COMMIT->PATCH, EMIT->CODE, AGENT PROMPT, or REVERT"))

(defun %cb-invoke-action (node action-kw)
  (let* ((ed (commit-bar-editor node))
         (app (commit-bar-app node))
         (m (%lr-resolve-machine (commit-bar-machine node) app ed))
         (ledger (%lr-resolve-ledger (commit-bar-ledger node) app)))
    (unless ed
      (%cb-report-status node "No editor attached to commit bar")
      (return-from %cb-invoke-action nil))
    (ecase action-kw
      (:commit
       (cond
         ((null ledger)
          (%cb-report-status node "No patch ledger attached for COMMIT->PATCH")
          (setf (commit-bar-last-result node) '(:ok nil :reason :no-ledger)))
         ((null m)
          (%cb-report-status node "No live GBC machine for COMMIT->PATCH")
          (setf (commit-bar-last-result node) '(:ok nil :reason :no-machine)))
         (t
          (let ((res (chroma-commit-editor-to-patch ed ledger m)))
            (setf (commit-bar-last-result node) res)
            (if (getf res :ok)
                (%cb-report-status node
                                   (format nil "Committed patch -> ~A"
                                           (getf (getf res :entry) :label)))
                (%cb-report-status node
                                   (format nil "Cannot direct-patch (~A); use AGENT PROMPT or EMIT->CODE"
                                           (getf res :reason))))))))
      (:emit
       (let ((code (chroma-emit-editor-to-code ed :app app :machine m)))
         (setf (commit-bar-last-result node) code)
         (%cb-report-status node (format nil "Emitted ~D chars -> HACK CODE" (length code)))))
      (:agent
       (let ((pkt (chroma-handoff-editor-to-agent ed :app app :machine m)))
         (setf (commit-bar-last-result node) pkt)
         (%cb-report-status node "Agent edit-intent prompt sent to HACK CODE & copied")))
      (:revert
       (let ((ok (chroma-revert-editor-vram ed m)))
         (setf (commit-bar-last-result node) ok)
         (%cb-report-status node (if ok
                                     "Reverted editor & live VRAM to snapshot"
                                     "Nothing to revert (no snapshot)")))))
    (setf (%cb-cached-mod-p node) :unset)
    (generix.ui:ui-invalidate node)
    (commit-bar-last-result node)))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-commit-bar) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      (dotimes (i 4)
        (multiple-value-bind (bx by bw bh) (%commit-bar-button-rect node i)
          (when (and (<= bx lx) (< lx (+ bx bw)) (<= by ly) (< ly (+ by bh)))
            (%cb-invoke-action node (svref *%cb-btn-keywords* i))
            (return-from generix.ui:ui-handle-pointer t)))))))
