;;;; Agentic Context Serialization, Presentation Dispatch, and Pure-Lisp PNG Writer
;;;; for Generix GBC Studio.
;;;;
;;;; Keeps generix/agentic optional at load time: serializers are installed when
;;;; the GENERIX.AGENTIC package is present and can be installed later via
;;;; %INSTALL-GBC-AGENTIC-SERIALIZERS (also invoked lazily by
;;;; PRESENT-GBC-STATE-TO-AGENT).

(in-package #:generix.gbc-studio)

;;; ---------------------------------------------------------------------------
;;; 1. Pure-Lisp PNG Encoder (BGRA8888 / RGBA8888, Zero External Tools)
;;; ---------------------------------------------------------------------------

(deftype %png-octets () '(simple-array (unsigned-byte 8) (*)))

(defvar *%png-crc-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256 table)
      (let ((c n))
        (dotimes (k 8)
          (setf c (if (logbitp 0 c) (logxor #xEDB88320 (ash c -1)) (ash c -1))))
        (setf (aref table n) c)))))

(defun %png-crc32 (octets)
  (declare (type %png-octets octets))
  (let ((table *%png-crc-table*)
        (crc #xFFFFFFFF))
    (declare (type (simple-array (unsigned-byte 32) (256)) table)
             (type (unsigned-byte 32) crc))
    (dotimes (i (length octets))
      (setf crc (logxor (aref table (logand #xFF (logxor crc (aref octets i))))
                        (ash crc -8))))
    (logxor crc #xFFFFFFFF)))

(defun %png-adler32 (octets)
  (declare (type %png-octets octets))
  (let ((a 1) (b 0))
    (declare (type (unsigned-byte 32) a b))
    (dotimes (i (length octets))
      (setf a (mod (+ a (aref octets i)) 65521)
            b (mod (+ b a) 65521)))
    (logior (ash b 16) a)))

(defun %fnv1a-32-octets (octets)
  "Compute deterministic 32-bit FNV-1a hash of OCTETS."
  (declare (type %png-octets octets))
  (let ((h #x811C9DC5))
    (declare (type (unsigned-byte 32) h))
    (dotimes (i (length octets) h)
      (setf h (logand #xFFFFFFFF (* (logxor h (aref octets i)) #x01000193))))))

(defun %png-reverse-bits (value width)
  (let ((result 0))
    (dotimes (i width result)
      (setf result (logior (ash result 1) (ldb (byte 1 i) value))))))

(defvar *%png-literal-codes*
  (let ((codes (make-array 288 :element-type 'fixnum)))
    (dotimes (symbol 288 codes)
      (setf (aref codes symbol)
            (cond ((< symbol 144) (%png-reverse-bits (+ #x30 symbol) 8))
                  ((< symbol 256) (%png-reverse-bits (+ #x190 (- symbol 144)) 9))
                  ((< symbol 280) (%png-reverse-bits (- symbol 256) 7))
                  (t (%png-reverse-bits (+ #xC0 (- symbol 280)) 8)))))))

(defvar *%png-distance-codes*
  (let ((codes (make-array 30 :element-type 'fixnum)))
    (dotimes (code 30 codes)
      (setf (aref codes code) (%png-reverse-bits code 5)))))

(defvar *%png-length-base*
  (coerce '(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258)
          '(simple-array fixnum (*))))

(defvar *%png-length-extra*
  (coerce '(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0)
          '(simple-array fixnum (*))))

(defvar *%png-distance-base*
  (coerce '(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073
            4097 6145 8193 12289 16385 24577)
          '(simple-array fixnum (*))))

(defvar *%png-distance-extra*
  (coerce '(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13)
          '(simple-array fixnum (*))))

(defvar *%png-length-index*
  (let ((index (make-array 259 :element-type 'fixnum :initial-element 0)))
    (loop for length from 3 to 258
          do (setf (aref index length)
                   (position-if (lambda (base) (<= base length)) *%png-length-base* :from-end t)))
    index))

(defun %png-deflate (data)
  "Compress DATA into a zlib stream using fixed-Huffman deflate with LZ77 matches."
  (declare (type %png-octets data)
           (optimize (speed 2) (safety 1)))
  (let* ((n (length data))
         (out (make-array (+ 16 (ceiling (* 9 n) 8)) :element-type '(unsigned-byte 8)))
         (pos 0) (acc 0) (bits 0)
         (head (make-array 32768 :element-type 'fixnum :initial-element -1))
         (literal-codes *%png-literal-codes*)
         (distance-codes *%png-distance-codes*)
         (length-base *%png-length-base*)
         (length-extra *%png-length-extra*)
         (distance-base *%png-distance-base*)
         (distance-extra *%png-distance-extra*)
         (length-index *%png-length-index*))
    (declare (type fixnum n pos acc bits)
             (type (simple-array fixnum (*)) head literal-codes distance-codes
                   length-base length-extra distance-base distance-extra length-index))
    (labels ((put (value width)
               (declare (type fixnum value width))
               (setf acc (logior acc (the fixnum (ash value bits))))
               (incf bits width)
               (loop while (>= bits 8)
                     do (setf (aref out pos) (logand acc #xFF))
                        (incf pos)
                        (setf acc (ash acc -8))
                        (decf bits 8)))
             (put-symbol (symbol)
               (declare (type fixnum symbol))
               (put (aref literal-codes symbol)
                    (cond ((< symbol 144) 8)
                          ((< symbol 256) 9)
                          ((< symbol 280) 7)
                          (t 8))))
             (hash (i)
               (declare (type fixnum i))
               (logand #x7FFF (logxor (ash (aref data i) 10)
                                      (ash (aref data (+ i 1)) 5)
                                      (aref data (+ i 2))))))
      (declare (inline put put-symbol hash))
      ;; Zlib header: CMF=#x78 (deflate, 32K window), FLG=#x01 (check bits valid)
      (setf (aref out 0) #x78
            (aref out 1) #x01
            pos 2)
      (put 1 1)                         ; BFINAL = 1
      (put 1 2)                         ; BTYPE = 01 (fixed Huffman)
      (let ((i 0))
        (declare (type fixnum i))
        (loop while (< i n)
              do (let ((match 0) (distance 0))
                   (declare (type fixnum match distance))
                   (when (<= (+ i 3) n)
                     (let* ((h (hash i))
                            (candidate (aref head h)))
                       (declare (type fixnum h candidate))
                       (setf (aref head h) i)
                       (when (and (>= candidate 0) (<= (- i candidate) 32768))
                         (let ((limit (min 258 (- n i)))
                               (length 0))
                           (declare (type fixnum limit length))
                           (loop while (and (< length limit)
                                            (= (aref data (+ candidate length))
                                               (aref data (+ i length))))
                                 do (incf length))
                           (when (>= length 3)
                             (setf match length
                                   distance (- i candidate)))))))
                   (cond ((zerop match)
                          (put-symbol (aref data i))
                          (incf i))
                         (t
                          (let ((index (aref length-index match)))
                            (put-symbol (+ 257 index))
                            (put (- match (aref length-base index))
                                 (aref length-extra index)))
                          (let ((code (loop for code of-type fixnum from 29 downto 0
                                            when (<= (aref distance-base code) distance)
                                              return code)))
                            (declare (type fixnum code))
                            (put (aref distance-codes code) 5)
                            (put (- distance (aref distance-base code))
                                 (aref distance-extra code)))
                          (loop for j of-type fixnum from (+ i 1) below (min (+ i match) (- n 2))
                                do (setf (aref head (hash j)) j))
                          (incf i match))))))
      (put-symbol 256)
      (when (plusp bits) (put 0 (- 8 bits)))
      (let ((sum (%png-adler32 data)))
        (loop for shift in '(24 16 8 0)
              do (setf (aref out pos) (ldb (byte 8 shift) sum))
                 (incf pos)))
      (subseq out 0 pos))))

(defun %bgra->rgba-octets (src)
  "Convert BGRA8888 octets to RGBA8888 octets for PNG color type 6."
  (declare (type %png-octets src)
           (optimize (speed 2) (safety 1)))
  (let* ((n (length src))
         (dst (make-array n :element-type '(unsigned-byte 8))))
    (declare (type fixnum n))
    (loop for i fixnum from 0 below n by 4
          do (setf (aref dst (+ i 0)) (aref src (+ i 2))
                   (aref dst (+ i 1)) (aref src (+ i 1))
                   (aref dst (+ i 2)) (aref src (+ i 0))
                   (aref dst (+ i 3)) (aref src (+ i 3))))
    dst))

(defun %scale-pixel-octets (src src-w src-h scale)
  "Nearest-neighbor integer scale of 4-bpp octets by SCALE (1..4)."
  (declare (type %png-octets src)
           (type fixnum src-w src-h scale))
  (if (<= scale 1)
      (values src src-w src-h)
      (let* ((dst-w (* src-w scale))
             (dst-h (* src-h scale))
             (dst (make-array (* dst-w dst-h 4) :element-type '(unsigned-byte 8))))
        (declare (type fixnum dst-w dst-h))
        (dotimes (sy src-h)
          (let ((src-row (* sy src-w 4)))
            (dotimes (sx src-w)
              (let* ((si (+ src-row (* sx 4)))
                     (b0 (aref src (+ si 0)))
                     (b1 (aref src (+ si 1)))
                     (b2 (aref src (+ si 2)))
                     (b3 (aref src (+ si 3))))
                (dotimes (dy scale)
                  (let ((dst-row (* (+ (* sy scale) dy) dst-w 4)))
                    (dotimes (dx scale)
                      (let ((di (+ dst-row (* (+ (* sx scale) dx) 4))))
                        (setf (aref dst (+ di 0)) b0
                              (aref dst (+ di 1)) b1
                              (aref dst (+ di 2)) b2
                              (aref dst (+ di 3)) b3)))))))))
        (values dst dst-w dst-h))))

(defun %png-filtered-rows (rgba width height)
  "Build PNG scanlines using the Up filter (type 2) on every row."
  (declare (type %png-octets rgba)
           (type fixnum width height)
           (optimize (speed 2) (safety 1)))
  (let* ((stride (* 4 width))
         (rows (make-array (* height (+ 1 stride)) :element-type '(unsigned-byte 8))))
    (declare (type fixnum stride))
    (dotimes (y height rows)
      (let ((source (* y stride))
            (target (* y (+ 1 stride))))
        (declare (type fixnum source target))
        (setf (aref rows target) 2)
        (if (zerop y)
            (replace rows rgba :start1 (+ target 1) :start2 0 :end2 stride)
            (dotimes (x stride)
              (setf (aref rows (+ target 1 x))
                    (logand #xFF (- (aref rgba (+ source x))
                                    (aref rgba (+ source x (- stride))))))))))))

(defun gbc-write-png-file (path width height bgra-octets &key (bgra-p t))
  "Write a WIDTH x HEIGHT 8-bit RGBA PNG to PATH using a pure-SBCL PNG encoder.
When BGRA-P is true (the default, matching SameBoy/Generix canvas order), swaps
B and R channels to produce standard PNG RGBA8888 pixels. Returns PATH."
  (check-type width (integer 1 65535))
  (check-type height (integer 1 65535))
  (let ((expected (* 4 width height)))
    (unless (= (length bgra-octets) expected)
      (error "A ~Dx~D 4bpp image requires ~D octets, got ~D."
             width height expected (length bgra-octets))))
  (let* ((raw (if (typep bgra-octets '%png-octets)
                  bgra-octets
                  (coerce bgra-octets '%png-octets)))
         (rgba (if bgra-p (%bgra->rgba-octets raw) raw)))
    (flet ((u32 (value)
             (loop for shift in '(24 16 8 0)
                   collect (ldb (byte 8 shift) value))))
      (ensure-directories-exist path)
      (with-open-file (out path :direction :output :if-exists :supersede
                                :element-type '(unsigned-byte 8))
        (write-sequence #(#x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A) out)
        (loop for (type data)
                in (list (list "IHDR" (coerce (append (u32 width) (u32 height) '(8 6 0 0 0))
                                              '%png-octets))
                         (list "IDAT" (%png-deflate (%png-filtered-rows rgba width height)))
                         (list "IEND" (make-array 0 :element-type '(unsigned-byte 8))))
              do (let ((body (concatenate '%png-octets (map '%png-octets #'char-code type) data)))
                   (write-sequence (u32 (length data)) out)
                   (write-sequence body out)
                   (write-sequence (u32 (%png-crc32 body)) out))))))
  path)

(defun gbc-capture-screen-png (machine path &key (surface :screen) (scale 1))
  "Capture SURFACE (:SCREEN 160x144, :TILESET 256x192, or :TILEMAP 256x256) from
MACHINE at integer SCALE (1..4) and write it as a PNG to PATH.
Returns (VALUES PATH WIDTH HEIGHT PIXEL-HASH-U32)."
  (check-type scale (integer 1 4))
  (multiple-value-bind (octets base-w base-h)
      (ecase surface
        (:screen  (values (gbc-framebuffer-octets machine)
                          +gbc-screen-width+ +gbc-screen-height+))
        (:tileset (values (gbc-render-tileset machine)
                          +gbc-tileset-width+ +gbc-tileset-height+))
        (:tilemap (values (gbc-render-tilemap machine)
                          +gbc-tilemap-width+ +gbc-tilemap-height+)))
    (let* ((raw (if (typep octets '%png-octets) octets (coerce octets '%png-octets)))
           (pixel-hash (%fnv1a-32-octets raw)))
      (multiple-value-bind (scaled w h) (%scale-pixel-octets raw base-w base-h scale)
        (gbc-write-png-file path w h scaled :bgra-p t)
        (values path w h pixel-hash)))))

;;; ---------------------------------------------------------------------------
;;; 2. GBC Domain Formatting Helpers
;;; ---------------------------------------------------------------------------

(defun %rgb555->hex (rgb555)
  "Convert a 15-bit GBC RGB555 color value to a #RRGGBB string."
  (let* ((r5 (ldb (byte 5 0) rgb555))
         (g5 (ldb (byte 5 5) rgb555))
         (b5 (ldb (byte 5 10) rgb555))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g5 3) (ash g5 -2)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (format nil "#~2,'0X~2,'0X~2,'0X" r g b)))

(defun %agent-format-cpu-flags (cpu)
  (format nil "~C~C~C~C"
          (if (cpu-flag-z-p cpu) #\Z #\-)
          (if (cpu-flag-n-p cpu) #\N #\-)
          (if (cpu-flag-h-p cpu) #\H #\-)
          (if (cpu-flag-c-p cpu) #\C #\-)))

(defun %format-stop-event-text (ev)
  (if (null ev)
      "none"
      (format nil "~(~A~)~:[~; (bp #~D)~] @ PC=$~4,'0X addr=$~4,'0X bank=~D cycles=~D"
              (stop-reason ev)
              (>= (stop-bp-id ev) 0) (stop-bp-id ev)
              (stop-pc ev) (stop-addr ev) (stop-bank ev) (stop-cycles-run ev))))

(defun %format-pc-with-symbol (machine pc &optional bank)
  (let ((symtab (gbc-symbol-table machine)))
    (if (and symtab (fboundp 'format-address-with-symbol))
        (or (ignore-errors (funcall 'format-address-with-symbol symtab pc :bank bank))
            (format nil "$~4,'0X" pc))
        (format nil "$~4,'0X" pc))))

(defun %format-disasm-snippet (machine pc &key (count 8))
  "Return a multi-line disassembly snippet starting at PC, using DISASSEMBLE-RANGE
when Track 2 is loaded, or a raw-byte fallback otherwise."
  (cond
    ((fboundp 'disassemble-range)
     (let ((insns (ignore-errors
                    (funcall 'disassemble-range machine pc count
                             :symbol-table (gbc-symbol-table machine)))))
       (if insns
           (with-output-to-string (out)
             (loop for insn in insns
                   for i from 0
                   for prefix = (if (= (insn-address insn) pc) "=> " "   ")
                   for line = (if (fboundp 'format-instruction)
                                  (funcall 'format-instruction insn)
                                  (format nil "$~4,'0X: ~A" (insn-address insn) (insn-mnemonic insn)))
                   do (when (plusp i) (terpri out))
                      (write-string prefix out)
                      (write-string line out)))
           nil)))
    (t
     (with-output-to-string (out)
       (loop for i from 0 below count
             for addr = (logand (+ pc i) #xFFFF)
             for byte = (gbc-read-u8 machine addr)
             do (when (plusp i) (terpri out))
                (format out "~A$~4,'0X: ~2,'0X        DB $~2,'0X"
                        (if (zerop i) "=> " "   ") addr byte byte))))))

(defun %format-visible-oam-lines (machine &key (limit 12))
  (let* ((sprites (gbc-oam-entries machine))
         (visible (remove-if-not #'sprite-visible-p sprites)))
    (values
     (with-output-to-string (out)
       (if (null visible)
           (write-string "(no visible sprites)" out)
           (loop for sp in visible
                 for i from 0 below limit
                 do (when (plusp i) (terpri out))
                    (format out "#~2,'0D (~3D,~3D) 8x~D tile=$~2,'0X bank=~D pal=~D~@[ Xflip~]~@[ Yflip~]~@[ BGpri~]~@[ obscured~]"
                            (sprite-index sp)
                            (- (sprite-x sp) 8) (- (sprite-y sp) 16)
                            (sprite-height sp) (sprite-tile sp)
                            (sprite-vram-bank sp) (sprite-palette-index sp)
                            (sprite-x-flip-p sp) (sprite-y-flip-p sp)
                            (sprite-bg-priority-p sp) (sprite-obscured-p sp)))))
     (length visible)
     (> (length visible) limit))))

(defun %format-breakpoints-lines (machine)
  (let ((bps (gbc-list-breakpoints machine))
        (wps (gbc-list-watchpoints machine)))
    (when (or bps wps)
      (with-output-to-string (out)
        (loop for bp in bps
              for i from 0
              do (when (plusp i) (terpri out))
                 (format out "BP #~D ~:[disabled~;enabled~] $~4,'0X~:[~; (bank ~D)~]~@[ ~A~]"
                         (bp-id bp) (bp-enabled-p bp) (bp-address bp)
                         (>= (bp-bank bp) 0) (bp-bank bp) (bp-symbol-name bp)))
        (loop for wp in wps
              for i from (length bps)
              do (when (plusp i) (terpri out))
                 (format out "WP #~D ~:[disabled~;enabled~] $~4,'0X+~D ~(~{~A~^/~}~)~@[ ~A~]"
                         (bp-id wp) (bp-enabled-p wp) (bp-address wp) (bp-length wp)
                         (or (bp-flags wp) '(:write)) (bp-symbol-name wp)))))))

(defun %format-tile-ascii (tile)
  (let ((px (tile-pixels tile)))
    (when (and px (vectorp px))
      (cond
        ;; 64-element vector of 2-bit color indices (0..3)
        ((>= (length px) 64)
         (with-output-to-string (out)
           (dotimes (y 8)
             (when (plusp y) (terpri out))
             (dotimes (x 8)
               (let ((v (logand (aref px (+ (* y 8) x)) 3)))
                 (write-char (char ".:#@" v) out))))))
        ;; 16-byte raw Game Boy 2bpp tile data
        ((>= (length px) 16)
         (with-output-to-string (out)
           (dotimes (y 8)
             (when (plusp y) (terpri out))
             (let ((lo (aref px (* y 2)))
                   (hi (aref px (1+ (* y 2)))))
               (dotimes (x 8)
                 (let* ((bit (- 7 x))
                        (v (logior (if (logbitp bit lo) 1 0)
                                   (if (logbitp bit hi) 2 0))))
                   (write-char (char ".:#@" v) out)))))))))))

;;; ---------------------------------------------------------------------------
;;; 3. Context Packet Spec Builders (Work With or Without generix.agentic)
;;; ---------------------------------------------------------------------------

(defun %spec-fields (&rest pairs)
  "Build an alist of (LABEL . STRING-VALUE) skipping NIL values."
  (loop for (label value) on pairs by #'cddr
        when value
          collect (cons label (if (stringp value) value (princ-to-string value)))))

(defun %build-gbc-machine-packet-spec (machine detail-level)
  (let* ((level (or detail-level :standard))
         (cpu (gbc-snapshot-cpu machine))
         (pc (cpu-pc cpu))
         (bps (gbc-list-breakpoints machine))
         (wps (gbc-list-watchpoints machine))
         (sprites (gbc-oam-entries machine))
         (visible-count (count-if #'sprite-visible-p sprites))
         (title (let ((rt (gbc-rom-title machine)))
                  (format nil "~A (~(~A~))"
                          (if (and (stringp rt) (plusp (length rt))) rt "No ROM")
                          (gbc-model machine))))
         (fields
           (%spec-fields
            "ROM" (let ((rt (gbc-rom-title machine)))
                    (if (and (stringp rt) (plusp (length rt))) rt "<none>"))
            "ROM Path" (gbc-rom-path machine)
            "ROM CRC32" (format nil "$~8,'0X" (gbc-rom-crc32 machine))
            "Hardware" (format nil "~(~A~) (~A~:[~;, 2x speed~])"
                               (gbc-model machine)
                               (if (cpu-cgb-mode-p cpu) "CGB" "DMG")
                               (cpu-double-speed-p cpu))
            "State" (format nil "~:[paused~;running~], frame ~D (~:D cycles)"
                            (gbc-running-p machine) (cpu-frame-count cpu) (cpu-total-cycles cpu))
            "PC" (%format-pc-with-symbol machine pc (cpu-rom-bank cpu))
            "Registers" (format nil "AF=$~4,'0X BC=$~4,'0X DE=$~4,'0X HL=$~4,'0X SP=$~4,'0X"
                                (cpu-af cpu) (cpu-bc cpu) (cpu-de cpu) (cpu-hl cpu) (cpu-sp cpu))
            "Flags" (format nil "~A  IME=~:[0~;1~]  HALT=~:[0~;1~]"
                            (%agent-format-cpu-flags cpu) (cpu-ime-p cpu) (cpu-halted-p cpu))
            "Banks" (format nil "ROM0=~D ROM=~D VRAM=~D WRAM=~D SRAM=~D"
                            (cpu-rom0-bank cpu) (cpu-rom-bank cpu) (cpu-vram-bank cpu)
                            (cpu-wram-bank cpu) (cpu-sram-bank cpu))
            "PPU" (format nil "LY=~D LCDC=$~2,'0X STAT=$~2,'0X SCX=~D SCY=~D"
                          (cpu-ly cpu) (cpu-lcdc cpu) (cpu-stat cpu) (cpu-scx cpu) (cpu-scy cpu))
            "Interrupts" (unless (eq level :brief)
                           (format nil "IF=$~2,'0X IE=$~2,'0X" (cpu-if cpu) (cpu-ie cpu)))
            "CPU Usage" (unless (eq level :brief)
                          (format nil "frame=~,1F% sec=~,1F%"
                                  (* 100.0d0 (cpu-frame-usage cpu))
                                  (* 100.0d0 (cpu-second-usage cpu))))
            "Last Stop" (%format-stop-event-text (gbc-last-stop machine))
            "Breakpoints" (format nil "~D exec, ~D watch" (length bps) (length wps))
            "Visible OAM" (format nil "~D / ~D sprites" visible-count (length sprites))))
         (truncated-p nil)
         (body
           (unless (eq level :brief)
             (let* ((disasm-count (if (eq level :full) 20 8))
                    (oam-limit (if (eq level :full) 40 8))
                    (disasm (%format-disasm-snippet machine pc :count disasm-count))
                    (bp-lines (%format-breakpoints-lines machine)))
               (multiple-value-bind (oam-lines vis-n oam-more)
                   (%format-visible-oam-lines machine :limit oam-limit)
                 (declare (ignore vis-n))
                 (when oam-more (setf truncated-p t))
                 (with-output-to-string (out)
                   (when disasm
                     (format out "Disassembly @ PC:~%~A~%" disasm))
                   (when bp-lines
                     (format out "~%Active Breakpoints / Watchpoints:~%~A~%" bp-lines))
                   (format out "~%Visible OAM Sprites:~%~A" oam-lines)))))))
    (list :kind :gbc-machine
          :title title
          :fields fields
          :body body
          :language "text"
          :truncated-p truncated-p)))

(defun %build-gbc-cpu-packet-spec (cpu detail-level)
  (let ((level (or detail-level :standard)))
    (list :kind :gbc-cpu
          :title (format nil "SM83 CPU @ $~4,'0X" (cpu-pc cpu))
          :fields (%spec-fields
                   "PC" (format nil "$~4,'0X" (cpu-pc cpu))
                   "SP" (format nil "$~4,'0X" (cpu-sp cpu))
                   "AF" (format nil "$~4,'0X (A=$~2,'0X F=$~2,'0X [~A])"
                                (cpu-af cpu) (cpu-a cpu) (cpu-f cpu) (%agent-format-cpu-flags cpu))
                   "BC / DE / HL" (format nil "BC=$~4,'0X  DE=$~4,'0X  HL=$~4,'0X"
                                          (cpu-bc cpu) (cpu-de cpu) (cpu-hl cpu))
                   "Control" (format nil "IME=~:[0~;1~] HALT=~:[0~;1~] ~A~:[~; 2x~]"
                                     (cpu-ime-p cpu) (cpu-halted-p cpu)
                                     (if (cpu-cgb-mode-p cpu) "CGB" "DMG")
                                     (cpu-double-speed-p cpu))
                   "Banks" (format nil "ROM0=~D ROM=~D VRAM=~D WRAM=~D SRAM=~D"
                                   (cpu-rom0-bank cpu) (cpu-rom-bank cpu)
                                   (cpu-vram-bank cpu) (cpu-wram-bank cpu) (cpu-sram-bank cpu))
                   "PPU" (format nil "LY=~D LCDC=$~2,'0X STAT=$~2,'0X SCX=~D SCY=~D WX=~D WY=~D"
                                 (cpu-ly cpu) (cpu-lcdc cpu) (cpu-stat cpu)
                                 (cpu-scx cpu) (cpu-scy cpu) (cpu-wx cpu) (cpu-wy cpu))
                   "Interrupts" (unless (eq level :brief)
                                  (format nil "IF=$~2,'0X IE=$~2,'0X" (cpu-if cpu) (cpu-ie cpu)))
                   "Timing" (unless (eq level :brief)
                              (format nil "frame=~D cycles=~:D usage=~,1F%"
                                      (cpu-frame-count cpu) (cpu-total-cycles cpu)
                                      (* 100.0d0 (cpu-frame-usage cpu)))))
          :body nil
          :language ""
          :truncated-p nil)))

(defun %build-gbc-oam-sprite-packet-spec (sp detail-level)
  (declare (ignore detail-level))
  (let ((sx (- (sprite-x sp) 8))
        (sy (- (sprite-y sp) 16)))
    (list :kind :gbc-oam-sprite
          :title (format nil "OAM Sprite #~D @ (~D,~D) tile=$~2,'0X"
                         (sprite-index sp) sx sy (sprite-tile sp))
          :fields (%spec-fields
                   "Index" (sprite-index sp)
                   "OAM Address" (format nil "$~4,'0X" (sprite-oam-addr sp))
                   "Screen Position" (format nil "(~D, ~D) [raw X=~D Y=~D]" sx sy (sprite-x sp) (sprite-y sp))
                   "Size" (format nil "8x~D" (sprite-height sp))
                   "Visible" (if (sprite-visible-p sp) "yes" "no")
                   "Obscured" (if (sprite-obscured-p sp) "yes" "no")
                   "Tile" (format nil "$~2,'0X (VRAM bank ~D)" (sprite-tile sp) (sprite-vram-bank sp))
                   "Palette" (format nil "OBP~D" (sprite-palette-index sp))
                   "Attributes" (format nil "flags=$~2,'0X xflip=~:[no~;yes~] yflip=~:[no~;yes~] bg_priority=~:[no~;yes~]"
                                        (sprite-flags sp)
                                        (sprite-x-flip-p sp)
                                        (sprite-y-flip-p sp)
                                        (sprite-bg-priority-p sp)))
          :body nil
          :language ""
          :truncated-p nil)))

(defun %build-gbc-vram-tile-packet-spec (tile detail-level)
  (let ((level (or detail-level :standard)))
    (list :kind :gbc-vram-tile
          :title (format nil "VRAM Tile $~2,'0X (bank ~D @ $~4,'0X)"
                         (tile-index tile) (tile-bank tile) (tile-address tile))
          :fields (%spec-fields
                   "Bank" (tile-bank tile)
                   "Index" (format nil "~D ($~2,'0X)" (tile-index tile) (tile-index tile))
                   "VRAM Address" (format nil "$~4,'0X" (tile-address tile))
                   "Format" "8x8 2bpp")
          :body (unless (eq level :brief) (%format-tile-ascii tile))
          :language "text"
          :truncated-p nil)))

(defun %build-gbc-palette-packet-spec (pal detail-level)
  (declare (ignore detail-level))
  (let* ((rgb555 (palette-colors-rgb555 pal))
         (fields
           (append
            (%spec-fields
             "Kind" (string-upcase (symbol-name (palette-kind pal)))
             "Index" (palette-index pal))
            (loop for c from 0 below (min 4 (length rgb555))
                  for raw = (aref rgb555 c)
                  collect (cons (format nil "Color ~D" c)
                                (format nil "~A (rgb555 $~4,'0X)" (%rgb555->hex raw) raw))))))
    (list :kind :gbc-palette
          :title (format nil "CGB ~A Palette #~D"
                         (string-upcase (symbol-name (palette-kind pal)))
                         (palette-index pal))
          :fields fields
          :body nil
          :language ""
          :truncated-p nil)))

(defun %build-gbc-symbol-packet-spec (sym detail-level)
  (declare (ignore detail-level))
  (list :kind :gbc-symbol
        :title (format nil "Symbol ~A" (sym-name sym))
        :fields (%spec-fields
                 "Name" (sym-name sym)
                 "Kind" (string-downcase (symbol-name (sym-kind sym)))
                 "Bank" (if (>= (sym-bank sym) 0) (format nil "$~2,'0X (~D)" (sym-bank sym) (sym-bank sym)) "unbanked")
                 "Address" (format nil "$~4,'0X" (sym-address sym))
                 "Source" (when (sym-source-file sym)
                            (format nil "~A~@[:~D~]" (sym-source-file sym) (sym-source-line sym))))
        :body nil
        :language ""
        :truncated-p nil))

(defun %build-gbc-stop-event-packet-spec (ev detail-level)
  (declare (ignore detail-level))
  (list :kind :gbc-stop-event
        :title (format nil "Stop: ~(~A~) @ $~4,'0X" (stop-reason ev) (stop-pc ev))
        :fields (%spec-fields
                 "Reason" (string-downcase (symbol-name (stop-reason ev)))
                 "PC" (format nil "$~4,'0X" (stop-pc ev))
                 "Address" (format nil "$~4,'0X" (stop-addr ev))
                 "Bank" (stop-bank ev)
                 "Breakpoint ID" (when (>= (stop-bp-id ev) 0) (stop-bp-id ev))
                 "Value" (format nil "$~2,'0X" (stop-value ev))
                 "Cycles Run" (stop-cycles-run ev))
        :body nil
        :language ""
        :truncated-p nil))

(defun %build-gbc-studio-app-packet-spec (app detail-level)
  (let* ((level (or detail-level :standard))
         (machine (and (fboundp 'studio-machine) (funcall 'studio-machine app)))
         (tab (and (fboundp 'studio-active-tab) (funcall 'studio-active-tab app)))
         (scale (and (fboundp 'studio-scale) (funcall 'studio-scale app)))
         (rom-path (and (fboundp 'studio-rom-path) (funcall 'studio-rom-path app)))
         (status-msg (and (fboundp 'studio-status-message) (funcall 'studio-status-message app)))
         (selected (and (fboundp 'studio-selected-object) (funcall 'studio-selected-object app)))
         (machine-spec (and machine (%build-gbc-machine-packet-spec machine level))))
    (list :kind :gbc-studio
          :title (format nil "Generix GBC Studio~@[: ~A~]"
                         (and machine
                              (let ((rt (gbc-rom-title machine)))
                                (and (stringp rt) (plusp (length rt)) rt))))
          :fields (append
                   (%spec-fields
                    "Active Tab" (and tab (string-downcase (symbol-name tab)))
                    "Scale" (and scale (format nil "~Dx" scale))
                    "ROM Path" rom-path
                    "Status" (and (stringp status-msg) (plusp (length status-msg)) status-msg)
                    "Selected Object" (and selected (princ-to-string selected)))
                   (and machine-spec (getf machine-spec :fields)))
          :body (and machine-spec (getf machine-spec :body))
          :language (if machine-spec (getf machine-spec :language) "")
          :truncated-p (and machine-spec (getf machine-spec :truncated-p)))))

(defun %packet-spec->markdown (spec)
  "Render a context packet spec plist to Markdown (used when generix.agentic is not loaded)."
  (with-output-to-string (out)
    (format out "### ~A: ~A~%"
            (string-capitalize (symbol-name (getf spec :kind)))
            (getf spec :title))
    (loop for (label . value) in (getf spec :fields)
          do (format out "- **~A**: ~A~%" label value))
    (let ((body (getf spec :body)))
      (when (and (stringp body) (plusp (length body)))
        (format out "```~A~%~A~%```~%" (or (getf spec :language) "") body)))))

(defun %packet-spec->agent-packet (spec)
  "Convert SPEC plist to a GENERIX.AGENTIC:AGENT-CONTEXT-PACKET when loaded,
else return SPEC with :MARKDOWN attached."
  (let* ((ag (find-package :generix.agentic))
         (mk (and ag (find-symbol "MAKE-CONTEXT-PACKET" ag))))
    (if (and mk (fboundp mk))
        (funcall mk
                 (getf spec :kind)
                 (getf spec :title)
                 :fields (getf spec :fields)
                 :body (getf spec :body)
                 :language (or (getf spec :language) "")
                 :truncated-p (getf spec :truncated-p))
        (append spec (list :markdown (%packet-spec->markdown spec))))))

;;; ---------------------------------------------------------------------------
;;; 4. Optional generix.agentic Method Installation & Presentation Helper
;;; ---------------------------------------------------------------------------

(defvar *%installed-gbc-agentic-classes* nil
  "List of class names for which GENERIX.AGENTIC:SERIALIZE-FOR-AGENT has been installed.")

(defun %install-gbc-agentic-serializers ()
  "Install GENERIX.AGENTIC:SERIALIZE-FOR-AGENT methods for GBC Studio classes
whenever the GENERIX.AGENTIC package is loaded. Safe to call repeatedly."
  (let* ((ag (find-package :generix.agentic))
         (sfa (and ag (find-symbol "SERIALIZE-FOR-AGENT" ag))))
    (when (and sfa (fboundp sfa))
      (flet ((install-one (class-sym builder-sym)
               (when (and (find-class class-sym nil)
                          (not (member class-sym *%installed-gbc-agentic-classes*)))
                 (eval `(defmethod ,sfa ((object ,class-sym) &key detail-level)
                          (%packet-spec->agent-packet
                           (,builder-sym object (or detail-level :standard)))))
                 (push class-sym *%installed-gbc-agentic-classes*))))
        (install-one 'gbc-machine '%build-gbc-machine-packet-spec)
        (install-one 'gbc-cpu-state '%build-gbc-cpu-packet-spec)
        (install-one 'gbc-oam-sprite '%build-gbc-oam-sprite-packet-spec)
        (install-one 'gbc-vram-tile '%build-gbc-vram-tile-packet-spec)
        (install-one 'gbc-palette '%build-gbc-palette-packet-spec)
        (install-one 'gbc-symbol '%build-gbc-symbol-packet-spec)
        (install-one 'gbc-stop-event '%build-gbc-stop-event-packet-spec)
        (install-one 'gbc-studio-app '%build-gbc-studio-app-packet-spec)))
    *%installed-gbc-agentic-classes*))

;; Install immediately when generix/agentic is already loaded before gbc-studio.
(%install-gbc-agentic-serializers)

(defun %build-gbc-packet-spec-for (object detail-level)
  (cond
    ((and (find-class 'gbc-studio-app nil) (typep object 'gbc-studio-app))
     (%build-gbc-studio-app-packet-spec object detail-level))
    ((typep object 'gbc-machine)    (%build-gbc-machine-packet-spec object detail-level))
    ((typep object 'gbc-cpu-state)  (%build-gbc-cpu-packet-spec object detail-level))
    ((typep object 'gbc-oam-sprite) (%build-gbc-oam-sprite-packet-spec object detail-level))
    ((typep object 'gbc-vram-tile)  (%build-gbc-vram-tile-packet-spec object detail-level))
    ((typep object 'gbc-palette)    (%build-gbc-palette-packet-spec object detail-level))
    ((typep object 'gbc-symbol)     (%build-gbc-symbol-packet-spec object detail-level))
    ((typep object 'gbc-stop-event) (%build-gbc-stop-event-packet-spec object detail-level))
    (t (list :kind :gbc-object
             :title (princ-to-string object)
             :fields (%spec-fields "Type" (type-of object))
             :body nil :language "" :truncated-p nil))))

(defun %active-desktop-session-p ()
  (let* ((pkg (find-package :generix.session))
         (sym (and pkg (find-symbol "*ACTIVE-SESSION*" pkg))))
    (and sym (boundp sym) (symbol-value sym) t)))

(defun present-gbc-state-to-agent (machine-or-object &key prompt (detail-level :standard) target)
  "Build a rich GBC context packet for MACHINE-OR-OBJECT (a GBC-MACHINE,
GBC-STUDIO-APP, or any GBC inspection domain object) and dispatch it via
GENERIX.AGENTIC:PRESENT-TO-AGENT when loaded.
When GENERIX.AGENTIC is available, returns (VALUES DISPATCH-RECORD PACKET).
When GENERIX.AGENTIC is not loaded, returns the context packet plist cleanly."
  (%install-gbc-agentic-serializers)
  (let* ((obj (or machine-or-object
                  (and (boundp '*active-gbc-studio*) *active-gbc-studio*)))
         (level (or detail-level :standard))
         (ag (find-package :generix.agentic))
         (present-fn (and ag (find-symbol "PRESENT-TO-AGENT" ag)))
         (dispatch-packet-fn (and ag (find-symbol "DISPATCH-PACKET" ag))))
    (unless obj
      (error "No GBC machine or object provided to PRESENT-GBC-STATE-TO-AGENT."))
    (if (and present-fn (fboundp present-fn))
        (let* ((record (funcall present-fn obj
                                :target target
                                :prompt prompt
                                :detail-level level
                                :notify (%active-desktop-session-p)))
               (packet (and dispatch-packet-fn (fboundp dispatch-packet-fn)
                            (funcall dispatch-packet-fn record))))
          (values record packet))
        (let ((spec (%build-gbc-packet-spec-for obj level)))
          (append spec
                  (list :prompt prompt
                        :detail-level level
                        :markdown (%packet-spec->markdown spec)))))))
