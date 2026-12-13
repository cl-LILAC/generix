;;;; CHROMA Declarative Asset Compilers, Binary Blobs, and Pure-CL PNG/Aseprite Importers.
;;;;
;;;; Compiles CGB RGB555 palettes, 2bpp planar tiles/tilesets, tilemaps, OAM
;;;; metasprites, raw ROM blobs, PNG images, and binary .aseprite files into
;;;; CHROMA IR sections & assets with zero external tools or C dependencies.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Color & CGB RGB555 Palette Compilers
;;; ---------------------------------------------------------------------------

(defun rgb888->rgb555 (r g b)
  "Convert 8-bit RGB888 channels (0..255) into a 15-bit CGB RGB555 integer."
  (let ((r5 (ash (max 0 (min 255 (round r))) -3))
        (g5 (ash (max 0 (min 255 (round g))) -3))
        (b5 (ash (max 0 (min 255 (round b))) -3)))
    (logior r5 (ash g5 5) (ash b5 10))))

(defun hex->rgb555 (spec)
  "Convert \"#RRGGBB\", \"RRGGBB\", or 24-bit integer #xRRGGBB into a 15-bit CGB RGB555 color."
  (let ((rgb24
          (etypecase spec
            (integer
             (unless (<= 0 spec #xFFFFFF)
               (error 'chroma-error
                      :format-control "Hex RGB integer out of 24-bit range: ~S"
                      :format-arguments (list spec)))
             spec)
            (string
             (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) spec))
                    (hex (cond
                           ((and (plusp (length trimmed))
                                 (member (char trimmed 0) '(#\# #\$)))
                            (subseq trimmed 1))
                           ((and (>= (length trimmed) 2)
                                 (string-equal (subseq trimmed 0 2) "0x"))
                            (subseq trimmed 2))
                           (t trimmed))))
               (unless (= (length hex) 6)
                 (error 'chroma-error
                        :format-control "Expected 6 hex digits for RGB color, got ~S"
                        :format-arguments (list spec)))
               (multiple-value-bind (val end) (parse-integer hex :radix 16 :junk-allowed t)
                 (unless (and val (= end 6))
                   (error 'chroma-error
                          :format-control "Invalid hex RGB string: ~S"
                          :format-arguments (list spec)))
                 val))))))
    (rgb888->rgb555 (ldb (byte 8 16) rgb24)
                    (ldb (byte 8 8) rgb24)
                    (ldb (byte 8 0) rgb24))))

(defun parse-color-rgb555 (spec)
  "Parse a CHROMA color spec into a 15-bit CGB RGB555 integer.
Accepts: RGB555 integer (<= #x7FFF), (:rgb555 n), (:rgb888 r g b), (r g b), or \"#RRGGBB\"."
  (cond
    ((and (integerp spec) (<= 0 spec #x7FFF)) spec)
    ((stringp spec) (hex->rgb555 spec))
    ((and (consp spec) (eq (first spec) :rgb555))
     (logand (second spec) #x7FFF))
    ((and (consp spec) (eq (first spec) :rgb888))
     (rgb888->rgb555 (second spec) (third spec) (fourth spec)))
    ((and (consp spec) (= (length spec) 3) (every #'realp spec))
     (rgb888->rgb555 (first spec) (second spec) (third spec)))
    (t (error 'chroma-error
              :format-control "Unsupported CHROMA color specification: ~S"
              :format-arguments (list spec)))))

(defun %asset-section-placement (bank)
  "Resolve an asset :BANK designator into (VALUES SECTION-KIND SECTION-BANK)."
  (cond
    ((or (null bank) (eq bank :rom0) (eql bank 0))
     (values :rom0 nil))
    ((or (eq bank :auto) (eq bank :romx))
     (values :romx :auto))
    ((and (integerp bank) (plusp bank))
     (values :romx bank))
    (t (error 'chroma-error
              :format-control "Invalid CHROMA asset bank designator: ~S"
              :format-arguments (list bank)))))

(defun %coerce-octets (seq)
  (if (typep seq '(simple-array (unsigned-byte 8) (*)))
      (copy-seq seq)
      (let* ((len (length seq))
             (out (make-array len :element-type '(unsigned-byte 8))))
        (etypecase seq
          (list
           (loop for b in seq for i from 0
                 do (setf (aref out i) (logand b #xFF))))
          (vector
           (dotimes (i len)
             (setf (aref out i) (logand (aref seq i) #xFF)))))
        out)))

(defun %flatten-palette-colors (colors)
  (let ((items (etypecase colors
                 (list colors)
                 (vector (coerce colors 'list)))))
    (if (and items
             (every (lambda (x)
                      (and (consp x) (not (keywordp (car x))) (= (length x) 4)))
                    items))
        (loop for group in items append group)
        items)))

(defun defpalette (name kind index colors &key (bank :rom0))
  "Compile 4 (or 4*N) CGB color specs into little-endian RGB555 bytes, register a
CHROMA-PALETTE-ASSET on *CURRENT-PROGRAM*, and emit a ROM data section under label NAME."
  (check-type kind (member :bg :obj))
  (let* ((lbl (normalize-symbol-name name))
         (flat (%flatten-palette-colors colors))
         (n (length flat)))
    (unless (and (plusp n) (zerop (mod n 4)))
      (error 'chroma-error
             :format-control "Palette ~A must contain a positive multiple of 4 colors, got ~D."
             :format-arguments (list lbl n)))
    (let ((rgb555 (make-array n :element-type '(unsigned-byte 16)))
          (octets (make-array (* n 2) :element-type '(unsigned-byte 8))))
      (loop for spec in flat for i from 0
            for c = (parse-color-rgb555 spec)
            do (setf (aref rgb555 i) c
                     (aref octets (* i 2)) (ldb (byte 8 0) c)
                     (aref octets (1+ (* i 2))) (ldb (byte 8 8) c)))
      (let ((asset (make-instance 'chroma-palette-asset
                                  :name lbl :kind kind :index index
                                  :colors-rgb555 rgb555 :label lbl)))
        (when *current-program*
          (multiple-value-bind (sec-kind sec-bank) (%asset-section-placement bank)
            (with-section (lbl :kind sec-kind :bank sec-bank
                               :metadata (list :asset :palette :palette-kind kind :index index))
              (emit-item (make-chroma-label :name lbl))
              (emit-item (make-chroma-bytes :data octets))))
          (setf (program-palettes *current-program*)
                (append (program-palettes *current-program*) (list asset))))
        asset))))

;;; ---------------------------------------------------------------------------
;;; 2. Game Boy 2bpp Planar Tile, Tileset, Tilemap & Metasprite Compilers
;;; ---------------------------------------------------------------------------

(defun %tile-char->color (ch)
  (case ch
    ((#\. #\0) 0)
    (#\1 1)
    (#\2 2)
    ((#\3 #\#) 3)
    (otherwise
     (error 'chroma-error
            :format-control "Invalid 2bpp tile pixel character ~S (expected ., 0, 1, 2, 3, or #)."
            :format-arguments (list ch)))))

(defun encode-tile-2bpp (rows)
  "Encode 8 row strings of 8 pixel chars (./0, 1, 2, 3/#; spaces ignored) into a
16-byte Game Boy 2bpp planar tile array (low plane, high plane per row; MSB = left)."
  (let ((row-list (etypecase rows
                    (list rows)
                    (vector (coerce rows 'list)))))
    (unless (= (length row-list) 8)
      (error 'chroma-error
             :format-control "2bpp tile requires exactly 8 rows, got ~D."
             :format-arguments (list (length row-list))))
    (let ((out (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
      (loop for raw-row in row-list for y from 0 do
        (let* ((clean (remove-if (lambda (ch) (member ch '(#\Space #\Tab))) raw-row))
               (lo 0)
               (hi 0))
          (unless (= (length clean) 8)
            (error 'chroma-error
                   :format-control "2bpp tile row ~D requires 8 pixels, got ~D (~S)."
                   :format-arguments (list y (length clean) raw-row)))
          (dotimes (x 8)
            (let ((c (%tile-char->color (char clean x)))
                  (bit-pos (- 7 x)))
              (when (logbitp 0 c) (setf lo (logior lo (ash 1 bit-pos))))
              (when (logbitp 1 c) (setf hi (logior hi (ash 1 bit-pos))))))
          (setf (aref out (* y 2)) lo
                (aref out (1+ (* y 2))) hi)))
      out)))

(defun decode-tile-2bpp (bytes &key (offset 0))
  "Decode 16 bytes of Game Boy 2bpp planar tile data starting at OFFSET into a list
of 8 strings of 8 characters (\"0\"..\"3\")."
  (unless (and (vectorp bytes) (>= (length bytes) (+ offset 16)))
    (error 'chroma-error
           :format-control "decode-tile-2bpp needs at least 16 bytes from offset ~D."
           :format-arguments (list offset)))
  (let ((chars "0123"))
    (loop for y from 0 below 8
          for lo = (aref bytes (+ offset (* y 2)))
          for hi = (aref bytes (+ offset (1+ (* y 2))))
          collect (let ((row (make-string 8)))
                    (dotimes (x 8 row)
                      (let* ((bit-pos (- 7 x))
                             (c (logior (if (logbitp bit-pos lo) 1 0)
                                        (if (logbitp bit-pos hi) 2 0))))
                        (setf (char row x) (char chars c))))))))

(defun encode-tileset-2bpp (tile-list)
  "Encode a sequence of 8-row tile grids (or pre-encoded 16-byte tiles) into one
concatenated Game Boy 2bpp byte array."
  (let* ((items (etypecase tile-list
                  (list tile-list)
                  (vector (coerce tile-list 'list))))
         (count (length items))
         (out (make-array (* count 16) :element-type '(unsigned-byte 8))))
    (loop for tile in items for i from 0
          for encoded = (if (and (vectorp tile) (= (length tile) 16)
                                 (every #'integerp tile))
                            (%coerce-octets tile)
                            (encode-tile-2bpp tile))
          do (replace out encoded :start1 (* i 16)))
    out))

(defun %register-tile-asset (name octets bank)
  (let* ((lbl (normalize-symbol-name name))
         (vec (%coerce-octets octets))
         (count (floor (length vec) 16))
         (asset (make-instance 'chroma-tile-asset
                               :name lbl :bytes vec :count count :label lbl)))
    (when *current-program*
      (multiple-value-bind (sec-kind sec-bank) (%asset-section-placement bank)
        (with-section (lbl :kind sec-kind :bank sec-bank
                           :metadata (list :asset :tiles :count count))
          (emit-item (make-chroma-label :name lbl))
          (emit-item (make-chroma-bytes :data vec))))
      (setf (program-tiles *current-program*)
            (append (program-tiles *current-program*) (list asset))))
    asset))

(defun deftile (name rows &key (bank :rom0))
  "Compile a single 8x8 2bpp tile, register a CHROMA-TILE-ASSET, and emit bytes under NAME."
  (let ((bytes (if (and (vectorp rows) (= (length rows) 16) (every #'integerp rows))
                   (%coerce-octets rows)
                   (encode-tile-2bpp rows))))
    (%register-tile-asset name bytes bank)))

(defun deftileset (name tiles &key (bank :rom0))
  "Compile a sequence of 8x8 tiles (or a flat 16*N byte vector) into a CHROMA-TILE-ASSET
and emit 2bpp bytes under label NAME."
  (let ((bytes (if (and (typep tiles '(simple-array (unsigned-byte 8) (*)))
                        (zerop (mod (length tiles) 16)))
                   (copy-seq tiles)
                   (encode-tileset-2bpp tiles))))
    (%register-tile-asset name bytes bank)))

(defun %flatten-map-bytes (width height data label)
  (let* ((expected (* width height))
         (flat (cond
                 ((and (listp data) (= (length data) height)
                       (every (lambda (r) (or (listp r) (vectorp r))) data))
                  (loop for row in data
                        append (etypecase row (list row) (vector (coerce row 'list)))))
                 ((listp data) data)
                 ((vectorp data) (coerce data 'list))
                 (t (error 'chroma-error
                           :format-control "Invalid map data for ~A."
                           :format-arguments (list label))))))
    (unless (= (length flat) expected)
      (error 'chroma-error
             :format-control "Map ~A (~Dx~D) expected ~D entries, got ~D."
             :format-arguments (list label width height expected (length flat))))
    (%coerce-octets flat)))

(defun defmap (name width height entries &key attrs (bank :rom0))
  "Emit a WIDTH x HEIGHT tilemap under label NAME and optional CGB attribute map
under <NAME>_ATTRS. Returns (VALUES MAP-BYTES ATTR-BYTES)."
  (let* ((lbl (normalize-symbol-name name))
         (map-bytes (%flatten-map-bytes width height entries lbl))
         (attr-bytes (when attrs (%flatten-map-bytes width height attrs
                                                     (concatenate 'string lbl "_ATTRS")))))
    (when *current-program*
      (multiple-value-bind (sec-kind sec-bank) (%asset-section-placement bank)
        (with-section (lbl :kind sec-kind :bank sec-bank
                           :metadata (list :asset :map :width width :height height))
          (emit-item (make-chroma-label :name lbl))
          (emit-item (make-chroma-bytes :data map-bytes))
          (when attr-bytes
            (emit-item (make-chroma-label :name (concatenate 'string lbl "_ATTRS")))
            (emit-item (make-chroma-bytes :data attr-bytes))))))
    (values map-bytes attr-bytes)))

(defun %encode-metasprite-entry (entry)
  (destructuring-bind (dy dx tile &key (pal 0) (bank 0) x-flip y-flip priority) entry
    (let ((flags (logior (logand pal #x07)
                         (if (and bank (not (eql bank 0))) #x08 0)
                         (if x-flip #x20 0)
                         (if y-flip #x40 0)
                         (if priority #x80 0))))
      (values (logand dy #xFF)
              (logand dx #xFF)
              (logand tile #xFF)
              flags))))

(defun defmetasprite (name entries &key (bank :rom0))
  "Compile OAM metasprite ENTRIES ((dy dx tile &key pal bank x-flip y-flip priority) ...),
register a CHROMA-METASPRITE-ASSET, and emit count byte + 4-byte OAM tuples under NAME."
  (let* ((lbl (normalize-symbol-name name))
         (count (length entries))
         (octets (make-array (1+ (* count 4)) :element-type '(unsigned-byte 8))))
    (setf (aref octets 0) (logand count #xFF))
    (loop for entry in entries for i from 0
          for base = (1+ (* i 4)) do
            (multiple-value-bind (dy dx tile flags) (%encode-metasprite-entry entry)
              (setf (aref octets (+ base 0)) dy
                    (aref octets (+ base 1)) dx
                    (aref octets (+ base 2)) tile
                    (aref octets (+ base 3)) flags)))
    (let ((asset (make-instance 'chroma-metasprite-asset
                                :name lbl :entries (copy-tree entries) :label lbl)))
      (when *current-program*
        (multiple-value-bind (sec-kind sec-bank) (%asset-section-placement bank)
          (with-section (lbl :kind sec-kind :bank sec-bank
                             :metadata (list :asset :metasprite :count count))
            (emit-item (make-chroma-label :name lbl))
            (emit-item (make-chroma-bytes :data octets))))
        (setf (program-metasprites *current-program*)
              (append (program-metasprites *current-program*) (list asset))))
      asset)))

;;; ---------------------------------------------------------------------------
;;; 3. Binary Blob Compilers (hUGEDriver Songs, Tables, Raw ROM Data)
;;; ---------------------------------------------------------------------------

(defun defblob (name octets &key (bank :auto))
  "Embed raw OCTETS into a ROM section (:ROM0 when BANK is :ROM0/0, else :ROMX),
register a CHROMA-BLOB-ASSET, and emit global labels <NAME> and <NAME>_END (plus <NAME>_SIZE)."
  (let* ((lbl (normalize-symbol-name name))
         (end-lbl (concatenate 'string lbl "_END"))
         (size-lbl (concatenate 'string lbl "_SIZE"))
         (vec (%coerce-octets octets))
         (size (length vec)))
    (multiple-value-bind (sec-kind sec-bank) (%asset-section-placement bank)
      (let ((asset (make-instance 'chroma-blob-asset
                                  :name lbl :bytes vec :label lbl
                                  :bank (or sec-bank 0))))
        (when *current-program*
          (let ((sec (with-section (lbl :kind sec-kind :bank sec-bank
                                        :metadata (list :asset :blob :size size))
                       (emit-item (make-chroma-label :name lbl))
                       (emit-item (make-chroma-bytes :data vec))
                       (emit-item (make-chroma-label :name end-lbl)))))
            (setf (gethash size-lbl (program-symbols *current-program*))
                  (make-chroma-symbol-entry :name size-lbl :bank 0 :address size
                                            :section sec :kind :equ)))
          (setf (program-blobs *current-program*)
                (append (program-blobs *current-program*) (list asset))))
        asset))))

(defun %read-file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let* ((len (file-length in))
           (buf (make-array len :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun import-binary-blob (name path &key (bank :auto))
  "Read raw bytes from PATH and embed them via DEFBLOB under NAME."
  (defblob name (%read-file-octets path) :bank bank))

;;; ---------------------------------------------------------------------------
;;; 4. Pure-CL RFC 1950/1951 Zlib & DEFLATE Decompressor (Blocks 0, 1, 2)
;;; ---------------------------------------------------------------------------

(defparameter *%inflate-length-base*
  #(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258))
(defparameter *%inflate-length-extra*
  #(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0))
(defparameter *%inflate-dist-base*
  #(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073
    4097 6145 8193 12289 16385 24577))
(defparameter *%inflate-dist-extra*
  #(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13))
(defparameter *%inflate-cl-order*
  #(16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15))

(defstruct (%huff-trie (:conc-name %ht-))
  (left  (make-array 64 :element-type 'fixnum :adjustable t :fill-pointer 1 :initial-element -1))
  (right (make-array 64 :element-type 'fixnum :adjustable t :fill-pointer 1 :initial-element -1))
  (sym   (make-array 64 :element-type 'fixnum :adjustable t :fill-pointer 1 :initial-element -1)))

(defun %build-huffman-trie (lengths)
  "Build a canonical RFC 1951 Huffman binary trie from symbol code-length vector LENGTHS."
  (let ((bl-count (make-array 16 :element-type 'fixnum :initial-element 0))
        (next-code (make-array 16 :element-type 'fixnum :initial-element 0))
        (trie (make-%huff-trie)))
    (dotimes (i (length lengths))
      (let ((len (aref lengths i)))
        (when (and (plusp len) (<= len 15))
          (incf (aref bl-count len)))))
    (let ((code 0))
      (loop for bits from 1 to 15 do
        (setf code (ash (+ code (aref bl-count (1- bits))) 1)
              (aref next-code bits) code)))
    (let ((left (%ht-left trie))
          (right (%ht-right trie))
          (sym (%ht-sym trie)))
      (flet ((alloc-node ()
               (let ((id (length left)))
                 (vector-push-extend -1 left)
                 (vector-push-extend -1 right)
                 (vector-push-extend -1 sym)
                 id)))
        (dotimes (s (length lengths))
          (let ((len (aref lengths s)))
            (when (plusp len)
              (let ((c (aref next-code len))
                    (node 0))
                (incf (aref next-code len))
                (loop for b from (1- len) downto 0 do
                  (let* ((dir (if (logbitp b c) 1 0))
                         (arr (if (zerop dir) left right))
                         (nxt (aref arr node)))
                    (when (< nxt 0)
                      (setf nxt (alloc-node)
                            (aref arr node) nxt))
                    (setf node nxt)))
                (setf (aref sym node) s)))))))
    trie))

(defvar *%fixed-lit-trie*
  (let ((lens (make-array 288 :element-type 'fixnum)))
    (loop for i from 0 to 143 do (setf (aref lens i) 8))
    (loop for i from 144 to 255 do (setf (aref lens i) 9))
    (loop for i from 256 to 279 do (setf (aref lens i) 7))
    (loop for i from 280 to 287 do (setf (aref lens i) 8))
    (%build-huffman-trie lens)))

(defvar *%fixed-dist-trie*
  (%build-huffman-trie (make-array 32 :element-type 'fixnum :initial-element 5)))

(defun %deflate-decompress (src &key (start 0) (end (length src)))
  "Decompress a raw RFC 1951 DEFLATE stream (stored, fixed Huffman, and dynamic Huffman)."
  (let ((pos start)
        (bit-buf 0)
        (bit-cnt 0)
        (out (make-array 1024 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (labels ((ensure-bits (n)
               (loop while (< bit-cnt n) do
                 (when (>= pos end)
                   (error 'chroma-error :format-control "Unexpected end of DEFLATE stream."))
                 (setf bit-buf (logior bit-buf (ash (aref src pos) bit-cnt))
                       pos (1+ pos)
                       bit-cnt (+ bit-cnt 8))))
             (read-bits (n)
               (if (zerop n)
                   0
                   (progn
                     (ensure-bits n)
                     (prog1 (ldb (byte n 0) bit-buf)
                       (setf bit-buf (ash bit-buf (- n))
                             bit-cnt (- bit-cnt n))))))
             (read-bit ()
               (ensure-bits 1)
               (prog1 (logand bit-buf 1)
                 (setf bit-buf (ash bit-buf -1)
                       bit-cnt (1- bit-cnt))))
             (align-byte ()
               (let ((rem (mod bit-cnt 8)))
                 (when (plusp rem)
                   (read-bits rem))))
             (read-u8-aligned ()
               (read-bits 8))
             (read-u16-le-aligned ()
               (let ((lo (read-u8-aligned))
                     (hi (read-u8-aligned)))
                 (logior lo (ash hi 8))))
             (decode-sym (trie)
               (let ((left (%ht-left trie))
                     (right (%ht-right trie))
                     (sym (%ht-sym trie))
                     (node 0))
                 (loop
                   (let ((s (aref sym node)))
                     (when (>= s 0) (return s)))
                   (let ((nxt (aref (if (zerop (read-bit)) left right) node)))
                     (when (< nxt 0)
                       (error 'chroma-error :format-control "Invalid Huffman code in DEFLATE stream."))
                     (setf node nxt)))))
             (inflate-huffman (lit-trie dist-trie)
               (loop
                 (let ((sym (decode-sym lit-trie)))
                   (cond
                     ((< sym 256)
                      (vector-push-extend sym out))
                     ((= sym 256)
                      (return))
                     ((<= 257 sym 285)
                      (let* ((li (- sym 257))
                             (len (+ (svref *%inflate-length-base* li)
                                     (read-bits (svref *%inflate-length-extra* li))))
                             (di (decode-sym dist-trie)))
                        (when (>= di 30)
                          (error 'chroma-error :format-control "Invalid DEFLATE distance code: ~D"
                                               :format-arguments (list di)))
                        (let ((dist (+ (svref *%inflate-dist-base* di)
                                       (read-bits (svref *%inflate-dist-extra* di)))))
                          (when (> dist (length out))
                            (error 'chroma-error :format-control "DEFLATE back-reference out of range."))
                          (dotimes (k len)
                            (declare (ignore k))
                            (vector-push-extend (aref out (- (length out) dist)) out)))))
                     (t (error 'chroma-error :format-control "Invalid DEFLATE symbol: ~D"
                                             :format-arguments (list sym))))))))
      (loop
        (let ((bfinal (read-bit))
              (btype (read-bits 2)))
          (ecase btype
            (0 ; Stored uncompressed block
             (align-byte)
             (let ((len (read-u16-le-aligned))
                   (nlen (read-u16-le-aligned)))
               (unless (= len (logand (lognot nlen) #xFFFF))
                 (error 'chroma-error :format-control "Corrupt stored DEFLATE block length."))
               (dotimes (i len)
                 (declare (ignore i))
                 (vector-push-extend (read-u8-aligned) out))))
            (1 ; Fixed Huffman block
             (inflate-huffman *%fixed-lit-trie* *%fixed-dist-trie*))
            (2 ; Dynamic Huffman block
             (let* ((hlit (+ 257 (read-bits 5)))
                    (hdist (+ 1 (read-bits 5)))
                    (hclen (+ 4 (read-bits 4)))
                    (cl-lens (make-array 19 :element-type 'fixnum :initial-element 0)))
               (dotimes (i hclen)
                 (setf (aref cl-lens (svref *%inflate-cl-order* i)) (read-bits 3)))
               (let* ((cl-trie (%build-huffman-trie cl-lens))
                      (total (+ hlit hdist))
                      (all-lens (make-array total :element-type 'fixnum :initial-element 0))
                      (i 0))
                 (loop while (< i total) do
                   (let ((code (decode-sym cl-trie)))
                     (cond
                       ((<= code 15)
                        (setf (aref all-lens i) code)
                        (incf i))
                       ((= code 16)
                        (when (zerop i)
                          (error 'chroma-error :format-control "Invalid DEFLATE repeat code 16 at start."))
                        (let ((rep (+ 3 (read-bits 2)))
                              (prev (aref all-lens (1- i))))
                          (dotimes (k rep)
                            (declare (ignore k))
                            (when (< i total)
                              (setf (aref all-lens i) prev)
                              (incf i)))))
                       ((= code 17)
                        (let ((rep (+ 3 (read-bits 3))))
                          (dotimes (k rep)
                            (declare (ignore k))
                            (when (< i total)
                              (setf (aref all-lens i) 0)
                              (incf i)))))
                       ((= code 18)
                        (let ((rep (+ 11 (read-bits 7))))
                          (dotimes (k rep)
                            (declare (ignore k))
                            (when (< i total)
                              (setf (aref all-lens i) 0)
                              (incf i)))))
                       (t (error 'chroma-error :format-control "Invalid DEFLATE CL code: ~D"
                                               :format-arguments (list code))))))
                 (let ((lit-trie (%build-huffman-trie (subseq all-lens 0 hlit)))
                       (dist-trie (%build-huffman-trie (subseq all-lens hlit total))))
                   (inflate-huffman lit-trie dist-trie))))))
          (when (= bfinal 1) (return)))))
    (let ((result (make-array (length out) :element-type '(unsigned-byte 8))))
      (replace result out)
      result)))

(defun %zlib-decompress (src &key (start 0) (end (length src)))
  "Decompress a zlib (RFC 1950) octet stream into a (simple-array (unsigned-byte 8) (*))."
  (when (< (- end start) 6)
    (error 'chroma-error :format-control "Zlib stream too short (~D bytes)."
                         :format-arguments (list (- end start))))
  (let ((cmf (aref src start))
        (flg (aref src (1+ start))))
    (unless (= (logand cmf #x0F) 8)
      (error 'chroma-error :format-control "Unsupported zlib compression method: ~D"
                           :format-arguments (list (logand cmf #x0F))))
    (unless (zerop (mod (+ (* cmf 256) flg) 31))
      (error 'chroma-error :format-control "Invalid zlib header checksum."))
    (let ((data-start (+ start 2 (if (logbitp 5 flg) 4 0))))
      (%deflate-decompress src :start data-start :end (- end 4)))))

;;; ---------------------------------------------------------------------------
;;; 5. Shared RGB555 Palette Quantizer & 8x8 2bpp Tile Slicer
;;; ---------------------------------------------------------------------------

(defun %rgb555-luma (c)
  (+ (* 299 (ldb (byte 5 0) c))
     (* 587 (ldb (byte 5 5) c))
     (* 114 (ldb (byte 5 10) c))))

(defun %rgb555-dist2 (a b)
  (let ((dr (- (ldb (byte 5 0) a) (ldb (byte 5 0) b)))
        (dg (- (ldb (byte 5 5) a) (ldb (byte 5 5) b)))
        (db (- (ldb (byte 5 10) a) (ldb (byte 5 10) b))))
    (+ (* dr dr) (* dg dg) (* db db))))

(defun %quantize-rgb555-to-4 (pixel-rgb555 transparent-flags)
  "Select a 4-color CGB RGB555 palette for PIXEL-RGB555 and map every pixel to 0..3."
  (let ((n (length pixel-rgb555))
        (counts (make-hash-table :test #'eql))
        (has-transparent nil))
    (dotimes (i n)
      (if (and transparent-flags (not (zerop (aref transparent-flags i))))
          (setf has-transparent t)
          (incf (gethash (aref pixel-rgb555 i) counts 0))))
    (let* ((unique (loop for k being the hash-keys of counts collect k))
           (sorted (sort unique #'> :key #'%rgb555-luma))
           (pal (make-array 4 :element-type '(unsigned-byte 16) :initial-element 0))
           (slots (if has-transparent 3 4))
           (offset (if has-transparent 1 0)))
      (cond
        ((<= (length sorted) slots)
         (loop for c in sorted for idx from offset do
           (setf (aref pal idx) c)))
        (t
         ;; Pick SLOTS representative colors across the luminance range
         (let ((m (length sorted)))
           (dotimes (k slots)
             (let ((pick (nth (floor (* k (1- m)) (max 1 (1- slots))) sorted)))
               (setf (aref pal (+ offset k)) pick))))))
      ;; Map each pixel to nearest palette entry
      (let ((indices (make-array n :element-type '(unsigned-byte 8) :initial-element 0)))
        (dotimes (i n)
          (if (and transparent-flags (not (zerop (aref transparent-flags i))))
              (setf (aref indices i) 0)
              (let ((c (aref pixel-rgb555 i))
                    (best-idx offset)
                    (best-dist most-positive-fixnum))
                (loop for p from offset below 4
                      for d = (%rgb555-dist2 c (aref pal p))
                      when (< d best-dist) do
                        (setf best-dist d best-idx p))
                (setf (aref indices i) best-idx))))
        (values indices pal)))))

(defun %slice-indices-to-2bpp (indices width height &key max-tiles)
  "Slice a WIDTH x HEIGHT array of 2-bit pixel indices (0..3) into row-major 8x8
Game Boy 2bpp planar tiles. Returns (VALUES TILES-2BPP TILE-COUNT)."
  (let* ((cols (max 1 (ceiling width 8)))
         (rows (max 1 (ceiling height 8)))
         (total (* cols rows))
         (count (if max-tiles (min total max-tiles) total))
         (out (make-array (* count 16) :element-type '(unsigned-byte 8) :initial-element 0))
         (tile-idx 0))
    (block done
      (dotimes (ty rows)
        (dotimes (tx cols)
          (when (>= tile-idx count) (return-from done))
          (let ((base (* tile-idx 16)))
            (dotimes (py 8)
              (let ((iy (+ (* ty 8) py))
                    (lo 0)
                    (hi 0))
                (when (< iy height)
                  (dotimes (px 8)
                    (let ((ix (+ (* tx 8) px)))
                      (when (< ix width)
                        (let ((c (logand (aref indices (+ (* iy width) ix)) #x03))
                              (bp (- 7 px)))
                          (when (logbitp 0 c) (setf lo (logior lo (ash 1 bp))))
                          (when (logbitp 1 c) (setf hi (logior hi (ash 1 bp)))))))))
                (setf (aref out (+ base (* py 2))) lo
                      (aref out (+ base (1+ (* py 2)))) hi))))
          (incf tile-idx))))
    (values out count)))

;;; ---------------------------------------------------------------------------
;;; 6. Pure-CL PNG Importer (Color Types 2, 3, 6; All 5 PNG Filters)
;;; ---------------------------------------------------------------------------

(defun %u32-be (vec off)
  (logior (ash (aref vec off) 24)
          (ash (aref vec (+ off 1)) 16)
          (ash (aref vec (+ off 2)) 8)
          (aref vec (+ off 3))))

(defun %paeth-predictor (a b c)
  (let* ((p (+ a b (- c)))
         (pa (abs (- p a)))
         (pb (abs (- p b)))
         (pc (abs (- p c))))
    (cond ((and (<= pa pb) (<= pa pc)) a)
          ((<= pb pc) b)
          (t c))))

(defun %png-unfilter (raw width height bpp)
  (let* ((stride (* width bpp))
         (out (make-array (* height stride) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (y height out)
      (let* ((in-off (* y (1+ stride)))
             (out-off (* y stride))
             (ftype (aref raw in-off)))
        (dotimes (x stride)
          (let* ((src-b (aref raw (+ in-off 1 x)))
                 (a (if (>= x bpp) (aref out (+ out-off (- x bpp))) 0))
                 (b (if (plusp y) (aref out (+ (- out-off stride) x)) 0))
                 (c (if (and (plusp y) (>= x bpp))
                        (aref out (+ (- out-off stride) (- x bpp)))
                        0))
                 (val (ecase ftype
                        (0 src-b)
                        (1 (logand #xFF (+ src-b a)))
                        (2 (logand #xFF (+ src-b b)))
                        (3 (logand #xFF (+ src-b (ash (+ a b) -1))))
                        (4 (logand #xFF (+ src-b (%paeth-predictor a b c)))))))
            (setf (aref out (+ out-off x)) val)))))))

(defun import-png-tiles (path &key max-tiles)
  "Decode a PNG file (RGB/Indexed/RGBA, 8-bit) in pure Common Lisp, quantize/map
up to 4 CGB RGB555 colors, and slice into 8x8 Game Boy 2bpp tiles.
Returns (VALUES TILES-2BPP PALETTE-RGB555 TILE-COUNT)."
  (let ((data (%read-file-octets path)))
    (when (or (< (length data) 33)
              (not (equalp (subseq data 0 8) #(#x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A))))
      (error 'chroma-error :format-control "~A is not a valid PNG file."
                           :format-arguments (list path)))
    (let ((pos 8)
          (width 0) (height 0) (bit-depth 0) (color-type 0)
          (plte nil)
          (idat-chunks nil))
      (loop while (<= (+ pos 12) (length data)) do
        (let* ((len (%u32-be data pos))
               (ctype (map 'string #'code-char (subseq data (+ pos 4) (+ pos 8))))
               (dstart (+ pos 8))
               (dend (+ dstart len)))
          (when (> (+ dend 4) (length data)) (return))
          (cond
            ((string= ctype "IHDR")
             (setf width (%u32-be data dstart)
                   height (%u32-be data (+ dstart 4))
                   bit-depth (aref data (+ dstart 8))
                   color-type (aref data (+ dstart 9))))
            ((string= ctype "PLTE")
             (setf plte (subseq data dstart dend)))
            ((string= ctype "IDAT")
             (push (subseq data dstart dend) idat-chunks))
            ((string= ctype "IEND")
             (return)))
          (setf pos (+ dend 4))))
      (unless (and (plusp width) (plusp height) (= bit-depth 8)
                   (member color-type '(2 3 6)))
        (error 'chroma-error
               :format-control "Unsupported PNG format in ~A (~Dx~D depth=~D type=~D)."
               :format-arguments (list path width height bit-depth color-type)))
      (let* ((idat-total (reduce #'+ idat-chunks :key #'length :initial-value 0))
             (idat (make-array idat-total :element-type '(unsigned-byte 8)))
             (cursor 0))
        (dolist (chunk (nreverse idat-chunks))
          (replace idat chunk :start1 cursor)
          (incf cursor (length chunk)))
        (let* ((bpp (ecase color-type (2 3) (3 1) (6 4)))
               (inflated (%zlib-decompress idat))
               (pixels (%png-unfilter inflated width height bpp))
               (npix (* width height)))
          (cond
            ;; Indexed color type 3 with PLTE
            ((= color-type 3)
             (let* ((pal-count (if plte (floor (length plte) 3) 0))
                    (pal (make-array 4 :element-type '(unsigned-byte 16) :initial-element 0)))
               (dotimes (i (min 4 pal-count))
                 (setf (aref pal i)
                       (rgb888->rgb555 (aref plte (* i 3))
                                       (aref plte (+ (* i 3) 1))
                                       (aref plte (+ (* i 3) 2)))))
               (let ((indices (make-array npix :element-type '(unsigned-byte 8))))
                 (dotimes (i npix)
                   (let ((idx (aref pixels i)))
                     (setf (aref indices i) (if (< idx 4) idx (logand idx 3)))))
                 (multiple-value-bind (tiles count)
                     (%slice-indices-to-2bpp indices width height :max-tiles max-tiles)
                   (values tiles pal count)))))
            ;; RGB (type 2) or RGBA (type 6)
            (t
             (let ((rgb555 (make-array npix :element-type '(unsigned-byte 16)))
                   (trans (when (= color-type 6)
                            (make-array npix :element-type '(unsigned-byte 8) :initial-element 0))))
               (dotimes (i npix)
                 (let ((off (* i bpp)))
                   (setf (aref rgb555 i)
                         (rgb888->rgb555 (aref pixels off)
                                         (aref pixels (+ off 1))
                                         (aref pixels (+ off 2))))
                   (when (and trans (< (aref pixels (+ off 3)) 128))
                     (setf (aref trans i) 1))))
               (multiple-value-bind (indices pal) (%quantize-rgb555-to-4 rgb555 trans)
                 (multiple-value-bind (tiles count)
                     (%slice-indices-to-2bpp indices width height :max-tiles max-tiles)
                   (values tiles pal count)))))))))))

;;; ---------------------------------------------------------------------------
;;; 7. Pure-CL Binary .aseprite Importer (Palettes #x2019/#x0004 & Cels #x2005)
;;; ---------------------------------------------------------------------------

(defun %u16-le (vec off)
  (logior (aref vec off) (ash (aref vec (+ off 1)) 8)))

(defun %s16-le (vec off)
  (let ((u (%u16-le vec off)))
    (if (>= u #x8000) (- u #x10000) u)))

(defun %u32-le (vec off)
  (logior (aref vec off)
          (ash (aref vec (+ off 1)) 8)
          (ash (aref vec (+ off 2)) 16)
          (ash (aref vec (+ off 3)) 24)))

(defun %parse-aseprite-file (path)
  "Parse a binary .aseprite file into a plist (:width :height :bpp :transparent-idx :palette :frames)."
  (let ((data (%read-file-octets path)))
    (when (or (< (length data) 128)
              (/= (%u16-le data 4) #xA5E0))
      (error 'chroma-error :format-control "~A is not a valid .aseprite file (bad magic)."
                           :format-arguments (list path)))
    (let* ((frame-count (%u16-le data 6))
           (width (%u16-le data 8))
           (height (%u16-le data 10))
           (bpp (%u16-le data 12))
           (trans-idx (aref data 28))
           (palette-vec (make-array 0 :element-type '(unsigned-byte 16) :adjustable t :fill-pointer 0))
           (has-new-pal nil)
           (frames nil)
           (pos 128))
      (flet ((ensure-pal-size (sz)
               (loop while (< (length palette-vec) sz)
                     do (vector-push-extend 0 palette-vec))))
        (dotimes (fi frame-count)
          (declare (ignore fi))
          (when (> (+ pos 16) (length data)) (return))
          (let* ((frame-bytes (%u32-le data pos))
                 (fmagic (%u16-le data (+ pos 4)))
                 (old-chunks (%u16-le data (+ pos 6)))
                 (new-chunks (%u32-le data (+ pos 12)))
                 (chunk-count (if (plusp new-chunks) new-chunks old-chunks))
                 (frame-end (min (length data) (+ pos frame-bytes)))
                 (cpos (+ pos 16))
                 (cels nil))
            (unless (= fmagic #xF1FA)
              (error 'chroma-error :format-control "Invalid .aseprite frame magic #x~4,'0X in ~A."
                                   :format-arguments (list fmagic path)))
            (dotimes (ci chunk-count)
              (declare (ignore ci))
              (when (> (+ cpos 6) frame-end) (return))
              (let* ((csize (%u32-le data cpos))
                     (ctype (%u16-le data (+ cpos 4)))
                     (pstart (+ cpos 6))
                     (pend (min frame-end (+ cpos csize))))
                (case ctype
                  ;; New Palette Chunk (#x2019)
                  (#x2019
                   (when (>= (- pend pstart) 20)
                     (let ((psize (%u32-le data pstart))
                           (first-idx (%u32-le data (+ pstart 4)))
                           (last-idx (%u32-le data (+ pstart 8)))
                           (ep (+ pstart 20)))
                       (setf has-new-pal t)
                       (ensure-pal-size (max psize (1+ last-idx)))
                       (loop for idx from first-idx to last-idx
                             while (<= (+ ep 6) pend) do
                               (let ((flags (%u16-le data ep))
                                     (r (aref data (+ ep 2)))
                                     (g (aref data (+ ep 3)))
                                     (b (aref data (+ ep 4))))
                                 (setf (aref palette-vec idx) (rgb888->rgb555 r g b)
                                       ep (+ ep 6))
                                 (when (and (logbitp 0 flags) (<= (+ ep 2) pend))
                                   (let ((nlen (%u16-le data ep)))
                                     (incf ep (+ 2 nlen)))))))))
                  ;; Old Palette Chunk (#x0004) — fallback if no #x2019
                  (#x0004
                   (when (and (not has-new-pal) (>= (- pend pstart) 2))
                     (let ((packets (%u16-le data pstart))
                           (ep (+ pstart 2))
                           (idx 0))
                       (dotimes (pk packets)
                         (declare (ignore pk))
                         (when (> (+ ep 2) pend) (return))
                         (let* ((skip (aref data ep))
                                (cnt-raw (aref data (1+ ep)))
                                (cnt (if (zerop cnt-raw) 256 cnt-raw)))
                           (incf ep 2)
                           (incf idx skip)
                           (ensure-pal-size (+ idx cnt))
                           (dotimes (k cnt)
                             (declare (ignore k))
                             (when (> (+ ep 3) pend) (return))
                             (setf (aref palette-vec idx)
                                   (rgb888->rgb555 (aref data ep)
                                                   (aref data (+ ep 1))
                                                   (aref data (+ ep 2))))
                             (incf ep 3)
                             (incf idx)))))))
                  ;; Cel Chunk (#x2005)
                  (#x2005
                   (when (>= (- pend pstart) 20)
                     (let ((layer (%u16-le data pstart))
                           (cx (%s16-le data (+ pstart 2)))
                           (cy (%s16-le data (+ pstart 4)))
                           (opacity (aref data (+ pstart 6)))
                           (cel-type (%u16-le data (+ pstart 7))))
                       (when (member cel-type '(0 2))
                         (let* ((cw (%u16-le data (+ pstart 16)))
                                (ch (%u16-le data (+ pstart 18)))
                                (raw (if (= cel-type 0)
                                         (subseq data (+ pstart 20) pend)
                                         (%zlib-decompress data :start (+ pstart 20) :end pend))))
                           (push (list :layer layer :x cx :y cy :opacity opacity
                                       :width cw :height ch :pixels raw)
                                 cels)))))))
                (setf cpos (if (plusp csize) (+ cpos csize) frame-end))))
            (push (nreverse cels) frames)
            (setf pos frame-end))))
      (list :width width :height height :bpp bpp :transparent-idx trans-idx
            :palette (let ((out (make-array (length palette-vec) :element-type '(unsigned-byte 16))))
                       (replace out palette-vec)
                       out)
            :frames (nreverse frames)))))

(defun import-aseprite-palettes (path)
  "Extract CGB RGB555 palettes from a binary .aseprite file (chunk #x2019 or #x0004).
Returns (VALUES PALETTE-GROUPS FLAT-RGB555-VECTOR) where PALETTE-GROUPS is a list of
4-element RGB555 vectors."
  (let* ((parsed (%parse-aseprite-file path))
         (flat (getf parsed :palette))
         (n (length flat))
         (groups (loop for base from 0 below n by 4
                       collect (let ((g (make-array 4 :element-type '(unsigned-byte 16)
                                                      :initial-element 0)))
                                 (dotimes (i 4 g)
                                   (when (< (+ base i) n)
                                     (setf (aref g i) (aref flat (+ base i)))))))))
    (values groups flat)))

(defun import-aseprite-tiles (path &key (frame 0) max-tiles)
  "Decode cels (raw type 0 and zlib-compressed type 2) from FRAME of a binary
.aseprite file into 8x8 Game Boy 2bpp tiles.
Returns (VALUES TILES-2BPP PALETTE-RGB555 TILE-COUNT)."
  (let* ((parsed (%parse-aseprite-file path))
         (w (getf parsed :width))
         (h (getf parsed :height))
         (bpp (getf parsed :bpp))
         (flat-pal (getf parsed :palette))
         (frames (getf parsed :frames))
         (cels (nth frame frames))
         (npix (* w h)))
    (unless (and (plusp w) (plusp h))
      (error 'chroma-error :format-control "Empty .aseprite canvas in ~A."
                           :format-arguments (list path)))
    (case bpp
      ;; 8-bit Indexed
      (8
       (let ((canvas (make-array npix :element-type '(unsigned-byte 8) :initial-element 0))
             (pal (make-array 4 :element-type '(unsigned-byte 16) :initial-element 0)))
         (dotimes (i (min 4 (length flat-pal)))
           (setf (aref pal i) (aref flat-pal i)))
         (dolist (cel cels)
           (let ((cx (getf cel :x)) (cy (getf cel :y))
                 (cw (getf cel :width)) (ch (getf cel :height))
                 (pix (getf cel :pixels)))
             (dotimes (y ch)
               (let ((dy (+ cy y)))
                 (when (<= 0 dy (1- h))
                   (dotimes (x cw)
                     (let ((dx (+ cx x))
                           (si (+ (* y cw) x)))
                       (when (and (<= 0 dx (1- w)) (< si (length pix)))
                         (setf (aref canvas (+ (* dy w) dx))
                               (logand (aref pix si) #x03))))))))))
         (multiple-value-bind (tiles count)
             (%slice-indices-to-2bpp canvas w h :max-tiles max-tiles)
           (values tiles pal count))))
      ;; 32-bit RGBA
      (32
       (let ((rgb555 (make-array npix :element-type '(unsigned-byte 16) :initial-element 0))
             (trans (make-array npix :element-type '(unsigned-byte 8) :initial-element 1)))
         (dolist (cel cels)
           (let ((cx (getf cel :x)) (cy (getf cel :y))
                 (cw (getf cel :width)) (ch (getf cel :height))
                 (pix (getf cel :pixels)))
             (dotimes (y ch)
               (let ((dy (+ cy y)))
                 (when (<= 0 dy (1- h))
                   (dotimes (x cw)
                     (let ((dx (+ cx x))
                           (si (* (+ (* y cw) x) 4)))
                       (when (and (<= 0 dx (1- w)) (<= (+ si 4) (length pix)))
                         (let ((a (aref pix (+ si 3))))
                           (when (>= a 128)
                             (setf (aref rgb555 (+ (* dy w) dx))
                                   (rgb888->rgb555 (aref pix si)
                                                   (aref pix (+ si 1))
                                                   (aref pix (+ si 2)))
                                   (aref trans (+ (* dy w) dx)) 0)))))))))))
         (multiple-value-bind (indices pal) (%quantize-rgb555-to-4 rgb555 trans)
           (multiple-value-bind (tiles count)
               (%slice-indices-to-2bpp indices w h :max-tiles max-tiles)
             (values tiles pal count)))))
      ;; 16-bit Grayscale (Value, Alpha)
      (16
       (let ((indices (make-array npix :element-type '(unsigned-byte 8) :initial-element 0))
             (pal (make-array 4 :element-type '(unsigned-byte 16)
                                :initial-contents '(#x7FFF #x5AD6 #x294A #x0000))))
         (dolist (cel cels)
           (let ((cx (getf cel :x)) (cy (getf cel :y))
                 (cw (getf cel :width)) (ch (getf cel :height))
                 (pix (getf cel :pixels)))
             (dotimes (y ch)
               (let ((dy (+ cy y)))
                 (when (<= 0 dy (1- h))
                   (dotimes (x cw)
                     (let ((dx (+ cx x))
                           (si (* (+ (* y cw) x) 2)))
                       (when (and (<= 0 dx (1- w)) (<= (+ si 2) (length pix)))
                         (when (>= (aref pix (1+ si)) 128)
                           (setf (aref indices (+ (* dy w) dx))
                                 (- 3 (ash (aref pix si) -6))))))))))))
         (multiple-value-bind (tiles count)
             (%slice-indices-to-2bpp indices w h :max-tiles max-tiles)
           (values tiles pal count))))
      (otherwise
       (error 'chroma-error :format-control "Unsupported .aseprite color depth ~D in ~A."
                            :format-arguments (list bpp path))))))
