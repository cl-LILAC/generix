;;;; Standalone tests for CHROMA Declarative Assets, Binary Blobs,
;;;; Pure-CL Zlib/DEFLATE Inflate, PNG Importer, and Binary .aseprite Importer.
;;;;
;;;;   sbcl --noinform --non-interactive --load tests/test-chroma-assets.lisp

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system "generix/gbc-studio")
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(unless (find-package :generix.chroma)
  (load "apps/chroma/package.lisp"))
(unless (fboundp (find-symbol "MAKE-CHROMA-PROGRAM" :generix.chroma))
  (load "apps/chroma/ir.lisp"))
(unless (fboundp (find-symbol "IMPORT-PNG-TILES" :generix.chroma))
  (load "apps/chroma/assets.lisp"))

(defpackage #:generix.chroma-assets-tests
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:c #:generix.chroma)
                    (#:gbc #:generix.gbc-studio)))
(in-package #:generix.chroma-assets-tests)

(defun check (label ok &optional detail)
  (record-check label ok detail))

;;; ---------------------------------------------------------------------------
;;; 1. Color & RGB555 Conversion Tests
;;; ---------------------------------------------------------------------------

(defun color-tests ()
  (check "rgb888->rgb555 converts white, black, and primaries accurately"
         (and (= #x0000 (c:rgb888->rgb555 0 0 0))
              (= #x7FFF (c:rgb888->rgb555 255 255 255))
              (= #x001F (c:rgb888->rgb555 255 0 0))
              (= #x03E0 (c:rgb888->rgb555 0 255 0))
              (= #x7C00 (c:rgb888->rgb555 0 0 255))))
  (check "hex->rgb555 accepts #RRGGBB, RRGGBB, and 24-bit integer"
         (and (= #x7FFF (c:hex->rgb555 "#FFFFFF"))
              (= #x001F (c:hex->rgb555 "FF0000"))
              (= #x03E0 (c:hex->rgb555 "#00ff00"))
              (= #x7C00 (c:hex->rgb555 #x0000FF))))
  (check "parse-color-rgb555 handles all 5 spec formats"
         (and (= #x5AD6 (c:parse-color-rgb555 #x5AD6))
              (= #x1234 (c:parse-color-rgb555 '(:rgb555 #x1234)))
              (= #x001F (c:parse-color-rgb555 '(:rgb888 255 0 0)))
              (= #x03E0 (c:parse-color-rgb555 '(0 255 0)))
              (= #x7C00 (c:parse-color-rgb555 "#0000FF")))))

;;; ---------------------------------------------------------------------------
;;; 2. 2bpp Tile Encode / Decode Bit-Exact Round-Trip Tests
;;; ---------------------------------------------------------------------------

(defun tile-2bpp-tests ()
  (let* ((tile0 '("1.1. 1.1."
                  ".1.1 .1.1"
                  "1.1. 1.1."
                  ".1.1 .1.1"
                  "1.1. 1.1."
                  ".1.1 .1.1"
                  "1.1. 1.1."
                  ".1.1 .1.1"))
         (tile1 '("###3 333#"
                  "3222 2223"
                  "3211 1123"
                  "3212 2123"
                  "3212 2123"
                  "3211 1123"
                  "3222 2223"
                  "3333 3333"))
         (tile2 '("...11..."
                  "..1331.."
                  ".133331."
                  "13333331"
                  "13333331"
                  ".133331."
                  "..1331.."
                  "...11..."))
         (tile3 '("...33..."
                  "..2332.."
                  ".233332."
                  "33333333"
                  "33333333"
                  ".233332."
                  "..2332.."
                  "...33..."))
         (expected0 #(#xAA #x00 #x55 #x00 #xAA #x00 #x55 #x00
                      #xAA #x00 #x55 #x00 #xAA #x00 #x55 #x00))
         (expected1 #(#xFF #xFF #x81 #xFF #xBD #xC3 #xA5 #xDB
                      #xA5 #xDB #xBD #xC3 #x81 #xFF #xFF #xFF))
         (expected2 #(#x18 #x00 #x3C #x18 #x7E #x3C #xFF #x7E
                      #xFF #x7E #x7E #x3C #x3C #x18 #x18 #x00))
         (expected3 #(#x18 #x18 #x18 #x3C #x3C #x7E #xFF #xFF
                      #xFF #xFF #x3C #x7E #x18 #x3C #x18 #x18))
         (b0 (c:encode-tile-2bpp tile0))
         (b1 (c:encode-tile-2bpp tile1))
         (b2 (c:encode-tile-2bpp tile2))
         (b3 (c:encode-tile-2bpp tile3)))
    (check "encode-tile-2bpp matches test_rom.asm bit-for-bit across all 4 tiles"
           (and (equalp b0 expected0)
                (equalp b1 expected1)
                (equalp b2 expected2)
                (equalp b3 expected3)))
    (check "decode-tile-2bpp round-trips every tile back to identical 2bpp bytes"
           (every (lambda (bytes)
                    (let ((decoded (c:decode-tile-2bpp bytes)))
                      (and (= 8 (length decoded))
                           (every (lambda (row) (= 8 (length row))) decoded)
                           (equalp bytes (c:encode-tile-2bpp decoded)))))
                  (list b0 b1 b2 b3)))
    (let ((ts (c:encode-tileset-2bpp (list tile0 tile1 tile2 tile3))))
      (check "encode-tileset-2bpp concatenates 4 tiles into 64 bytes"
             (and (= 64 (length ts))
                  (equalp (subseq ts 0 16) expected0)
                  (equalp (subseq ts 48 64) expected3))))))

;;; ---------------------------------------------------------------------------
;;; 3. Declarative Asset IR & Registration Tests
;;; ---------------------------------------------------------------------------

(defun asset-ir-tests (dir)
  (let ((blob-file (merge-pathnames "song_stub.bin" dir)))
    (with-open-file (out blob-file :direction :output :if-exists :supersede
                                   :element-type '(unsigned-byte 8))
      (write-sequence #(#xDE #xAD #xBE #xEF #x12 #x34 #x56 #x78) out))
    (c:with-chroma-program (prog "ASSET-TEST" :title "ASSETTEST")
      (let* ((pal (c:defpalette 'TestBgPal :bg 0 '("#FFFFFF" (:rgb888 255 0 0) (0 255 0) #x7C00)))
             (tile (c:deftile 'SingleTile '("33333333" "3......3" "3......3" "3......3"
                                            "3......3" "3......3" "3......3" "33333333")))
             (tset (c:deftileset 'PairTiles
                     '(("11111111" "11111111" "11111111" "11111111"
                        "11111111" "11111111" "11111111" "11111111")
                       ("22222222" "22222222" "22222222" "22222222"
                        "22222222" "22222222" "22222222" "22222222"))))
             (ms (c:defmetasprite 'HeroMeta
                   '((0 0 #x01 :pal 2 :bank 1 :x-flip t)
                     (0 8 #x02 :pal 3 :y-flip t :priority t))))
             (blob1 (c:defblob 'InlineBlob #(#x01 #x02 #x03 #x04) :bank :auto))
             (blob2 (c:import-binary-blob 'SongBlob blob-file :bank 2)))
        (c:defmap 'MiniMap 2 2 '(0 1 2 3) :attrs '(#x00 #x01 #x08 #x20))
        (check "defpalette registers chroma-palette-asset and emits 8 LE RGB555 bytes"
               (let* ((sec (c:find-section 'TestBgPal prog))
                      (bytes-item (and sec (aref (c:section-items sec) 1))))
                 (and (member pal (c:program-palettes prog))
                      (equalp (c:palette-asset-colors-rgb555 pal)
                              #(#x7FFF #x001F #x03E0 #x7C00))
                      bytes-item
                      (equalp (c:bytes-data bytes-item)
                              #(#xFF #x7F #x1F #x00 #xE0 #x03 #x00 #x7C)))))
        (check "deftile and deftileset register chroma-tile-assets with accurate counts"
               (and (member tile (c:program-tiles prog))
                    (member tset (c:program-tiles prog))
                    (= 1 (c:tile-asset-count tile))
                    (= 2 (c:tile-asset-count tset))
                    (= 32 (length (c:tile-asset-bytes tset)))))
        (check "defmap emits map bytes and <name>_ATTRS label + attribute bytes"
               (let* ((sec (c:find-section 'MiniMap prog))
                      (items (and sec (c:section-items sec))))
                 (and sec (= 4 (length items))
                      (string= "MINIMAP" (c:label-name (aref items 0)))
                      (equalp #(#x00 #x01 #x02 #x03) (c:bytes-data (aref items 1)))
                      (string= "MINIMAP_ATTRS" (c:label-name (aref items 2)))
                      (equalp #(#x00 #x01 #x08 #x20) (c:bytes-data (aref items 3))))))
        (check "defmetasprite registers asset and emits count + 4-byte OAM tuples"
               (let* ((sec (c:find-section 'HeroMeta prog))
                      (bytes (and sec (c:bytes-data (aref (c:section-items sec) 1)))))
                 (and (member ms (c:program-metasprites prog))
                      bytes
                      (= 9 (length bytes))
                      ;; Count = 2
                      (= 2 (aref bytes 0))
                      ;; Entry 0: pal=2 | bank1(#x08) | xflip(#x20) = #x2A
                      (equalp (subseq bytes 1 5) #(0 0 #x01 #x2A))
                      ;; Entry 1: pal=3 | yflip(#x40) | pri(#x80) = #xC3
                      (equalp (subseq bytes 5 9) #(0 8 #x02 #xC3)))))
        (check "defblob and import-binary-blob emit ROMX sections, _END labels, and _SIZE symbols"
               (let* ((sec1 (c:find-section 'InlineBlob prog))
                      (sec2 (c:find-section 'SongBlob prog))
                      (sz2 (gethash "SONGBLOB_SIZE" (c:program-symbols prog))))
                 (and (member blob1 (c:program-blobs prog))
                      (member blob2 (c:program-blobs prog))
                      (eq :romx (c:section-kind sec1))
                      (eq :auto (c:section-bank sec1))
                      (eq :romx (c:section-kind sec2))
                      (= 2 (c:section-bank sec2))
                      (string= "SONGBLOB_END" (c:label-name (aref (c:section-items sec2) 2)))
                      sz2 (= 8 (c:csym-address sz2))
                      (equalp (c:blob-asset-bytes blob2)
                              #(#xDE #xAD #xBE #xEF #x12 #x34 #x56 #x78)))))))))

;;; ---------------------------------------------------------------------------
;;; 4. Pure-CL PNG Importer Round-Trip Tests
;;; ---------------------------------------------------------------------------

(defun png-importer-tests (dir)
  ;; Build a 16x8 (2-tile) 4-color BGRA image, write via gbc-write-png-file, import back!
  (let* ((w 16) (h 8)
         ;; 4 distinct RGB888 colors (exact multiples of 8 so RGB555 is lossless)
         ;; Sorted lightest -> darkest: white, yellow, cyan, dark-navy
         (colors '((248 248 248)  ; #x7FFF
                   (248 248   0)  ; #x03FF
                   (  0 200 248)  ; #x7F20
                   ( 16  24  48))); #x1862
         (bgra (make-array (* w h 4) :element-type '(unsigned-byte 8) :initial-element #xFF))
         (expected-rgb555 (make-array (* w h) :element-type '(unsigned-byte 16)))
         (png-path (merge-pathnames "two_tiles.png" dir)))
    (dotimes (y h)
      (dotimes (x w)
        (let* ((cidx (if (< x 8)
                         ;; Tile 0: checkerboard of colors 0 & 1
                         (if (evenp (+ x y)) 0 1)
                         ;; Tile 1: border of color 3, inner color 2
                         (if (or (= x 8) (= x 15) (= y 0) (= y 7)) 3 2)))
               (rgb (nth cidx colors))
               (off (* (+ (* y w) x) 4)))
          (setf (aref bgra (+ off 0)) (third rgb)   ; B
                (aref bgra (+ off 1)) (second rgb)  ; G
                (aref bgra (+ off 2)) (first rgb)   ; R
                (aref bgra (+ off 3)) #xFF
                (aref expected-rgb555 (+ (* y w) x))
                (c:rgb888->rgb555 (first rgb) (second rgb) (third rgb))))))
    (gbc:gbc-write-png-file png-path w h bgra :bgra-p t)
    (multiple-value-bind (tiles pal count) (c:import-png-tiles png-path)
      (check "import-png-tiles decodes 16x8 PNG into 2 tiles (32 bytes) + 4-color RGB555 palette"
             (and (= count 2)
                  (= 32 (length tiles))
                  (= 4 (length pal))))
      ;; Reconstruct every pixel's RGB555 from (tiles, pal) and compare with original!
      (let ((rows0 (c:decode-tile-2bpp tiles :offset 0))
            (rows1 (c:decode-tile-2bpp tiles :offset 16))
            (all-match t))
        (dotimes (y h)
          (dotimes (x w)
            (let* ((ch (if (< x 8)
                           (char (nth y rows0) x)
                           (char (nth y rows1) (- x 8))))
                   (idx (- (char-code ch) (char-code #\0)))
                   (got (aref pal idx))
                   (exp (aref expected-rgb555 (+ (* y w) x))))
              (unless (= got exp) (setf all-match nil)))))
        (check "import-png-tiles reproduces every pixel's RGB555 color bit-exactly"
               all-match)))
    (multiple-value-bind (tiles1 pal1 count1) (c:import-png-tiles png-path :max-tiles 1)
      (declare (ignore pal1))
      (check "import-png-tiles respects :max-tiles 1"
             (and (= count1 1) (= 16 (length tiles1)))))))

;;; ---------------------------------------------------------------------------
;;; 5. Pure-CL Synthetic Binary .aseprite Importer Tests
;;; ---------------------------------------------------------------------------

(defun push-u16-le (vec v)
  (vector-push-extend (ldb (byte 8 0) v) vec)
  (vector-push-extend (ldb (byte 8 8) v) vec))

(defun push-u32-le (vec v)
  (vector-push-extend (ldb (byte 8 0) v) vec)
  (vector-push-extend (ldb (byte 8 8) v) vec)
  (vector-push-extend (ldb (byte 8 16) v) vec)
  (vector-push-extend (ldb (byte 8 24) v) vec))

(defun make-synthetic-aseprite (path width height bpp palette-rgb cel-pixels &key (compressed-p nil))
  "Write a minimal valid binary .aseprite file (magic #xA5E0, frame #xF1FA,
palette chunk #x2019, and cel chunk #x2005 type 0 or type 2)."
  (let ((pal-chunk (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (cel-chunk (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    ;; Build #x2019 palette chunk
    (let* ((ncolors (length palette-rgb))
           (csize (+ 6 20 (* ncolors 6))))
      (push-u32-le pal-chunk csize)
      (push-u16-le pal-chunk #x2019)
      (push-u32-le pal-chunk ncolors)
      (push-u32-le pal-chunk 0)
      (push-u32-le pal-chunk (1- ncolors))
      (dotimes (i 8) (declare (ignore i)) (vector-push-extend 0 pal-chunk))
      (dolist (rgb palette-rgb)
        (push-u16-le pal-chunk 0) ; flags = 0 (no name)
        (vector-push-extend (first rgb) pal-chunk)
        (vector-push-extend (second rgb) pal-chunk)
        (vector-push-extend (third rgb) pal-chunk)
        (vector-push-extend 255 pal-chunk)))
    ;; Build #x2005 cel chunk (type 0 raw or type 2 zlib compressed)
    (let* ((payload (if compressed-p
                        (gbc::%png-deflate cel-pixels)
                        cel-pixels))
           (csize (+ 6 16 4 (length payload))))
      (push-u32-le cel-chunk csize)
      (push-u16-le cel-chunk #x2005)
      (push-u16-le cel-chunk 0)     ; layer 0
      (push-u16-le cel-chunk 0)     ; x = 0
      (push-u16-le cel-chunk 0)     ; y = 0
      (vector-push-extend 255 cel-chunk) ; opacity
      (push-u16-le cel-chunk (if compressed-p 2 0))
      (dotimes (i 7) (declare (ignore i)) (vector-push-extend 0 cel-chunk))
      (push-u16-le cel-chunk width)
      (push-u16-le cel-chunk height)
      (dotimes (i (length payload))
        (vector-push-extend (aref payload i) cel-chunk)))
    ;; Assemble full file: 128-byte header + 16-byte frame header + 2 chunks
    (let* ((frame-size (+ 16 (length pal-chunk) (length cel-chunk)))
           (file-size (+ 128 frame-size))
           (out (make-array file-size :element-type '(unsigned-byte 8) :initial-element 0)))
      ;; File header (128 bytes)
      (setf (aref out 0) (ldb (byte 8 0) file-size)
            (aref out 1) (ldb (byte 8 8) file-size)
            (aref out 2) (ldb (byte 8 16) file-size)
            (aref out 3) (ldb (byte 8 24) file-size)
            (aref out 4) #xE0 (aref out 5) #xA5 ; magic #xA5E0
            (aref out 6) 1    (aref out 7) 0    ; 1 frame
            (aref out 8) (ldb (byte 8 0) width)  (aref out 9) (ldb (byte 8 8) width)
            (aref out 10) (ldb (byte 8 0) height) (aref out 11) (ldb (byte 8 8) height)
            (aref out 12) bpp (aref out 13) 0)
      ;; Frame header (16 bytes at offset 128)
      (setf (aref out 128) (ldb (byte 8 0) frame-size)
            (aref out 129) (ldb (byte 8 8) frame-size)
            (aref out 130) (ldb (byte 8 16) frame-size)
            (aref out 131) (ldb (byte 8 24) frame-size)
            (aref out 132) #xFA (aref out 133) #xF1 ; magic #xF1FA
            (aref out 134) 2    (aref out 135) 0    ; old chunks = 2
            (aref out 136) 100  (aref out 137) 0    ; duration = 100ms
            (aref out 140) 2)                       ; new chunks = 2
      (replace out pal-chunk :start1 144)
      (replace out cel-chunk :start1 (+ 144 (length pal-chunk)))
      (with-open-file (s path :direction :output :if-exists :supersede
                              :element-type '(unsigned-byte 8))
        (write-sequence out s))
      path)))

(defun aseprite-importer-tests (dir)
  (let* ((pal-rgb '((248 248 248) (248 0 0) (0 248 0) (0 0 248)
                    (0 0 0) (248 248 0) (0 248 248) (248 0 248)))
         ;; 16x8 indexed raw cel (tile 0 = color 1, tile 1 = color 3)
         (raw-idx (make-array (* 16 8) :element-type '(unsigned-byte 8)))
         ;; 16x8 RGBA compressed cel
         (rgba-pix (make-array (* 16 8 4) :element-type '(unsigned-byte 8) :initial-element 255))
         (ase-raw (merge-pathnames "raw_indexed.aseprite" dir))
         (ase-cmp (merge-pathnames "compressed_rgba.aseprite" dir)))
    (dotimes (y 8)
      (dotimes (x 16)
        (let* ((cidx (if (< x 8) 1 3))
               (rgb (nth cidx pal-rgb))
               (off (* (+ (* y 16) x) 4)))
          (setf (aref raw-idx (+ (* y 16) x)) cidx
                (aref rgba-pix (+ off 0)) (first rgb)
                (aref rgba-pix (+ off 1)) (second rgb)
                (aref rgba-pix (+ off 2)) (third rgb)
                (aref rgba-pix (+ off 3)) 255))))
    (make-synthetic-aseprite ase-raw 16 8 8 pal-rgb raw-idx :compressed-p nil)
    (make-synthetic-aseprite ase-cmp 16 8 32 pal-rgb rgba-pix :compressed-p t)

    ;; Palette extraction (#x2019)
    (multiple-value-bind (groups flat) (c:import-aseprite-palettes ase-raw)
      (check "import-aseprite-palettes extracts 2 CGB 4-color palettes from #x2019 chunk"
             (and (= 2 (length groups))
                  (= 8 (length flat))
                  (equalp (first groups) #(#x7FFF #x001F #x03E0 #x7C00))
                  (equalp (second groups) #(#x0000 #x03FF #x7FE0 #x7C1F)))))

    ;; Raw cel (type 0, indexed 8bpp)
    (multiple-value-bind (tiles pal count) (c:import-aseprite-tiles ase-raw)
      (check "import-aseprite-tiles decodes raw cel type 0 (8bpp indexed) into 2 exact tiles"
             (and (= count 2) (= 32 (length tiles))
                  (equalp pal #(#x7FFF #x001F #x03E0 #x7C00))
                  (every (lambda (r) (string= r "11111111")) (c:decode-tile-2bpp tiles :offset 0))
                  (every (lambda (r) (string= r "33333333")) (c:decode-tile-2bpp tiles :offset 16)))))

    ;; Compressed cel (type 2, RGBA 32bpp via zlib inflate)
    (multiple-value-bind (tiles pal count) (c:import-aseprite-tiles ase-cmp)
      (let ((rows0 (c:decode-tile-2bpp tiles :offset 0))
            (rows1 (c:decode-tile-2bpp tiles :offset 16)))
        (check "import-aseprite-tiles decodes zlib-compressed cel type 2 (32bpp RGBA) cleanly"
               (and (= count 2) (= 32 (length tiles)) (= 4 (length pal))
                    (let* ((i0 (- (char-code (char (first rows0) 0)) (char-code #\0)))
                           (i1 (- (char-code (char (first rows1) 0)) (char-code #\0))))
                      (and (= (aref pal i0) #x001F)
                           (= (aref pal i1) #x7C00)))))))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("CHROMA Assets & Importers")
  (color-tests)
  (tile-2bpp-tests)
  (with-temp-dir (dir "chroma-assets-")
    (asset-ir-tests dir)
    (png-importer-tests dir)
    (aseprite-importer-tests dir)))
(format t "~&CHROMA Assets & Importers checks passed.~%")
