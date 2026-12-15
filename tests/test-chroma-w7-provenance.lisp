;;;; Standalone unit test suite for CHROMA Wave 7 Track 1:
;;;; VRAM/OAM -> ROM Provenance Resolver & Agent Edit-Intent Packet Builder.
;;;;
;;;; Run standalone via:
;;;;   HOME=/tmp/generix-test-chroma-w7-provenance sbcl --noinform --non-interactive \
;;;;     --load tests/test-chroma-w7-provenance.lisp

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-w7-provenance")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME"  . "/.cache")
                                 ("XDG_STATE_HOME"  . "/.local/state")
                                 ("XDG_DATA_HOME"   . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w7-prov-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w7-prov-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w7-prov-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w7-prov-root*))
(asdf:load-system :generix/chroma)
(unless (and (find-symbol "CHROMA-RESOLVE-TILE-PROVENANCE" :generix.chroma)
             (fboundp (find-symbol "CHROMA-RESOLVE-TILE-PROVENANCE" :generix.chroma)))
  (load (merge-pathnames "apps/chroma/vram-provenance.lisp" cl-user::*chroma-w7-prov-root*)))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w7-provenance-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)))
(in-package #:generix.chroma-w7-provenance-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun make-u8-pattern (base &optional (len 16))
  (let ((v (make-array len :element-type '(unsigned-byte 8))))
    (dotimes (i len v)
      (setf (aref v i) (logand (+ base (* i 11)) #xFF)))))

(defun make-prov-mock-machine ()
  (let ((m (gbc:make-mock-gbc-machine)))
    (setf (gbc:gbc-rom-title m) "PROVTEST"
          (gbc:gbc-rom-crc32 m) #xDEADBEEF)
    ;; Seed a few SM83 bytes at #x4200 (ld a, $12; ld ($8000), a; ret) for loader disasm
    (gbc:gbc-write-region m :rom #x4200
                          (make-array 6 :element-type '(unsigned-byte 8)
                                        :initial-contents '(#x3E #x12 #xEA #x00 #x80 #xC9)))
    m))

;;; ---------------------------------------------------------------------------
;;; 1. Exact ROM Byte Scanner (ROM0, ROMX, Multi-Match, String Guard)
;;; ---------------------------------------------------------------------------

(defun test-rom-byte-scanner ()
  (let ((rom (make-array #x10000 :element-type '(unsigned-byte 8) :initial-element 0))
        (pat-a (make-u8-pattern #xA1 16))
        (pat-b (make-u8-pattern #x53 16))
        (pat-miss (make-u8-pattern #xE7 16)))
    ;; Place pat-a once in ROM0 (#x0900)
    (replace rom pat-a :start1 #x0900)
    ;; Place pat-b three times: ROM0 (#x1200), Bank 1 (#x4500), Bank 3 (#xC123)
    (replace rom pat-b :start1 #x1200)
    (replace rom pat-b :start1 #x4500)
    (replace rom pat-b :start1 #xC123)

    (let ((m-a (chroma-scan-rom-for-bytes rom pat-a))
          (m-b (chroma-scan-rom-for-bytes rom pat-b))
          (m-b-cap (chroma-scan-rom-for-bytes rom pat-b :max-matches 2))
          (m-miss (chroma-scan-rom-for-bytes rom pat-miss))
          (m-empty (chroma-scan-rom-for-bytes rom #())))
      (check "chroma-scan-rom-for-bytes finds exact ROM0 match with bank=0 and addr=offset"
             (and (= (length m-a) 1)
                  (= (getf (first m-a) :offset) #x0900)
                  (= (getf (first m-a) :bank) 0)
                  (= (getf (first m-a) :addr) #x0900)))

      (check "chroma-scan-rom-for-bytes finds multi-bank ROMX matches and honors :max-matches"
             (and (= (length m-b) 3)
                  (= (getf (first m-b) :bank) 0)
                  (= (getf (first m-b) :addr) #x1200)
                  (= (getf (second m-b) :bank) 1)
                  (= (getf (second m-b) :addr) #x4500)
                  (= (getf (third m-b) :bank) 3)
                  (= (getf (third m-b) :addr) #x4123)
                  (= (length m-b-cap) 2)
                  (null m-miss)
                  (null m-empty))))

    ;; Strings must NOT pass as byte vectors (guard (and (vectorp x) (not (stringp x))))
    (let ((signaled (handler-case
                        (progn (chroma-scan-rom-for-bytes "NOT-A-BYTE-VEC" pat-a) nil)
                      (chroma-error () t))))
      (check "chroma-scan-rom-for-bytes rejects strings cleanly instead of treating them as byte vectors"
             signaled))))

;;; ---------------------------------------------------------------------------
;;; 2. Tile Provenance (:exact-rom, :multi-rom, :compressed + Symbol, :unknown)
;;; ---------------------------------------------------------------------------

(defun test-tile-provenance-modes ()
  (let ((m (make-prov-mock-machine))
        (tile-exact (make-u8-pattern #x31 16))
        (tile-multi (make-u8-pattern #x77 16))
        (tile-comp  (make-u8-pattern #xC5 16))
        (tile-unk   (make-u8-pattern #x99 16)))
    (unwind-protect
        (progn
          ;; Install symbol table with writer routine DecompressHeroTiles at bank 2 $4200
          (setf (gbc:gbc-symbol-table m)
                (gbc:make-symbol-table
                 (list (make-instance 'gbc:gbc-symbol
                                      :name "DecompressHeroTiles"
                                      :bank 2
                                      :address #x4200
                                      :kind :code))))

          ;; 1. Exact ROM match: tile 5 in VRAM bank 0 matches ROM bank 1 $4800
          (gbc:gbc-write-region m :rom #x4800 tile-exact)
          (gbc:gbc-write-region m :vram (* 5 16) tile-exact)
          (let ((p (chroma-resolve-tile-provenance m 0 5)))
            (check "chroma-resolve-tile-provenance detects :exact-rom with exact bank/addr/vram-addr"
                   (and (eq (getf p :status) :exact-rom)
                        (= (getf p :vram-bank) 0)
                        (= (getf p :tile-index) 5)
                        (= (getf p :vram-addr) (+ #x8000 (* 5 16)))
                        (= (length (getf p :matches)) 1)
                        (= (getf (first (getf p :matches)) :bank) 1)
                        (= (getf (first (getf p :matches)) :addr) #x4800)
                        (search "ROM $01:$4800" (getf p :summary)))))

          ;; 2. Multi ROM match: tile 6 in VRAM bank 1 matches 2 ROM locations
          (gbc:gbc-write-region m :rom #x1400 tile-multi)
          (gbc:gbc-write-region m :rom #x5400 tile-multi)
          (gbc:gbc-write-region m :vram (+ #x2000 (* 6 16)) tile-multi)
          (let ((p (chroma-resolve-tile-provenance m 1 6)))
            (check "chroma-resolve-tile-provenance detects :multi-rom across bank 0 & bank 1"
                   (and (eq (getf p :status) :multi-rom)
                        (= (getf p :vram-bank) 1)
                        (= (length (getf p :matches)) 2)
                        (search "+1" (getf p :summary)))))

          ;; 3. Compressed / generated tile: VRAM-only + mock GDMA writer PC + symbol lookup
          (gbc:gbc-write-region m :vram (* 12 16) tile-comp)
          (gbc:gbc-vram-prov-record-mock m 0 12
                                         :kind :gdma
                                         :pc #x4200
                                         :rom-bank 2
                                         :dma-src #xD000)
          (let ((p (chroma-resolve-tile-provenance m 0 12)))
            (check "chroma-resolve-tile-provenance detects :compressed with GDMA writer PC & resolved symbol"
                   (and (eq (getf p :status) :compressed)
                        (null (getf p :matches))
                        (getf p :writer-valid-p)
                        (eq (getf p :writer-kind) :gdma)
                        (= (getf p :writer-pc) #x4200)
                        (= (getf p :writer-bank) 2)
                        (= (getf p :dma-src) #xD000)
                        (string= (getf p :writer-symbol) "DecompressHeroTiles")
                        (search "DecompressHeroTiles" (getf p :summary)))))

          ;; 4. Unknown tile: VRAM-only with no writer recorded
          (gbc:gbc-write-region m :vram (* 20 16) tile-unk)
          (let ((p (chroma-resolve-tile-provenance m 0 20)))
            (check "chroma-resolve-tile-provenance returns :unknown when unmatched and no writer recorded"
                   (and (eq (getf p :status) :unknown)
                        (null (getf p :matches))
                        (null (getf p :writer-valid-p))))))
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; 3. Selection Provenance (Sprite 8x8 & 8x16, Tile, Palette, Symbol, Breakpoint)
;;; ---------------------------------------------------------------------------

(defun test-selection-provenance ()
  (let ((m (make-prov-mock-machine))
        (pair-bytes (make-u8-pattern #x44 32)))
    (unwind-protect
        (progn
          ;; Put 32B 8x16 sprite tile pair at ROM #x2200 and VRAM bank 0 tiles #x10..#x11
          (gbc:gbc-write-region m :rom #x2200 pair-bytes)
          (gbc:gbc-write-region m :vram (* #x10 16) pair-bytes)
          ;; OAM sprite with height 16 & odd tile #x11 -> must mask to #x10 and tile-count 2!
          (let* ((sp16 (make-instance 'gbc:gbc-oam-sprite
                                      :index 3 :x 48 :y 64 :tile #x11 :flags #x02 :height 16))
                 (sp8  (make-instance 'gbc:gbc-oam-sprite
                                      :index 4 :x 64 :y 64 :tile #x10 :flags #x01 :height 8))
                 (vtile (make-instance 'gbc:gbc-vram-tile :bank 0 :index #x10 :address #x8100))
                 (pal   (make-instance 'gbc:gbc-palette :kind :obj :index 2
                                                        :colors-rgb555 #(#x0000 #x7FFF #x03E0 #x001F)))
                 (sym   (make-instance 'gbc:gbc-symbol :name "MainLoop" :bank 0 :address #x0180))
                 (bp    (make-instance 'gbc:gbc-breakpoint :id 7 :address #x0150 :bank 0 :symbol-name "Start"))
                 (p-sp16 (chroma-resolve-selection-provenance m sp16))
                 (p-sp8  (chroma-resolve-selection-provenance m sp8))
                 (p-tile (chroma-resolve-selection-provenance m vtile))
                 (p-pal  (chroma-resolve-selection-provenance m pal))
                 (p-sym  (chroma-resolve-selection-provenance m sym))
                 (p-bp   (chroma-resolve-selection-provenance m bp))
                 (p-nil  (chroma-resolve-selection-provenance m :not-an-object)))
            (check "chroma-resolve-selection-provenance dispatches 8x16/8x8 sprite, tile, palette, symbol & breakpoint"
                   (and (eq (getf p-sp16 :status) :exact-rom)
                        (= (getf p-sp16 :tile-index) #x10)
                        (= (getf p-sp16 :tile-count) 2)
                        (= (length (getf p-sp16 :tile-bytes)) 32)
                        (eq (getf p-sp8 :status) :exact-rom)
                        (= (getf p-sp8 :tile-count) 1)
                        (eq (getf p-tile :status) :exact-rom)
                        (= (getf p-tile :tile-index) #x10)
                        (eq (getf p-pal :status) :palette)
                        (eq (getf p-pal :kind) :obj)
                        (= (getf p-pal :index) 2)
                        (search "PAL OBJ #2" (getf p-pal :summary))
                        (eq (getf p-sym :status) :symbol)
                        (string= (getf p-sym :name) "MainLoop")
                        (= (getf p-sym :address) #x0180)
                        (eq (getf p-bp :status) :breakpoint)
                        (= (getf p-bp :id) 7)
                        (= (getf p-bp :address) #x0150)
                        (null p-nil)))))
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; 4. ASCII 2bpp Tile Decoder (16B 8x8, 32B 8x16, 64B 16x16)
;;; ---------------------------------------------------------------------------

(defun test-format-tile-ascii ()
  (let* ((rows-a '("33333333"
                   ".111111."
                   "..2222.."
                   "...33..."
                   "...33..."
                   "..2222.."
                   ".111111."
                   "........"))
         (b16 (encode-tile-2bpp rows-a))
         (b32 (make-array 32 :element-type '(unsigned-byte 8)))
         (b64 (make-array 64 :element-type '(unsigned-byte 8))))
    (replace b32 b16 :start1 0)
    (replace b32 b16 :start1 16)
    (dotimes (i 4)
      (replace b64 b16 :start1 (* i 16)))
    (let ((a8x8   (chroma-format-tile-ascii b16))
          (a8x16  (chroma-format-tile-ascii b32))
          (a16x16 (chroma-format-tile-ascii b64)))
      (check "chroma-format-tile-ascii decodes 16B (8x8), 32B (8x16), and 64B (16x16) using '.123'"
             (and (equal a8x8 rows-a)
                  (= (length a8x16) 16)
                  (every (lambda (r) (= (length r) 8)) a8x16)
                  (string= (first a8x16) "33333333")
                  (string= (nth 8 a8x16) "33333333")
                  (= (length a16x16) 16)
                  (every (lambda (r) (= (length r) 16)) a16x16)
                  (string= (first a16x16) "3333333333333333")
                  (string= (nth 7 a16x16) "................"))))))

;;; ---------------------------------------------------------------------------
;;; 5. Edit-Intent Packet Builder (Exact ROM & Compressed Loader) & Clipboard
;;; ---------------------------------------------------------------------------

(defun test-edit-intent-and-clipboard ()
  (let* ((m (make-prov-mock-machine))
         (orig-rows '("........" ".111111." ".122221." ".123321."
                      ".123321." ".122221." ".111111." "........"))
         (edit-rows '("33333333" "31111113" "31222213" "31233213"
                      "31233213" "31222213" "31111113" "33333333"))
         (orig16 (encode-tile-2bpp orig-rows))
         (edit16 (encode-tile-2bpp edit-rows))
         (pal #(#x0000 #x7FFF #x03E0 #x001F)))
    (unwind-protect
        (progn
          (setf (gbc:gbc-symbol-table m)
                (gbc:make-symbol-table
                 (list (make-instance 'gbc:gbc-symbol
                                      :name "LoadCompressedGfx"
                                      :bank 1
                                      :address #x4200
                                      :kind :code))))

          ;; Case A: Exact ROM match packet
          (gbc:gbc-write-region m :rom #x2600 orig16)
          (gbc:gbc-write-region m :vram (* 8 16) orig16)
          (let* ((vtile (make-instance 'gbc:gbc-vram-tile :bank 0 :index 8 :address #x8080))
                 (res (chroma-build-edit-intent-packet
                       m :object vtile :orig-bytes orig16 :edited-bytes edit16
                         :palette-rgb555 pal :notes "Sharpen hero outline"))
                 (pkt (getf res :packet))
                 (code (getf res :chroma-code))
                 (prompt (getf res :prompt)))
            (check "chroma-build-edit-intent-packet builds exact-ROM packet with deftile, patch & prompt"
                   (and (eq (getf pkt :status) :exact-rom)
                        (string= (getf pkt :rom-title) "PROVTEST")
                        (= (getf pkt :rom-crc32) #xDEADBEEF)
                        (equal (getf pkt :orig-ascii) orig-rows)
                        (equal (getf pkt :edited-ascii) edit-rows)
                        (search "(deftile" code)
                        (search "(chroma-apply-rom-patch" code)
                        (search "#x2600" code)
                        (search "PROVTEST" prompt)
                        (search "DEADBEEF" prompt)
                        (search "Sharpen hero outline" prompt))))

          ;; Case B: Compressed tile with writer PC & loader disassembly/guidance
          (let ((comp16 (make-u8-pattern #xB3 16)))
            (gbc:gbc-write-region m :vram (* 15 16) comp16)
            (gbc:gbc-vram-prov-record-mock m 0 15 :kind :cpu :pc #x4200 :rom-bank 1)
            (let* ((prov (chroma-resolve-tile-provenance m 0 15))
                   (res (chroma-build-edit-intent-packet
                         m :provenance prov :orig-bytes comp16 :edited-bytes edit16))
                   (pkt (getf res :packet))
                   (code (getf res :chroma-code))
                   (prompt (getf res :prompt)))
              (check "chroma-build-edit-intent-packet includes compressed loader note, symbol & disasm"
                     (and (eq (getf pkt :status) :compressed)
                          (listp (getf pkt :loader-disasm))
                          (plusp (length (getf pkt :loader-disasm)))
                          (search "COMPRESSED" code)
                          (search "LoadCompressedGfx" code)
                          (search "LoadCompressedGfx" prompt)
                          (search "$01:$4200" prompt)))))

          ;; Case C: Headless clipboard storage
          (let ((rc (chroma-copy-to-clipboard "CHROMA_PACKET_CLIP_TEST")))
            (check "chroma-copy-to-clipboard stores text cleanly and returns T or :STORED"
                   (and (member rc '(t :stored))
                        (string= generix.chroma::*%last-clipboard-text*
                                 "CHROMA_PACKET_CLIP_TEST")))))
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w7-provenance")
  (test-rom-byte-scanner)
  (test-tile-provenance-modes)
  (test-selection-provenance)
  (test-format-tile-ascii)
  (test-edit-intent-and-clipboard))
