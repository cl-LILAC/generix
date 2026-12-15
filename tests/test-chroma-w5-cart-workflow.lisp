;;;; Standalone test suite for Wave 5 Track 3:
;;;; Hardware Budget HUD, File-Watcher Auto-Hot-Reload & `.gbc` / `*.chroma.lisp` Exporters.
;;;;
;;;; Works both standalone and after integration wires generix.asd.
;;;; Run with:
;;;;   sbcl --noinform --non-interactive --load tests/test-chroma-w5-cart-workflow.lisp

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(let* ((root (make-pathname :name nil :type nil :version nil
                            :directory (butlast (pathname-directory *load-truename*))
                            :defaults *load-truename*)))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system "generix/chroma")
  (let ((sym (find-symbol "COMPUTE-CHROMA-HARDWARE-BUDGET" :generix.chroma)))
    (unless (and sym (fboundp sym))
      (load (merge-pathnames "apps/chroma/cart-workflow.lisp" root)))))

(defpackage #:generix.chroma-w5-cart-workflow-tests
  (:use #:cl #:generix.test-helpers #:generix.chroma)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:ui  #:generix.ui)
                    (#:cvs #:generix.canvas)
                    (#:th  #:generix.theme)))

(in-package #:generix.chroma-w5-cart-workflow-tests)

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun build-sample-cart-program (prog-name title)
  (let ((prog
          (with-chroma-program (p prog-name :title title :cgb-mode :cgb-only :mbc :mbc5)
            (defwram-var wCounter (1 :bank 0 :fixed-address #xC000))
            (defpalette 'HeroPal :bg 0 '(#x7FFF #x5AD6 #x294A #x0842))
            (deftile 'HeroTile
              '("..3333.."
                ".322223."
                "32111123"
                "32100123"
                "32100123"
                "32111123"
                ".322223."
                "..3333.."))
            (defproc Start (:bank :rom0)
              (asm
                (di)
                (ld :sp #xFFFE)
                (ld :a #x42)
                (ld (:@ wCounter) :a)
                (local-label .spin)
                (jr .spin)))
            (defdata Bank1Blob (:bank 1)
              (db #xDE #xAD #xBE #xEF #x12 #x34 #x56 #x78)))))
    (assemble-program prog)
    prog))

(defun bump-file-mtime (path &optional (delta-seconds 5))
  "Advance PATH's filesystem mtime deterministically without sleeping."
  (let* ((udate (file-write-date path))
         (unix-now (- udate 2208988800))
         (next (+ unix-now delta-seconds)))
    (sb-posix:utime (sb-ext:native-namestring (pathname path)) next next)
    next))

;;; ---------------------------------------------------------------------------
;;; 1. Hardware Budget Computation (ROM, VRAM Bank 0+1, OAM & Scanline Density)
;;; ---------------------------------------------------------------------------

(defun test-hardware-budget ()
  (let ((m (gbc:make-mock-gbc-machine))
        (prog (build-sample-cart-program "W5BudgetProg" "BUDGET")))
    ;; Clear VRAM and write 3 non-zero tiles: 2 in Bank 0, 1 in Bank 1, plus tilemap bytes (ignored!)
    (let ((zeros (make-array #x4000 :element-type '(unsigned-byte 8) :initial-element 0))
          (tile (make-array 16 :element-type '(unsigned-byte 8) :initial-element #xAA))
          (map-junk (make-array 32 :element-type '(unsigned-byte 8) :initial-element #xFF)))
      (gbc:gbc-write-region m :vram 0 zeros)
      (gbc:gbc-write-region m :vram 0 tile)        ; Bank 0 tile 0
      (gbc:gbc-write-region m :vram 32 tile)       ; Bank 0 tile 2
      (gbc:gbc-write-region m :vram #x2010 tile)   ; Bank 1 tile 1
      (gbc:gbc-write-region m :vram #x1800 map-junk)) ; Tilemap area (must NOT count as tile!)

    ;; Clear all 40 OAM entries, then place 8 sprites on scanline Y=48 (OAM Y=64)
    ;; plus 1 sprite at Y=56 (OAM Y=72) — non-overlapping in 8x8, overlapping in 8x16!
    (dotimes (i 160)
      (gbc:gbc-write-u8 m (+ #xFE00 i) 0))
    (dotimes (i 8)
      (let ((base (+ #xFE00 (* i 4))))
        (gbc:gbc-write-u8 m (+ base 0) 64)             ; screen Y = 48 (covers 48..55 in 8x8, 48..63 in 8x16)
        (gbc:gbc-write-u8 m (+ base 1) (+ 16 (* i 8))) ; screen X = 8, 16, ..., 64
        (gbc:gbc-write-u8 m (+ base 2) 1)
        (gbc:gbc-write-u8 m (+ base 3) 0)))
    ;; 9th sprite at screen Y = 56 (OAM Y = 72)
    (let ((base (+ #xFE00 (* 8 4))))
      (gbc:gbc-write-u8 m (+ base 0) 72)
      (gbc:gbc-write-u8 m (+ base 1) 80)
      (gbc:gbc-write-u8 m (+ base 2) 1)
      (gbc:gbc-write-u8 m (+ base 3) 0))

    ;; 8x8 mode (LCDC bit 2 = 0)
    (setf (gbc:cpu-lcdc (gbc::%mock-cpu m)) #x93
          (gbc:cpu-frame-usage (gbc::%mock-cpu m)) 0.42d0)
    (let ((b8 (compute-chroma-hardware-budget m :program prog)))
      (run-check "compute-chroma-hardware-budget counts VRAM Bank 0+1 tiles, ROM, CPU%, and exact 8-sprite scanline in 8x8 mode"
        (and (> (getf b8 :rom-used) 0)
             (= (getf b8 :rom-cap) 32768)
             (> (getf b8 :rom-pct) 0.0d0)
             (= (getf b8 :vram-used) 3)
             (= (getf b8 :vram-cap) 768)
             (= (getf b8 :oam-visible) 9)
             (= (getf b8 :oam-cap) 40)
             (= (getf b8 :max-scanline-sprites) 8)
             (= (getf b8 :scanline-cap) 10)
             (< (abs (- (getf b8 :cpu-pct) 42.0d0)) 0.01d0))))

    ;; 8x16 mode (LCDC bit 2 = 1): all 9 sprites now overlap scanlines 56..63!
    (setf (gbc:cpu-lcdc (gbc::%mock-cpu m)) #x97)
    (let ((b16 (compute-chroma-hardware-budget m :program prog)))
      (run-check "compute-chroma-hardware-budget respects LCDC bit 2 (8x16 sprites -> 9 overlapping on one scanline)"
        (and (= (getf b16 :oam-visible) 9)
             (= (getf b16 :max-scanline-sprites) 9))))))

;;; ---------------------------------------------------------------------------
;;; 2. Motif `ui-chroma-budget-strip` Render & 0-B Idle Gate
;;; ---------------------------------------------------------------------------

(defun test-ui-budget-strip ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (prog (build-sample-cart-program "W5StripProg" "STRIP"))
         (strip (make-instance 'ui-chroma-budget-strip :machine m :program prog))
         (root (make-instance 'ui:ui-root :children (list strip)))
         (canvas (cvs:make-rgba-canvas 360 40))
         (theme (th:active-theme)))
    (unwind-protect
         (progn
           (ui:ui-layout root 0 0 360 40)
           (ui:ui-render root canvas theme root)
           (let* ((n (* 360 40 4))
                  (octs (make-array n :element-type '(unsigned-byte 8)))
                  (sap (cvs:canvas-sap canvas)))
             (dotimes (i n) (setf (aref octs i) (sb-sys:sap-ref-8 sap i)))
             (run-check "ui-chroma-budget-strip lays out and renders color-coded ROM/VRAM/OAM/CPU bars"
               (and (>= (ui:ui-w strip) 240)
                    (>= (ui:ui-h strip) 32)
                    (> (distinct-octet-count octs) 3))))

           ;; Warm then verify 0-B idle allocation for cache check & repeated idle render
           (loop repeat 8 do
             (generix.chroma::%budget-strip-ensure-cache strip)
             (ui:ui-render strip canvas theme root))
           (sb-ext:gc :full t)
           (let ((c0 (sb-ext:get-bytes-consed)))
             (loop repeat 1024 do
               (generix.chroma::%budget-strip-ensure-cache strip))
             (let ((cache-bytes (- (sb-ext:get-bytes-consed) c0))
                   (r0 (sb-ext:get-bytes-consed)))
               (loop repeat 64 do
                 (ui:ui-render strip canvas theme root))
               (let ((render-bytes (- (sb-ext:get-bytes-consed) r0)))
                 (run-check "ui-chroma-budget-strip allocates 0 B on idle cache checks & idle renders"
                   (and (zerop cache-bytes)
                        (zerop render-bytes)))))))
      (cvs:destroy-rgba-canvas canvas))))

;;; ---------------------------------------------------------------------------
;;; 3. File-Watcher Auto-Hot-Reload (`.gbc` & `.lisp` + 0-B Disabled Gate)
;;; ---------------------------------------------------------------------------

(defun test-file-watcher ()
  (with-temp-dir (dir "chroma-watch-test-")
    (let* ((m (gbc:make-mock-gbc-machine))
           (prog1 (build-sample-cart-program "W5Watch1" "WATCHONE"))
           (prog2 (build-sample-cart-program "W5Watch2" "WATCHTWO"))
           (rom-path (merge-pathnames "watch_game.gbc" dir))
           (lisp-path (merge-pathnames "palette_patch.lisp" dir))
           (w (make-gbc-file-watcher :enabled-p nil :poll-interval-ms 0)))
      ;; Write initial ROM & load into mock machine
      (write-rom-files prog1 rom-path)
      (gbc:gbc-load-rom m rom-path)
      (gbc:gbc-write-u8 m #xC010 #x77)
      ;; Write initial .lisp patch file
      (with-open-file (out lisp-path :direction :output :if-exists :supersede)
        (write-string "(defpalette 'LivePal :bg 0 '(#x7FFF #x001F #x03E0 #x7C00))" out))

      (watcher-watch-path w rom-path)
      (watcher-watch-path w lisp-path)

      ;; Disabled gate: 0 B allocation across 4,096 polls and returns NIL
      (loop repeat 32 do (watcher-poll w m))
      (sb-ext:gc :full t)
      (let ((b0 (sb-ext:get-bytes-consed))
            (any-hit nil))
        (loop repeat 4096 do
          (when (watcher-poll w m) (setf any-hit t)))
        (let ((delta (- (sb-ext:get-bytes-consed) b0)))
          (run-check "gbc-file-watcher returns NIL with 0 B allocation across 4,096 polls when disabled"
            (and (not (watcher-enabled-p w))
                 (not any-hit)
                 (zerop delta)))))

      ;; Enable watcher: first poll without mtime change returns NIL
      (setf (watcher-enabled-p w) t)
      (run-check "gbc-file-watcher returns NIL when watched files have not changed"
        (and (watcher-enabled-p w)
             (null (watcher-poll w m))))

      ;; Overwrite .gbc with prog2 + bump mtime -> reloads ROM & preserves :preserve-slot WRAM!
      (write-rom-files prog2 rom-path)
      (bump-file-mtime rom-path 5)
      (let ((res-rom (watcher-poll w m :preserve-slot "watch_keep")))
        (run-check "gbc-file-watcher detects .gbc mtime advance, reloads ROM, and preserves :preserve-slot"
          (and res-rom
               (eq (getf res-rom :kind) :rom)
               (getf res-rom :ok)
               (= (gbc:gbc-read-u8 m #xC010) #x77)
               (null (watcher-poll w m)))))

      ;; Modify .lisp palette form + bump mtime -> live hot-patches BGP0 with zero reset!
      (with-open-file (out lisp-path :direction :output :if-exists :supersede)
        (write-string "(defpalette 'LivePal :bg 0 '(#x001F #x03E0 #x7C00 #x7FFF))" out))
      (bump-file-mtime lisp-path 10)
      (let ((res-lisp (watcher-poll w m)))
        (multiple-value-bind (bgs objs) (gbc:gbc-palettes m)
          (declare (ignore objs))
          (let ((bg0 (gbc:palette-colors-rgb555 (first bgs))))
            (run-check "gbc-file-watcher detects .lisp mtime advance and hot-patches via chroma-workbench-eval-and-patch"
              (and res-lisp
                   (eq (getf res-lisp :kind) :chroma-lisp)
                   (getf res-lisp :ok)
                   (= (aref bg0 0) #x001F)
                   (= (aref bg0 1) #x03E0)
                   (= (aref bg0 2) #x7C00)
                   (= (aref bg0 3) #x7FFF))))))

      ;; Unwatch all -> returns NIL immediately
      (watcher-unwatch-all w)
      (bump-file-mtime rom-path 15)
      (run-check "watcher-unwatch-all stops watching all paths cleanly"
        (null (watcher-poll w m))))))

;;; ---------------------------------------------------------------------------
;;; 4. Cart Exporters (`.gbc` + `.sym` & Single-File `*.chroma.lisp` Round-Trip)
;;; ---------------------------------------------------------------------------

(defun test-cart-exporters ()
  (with-temp-dir (dir "chroma-export-test-")
    (let* ((prog (build-sample-cart-program "W5ExportCart" "EXPORTCART"))
           (orig-rom (copy-seq (program-rom-octets prog)))
           (gbc-out (merge-pathnames "my_game.gbc" dir))
           (cart-out (merge-pathnames "my_game.chroma.lisp" dir)))
      ;; 1. Primary hardware artifact: .gbc + adjacent .sym
      (let ((art (export-chroma-rom-artifact prog gbc-out)))
        (run-check "export-chroma-rom-artifact writes valid .gbc + .sym with exact size, banks, and CRC32"
          (and (probe-file (getf art :gbc-path))
               (probe-file (getf art :sym-path))
               (= (getf art :rom-bytes) (length orig-rom))
               (= (getf art :banks) 2)
               (integerp (getf art :crc32))
               (plusp (getf art :crc32))
               (= (with-open-file (in (getf art :gbc-path) :element-type '(unsigned-byte 8))
                    (file-length in))
                  (length orig-rom))
               (not (null (gbc:resolve-symbol-by-name
                           (gbc:load-symbol-file (getf art :sym-path))
                           "Start"))))))

      ;; 2. Transparent single-file *.chroma.lisp cart + bit-for-bit round-trip re-assembly!
      (multiple-value-bind (path src)
          (export-chroma-single-file-cart prog cart-out)
        (load path)
        (let* ((rebuilt-fn (find-chroma-program "W5EXPORTCART"))
               (rebuilt (and rebuilt-fn (funcall rebuilt-fn)))
               (rebuilt-rom (and rebuilt (program-rom-octets rebuilt))))
          (run-check "export-chroma-single-file-cart writes readable *.chroma.lisp that round-trips bit-for-bit EQUALP"
            (and (probe-file path)
                 (stringp src)
                 (not (null (search "(defchroma-program" src)))
                 (not (null (search "(defpalette" src)))
                 (not (null (search "(deftile" src)))
                 rebuilt
                 rebuilt-rom
                 (equalp rebuilt-rom orig-rom))))))))

;;; ---------------------------------------------------------------------------
;;; 5. Unified CHROMA Always-Split IDE Deck Smoke (Budget + LAB/MAKE + Export + Watch)
;;; ---------------------------------------------------------------------------

(defun test-unified-chroma-ide-deck ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (app (make-instance 'gbc:gbc-studio-app :machine m))
         (root (generix.ui:ui-app-root app))
         (canvas (generix.canvas:make-rgba-canvas 1280 800))
         (theme (generix.theme:active-theme)))
    (unwind-protect
         (progn
           (generix.ui:ui-layout root 0 0 1280 800)
           (generix.ui:ui-render root canvas theme root)
           (gbc:gbc-studio-select-deck app :make)
           (let ((mtabs (gbc::%studio-widget app :maker-tabs)))
             (dotimes (i 6)
               (setf (generix.ui:ui-selected-index mtabs) i)
               (generix.ui:ui-layout root 0 0 1280 800)
               (generix.ui:ui-render root canvas theme root)))
           (gbc:gbc-studio-select-deck app :hack)
           (let ((htabs (gbc::%studio-widget app :hack-tabs)))
             (dotimes (i 4)
               (setf (generix.ui:ui-selected-index htabs) i)
               (generix.ui:ui-layout root 0 0 1280 800)
               (generix.ui:ui-render root canvas theme root)))
           (gbc:gbc-studio-send-to-code app "(defpalette 'TestPal :bg 0 '(#x7FFF #x5AD6 #x294A #x0000))"
                                        :name "*hack-test*")
           (gbc:gbc-studio-select-deck app :lab)
           (chroma-compile-and-load 'chroma-quest :machine m)
           (gbc::%studio-export-cart app)
           (let ((w-on (gbc::%studio-toggle-watch app))
                 (w-off (gbc::%studio-toggle-watch app)))
             (run-check "Unified CHROMA Always-Split IDE Deck embeds Budget Strip, 6 MAKE tabs, 4 HACK tabs, Export, and Watch"
               (and (typep (gbc::%studio-widget app :budget-strip) 'ui-chroma-budget-strip)
                    (typep (gbc::%studio-widget app :make-spr-view) 'ui-chroma-metasprite-editor)
                    (typep (gbc::%studio-widget app :make-pal-view) 'ui-chroma-palette-editor)
                    (typep (gbc::%studio-widget app :make-map-view) 'ui-chroma-layout-editor)
                    (typep (gbc::%studio-widget app :make-sfx-view) 'ui-chroma-sfx-lab)
                    (typep (gbc::%studio-widget app :make-uge-view) 'ui-chroma-uge-deck)
                    (typep (gbc::%studio-widget app :make-data-view) 'ui-chroma-data-inspector)
                    (typep (gbc::%studio-widget app :hack-code-view) 'ui-chroma-code-editor)
                    (typep (gbc::%studio-widget app :hack-lift-view) 'ui-chroma-hack-lifter)
                    (typep (gbc::%studio-widget app :hack-patch-view) 'ui-chroma-rom-patcher)
                    (typep (gbc::%studio-widget app :hack-diff-view) 'ui-chroma-lockstep-view)
                    (probe-file "build/chroma-quest.gbc")
                    (probe-file "build/chroma-quest.chroma.lisp")
                    w-on
                    (not w-off)))))
      (generix.canvas:destroy-rgba-canvas canvas)
      (setf gbc:*gbc-studios* (delete app gbc:*gbc-studios*))
      (when (eq gbc:*active-gbc-studio* app)
        (setf gbc:*active-gbc-studio* (first gbc:*gbc-studios*)))
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; Entry Point
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w5-cart-workflow")
  (test-hardware-budget)
  (test-ui-budget-strip)
  (test-file-watcher)
  (test-cart-exporters)
  (test-unified-chroma-ide-deck))
