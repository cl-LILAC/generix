;;;; Standalone test suite for Generix GBC Studio Track 1:
;;;; SameBoy C11 shim (build/libgenerix_gbc.so) + SAMEBOY-MACHINE Lisp backend.
;;;;
;;;; Run standalone via:
;;;;   sbcl --noinform --non-interactive --load tests/test-gbc-shim.lisp
;;;;
;;;; Skips cleanly when build/libgenerix_gbc.so has not been built yet.

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix/core)
(if (asdf:find-system :generix/gbc-studio nil)
    (asdf:load-system :generix/gbc-studio)
    (progn
      (load (truename "apps/gbc-studio/package.lisp"))
      (load (truename "apps/gbc-studio/protocol.lisp"))
      (load (truename "apps/gbc-studio/sameboy-backend.lisp"))))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.gbc-shim-tests
  (:use #:cl #:generix.gbc-studio #:generix.canvas #:generix.test-helpers))
(in-package #:generix.gbc-shim-tests)

(defun %find-or-build-test-rom (tmp-dir)
  "Return namestring of test_rom.gbc, assembling from tests/gbc-fixtures/test_rom.asm
into TMP-DIR if no prebuilt fixture exists."
  (or (let ((p (probe-file "build/test_rom.gbc")))
        (and p (namestring p)))
      (let ((p (probe-file "tests/gbc-fixtures/test_rom.gbc")))
        (and p (namestring p)))
      (let ((asm (probe-file "tests/gbc-fixtures/test_rom.asm")))
        (when asm
          (let* ((obj (namestring (merge-pathnames "test_rom.o" tmp-dir)))
                 (sym (namestring (merge-pathnames "test_rom.sym" tmp-dir)))
                 (gbc (namestring (merge-pathnames "test_rom.gbc" tmp-dir))))
            (handler-case
                (progn
                  (uiop:run-program (list "rgbasm" "-o" obj (namestring asm))
                                    :ignore-error-status nil)
                  (uiop:run-program (list "rgblink" "-n" sym "-o" gbc obj)
                                    :ignore-error-status nil)
                  (uiop:run-program (list "rgbfix" "-v" "-p" "0xFF" "-C" gbc)
                                    :ignore-error-status nil)
                  (and (probe-file gbc) gbc))
              (error () nil)))))))

(defun %boot-until-active (m &key (max-frames 240))
  "Step frames until the CGB boot ROM finishes, MainLoop is running, and WRAM $C000
reliably increments across consecutive frames (SameBoy randomizes CGB WRAM at power-on)."
  (let ((prev nil)
        (streak 0))
    (loop repeat max-frames
          do (gbc-step-frame m)
             (let* ((cpu (gbc-snapshot-cpu m))
                    (cur (gbc-read-u8 m #xC000)))
               (if (and (cpu-cgb-mode-p cpu)
                        (logbitp 7 (cpu-lcdc cpu))
                        (>= (cpu-pc cpu) #x0040)
                        prev
                        (= cur (logand (1+ prev) #xFF)))
                   (incf streak)
                   (setf streak 0))
               (setf prev cur))
          when (>= streak 2)
            return t
          finally (return nil))))

(defun %canvas-pixel-u32 (canvas x y)
  (let ((sap (generix.canvas::canvas-sap canvas))
        (w (generix.canvas::canvas-width canvas)))
    (sb-sys:sap-ref-32 sap (* 4 (+ (* y w) x)))))

(with-checks ("gbc-shim")
  (run-check "sameboy-available-p returns cleanly without signaling"
    (or (sameboy-available-p) (not (sameboy-available-p))))

  (if (not (sameboy-available-p))
      (progn
        (run-check "libgenerix_gbc.so not built yet; skipping live SameBoy tests cleanly" t)
        (run-check "make-gbc-machine :auto falls back to mock-gbc-machine when shim absent"
          (let ((m (make-gbc-machine :backend :auto)))
            (unwind-protect (typep m 'mock-gbc-machine)
              (gbc-close m)))))
      (with-temp-dir (tmp "generix-gbc-shim-")
        (let ((rom-path (%find-or-build-test-rom tmp)))
          (if (not rom-path)
              (run-check "test_rom.gbc not built and rgbasm unavailable; skipping ROM checks" t)
              (let ((m (make-sameboy-machine :model :cgb-e)))
                (unwind-protect
                    (progn
                      (run-check "sameboy-machine opens cleanly with requested model"
                        (and (typep m 'sameboy-machine)
                             (gbc-open-p m)
                             (eq (gbc-model m) :cgb-e)))

                      (run-check "gbc-load-rom loads test_rom.gbc and reads header metadata"
                        (gbc-load-rom m rom-path)
                        (and (string= (gbc-rom-title m) "GXGBCTEST")
                             (plusp (gbc-rom-crc32 m))))

                      (run-check "ROM boots through boot ROM into main loop ($C000 > 0)"
                        (%boot-until-active m :max-frames 240))

                      (run-check "gbc-snapshot-cpu reports CGB mode, active LCD, cycles and frames"
                        (let ((cpu (gbc-snapshot-cpu m)))
                          (and (typep cpu 'gbc-cpu-state)
                               (cpu-cgb-mode-p cpu)
                               (logbitp 7 (cpu-lcdc cpu))
                               (plusp (cpu-frame-count cpu))
                               (plusp (cpu-total-cycles cpu))
                               (<= #x0040 (cpu-pc cpu) #x7FFF))))

                      (run-check "gbc-step-instruction advances cycles and returns :step"
                        (let* ((c0 (cpu-total-cycles (gbc-snapshot-cpu m)))
                               (ev (gbc-step-instruction m))
                               (c1 (cpu-total-cycles (gbc-snapshot-cpu m))))
                          (and (eq (stop-reason ev) :step)
                               (plusp (stop-cycles-run ev))
                               (> c1 c0))))

                      (run-check "gbc-step-scanline advances execution and returns :scanline"
                        (let ((ev (gbc-step-scanline m)))
                          (and (eq (stop-reason ev) :scanline)
                               (plusp (stop-cycles-run ev)))))

                      (run-check "gbc-step-frame and gbc-step-frames advance WRAM frame counter $C000"
                        ;; Align to VBlank boundary first so each frame executes exactly one MainLoop tick.
                        (gbc-step-frame m)
                        (let* ((f0 (gbc-read-u8 m #xC000))
                               (ev1 (gbc-step-frame m))
                               (f1 (gbc-read-u8 m #xC000))
                               (ev5 (gbc-step-frames m 5))
                               (f2 (gbc-read-u8 m #xC000)))
                          (and (eq (stop-reason ev1) :frame)
                               (eq (stop-reason ev5) :frame)
                               (= f1 (logand (1+ f0) #xFF))
                               (= f2 (logand (+ f0 6) #xFF)))))

                      (run-check "joypad D-pad input updates WRAM $C001/$C002/$C003 and moves OAM sprite 0"
                        (let ((x0 (gbc-read-u8 m #xC002))
                              (y0 (gbc-read-u8 m #xC003)))
                          (gbc-set-button m :right t)
                          (let ((mask-ok (= (gbc-key-mask m) +gbc-key-right+)))
                            (gbc-step-frames m 6)
                            (let ((joy-r (gbc-read-u8 m #xC001))
                                  (x1 (gbc-read-u8 m #xC002))
                                  (sp0 (find 0 (gbc-oam-entries m) :key #'sprite-index)))
                              (gbc-set-button m :right nil)
                              (gbc-set-button m :down t)
                              (gbc-step-frames m 6)
                              (let ((y1 (gbc-read-u8 m #xC003))
                                    (sp0-d (find 0 (gbc-oam-entries m) :key #'sprite-index)))
                                (setf (gbc-key-mask m) 0)
                                (and mask-ok
                                     (logtest joy-r +gbc-key-right+)
                                     (> x1 x0)
                                     sp0 (= (sprite-x sp0) x1)
                                     (> y1 y0)
                                     sp0-d (= (sprite-y sp0-d) y1)))))))

                      (run-check "VRAM, OAM (4 visible sprites), and CGB palettes read accurately"
                        (let ((vram0 (gbc-read-region m :vram 0 16))
                              (oam (gbc-oam-entries m)))
                          (multiple-value-bind (bg-pals obj-pals) (gbc-palettes m)
                            (and (= (gbc-region-size m :wram) #x8000)
                                 (= (gbc-region-size m :vram) #x4000)
                                 (= (gbc-region-size m :oam) 160)
                                 (= (aref vram0 0) #xAA)
                                 (= (aref vram0 2) #x55)
                                 (= (length oam) 4)
                                 (= (length bg-pals) 8)
                                 (= (length obj-pals) 8)
                                 (= (aref (palette-colors-rgb555 (first bg-pals)) 0) #x7FFF)
                                 (= (ldb (byte 8 24) (aref (palette-colors-bgra (first bg-pals)) 0)) #xFF)))))

                      (run-check "framebuffer, tileset, tilemap, and gbc-blit-screen produce non-blank pixels"
                        (let* ((fb (gbc-framebuffer-octets m))
                               (tileset (gbc-render-tileset m :palette-mode :bg :palette-index 0))
                               (tilemap (gbc-render-tilemap m :palette-mode :auto))
                               (canvas (make-rgba-canvas 360 320)))
                          (canvas-clear canvas 0)
                          (gbc-blit-screen m canvas 10 12 2)
                          (and (= (length fb) (* +gbc-screen-width+ +gbc-screen-height+ 4))
                               (> (distinct-octet-count fb) 4)
                               (= (length tileset) (* +gbc-tileset-width+ +gbc-tileset-height+ 4))
                               (> (distinct-octet-count tileset) 2)
                               (= (length tilemap) (* +gbc-tilemap-width+ +gbc-tilemap-height+ 4))
                               (> (distinct-octet-count tilemap) 2)
                               ;; Outside blitted rect stays 0; inside is opaque BGRA
                               (zerop (%canvas-pixel-u32 canvas 2 2))
                               (= (ldb (byte 8 24) (%canvas-pixel-u32 canvas 20 20)) #xFF))))

                      (run-check "non-blocking execution breakpoint triggers on VBlank vector $0040"
                        (let* ((bp (gbc-add-breakpoint m #x0040 :symbol-name "VBlankVector"))
                               (ev (gbc-run-until-break m :max-cycles 400000)))
                          (gbc-remove-breakpoint m (bp-id bp))
                          (let ((ev-after (gbc-step-frame m)))
                            (and (eq (stop-reason ev) :breakpoint)
                                 (= (stop-bp-id ev) (bp-id bp))
                                 (= (stop-addr ev) #x0040)
                                 (= (stop-pc ev) #x0040)
                                 (null (gbc-list-breakpoints m))
                                 (eq (stop-reason ev-after) :frame)))))

                      (run-check "non-blocking write and read watchpoints trigger on WRAM $C000"
                        (let* ((wp-w (gbc-add-watchpoint m #xC000 :length 1 :flags '(:write)))
                               (ev-w (gbc-step-frames m 2)))
                          (gbc-remove-watchpoint m (bp-id wp-w))
                          (let* ((wp-r (gbc-add-watchpoint m #xC000 :length 1 :flags '(:read)))
                                 (ev-r (gbc-step-frames m 2)))
                            (gbc-clear-watchpoints m)
                            (let ((ev-clear (gbc-step-frame m)))
                              (and (eq (stop-reason ev-w) :watchpoint-write)
                                   (= (stop-bp-id ev-w) (bp-id wp-w))
                                   (= (stop-addr ev-w) #xC000)
                                   (eq (stop-reason ev-r) :watchpoint-read)
                                   (= (stop-bp-id ev-r) (bp-id wp-r))
                                   (= (stop-addr ev-r) #xC000)
                                   (null (gbc-list-watchpoints m))
                                   (eq (stop-reason ev-clear) :frame))))))

                      (run-check "in-memory and file save-state round-trips restore WRAM exactly"
                        (let* ((c0 (gbc-read-u8 m #xC000))
                               (x0 (gbc-read-u8 m #xC002))
                               (slot (gbc-save-state m "slot-0"))
                               (state-file (namestring (merge-pathnames "snap.sbs" tmp))))
                          (gbc-save-state-file m state-file)
                          (gbc-set-button m :right t)
                          (gbc-step-frames m 10)
                          (gbc-set-button m :right nil)
                          (let ((moved-c (gbc-read-u8 m #xC000))
                                (moved-x (gbc-read-u8 m #xC002)))
                            (gbc-load-state m "slot-0")
                            (let ((restored-mem-c (gbc-read-u8 m #xC000))
                                  (restored-mem-x (gbc-read-u8 m #xC002)))
                              (gbc-step-frames m 7)
                              (gbc-load-state-file m state-file)
                              (let ((restored-file-c (gbc-read-u8 m #xC000))
                                    (restored-file-x (gbc-read-u8 m #xC002)))
                                (and (typep slot 'gbc-save-slot)
                                     (plusp (length (slot-bytes slot)))
                                     (/= moved-c c0)
                                     (/= moved-x x0)
                                     (= restored-mem-c c0)
                                     (= restored-mem-x x0)
                                     (= restored-file-c c0)
                                     (= restored-file-x x0)))))))

                      (run-check "SameBoy textual debugger command returns captured text without blocking"
                        (let ((out (gbc-exec-debugger-cmd m "registers")))
                          (and (stringp out)
                               (plusp (length out))
                               (or (search "AF" out :test #'char-equal)
                                   (search "PC" out :test #'char-equal)))))

                      (run-check "bulk gbc-read-bus-slice-into matches gbc-read-u8 across 256 bytes"
                        (let ((buf (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
                          (gbc-read-bus-slice-into m #xC000 buf 256)
                          (loop for i from 0 below 256
                                always (= (aref buf i) (gbc-read-u8 m (+ #xC000 i))))))

                      (run-check "48 kHz APU audio ring buffer captures stereo PCM frames, mute toggles, and APU levels read"
                        (let ((lvls (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
                          (gbc-clear-audio m)
                          (let ((before (gbc-audio-available-frames m)))
                            (gbc-step-frames m 2)
                            (let ((after (gbc-audio-available-frames m)))
                              (gbc-apu-levels-into m lvls)
                              (setf (gbc-audio-muted-p m) t)
                              (let ((muted-p (gbc-audio-muted-p m)))
                                (setf (gbc-audio-muted-p m) nil)
                                (and (zerop before)
                                     (>= after 1200)
                                     muted-p
                                     (not (gbc-audio-muted-p m))
                                     (= (length lvls) 4)))))))

                      (run-check "SameBoy VRAM write-provenance tracker records live CPU tile writes and resets cleanly"
                        (progn
                          (gbc-vram-prov-start m)
                          (gbc-vram-prov-reset m)
                          (let ((active (gbc-vram-prov-active-p m))
                                (empty (gbc-vram-prov-entry m 0 1)))
                            ;; Reset machine with provenance active so test ROM re-initializes VRAM tiles after boot
                            (gbc-reset m)
                            (let* ((booted (%boot-until-active m))
                                   (found (loop for tid from 0 below 384
                                                for ent = (gbc-vram-prov-entry m 0 tid)
                                                when (getf ent :valid-p) return ent))
                                   (stopped (progn (gbc-vram-prov-stop m)
                                                   (not (gbc-vram-prov-active-p m)))))
                              (gbc-vram-prov-reset m)
                              (and active
                                   booted
                                   (not (getf empty :valid-p))
                                   stopped
                                   found
                                   (getf found :valid-p)
                                   (member (getf found :kind) '(:cpu :gdma :hdma))
                                   (>= (getf found :pc) #x0100)))))))

                  (gbc-close m))

                (run-check "gbc-close releases instance cleanly and is idempotent"
                  (gbc-close m)
                  (not (gbc-open-p m)))))))))
