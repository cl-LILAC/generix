;;;; Standalone test suite for CHROMA Wave 4 Track 2:
;;;; Full Live Hot-Patch for Tile/Room Visual Editors & Workbench Eval-and-Patch Bridge.
;;;;
;;;;   HOME=/tmp/generix-test-chroma-wave4-hotpatch sbcl --noinform --non-interactive --load tests/test-chroma-wave4-hotpatch.lisp
;;;;
;;;; Verifies:
;;;;   1. CHROMA-HOT-PATCH-TILE on VRAM bank 0 & bank 1 (16-byte vector & ASCII rows) with zero reset
;;;;   2. CHROMA-HOT-PATCH-TILEMAP on $9800 & $9C00 + optional bank-1 CGB attributes (preserving off-screen cols)
;;;;   3. Pointer painting in UI-CHROMA-TILE-EDITOR & UI-CHROMA-ROOM-EDITOR propagating live to VRAM
;;;;      (and respecting :LIVE-PATCH-P nil)
;;;;   4. CHROMA-WORKBENCH-EVAL-AND-PATCH across DEFPALETTE, DEFTILE, DEFSCENE, DEFPROC (in-place + fallback),
;;;;      and DEFCHROMA-PROGRAM
;;;;   5. Live SAMEBOY-MACHINE verification (when libsameboy is available) with zero frame reset
;;;;   6. 0-B idle allocation gate on CHROMA-VISUAL-STUDIO-APP

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-wave4-hotpatch")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state")
                                 ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w4-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w4-test-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w4-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w4-test-root*))
(asdf:load-system :generix/chroma)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

;; Standalone fallback if running before Wave 4 files are rebuilt in ASDF cache.
(unless (fboundp 'generix.chroma:chroma-workbench-eval-and-patch)
  (load (merge-pathnames "apps/chroma/visual-editors.lisp" cl-user::*chroma-w4-test-root*)))

(defpackage #:generix.chroma-wave4-hotpatch-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:ui #:generix.ui)
                    (#:cvs #:generix.canvas)
                    (#:th #:generix.theme)))
(in-package #:generix.chroma-wave4-hotpatch-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun make-test-mock-machine ()
  (let ((m (gbc:make-mock-gbc-machine)))
    (chroma-compile-and-load 'chroma-demo :machine m)
    (gbc:gbc-step-frames m 5)
    m))

(defun make-u8-seq (len fn)
  (let ((arr (make-array len :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (i len arr)
      (setf (aref arr i) (logand (funcall fn i) #xFF)))))

(defun find-sym-ci (prog name)
  (let ((syms (program-symbols prog)))
    (or (gethash name syms)
        (loop for k being the hash-keys of syms using (hash-value v)
              when (string-equal k name) return v))))

;;; ---------------------------------------------------------------------------
;;; 1. CHROMA-HOT-PATCH-TILE (VRAM Bank 0 & Bank 1, Zero Reset)
;;; ---------------------------------------------------------------------------

(defun test-vram-tile-hot-patch ()
  (let* ((m (make-test-mock-machine))
         (fc0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
         (tile-b0 (make-u8-seq 16 (lambda (i) (+ #x10 (* i 7)))))
         (ascii-rows '("3......3"
                       ".2....2."
                       "..1..1.."
                       "...33..."
                       "...33..."
                       "..1..1.."
                       ".2....2."
                       "3......3"))
         (expected-b1 (encode-tile-2bpp ascii-rows)))
    ;; Seed bank 0 at index 12 to prove bank 1 write does not clobber bank 0
    (gbc:gbc-write-region m :vram (* 12 16) (make-u8-seq 16 (constantly #x5A)))
    (let* ((ret0 (chroma-hot-patch-tile m 5 tile-b0 :vram-bank 0))
           (got0 (gbc:gbc-read-region m :vram (* 5 16) 16))
           (ret1 (chroma-hot-patch-tile m 12 ascii-rows :vram-bank 1))
           (got1 (gbc:gbc-read-region m :vram (+ #x2000 (* 12 16)) 16))
           (got0-at-12 (gbc:gbc-read-region m :vram (* 12 16) 16))
           (fc1 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
      (check "chroma-hot-patch-tile patches VRAM bank 0 (bytes) and bank 1 (ASCII) with zero reset"
             (and (= fc0 fc1)
                  (equalp ret0 tile-b0)
                  (equalp got0 tile-b0)
                  (equalp ret1 expected-b1)
                  (equalp got1 expected-b1)
                  (every (lambda (b) (= b #x5A)) got0-at-12))))))

;;; ---------------------------------------------------------------------------
;;; 2. CHROMA-HOT-PATCH-TILEMAP ($9800 & $9C00 + Bank-1 CGB Attributes)
;;; ---------------------------------------------------------------------------

(defun test-vram-tilemap-hot-patch ()
  (let* ((m (make-test-mock-machine))
         (fc0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
         (tiles-a (make-u8-seq 360 (lambda (i) (mod (+ i 3) 64))))
         (attrs-a (make-u8-seq 360 (lambda (i) (logand i 7))))
         (tiles-b (make-u8-seq 360 (lambda (i) (mod (+ (* i 5) 11) 64))))
         (sentinel (make-u8-seq 12 (constantly #xA5))))
    ;; Mark off-screen columns 20..31 on rows 0 and 17 at both $9800 and $9C00
    (gbc:gbc-write-region m :vram (+ #x1800 20) sentinel)
    (gbc:gbc-write-region m :vram (+ #x1800 (* 17 32) 20) sentinel)
    (gbc:gbc-write-region m :vram (+ #x1C00 20) sentinel)
    (gbc:gbc-write-region m :vram (+ #x1C00 (* 17 32) 20) sentinel)
    (let* ((w-a (chroma-hot-patch-tilemap m tiles-a
                                          :map-base #x9800
                                          :vram-bank 0
                                          :attrs-20x18 attrs-a))
           (w-b (chroma-hot-patch-tilemap m tiles-b
                                          :map-base #x9C00
                                          :vram-bank 0))
           (fc1 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
      (flet ((vram-byte (off) (aref (gbc:gbc-read-region m :vram off 1) 0)))
        (check "chroma-hot-patch-tilemap writes 20x18 strided $9800 + bank-1 attrs and $9C00 with zero reset"
               (and (= fc0 fc1)
                    (= w-a 720)
                    (= w-b 360)
                    ;; Check $9800 bank 0 tiles
                    (= (vram-byte (+ #x1800 (* 0 32) 0))   (aref tiles-a (+ (* 0 20) 0)))
                    (= (vram-byte (+ #x1800 (* 5 32) 12))  (aref tiles-a (+ (* 5 20) 12)))
                    (= (vram-byte (+ #x1800 (* 17 32) 19)) (aref tiles-a (+ (* 17 20) 19)))
                    ;; Check $9800 bank 1 attributes
                    (= (vram-byte (+ #x3800 (* 0 32) 0))   (aref attrs-a (+ (* 0 20) 0)))
                    (= (vram-byte (+ #x3800 (* 5 32) 12))  (aref attrs-a (+ (* 5 20) 12)))
                    (= (vram-byte (+ #x3800 (* 17 32) 19)) (aref attrs-a (+ (* 17 20) 19)))
                    ;; Check $9C00 bank 0 tiles
                    (= (vram-byte (+ #x1C00 (* 0 32) 0))   (aref tiles-b (+ (* 0 20) 0)))
                    (= (vram-byte (+ #x1C00 (* 9 32) 14))  (aref tiles-b (+ (* 9 20) 14)))
                    (= (vram-byte (+ #x1C00 (* 17 32) 19)) (aref tiles-b (+ (* 17 20) 19)))
                    ;; Off-screen columns 20..31 untouched
                    (every (lambda (b) (= b #xA5)) (gbc:gbc-read-region m :vram (+ #x1800 20) 12))
                    (every (lambda (b) (= b #xA5)) (gbc:gbc-read-region m :vram (+ #x1800 (* 17 32) 20) 12))
                    (every (lambda (b) (= b #xA5)) (gbc:gbc-read-region m :vram (+ #x1C00 20) 12))
                    (every (lambda (b) (= b #xA5)) (gbc:gbc-read-region m :vram (+ #x1C00 (* 17 32) 20) 12))))))))

;;; ---------------------------------------------------------------------------
;;; 3. Pointer Painting Live Propagation in UI-CHROMA-TILE-EDITOR & ROOM-EDITOR
;;; ---------------------------------------------------------------------------

(defun test-visual-editor-live-hot-patch ()
  (let* ((m (make-test-mock-machine))
         (app (make-instance 'chroma-visual-studio-app :machine m))
         (root (ui:ui-app-root app))
         (tabs (generix.chroma::visual-studio-tab-view app))
         (tile-ed (generix.chroma::visual-studio-tile-editor app))
         (room-ed (generix.chroma::visual-studio-room-editor app))
         (fc0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
    ;; Render all 3 tabs to verify layout & drawing with Wave 4 toolbar controls
    (let ((canvas (cvs:make-rgba-canvas 640 420)))
      (unwind-protect
           (let ((theme (th:active-theme)))
             (dotimes (ti 3)
               (setf (ui:ui-selected-index tabs) ti)
               (ui:ui-layout root 0 0 640 420)
               (ui:ui-render root canvas theme root)))
        (cvs:destroy-rgba-canvas canvas)))

    ;; Tile editor: defaults to live-patch-p = t, paints directly into VRAM bank 1 tile #7
    (setf (ui:ui-selected-index tabs) 1)
    (ui:ui-layout root 0 0 640 420)
    (let ((default-live (generix.chroma::tile-editor-live-patch-p tile-ed)))
      (setf (generix.chroma::tile-editor-tile-index tile-ed) 7
            (generix.chroma::tile-editor-vram-bank tile-ed) 1
            (generix.chroma::tile-editor-active-color tile-ed) 3)
      (multiple-value-bind (gx gy cell) (generix.chroma::%tile-grid-metrics tile-ed)
        ;; Paint pixel (0,0) = color 3 and (7,7) = color 3
        (ui:ui-handle-pointer tile-ed :press
                              (+ (ui:ui-x tile-ed) gx 2)
                              (+ (ui:ui-y tile-ed) gy 2)
                              272 0)
        (ui:ui-handle-pointer tile-ed :press
                              (+ (ui:ui-x tile-ed) gx (* 7 cell) 2)
                              (+ (ui:ui-y tile-ed) gy (* 7 cell) 2)
                              272 0))
      (let* ((expected (generix.chroma::%tile-editor-encode-2bpp tile-ed))
             (live-b1 (gbc:gbc-read-region m :vram (+ #x2000 (* 7 16)) 16)))
        ;; Now disable live-patch-p, paint pixel (1,0), verify VRAM does NOT change
        (setf (generix.chroma::tile-editor-live-patch-p tile-ed) nil)
        (multiple-value-bind (gx gy cell) (generix.chroma::%tile-grid-metrics tile-ed)
          (ui:ui-handle-pointer tile-ed :press
                                (+ (ui:ui-x tile-ed) gx (* 1 cell) 2)
                                (+ (ui:ui-y tile-ed) gy 2)
                                272 0))
        (let ((after-off (gbc:gbc-read-region m :vram (+ #x2000 (* 7 16)) 16))
              (fc1 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
          (setf (generix.chroma::tile-editor-live-patch-p tile-ed) t)
          (check "ui-chroma-tile-editor pointer painting live-patches VRAM bank 1 and respects live-patch-p"
                 (and default-live
                      (= fc0 fc1)
                      (= (aref expected 0) #x80)
                      (= (aref expected 1) #x80)
                      (= (aref expected 14) #x01)
                      (= (aref expected 15) #x01)
                      (equalp live-b1 expected)
                      (= (generix.chroma::%tile-editor-get-pixel tile-ed 1 0) 3)
                      (equalp after-off live-b1))))))

    ;; Room editor: defaults to live-patch-p = t, map-base = #x9800, paints live to $9800 and $9C00
    (setf (ui:ui-selected-index tabs) 2)
    (ui:ui-layout root 0 0 640 420)
    (let ((default-live (generix.chroma::room-editor-live-patch-p room-ed))
          (default-base (generix.chroma::room-editor-map-base room-ed)))
      (setf (generix.chroma::room-editor-mode room-ed) :tile
            (generix.chroma::room-editor-active-tile room-ed) 4)
      (multiple-value-bind (gx gy cell) (generix.chroma::%room-grid-metrics room-ed)
        (ui:ui-handle-pointer room-ed :press
                              (+ (ui:ui-x room-ed) gx (* 3 cell) 2)
                              (+ (ui:ui-y room-ed) gy (* 2 cell) 2)
                              272 0))
      (let ((b9800 (aref (gbc:gbc-read-region m :vram (+ #x1800 (* 2 32) 3) 1) 0)))
        ;; Switch to $9C00 and paint (10, 9) with tile 6
        (setf (generix.chroma::room-editor-map-base room-ed) #x9C00
              (generix.chroma::room-editor-active-tile room-ed) 6)
        (multiple-value-bind (gx gy cell) (generix.chroma::%room-grid-metrics room-ed)
          (ui:ui-handle-pointer room-ed :press
                                (+ (ui:ui-x room-ed) gx (* 10 cell) 2)
                                (+ (ui:ui-y room-ed) gy (* 9 cell) 2)
                                272 0))
        (let ((b9c00 (aref (gbc:gbc-read-region m :vram (+ #x1C00 (* 9 32) 10) 1) 0)))
          ;; Disable live-patch-p and paint (11, 9) with tile 5 -> VRAM must stay 0
          (setf (generix.chroma::room-editor-live-patch-p room-ed) nil
                (generix.chroma::room-editor-active-tile room-ed) 5)
          (multiple-value-bind (gx gy cell) (generix.chroma::%room-grid-metrics room-ed)
            (ui:ui-handle-pointer room-ed :press
                                  (+ (ui:ui-x room-ed) gx (* 11 cell) 2)
                                  (+ (ui:ui-y room-ed) gy (* 9 cell) 2)
                                  272 0))
          (let ((b9c00-off (aref (gbc:gbc-read-region m :vram (+ #x1C00 (* 9 32) 11) 1) 0))
                (fc2 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
            (check "ui-chroma-room-editor pointer painting live-patches $9800 & $9C00 and respects live-patch-p"
                   (and default-live
                        (= default-base #x9800)
                        (= fc0 fc2)
                        (= b9800 4)
                        (= b9c00 6)
                        (= (aref (generix.chroma::room-editor-tiles room-ed) (+ (* 9 20) 11)) 5)
                        (/= b9c00-off 5)))))))))

;;; ---------------------------------------------------------------------------
;;; 4. CHROMA-WORKBENCH-EVAL-AND-PATCH (DEFPALETTE/DEFTILE/DEFSCENE/DEFPROC/PROGRAM)
;;; ---------------------------------------------------------------------------

(defun test-workbench-eval-and-patch ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (quest (chroma-compile-and-load 'chroma-quest :machine m)))
    (gbc:gbc-step-frames m 6)
    (let ((fc0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
      ;; 4a. DEFPALETTE -> :mode :palette, zero reset
      (let* ((pal-res (chroma-workbench-eval-and-patch
                       "(defpalette 'WbPal :bg 1 '(\"#FFFFFF\" \"#FF0000\" \"#00FF00\" \"#0000FF\"))"
                       :machine m))
             (bg1-rgb (multiple-value-bind (bgs objs) (gbc:gbc-palettes m)
                        (declare (ignore objs))
                        (gbc:palette-colors-rgb555 (second bgs)))))
        (check "workbench eval-and-patch hot-patches DEFPALETTE with :mode :palette and zero reset"
               (and (eq (getf pal-res :mode) :palette)
                    (eq (getf pal-res :ok) t)
                    (= (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)) fc0)
                    (= (aref bg1-rgb 0) #x7FFF)
                    (= (aref bg1-rgb 1) #x001F)
                    (= (aref bg1-rgb 2) #x03E0)
                    (= (aref bg1-rgb 3) #x7C00))))

      ;; 4b. DEFTILE -> :mode :tile, zero reset
      (let* ((tile-src "(deftile 'WbTile
                          '(\"33333333\"
                            \"3......3\"
                            \"3.1221.3\"
                            \"3.2..2.3\"
                            \"3.2..2.3\"
                            \"3.1221.3\"
                            \"3......3\"
                            \"33333333\")
                          :tile-index 9 :vram-bank 1)")
             (tile-res (chroma-workbench-eval-and-patch tile-src :machine m))
             (got-tile (gbc:gbc-read-region m :vram (+ #x2000 (* 9 16)) 16)))
        (check "workbench eval-and-patch hot-patches DEFTILE with :mode :tile and zero reset"
               (and (eq (getf tile-res :mode) :tile)
                    (eq (getf tile-res :ok) t)
                    (= (getf tile-res :tile-index) 9)
                    (= (getf tile-res :vram-bank) 1)
                    (= (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)) fc0)
                    (equalp got-tile (getf tile-res :bytes))
                    (= (aref got-tile 0) #xFF)
                    (= (aref got-tile 1) #xFF))))

      ;; 4c. DEFSCENE -> :mode :tilemap, updates $9800 tiles, bank-1 attrs, and WRAM wSceneCollBuf
      (let* ((scene-rows (loop for y from 0 below 18
                               collect (cond
                                         ((or (= y 0) (= y 17)) "####################")
                                         ((= y 4) "#....++++++++++....#")
                                         (t "#..................#"))))
             (scene-src (with-output-to-string (out)
                          (format out "(defscene wb-room (:width 20 :height 18 :bg-palette 1)~%  (:tiles~%   (")
                          (dolist (r scene-rows) (format out "~S " r))
                          (format out "))~%  (:collision~%   (")
                          (dolist (r scene-rows)
                            (format out "~S " (map 'string (lambda (c) (if (char= c #\#) #\# #\.)) r)))
                          (format out ")))")))
             (scene-res (chroma-workbench-eval-and-patch scene-src :machine m))
             (coll-sym (find-sym-ci quest "wSceneCollBuf")))
        (flet ((vram-byte (off) (aref (gbc:gbc-read-region m :vram off 1) 0)))
          (check "workbench eval-and-patch hot-patches DEFSCENE tilemap, attrs, and WRAM collision with zero reset"
                 (and (eq (getf scene-res :mode) :tilemap)
                      (eq (getf scene-res :ok) t)
                      (= (getf scene-res :bytes-written) 720)
                      (= (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)) fc0)
                      ;; Row 0 col 0 is wall (tile 3, attr 2)
                      (= (vram-byte (+ #x1800 0)) 3)
                      (= (vram-byte (+ #x3800 0)) 2)
                      ;; Row 4 col 5 is '+' path (tile 4, attr 1 = bg-palette)
                      (= (vram-byte (+ #x1800 (* 4 32) 5)) 4)
                      (= (vram-byte (+ #x3800 (* 4 32) 5)) 1)
                      ;; WRAM wSceneCollBuf synced: (0,0)=1, (5,4)=0
                      coll-sym
                      (= (gbc:gbc-read-u8 m (csym-address coll-sym)) 1)
                      (= (gbc:gbc-read-u8 m (+ (csym-address coll-sym) (* 4 20) 5)) 0))))))

    ;; 4d. DEFCHROMA-PROGRAM + DEFPROC in-place (:mode :section) + oversized fallback (:mode :full)
    (let* ((prog-src
             "(defchroma-program wb-patch-mini (:title \"WBPATCH\" :cgb-mode :cgb-only :mbc :mbc5)
                (defproc Main (:bank :rom0 :fixed-address #x0150)
                  (emit-asm :call 'TinySub)
                  (emit-asm :jp 'Main))
                (defproc TinySub (:bank :rom0)
                  (emit-asm :ld :a #x11)
                  (dotimes (i 6) (emit-asm :nop))
                  (emit-asm :ret)))")
           (full-res (chroma-workbench-eval-and-patch prog-src :machine m)))
      (gbc:gbc-step-frames m 3)
      (let* ((fc-before (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
             ;; Smaller/equal replacement -> zero-reset :mode :section
             (sec-res (chroma-workbench-eval-and-patch
                       "(defproc TinySub (:bank :rom0)
                          (emit-asm :ld :a #x77)
                          (emit-asm :ret))"
                       :machine m))
             (fc-after-sec (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
             (patched-rom (gbc:gbc-read-region m :rom (getf sec-res :rom-offset) 3))
             ;; Oversized replacement -> automatic fallback :mode :full
             (over-res (chroma-workbench-eval-and-patch
                        "(defproc TinySub (:bank :rom0)
                           (emit-space 128 0)
                           (emit-asm :ret))"
                        :machine m)))
        (check "workbench eval-and-patch handles DEFCHROMA-PROGRAM, in-place DEFPROC, and oversized fallback"
               (and (eq (getf full-res :mode) :full)
                    (eq (getf full-res :ok) t)
                    (eq (getf sec-res :mode) :section)
                    (eq (getf sec-res :ok) t)
                    (= fc-before fc-after-sec)
                    ;; LD A, #x77 (3E 77) + RET (C9)
                    (= (aref patched-rom 0) #x3E)
                    (= (aref patched-rom 1) #x77)
                    (= (aref patched-rom 2) #xC9)
                    (eq (getf over-res :mode) :full)
                    (eq (getf over-res :ok) t)
                    (eq (getf over-res :reloaded) t)))))))

;;; ---------------------------------------------------------------------------
;;; 5. Live SAMEBOY-MACHINE Verification (Zero Frame-Counter Reset)
;;; ---------------------------------------------------------------------------

(defun test-live-sameboy-hot-patch ()
  (if (not (gbc:sameboy-available-p))
      (format t "SKIP: libsameboy unavailable; skipping live SameBoy Wave 4 hot-patch test.~%")
      (let ((m (gbc:make-sameboy-machine :model :cgb-e)))
        (unwind-protect
             (progn
               (chroma-compile-and-load 'chroma-quest :machine m)
               ;; Step cleanly past CGB boot ROM into CHROMA-QUEST main loop
               (gbc:gbc-step-frames m 100)
               (let* ((fc0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
                      (tile-bytes (make-u8-seq 16 (lambda (i) (logxor #xC3 (* i 3)))))
                      (tiles (make-u8-seq 360 (lambda (i) (mod (+ i 1) 7))))
                      (attrs (make-u8-seq 360 (constantly 2))))
                 ;; 5a. Direct chroma-hot-patch-tile (bank 0 & bank 1)
                 (chroma-hot-patch-tile m 20 tile-bytes :vram-bank 0)
                 (chroma-hot-patch-tile m 21 tile-bytes :vram-bank 1)
                 ;; 5b. Direct chroma-hot-patch-tilemap ($9800 + bank-1 attrs)
                 (chroma-hot-patch-tilemap m tiles :map-base #x9800 :vram-bank 0 :attrs-20x18 attrs)
                 ;; 5c. Interactive visual editor pointer painting -> live SameBoy VRAM
                 (let* ((app (make-instance 'chroma-visual-studio-app :machine m))
                        (root (ui:ui-app-root app))
                        (tabs (generix.chroma::visual-studio-tab-view app))
                        (tile-ed (generix.chroma::visual-studio-tile-editor app))
                        (room-ed (generix.chroma::visual-studio-room-editor app)))
                   (setf (ui:ui-selected-index tabs) 1)
                   (ui:ui-layout root 0 0 640 420)
                   (setf (generix.chroma::tile-editor-tile-index tile-ed) 22
                         (generix.chroma::tile-editor-vram-bank tile-ed) 1
                         (generix.chroma::tile-editor-active-color tile-ed) 3)
                   (multiple-value-bind (gx gy cell) (generix.chroma::%tile-grid-metrics tile-ed)
                     (ui:ui-handle-pointer tile-ed :press
                                           (+ (ui:ui-x tile-ed) gx 2)
                                           (+ (ui:ui-y tile-ed) gy 2)
                                           272 0))
                   (setf (ui:ui-selected-index tabs) 2)
                   (ui:ui-layout root 0 0 640 420)
                   (setf (generix.chroma::room-editor-mode room-ed) :tile
                         (generix.chroma::room-editor-map-base room-ed) #x9C00
                         (generix.chroma::room-editor-active-tile room-ed) 5)
                   (multiple-value-bind (gx gy cell) (generix.chroma::%room-grid-metrics room-ed)
                     (ui:ui-handle-pointer room-ed :press
                                           (+ (ui:ui-x room-ed) gx (* 4 cell) 2)
                                           (+ (ui:ui-y room-ed) gy (* 3 cell) 2)
                                           272 0)))
                 ;; 5d. Workbench eval-and-patch (DEFPALETTE + DEFTILE)
                 (let* ((wb-pal (chroma-workbench-eval-and-patch
                                 "(defpalette 'SbPal :bg 0 '(\"#FFFFFF\" \"#00AAFF\" \"#004488\" \"#000000\"))"
                                 :machine m))
                        (wb-tile (chroma-workbench-eval-and-patch
                                  "(deftile 'SbTile
                                     '(\"33333333\" \"........\" \"33333333\" \"........\"
                                       \"33333333\" \"........\" \"33333333\" \"........\")
                                     :tile-index 23 :vram-bank 0)"
                                  :machine m))
                        (fc1 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
                        (v-t20 (gbc:gbc-read-region m :vram (* 20 16) 16))
                        (v-t21 (gbc:gbc-read-region m :vram (+ #x2000 (* 21 16)) 16))
                        (v-t22 (gbc:gbc-read-region m :vram (+ #x2000 (* 22 16)) 2))
                        (v-t23 (gbc:gbc-read-region m :vram (* 23 16) 4))
                        (v-map98 (aref (gbc:gbc-read-region m :vram (+ #x1800 (* 2 32) 7) 1) 0))
                        (v-attr98 (aref (gbc:gbc-read-region m :vram (+ #x3800 (* 2 32) 7) 1) 0))
                        (v-map9c (aref (gbc:gbc-read-region m :vram (+ #x1C00 (* 3 32) 4) 1) 0)))
                   ;; Step 2 more frames to prove SameBoy continues cleanly without crash/reset
                   (gbc:gbc-step-frames m 2)
                   (let ((fc2 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
                     (check "live SameBoy receives tile, tilemap, editor pointer, and workbench hot-patches with zero reset"
                            (and (= fc0 fc1)
                                 (= fc2 (+ fc0 2))
                                 (eq (getf wb-pal :mode) :palette)
                                 (eq (getf wb-tile :mode) :tile)
                                 (equalp v-t20 tile-bytes)
                                 (equalp v-t21 tile-bytes)
                                 (= (aref v-t22 0) #x80)
                                 (= (aref v-t22 1) #x80)
                                 (= (aref v-t23 0) #xFF)
                                 (= (aref v-t23 1) #xFF)
                                 (= (aref v-t23 2) #x00)
                                 (= (aref v-t23 3) #x00)
                                 (= v-map98 (aref tiles (+ (* 2 20) 7)))
                                 (= v-attr98 2)
                                 (= v-map9c 5)))))))
          (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; 6. 0-B Idle Allocation Gate on CHROMA-VISUAL-STUDIO-APP
;;; ---------------------------------------------------------------------------

(defun test-visual-studio-zero-idle-alloc ()
  (let* ((m (make-test-mock-machine))
         (app (make-instance 'chroma-visual-studio-app :machine m))
         (root (ui:ui-app-root app))
         (spkg (find-package :generix.session))
         (pollers-sym (and spkg (find-symbol "*SESSION-STEP-POLLERS*" spkg)))
         (pollers (and pollers-sym (boundp pollers-sym) (symbol-value pollers-sym)))
         (has-poller (find-if (lambda (p)
                                (search "VISUAL-STUDIO" (string-upcase (princ-to-string (car p)))))
                              pollers)))
    (ui:ui-layout root 0 0 640 420)
    (let* ((paints-before (ui:ui-paint-count root))
           (layouts-before (ui:ui-layout-count root))
           (b0 (sb-ext:get-bytes-consed)))
      (let* ((b1 (sb-ext:get-bytes-consed))
             (paints-after (ui:ui-paint-count root))
             (layouts-after (ui:ui-layout-count root)))
        (check "chroma-visual-studio-app with live hot-patch maintains 0-B idle allocation"
               (and (null has-poller)
                    (= (- b1 b0) 0)
                    (= paints-before paints-after)
                    (= layouts-before layouts-after)))))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-wave4-hotpatch")
  (test-vram-tile-hot-patch)
  (test-vram-tilemap-hot-patch)
  (test-visual-editor-live-hot-patch)
  (test-workbench-eval-and-patch)
  (test-live-sameboy-hot-patch)
  (test-visual-studio-zero-idle-alloc))
