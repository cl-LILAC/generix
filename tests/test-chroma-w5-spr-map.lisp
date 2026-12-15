;;;; Standalone test suite for CHROMA Wave 5 Track 1:
;;;; Metasprite + Animator + Hitbox Studio (UI-CHROMA-METASPRITE-EDITOR)
;;;; & Multi-Paradigm Map/UI Layout Editor (UI-CHROMA-LAYOUT-EDITOR).
;;;;
;;;; Run standalone via:
;;;;   HOME=/tmp/generix-test-chroma-w5-spr-map sbcl --noinform --non-interactive \
;;;;     --load tests/test-chroma-w5-spr-map.lisp

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-w5-spr-map")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME"  . "/.cache")
                                 ("XDG_STATE_HOME"  . "/.local/state")
                                 ("XDG_DATA_HOME"   . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w5-spr-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w5-spr-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w5-spr-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w5-spr-root*))
(asdf:load-system :generix/chroma)
(unless (and (find-symbol "EXPORT-METASPRITE-LISP" :generix.chroma)
             (fboundp (find-symbol "EXPORT-METASPRITE-LISP" :generix.chroma)))
  (load (merge-pathnames "apps/chroma/maker-editors.lisp" cl-user::*chroma-w5-spr-root*)))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w5-spr-map-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:ui  #:generix.ui)
                    (#:cvs #:generix.canvas)
                    (#:th  #:generix.theme)))
(in-package #:generix.chroma-w5-spr-map-tests)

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

(defun eval-exported-chroma-in-prog (code-str)
  "Read and evaluate exported CHROMA Lisp CODE-STR inside a fresh CHROMA-PROGRAM."
  (let* ((*package* (find-package :generix.chroma))
         (*read-eval* nil)
         (form (read-from-string code-str))
         (res nil))
    (let ((p (with-chroma-program (prog "W5-EXPORT-ROUNDTRIP")
               (setf res (multiple-value-list (eval form))))))
      (values p res))))

;;; ---------------------------------------------------------------------------
;;; 1. Metasprite Editor: 8x8 / 8x16 / 16x16, Animation Frames, Hitbox & Export
;;; ---------------------------------------------------------------------------

(defun test-metasprite-modes-frames-hitbox ()
  (let* ((m (make-test-mock-machine))
         (fc0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
         (ed (make-instance 'ui-chroma-metasprite-editor
                            :machine m
                            :sprite-name "hero-ship"
                            :tile-base 10
                            :vram-bank 0
                            :live-patch-p t))
          (canvas (cvs:make-rgba-canvas 460 340))
          (root (make-instance 'ui:ui-root))
          (theme (th:active-theme)))
     (unwind-protect
         (progn
           (ui:ui-layout ed 0 0 460 340)
           (ui:ui-render ed canvas theme root)

          ;; 1. Default :16x16 mode painting across all 4 quadrants + live VRAM patch
          (multiple-value-bind (gx gy cell sw sh)
              (generix.chroma::%metasprite-grid-metrics ed)
            (check "metasprite editor defaults to :16x16 with 1 frame and visible hitbox"
                   (and (eq (metasprite-editor-size-mode ed) :16x16)
                        (= sw 16) (= sh 16)
                        (= (length (metasprite-editor-frames ed)) 1)
                        (= (metasprite-editor-active-frame ed) 0)
                        (equal (metasprite-editor-hitbox ed) '(2 2 12 12))
                        (metasprite-editor-hitbox-visible-p ed)))

            ;; Paint (0,0) in TL tile (tile 10) with color 3, and (15,15) in BR tile (tile 13) with color 2
            (setf (generix.chroma::metasprite-editor-active-color ed) 3)
            (ui:ui-handle-pointer ed :press (+ (ui:ui-x ed) gx 2) (+ (ui:ui-y ed) gy 2) 272 0)
            (setf (generix.chroma::metasprite-editor-active-color ed) 2)
            (ui:ui-handle-pointer ed :press
                                  (+ (ui:ui-x ed) gx (* 15 cell) 2)
                                  (+ (ui:ui-y ed) gy (* 15 cell) 2)
                                  272 0)
            (let ((tl-vram (gbc:gbc-read-region m :vram (* 10 16) 2))
                  (br-vram (gbc:gbc-read-region m :vram (+ (* 13 16) 14) 2))
                  (fc1 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
              (check "16x16 pointer painting live-patches TL & BR VRAM tiles with zero reset"
                     (and (= fc0 fc1)
                          (= (generix.chroma::%metasprite-get-pixel ed 0 0) 3)
                          (= (generix.chroma::%metasprite-get-pixel ed 15 15) 2)
                          ;; (0,0) color 3 => bit 7 set in both lo & hi planes (#x80, #x80)
                          (= (aref tl-vram 0) #x80)
                          (= (aref tl-vram 1) #x80)
                          ;; (7,7) of BR tile color 2 => lo=0, hi=#x01
                          (= (aref br-vram 0) #x00)
                          (= (aref br-vram 1) #x01)))))

          ;; 2. Animation frames: click +FRM pill (idx 7) up to 4 frames, paint distinct frame 1
          (multiple-value-bind (px py pw ph) (generix.chroma::%metasprite-pill-rect ed 7)
            (declare (ignore pw ph))
            (ui:ui-handle-pointer ed :press (+ (ui:ui-x ed) px 4) (+ (ui:ui-y ed) py 4) 272 0)
            (ui:ui-handle-pointer ed :press (+ (ui:ui-x ed) px 4) (+ (ui:ui-y ed) py 4) 272 0)
            (ui:ui-handle-pointer ed :press (+ (ui:ui-x ed) px 4) (+ (ui:ui-y ed) py 4) 272 0)
            ;; 5th click stays capped at 4 frames
            (ui:ui-handle-pointer ed :press (+ (ui:ui-x ed) px 4) (+ (ui:ui-y ed) py 4) 272 0))
          ;; Switch to frame 1 via F1 pill (idx 4) and paint (1,0) = color 1
          (multiple-value-bind (px py pw ph) (generix.chroma::%metasprite-pill-rect ed 4)
            (declare (ignore pw ph))
            (ui:ui-handle-pointer ed :press (+ (ui:ui-x ed) px 4) (+ (ui:ui-y ed) py 4) 272 0))
          (generix.chroma::%metasprite-set-pixel ed 1 0 1)
          (check "animation frames clone up to 4 frames and keep independent pixel buffers"
                 (and (= (length (metasprite-editor-frames ed)) 4)
                      (= (metasprite-editor-active-frame ed) 1)
                      (= (generix.chroma::%metasprite-get-pixel ed 1 0 1) 1)
                      (= (generix.chroma::%metasprite-get-pixel ed 1 0 0) 0)))

          ;; 3. Hitbox editing & HB toggle pill (idx 8)
          (setf (metasprite-editor-hitbox ed) '(3 4 10 8))
          (multiple-value-bind (px py pw ph) (generix.chroma::%metasprite-pill-rect ed 8)
            (declare (ignore pw ph))
            (ui:ui-handle-pointer ed :press (+ (ui:ui-x ed) px 4) (+ (ui:ui-y ed) py 4) 272 0))
          (let ((hb-off (metasprite-editor-hitbox-visible-p ed)))
            (setf (metasprite-editor-hitbox-visible-p ed) t)
            (check "hitbox accessor updates bounds and HB pill toggles visibility"
                   (and (equal (metasprite-editor-hitbox ed) '(3 4 10 8))
                        (null hb-off)
                        (metasprite-editor-hitbox-visible-p ed))))

          ;; 4. Size mode switches: :8x16 and :8x8 (with hitbox clamping & VRAM hot-patch)
          (setf (metasprite-editor-size-mode ed) :8x16)
          (generix.chroma::%metasprite-set-pixel ed 0 8 3)
          (let ((v-8x16-bot (gbc:gbc-read-region m :vram (* 11 16) 2))
                (hb-8x16 (metasprite-editor-hitbox ed)))
            (setf (metasprite-editor-size-mode ed) :8x8)
            (generix.chroma::%metasprite-set-pixel ed 7 0 1)
            (let ((v-8x8-top (gbc:gbc-read-region m :vram (* 10 16) 2))
                  (hb-8x8 (metasprite-editor-hitbox ed)))
              (check "8x16 and 8x8 modes clamp hitbox and live-patch exact tile indices"
                     (and (= (aref v-8x16-bot 0) #x80)
                          (= (aref v-8x16-bot 1) #x80)
                          (<= (+ (first hb-8x16) (third hb-8x16)) 8)
                          (<= (+ (second hb-8x16) (fourth hb-8x16)) 16)
                          (= (logand (aref v-8x8-top 0) #x01) #x01)
                          (<= (+ (first hb-8x8) (third hb-8x8)) 8)
                          (<= (+ (second hb-8x8) (fourth hb-8x8)) 8)))))

          ;; 5. EXPORT-METASPRITE-LISP round-trip parsing & evaluation (back in :16x16)
          (setf (metasprite-editor-size-mode ed) :16x16
                (metasprite-editor-active-frame ed) 0)
          (let ((src (export-metasprite-lisp ed :name 'star-fighter)))
            (multiple-value-bind (prog vals) (eval-exported-chroma-in-prog src)
              (declare (ignore vals))
              (check "export-metasprite-lisp emits valid parseable (deftile ...) + (defmetasprite ...)"
                     (and (search "(deftile" src)
                          (search "(defmetasprite" src)
                          ;; 4 frames * 4 sub-tiles = 16 deftile assets, 4 defmetasprite assets
                          (= (length (program-tiles prog)) 16)
                          (= (length (program-metasprites prog)) 4)
                          (string= (metasprite-asset-name (first (program-metasprites prog)))
                                   "STAR-FIGHTER")
                          (= (length (metasprite-asset-entries (first (program-metasprites prog))))
                             4))))))
      (cvs:destroy-rgba-canvas canvas)
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; 2. Multi-Paradigm Layout Editor: :ROOM, :STRIP (+ scroll-x), :TERMINAL
;;; ---------------------------------------------------------------------------

(defun test-layout-editor-modes-and-export ()
  (let* ((m (make-test-mock-machine))
         (fc0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
         (ed (make-instance 'ui-chroma-layout-editor
                            :machine m
                            :layout-name "sector-map"
                            :map-base #x9800
                            :live-patch-p t))
          (canvas (cvs:make-rgba-canvas 460 380))
          (root (make-instance 'ui:ui-root))
          (theme (th:active-theme)))
     (unwind-protect
         (progn
           (ui:ui-layout ed 0 0 460 380)
           (ui:ui-render ed canvas theme root)

          ;; 1. :ROOM mode (20x18 tile + '#' collision + live VRAM patch + defscene export)
          (multiple-value-bind (gx gy cell) (generix.chroma::%layout-grid-metrics ed)
            (setf (generix.chroma::layout-editor-paint-layer ed) :tile
                  (generix.chroma::layout-editor-active-tile ed) 3)
            (ui:ui-handle-pointer ed :press
                                  (+ (ui:ui-x ed) gx (* 4 cell) 2)
                                  (+ (ui:ui-y ed) gy (* 5 cell) 2)
                                  272 0)
            (setf (generix.chroma::layout-editor-paint-layer ed) :collision)
            (ui:ui-handle-pointer ed :press
                                  (+ (ui:ui-x ed) gx (* 4 cell) 2)
                                  (+ (ui:ui-y ed) gy (* 5 cell) 2)
                                  272 0))
          (let* ((v-room (aref (gbc:gbc-read-region m :vram (+ #x1800 (* 5 32) 4) 1) 0))
                 (src-room (export-layout-lisp ed :name 'overworld-room)))
            (multiple-value-bind (prog vals) (eval-exported-chroma-in-prog src-room)
              (declare (ignore vals))
              (let ((sc (first (program-scenes prog))))
                (check ":room mode paints tile & '#' collision, live-patches VRAM, and exports round-trip defscene"
                       (and (eq (layout-editor-mode ed) :room)
                            (= v-room 3)
                            (= (generix.chroma::%layout-get-collision ed 4 5) 1)
                            (search "(defscene" src-room)
                            sc
                            (= (aref (scene-tiles sc) (+ (* 5 20) 4)) 3)
                            (= (aref (scene-collision sc) (+ (* 5 20) 4)) 1))))))

          ;; 2. :STRIP mode (32x18 scrolling strip + scroll-x pan + live viewport VRAM patch + defmap export)
          (setf (layout-editor-mode ed) :strip
                (layout-editor-scroll-x ed) 8
                (generix.chroma::layout-editor-active-tile ed) 4)
          ;; Click viewport col 10, row 2 -> backing col 18, row 2!
          (multiple-value-bind (gx gy cell) (generix.chroma::%layout-grid-metrics ed)
            (ui:ui-handle-pointer ed :press
                                  (+ (ui:ui-x ed) gx (* 10 cell) 2)
                                  (+ (ui:ui-y ed) gy (* 2 cell) 2)
                                  272 0))
          ;; Pan with '>' pill (tool idx 2) -> scroll-x becomes 9, so backing col 18 appears at viewport col 9!
          (multiple-value-bind (px py pw ph) (generix.chroma::%layout-tool-pill-rect ed 2)
            (declare (ignore pw ph))
            (ui:ui-handle-pointer ed :press (+ (ui:ui-x ed) px 4) (+ (ui:ui-y ed) py 4) 272 0))
          (let* ((v-strip-vp (aref (gbc:gbc-read-region m :vram (+ #x1800 (* 2 32) 9) 1) 0))
                 (src-strip (export-layout-lisp ed :name 'shmup-strip)))
            (multiple-value-bind (prog vals) (eval-exported-chroma-in-prog src-strip)
              (declare (ignore prog))
              (let ((map-bytes (first vals)))
                (check ":strip mode pans 32x18 scroll-x, live-patches viewport VRAM, and exports 32x18 defmap"
                       (and (eq (layout-editor-mode ed) :strip)
                            (= (layout-editor-scroll-x ed) 9)
                            (= (generix.chroma::%layout-get-tile ed 18 2) 4)
                            (= v-strip-vp 4)
                            (search "(defmap" src-strip)
                            (typep map-bytes '(simple-array (unsigned-byte 8) (*)))
                            (= (length map-bytes) (* 32 18))
                            (= (aref map-bytes (+ (* 2 32) 18)) 4))))))

          ;; 3. :TERMINAL mode (20x18 HUD/market table stamps + live BG VRAM + defmap export)
          (setf (layout-editor-mode ed) :terminal)
          ;; Click HUD stamp pill (tool idx 4) to generate a complete 20x18 bordered market table
          (multiple-value-bind (px py pw ph) (generix.chroma::%layout-tool-pill-rect ed 4)
            (declare (ignore pw ph))
            (ui:ui-handle-pointer ed :press (+ (ui:ui-x ed) px 4) (+ (ui:ui-y ed) py 4) 272 0))
          ;; Also paint a custom :value cell at (6, 7) via VAL pill (tool idx 3) + grid click
          (multiple-value-bind (px py pw ph) (generix.chroma::%layout-tool-pill-rect ed 3)
            (declare (ignore pw ph))
            (ui:ui-handle-pointer ed :press (+ (ui:ui-x ed) px 4) (+ (ui:ui-y ed) py 4) 272 0))
          (multiple-value-bind (gx gy cell) (generix.chroma::%layout-grid-metrics ed)
            (ui:ui-handle-pointer ed :press
                                  (+ (ui:ui-x ed) gx (* 6 cell) 2)
                                  (+ (ui:ui-y ed) gy (* 7 cell) 2)
                                  272 0))
          (let* ((v-bdr (aref (gbc:gbc-read-region m :vram (+ #x1800 0) 1) 0))
                 (v-hdr (aref (gbc:gbc-read-region m :vram (+ #x1800 (* 1 32) 1) 1) 0))
                 (v-val (aref (gbc:gbc-read-region m :vram (+ #x1800 (* 7 32) 6) 1) 0))
                 (a-val (aref (gbc:gbc-read-region m :vram (+ #x3800 (* 7 32) 6) 1) 0))
                 (fc1 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
                 (src-term (export-layout-lisp ed :name 'market-hud)))
            (multiple-value-bind (prog vals) (eval-exported-chroma-in-prog src-term)
              (declare (ignore prog))
              (let ((map-bytes (first vals))
                    (attr-bytes (second vals)))
                (check ":terminal mode stamps border/header/row/value HUD, live-patches VRAM (zero reset), and exports 20x18 defmap"
                       (and (eq (layout-editor-mode ed) :terminal)
                            (= fc0 fc1)
                            (= v-bdr 3)
                            (= v-hdr 4)
                            (= v-val 5)
                            (= a-val 6)
                            (search "(defmap" src-term)
                            (= (length map-bytes) 360)
                            (= (length attr-bytes) 360)
                            (= (aref map-bytes (+ (* 7 20) 6)) 5)
                            (= (aref attr-bytes (+ (* 7 20) 6)) 6)))))))
      (cvs:destroy-rgba-canvas canvas)
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; 3. Live SameBoy Hardware Hot-Patch Verification (Zero Reset)
;;; ---------------------------------------------------------------------------

(defun test-live-sameboy-maker-hotpatch ()
  (if (not (gbc:sameboy-available-p))
      (check "SameBoy shim not built; skipping live SameBoy maker-editor hot-patch checks cleanly" t)
      (let ((m (gbc:make-sameboy-machine :model :cgb-e)))
        (unwind-protect
            (progn
              (chroma-compile-and-load 'chroma-demo :machine m)
              (gbc:gbc-step-frames m 55)
              (let* ((fc0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
                     (spr (make-instance 'ui-chroma-metasprite-editor
                                         :machine m :tile-base 24 :vram-bank 0 :live-patch-p t))
                     (lay (make-instance 'ui-chroma-layout-editor
                                         :machine m :mode :terminal :map-base #x9800 :live-patch-p t)))
                (generix.chroma::%metasprite-set-pixel spr 0 0 3)
                (generix.chroma::%metasprite-set-pixel spr 8 8 2)
                (generix.chroma::%layout-stamp-terminal-hud lay)
                (let ((fc1 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
                      (v-tl (gbc:gbc-read-region m :vram (* 24 16) 2))
                      (v-br (gbc:gbc-read-region m :vram (* 27 16) 2))
                      (v-bdr (aref (gbc:gbc-read-region m :vram #x1800 1) 0))
                      (v-hdr (aref (gbc:gbc-read-region m :vram (+ #x1800 33) 1) 0)))
                  (gbc:gbc-step-frames m 2)
                  (let ((fc2 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
                    (check "live SameBoy receives metasprite VRAM & terminal tilemap hot-patches with zero reset"
                           (and (= fc0 fc1)
                                (= fc2 (+ fc0 2))
                                (= (aref v-tl 0) #x80)
                                (= (aref v-tl 1) #x80)
                                (= (aref v-br 0) #x00)
                                (= (aref v-br 1) #x80)
                                (= v-bdr 3)
                                (= v-hdr 4)))))))
          (ignore-errors (gbc:gbc-close m))))))

;;; ---------------------------------------------------------------------------
;;; 4. 0-B Idle Allocation Gate (Both Editors)
;;; ---------------------------------------------------------------------------

(defun test-maker-editors-zero-idle-alloc ()
  (let* ((m (make-test-mock-machine))
         (spr (make-instance 'ui-chroma-metasprite-editor :machine m))
         (lay (make-instance 'ui-chroma-layout-editor :machine m :mode :strip))
          (canvas (cvs:make-rgba-canvas 460 380))
          (root (make-instance 'ui:ui-root))
          (theme (th:active-theme)))
     (unwind-protect
         (progn
           (ui:ui-layout spr 0 0 460 340)
           (ui:ui-layout lay 0 0 460 380)
           ;; Warm up JIT/caches
           (loop repeat 8 do
             (ui:ui-render spr canvas theme root)
             (ui:ui-render lay canvas theme root))
           (sb-ext:gc :full t)
           (let ((b0 (sb-ext:get-bytes-consed)))
             (loop repeat 64 do
               (ui:ui-render spr canvas theme root)
               (ui:ui-render lay canvas theme root))
            (let ((render-bytes (- (sb-ext:get-bytes-consed) b0)))
              (check "ui-chroma-metasprite-editor and ui-chroma-layout-editor allocate 0 B across repeated idle renders"
                     (zerop render-bytes)))))
      (cvs:destroy-rgba-canvas canvas)
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w5-spr-map")
  (test-metasprite-modes-frames-hitbox)
  (test-layout-editor-modes-and-export)
  (test-live-sameboy-maker-hotpatch)
  (test-maker-editors-zero-idle-alloc))
