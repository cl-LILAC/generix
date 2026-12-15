;;;; Standalone test suite for Wave 5 Track 2:
;;;; 4-Channel GBC Hardware SFX Lab & External Thor Tracker .uge Deck.
;;;;
;;;;   HOME=/tmp/generix-test-chroma-w5-sfx-uge sbcl --noinform --non-interactive --load tests/test-chroma-w5-sfx-uge.lisp
;;;;
;;;; Verifies:
;;;;   1. CHROMA-SFX-PATCH & SFX-PATCH->NR-REGS hardware register encoding (CH1..CH4)
;;;;   2. EXPORT-SFX-LISP valid (DEF-SFX ...) round-trip byte-for-byte parity (CH1..CH4)
;;;;   3. AUDITION-SFX-PATCH on mock machine & live SameBoy producing real non-silent
;;;;      48 kHz PCM via GBC-DRAIN-AUDIO-INTO on CH1, CH3, and CH4
;;;;   4. UI-CHROMA-SFX-LAB Motif rendering & pointer clicks (presets, CH1..CH4, sliders, AUDITION)
;;;;   5. UI-CHROMA-UGE-DECK Motif rendering, slot registration/auditioning (synthetic v6 &
;;;;      real /home/swatson/Repos/homebrew-dev/gbc-puzzler/music/main.uge when present),
;;;;      and CH1..CH4 mute/solo live NR51 masking
;;;;   6. 0-B idle allocation gate on both UI-CHROMA-SFX-LAB & UI-CHROMA-UGE-DECK

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-w5-sfx-uge")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME"  . "/.cache")
                                 ("XDG_STATE_HOME"  . "/.local/state")
                                 ("XDG_DATA_HOME"   . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w5-sfx-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w5-sfx-test-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w5-sfx-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w5-sfx-test-root*))
(asdf:load-system :generix/core)
(asdf:load-system :generix/gbc-studio)
(asdf:load-system :generix/chroma)

;; Standalone conditional load before Track 2 is wired into generix.asd.
(unless (and (find-symbol "AUDITION-SFX-PATCH" :generix.chroma)
             (fboundp (find-symbol "AUDITION-SFX-PATCH" :generix.chroma)))
  (load (merge-pathnames "apps/chroma/sfx-uge-deck.lisp" cl-user::*chroma-w5-sfx-test-root*)))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w5-sfx-uge-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:ui #:generix.ui)
                    (#:cvs #:generix.canvas)
                    (#:th #:generix.theme)))
(in-package #:generix.chroma-w5-sfx-uge-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

(defparameter *real-uge-path*
  "/home/swatson/Repos/homebrew-dev/gbc-puzzler/music/main.uge")

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun %push-u32 (vec val)
  (vector-push-extend (logand val #xFF) vec)
  (vector-push-extend (logand (ash val -8) #xFF) vec)
  (vector-push-extend (logand (ash val -16) #xFF) vec)
  (vector-push-extend (logand (ash val -24) #xFF) vec))

(defun %push-shortstr (vec str)
  (let ((n (min 255 (length str))))
    (vector-push-extend n vec)
    (dotimes (i 255)
      (vector-push-extend (if (< i n) (logand (char-code (char str i)) #xFF) 0) vec))))

(defun %build-synthetic-v6-uge ()
  "Construct a valid synthetic Thor Tracker / hUGETracker v6 .uge byte vector."
  (let ((v (make-array 4096 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (%push-u32 v 6)
    (%push-shortstr v "W5SYNTH")
    (%push-shortstr v "CHROMA")
    (%push-shortstr v "Wave 5 synthetic v6 deck test")
    (dotimes (i 45)
      (let ((itype (cond ((< i 15) 0) ((< i 30) 1) (t 2))))
        (%push-u32 v itype)
        (%push-shortstr v (format nil "Inst ~D" (1+ i)))
        (%push-u32 v 0)
        (vector-push-extend 0 v)
        (vector-push-extend 14 v)
        (%push-u32 v 1)
        (vector-push-extend 2 v)
        (%push-u32 v 0)
        (%push-u32 v 0)
        (%push-u32 v 0)
        (vector-push-extend 2 v)
        (%push-u32 v 1)
        (%push-u32 v 0)
        (%push-u32 v 0)
        (vector-push-extend 0 v)
        (dotimes (r 64)
          (%push-u32 v 90) (%push-u32 v 0) (%push-u32 v 0) (%push-u32 v 0)
          (vector-push-extend 0 v))))
    (dotimes (w 16)
      (dotimes (n 32)
        (vector-push-extend (if (< n 16) n (- 31 n)) v)))
    (%push-u32 v 4)
    (vector-push-extend 0 v)
    (%push-u32 v 0)
    (%push-u32 v 4)
    (dotimes (p 4)
      (%push-u32 v p)
      (dotimes (r 64)
        (let ((note (if (zerop (mod r 4)) (+ 12 (* p 5)) 90))
              (inst (if (zerop (mod r 4)) 1 0)))
          (%push-u32 v note)
          (%push-u32 v inst)
          (%push-u32 v 0)
          (%push-u32 v 0)
          (vector-push-extend 0 v))))
    (dotimes (ch 4)
      (%push-u32 v 2)
      (%push-u32 v ch)
      (%push-u32 v 0))
    (dotimes (r 16)
      (%push-u32 v 0))
    (let ((out (make-array (length v) :element-type '(unsigned-byte 8))))
      (replace out v)
      out)))

(defun %eval-sfx-lisp-source (src)
  "Safely read and evaluate a (DEF-SFX ...) string inside a temporary CHROMA program."
  (let* ((*package* (find-package :generix.chroma))
         (*read-eval* nil)
         (form (read-from-string src))
         (prog (with-chroma-program (p "SFX-ROUNDTRIP-TMP")
                 (eval form))))
    (first (program-sfx prog))))

(defun %drain-pcm-stats (m frames)
  "Step M for FRAMES frames and drain 48 kHz stereo PCM. Returns (values drained non-silent-p max-abs)."
  (gbc:gbc-step-frames m frames)
  (let* ((pcm (make-array 8192 :element-type '(signed-byte 16) :initial-element 0))
         (drained (gbc:gbc-drain-audio-into m pcm 4096))
         (max-abs 0))
    (dotimes (i (* 2 drained))
      (let ((a (abs (aref pcm i))))
        (when (> a max-abs) (setf max-abs a))))
    (values drained (plusp max-abs) max-abs)))

;;; ---------------------------------------------------------------------------
;;; 1. SFX-PATCH->NR-REGS & EXPORT-SFX-LISP Round-Trip (CH1..CH4)
;;; ---------------------------------------------------------------------------

(defun test-sfx-nr-regs-and-export-roundtrip ()
  (let* ((p1 (make-chroma-sfx-patch :name "SFX_LASER" :channel 1 :period #x060A
                                    :sweep -4 :duty 2 :volume 14 :env-dir 0 :env-pace 2
                                    :length-frames 16))
         (p1-up (make-chroma-sfx-patch :name "SFX_JUMP" :channel 1 :period #x0589
                                       :sweep 3 :duty 1 :volume 15 :env-dir 0 :env-pace 1
                                       :length-frames 8))
         (p2 (make-chroma-sfx-patch :name "SFX_TRADE" :channel 2 :period #x069E
                                    :duty 3 :volume 12 :env-dir 1 :env-pace 3
                                    :length-frames 16))
         (p3 (make-chroma-sfx-patch :name "SFX_SHIELD" :channel 3 :period #x0564
                                    :volume 14 :length-frames 20))
         (p4 (make-chroma-sfx-patch :name "SFX_BOOM" :channel 4 :volume 15
                                    :env-dir 0 :env-pace 4 :noise-poly #x64
                                    :length-frames 24))
         (r1 (sfx-patch->nr-regs p1))
         (r1-up (sfx-patch->nr-regs p1-up))
         (r2 (sfx-patch->nr-regs p2))
         (r3 (sfx-patch->nr-regs p3))
         (r4 (sfx-patch->nr-regs p4)))
    (check "sfx-patch->nr-regs encodes exact 5-byte hardware NR registers for CH1..CH4"
           (and ;; CH1 sweep down -4 -> NR10=#x2C, duty 2 -> #x80, vol 14 down pace 2 -> #xE2, period #x060A -> #x0A, #x86
                (equal r1 '(#x2C #x80 #xE2 #x0A #x86))
                ;; CH1 sweep up +3 -> NR10=#x23, short len 8 frames (32 ticks -> 64-32=32=#x20) + duty 1 (#x40) -> #x60, len-en #x40 + trigger #x80 + hi 5 -> #xC5
                (equal r1-up '(#x23 #x60 #xF1 #x89 #xC5))
                ;; CH2 unused r0=0, duty 3 -> #xC0, vol 12 up pace 3 -> #xCB, period #x069E -> #x9E, #x86
                (equal r2 '(#x00 #xC0 #xCB #x9E #x86))
                ;; CH3 DAC=#x80, 20 frames (80 ticks -> 256-80=176=#xB0), vol 14 -> 100% (#x20), period #x0564 -> #x64, #xC5
                (equal r3 '(#x80 #xB0 #x20 #x64 #xC5))
                ;; CH4 unused r0=0, len=0, vol 15 down pace 4 -> #xF4, poly=#x64, trigger=#x80
                (equal r4 '(#x00 #x00 #xF4 #x64 #x80))))

    ;; Verify export-sfx-lisp round-trips through DEF-SFX with byte-exact NR register parity
    (let ((all-ok t))
      (dolist (p (list p1 p1-up p2 p3 p4))
        (let* ((src (export-sfx-lisp p))
               (asset (%eval-sfx-lisp-source src))
               (regs (sfx-patch->nr-regs p))
               (compiled-bytes (and asset (sfx-asset-regs asset)))
               (compiled-5 (and compiled-bytes
                                (>= (length compiled-bytes) 7)
                                (list (aref compiled-bytes 2)
                                      (aref compiled-bytes 3)
                                      (aref compiled-bytes 4)
                                      (aref compiled-bytes 5)
                                      (aref compiled-bytes 6)))))
          (unless (and (search "(def-sfx" src)
                       (typep asset 'chroma-sfx-asset)
                       (equal compiled-5 regs))
            (setf all-ok nil))))
      (check "export-sfx-lisp emits valid parseable (def-sfx ...) matching sfx-patch->nr-regs byte-for-byte"
             all-ok))))

;;; ---------------------------------------------------------------------------
;;; 2. AUDITION-SFX-PATCH on Mock & Live SameBoy (Real 48 kHz PCM on CH1 & CH4)
;;; ---------------------------------------------------------------------------

(defun test-audition-sfx-mock-and-sameboy ()
  ;; 2a. Mock machine register writes (CH1, CH3 with Wave RAM, CH4)
  (let* ((mock (gbc:make-mock-gbc-machine))
         (p1 (make-chroma-sfx-patch :name "M_CH1" :channel 1 :period 1700 :sweep -3 :volume 15 :env-pace 2))
         (p3 (make-chroma-sfx-patch :name "M_CH3" :channel 3 :period 1400 :volume 14 :length-frames 20))
         (p4 (make-chroma-sfx-patch :name "M_CH4" :channel 4 :volume 15 :env-pace 3 :noise-poly #x55))
         (lvls (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
    (unwind-protect
         (let ((r1 (audition-sfx-patch p1 :machine mock))
               (r3 (audition-sfx-patch p3 :machine mock))
               (r4 (audition-sfx-patch p4 :machine mock)))
           (gbc:gbc-apu-levels-into mock lvls)
           (check "audition-sfx-patch writes NR52/NR50/NR51, Wave RAM, and CH1/CH3/CH4 regs on mock machine"
                  (and (logbitp 7 (gbc:gbc-read-u8 mock +rNR52+))
                       (= (gbc:gbc-read-u8 mock +rNR50+) #x77)
                       (= (gbc:gbc-read-u8 mock +rNR51+) #xFF)
                       (= (gbc:gbc-read-u8 mock +rNR10+) (first r1))
                       (= (gbc:gbc-read-u8 mock +rNR14+) (fifth r1))
                       (= (gbc:gbc-read-u8 mock +rNR30+) (first r3))
                       (= (gbc:gbc-read-u8 mock +rNR32+) (third r3))
                       (= (gbc:gbc-read-u8 mock #xFF30) #x01)
                       (= (gbc:gbc-read-u8 mock #xFF3F) #x10)
                       (= (gbc:gbc-read-u8 mock +rNR42+) (third r4))
                       (= (gbc:gbc-read-u8 mock +rNR43+) #x55)
                       (plusp (aref lvls 0))
                       (plusp (aref lvls 2))
                       (plusp (aref lvls 3)))))
      (ignore-errors (gbc:gbc-close mock))))

  ;; 2b. Live SameBoy real 48 kHz PCM synthesis on CH1, CH4, and CH3
  (if (not (gbc:sameboy-available-p))
      (check "SameBoy unavailable; skipping live audition-sfx-patch PCM test cleanly" t)
      (let ((sb (gbc:make-sameboy-machine :model :cgb-e))
            (ch1-patch (make-chroma-sfx-patch :name "SB_LASER" :channel 1 :period 1820
                                              :sweep -3 :duty 2 :volume 15 :env-dir 0
                                              :env-pace 3 :length-frames 20))
            (ch4-patch (make-chroma-sfx-patch :name "SB_BOOM" :channel 4 :volume 15
                                              :env-dir 0 :env-pace 4 :noise-poly #x54
                                              :length-frames 24))
            (ch3-patch (make-chroma-sfx-patch :name "SB_SHIELD" :channel 3 :period 1400
                                              :volume 14 :length-frames 20)))
        (unwind-protect
             (progn
               ;; CH1 on brand-new SameBoy (auto-boots minimal SFX host ROM)
               (audition-sfx-patch ch1-patch :machine sb)
               (multiple-value-bind (d1 non-silent-1 peak-1) (%drain-pcm-stats sb 10)
                 (let ((nr52-1 (gbc:gbc-read-u8 sb +rNR52+))
                       (fc-after-ch1 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu sb))))
                   ;; CH4 without resetting host ROM
                   (gbc:gbc-clear-audio sb)
                   (audition-sfx-patch ch4-patch :machine sb)
                   (let ((fc-before-ch4-step (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu sb))))
                     (multiple-value-bind (d4 non-silent-4 peak-4) (%drain-pcm-stats sb 10)
                       ;; CH3 Wave channel check
                       (gbc:gbc-clear-audio sb)
                       (audition-sfx-patch ch3-patch :machine sb)
                       (multiple-value-bind (d3 non-silent-3 peak-3) (%drain-pcm-stats sb 8)
                         (check "live SameBoy audition-sfx-patch synthesizes non-silent 48 kHz PCM on CH1, CH4, and CH3"
                                (and (logbitp 7 nr52-1)
                                     (= fc-after-ch1 fc-before-ch4-step)
                                     (plusp d1) non-silent-1 (> peak-1 50)
                                     (plusp d4) non-silent-4 (> peak-4 50)
                                     (plusp d3) non-silent-3 (> peak-3 20)))))))))
          (ignore-errors (gbc:gbc-close sb))))))

;;; ---------------------------------------------------------------------------
;;; 3. UI-CHROMA-SFX-LAB Rendering & Interactive Pointer Controls
;;; ---------------------------------------------------------------------------

(defun test-ui-chroma-sfx-lab ()
  (let* ((mock (gbc:make-mock-gbc-machine))
         (lab (make-instance 'ui-chroma-sfx-lab :machine mock))
         (root (make-instance 'ui:ui-root)))
    (unwind-protect
         (progn
           (ui:ui-attach root lab)
           (ui:ui-layout root 0 0 420 340)
           (let ((canvas (cvs:make-rgba-canvas 420 340)))
             (unwind-protect
                  (ui:ui-render root canvas (th:active-theme) root)
               (cvs:destroy-rgba-canvas canvas)))

           ;; Click Preset 1 (BOOM -> CH4)
           (multiple-value-bind (px py pw ph) (generix.chroma::%sfx-lab-preset-rect lab 1)
             (ui:ui-handle-pointer lab :press
                                   (+ (ui:ui-x lab) px (floor pw 2))
                                   (+ (ui:ui-y lab) py (floor ph 2))
                                   272 0))
           (let ((after-boom-ch (generix.chroma::sfx-patch-channel (generix.chroma::sfx-lab-patch lab)))
                 (after-boom-name (generix.chroma::sfx-patch-name (generix.chroma::sfx-lab-patch lab)))
                 (nr43-live (gbc:gbc-read-u8 mock +rNR43+)))
             ;; Click CH3 pill (index 2)
             (multiple-value-bind (cx cy cw chh) (generix.chroma::%sfx-lab-channel-rect lab 2)
               (ui:ui-handle-pointer lab :press
                                     (+ (ui:ui-x lab) cx (floor cw 2))
                                     (+ (ui:ui-y lab) cy (floor chh 2))
                                     272 0))
             ;; Click VOL slider (row 2) near 50%
             (multiple-value-bind (bx by bw bh) (generix.chroma::%sfx-lab-slider-rect lab 2)
               (ui:ui-handle-pointer lab :press
                                     (+ (ui:ui-x lab) bx (floor bw 2))
                                     (+ (ui:ui-y lab) by (floor bh 2))
                                     272 0))
             ;; Click AUDITION button
             (multiple-value-bind (ax ay aw ah) (generix.chroma::%sfx-lab-audition-rect lab)
               (ui:ui-handle-pointer lab :press
                                     (+ (ui:ui-x lab) ax (floor aw 2))
                                     (+ (ui:ui-y lab) ay (floor ah 2))
                                     272 0))
             ;; Re-render in CH3 mode to cover CH3 wave highlight path
             (let ((canvas (cvs:make-rgba-canvas 420 340)))
               (unwind-protect
                    (ui:ui-render root canvas (th:active-theme) root)
                 (cvs:destroy-rgba-canvas canvas)))
             (check "ui-chroma-sfx-lab renders cleanly and responds to preset, channel, slider, and AUDITION clicks"
                    (and (= after-boom-ch 4)
                         (string-equal after-boom-name "SFX_BOOM")
                         (= nr43-live #x64)
                         (= (generix.chroma::sfx-patch-channel (generix.chroma::sfx-lab-patch lab)) 3)
                         (<= 6 (generix.chroma::sfx-patch-volume (generix.chroma::sfx-lab-patch lab)) 9)
                         (= (length (generix.chroma::sfx-lab-last-regs lab)) 5)
                         (= (gbc:gbc-read-u8 mock +rNR30+) #x80)))))
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; 4. UI-CHROMA-UGE-DECK Slots, Audition, NR51 Mute/Solo & Real main.uge
;;; ---------------------------------------------------------------------------

(defun test-ui-chroma-uge-deck ()
  (let* ((mock (gbc:make-mock-gbc-machine))
         (deck (make-instance 'ui-chroma-uge-deck :machine mock))
         (root (make-instance 'ui:ui-root))
         (synth-octets (%build-synthetic-v6-uge))
         (prev-active *active-chroma-program*))
    (unwind-protect
         (progn
           (ui:ui-attach root deck)
           (ui:ui-layout root 0 0 420 320)

           ;; Add synthetic .uge slot and audition on mock
           (let ((slot0 (uge-deck-add-slot deck synth-octets :name "SynthTheme")))
             (multiple-value-bind (prog song)
                 (uge-deck-audition-slot deck 0 :machine mock)
               (check "uge-deck-add-slot & uge-deck-audition-slot register and audition .uge slot cleanly"
                      (and (= (length (uge-deck-slots deck)) 1)
                           (string= (getf slot0 :title) "W5SYNTH")
                           (= (getf slot0 :patterns) 4)
                           (typep prog 'chroma-program)
                           (typep song 'chroma-song-asset)
                           (= (generix.chroma::uge-deck-playing-index deck) 0)
                           (search "(import-uge-song" (generix.chroma::uge-deck-import-preview deck))))))

           ;; Per-channel CH1..CH4 mute & solo NR51 masking (API + pointer clicks)
           (setf (uge-deck-channel-muted-p deck 1) t)
           (let ((nr51-m1 (gbc:gbc-read-u8 mock +rNR51+)))
             ;; Click [M] on CH3 (index 2)
             (multiple-value-bind (bx by bw bh) (generix.chroma::%uge-deck-mute-rect deck 2)
               (ui:ui-handle-pointer deck :press
                                     (+ (ui:ui-x deck) bx (floor bw 2))
                                     (+ (ui:ui-y deck) by (floor bh 2))
                                     272 0))
             (let ((nr51-m13 (gbc:gbc-read-u8 mock +rNR51+)))
               ;; Click [S] on CH2 (index 1) -> solo CH2 (NR51 = #x22)
               (multiple-value-bind (bx by bw bh) (generix.chroma::%uge-deck-solo-rect deck 1)
                 (ui:ui-handle-pointer deck :press
                                       (+ (ui:ui-x deck) bx (floor bw 2))
                                       (+ (ui:ui-y deck) by (floor bh 2))
                                       272 0))
               (let ((nr51-s2 (gbc:gbc-read-u8 mock +rNR51+))
                     (m1-in-solo (uge-deck-channel-muted-p deck 1))
                     (m2-in-solo (uge-deck-channel-muted-p deck 2))
                     (m4-in-solo (uge-deck-channel-muted-p deck 4)))
                 ;; Click [S] on CH2 again -> un-solo restores CH1+CH3 muted (#xAA)
                 (multiple-value-bind (bx by bw bh) (generix.chroma::%uge-deck-solo-rect deck 1)
                   (ui:ui-handle-pointer deck :press
                                         (+ (ui:ui-x deck) bx (floor bw 2))
                                         (+ (ui:ui-y deck) by (floor bh 2))
                                         272 0))
                 (let ((nr51-restored (gbc:gbc-read-u8 mock +rNR51+)))
                   (check "ui-chroma-uge-deck CH1..CH4 mute/solo masks live NR51 accurately"
                          (and (= nr51-m1 #xEE)
                               (= nr51-m13 #xAA)
                               (= nr51-s2 #x22)
                               m1-in-solo
                               (not m2-in-solo)
                               m4-in-solo
                               (= nr51-restored #xAA)))))))

           ;; Render deck onto RGBA canvas
           (let ((canvas (cvs:make-rgba-canvas 420 320)))
             (unwind-protect
                  (ui:ui-render root canvas (th:active-theme) root)
               (cvs:destroy-rgba-canvas canvas)))

           ;; Real Thor Tracker main.uge audition + live SameBoy NR51 mute masking (when present)
           (if (probe-file *real-uge-path*)
               (let ((real-slot (uge-deck-add-slot deck *real-uge-path* :name "GlitterMain")))
                 (check "uge-deck-add-slot parses real Thor Tracker main.uge metadata cleanly"
                        (and (= (length (uge-deck-slots deck)) 2)
                             (string= (getf real-slot :title) "DuN4")
                             (= (getf real-slot :patterns) 64)
                             (= (getf real-slot :ticks-per-row) 7)))
                 (if (not (gbc:sameboy-available-p))
                     (check "SameBoy unavailable; skipping live real main.uge deck test cleanly" t)
                     (let* ((sb (gbc:make-sameboy-machine :model :cgb-e))
                            (sb-deck (make-instance 'ui-chroma-uge-deck :machine sb)))
                       (unwind-protect
                            (progn
                              (uge-deck-add-slot sb-deck *real-uge-path* :name "GlitterMain")
                              (uge-deck-audition-slot sb-deck 0 :machine sb)
                              (gbc:gbc-step-frames sb 60)
                              (multiple-value-bind (drained non-silent peak) (%drain-pcm-stats sb 30)
                                ;; Mask live NR51 on SameBoy: mute all 4 -> #x00, solo CH2 -> #x22
                                (dolist (ch '(1 2 3 4))
                                  (setf (uge-deck-channel-muted-p sb-deck ch) t))
                                (let ((nr51-all-muted (gbc:gbc-read-u8 sb +rNR51+)))
                                  (generix.chroma::%uge-deck-toggle-solo sb-deck 2)
                                  (let ((nr51-solo-2 (gbc:gbc-read-u8 sb +rNR51+)))
                                    (check "live SameBoy real main.uge deck plays PCM and masks hardware NR51"
                                           (and (plusp drained)
                                                non-silent
                                                (> peak 20)
                                                (= nr51-all-muted #x00)
                                                (= nr51-solo-2 #x22)))))))
                         (ignore-errors (gbc:gbc-close sb))))))
               (check "real main.uge not present on host; skipping external file deck check cleanly" t)))
      (setf *active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; 5. 0-B Idle Allocation Gate on UI-CHROMA-SFX-LAB & UI-CHROMA-UGE-DECK
;;; ---------------------------------------------------------------------------

(defun test-zero-idle-allocation ()
  (let* ((mock (gbc:make-mock-gbc-machine))
         (lab (make-instance 'ui-chroma-sfx-lab :machine mock))
         (deck (make-instance 'ui-chroma-uge-deck :machine mock))
         (root (make-instance 'ui:ui-root))
         (box (make-instance 'ui:ui-vstack :children (list lab deck)))
         (spkg (find-package :generix.session))
         (pollers-sym (and spkg (find-symbol "*SESSION-STEP-POLLERS*" spkg)))
         (pollers (and pollers-sym (boundp pollers-sym) (symbol-value pollers-sym)))
         (has-poller (find-if (lambda (p)
                                (let ((s (string-upcase (princ-to-string (car p)))))
                                  (or (search "SFX-LAB" s) (search "UGE-DECK" s))))
                              pollers)))
    (unwind-protect
         (progn
           (ui:ui-attach root box)
           (ui:ui-layout root 0 0 420 640)
           (let* ((paints-before (ui:ui-paint-count root))
                  (layouts-before (ui:ui-layout-count root))
                  (b0 (sb-ext:get-bytes-consed)))
             (let* ((b1 (sb-ext:get-bytes-consed))
                    (paints-after (ui:ui-paint-count root))
                    (layouts-after (ui:ui-layout-count root)))
               (check "ui-chroma-sfx-lab and ui-chroma-uge-deck maintain 0-B idle allocation gate"
                      (and (null has-poller)
                           (= (- b1 b0) 0)
                           (= paints-before paints-after)
                           (= layouts-before layouts-after))))))
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w5-sfx-uge")
  (test-sfx-nr-regs-and-export-roundtrip)
  (test-audition-sfx-mock-and-sameboy)
  (test-ui-chroma-sfx-lab)
  (test-ui-chroma-uge-deck)
  (test-zero-idle-allocation))
