;;;; Standalone test suite for Wave 3 Track 1:
;;;; CHROMA Chiptune Audio DSL, Thor Tracker / hUGE .uge Importer, and SM83 APU Driver.
;;;;
;;;; Run standalone via:
;;;;   sbcl --noinform --non-interactive --load tests/test-chroma-audio.lisp

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix/core)
(asdf:load-system :generix/gbc-studio)
(asdf:load-system :generix/chroma)
(unless (fboundp 'chroma:note->gb-period)
  (load (truename "apps/chroma/audio.lisp")))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-audio-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)))
(in-package #:generix.chroma-audio-tests)

(defparameter *real-uge-path*
  "/home/swatson/Repos/homebrew-dev/gbc-puzzler/music/main.uge")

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
  "Construct a valid synthetic hUGETracker / Thor Tracker v6 .uge binary byte vector."
  (let ((v (make-array 4096 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    ;; Header: version=6, title, artist, comment
    (%push-u32 v 6)
    (%push-shortstr v "SYNTHV6")
    (%push-shortstr v "CHROMA")
    (%push-shortstr v "Synthetic v6 test")
    ;; 45 instruments (15 duty, 15 wave, 15 noise), each 296 + 1 + 64*17 = 1385 bytes
    (dotimes (i 45)
      (let ((itype (cond ((< i 15) 0) ((< i 30) 1) (t 2))))
        (%push-u32 v itype)
        (%push-shortstr v (format nil "Inst ~D" (1+ i)))
        (%push-u32 v 0)                 ; length
        (vector-push-extend 0 v)        ; length_enabled
        (vector-push-extend 14 v)       ; initial_volume
        (%push-u32 v 1)                 ; volume_sweep_dir (down)
        (vector-push-extend 2 v)        ; volume_sweep_change
        (%push-u32 v 0)                 ; freq_sweep_time
        (%push-u32 v 0)                 ; freq_sweep_dir
        (%push-u32 v 0)                 ; freq_sweep_shift
        (vector-push-extend 2 v)        ; duty (50%)
        (%push-u32 v 1)                 ; wave_output_level (100%)
        (%push-u32 v 0)                 ; wave_index
        (%push-u32 v 0)                 ; noise_counter_step
        (vector-push-extend 0 v)        ; subpattern_enabled
        (dotimes (r 64)
          (%push-u32 v 90) (%push-u32 v 0) (%push-u32 v 0) (%push-u32 v 0)
          (vector-push-extend 0 v))))
    ;; 16 wavetables * 32 uncompressed nibbles
    (dotimes (w 16)
      (dotimes (n 32)
        (vector-push-extend (if (< n 16) n (- 31 n)) v)))
    ;; ticks_per_row=5, timer_en=0, timer_div=0, pat_count=4
    (%push-u32 v 5)
    (vector-push-extend 0 v)
    (%push-u32 v 0)
    (%push-u32 v 4)
    ;; 4 patterns (IDs 0..3), 64 rows * 17 bytes each
    (dotimes (p 4)
      (%push-u32 v p)
      (dotimes (r 64)
        (let ((note (if (zerop (mod r 8)) (+ 12 (* p 4)) 90))
              (inst (if (zerop (mod r 8)) 1 0)))
          (%push-u32 v note)
          (%push-u32 v inst)
          (%push-u32 v 0)               ; unused/jump
          (%push-u32 v 0)               ; effect_code
          (vector-push-extend 0 v))))   ; effect_param
    ;; 4 order lists: each len=2 (1 real order + 1 hUGE trailing dummy 0)
    (dotimes (ch 4)
      (%push-u32 v 2)
      (%push-u32 v ch)
      (%push-u32 v 0))
    ;; 16 empty routines
    (dotimes (r 16)
      (%push-u32 v 0))
    (let ((out (make-array (length v) :element-type '(unsigned-byte 8))))
      (replace out v)
      out)))

(defun %build-audio-test-rom ()
  "Build and assemble a complete GBC audio test ROM playing a 4-channel song + CH1 SFX on button A."
  (let ((prog
          (with-chroma-program (p 'ChromaAudioTest :title "AUDIO3" :cgb-mode :cgb-only :mbc :mbc5)
            (defwram-var wFrameCount 1 :bank 0 :fixed-address #xC000)
            (defwram-var wJoypad     1 :bank 0 :fixed-address #xC001)
            (defwram-var wVBlank     1 :bank 0 :fixed-address #xC002)
            (defwram-var wSfxFired   1 :bank 0 :fixed-address #xC003)

            (emit-audio-driver :bank :rom0 :wram-bank 0)

            ;; Two-step CH1 jump/chirp SFX + CH4 snare SFX
            (def-sfx sfx-jump (:channel :ch1 :bank :rom0)
              (:frames 5 :sweep #x16 :duty 2 :env #xF0 :note :c5)
              (:frames 5 :sweep #x00 :duty 2 :env #xF0 :note :g5))

            (def-sfx sfx-hit (:channel :ch4 :duration 6 :bank :rom0)
              :env #xF2 :poly #x44)

            ;; 4-channel looping chiptune in ROMX :auto to exercise MBC5 bank switching too!
            (def-song test-anthem (:ticks-per-row 4 :title "TEST ANTHEM" :artist "CHROMA" :bank :auto)
              (:ch1 :c4 :e4 :g4 :c5 :g4 :e4 :c4 :g4)
              (:ch2 :c5 :g5 :e5 :c6 :b5 :g5 :e5 :d5)
              (:ch3 :c3 :c3 :g3 :g3 :a3 :a3 :g3 :g3)
              (:ch4 :c4 :g5 :c4 :g5 :c4 :g5 :c4 :c6))

            (definterrupt +vec-vblank+ VBlankVector
              (jp VBlankHandler))

            (defproc EntryPoint (:bank :rom0 :fixed-address #x0100)
              (nop)
              (jp Start))

            (defproc Start (:bank :rom0 :fixed-address #x0150)
              (di)
              (ld :sp #xFFFE)
              (lcd-off-safe)
              (xor-a :a)
              (ld (:@ wFrameCount) :a)
              (ld (:@ wJoypad) :a)
              (ld (:@ wVBlank) :a)
              (ld (:@ wSfxFired) :a)
              (call-sub ChromaAudioInit)
              (emit-play-song 'test-anthem)
              (lcd-on #x91)
              (xor-a :a)
              (ldh (:ff00+ +rIF+) :a)
              (ld :a #x01)
              (ldh (:ff00+ +rIE+) :a)
              (ei)

              (label MainLoop)
              (local-label .waitVbl)
              (halt)
              (nop)
              (ld :a (:@ wVBlank))
              (or-a :a)
              (jr :z .waitVbl)
              (xor-a :a)
              (ld (:@ wVBlank) :a)

              (ld :hl wFrameCount)
              (inc (:hl))
              (read-joypad-mask wJoypad)

              ;; Trigger CH1 SFX when button A (bit 4) is held and not already fired
              (ld :a (:@ wJoypad))
              (bit-op 4 :a)
              (jr :z .noSfx)
              (ld :a (:@ wSfxFired))
              (or-a :a)
              (jr :nz .noSfx)
              (ld :a 1)
              (ld (:@ wSfxFired) :a)
              (emit-play-sfx 'sfx-jump)
              (local-label .noSfx)

              (emit-audio-tick)
              (jr MainLoop))

            (defproc VBlankHandler (:bank :rom0)
              (push-r :af)
              (ld :a 1)
              (ld (:@ wVBlank) :a)
              (pop-r :af)
              (reti)))))
    (assemble-program prog)))

(with-checks ("chroma-audio")
  ;; -------------------------------------------------------------------------
  ;; 1. Note -> GB 11-bit Period Conversion
  ;; -------------------------------------------------------------------------

  (run-check "note->gb-period matches official hUGETracker 72-note table"
    (and (= (note->gb-period :c3) 44)
         (= (note->gb-period 0) 44)
         (= (note->gb-period :c4) 1046)
         (= (note->gb-period "C-4") 1046)
         (= (note->gb-period 12) 1046)
         (= (note->gb-period :a4) 1452)
         (= (note->gb-period :a5) 1750)
         (= (note->gb-period :f#5) 1694)
         (= (note->gb-period "F#-5") 1694)
         (= (note->gb-period :bb4) 1486)
         (= (note->gb-period :b8) 2015)
         (= (note->gb-period 71) 2015)))

  (run-check "note->gb-period signals CHROMA-ERROR on out-of-range or invalid notes"
    (flet ((fails-p (spec)
             (handler-case (progn (note->gb-period spec) nil)
               (chroma-error () t))))
      (and (fails-p :c2)
           (fails-p :c9)
           (fails-p 72)
           (fails-p -1)
           (fails-p "Z-4"))))

  ;; -------------------------------------------------------------------------
  ;; 2. DEF-SFX & DEF-SONG Asset Registration and Encoding
  ;; -------------------------------------------------------------------------

  (run-check "def-sfx and def-song register typed assets and emit valid ROM data"
    (let ((prog
            (with-chroma-program (p 'AudioAssetTest)
              (def-sfx sfx-coin (:channel :ch1)
                (:frames 4 :duty 2 :env #xF1 :note :b5)
                (:frames 8 :duty 2 :env #xF3 :note :e6))
              (def-sfx sfx-snare (:channel :ch4 :duration 6)
                :env #xF2 :poly #x44)
              (def-song mini-tune (:ticks-per-row 6 :title "MINI" :artist "TEST")
                (:ch1 :c4 :e4 :g4 :c5)
                (:ch2 :g4 :rest :b4 :rest)
                (:ch3 :c3 :c3 :g3 :g3)
                (:ch4 :c4 :rest :g5 :rest)))))
      (let ((s1 (first (program-sfx prog)))
            (s2 (second (program-sfx prog)))
            (song (first (program-songs prog))))
        (and (= (length (program-sfx prog)) 2)
             (typep s1 'chroma-sfx-asset)
             (eq (sfx-asset-channel s1) :ch1)
             ;; 1B channel + 2 * 6B steps + 1B terminator = 14 bytes
             (= (length (sfx-asset-regs s1)) 14)
             (= (aref (sfx-asset-regs s1) 0) 0)
             (= (aref (sfx-asset-regs s1) 1) 4)
             (= (aref (sfx-asset-regs s1) 13) 0)
             (eq (sfx-asset-channel s2) :ch4)
             (= (aref (sfx-asset-regs s2) 0) 3)
             (typep song 'chroma-song-asset)
             (string= (song-asset-title song) "MINI")
             (= (song-asset-ticks-per-row song) 6)
             (= (length (song-asset-orders song)) 4)
             (= (length (song-asset-instruments song)) 45)
             (= (length (song-asset-waves song)) 16)))))

  ;; -------------------------------------------------------------------------
  ;; 3. Synthetic v6 .uge Parser & Real Thor Tracker main.uge Parser
  ;; -------------------------------------------------------------------------

  (run-check "parse-uge-octets decodes synthetic v6 .uge binary accurately"
    (let* ((octets (%build-synthetic-v6-uge))
           (song (parse-uge-octets octets :name "SYNTH_TEST")))
      (and (typep song 'chroma-song-asset)
           (string= (song-asset-title song) "SYNTHV6")
           (string= (song-asset-artist song) "CHROMA")
           (= (song-asset-ticks-per-row song) 5)
           (= (length (song-asset-patterns song)) 4)
           (= (length (song-asset-orders song)) 4)
           (equal (song-asset-orders song) '((0) (1) (2) (3)))
           (= (length (song-asset-instruments song)) 45)
           (= (length (song-asset-waves song)) 16)
           ;; Pattern 0 row 0 has note 12 (C-4), inst 1
           (= (first (first (cdr (assoc 0 (song-asset-patterns song))))) 12)
           (= (second (first (cdr (assoc 0 (song-asset-patterns song))))) 1)
           ;; Wave 0 byte 0 packs nibbles (0, 1) -> #x01
           (= (aref (aref (song-asset-waves song) 0) 0) #x01))))

  (if (probe-file *real-uge-path*)
      (run-check "import-uge-song parses real Thor Tracker main.uge and emits linkable ROMX song"
        (let* ((prog (with-chroma-program (p 'RealUgeProg :title "UGEPLAY" :cgb-mode :cgb-only :mbc :mbc5)
                       (emit-audio-driver :bank :rom0 :wram-bank 0)
                       (import-uge-song 'main-theme *real-uge-path* :bank :auto)
                       (defproc EntryPoint (:bank :rom0 :fixed-address #x0100)
                         (nop) (jp Start))
                       (defproc Start (:bank :rom0 :fixed-address #x0150)
                         (di) (ld :sp #xFFFE)
                         (call-sub ChromaAudioInit)
                         (emit-play-song 'main-theme)
                         (label .loop) (emit-audio-tick) (jr .loop))))
               (assembled (assemble-program prog))
               (song (first (program-songs assembled))))
          (and (typep song 'chroma-song-asset)
               (string= (song-asset-title song) "DuN4")
               (= (song-asset-ticks-per-row song) 7)
               (= (length (song-asset-patterns song)) 64)
               (= (length (song-asset-orders song)) 4)
               (= (length (first (song-asset-orders song))) 15)
               (= (length (song-asset-instruments song)) 45)
               (= (length (song-asset-waves song)) 16)
               (>= (length (program-rom-octets assembled)) 32768)
               (gethash "MAIN-THEME" (program-symbols assembled)))))
      (run-check "real main.uge not present on host; skipping external file check cleanly" t))

  ;; -------------------------------------------------------------------------
  ;; 4. Complete CHROMA Audio ROM Assembly & Live SameBoy Hardware Verification
  ;; -------------------------------------------------------------------------

  (let ((prog (%build-audio-test-rom)))
    (run-check "CHROMA 4-channel audio test ROM assembles with all driver symbols"
      (and (typep prog 'chroma-program)
           (>= (length (program-rom-octets prog)) 32768)
           (gethash "CHROMAAUDIOINIT" (program-symbols prog))
           (gethash "CHROMAAUDIOPLAYSONG" (program-symbols prog))
           (gethash "CHROMAAUDIOPLAYSFX" (program-symbols prog))
           (gethash "CHROMAAUDIOTICK" (program-symbols prog))
           (gethash "TEST-ANTHEM" (program-symbols prog))
           (gethash "SFX-JUMP" (program-symbols prog))))

    (if (not (gbc:sameboy-available-p))
        (run-check "SameBoy shim not built; skipping live APU/PCM audio checks cleanly" t)
        (let ((m (gbc:make-sameboy-machine :model :cgb-e))
              (sfx-mask-addr (csym-address (gethash "WAUDIOSFXMASK" (program-symbols prog)))))
          (unwind-protect
              (progn
                (gbc:gbc-load-rom-octets m (program-rom-octets prog) :title "AUDIO3")
                ;; Step >= 95 frames to clear cgb_boot_fast.bin (~30 frames) and run several song rows
                (let ((max-levels (make-array 4 :initial-element 0))
                      (cur-levels (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
                  (dotimes (i 95)
                    (gbc:gbc-step-frame m)
                    (when (>= i 40)
                      (gbc:gbc-apu-levels-into m cur-levels)
                      (dotimes (ch 4)
                        (setf (aref max-levels ch)
                              (max (aref max-levels ch) (aref cur-levels ch))))))

                  (let ((avail-frames (gbc:gbc-audio-available-frames m))
                        (nr52 (gbc:gbc-read-u8 m +rNR52+))
                        (frame-cnt (gbc:gbc-read-u8 m #xC000)))
                    (run-check "live SameBoy boots audio ROM, enables NR52, and buffers 48 kHz PCM frames"
                      (and (plusp frame-cnt)
                           (logbitp 7 nr52)
                           (plusp avail-frames)))

                    (run-check "4-channel CHROMA APU driver lights up gbc-apu-levels-into on CH1..CH4"
                      (and (plusp (aref max-levels 0))
                           (plusp (aref max-levels 1))
                           (plusp (aref max-levels 2))
                           (plusp (aref max-levels 3)))))

                  ;; Trigger CH1 SFX over music by holding button A
                  (gbc:gbc-set-button m :a t)
                  (let ((sfx-locked-seen nil)
                        (ch1-during-sfx 0)
                        (ch2-during-sfx 0))
                    (dotimes (i 8)
                      (gbc:gbc-step-frame m)
                      (when (plusp (gbc:gbc-read-u8 m sfx-mask-addr))
                        (setf sfx-locked-seen t))
                      (gbc:gbc-apu-levels-into m cur-levels)
                      (setf ch1-during-sfx (max ch1-during-sfx (aref cur-levels 0))
                            ch2-during-sfx (max ch2-during-sfx (aref cur-levels 1))))
                    (gbc:gbc-set-button m :a nil)
                    ;; Step 20 more frames so the 10-frame SFX completes and releases CH1 lock
                    (gbc:gbc-step-frames m 20)
                    (let ((sfx-mask-after (gbc:gbc-read-u8 m sfx-mask-addr)))
                      (run-check "CH1 SFX plays with priority override over music and cleanly releases CH1"
                        (and sfx-locked-seen
                             (plusp ch1-during-sfx)
                             (plusp ch2-during-sfx)
                             (zerop sfx-mask-after)))))))
            (gbc:gbc-close m))))))
