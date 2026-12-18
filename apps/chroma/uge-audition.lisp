;;;; CHROMA Wave 4 Track 1: Thor Tracker / hUGE .uge Audition ROM Builder
;;;; and CHROMA Studio Audition Loader.
;;;;
;;;; Compiles any Thor Tracker / hUGETracker .uge (v5/v6) song file or raw
;;;; binary octet vector into a standalone playable Game Boy Color ROM that:
;;;;   - Initializes the GBC 4-channel APU via ChromaAudioInit
;;;;   - Starts the imported song in MBC5 ROMX via ChromaAudioPlaySong
;;;;   - Ticks ChromaAudioTick every VBlank (HALT-paced 60 Hz)
;;;;   - Renders a crisp CGB studio backdrop and restarts playback on Start
;;;;
;;;; Exported entrypoints:
;;;;   - BUILD-UGE-AUDITION-ROM (path-or-octets &key (title "UGEPLAY"))
;;;;       -> (values rom-octets program song-asset)
;;;;   - AUDITION-UGE-IN-STUDIO (path &key machine)
;;;;       -> (values program song-asset)

(in-package #:generix.chroma)

(defun %sanitize-audition-rom-title (title &optional (default "UGEPLAY"))
  "Normalize TITLE to uppercase printable ASCII (<= 11 chars for CGB headers)."
  (let* ((raw (cond
                ((stringp title) title)
                ((symbolp title) (symbol-name title))
                (t default)))
         (clean (with-output-to-string (out)
                  (loop for ch across (string-upcase raw)
                        for code = (char-code ch)
                        when (<= #x20 code #x5F)
                          do (write-char ch out))))
         (trimmed (string-trim '(#\Space) clean)))
    (if (zerop (length trimmed))
        default
        (subseq trimmed 0 (min 11 (length trimmed))))))

(defun %load-uge-song-source (path-or-octets &key (song-name "AUDITIONSONG"))
  "Resolve PATH-OR-OCTETS (pathname, string path, octet vector, or CHROMA-SONG-ASSET)
into a CHROMA-SONG-ASSET ready for ROM emission."
  (cond
    ((typep path-or-octets 'chroma-song-asset)
     path-or-octets)
    ((or (pathnamep path-or-octets) (stringp path-or-octets))
     (let* ((tru (or (probe-file path-or-octets)
                     (error 'chroma-error
                            :format-control "UGE song file not found: ~A"
                            :format-arguments (list path-or-octets))))
            (octets (with-open-file (in tru :element-type '(unsigned-byte 8))
                      (let ((buf (make-array (file-length in)
                                             :element-type '(unsigned-byte 8))))
                        (read-sequence buf in)
                        buf))))
       (parse-uge-octets octets :name song-name)))
    ((vectorp path-or-octets)
     (parse-uge-octets path-or-octets :name song-name))
    (t
     (error 'chroma-error
            :format-control "Expected .uge file path, octet vector, or CHROMA-SONG-ASSET, got ~S."
            :format-arguments (list path-or-octets)))))

(defun build-uge-audition-rom (path-or-octets &key (title "UGEPLAY"))
  "Compile a Thor Tracker / hUGETracker .uge v5/v6 file or octet vector into a
complete playable Game Boy Color ROM that initializes the APU, starts the
imported song, and calls ChromaAudioTick every VBlank.
Returns (values rom-octets program song-asset)."
  (let* ((song (%load-uge-song-source path-or-octets :song-name "AUDITIONSONG"))
         (song-label (song-asset-label song))
         (rom-title (%sanitize-audition-rom-title title "UGEPLAY"))
         (prog
           (with-chroma-program (p 'UgeAudition
                                   :title rom-title
                                   :cgb-mode :cgb-only
                                   :mbc :mbc5
                                   :ram-size 0)
             ;; Fixed WRAM0 status counters ($C000..$C003)
             (defwram-var wFrameCount 1 :bank 0 :fixed-address #xC000)
             (defwram-var wVBlankFlag 1 :bank 0 :fixed-address #xC001)
             (defwram-var wJoypad     1 :bank 0 :fixed-address #xC002)
             (defwram-var wPrevJoypad 1 :bank 0 :fixed-address #xC003)

             ;; 4-channel pure-SM83 APU music driver & imported .uge song tables
             (emit-audio-driver :bank :rom0 :wram-bank 0)
             (%emit-song-rom-tables song :bank :auto)

             ;; VBlank interrupt vector ($0040) & cartridge entry ($0100)
             (definterrupt +vec-vblank+ VBlankVector
               (jp VBlankHandler))

             (defproc EntryPoint (:bank :rom0 :fixed-address #x0100)
               (nop)
               (jp Start))

             ;; Boot & hardware initialization ($0150)
             (defproc Start (:bank :rom0 :fixed-address #x0150)
               (di)
               (ld :sp #xFFFE)
               (lcd-off-safe)

               (xor-a :a)
               (ldh (:ff00+ +rSCX+) :a)
               (ldh (:ff00+ +rSCY+) :a)
               (ldh (:ff00+ +rVBK+) :a)

               ;; Initialize MBC5 ROMX bank 1
               (ld :a 1)
               (ld (:@ +mbc5-rom-bank-lo+) :a)

               ;; Clear WRAM0 ($C000..$C0FF) & OAM ($FE00..$FE9F)
               (fill-bytes +wram0-base+ 0 256)
               (fill-bytes +oam-base+ 0 160)

               ;; Load DMG fallback + CGB studio backdrop palettes
               (ld :a #xE4)
               (ldh (:ff00+ +rBGP+) :a)
               (ldh (:ff00+ +rOBP0+) :a)
               (ldh (:ff00+ +rOBP1+) :a)
               (load-cgb-bg-palettes AuditionBgPalettes 64)

               ;; Upload 4 8x8 tiles (64 bytes) to VRAM bank 0 ($8000)
               (xor-a :a)
               (ldh (:ff00+ +rVBK+) :a)
               (copy-bytes AuditionTiles +vram-tiles+ 64)

               ;; Build 32x32 BG tilemap: grid floor + border + center music bar
               (fill-bytes +vram-map0+ 0 1024)
               (fill-bytes +vram-map0+ 1 20)
               (fill-bytes (+ +vram-map0+ (* 17 32)) 1 20)
               (fill-bytes (+ +vram-map0+ (* 6 32) 2) 2 16)
               (fill-bytes (+ +vram-map0+ (* 11 32) 2) 2 16)
               ;; Center 4 channel note emblems on row 8 (cols 6, 8, 10, 12)
               (ld :a 3)
               (ld (:@ (+ +vram-map0+ (* 8 32) 6)) :a)
               (ld (:@ (+ +vram-map0+ (* 8 32) 8)) :a)
               (ld (:@ (+ +vram-map0+ (* 8 32) 10)) :a)
               (ld (:@ (+ +vram-map0+ (* 8 32) 12)) :a)

               ;; Populate CGB VRAM bank 1 BG attributes
               (ld :a 1)
               (ldh (:ff00+ +rVBK+) :a)
               (fill-bytes +vram-map0+ 0 1024)
               (fill-bytes +vram-map0+ 1 20)
               (fill-bytes (+ +vram-map0+ (* 17 32)) 1 20)
               (fill-bytes (+ +vram-map0+ (* 6 32) 2) 2 16)
               (fill-bytes (+ +vram-map0+ (* 11 32) 2) 2 16)
               (ld :a 3)
               (ld (:@ (+ +vram-map0+ (* 8 32) 6)) :a)
               (ld :a 4)
               (ld (:@ (+ +vram-map0+ (* 8 32) 8)) :a)
               (ld :a 5)
               (ld (:@ (+ +vram-map0+ (* 8 32) 10)) :a)
               (ld :a 6)
               (ld (:@ (+ +vram-map0+ (* 8 32) 12)) :a)
               (xor-a :a)
               (ldh (:ff00+ +rVBK+) :a)

               ;; Initialize 4-channel GBC APU & start imported .uge song (after WRAM clear!)
               (call-sub ChromaAudioInit)
               (emit-play-song song-label)

               ;; Enable LCD ($91: LCD on | BG tiles $8000 | BG on) & VBlank IRQ
               (lcd-on #x91)
               (xor-a :a)
               (ldh (:ff00+ +rIF+) :a)
               (ld :a #x01)
               (ldh (:ff00+ +rIE+) :a)
               (ei)
               (jp MainLoop))

             ;; HALT-paced 60 Hz main loop ticking ChromaAudioTick every VBlank
             (defproc MainLoop (:bank :rom0)
               (label .waitVbl)
               (halt)
               (nop)
               (ld :a (:@ wVBlankFlag))
               (or-a :a)
               (jr :z .waitVbl)
               (xor-a :a)
               (ld (:@ wVBlankFlag) :a)

               ;; Advance frame counter at $C000
               (ld :hl wFrameCount)
               (inc (:hl))

               ;; Read joypad; pressing Start (bit 7) restarts the audition song
               (ld :a (:@ wJoypad))
               (ld (:@ wPrevJoypad) :a)
               (read-joypad-mask wJoypad)
               (ld :a (:@ wPrevJoypad))
               (cpl)
               (ld :b :a)
               (ld :a (:@ wJoypad))
               (and-a :b)
               (bit-op 7 :a)
               (jr :z .noRestart)
               (emit-play-song song-label)
               (local-label .noRestart)

               ;; Drive 4-channel APU music sequencer
               (emit-audio-tick)
               (jp MainLoop))

             (defproc VBlankHandler (:bank :rom0)
               (with-saved-regs (:af)
                 (ld :a 1)
                 (ld (:@ wVBlankFlag) :a))
               (reti))

             ;; Crisp CGB studio backdrop tiles & palettes
             (deftileset 'AuditionTiles
               '(;; Tile 0: subtle dark studio grid
                 ("........"
                  ".1......"
                  "........"
                  "........"
                  "....1..."
                  "........"
                  "........"
                  "........")
                 ;; Tile 1: beveled top/bottom frame bar
                 ("33333333"
                  "11111111"
                  "22222222"
                  "22222222"
                  "22222222"
                  "22222222"
                  "11111111"
                  "33333333")
                 ;; Tile 2: equalizer waveform rail
                 ("........"
                  "11111111"
                  "..22..22"
                  ".2332233"
                  ".2332233"
                  "..22..22"
                  "11111111"
                  "........")
                 ;; Tile 3: eighth-note channel emblem
                 ("...2222."
                  "...2112."
                  "...2..2."
                  "...2..2."
                  ".222..2."
                  "2112.22."
                  "2112.21."
                  ".22...2."))
               :bank :rom0)

             (defpalette 'AuditionBgPalettes :bg 0
               '("#141828" "#242C44" "#485C84" "#0C101C"   ; BG0: Studio slate
                 "#141828" "#38C8F8" "#1C6890" "#0C1828"   ; BG1: Cyan frame
                 "#141828" "#506898" "#88B8F8" "#D8F0FF"   ; BG2: Equalizer rail
                 "#141828" "#FFF0A8" "#F8C838" "#483008"   ; BG3: CH1 pulse gold
                 "#141828" "#E0F8FF" "#38D0F8" "#0C3850"   ; BG4: CH2 pulse cyan
                 "#141828" "#E0FFE8" "#40E070" "#104020"   ; BG5: CH3 wave emerald
                 "#141828" "#FFE0F8" "#E060D8" "#401038"   ; BG6: CH4 noise magenta
                 "#141828" "#F0F0F8" "#A0A8B8" "#202430")  ; BG7: Silver
               :bank :rom0)))
         (assembled (assemble-program prog)))
    (values (program-rom-octets assembled) assembled song)))

(defun audition-uge-in-studio (path &key machine)
  "Build a playable GBC audition ROM from the Thor Tracker / hUGE .uge file at
PATH (or raw octet vector) and load it directly into MACHINE (or the active
CHROMA Studio machine). Returns (values program song-asset)."
  (multiple-value-bind (rom-octets prog song)
      (build-uge-audition-rom path)
    (let* ((st (%resolve-target-studio))
           (m (%resolve-target-machine :machine machine :studio st :error-p t)))
      (gbc:gbc-load-rom-octets m rom-octets :title (program-title prog))
      (when (program-symbol-table prog)
        (setf (gbc:gbc-symbol-table m) (program-symbol-table prog)))
      (when (fboundp 'gbc:gbc-clear-audio)
        (ignore-errors (gbc:gbc-clear-audio m)))
      (setf *active-chroma-program* prog)
      (when (and st (fboundp 'gbc:studio-machine) (eq m (gbc:studio-machine st)))
        (%refresh-studio-ui
         st
         (format nil "Auditioning .uge: ~A (~D patterns, TPR ~D)"
                 (song-asset-title song)
                 (length (song-asset-patterns song))
                 (song-asset-ticks-per-row song))))
      (values prog song))))
