;;;; CHROMA Wave 8 Track 2: Starter Cart Scaffolds & Visual ROM Bank Map.
;;;;
;;;; Provides:
;;;;   - *CHROMA-SCAFFOLD-TEMPLATES*: metadata for :SPACE-TRADERS, :SHMUP, :TOPDOWN
;;;;   - CHROMA-GENERATE-SCAFFOLD: generates complete, compilable single-file
;;;;     .chroma.lisp starter cartridges using real CHROMA macros/DSL
;;;;   - CHROMA-CREATE-SCAFFOLD-PROJECT: atomic file write + optional compile & load
;;;;   - CHROMA-COMPUTE-BANK-MAP: per-bank 16 KiB usage & segment layout from a
;;;;     compiled CHROMA-PROGRAM or raw ROM bytes + optional CDL flags

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Scaffold Template Registry & Identifier Helpers
;;; ---------------------------------------------------------------------------

(defparameter *chroma-scaffold-templates*
  (list
   (list :key :space-traders
         :label "Space Traders"
         :description "Space-Traders / Drug-Wars x Shmup hybrid with WRAM commodity economy table, credits/cargo/hull, starship & crate tiles, and CGB terminal palettes."
         :default-title "SPACETRADER")
   (list :key :shmup
         :label "Scrolling Shmup"
         :description "Horizontal scrolling shoot-em-up starter with ship & enemy tiles, CH1 laser SFX, GOAL drone entity pool, SCX scroll, and joypad controls."
         :default-title "STARSHMUP")
   (list :key :topdown
         :label "Top-Down RPG"
         :description "Layer 3 top-down adventure room starter with 20x18 tilemap, '#' solid collision, villager dialog trigger, hero/slime tiles, and CGB palettes."
         :default-title "TOPDOWNRPG"))
  "Built-in CHROMA starter cartridge scaffold descriptors.")

(defun %scaf-find-template (template-key)
  (let* ((kw (if (keywordp template-key)
                 template-key
                 (intern (string-upcase (normalize-symbol-name template-key)) :keyword)))
         (hit (find kw *chroma-scaffold-templates* :key (lambda (e) (getf e :key)))))
    (unless hit
      (error 'chroma-error
             :format-control "Unknown CHROMA scaffold template ~S (expected :space-traders, :shmup, or :topdown)."
             :format-arguments (list template-key)))
    hit))

(defun %scaf-sanitize-prog-name (raw default)
  (let* ((s (string-trim '(#\Space #\Tab #\Return #\Newline)
                         (cond
                           ((null raw) "")
                           ((symbolp raw) (symbol-name raw))
                           ((stringp raw) raw)
                           (t (princ-to-string raw)))))
         (clean (with-output-to-string (out)
                  (loop for ch across (string-downcase s)
                        do (cond
                             ((or (alpha-char-p ch) (digit-char-p ch)
                                  (char= ch #\-) (char= ch #\_))
                              (write-char ch out))
                             ((char= ch #\Space)
                              (write-char #\- out)))))))
    (cond
      ((zerop (length clean)) default)
      ((digit-char-p (char clean 0)) (concatenate 'string "cart-" clean))
      (t clean))))

(defun %scaf-sanitize-rom-title (raw default)
  (let* ((s (cond
              ((null raw) "")
              ((symbolp raw) (symbol-name raw))
              ((stringp raw) raw)
              (t (princ-to-string raw))))
         (clean (with-output-to-string (out)
                  (loop for ch across (string-upcase s)
                        for code = (char-code ch)
                        when (<= #x20 code #x5F)
                          do (write-char ch out))))
         (trimmed (string-trim '(#\Space) clean)))
    (if (zerop (length trimmed))
        default
        (subseq trimmed 0 (min 11 (length trimmed))))))

;;; ---------------------------------------------------------------------------
;;; 2. Starter Scaffold Generators (:SPACE-TRADERS, :SHMUP, :TOPDOWN)
;;; ---------------------------------------------------------------------------

(defun %scaffold-space-traders (prog-name rom-title)
  (format nil ";;;; CHROMA Starter Cart — Space Traders (~A)
;;;; Hybrid Space-Traders / Drug-Wars economy + starship HUD starter.
;;;; Live-editable in Generix GBC Studio:
;;;;   - MAKE -> DATA: inspect & nudge live WRAM `commodities` at $C200
;;;;   - MAKE -> PAL/SPR: live-edit terminal palettes, starship & crate tiles

(in-package #:generix.chroma)

(defchroma-program ~A
    (:title ~S :cgb-mode :cgb-only :mbc :mbc5 :ram-size 0)

  ;; -------------------------------------------------------------------------
  ;; 1. Typed WRAM State & Live Economy Commodity Table ($C200)
  ;; -------------------------------------------------------------------------
  (defwram trader-game (:bank 0 :fixed-address #xC000)
    (frame       :u8 :init 0)
    (joypad      :u8 :init 0)
    (prev-joypad :u8 :init 0)
    (vblank-flag :u8 :init 0)
    (sector      :u8 :init 1))

  (defwram trader-player (:bank 0)
    (credits :u16 :init 500)
    (cargo   :u8  :init 4)
    (hull    :u8  :init 100)
    (ship-x  :u8  :init 48)
    (ship-y  :u8  :init 72))

  (defhram-var hOamTmp (1))

  ;; Live 4-row commodity table in WRAM0 ($C200, 12 bytes/row):
  ;;   8-byte ASCII name + u16 price + u8 stock + u8 volatility enum
  (defdata-table commodities (:base-address #xC200 :count 4 :stride 12 :region :wram)
    (:name       :ascii :size 8)
    (:price      :u16)
    (:stock      :u8)
    (:volatility :enum (:low :med :high)))

  ;; -------------------------------------------------------------------------
  ;; 2. Audio Driver & Trade Confirmation Chime SFX
  ;; -------------------------------------------------------------------------
  (emit-audio-driver :bank :rom0 :wram-bank 0)

  (def-sfx SfxTradePing (:channel :ch2 :bank :rom0)
    (:frames 4 :duty 2 :env #xE2 :note :e5)
    (:frames 6 :duty 2 :env #xD3 :note :b5))

  ;; -------------------------------------------------------------------------
  ;; 3. Interrupt Vector ($0040), Entry ($0100) & Boot ($0150)
  ;; -------------------------------------------------------------------------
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
    (ldh (:ff00+ +rSCX+) :a)
    (ldh (:ff00+ +rSCY+) :a)
    (ldh (:ff00+ +rVBK+) :a)

    ;; Select MBC5 ROMX bank 1
    (ld :a 1)
    (ld (:@ +mbc5-rom-bank-lo+) :a)

    ;; Clear WRAM0 & OAM
    (fill-bytes +wram0-base+ 0 256)
    (fill-bytes +oam-base+ 0 160)

    ;; Initialize WRAM structs & seed 4 commodity records into $C200 (48 bytes)
    (emit-init-struct 'trader-game)
    (emit-init-struct 'trader-player)
    (copy-bytes CommoditySeed #xC200 48)

    ;; DMG fallback & 4 BG / 4 OBJ CGB terminal + space palettes
    (ld :a #xE4)
    (ldh (:ff00+ +rBGP+) :a)
    (ldh (:ff00+ +rOBP0+) :a)
    (ldh (:ff00+ +rOBP1+) :a)
    (load-cgb-bg-palettes TraderBgPalettes 32)
    (load-cgb-obj-palettes TraderObjPalettes 32)

    ;; Upload 4 8x8 tiles (64 bytes) to VRAM bank 0 ($8000)
    (xor-a :a)
    (ldh (:ff00+ +rVBK+) :a)
    (copy-bytes TraderTiles +vram-tiles+ 64)

    ;; Build starfield & top/bottom terminal HUD frame
    (fill-bytes +vram-map0+ 0 1024)
    (fill-bytes +vram-map0+ 1 20)
    (fill-bytes (+ +vram-map0+ (* 17 32)) 1 20)

    ;; Paint CGB bank-1 BG attributes: space (pal 0) + terminal bars (pal 1)
    (ld :a 1)
    (ldh (:ff00+ +rVBK+) :a)
    (fill-bytes +vram-map0+ 0 1024)
    (fill-bytes +vram-map0+ 1 20)
    (fill-bytes (+ +vram-map0+ (* 17 32)) 1 20)
    (xor-a :a)
    (ldh (:ff00+ +rVBK+) :a)

    (call-sub SyncShipOam)
    (call-sub ChromaAudioInit)

    (lcd-on #x93)
    (xor-a :a)
    (ldh (:ff00+ +rIF+) :a)
    (ld :a #x01)
    (ldh (:ff00+ +rIE+) :a)
    (ei)
    (jp MainLoop))

  ;; -------------------------------------------------------------------------
  ;; 4. HALT-Paced 60 Hz Main Loop
  ;; -------------------------------------------------------------------------
  (defproc MainLoop (:bank :rom0)
    (label .waitFrame)
    (halt)
    (nop)
    (goal
      (gwhen (zero? (field trader-game vblank-flag))
        (asm (jr .waitFrame)))
      (set! (field trader-game vblank-flag) 0)
      (inc! (field trader-game frame))
      (gcall ReadJoypad)
      (gwhen (button-held? :right (field trader-game joypad))
        (inc! (field trader-player ship-x))
        (clamp! (field trader-player ship-x) 16 152))
      (gwhen (button-held? :left (field trader-game joypad))
        (dec! (field trader-player ship-x))
        (clamp! (field trader-player ship-x) 16 152))
      (gwhen (button-held? :up (field trader-game joypad))
        (dec! (field trader-player ship-y))
        (clamp! (field trader-player ship-y) 24 136))
      (gwhen (button-held? :down (field trader-game joypad))
        (inc! (field trader-player ship-y))
        (clamp! (field trader-player ship-y) 24 136))
      (gwhen (button-held? :a (field trader-game joypad))
        (gunless (button-held? :a (field trader-game prev-joypad))
          (inc! (field trader-player cargo))
          (asm (emit-play-sfx 'SfxTradePing))))
      (gcall SyncShipOam)
      (asm (emit-audio-tick)))
    (jp MainLoop))

  (defproc VBlankHandler (:bank :rom0)
    (with-saved-regs (:af :bc :de :hl)
      (goal
        (set! (field trader-game vblank-flag) 1)))
    (reti))

  (defproc ReadJoypad (:bank :rom0)
    (goal
      (set! (field trader-game prev-joypad) (field trader-game joypad)))
    (read-joypad-mask)
    (let ((joy-lbl (field-label (find-field-schema (find-struct-schema 'trader-game) 'joypad))))
      (emit-asm :ld (list :@ joy-lbl) :a))
    (ret))

  (defproc SyncShipOam (:bank :rom0)
    (goal
      (set! (:var hOamTmp) (field trader-player ship-y))
      (asm
        (ld :a (:@ hOamTmp))
        (ld (:@ #xFE00) :a))
      (set! (:var hOamTmp) (field trader-player ship-x))
      (asm
        (ld :a (:@ hOamTmp))
        (ld (:@ #xFE01) :a)
        (ld :a 2)
        (ld (:@ #xFE02) :a)
        (xor-a :a)
        (ld (:@ #xFE03) :a)
        ;; Sprite 1: floating cargo crate beacon
        (ld :a 64)
        (ld (:@ #xFE04) :a)
        (ld :a 116)
        (ld (:@ #xFE05) :a)
        (ld :a 3)
        (ld (:@ #xFE06) :a)
        (ld :a 1)
        (ld (:@ #xFE07) :a)))
    (ret))

  ;; -------------------------------------------------------------------------
  ;; 5. Visual & Economy Assets (Tiles, Palettes, Commodity Seed & ROMX Blob)
  ;; -------------------------------------------------------------------------
  (deftileset 'TraderTiles
    '(;; Tile 0: deep-space starfield
      (\"........\"
       \".1......\"
       \"........\"
       \"........\"
       \".....2..\"
       \"........\"
       \"..1.....\"
       \"........\")
      ;; Tile 1: terminal HUD frame bar
      (\"33333333\"
       \"11111111\"
       \"22222222\"
       \"22222222\"
       \"22222222\"
       \"22222222\"
       \"11111111\"
       \"33333333\")
      ;; Tile 2: player starship sprite
      (\"..33....\"
       \"..313...\"
       \".31123..\"
       \"31122133\"
       \"31122133\"
       \".31123..\"
       \"..313...\"
       \"..33....\")
      ;; Tile 3: orbital cargo crate sprite
      (\"33333333\"
       \"32222223\"
       \"32133123\"
       \"32311323\"
       \"32311323\"
       \"32133123\"
       \"32222223\"
       \"33333333\"))
    :bank :rom0)

  (defpalette 'TraderBgPalettes :bg 0
    '(\"#080C18\" \"#284068\" \"#68A8E8\" \"#E8F8FF\"   ; BG0: Deep space
      \"#081410\" \"#206848\" \"#48D888\" \"#D8FFE8\"   ; BG1: Terminal emerald
      \"#181008\" \"#784818\" \"#E8A830\" \"#FFF0B8\"   ; BG2: Trade amber
      \"#140C1C\" \"#502870\" \"#A868E0\" \"#F0D8FF\")  ; BG3: Nebula violet
    :bank :rom0)

  (defpalette 'TraderObjPalettes :obj 0
    '(\"#000000\" \"#FFF8D0\" \"#48C8F8\" \"#184878\"   ; OBJ0: Starship cyan
      \"#000000\" \"#FFF0A8\" \"#E89828\" \"#683808\"   ; OBJ1: Cargo crate gold
      \"#000000\" \"#FFE0E0\" \"#F04858\" \"#681018\"   ; OBJ2: Pirate crimson
      \"#000000\" \"#E0FFE8\" \"#38D878\" \"#105028\")  ; OBJ3: Beacon emerald
    :bank :rom0)

  ;; 4 commodity records x 12 bytes = 48 bytes (copied to WRAM $C200 on boot)
  (defdata CommoditySeed (:bank :rom0)
    (db #x46 #x55 #x45 #x4C #x20 #x20 #x20 #x20  #x28 #x00  18  0) ; FUEL     40cr stock=18 low
    (db #x53 #x50 #x49 #x43 #x45 #x20 #x20 #x20  #xDC #x00   6  2) ; SPICE   220cr stock=6  high
    (db #x43 #x48 #x49 #x50 #x53 #x20 #x20 #x20  #x78 #x00  12  1) ; CHIPS   120cr stock=12 med
    (db #x4F #x52 #x45 #x20 #x20 #x20 #x20 #x20  #x4B #x00  25  0)) ; ORE     75cr stock=25 low

  (defblob 'SectorLoreBlob
    (map '(simple-array (unsigned-byte 8) (*)) #'char-code
         \"SECTOR 01 FREEPORT EXCHANGE — BUY LOW SELL HIGH\")
    :bank :auto))
"
          rom-title prog-name rom-title))

(defun %scaffold-shmup (prog-name rom-title)
  (format nil ";;;; CHROMA Starter Cart — Scrolling Shmup (~A)
;;;; Horizontal starfield shooter starter with SCX scroll, CH1 laser SFX,
;;;; and GOAL SoA enemy drone entity pool.

(in-package #:generix.chroma)

(defchroma-program ~A
    (:title ~S :cgb-mode :cgb-only :mbc :mbc5 :ram-size 0)

  ;; -------------------------------------------------------------------------
  ;; 1. Typed WRAM State & Enemy Drone Entity Pool (SoA)
  ;; -------------------------------------------------------------------------
  (defwram shmup-game (:bank 0 :fixed-address #xC000)
    (frame       :u8 :init 0)
    (joypad      :u8 :init 0)
    (prev-joypad :u8 :init 0)
    (vblank-flag :u8 :init 0)
    (scroll-x    :u8 :init 0))

  (defwram ship (:bank 0)
    (x        :u8 :init 32)
    (y        :u8 :init 72)
    (cooldown :u8 :init 0)
    (score    :u8 :init 0))

  (defhram-var hOamTmp (1))

  (defentity enemy (:pool 4 :bank 0)
    (x     :u8 :init 136)
    (y     :u8 :init 48)
    (vx    :s8 :init -1)
    (timer :u8 :init 28)
    (:state :sweep
      (:enter
        (set! (self timer) 28))
      (:tick
        (add! (self x) (self vx))
        (dec! (self timer))
        (gwhen (zero? (self timer))
          (neg! (self vx))
          (go-state :sweep)))))

  (emit-entity-oam-sync 'enemy :oam-slot-base 1 :tile 2 :palette 1)

  ;; -------------------------------------------------------------------------
  ;; 2. 4-Ch APU Driver & CH1 Laser SFX
  ;; -------------------------------------------------------------------------
  (emit-audio-driver :bank :rom0 :wram-bank 0)

  (def-sfx SfxLaser (:channel :ch1 :bank :rom0)
    (:frames 4 :sweep #x2C :duty 1 :env #xF2 :note :e6))

  ;; -------------------------------------------------------------------------
  ;; 3. Interrupt Vector ($0040), Entry ($0100) & Boot ($0150)
  ;; -------------------------------------------------------------------------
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
    (ldh (:ff00+ +rSCX+) :a)
    (ldh (:ff00+ +rSCY+) :a)
    (ldh (:ff00+ +rVBK+) :a)

    (ld :a 1)
    (ld (:@ +mbc5-rom-bank-lo+) :a)

    (fill-bytes +wram0-base+ 0 256)
    (fill-bytes +oam-base+ 0 160)

    (emit-init-struct 'shmup-game)
    (emit-init-struct 'ship)
    (emit-entity-init-pool 'enemy)
    (emit-entity-spawn 'enemy)

    ;; DMG fallback & CGB BG/OBJ palettes
    (ld :a #xE4)
    (ldh (:ff00+ +rBGP+) :a)
    (ldh (:ff00+ +rOBP0+) :a)
    (ldh (:ff00+ +rOBP1+) :a)
    (load-cgb-bg-palettes ShmupBgPalettes 32)
    (load-cgb-obj-palettes ShmupObjPalettes 32)

    ;; Upload 4 8x8 tiles (64 bytes) to VRAM bank 0 ($8000)
    (xor-a :a)
    (ldh (:ff00+ +rVBK+) :a)
    (copy-bytes ShmupTiles +vram-tiles+ 64)

    ;; Starfield background + scrolling lower horizon stripe
    (fill-bytes +vram-map0+ 0 1024)
    (fill-bytes (+ +vram-map0+ (* 15 32)) 1 32)

    (call-sub SyncShipOam)
    (call-sub ENEMY_SYNC_OAM)
    (call-sub ChromaAudioInit)

    (lcd-on #x93)
    (xor-a :a)
    (ldh (:ff00+ +rIF+) :a)
    (ld :a #x01)
    (ldh (:ff00+ +rIE+) :a)
    (ei)
    (jp MainLoop))

  ;; -------------------------------------------------------------------------
  ;; 4. Main Frame Loop (SCX Scroll + Ship Movement + Laser SFX + Enemy Tick)
  ;; -------------------------------------------------------------------------
  (defproc MainLoop (:bank :rom0)
    (label .waitFrame)
    (halt)
    (nop)
    (goal
      (gwhen (zero? (field shmup-game vblank-flag))
        (asm (jr .waitFrame)))
      (set! (field shmup-game vblank-flag) 0)
      (inc! (field shmup-game frame))
      (inc! (field shmup-game scroll-x))
      (set! (:var hOamTmp) (field shmup-game scroll-x))
      (asm
        (ld :a (:@ hOamTmp))
        (ldh (:ff00+ +rSCX+) :a))
      (gcall ReadJoypad)
      (gwhen (button-held? :right (field shmup-game joypad))
        (inc! (field ship x))
        (clamp! (field ship x) 16 144))
      (gwhen (button-held? :left (field shmup-game joypad))
        (dec! (field ship x))
        (clamp! (field ship x) 16 144))
      (gwhen (button-held? :up (field shmup-game joypad))
        (dec! (field ship y))
        (clamp! (field ship y) 20 132))
      (gwhen (button-held? :down (field shmup-game joypad))
        (inc! (field ship y))
        (clamp! (field ship y) 20 132))
      (gwhen (nonzero? (field ship cooldown))
        (dec! (field ship cooldown)))
      (gwhen (button-held? :a (field shmup-game joypad))
        (gwhen (zero? (field ship cooldown))
          (set! (field ship cooldown) 10)
          (inc! (field ship score))
          (asm (emit-play-sfx 'SfxLaser))))
      (asm (emit-entity-tick-all 'enemy))
      (gcall SyncShipOam)
      (gcall ENEMY_SYNC_OAM)
      (asm (emit-audio-tick)))
    (jp MainLoop))

  (defproc VBlankHandler (:bank :rom0)
    (with-saved-regs (:af :bc :de :hl)
      (goal
        (set! (field shmup-game vblank-flag) 1)))
    (reti))

  (defproc ReadJoypad (:bank :rom0)
    (goal
      (set! (field shmup-game prev-joypad) (field shmup-game joypad)))
    (read-joypad-mask)
    (let ((joy-lbl (field-label (find-field-schema (find-struct-schema 'shmup-game) 'joypad))))
      (emit-asm :ld (list :@ joy-lbl) :a))
    (ret))

  (defproc SyncShipOam (:bank :rom0)
    (goal
      (set! (:var hOamTmp) (field ship y))
      (asm
        (ld :a (:@ hOamTmp))
        (ld (:@ #xFE00) :a))
      (set! (:var hOamTmp) (field ship x))
      (asm
        (ld :a (:@ hOamTmp))
        (ld (:@ #xFE01) :a)
        (ld :a 3)
        (ld (:@ #xFE02) :a)
        (xor-a :a)
        (ld (:@ #xFE03) :a)))
    (ret))

  ;; -------------------------------------------------------------------------
  ;; 5. Visual Assets & ROMX Wave Table Blob
  ;; -------------------------------------------------------------------------
  (deftileset 'ShmupTiles
    '(;; Tile 0: starfield backdrop
      (\"........\"
       \"..1.....\"
       \"........\"
       \"......2.\"
       \"........\"
       \".1......\"
       \"........\"
       \"....1...\")
      ;; Tile 1: scrolling metallic trench ridge
      (\"33333333\"
       \"22112211\"
       \"21222122\"
       \"33333333\"
       \"11221122\"
       \"22212221\"
       \"33333333\"
       \"11111111\")
      ;; Tile 2: enemy drone saucer
      (\"..3333..\"
       \".322223.\"
       \"32133123\"
       \"32222223\"
       \"33333333\"
       \".31..13.\"
       \"..3..3..\"
       \"........\")
      ;; Tile 3: player starfighter
      (\".33.....\"
       \"3113....\"
       \"312133..\"
       \"32221133\"
       \"32221133\"
       \"312133..\"
       \"3113....\"
       \".33.....\"))
    :bank :rom0)

  (defpalette 'ShmupBgPalettes :bg 0
    '(\"#060814\" \"#283C68\" \"#6898D8\" \"#E0F4FF\"
      \"#100818\" \"#482068\" \"#9850C8\" \"#F0D8FF\"
      \"#081418\" \"#185868\" \"#40B8C8\" \"#D8FFFF\"
      \"#141008\" \"#684820\" \"#D09840\" \"#FFF0B8\")
    :bank :rom0)

  (defpalette 'ShmupObjPalettes :obj 0
    '(\"#000000\" \"#FFF8D8\" \"#48C8F8\" \"#104078\"
      \"#000000\" \"#FFE0E8\" \"#F04868\" \"#681020\"
      \"#000000\" \"#FFFFD0\" \"#F8C030\" \"#704008\"
      \"#000000\" \"#D8FFE8\" \"#40E080\" \"#105028\")
    :bank :rom0)

  (defblob 'ShmupWaveData
    (map '(simple-array (unsigned-byte 8) (*)) #'char-code
         \"STARSHMUP WAVE 01 DRONE FORMATION\")
    :bank :auto))
"
          rom-title prog-name rom-title))

(defun %scaffold-topdown (prog-name rom-title)
  (format nil ";;;; CHROMA Starter Cart — Top-Down RPG (~A)
;;;; Layer 3 declarative 20x18 room starter with '#' solid wall collision,
;;;; villager NPC dialog trigger, hero/slime tiles, and CGB palettes.

(in-package #:generix.chroma)

(defchroma-program ~A
    (:title ~S :cgb-mode :cgb-only :mbc :mbc5 :ram-size 0)

  ;; -------------------------------------------------------------------------
  ;; 1. Layer 3 Dialog & 20x18 Room Scene (ROMX)
  ;; -------------------------------------------------------------------------
  (defdialog DlgGuide
    \"WELCOME TO CHROMA!\"
    \"EXPLORE THE GLADE.\")

  (defscene starter-glade (:width 20 :height 18 :bank :auto :bg-palette 0)
    (:tiles
     (\"####################\"
      \"#..................#\"
      \"#..~~............~~..#\"
      \"#..................#\"
      \"#....++++++++++....#\"
      \"#....+........+....#\"
      \"#....+........+....#\"
      \"#....+........+....#\"
      \"#....++++++++++....#\"
      \"#..................#\"
      \"#.....T......T.....#\"
      \"#..................#\"
      \"#..~~............~~..#\"
      \"#..................#\"
      \"#.......++++.......#\"
      \"#..................#\"
      \"#..................#\"
      \"####################\"))
    (:collision
     (\"####################\"
      \"#..................#\"
      \"#..................#\"
      \"#..................#\"
      \"#..................#\"
      \"#..................#\"
      \"#..................#\"
      \"#..................#\"
      \"#..................#\"
      \"#..................#\"
      \"#.....#......#.....#\"
      \"#..................#\"
      \"#..................#\"
      \"#..................#\"
      \"#..................#\"
      \"#..................#\"
      \"#..................#\"
      \"####################\"))
    (:actor guide :x 88 :y 56 :tile 2 :palette 1 :dialog DlgGuide :behavior :idle)
    (:trigger :x 11 :y 7 :dialog DlgGuide))

  ;; -------------------------------------------------------------------------
  ;; 2. Dialog Chime SFX, Layer 3 Scene Runtime & APU Driver
  ;; -------------------------------------------------------------------------
  (def-sfx SfxTalk (:channel :ch1 :bank :rom0)
    (:frames 4 :duty 2 :env #xE1 :note :e5)
    (:frames 6 :duty 2 :env #xD3 :note :b5))

  (emit-scene-runtime :bank :rom0 :hero-init-x 40 :hero-init-y 64
                      :hero-tile 1 :hero-palette 0
                      :dialog-sfx 'SfxTalk)

  (emit-audio-driver :bank :rom0 :wram-bank 0)

  ;; -------------------------------------------------------------------------
  ;; 3. Interrupt Vector ($0040), Entry ($0100) & Boot ($0150)
  ;; -------------------------------------------------------------------------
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
    (ldh (:ff00+ +rSCX+) :a)
    (ldh (:ff00+ +rSCY+) :a)
    (ldh (:ff00+ +rVBK+) :a)

    (ld :a 1)
    (ld (:@ +mbc5-rom-bank-lo+) :a)

    (fill-bytes +wram0-base+ 0 512)
    (fill-bytes +oam-base+ 0 160)

    (emit-init-struct 'scene-state)
    (emit-init-struct 'hero)

    ;; DMG fallback & CGB BG/OBJ palettes
    (ld :a #xE4)
    (ldh (:ff00+ +rBGP+) :a)
    (ldh (:ff00+ +rOBP0+) :a)
    (ldh (:ff00+ +rOBP1+) :a)
    (load-cgb-bg-palettes TopdownBgPalettes 32)
    (load-cgb-obj-palettes TopdownObjPalettes 32)

    ;; Upload 7 8x8 tiles (112 bytes) to VRAM bank 0 ($8000)
    (xor-a :a)
    (ldh (:ff00+ +rVBK+) :a)
    (copy-bytes TopdownTiles +vram-tiles+ 112)

    (emit-load-scene 'starter-glade)
    (call-sub ChromaAudioInit)

    (lcd-on #x93)
    (xor-a :a)
    (ldh (:ff00+ +rIF+) :a)
    (ld :a #x01)
    (ldh (:ff00+ +rIE+) :a)
    (ei)
    (jp MainLoop))

  (defproc MainLoop (:bank :rom0)
    (label .waitFrame)
    (halt)
    (nop)
    (goal
      (gwhen (zero? (field scene-state vblank-flag))
        (asm (jr .waitFrame)))
      (set! (field scene-state vblank-flag) 0)
      (gcall ReadJoypad)
      (asm (emit-scene-tick))
      (asm (emit-audio-tick)))
    (jp MainLoop))

  (defproc VBlankHandler (:bank :rom0)
    (with-saved-regs (:af :bc :de :hl)
      (goal
        (set! (field scene-state vblank-flag) 1)))
    (reti))

  (defproc ReadJoypad (:bank :rom0)
    (goal
      (set! (field scene-state prev-joypad) (field scene-state joypad)))
    (read-joypad-mask)
    (let ((joy-lbl (field-label (find-field-schema (find-struct-schema 'scene-state) 'joypad))))
      (emit-asm :ld (list :@ joy-lbl) :a))
    (ret))

  ;; -------------------------------------------------------------------------
  ;; 4. Visual Assets (7 Tiles + 4 BG & 4 OBJ CGB Palettes)
  ;; -------------------------------------------------------------------------
  (deftileset 'TopdownTiles
    '(;; Tile 0: grass floor
      (\"........\"
       \".1....1.\"
       \"........\"
       \"....1...\"
       \"........\"
       \".1......\"
       \"......1.\"
       \"........\")
      ;; Tile 1: hero sprite
      (\"..3113..\"
       \".311113.\"
       \".323323.\"
       \".322223.\"
       \"31322313\"
       \"31322313\"
       \".32..23.\"
       \".33..33.\")
      ;; Tile 2: guide / slime sprite
      (\"..3333..\"
       \".312223.\"
       \"31222223\"
       \"32322323\"
       \"32222223\"
       \"32222223\"
       \".322223.\"
       \"..3333..\")
      ;; Tile 3: solid brick wall
      (\"33333333\"
       \"31123112\"
       \"32223222\"
       \"33333333\"
       \"23112311\"
       \"23222322\"
       \"33333333\"
       \"32223222\")
      ;; Tile 4: cobblestone path
      (\".11..11.\"
       \"12211221\"
       \".11..11.\"
       \"........\"
       \"11..11..\"
       \"22112211\"
       \"11..11..\"
       \"........\")
      ;; Tile 5: flower accent
      (\"..3333..\"
       \".311113.\"
       \".313313.\"
       \".313313.\"
       \".311113.\"
       \".313313.\"
       \".313313.\"
       \"..3333..\")
      ;; Tile 6: tree / pillar
      (\"..3333..\"
       \".312213.\"
       \"31222213\"
       \"31211213\"
       \"32222223\"
       \".332233.\"
       \"..3223..\"
       \"..3333..\"))
    :bank :rom0)

  (defpalette 'TopdownBgPalettes :bg 0
    '(\"#204828\" \"#387840\" \"#70B860\" \"#D8F8C0\"
      \"#283040\" \"#586880\" \"#98A8C0\" \"#E8F0F8\"
      \"#402818\" \"#885838\" \"#C89060\" \"#F8E0B8\"
      \"#183048\" \"#306898\" \"#68B0E0\" \"#E0F8FF\")
    :bank :rom0)

  (defpalette 'TopdownObjPalettes :obj 0
    '(\"#000000\" \"#FFF8D8\" \"#4898F8\" \"#183068\"
      \"#000000\" \"#E0FFE8\" \"#40D870\" \"#105028\"
      \"#000000\" \"#FFE8D0\" \"#F08030\" \"#682008\"
      \"#000000\" \"#FFE0F8\" \"#D858C8\" \"#501048\")
    :bank :rom0))
"
          rom-title prog-name rom-title))

(defun chroma-generate-scaffold (template-key &key name title)
  "Generate a complete, compilable single-file `.chroma.lisp` starter cartridge
for TEMPLATE-KEY (:SPACE-TRADERS, :SHMUP, or :TOPDOWN) with optional program NAME
and 11-char cartridge TITLE. Returns the Lisp source string."
  (let* ((tpl (%scaf-find-template template-key))
         (kw (getf tpl :key))
         (default-title (getf tpl :default-title))
         (default-name (ecase kw
                         (:space-traders "space-traders-cart")
                         (:shmup "shmup-cart")
                         (:topdown "topdown-cart")))
         (prog-name (%scaf-sanitize-prog-name name default-name))
         (rom-title (%scaf-sanitize-rom-title title default-title)))
    (ecase kw
      (:space-traders (%scaffold-space-traders prog-name rom-title))
      (:shmup         (%scaffold-shmup prog-name rom-title))
      (:topdown       (%scaffold-topdown prog-name rom-title)))))

;;; ---------------------------------------------------------------------------
;;; 3. Atomic Scaffold Project Creation & Safe Compilation
;;; ---------------------------------------------------------------------------

(defun %scaf-write-file-atomic (path content)
  (let* ((target (pathname path))
         (tmp (make-pathname :name (format nil "~A.tmp" (or (pathname-name target) "scaffold"))
                             :defaults target)))
    (ensure-directories-exist target)
    (with-open-file (out tmp :direction :output
                             :if-exists :supersede
                             :external-format :utf-8)
      (write-string content out))
    (rename-file tmp target)
    target))

(defun %scaf-eval-and-compile (source-string &key preserve-active-p)
  "Safely read, evaluate, and compile a generated CHROMA scaffold source string.
Returns the assembled CHROMA-PROGRAM."
  (let ((prev-active *active-chroma-program*)
        (prev-current *current-program*)
        (prev-section *current-section*)
        (prog-sym nil))
    (unwind-protect
         (let ((*package* (find-package :generix.chroma))
               (*read-eval* nil)
               (*current-program* nil)
               (*current-section* nil)
               (eof (gensym "EOF")))
           (with-input-from-string (in source-string)
             (loop for form = (read in nil eof)
                   until (eq form eof)
                   do (cond
                        ((and (consp form)
                              (symbolp (car form))
                              (string-equal (symbol-name (car form)) "IN-PACKAGE"))
                         nil)
                        ((and (consp form)
                              (symbolp (car form))
                              (string-equal (symbol-name (car form)) "DEFCHROMA-PROGRAM"))
                         (setf prog-sym (second form))
                         (eval form))
                        (t
                         (eval form)))))
           (unless (and prog-sym (fboundp prog-sym))
             (error 'chroma-error
                    :format-control "Scaffold source did not define a DEFCHROMA-PROGRAM."))
           (let ((prog (funcall prog-sym)))
             (unless (program-rom-octets prog)
               (assemble-program prog))
             prog))
      (setf *current-program* prev-current
            *current-section* prev-section)
      (when preserve-active-p
        (setf *active-chroma-program* prev-active)))))

(defun chroma-create-scaffold-project (template-key output-path &key name title machine (compile-p t))
  "Generate a starter cartridge scaffold for TEMPLATE-KEY, write it atomically to
OUTPUT-PATH, optionally compile it (and load it into MACHINE if provided), and
return plist (:OK T :TEMPLATE KEY :PATH PATH :SOURCE SRC :PROGRAM PROG :ROM-BYTES N)."
  (let* ((tpl (%scaf-find-template template-key))
         (kw (getf tpl :key))
         (src (chroma-generate-scaffold kw :name name :title title))
         (final-path (%scaf-write-file-atomic output-path src))
         (prog nil)
         (rom-bytes 0))
    (when compile-p
      (setf prog (%scaf-eval-and-compile src :preserve-active-p (null machine)))
      (let ((octets (program-rom-octets prog)))
        (setf rom-bytes (if octets (length octets) 0))
        (when (and machine (gbc:gbc-open-p machine) octets (plusp rom-bytes))
          (gbc:gbc-load-rom-octets machine octets :title (program-title prog))
          (when (program-symbol-table prog)
            (setf (gbc:gbc-symbol-table machine) (program-symbol-table prog)))
          (setf *active-chroma-program* prog))))
    (list :ok t
          :template kw
          :path (namestring final-path)
          :source src
          :program prog
          :rom-bytes rom-bytes)))

;;; ---------------------------------------------------------------------------
;;; 4. Visual ROM Bank Map Computation (CHROMA-COMPUTE-BANK-MAP)
;;; ---------------------------------------------------------------------------

(defun %bm-classify-section (sec)
  "Classify a ROM CHROMA-SECTION into :CODE, :TILES, :AUDIO, or :DATA."
  (let* ((meta (section-metadata sec))
         (plist-p (and (listp meta) (evenp (length meta))))
         (asset (when plist-p (getf meta :asset)))
         (is-data (when plist-p (getf meta :data)))
         (sname (string-upcase (or (section-name sec) ""))))
    (cond
      ((eq asset :tiles) :tiles)
      ((member asset '(:sfx :song)) :audio)
      ((or (eql 0 (search "CHROMAAUDIO" sname))
           (eql 0 (search "CHROMANOTE" sname))
           (eql 0 (search "CHROMANOISE" sname))
           (eql 0 (search "CHROMADEFAULTWAVE" sname)))
       :audio)
      ((or (member asset '(:palette :map :scene :dialog :metasprite :blob))
           is-data)
       :data)
      (t
       (let ((has-insn nil))
         (loop for item across (section-items sec)
               when (typep item 'chroma-insn)
                 do (setf has-insn t) (return))
         (if has-insn :code :data))))))

(defun %bm-program-matches-machine-p (prog machine)
  "Return T if PROG's assembled ROM bytes match the ROM currently loaded in MACHINE."
  (when (and prog (typep prog 'chroma-program) (program-rom-octets prog)
             machine (gbc:gbc-open-p machine))
    (let* ((prom (program-rom-octets prog))
           (plen (length prom))
           (mlen (gbc:gbc-region-size machine :rom)))
      (when (= plen mlen)
        (let ((mcrc (gbc:gbc-rom-crc32 machine)))
          (if (and (integerp mcrc) (plusp mcrc) (fboundp '%chroma-crc32))
              (= mcrc (%chroma-crc32 prom))
              ;; Mock fallback: compare header title + checksums ($0134..$014F)
              (and (>= mlen #x0150)
                   (equalp (subseq prom #x0134 #x0150)
                           (gbc:gbc-read-region machine :rom #x0134 28)))))))))

(defun %bm-fill-bank-segments (bank-idx capacity raw-segs)
  "Sort occupied segments in BANK-IDX, insert :FREE gap segments so total size = CAPACITY,
and return (VALUES full-segments used code-b tile-b audio-b data-b)."
  (let* ((base (if (zerop bank-idx) #x0000 #x4000))
         (bank-end (+ base capacity))
         (sorted (sort (copy-list raw-segs) #'< :key (lambda (s) (getf s :start))))
         (cursor base)
         (out nil)
         (code-b 0) (tile-b 0) (audio-b 0) (data-b 0))
    (dolist (seg sorted)
      (let* ((s0 (max cursor (min bank-end (getf seg :start))))
             (s1 (max s0 (min bank-end (+ (getf seg :start) (getf seg :size)))))
             (sz (- s1 s0)))
        (when (> s0 cursor)
          (push (list :kind :free :start cursor :size (- s0 cursor) :label "FREE") out))
        (when (plusp sz)
          (let ((k (getf seg :kind)))
            (case k
              (:code  (incf code-b sz))
              (:tiles (incf tile-b sz))
              (:audio (incf audio-b sz))
              (otherwise (incf data-b sz)))
            (push (list :kind k :start s0 :size sz :label (getf seg :label)) out)
            (setf cursor s1)))))
    (when (< cursor bank-end)
      (push (list :kind :free :start cursor :size (- bank-end cursor) :label "FREE") out))
    (let ((used (+ code-b tile-b audio-b data-b)))
      (values (nreverse out) used code-b tile-b audio-b data-b))))

(defun %bm-from-program (prog)
  "Build the full bank-map plist from a compiled CHROMA-PROGRAM."
  (let* ((rom (program-rom-octets prog))
         (total-bytes (max 32768 (if rom (length rom) 32768)))
         (bank-count (max 2 (ceiling total-bytes #x4000)))
         (per-bank (make-array bank-count :initial-element nil)))
    ;; Reserve cartridge header $0104..$014F (76 B) in Bank 0
    (push (list :kind :data :start #x0104 :size #x4C :label "CartHeader")
          (aref per-bank 0))
    (dolist (sec (program-sections prog))
      (when (member (section-kind sec) '(:rom0 :romx))
        (let* ((b (section-resolved-bank sec))
               (addr (section-resolved-address sec))
               (len (section-byte-length sec)))
          (when (and (integerp b) (<= 0 b (1- bank-count)) (plusp len))
            (push (list :kind (%bm-classify-section sec)
                        :start addr
                        :size len
                        :label (section-name sec))
                  (aref per-bank b))))))
    (let ((banks nil)
          (total-used 0)
          (total-free 0))
      (dotimes (b bank-count)
        (multiple-value-bind (segs used cb tb ab db)
            (%bm-fill-bank-segments b #x4000 (aref per-bank b))
          (let* ((free (- #x4000 used))
                 (pct (* 100.0d0 (/ (float used 1.0d0) 16384.0d0))))
            (incf total-used used)
            (incf total-free free)
            (push (list :bank b
                        :capacity #x4000
                        :used used
                        :free free
                        :used-pct pct
                        :code-bytes cb
                        :tile-bytes tb
                        :audio-bytes ab
                        :data-bytes db
                        :segments segs)
                  banks))))
      (list :source :program
            :total-bytes total-bytes
            :bank-count bank-count
            :used-bytes total-used
            :free-bytes total-free
            :banks (nreverse banks)))))

(defun %bm-classify-raw-block (rom cdl bank-idx fstart len)
  "Classify one 256-byte (or tail) raw ROM block as :CODE, :DATA, or :FREE."
  (let ((has-code nil)
        (has-data nil)
        (all-ff t)
        (all-00 t)
        (cdl-len (if (and cdl (vectorp cdl) (not (stringp cdl))) (length cdl) 0)))
    (loop for i from fstart below (+ fstart len)
          for b = (aref rom i)
          do (when (/= b #xFF) (setf all-ff nil))
             (when (/= b #x00) (setf all-00 nil))
             (when (< i cdl-len)
               (let ((f (aref cdl i)))
                 (when (logtest f gbc:+cdl-flag-code+) (setf has-code t))
                 (when (logtest f gbc:+cdl-flag-data+) (setf has-data t)))))
    (cond
      (has-code :code)
      (has-data :data)
      ((and (zerop bank-idx) (< fstart #x0100)) :code)
      ((and (zerop bank-idx) (= fstart #x0100)) :data)
      ((or all-ff all-00) :free)
      (t :data))))

(defun %bm-from-raw-rom (machine)
  "Build the full bank-map plist from raw ROM bytes + optional CDL flags in MACHINE."
  (let* ((rom-sz (gbc:gbc-region-size machine :rom))
         (rom (gbc:gbc-read-region machine :rom 0 rom-sz))
         (cdl (when (fboundp 'gbc:gbc-cdl-snapshot)
                (ignore-errors (gbc:gbc-cdl-snapshot machine))))
         (bank-count (max 1 (ceiling rom-sz #x4000)))
         (banks nil)
         (total-used 0)
         (total-free 0))
    (dotimes (b bank-count)
      (let* ((fbase (* b #x4000))
             (cap (min #x4000 (- rom-sz fbase)))
             (cpu-base (if (zerop b) #x0000 #x4000))
             (segs nil)
             (cur-kind nil)
             (cur-start cpu-base)
             (cur-size 0)
             (code-b 0)
             (data-b 0))
        (flet ((flush-seg ()
                 (when (and cur-kind (plusp cur-size))
                   (case cur-kind
                     (:code (incf code-b cur-size))
                     (:data (incf data-b cur-size)))
                   (push (list :kind cur-kind
                               :start cur-start
                               :size cur-size
                               :label (ecase cur-kind
                                        (:code "CODE")
                                        (:data "DATA")
                                        (:free "FREE")))
                         segs)
                   (setf cur-kind nil cur-size 0))))
          (loop for off from 0 below cap by 256
                for blen = (min 256 (- cap off))
                for k = (%bm-classify-raw-block rom cdl b (+ fbase off) blen)
                do (if (eq k cur-kind)
                       (incf cur-size blen)
                       (progn
                         (flush-seg)
                         (setf cur-kind k
                               cur-start (+ cpu-base off)
                               cur-size blen))))
          (flush-seg))
        (let* ((used (+ code-b data-b))
               (free (- cap used))
               (pct (if (plusp cap)
                        (* 100.0d0 (/ (float used 1.0d0) (float cap 1.0d0)))
                        0.0d0)))
          (incf total-used used)
          (incf total-free free)
          (push (list :bank b
                      :capacity cap
                      :used used
                      :free free
                      :used-pct pct
                      :code-bytes code-b
                      :tile-bytes 0
                      :audio-bytes 0
                      :data-bytes data-b
                      :segments (nreverse segs))
                banks))))
    (list :source :rom
          :total-bytes rom-sz
          :bank-count bank-count
          :used-bytes total-used
          :free-bytes total-free
          :banks (nreverse banks))))

(defun chroma-compute-bank-map (machine &key program)
  "Compute per-bank 16 KiB usage & segment layout from PROGRAM (or matching
*ACTIVE-CHROMA-PROGRAM*) or raw ROM bytes + optional CDL flags in MACHINE.
Returns plist (:SOURCE :TOTAL-BYTES :BANK-COUNT :USED-BYTES :FREE-BYTES :BANKS)."
  (cond
    ((and program (typep program 'chroma-program))
     (%bm-from-program program))
    ((and (null machine) *active-chroma-program*
          (typep *active-chroma-program* 'chroma-program))
     (%bm-from-program *active-chroma-program*))
    ((%bm-program-matches-machine-p *active-chroma-program* machine)
     (%bm-from-program *active-chroma-program*))
    ((and machine (gbc:gbc-open-p machine) (plusp (gbc:gbc-region-size machine :rom)))
     (%bm-from-raw-rom machine))
    (t
     (list :source :empty
           :total-bytes 0
           :bank-count 0
           :used-bytes 0
           :free-bytes 0
           :banks nil))))
