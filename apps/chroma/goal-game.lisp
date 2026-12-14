;;;; CHROMA Phase 2B — Playable Pure-Lisp GOAL GBC Mini-Game ("Slime Arena").
;;;;
;;;; Showcases the full Layer 2 GBC GOAL gameplay stack compiled cleanly in pure
;;;; Common Lisp (zero RGBDS):
;;;;   - Typed WRAM structs (DEFWRAM) with :FIXED8.8, :ENUM, and :BITS fields
;;;;   - Static-Lisp gameplay compiler (GOAL) with arithmetic, flags, and control flow
;;;;   - GOAL SoA entity state machines (DEFENTITY: :patrol <-> :hop) & OAM sync
;;;;   - Cross-bank MBC5 far-call trampoline (EMIT-FAR-CALL-TRAMPOLINE / ScoreBonusFar)
;;;;   - Declarative CGB palettes & ASCII-grid 2bpp tilesets
;;;;   - 4-channel GBC APU chiptune BGM & dash/score SFX (EMIT-AUDIO-DRIVER)

(in-package #:generix.chroma)

(defun %emit-spawn-slime-at (x y vx)
  "Spawn one SLIME entity and initialize its X, Y, VX SoA slots via schema field labels."
  (let* ((schema (find-entity-schema 'slime))
         (x-lbl (field-label (find-field-schema schema 'x)))
         (y-lbl (field-label (find-field-schema schema 'y)))
         (vx-lbl (field-label (find-field-schema schema 'vx))))
    (emit-entity-spawn 'slime)
    ;; SLIME_SPAWN returns newly allocated slot index (0..3) in A
    (emit-asm :ld :c :a)
    (emit-asm :ld :b 0)
    (emit-asm :ld :hl x-lbl)
    (emit-asm :add :hl :bc)
    (emit-asm :ld '(:hl) (logand x #xFF))
    (emit-asm :ld :hl y-lbl)
    (emit-asm :add :hl :bc)
    (emit-asm :ld '(:hl) (logand y #xFF))
    (emit-asm :ld :hl vx-lbl)
    (emit-asm :add :hl :bc)
    (emit-asm :ld '(:hl) (logand vx #xFF))))

(defchroma-program chroma-slime-arena
    (:title "SLIMEARENA" :cgb-mode :cgb-only :mbc :mbc5 :ram-size 0)

  ;; -------------------------------------------------------------------------
  ;; 1. Typed WRAM Structs & HRAM Scratch
  ;; -------------------------------------------------------------------------
  (defwram game (:bank 0 :fixed-address #xC000)
    (frame       :u8 :init 0)
    (joypad      :u8 :init 0)
    (prev-joypad :u8 :init 0)
    (vblank-flag :u8 :init 0)
    (mode        (:enum :play :win) :init :play))

  (defwram player (:bank 0)
    (x          :fixed8.8 :init 48.0)
    (y          :fixed8.8 :init 64.0)
    (hp         :u8 :init 10)
    (score      :u8 :init 0)
    (dash-timer :u8 :init 0)
    (state      (:enum :idle :move :dash) :init :idle)
    (flags      (:bits :facing-left :dashing :invuln) :init 0))

  (defhram-var hOamTmp (1))

  ;; -------------------------------------------------------------------------
  ;; 2. Cross-Bank MBC5 Far-Call Trampoline (ROM0 + hCurrentRomBank HRAM)
  ;; -------------------------------------------------------------------------
  (emit-far-call-trampoline :bank-hram-var 'hCurrentRomBank)

  ;; -------------------------------------------------------------------------
  ;; 3. GOAL Entity Pool: 4 Autonomous Bouncing Slimes (SoA State Machine)
  ;; -------------------------------------------------------------------------
  (defentity slime (:pool 4 :bank 0)
    (x     :u8 :init 72)
    (y     :u8 :init 56)
    (vx    :s8 :init 1)
    (timer :u8 :init 14)
    (hp    :u8 :init 3)
    (:state :patrol
      (:enter
        (set! (self timer) 14))
      (:tick
        (add! (self x) (self vx))
        (dec! (self timer))
        (gwhen (zero? (self timer))
          (neg! (self vx))
          (go-state :hop))))
    (:state :hop
      (:enter
        (set! (self timer) 10)
        (dec! (self y) 4))
      (:tick
        (dec! (self timer))
        (gwhen (zero? (self timer))
          (inc! (self y) 4)
          (go-state :patrol)))))

  (emit-entity-oam-sync 'slime :oam-slot-base 1 :tile 2 :palette 1)

  ;; -------------------------------------------------------------------------
  ;; 3B. 4-Channel GBC APU Driver, Dash SFX & Upbeat Dungeon Arena BGM
  ;; -------------------------------------------------------------------------
  (emit-audio-driver :bank :rom0 :wram-bank 0)

  (def-sfx SfxArenaDash (:channel :ch1 :bank :rom0)
    (:frames 4 :sweep #x16 :duty 2 :env #xF0 :note :e5)
    (:frames 6 :sweep #x00 :duty 2 :env #xF2 :note :b5))

  (def-song ArenaTheme (:ticks-per-row 6 :title "SLIME ARENA" :artist "CHROMA" :bank :auto)
    (:ch1 :d5 :f5 :a5 :g5 :f5 :e5 :d5 :a4 :c5 :e5 :g5 :f5 :e5 :d5 :c5 :a4)
    (:ch2 :a4 :d5 :f5 :d5 :a4 :c5 :e5 :c5 :g4 :c5 :e5 :c5 :a4 :c#5 :e5 :a4)
    (:ch3 :d3 :d3 :d4 :d3 :c3 :c3 :c4 :c3 :g3 :g3 :g4 :g3 :a3 :a3 :a4 :a3)
    (:ch4 :c4 :g6 :e5 :g6 :c4 :g6 :e5 :c6 :c4 :g6 :e5 :g6 :c4 :e5 :g6 :e5))

  ;; -------------------------------------------------------------------------
  ;; 4. Interrupt Vector ($0040) & Cartridge Entry ($0100)
  ;; -------------------------------------------------------------------------
  (definterrupt +vec-vblank+ VBlankVector
    (jp VBlankHandler))

  (defproc EntryPoint (:bank :rom0 :fixed-address #x0100)
    (nop)
    (jp Start))

  ;; -------------------------------------------------------------------------
  ;; 5. Initialization ($0150)
  ;; -------------------------------------------------------------------------
  (defproc Start (:bank :rom0 :fixed-address #x0150)
    (di)
    (ld :sp #xFFFE)

    ;; Wait for VBlank and safely turn off LCD before VRAM/OAM/palette writes
    (lcd-off-safe)

    (xor-a :a)
    (ldh (:ff00+ +rSCX+) :a)
    (ldh (:ff00+ +rSCY+) :a)
    (ldh (:ff00+ +rVBK+) :a)

    ;; Initialize MBC5 ROMX bank shadow variable & hardware bank 1
    (ld :a 1)
    (ldh (:ff00+ hCurrentRomBank) :a)
    (ld (:@ +mbc5-rom-bank-lo+) :a)

    ;; Clear WRAM $C000..$C0FF and OAM $FE00..$FE9F
    (fill-bytes +wram0-base+ 0 256)
    (fill-bytes +oam-base+ 0 160)

    ;; Initialize typed WRAM structs & slime entity pool from schemas
    (emit-init-struct 'game)
    (emit-init-struct 'player)
    (emit-entity-init-pool 'slime)

    ;; Spawn 4 slimes across the arena with alternating patrol velocities
    (%emit-spawn-slime-at  72  48  1)
    (%emit-spawn-slime-at 104  64 -1)
    (%emit-spawn-slime-at  56  96  1)
    (%emit-spawn-slime-at 120 104 -1)

    ;; Load DMG fallback palettes
    (ld :a #xE4)
    (ldh (:ff00+ +rBGP+) :a)
    (ldh (:ff00+ +rOBP0+) :a)
    (ld :a #xD2)
    (ldh (:ff00+ +rOBP1+) :a)

    ;; Load 8 CGB BG + 8 CGB OBJ palettes
    (load-cgb-bg-palettes ArenaBgPalettes 64)
    (load-cgb-obj-palettes ArenaObjPalettes 64)

    ;; Upload 4 8x8 tiles (64 bytes) to VRAM bank 0 ($8000)
    (xor-a :a)
    (ldh (:ff00+ +rVBK+) :a)
    (copy-bytes ArenaTiles +vram-tiles+ 64)

    ;; Build 32x32 BG floor tilemap (tile 0) + 20x18 brick border wall (tile 3)
    (fill-bytes +vram-map0+ 0 1024)
    ;; Top wall (row 0, cols 0..19) & bottom wall (row 17, cols 0..19)
    (fill-bytes +vram-map0+ 3 20)
    (fill-bytes (+ +vram-map0+ (* 17 32)) 3 20)
    ;; Left wall (col 0, rows 0..17) & right wall (col 19, rows 0..17)
    (ld :hl +vram-map0+)
    (ld :de 32)
    (ld :b 18)
    (label .leftWall)
    (ld (:hl) 3)
    (add :hl :de)
    (dec :b)
    (jr :nz .leftWall)

    (ld :hl (+ +vram-map0+ 19))
    (ld :de 32)
    (ld :b 18)
    (label .rightWall)
    (ld (:hl) 3)
    (add :hl :de)
    (dec :b)
    (jr :nz .rightWall)

    ;; Populate CGB VRAM bank 1 BG attributes: checkered floor (pal 0/1) + stone wall (pal 2)
    (ld :a 1)
    (ldh (:ff00+ +rVBK+) :a)
    (ld :hl +vram-map0+)
    (ld :bc 1024)
    (label .fillAttr)
    (ld :a :l)
    (xor-a :h)
    (and-a #x01)
    (ld (:hl+) :a)
    (dec :bc)
    (ld :a :b)
    (or-a :c)
    (jr :nz .fillAttr)

    ;; Paint border rows & columns with palette 2 (warm stone wall)
    (fill-bytes +vram-map0+ 2 20)
    (fill-bytes (+ +vram-map0+ (* 17 32)) 2 20)
    (ld :hl +vram-map0+)
    (ld :de 32)
    (ld :b 18)
    (label .leftAttr)
    (ld (:hl) 2)
    (add :hl :de)
    (dec :b)
    (jr :nz .leftAttr)

    (ld :hl (+ +vram-map0+ 19))
    (ld :de 32)
    (ld :b 18)
    (label .rightAttr)
    (ld (:hl) 2)
    (add :hl :de)
    (dec :b)
    (jr :nz .rightAttr)

    ;; Restore VRAM bank 0
    (xor-a :a)
    (ldh (:ff00+ +rVBK+) :a)

    ;; Seed initial OAM entries (Sprite 0 player + Sprites 1..4 slimes) while LCD is off
    (call-sub SyncPlayerOam)
    (call-sub SLIME_SYNC_OAM)

    ;; Initialize 4-channel GBC APU & start dungeon arena BGM (after WRAM0 clear!)
    (call-sub ChromaAudioInit)
    (emit-play-song 'ArenaTheme)

    ;; Enable LCD ($93: LCD on | BG tiles $8000 | OBJ on | BG on) & VBlank IRQ
    (lcd-on #x93)
    (xor-a :a)
    (ldh (:ff00+ +rIF+) :a)
    (ld :a #x01)
    (ldh (:ff00+ +rIE+) :a)
    (ei)
    (jp MainLoop))

  ;; -------------------------------------------------------------------------
  ;; 6. Main Game Loop (HALT-paced VBlank Frame Tick)
  ;; -------------------------------------------------------------------------
  (defproc MainLoop (:bank :rom0)
    (label .waitFrame)
    (halt)
    (nop)
    (goal
      (gwhen (zero? (field game vblank-flag))
        (asm (jr .waitFrame)))
      (set! (field game vblank-flag) 0)
      (inc! (field game frame))
      (gcall ReadJoypad)
      (gcall UpdatePlayer)
      (asm (emit-entity-tick-all 'slime))
      (gcall SyncPlayerOam)
      (gcall SLIME_SYNC_OAM)
      (asm (emit-audio-tick)))
    (jp MainLoop))

  ;; -------------------------------------------------------------------------
  ;; 7. VBlank ISR & Joypad Reader
  ;; -------------------------------------------------------------------------
  (defproc VBlankHandler (:bank :rom0)
    (with-saved-regs (:af :bc :de :hl)
      (goal
        (set! (field game vblank-flag) 1)))
    (reti))

  (defproc ReadJoypad (:bank :rom0)
    (goal
      (set! (field game prev-joypad) (field game joypad)))
    (read-joypad-mask)
    (let ((joy-lbl (field-label (find-field-schema (find-struct-schema 'game) 'joypad))))
      (emit-asm :ld (list :@ joy-lbl) :a))
    (ret))

  ;; -------------------------------------------------------------------------
  ;; 8. Player Gameplay Update (Pure GOAL Static-Lisp) & OAM Sync
  ;; -------------------------------------------------------------------------
  (defproc UpdatePlayer (:bank :rom0)
    (goal
      ;; Count down active dash timer and clear :dashing when expired
      (gwhen (nonzero? (field player dash-timer))
        (dec! (field player dash-timer))
        (gwhen (zero? (field player dash-timer))
          (clear-flag! (field player flags) :dashing)
          (set! (field player state) :idle)))

      ;; Smooth 8.8 fixed-point D-pad movement (+1.5 / -1.5 px/frame)
      (gwhen (button-held? :right (field game joypad))
        (clear-flag! (field player flags) :facing-left)
        (add! (field player x) 1.5)
        (clamp! (field player x) 16.0 152.0))

      (gwhen (button-held? :left (field game joypad))
        (set-flag! (field player flags) :facing-left)
        (sub! (field player x) 1.5)
        (clamp! (field player x) 16.0 152.0))

      (gwhen (button-held? :up (field game joypad))
        (sub! (field player y) 1.5)
        (clamp! (field player y) 24.0 144.0))

      (gwhen (button-held? :down (field game joypad))
        (add! (field player y) 1.5)
        (clamp! (field player y) 24.0 144.0))

      ;; Update :idle / :move state when not dashing
      (gwhen (zero? (field player dash-timer))
        (gif (or (button-held? :right (field game joypad))
                 (button-held? :left  (field game joypad))
                 (button-held? :up    (field game joypad))
                 (button-held? :down  (field game joypad)))
             (set! (field player state) :move)
             (set! (field player state) :idle)))

      ;; Pressing :a triggers cross-bank ROMX ScoreBonusFar dash + score bonus + dash SFX!
      (gwhen (and (button-held? :a (field game joypad))
                  (zero? (field player dash-timer)))
        (asm (emit-far-call 'ScoreBonusFar))
        (asm (emit-play-sfx 'SfxArenaDash))))
    (ret))

  (defproc SyncPlayerOam (:bank :rom0)
    (goal
      (set! (:var hOamTmp) (high16 (field player y)))
      (asm
        (ld :a (:@ hOamTmp))
        (ld (:@ #xFE00) :a))
      (set! (:var hOamTmp) (high16 (field player x)))
      (asm
        (ld :a (:@ hOamTmp))
        (ld (:@ #xFE01) :a)
        (ld :a 1)
        (ld (:@ #xFE02) :a))
      (gif (flag? (field player flags) :facing-left)
           (set! (:var hOamTmp) #x20)
           (set! (:var hOamTmp) #x00))
      (gwhen (flag? (field player flags) :dashing)
        (set! (:var hOamTmp) (logior (:var hOamTmp) #x02)))
      (asm
        (ld :a (:@ hOamTmp))
        (ld (:@ #xFE03) :a)))
    (ret))

  ;; -------------------------------------------------------------------------
  ;; 9. Cross-Bank ROMX Proc (Packed into MBC5 Bank >= 1 via :bank :auto)
  ;; -------------------------------------------------------------------------
  (defproc ScoreBonusFar (:bank :auto)
    (goal
      (inc! (field player score))
      (set-flag! (field player flags) :dashing)
      (set! (field player state) :dash)
      (set! (field player dash-timer) 10))
    (ret))

  ;; -------------------------------------------------------------------------
  ;; 10. Crisp CGB Visual Assets (Tileset + 8 BG & 8 OBJ Palettes)
  ;; -------------------------------------------------------------------------
  (deftileset 'ArenaTiles
    '(;; Tile 0: subtle arena stone floor tile
      ("........"
       ".111111."
       ".1....1."
       ".1..1.1."
       ".1....1."
       ".111111."
       "........"
       "....1...")
      ;; Tile 1: hero knight sprite (helmet crest, visor, armor & shield)
      ("..3113.."
       ".311113."
       ".323323."
       ".322223."
       "31322313"
       "31322313"
       ".32..23."
       ".33..33.")
      ;; Tile 2: cute bouncing CGB slime sprite (domed highlight + eyes)
      ("..3333.."
       ".312223."
       "31222223"
       "32322323"
       "32222223"
       "32222223"
       ".322223."
       "..3333..")
      ;; Tile 3: arena border brick wall tile
      ("33333333"
       "31123112"
       "32223222"
       "33333333"
       "23112311"
       "23222322"
       "33333333"
       "32223222"))
    :bank :rom0)

  ;; 8 CGB BG palettes (dungeon slate/indigo floor, warm stone wall, accent themes)
  (defpalette 'ArenaBgPalettes :bg 0
    '("#283044" "#38445E" "#5A6C8E" "#161B28"   ; BG0: Deep slate floor A
      "#242B3E" "#343F58" "#526384" "#141824"   ; BG1: Deep slate floor B
      "#F0D8A8" "#C89860" "#7C5430" "#281810"   ; BG2: Arena brick wall
      "#E0F8E8" "#78D898" "#308850" "#103018"   ; BG3: Emerald moss
      "#F8F8F8" "#B0B8C8" "#586070" "#181C24"   ; BG4: Steel
      "#FFF0D0" "#F0A040" "#A04818" "#301008"   ; BG5: Torch amber
      "#E0F8FF" "#60C8E8" "#207098" "#082038"   ; BG6: Crystal cyan
      "#F8E0FF" "#C870E8" "#703098" "#280838")  ; BG7: Arcane violet
    :bank :rom0)

  ;; 8 CGB OBJ palettes (color 0 transparent)
  (defpalette 'ArenaObjPalettes :obj 0
    '("#000000" "#F8D848" "#D0E0F0" "#181828"   ; OBJ0: Golden knight hero
      "#000000" "#E8FFF0" "#38E068" "#104020"   ; OBJ1: Emerald slime
      "#000000" "#FFF8C0" "#F88820" "#481008"   ; OBJ2: Dashing hero flare
      "#000000" "#F0E0FF" "#B850F0" "#301048"   ; OBJ3: Violet slime
      "#000000" "#E0F8FF" "#38C8F8" "#103850"   ; OBJ4: Cyan slime
      "#000000" "#FFF0E0" "#F85050" "#481018"   ; OBJ5: Ruby slime
      "#000000" "#FFFFFF" "#B0B8C8" "#202430"   ; OBJ6: Silver
      "#000000" "#FFFFD0" "#D8C040" "#383010")  ; OBJ7: Gold
    :bank :rom0))

(defun build-chroma-slime-arena (&key rom-path sym-path)
  "Build and assemble the CHROMA-SLIME-ARENA playable GOAL GBC mini-game.
Optionally writes .gbc and .sym files when ROM-PATH is supplied."
  (let ((prog (chroma-slime-arena)))
    (when (and rom-path (fboundp 'write-rom-files))
      (funcall 'write-rom-files prog rom-path :sym-path sym-path))
    prog))
