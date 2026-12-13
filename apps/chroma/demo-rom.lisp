;;;; Pure-Lisp CHROMA Game Boy Color Demo ROM ("CHROMADEMO").
;;;;
;;;; Reproduces the full behavior of tests/gbc-fixtures/test_rom.asm using
;;;; idiomatic CHROMA macros and declarative assets (zero RGBDS required):
;;;;   - 8 CGB BG palettes + 8 CGB OBJ palettes (+ DMG fallback palettes)
;;;;   - 4 distinct 8x8 tiles authored as visual ASCII grids (deftileset)
;;;;   - Colorful checkerboard BG tilemap + CGB VRAM bank 1 attribute map
;;;;   - 4 visible OAM sprites ($FE00..$FE0F)
;;;;   - VBlank ISR at $0040 + HALT-paced main loop
;;;;   - WRAM $C000 frame counter, $C001 active-high joypad mask,
;;;;     $C002/$C003 Sprite 0 X/Y moved live by D-pad
;;;;   - ROMX :auto data blob (DemoBannerBlob) exercising MBC5 multi-bank packing

(in-package #:generix.chroma)

(defchroma-program chroma-demo
    (:title "CHROMADEMO" :cgb-mode :cgb-only :mbc :mbc5 :ram-size 0)

  ;; -------------------------------------------------------------------------
  ;; WRAM Variables ($C000..$C004)
  ;; -------------------------------------------------------------------------
  (defwram-var wFrameCounter (1 :bank 0 :fixed-address #xC000))
  (defwram-var wJoypadState  (1 :bank 0 :fixed-address #xC001))
  (defwram-var wSprite0X     (1 :bank 0 :fixed-address #xC002))
  (defwram-var wSprite0Y     (1 :bank 0 :fixed-address #xC003))
  (defwram-var wVBlankFlag   (1 :bank 0 :fixed-address #xC004))

  ;; -------------------------------------------------------------------------
  ;; Interrupt Vectors ($0040) & Cartridge Entry ($0100)
  ;; -------------------------------------------------------------------------
  (definterrupt +vec-vblank+ VBlankVector
    (asm
      (jp VBlankHandler)))

  (defproc EntryPoint (:bank :rom0 :fixed-address #x0100)
    (asm
      (nop)
      (jp Start)))

  ;; -------------------------------------------------------------------------
  ;; Main Initialization & Frame Loop ($0150)
  ;; -------------------------------------------------------------------------
  (defproc Start (:bank :rom0 :fixed-address #x0150)
    (asm
      (di)
      (ld :sp #xFFFE))

    ;; Safely wait for VBlank and disable LCD before VRAM/palette writes
    (lcd-off-safe)

    (asm
      (xor-a :a)
      (ldh (:ff00+ +rSCX+) :a)
      (ldh (:ff00+ +rSCY+) :a)
      (ldh (:ff00+ +rVBK+) :a)

      ;; Clear WRAM $C000..$C0FF (256 bytes)
      (ld :hl +wram0-base+)
      (ld :b 0)
      (xor-a :a)
      (label .clearWram)
      (ld (:hl+) :a)
      (dec :b)
      (jr :nz .clearWram)

      ;; Load DMG fallback palettes
      (ld :a #xE4)
      (ldh (:ff00+ +rBGP+) :a)
      (ldh (:ff00+ +rOBP0+) :a)
      (ld :a #xD2)
      (ldh (:ff00+ +rOBP1+) :a)

      ;; Load 8 CGB BG palettes (64 bytes, auto-increment)
      (ld :a #x80)
      (ldh (:ff00+ +rBCPS+) :a)
      (ld :hl BgPalettes)
      (ld :b 64)
      (label .loadBgPal)
      (ld :a (:hl+))
      (ldh (:ff00+ +rBCPD+) :a)
      (dec :b)
      (jr :nz .loadBgPal)

      ;; Load 8 CGB OBJ palettes (64 bytes, auto-increment)
      (ld :a #x80)
      (ldh (:ff00+ +rOCPS+) :a)
      (ld :hl ObjPalettes)
      (ld :b 64)
      (label .loadObjPal)
      (ld :a (:hl+))
      (ldh (:ff00+ +rOCPD+) :a)
      (dec :b)
      (jr :nz .loadObjPal)

      ;; Copy 4 8x8 tiles (64 bytes) into VRAM bank 0 at $8000
      (xor-a :a)
      (ldh (:ff00+ +rVBK+) :a)
      (ld :hl TileData)
      (ld :de +vram-tiles+)
      (ld :b 64)
      (label .copyTiles)
      (ld :a (:hl+))
      (ld (:de) :a)
      (inc :de)
      (dec :b)
      (jr :nz .copyTiles)

      ;; Fill BG tilemap $9800..$9BFF (1024 bytes) with tile 0/1 checkerboard
      (ld :hl +vram-map0+)
      (ld :bc 1024)
      (label .fillMap)
      (ld :a :l)
      (xor-a :h)
      (and-a #x01)
      (ld (:hl+) :a)
      (dec :bc)
      (ld :a :b)
      (or-a :c)
      (jr :nz .fillMap)

      ;; Fill CGB BG attribute map in VRAM bank 1 with cycling palettes 0..3
      (ld :a 1)
      (ldh (:ff00+ +rVBK+) :a)
      (ld :hl +vram-map0+)
      (ld :bc 1024)
      (label .fillAttr)
      (ld :a :l)
      (rrca)
      (and-a #x03)
      (ld (:hl+) :a)
      (dec :bc)
      (ld :a :b)
      (or-a :c)
      (jr :nz .fillAttr)

      (xor-a :a)
      (ldh (:ff00+ +rVBK+) :a)

      ;; Clear all 40 OAM entries ($FE00..$FE9F)
      (ld :hl +oam-base+)
      (ld :b 160)
      (xor-a :a)
      (label .clearOam)
      (ld (:hl+) :a)
      (dec :b)
      (jr :nz .clearOam)

      ;; Initialize Sprite 0 position in WRAM
      (ld :a 48)
      (ld (:@ wSprite0X) :a)
      (ld :a 48)
      (ld (:@ wSprite0Y) :a)

      ;; Seed 4 visible OAM sprites ($FE00..$FE0F)
      (ld :hl InitialSprites)
      (ld :de +oam-base+)
      (ld :b 16)
      (label .copyOam)
      (ld :a (:hl+))
      (ld (:de) :a)
      (inc :de)
      (dec :b)
      (jr :nz .copyOam)

      ;; Enable LCD: LCD on ($80) | BG tiles $8000 ($10) | OBJ on ($02) | BG on ($01)
      (ld :a #x93)
      (ldh (:ff00+ +rLCDC+) :a)

      ;; Enable VBlank interrupt only
      (xor-a :a)
      (ldh (:ff00+ +rIF+) :a)
      (ld :a #x01)
      (ldh (:ff00+ +rIE+) :a)
      (ei)
      (jp MainLoop)))

  ;; -------------------------------------------------------------------------
  ;; Main Frame Loop
  ;; -------------------------------------------------------------------------
  (defproc MainLoop (:bank :rom0)
    (asm
      (label .waitFrame)
      (halt)
      (nop)
      (ld :a (:@ wVBlankFlag))
      (or-a :a)
      (jr :z .waitFrame)
      (xor-a :a)
      (ld (:@ wVBlankFlag) :a)

      ;; Increment live WRAM frame counter at $C000
      (ld :hl wFrameCounter)
      (inc (:hl))

      ;; Poll joypad into $C001 and move Sprite 0 during early VBlank
      (call-sub ReadJoypad)
      (call-sub UpdateSprite0)
      (jr MainLoop)))

  ;; -------------------------------------------------------------------------
  ;; VBlank ISR
  ;; -------------------------------------------------------------------------
  (defproc VBlankHandler (:bank :rom0)
    (asm
      (push-r :af)
      (ld :a 1)
      (ld (:@ wVBlankFlag) :a)
      (pop-r :af)
      (reti)))

  ;; -------------------------------------------------------------------------
  ;; ReadJoypad — active-high bitmask into wJoypadState ($C001)
  ;;   bits 0..3 = Right, Left, Up, Down; bits 4..7 = A, B, Select, Start
  ;; -------------------------------------------------------------------------
  (defproc ReadJoypad (:bank :rom0)
    (asm
      (ld :a #x20)
      (ldh (:ff00+ +rJOYP+) :a)
      (ldh :a (:ff00+ +rJOYP+))
      (ldh :a (:ff00+ +rJOYP+))
      (ldh :a (:ff00+ +rJOYP+))
      (cpl)
      (and-a #x0F)
      (ld :b :a)

      (ld :a #x10)
      (ldh (:ff00+ +rJOYP+) :a)
      (ldh :a (:ff00+ +rJOYP+))
      (ldh :a (:ff00+ +rJOYP+))
      (ldh :a (:ff00+ +rJOYP+))
      (cpl)
      (and-a #x0F)
      (swap :a)
      (or-a :b)
      (ld (:@ wJoypadState) :a)

      (ld :a #x30)
      (ldh (:ff00+ +rJOYP+) :a)
      (ret)))

  ;; -------------------------------------------------------------------------
  ;; UpdateSprite0 — moves Sprite 0 X/Y ($C002/$C003 + OAM $FE00/$FE01)
  ;; -------------------------------------------------------------------------
  (defproc UpdateSprite0 (:bank :rom0)
    (asm
      (ld :a (:@ wJoypadState))
      (ld :b :a)

      ;; Bit 0 = Right
      (bit-op 0 :b)
      (jr :z .checkLeft)
      (ld :hl wSprite0X)
      (ld :a (:hl))
      (cp-a 160)
      (jr :nc .checkLeft)
      (inc (:hl))

      (label .checkLeft)
      ;; Bit 1 = Left
      (bit-op 1 :b)
      (jr :z .checkUp)
      (ld :hl wSprite0X)
      (ld :a (:hl))
      (cp-a 9)
      (jr :c .checkUp)
      (dec (:hl))

      (label .checkUp)
      ;; Bit 2 = Up
      (bit-op 2 :b)
      (jr :z .checkDown)
      (ld :hl wSprite0Y)
      (ld :a (:hl))
      (cp-a 17)
      (jr :c .checkDown)
      (dec (:hl))

      (label .checkDown)
      ;; Bit 3 = Down
      (bit-op 3 :b)
      (jr :z .writeOam)
      (ld :hl wSprite0Y)
      (ld :a (:hl))
      (cp-a 152)
      (jr :nc .writeOam)
      (inc (:hl))

      (label .writeOam)
      (ld :a (:@ wSprite0Y))
      (ld (:@ #xFE00) :a)
      (ld :a (:@ wSprite0X))
      (ld (:@ #xFE01) :a)
      (ret)))

  ;; -------------------------------------------------------------------------
  ;; Declarative Visual Assets (Tiles, CGB Palettes, OAM Sprites & ROMX Blob)
  ;; -------------------------------------------------------------------------
  (deftileset 'TileData
    '(;; Tile 0: subtle woven background pattern (colors 0 & 1)
      ("1.1.1.1."
       ".1.1.1.1"
       "1.1.1.1."
       ".1.1.1.1"
       "1.1.1.1."
       ".1.1.1.1"
       "1.1.1.1."
       ".1.1.1.1")
      ;; Tile 1: solid framed block (colors 1, 2, 3)
      ("33333333"
       "32222223"
       "32111123"
       "32122123"
       "32122123"
       "32111123"
       "32222223"
       "33333333")
      ;; Tile 2: diamond sprite (colors 0, 1, 2, 3)
      ("...11..."
       "..1331.."
       ".133331."
       "13333331"
       "13333331"
       ".133331."
       "..1331.."
       "...11...")
      ;; Tile 3: star/cross sprite
      ("...33..."
       "..2332.."
       ".233332."
       "33333333"
       "33333333"
       ".233332."
       "..2332.."
       "...33..."))
    :bank :rom0)

  ;; 8 CGB BG palettes (64 bytes, exact RGB555 words)
  (defpalette 'BgPalettes :bg 0
    '(#x7FFF #x7E52 #x5D45 #x2882   ; Pal 0: Sky blue
      #x77DF #x3FA8 #x1A44 #x08C1   ; Pal 1: Emerald
      #x7FDF #x2ADF #x113B #x084F   ; Pal 2: Sunset
      #x7F5F #x6D9F #x4498 #x204B   ; Pal 3: Violet
      #x7FFF #x5AD6 #x294A #x0842   ; Pal 4: Neutral steel
      #x7FFF #x03FF #x027F #x001F   ; Pal 5: Amber / crimson
      #x7FFF #x7FE0 #x5280 #x2100   ; Pal 6: Cyan / teal
      #x7FFF #x7C1F #x4010 #x1004)  ; Pal 7: Magenta
    :bank :rom0)

  ;; 8 CGB OBJ palettes (64 bytes, color 0 transparent)
  (defpalette 'ObjPalettes :obj 0
    '(#x0000 #x03FF #x001F #x000F   ; OBJ 0: Gold / Red
      #x0000 #x7FE0 #x5280 #x2100   ; OBJ 1: Cyan / Teal
      #x0000 #x03E0 #x0240 #x0100   ; OBJ 2: Bright Green
      #x0000 #x7C1F #x5014 #x280A   ; OBJ 3: Pink / Magenta
      #x0000 #x7FFF #x5AD6 #x294A   ; OBJ 4: Silver
      #x0000 #x02DF #x015F #x0017   ; OBJ 5: Orange
      #x0000 #x7E8C #x6D64 #x4440   ; OBJ 6: Azure
      #x0000 #x5BFF #x39DF #x18CF)  ; OBJ 7: Peach
    :bank :rom0)

  ;; 4 visible initial OAM sprites (Y, X, Tile, Flags)
  (defdata InitialSprites (:bank :rom0)
    (asm
      (db 48  48  #x01 #x00)        ; Sprite 0: screen (40,32), tile 1, pal 0
      (db 48  80  #x02 #x01)        ; Sprite 1: screen (72,32), tile 2, pal 1
      (db 80  112 #x03 #x02)        ; Sprite 2: screen (104,64), tile 3, pal 2
      (db 112 64  #x03 #x23)))      ; Sprite 3: screen (56,96), tile 3, pal 3 + X-flip

  ;; ROMX :auto data blob exercising MBC5 multi-bank auto-packing
  (defblob 'DemoBannerBlob
    (map '(simple-array (unsigned-byte 8) (*)) #'char-code
         "GENERIX CHROMA PHASE 2A GBC DEMO ROM")
    :bank :auto))

(defun build-chroma-demo-rom (&key rom-path sym-path)
  "Build (and assemble when linker is loaded) the CHROMA-DEMO GBC ROM program.
Optionally writes .gbc and .sym files when ROM-PATH is provided."
  (let ((prog (chroma-demo)))
    (when (and rom-path (fboundp 'write-rom-files))
      (funcall 'write-rom-files prog rom-path :sym-path sym-path))
    prog))
