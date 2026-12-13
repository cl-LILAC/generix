; Generix GBC Studio Phase 1 — Minimal RGBDS CGB Test ROM
;
; Assemble with RGBDS v1.x:
;   rgbasm -o test_rom.o tests/gbc-fixtures/test_rom.asm
;   rgblink -n tests/gbc-fixtures/test_rom.sym -o tests/gbc-fixtures/test_rom.gbc test_rom.o
;   rgbfix -v -p 0xFF -C tests/gbc-fixtures/test_rom.gbc
;
; Behavior:
;   - Configures 8 CGB BG palettes + 8 CGB OBJ palettes (+ DMG fallback palettes)
;   - Loads 4 distinct 8x8 tiles into VRAM $8000 and builds a colorful BG tilemap
;   - Places 4 visible sprites in OAM ($FE00..$FE0F)
;   - Increments live WRAM frame counter at $C000 on every VBlank
;   - Stores active-high joypad mask at $C001 (matches GB_key_mask_t bit order)
;   - Moves Sprite 0 X ($C002 / OAM $FE01) and Y ($C003 / OAM $FE00) from D-pad

DEF rJOYP EQU $FF00
DEF rIF   EQU $FF0F
DEF rLCDC EQU $FF40
DEF rSTAT EQU $FF41
DEF rSCY  EQU $FF42
DEF rSCX  EQU $FF43
DEF rLY   EQU $FF44
DEF rBGP  EQU $FF47
DEF rOBP0 EQU $FF48
DEF rOBP1 EQU $FF49
DEF rVBK  EQU $FF4F
DEF rBCPS EQU $FF68
DEF rBCPD EQU $FF69
DEF rOCPS EQU $FF6A
DEF rOCPD EQU $FF6B
DEF rIE   EQU $FFFF

DEF OAM_BASE   EQU $FE00
DEF VRAM_TILES EQU $8000
DEF VRAM_MAP0  EQU $9800

; ---------------------------------------------------------------------------
; WRAM Variables ($C000..)
; ---------------------------------------------------------------------------
SECTION "WRAM", WRAM0[$C000]
wFrameCounter:: ds 1    ; $C000 — incremented every VBlank
wJoypadState::  ds 1    ; $C001 — bit0=R,1=L,2=U,3=D,4=A,5=B,6=Sel,7=Start
wSprite0X::     ds 1    ; $C002 — Sprite 0 OAM X coordinate
wSprite0Y::     ds 1    ; $C003 — Sprite 0 OAM Y coordinate
wVBlankFlag::   ds 1    ; $C004 — set to 1 by VBlank ISR

; ---------------------------------------------------------------------------
; Interrupt Vectors
; ---------------------------------------------------------------------------
SECTION "VBlankVector", ROM0[$0040]
VBlankVector::
    jp VBlankHandler

; ---------------------------------------------------------------------------
; Cartridge Header ($0100..$014F)
; ---------------------------------------------------------------------------
SECTION "Header", ROM0[$0100]
EntryPoint::
    nop
    jp Start

    ds $0134 - @, 0
RomTitle:
    db "GXGBCTEST"
    ds $0150 - @, 0

; ---------------------------------------------------------------------------
; Main Program ($0150..)
; ---------------------------------------------------------------------------
SECTION "Main", ROM0[$0150]
Start::
    di
    ld sp, $FFFE

    ; Wait until VBlank before disabling LCD
.waitVBlank:
    ldh a, [rLY]
    cp 144
    jr c, .waitVBlank

    xor a
    ldh [rLCDC], a
    ldh [rSCX], a
    ldh [rSCY], a
    ldh [rVBK], a

    ; Clear WRAM $C000..$C0FF
    ld hl, $C000
    ld b, 0             ; 256 bytes
    xor a
.clearWram:
    ld [hl+], a
    dec b
    jr nz, .clearWram

    ; Load DMG fallback palettes
    ld a, $E4
    ldh [rBGP], a
    ldh [rOBP0], a
    ld a, $D2
    ldh [rOBP1], a

    ; Load 8 CGB BG palettes (64 bytes)
    ld a, $80
    ldh [rBCPS], a
    ld hl, BgPalettes
    ld b, 64
.loadBgPal:
    ld a, [hl+]
    ldh [rBCPD], a
    dec b
    jr nz, .loadBgPal

    ; Load 8 CGB OBJ palettes (64 bytes)
    ld a, $80
    ldh [rOCPS], a
    ld hl, ObjPalettes
    ld b, 64
.loadObjPal:
    ld a, [hl+]
    ldh [rOCPD], a
    dec b
    jr nz, .loadObjPal

    ; Copy 4 8x8 tiles (64 bytes) into VRAM bank 0 at $8000
    xor a
    ldh [rVBK], a
    ld hl, TileData
    ld de, VRAM_TILES
    ld b, 64
.copyTiles:
    ld a, [hl+]
    ld [de], a
    inc de
    dec b
    jr nz, .copyTiles

    ; Fill BG tilemap $9800..$9BFF (1024 bytes) with checkerboard of tiles 0 and 1
    ld hl, VRAM_MAP0
    ld bc, 1024
.fillMap:
    ld a, l
    xor h
    and $01
    ld [hl+], a
    dec bc
    ld a, b
    or c
    jr nz, .fillMap

    ; Fill CGB BG attribute map in VRAM bank 1 with cycling palettes 0..3
    ld a, 1
    ldh [rVBK], a
    ld hl, VRAM_MAP0
    ld bc, 1024
.fillAttr:
    ld a, l
    rrca
    and $03
    ld [hl+], a
    dec bc
    ld a, b
    or c
    jr nz, .fillAttr

    xor a
    ldh [rVBK], a

    ; Clear all 40 OAM entries ($FE00..$FE9F)
    ld hl, OAM_BASE
    ld b, 160
    xor a
.clearOam:
    ld [hl+], a
    dec b
    jr nz, .clearOam

    ; Initialize Sprite 0 position in WRAM
    ld a, 48
    ld [wSprite0X], a
    ld a, 48
    ld [wSprite0Y], a

    ; Seed 4 visible OAM sprites ($FE00..$FE0F)
    ld hl, InitialSprites
    ld de, OAM_BASE
    ld b, 16
.copyOam:
    ld a, [hl+]
    ld [de], a
    inc de
    dec b
    jr nz, .copyOam

    ; Enable LCD: LCD on ($80) | BG tiles $8000 ($10) | OBJ on ($02) | BG on ($01)
    ld a, $93
    ldh [rLCDC], a

    ; Enable VBlank interrupt only
    xor a
    ldh [rIF], a
    ld a, $01
    ldh [rIE], a
    ei

MainLoop::
    ; Sleep until VBlank ISR sets wVBlankFlag
.waitFrame:
    halt
    nop
    ld a, [wVBlankFlag]
    or a
    jr z, .waitFrame
    xor a
    ld [wVBlankFlag], a

    ; Increment live frame counter at $C000
    ld hl, wFrameCounter
    inc [hl]

    ; Read joypad & update Sprite 0 position + OAM during VBlank
    call ReadJoypad
    call UpdateSprite0

    jr MainLoop

; ---------------------------------------------------------------------------
; VBlank ISR
; ---------------------------------------------------------------------------
VBlankHandler::
    push af
    ld a, 1
    ld [wVBlankFlag], a
    pop af
    reti

; ---------------------------------------------------------------------------
; ReadJoypad — stores active-high button bitmask in wJoypadState ($C001)
; ---------------------------------------------------------------------------
ReadJoypad::
    ld a, $20               ; Select D-pad (P14 low)
    ldh [rJOYP], a
    ldh a, [rJOYP]
    ldh a, [rJOYP]
    ldh a, [rJOYP]
    cpl
    and $0F
    ld b, a                 ; bits 0..3 = Right, Left, Up, Down

    ld a, $10               ; Select Buttons (P15 low)
    ldh [rJOYP], a
    ldh a, [rJOYP]
    ldh a, [rJOYP]
    ldh a, [rJOYP]
    cpl
    and $0F
    swap a                  ; bits 4..7 = A, B, Select, Start
    or b
    ld [wJoypadState], a

    ld a, $30               ; Deselect both lines
    ldh [rJOYP], a
    ret

; ---------------------------------------------------------------------------
; UpdateSprite0 — adjusts Sprite 0 X/Y from D-pad and writes OAM entry 0
; ---------------------------------------------------------------------------
UpdateSprite0::
    ld a, [wJoypadState]
    ld b, a

    ; Bit 0 = Right
    bit 0, b
    jr z, .checkLeft
    ld hl, wSprite0X
    ld a, [hl]
    cp 160
    jr nc, .checkLeft
    inc [hl]

.checkLeft:
    ; Bit 1 = Left
    bit 1, b
    jr z, .checkUp
    ld hl, wSprite0X
    ld a, [hl]
    cp 9
    jr c, .checkUp
    dec [hl]

.checkUp:
    ; Bit 2 = Up
    bit 2, b
    jr z, .checkDown
    ld hl, wSprite0Y
    ld a, [hl]
    cp 17
    jr c, .checkDown
    dec [hl]

.checkDown:
    ; Bit 3 = Down
    bit 3, b
    jr z, .writeOam
    ld hl, wSprite0Y
    ld a, [hl]
    cp 152
    jr nc, .writeOam
    inc [hl]

.writeOam:
    ; Still in early VBlank (Mode 1), safe to update OAM directly
    ld a, [wSprite0Y]
    ld [OAM_BASE + 0], a
    ld a, [wSprite0X]
    ld [OAM_BASE + 1], a
    ret

; ---------------------------------------------------------------------------
; Static Assets: Tiles, Palettes, Initial OAM Sprites
; ---------------------------------------------------------------------------
SECTION "Assets", ROM0

; 4 simple 8x8 2bpp tiles (16 bytes each = 64 bytes)
TileData:
    ; Tile 0: subtle woven background pattern (colors 0 & 1)
    db $AA, $00, $55, $00, $AA, $00, $55, $00
    db $AA, $00, $55, $00, $AA, $00, $55, $00
    ; Tile 1: solid framed block (colors 1, 2, 3)
    db $FF, $FF, $81, $FF, $BD, $C3, $A5, $DB
    db $A5, $DB, $BD, $C3, $81, $FF, $FF, $FF
    ; Tile 2: diamond sprite (colors 0, 1, 2, 3)
    db $18, $00, $3C, $18, $7E, $3C, $FF, $7E
    db $FF, $7E, $7E, $3C, $3C, $18, $18, $00
    ; Tile 3: star/cross sprite
    db $18, $18, $18, $3C, $3C, $7E, $FF, $FF
    db $FF, $FF, $3C, $7E, $18, $3C, $18, $18

; 8 CGB BG palettes (4 colors x 2 bytes RGB555 little-endian = 64 bytes)
BgPalettes:
    dw $7FFF, $7E52, $5D45, $2882   ; Pal 0: Sky blue theme
    dw $77DF, $3FA8, $1A44, $08C1   ; Pal 1: Emerald theme
    dw $7FDF, $2ADF, $113B, $084F   ; Pal 2: Sunset theme
    dw $7F5F, $6D9F, $4498, $204B   ; Pal 3: Violet theme
    dw $7FFF, $5AD6, $294A, $0842   ; Pal 4: Neutral steel
    dw $7FFF, $03FF, $027F, $001F   ; Pal 5: Amber/crimson
    dw $7FFF, $7FE0, $5280, $2100   ; Pal 6: Cyan/teal
    dw $7FFF, $7C1F, $4010, $1004   ; Pal 7: Magenta

; 8 CGB OBJ palettes (color 0 transparent)
ObjPalettes:
    dw $0000, $03FF, $001F, $000F   ; OBJ 0: Gold / Red
    dw $0000, $7FE0, $5280, $2100   ; OBJ 1: Cyan / Teal
    dw $0000, $03E0, $0240, $0100   ; OBJ 2: Bright Green
    dw $0000, $7C1F, $5014, $280A   ; OBJ 3: Pink / Magenta
    dw $0000, $7FFF, $5AD6, $294A   ; OBJ 4: Silver
    dw $0000, $02DF, $015F, $0017   ; OBJ 5: Orange
    dw $0000, $7E8C, $6D64, $4440   ; OBJ 6: Azure
    dw $0000, $5BFF, $39DF, $18CF   ; OBJ 7: Peach

; 4 visible OAM sprites (Y, X, Tile, Flags)
InitialSprites:
    db 48,  48, $01, $00            ; Sprite 0: screen (40,32), tile 1, pal 0
    db 48,  80, $02, $01            ; Sprite 1: screen (72,32), tile 2, pal 1
    db 80, 112, $03, $02            ; Sprite 2: screen (104,64), tile 3, pal 2
    db 112, 64, $03, $23            ; Sprite 3: screen (56,96), tile 3, pal 3 + X-flip
