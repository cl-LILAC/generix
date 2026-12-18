# CHROMA Studio — Field Guide

**CHROMA Studio** is the Generix app for playing, building and debugging Game Boy Color games.
**CHROMA** is the language for writing those games, implemented in Common Lisp.
**CHROMA Asset Editors** is a separate window for palettes, tiles and rooms.

---

## 1. Launch & Controls

Open Meta-Run and search for **CHROMA Studio**. Choose **OPEN** → **CHROMA** for
the built-in CHROMA Quest, Slime Arena and CHROMA Demo programs. Use **MCP**
to toggle the [live agent connection](gbc-mcp-server.md). To open the separate
editors, search Meta-Run for **CHROMA Asset Editors**.

The commands `open-chroma` and `open-gbc-studio` both open CHROMA Studio.
`open-chroma-visual-studio` opens CHROMA Asset Editors.

```sh
make gbc gamepad gbc-mcp-core            # build C shims and a headless MCP core
```

| Action | Keyboard | Gamepad (`evdev`) |
|---|---|---|
| D-Pad / A / B | Arrows or `WASD` · `Z`/`J` · `X`/`K` | D-Pad or Left Stick · South (A) · East (B) |
| Start / Select | `Enter` · `Right Shift` | `Start` · `Select` |
| Run / Frame / Step / BP | `F5` · `F6` · `F7` · `F9` | — |
| Open ROM / Reload / Mute | `Ctrl+O` · `Ctrl+R` · `Ctrl+M` | — |
| Rewind / Fast-Forward (`1x/2x/4x`) | `Backspace` · `Tab` | `L1` (hold) · `R1` (hold) |
| View Modes (Debug / Play / Blinken) | `Ctrl+1` · `Ctrl+2` (`F11`) · `Ctrl+3` | — |

**7 Inspector Tabs (Debug mode):** `CPU` · `VRAM` · `OAM` · `Memory` · `Breaks` · `RAM` (Search/Watch + BG/OBJ/WIN toggles) · `CDL` (Stage-1/2 coverage & lifter).

---

## 2. Minimal CHROMA Game Skeleton (All 3 Layers + Audio)

Every layer compiles down to real SM83 machine code + MBC5 `.gbc` + `.sym`. Copy and tweak in `#:generix.chroma`:

```lisp
(in-package #:generix.chroma)

(defchroma-program my-game (:title "MYGAME" :cgb-mode :cgb-only :mbc :mbc5)
  ;; Assets (compiled straight to 2bpp VRAM / RGB555 CGB palettes / ROMX tables)
  (defpalette bg-pal-0  :bg 0 '("#0B1020" "#2A4D69" "#63ACE5" "#E7EFF6"))
  (defpalette obj-pal-0 :obj 0 '("#000000" "#F25F5C" "#FFE066" "#FFFFFF"))
  (deftile hero-tile
    "..####.."
    ".#++++#."
    "#+#++#+#"
    "#++++++#"
    ".#++++#."
    "..#..#.."
    ".##..##."
    "........")

  ;; Audio (4-channel SM83 APU driver + Thor Tracker .uge v5/v6 import)
  (def-sfx sfx-blip :ch1 :regs '(#x16 #x80 #xF2 #x00 #x86))
  (def-song bgm-main :ticks-per-row 8 :ch1 '((:c4 4) (:e4 4) (:g4 4) (:c5 4)))
  ;; Or import a real Thor Tracker song:
  ;; (import-uge-song "music/main.uge" :name 'bgm-main :bank :romx)

  ;; Layer 2: Typed WRAM struct (:u8 :s8 :u16 :s16 :fixed8.8 :enum :bits)
  (defwram player (:bank 0)
    (x     :fixed8.8 :init 80.0)
    (y     :fixed8.8 :init 72.0)
    (score :u8       :init 0)
    (flags :bits     :names (:dashing :invuln) :init 0))

  ;; Layer 2: Page-aligned SoA entity pool + state machine
  (defentity slime (:pool 4 :bank 0)
    :fields ((x :u8) (y :u8) (timer :u8))
    :states ((:idle   :tick ((goal (inc! (self timer))
                                   (gwhen (>= (self timer) 30)
                                     (set! (self timer) 0)
                                     (go-state :hop)))))
             (:hop    :tick ((goal (inc! (self x)) (go-state :idle))))))

  ;; Layer 3: 20x18 room + '#' solid walls + actors/exits/dialogs
  ;; See apps/chroma/scene-dsl.lisp (`chroma-quest`) for full 2-room setup:
  ;; (defdialog elder-msg "Watch out for slimes!")
  ;; (defscene town-square (:width 20 :height 18 :tiles ... :collision ... :exits ...))

  ;; Layer 1 + Layer 2 entry & VBlank
  (definterrupt :vblank
    (with-saved-regs (:af :bc :de :hl)
      (emit-audio-tick)
      (reti)))

  (defproc start (:bank :rom0 :fixed-address #x0150)
    (asm (:di) (:ld :sp #xDFFF))
    (emit-init-struct 'player)
    (emit-audio-driver)
    (emit-play-song 'bgm-main)
    (asm (:ei))
    (label main-loop)
    (goal (gwhen (button-held? :right) (add! (field player x) 1.5))
          (gwhen (button-held? :a)     (emit-play-sfx 'sfx-blip)))
    (asm (:halt) (:jp 'main-loop))))
```

---

## 3. Live Lisp / Hot-Patch REPL Loop

```lisp
;; Compile & load straight into the open CHROMA Studio window (zero disk round-trip)
(chroma:chroma-compile-and-load 'chroma:chroma-quest)

;; Zero-reset live patches while the game is running
(chroma:chroma-hot-patch-palette m :bg 0 '("#080814" "#305080" "#70B0E0" "#FFFFFF"))
(chroma:chroma-hot-patch-tile    m 1 tile-16-bytes :vram-bank 0)
(chroma:chroma-hot-patch-tilemap m tiles-20x18 :map-base #x9800)

;; Eval a single form string from Workbench and auto-pick the lightest live patch
(chroma:chroma-workbench-eval-and-patch "(defpalette bg-pal-0 :bg 0 '(\"#000000\" \"#444444\" \"#999999\" \"#FFFFFF\"))")

;; Audition any Thor Tracker .uge file directly in SameBoy
(chroma:audition-uge-in-studio "/home/swatson/Repos/homebrew-dev/gbc-puzzler/music/main.uge")

;; Write standalone .gbc + .sym + RGBDS .asm to disk
(chroma:write-rom-and-sym (chroma:assemble-program (chroma:chroma-quest)) "build/quest.gbc")
```

**Built-in examples to crib from:**
- Layer 1 SM83: `apps/chroma/demo-rom.lisp` (`chroma-demo`)
- Layer 2 GOAL + far-call + audio: `apps/chroma/goal-game.lisp` (`chroma-slime-arena`)
- Layer 3 Rooms + NPC dialog + audio: `apps/chroma/scene-dsl.lisp` (`chroma-quest`)

---

## 4. ROM Hacking, CDL Lifting & Power Debugging

```lisp
;; Stage-2 Symbolic CDL lift (hardware rLCDC/rLY names + routine labels, bit-for-bit EQUALP)
(gbc:gbc-cdl-start m)
(gbc:gbc-step-frames m 180)
(let ((src (gbc:lift-rom-to-chroma-stage2 (gbc:gbc-read-region m :rom 0 (gbc:gbc-region-size m :rom))
                                          (gbc:gbc-cdl-snapshot m)
                                          :program-name "lifted-rom")))
  ...)

;; Deterministic lockstep diff (identical seeded SameBoy silicon state)
(gbc:gbc-lockstep-diff "orig.gbc" "patched.gbc" :frames 120)

;; RAM Search (:equal :not-equal :greater :less :changed :unchanged :increased :decreased)
(let ((s (gbc:make-gbc-ram-search :width :u8)))
  (gbc:ram-search-reset s m)
  (gbc:gbc-step-frames m 10)
  (gbc:ram-search-filter s m :increased)
  (gbc:ram-search-results s :limit 16))

;; Toggle BG / OBJ layers live
(gbc:gbc-toggle-layer m :obj)
```

---

## 5. Agent MCP quick sheet

[Choose a transport](gbc-mcp-server.md) and confirm the target before changing a machine. The Handbook's [two-emulator exercise](https://github.com/cl-LILAC/generix-handbook/blob/main/examples/CHROMA.md#chapter-studio-automation) shows how to distinguish an attached window from a separate headless process. These are selected tools.

| Task | MCP Tools |
|---|---|
| Run & see | `gbc_load_rom`, `gbc_step`, `gbc_run_until` (`pc`/`vblank`/`wram_eq`/`ly`/`break`), `gbc_set_input`, `gbc_screenshot` (inline PNG) |
| Debug & rewind | `gbc_status`, `gbc_disassemble`, `gbc_read_memory`, `gbc_write_memory`, `gbc_breakpoints`, `gbc_rewind`, `gbc_eval_debugger` |
| Graphics & RAM | `gbc_tilemap`, `gbc_oam`, `gbc_palettes`, `gbc_ppu_layers`, `gbc_ram_search`, `gbc_symbols` |
| Audio & `.uge` | `gbc_apu_status`, `gbc_capture_audio` (48 kHz RMS/peak + `.wav`), `chroma_import_uge` |
| CDL & ROM hack | `gbc_cdl_control`, `gbc_cdl_export_chroma`, `gbc_lockstep_diff` |
| CHROMA live dev | `chroma_compile`, `chroma_eval`, `chroma_hot_patch`, `chroma_inspect_struct`, `chroma_inspect_entities`, `chroma_inspect_scene`, `chroma_profile_procs`, `chroma_run_scenario` |

Before drawing conclusions from VRAM, WRAM or code coverage, check that the boot ROM has handed control to the game. With `cgb_boot.bin` this can take around 120–130 frames. Check the file size if a synced ROM won't load. A zero-byte placeholder contains no game data. Try a locally built ROM or the **HOMEBREW** picker. After changing the emulation code, rebuild with `make gbc gamepad gbc-mcp-core` if you use the saved server image.
