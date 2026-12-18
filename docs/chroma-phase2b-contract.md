# CHROMA Phase 2B — GOAL Gameplay Layer Parallel Contract

## Overview

Phase 2B builds **Layer 2 (GBC GOAL)** cleanly on top of Phase 2A's verified Layer 1
SM83 macro-assembler, MBC5 linker, and CHROMA Studio bridge:
- Typed WRAM structs (`defwram`) with fixed-point 8.8, enums, and bitflags
- Static-Lisp 8-bit/16-bit gameplay expression compiler (`goal`)
- GOAL `defentity` / `defstate` page-aligned Structure-of-Arrays (SoA) state machines
- Ergonomic runtime helpers (MBC5 far-call trampoline, VBlank VRAM write queue, Entity→OAM sync)
- A real playable pure-Lisp CGB mini-game (`chroma-slime-arena`)
- Semantic struct/entity live inspector, live state forcing, per-proc cycle profiler, declarative scenario/invariant runner, and 4 new MCP tools (24 total!)

## Locked Contract Files (DO NOT MODIFY in worker branches)

- `apps/chroma/package.lisp` — all Phase 2A + 2B exports
- `apps/chroma/ir.lisp` — schema structs (`chroma-field-schema`, `chroma-struct-schema`, `chroma-state-schema`, `chroma-entity-schema`), `program-structs`/`program-entities`, `*current-entity-schema*`, `find-struct-schema`, `find-entity-schema`, `find-field-schema`, `find-state-schema`, `decode-field-value`, `encode-field-value`
- All Phase 2A files (`sm83-asm.lisp`, `macros.lisp`, `linker.lisp`, `rgbds-export.lisp`, `assets.lisp`, `demo-rom.lisp`, `studio-bridge.lisp`)
- `generix.asd`, `Makefile` — owned exclusively by the Integrator

## Worker File Ownership

| Track | Worktree / Branch | Owned Files |
|---|---|---|
| **W1: Structs & Static-Lisp Exprs** | `generix-wt-chroma2b-types` (`feat/chroma2b-w1-structs-exprs`) | `apps/chroma/types-exprs.lisp`, `tests/test-chroma-exprs.lisp` |
| **W2: GOAL Entities & Runtime** | `generix-wt-chroma2b-entities` (`feat/chroma2b-w2-entities-runtime`) | `apps/chroma/entities.lisp`, `apps/chroma/runtime.lisp`, `tests/test-chroma-entities.lisp` |
| **W3: Playable GOAL Mini-Game** | `generix-wt-chroma2b-game` (`feat/chroma2b-w3-goal-game`) | `apps/chroma/goal-game.lisp`, `tests/test-chroma-game.lisp` |
| **W4: Semantic Debug, Profiler & Scenarios** | `generix-wt-chroma2b-debug` (`feat/chroma2b-w4-semantic-mcp`) | `apps/chroma/semantic-debug.lisp`, `apps/chroma/scenarios.lisp`, `tests/test-chroma-semantic.lisp` |

## Exact Cross-Track Contracts

### Track 1 (`types-exprs.lisp`)
- `(defwram name (&key (bank 0) fixed-address) &body field-specs)`:
  - Each field spec: `(fname type &key init)` where `type` is one of:
    - `:u8`, `:s8`, `:u16`, `:s16`, `:fixed8.8`
    - `(:enum kw1 kw2 ...)` -> `field-type :enum`, size 1, `enum-values ((kw1 . 0) (kw2 . 1) ...)`
    - `(:bits flag1 flag2 ...)` -> `field-type :bits`, size 1, `bit-names ((flag1 . 0) (flag2 . 1) ...)`
  - Emits WRAM0 (`bank = 0`) or WRAMX (`bank 1..7`) section with base label `<NAME>` and per-field labels `<NAME>.<FIELD>` (using `emit-label` + `emit-space`).
  - Registers `chroma-struct-schema` in `(program-structs *current-program*)`.
- `(emit-init-struct struct-name)`: emits SM83 code initializing every field in `struct-name` to its encoded `:init` value!
- `(goal &body forms)` / `(compile-goal-body forms)` / `(compile-goal-form form)`:
  - Compiles typed Lisp gameplay statements into Layer 1 `emit-asm` instructions:
    - **Places:**
      - `(field struct-name field-name)` -> 1-byte or 2-byte WRAM struct field!
      - `(self field-name)` -> indexes current `*current-entity-schema*`'s SoA array `<ENTITY>.<FIELD>` by register `C` (preserving `C` across every expression/statement!!). For 1-byte SoA fields: `ld hl, <LABEL>; ld b, 0; add hl, bc` (note: always preserve `C`!). For 2-byte SoA fields: low byte in `<FIELD>`, high byte in `<FIELD>_HI`.
      - `(:var sym)` -> 8-bit global RAM label
      - `(:var16 sym)` -> 16-bit little-endian global RAM label
      - `(:io reg)` -> 8-bit hardware register via `ldh`
    - **Statements:**
      - `(set! place expr)` (supports integer, fixed-point float literal for `:fixed8.8`, enum keyword for `:enum`, bitflag keyword/list for `:bits`, another place, or arithmetic expression `(+ a b)`, `(- a b)`, `(logand a b)`, `(logior a b)`, `(logxor a b)`, `(high16 place16)` [integer part of fixed8.8!])
      - `(inc! place &optional (delta 1))`, `(dec! place &optional (delta 1))`
      - `(add! place expr)`, `(sub! place expr)`, `(neg! place)`, `(clamp! place min-val max-val)`
      - `(set-flag! place :flag)`, `(clear-flag! place :flag)`
      - `(gwhen test &body body)`, `(gunless test &body body)`, `(gif test then &optional else)`
      - `(gwhile test &body body)`, `(gtimes (n) &body body)`
      - `(gcall proc-name)` -> emits `call proc-name` (or calls `emit-far-call` if `proc-name` is in a different ROMX bank and `emit-far-call` is fboundp!)
      - `(go-state :state-name)` -> if `*current-entity-schema*` is bound, loads state ID into `A` and calls `(entity-go-state-label *current-entity-schema*)` (preserving `C`!)
      - `(asm ...)` -> splices raw SM83 forms directly!
      - `(progn ...)` -> compiles each subform in sequence.
    - **Tests:**
      - `(zero? x)`, `(nonzero? x)`
      - `(= a b)`, `(/= a b)`, `(< a b)`, `(<= a b)`, `(> a b)`, `(>= a b)` (unsigned 8-bit comparison; also support 16-bit high-byte/word compare when comparing 16-bit places!)
      - `(flag? place :flag)`, `(bit-set? x bit-idx)`, `(state=? place :enum-kw)`
      - `(button-held? button-kw &optional (joy-place '(:var wJoypadState)))`
      - `(not test)`, `(and t1 t2 ...)`, `(or t1 t2 ...)`
  - **CRITICAL INVARIANT:** When `*current-entity-schema*` is non-nil (inside a `defentity` state body), `compile-goal-form` MUST preserve register **`C`** (the current entity slot index `0..pool-1`) across all operations! Use `A`, `B`, `D`, `E`, `H`, `L` as temporaries (or `push bc / pop bc` if `B` is clobbered while keeping `C` intact).

### Track 2 (`entities.lisp`, `runtime.lisp`)
- `(defentity name (&key (pool 8) (bank 0) metasprite (code-bank :rom0)) &body clauses)`:
  - Clauses are either field specs `(fname type &key init)` OR state specs `(:state state-kw (:enter ...) (:tick ...) (:exit ...))`.
  - Automatically prepends implicit fields `(active :u8 :init 0)` and `(state (:enum <state-kws...>) :init <first-state-kw>)`.
  - Allocates SoA WRAM arrays (aligned nicely, 1 array `<NAME>.<FIELD>` of `pool` bytes per 8-bit field; for 16-bit fields, `<NAME>.<FIELD>` + `<NAME>.<FIELD>_HI`, each `pool` bytes!).
  - Registers `chroma-entity-schema` on `*current-program*`.
  - Emits code sections in `code-bank` (`:rom0` default):
    - `<NAME>_INIT_POOL`: clears `ACTIVE[0..pool-1]` to 0.
    - `<NAME>_SPAWN`: finds first slot `C` with `ACTIVE[C]==0`; if none returns `A=#xFF`; else sets `ACTIVE[C]=1`, initializes all fields to `:init`, sets `STATE[C]=0`, calls state 0 `:enter` (if any), returns `A=C`!
    - `<NAME>_DESPAWN`: given slot in `C`, calls current state `:exit` (if any), sets `ACTIVE[C]=0`.
    - `<NAME>_GO_STATE`: given slot in `C` and new state ID in `A`, saves new state ID, calls old state `:exit` (if any), writes `STATE[C]=new_id`, calls new state `:enter` (if any), preserving `C`!
    - `<NAME>_TICK_ALL`: loops `C` from `0` to `pool-1`; if `ACTIVE[C] /= 0`, saves `C` (`push bc`), reads `STATE[C]`, dispatches via `<NAME>_TICK_TABLE` jump table (`call` trampoline so each `:tick` handler ends with `ret`), pops `C` (`pop bc`), increments `C`.
    - Each state's `:enter`, `:tick`, `:exit` bodies are compiled via `(let ((*current-entity-schema* schema)) (compile-goal-body body))` and terminated with `(emit-asm :ret)`!
- `emit-entity-oam-sync (entity-name &key (oam-slot-base 0) (tile 1) (palette 0) (flags 0) (bank :rom0))`:
  - Emits proc `<NAME>_SYNC_OAM` copying active entities' `(Y, X, tile, flags|pal)` into OAM starting at `#xFE00 + (* oam-slot-base 4)` (and setting `Y=0` for inactive slots so despawned entities vanish!). For `:fixed8.8` X/Y fields, uses the high byte (integer pixels)!
- `runtime.lisp`:
  - `(emit-far-call-trampoline &key (bank-hram-var 'hCurrentRomBank))`: emits HRAM var + ROM0 proc `ChromaFarCall` (expects target bank in `A`, target address in `HL`; saves old bank on stack, switches `$2000`, calls `HL` via `jp hl` helper, restores old bank, returns!).
  - `(emit-far-call target-label)`: emits `ld a, (bank target-label); ld hl, target-label; call ChromaFarCall`.
  - `(define-vblank-queue name &key (capacity 16) (bank 0))`: allocates WRAM count + `(addr-lo, addr-hi, val)` entry buffer + emits `<NAME>_INIT`, `<NAME>_PUSH` (`HL`=VRAM addr, `A`=byte), `<NAME>_FLUSH` (fast VBlank drain loop).

### Track 3 (`goal-game.lisp`)
- Defines **`chroma-slime-arena`** (`defchroma-program`) & `build-chroma-slime-arena`:
  - Uses `defwram` (`player` with `x :fixed8.8 :init 48.0`, `y :fixed8.8 :init 64.0`, `hp :u8 :init 10`, `score :u8 :init 0`, `state (:enum :idle :move :dash) :init :idle`, `flags (:bits :facing-left :dashing :invuln) :init 0`; `game` with `frame :u8 :init 0`, `joypad :u8 :init 0`, `mode (:enum :play :win) :init :play`).
  - Uses `defentity` (`slime` `:pool 4` with `x :u8`, `y :u8`, `vx :s8`, `timer :u8`, `(:state :patrol ...)` and `(:state :hop ...)` transitioning via `(go-state :hop)` / `(go-state :patrol)` every 12–16 frames!).
  - Uses `emit-entity-oam-sync` (`oam-slot-base 1`, tile 2, palette 1) + Sprite 0 for `player`!
  - Uses `emit-far-call-trampoline` + a `:bank :auto` ROMX proc `ScoreBonusFar` called via `emit-far-call` when `:a` button is pressed (incrementing `player.score` and setting `:dashing` flag!).
  - Uses `defpalette` + ASCII `deftileset` (arena checkerboard floor, border wall, knight hero sprite, bouncing slime sprite).
- `tests/test-chroma-game.lisp`: compiles `chroma-slime-arena` in pure Lisp and verifies full live gameplay on SameBoy (player fixed-8.8 movement, `:a` far-call dash + score + `:dashing` flag, slimes autonomously transitioning `:patrol` ↔ `:hop`, and >= 5 visible OAM sprites!).

### Track 4 (`semantic-debug.lisp`, `scenarios.lisp`)
- `chroma-read-struct (machine program struct-name)` -> alist/hash-table of decoded fields using `decode-field-value` + raw bytes.
- `chroma-write-struct-field (machine program struct-name field-name value)` -> encodes via `encode-field-value` and writes live WRAM via `gbc-write-u8`.
- `chroma-read-entities (machine program entity-name &key active-only)` -> list of slot plists `(:index i :active-p t :state :patrol :fields (...))` decoded from live SoA WRAM arrays!
- `chroma-force-entity-state (machine program entity-name index state-name)` -> writes state ID live to `STATE[index]`.
- `chroma-profile-procs (machine program &key (frames 2) (max-steps 50000))` -> steps live machine instruction-by-instruction attributing cycles to each ROM section/proc, returning sorted hotspots.
- `scenarios.lisp`: `defgbc-scenario`, `run-gbc-scenario`, `run-scenario-steps` supporting `:boot-cgb`, `:step-frames`, `:hold`, `:snapshot`, `:restore`, `:screenshot`, `:assert-struct`, `:assert-entity-state`, `:assert-oam-count`, `:assert-frame-cpu`, `:assert-sp-above`.
- Registers 4 new MCP tools via `gbc:register-gbc-mcp-tool`:
  `chroma_inspect_struct`, `chroma_inspect_entities`, `chroma_profile_procs`, `chroma_run_scenario`.
  (Auto-called at load time; bringing total MCP tools to 24!)

## Build & Memory Discipline
- **Workers do SOURCE WORK ONLY.** Commit cleanly on your branch when done; the Integrator runs all builds & tests serialized via Switchyard.
