# CHROMA Studio Dedicated MCP Server

`scripts/generix-gbc-mcp` is a dedicated, dual-mode JSON-RPC 2.0 Model Context Protocol (`2025-06-18`) server giving AI coding agents (Claude Code, Codex, Antigravity, etc.) complete programmatic control over Game Boy Color emulation (`libsameboy`), memory/register/VRAM/OAM/APU inspection, audio capture, rewind, Stage-1 CDL ROM lifting, and the three-layer **CHROMA** compiler and debugger.

The MCP display title is **CHROMA Studio**. The server identifier
`generix-gbc-studio` and tool names such as `gbc_studio_ui` stay stable for clients.

## Dual-Mode Operation

| Mode | Flag | Behavior |
|---|---|---|
| **Auto (default)** | `--mode auto` | Connects to a live CHROMA Studio GUI socket (`$XDG_RUNTIME_DIR/generix/gbc-mcp.sock`) if open; otherwise automatically launches a standalone headless `libsameboy` + CHROMA server over stdio. |
| **Headless Standalone** | `--mode headless` | Always runs headless over stdio with zero Wayland/GUI requirements. Ideal for CLI agents, ROM hacking, Glittersmash/homebrew triage, and CI. |
| **Live GUI Attach** | `--mode attach` | Requires a live CHROMA Studio window with MCP enabled (click **`MCP`** in CHROMA Studio's toolbar or run `(generix.gbc-studio:start-gbc-mcp-server)`). |

### Fast Cold Startup (<150 ms)
Build the optional pre-compiled SBCL executable core once:
```sh
make gbc gamepad gbc-mcp-core
```
When `build/generix-gbc-mcp.core` exists, `scripts/generix-gbc-mcp` uses it automatically for instant startup.

## MCP Capabilities (35 Tools · 7 Resources · 4 Prompts)

### Core Emulator, Vision, Audio & Debugging (22 tools)
- **Lifecycle & Stepping:** `gbc_status`, `gbc_load_rom`, `gbc_reload_rom`, `gbc_step`, `gbc_run_until`, `gbc_set_input`, `gbc_eval_debugger`
- **Memory & Inspection:** `gbc_read_memory`, `gbc_write_memory`, `gbc_disassemble`, `gbc_oam`, `gbc_palettes`, `gbc_tilemap`, `gbc_symbols`, `gbc_breakpoints`
- **Visual & Audio Capture:** `gbc_screenshot` (returns both PNG path/hash and an **inline MCP `image/png`** block by default for `screen`, `tileset`, or `tilemap`), `gbc_apu_status`, `gbc_capture_audio` (real 48 kHz stereo PCM RMS/peak stats + optional `.wav` export)
- **Save States & Rewind:** `gbc_save_state`, `gbc_load_state`, `gbc_rewind`
- **CDL Control:** `gbc_cdl_control` (`start`, `stop`, `reset`, `stats`)

### Stage-1 CDL Lifter & Lockstep Diff (2 tools)
- `gbc_cdl_export_chroma` — lifts live-executed ROM bytes into bit-for-bit re-assemblable CHROMA Layer 1
- `gbc_lockstep_diff` — deterministic SameBoy lockstep diff (FNV-1a framebuffer hashes, CPU registers, WRAM)

### CHROMA Compiler, Semantic Debugger & Wave 3 Tools (11 tools)
- **Layer 1:** `chroma_compile`, `chroma_eval`, `chroma_inspect_program`, `chroma_disassemble_proc`
- **Layer 2:** `chroma_inspect_struct`, `chroma_inspect_entities`, `chroma_profile_procs`, `chroma_run_scenario`
- **Wave 3 (Audio / Scenes / Hot-Patch):** `chroma_hot_patch` (live zero-reset CGB palette patch), `chroma_inspect_scene`, `chroma_import_uge` (Thor Tracker / hUGE `.uge` v5/v6 parser)

### Resources (`resources/list` · `resources/read`)
- `gbc://state/summary`, `gbc://state/cpu`, `gbc://state/oam`, `gbc://state/palettes`, `gbc://state/apu`, `gbc://state/tilemap`, `chroma://program/summary`

### Prompts (`prompts/list` · `prompts/get`)
- `triage_gbc_crash`, `verify_uge_audio`, `lift_rom_to_chroma`, `build_chroma_feature`

## Client Configuration Examples

### Claude Code / Antigravity (`mcpServers` JSON)
```json
{
  "mcpServers": {
    "generix-gbc": {
      "command": "/home/swatson/Repos/lilac/generix/scripts/generix-gbc-mcp",
      "args": ["--mode", "auto"]
    }
  }
}
```

### Codex (`~/.codex/config.toml`)
```toml
[mcp_servers.generix-gbc]
command = "/home/swatson/Repos/lilac/generix/scripts/generix-gbc-mcp"
args = ["--mode", "auto"]
```
