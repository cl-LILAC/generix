# Connecting a client to CHROMA Studio

You press Pause in Studio. The agent says it ran 60 frames. Your screen hasn't moved. Before sending another command, find out which emulator answered.

[`scripts/generix-gbc-mcp`](../scripts/generix-gbc-mcp) speaks newline-delimited JSON-RPC 2.0 over stdio. The MCP title is **CHROMA Studio**, the server ID is `generix-gbc-studio` and the language is **CHROMA**. Only connect clients you trust with your files and Lisp session. A client can load a ROM, write memory, save files and evaluate forms.

## Identify the machine

1. Choose **MCP** in the intended Studio's toolbar. Read the socket path in the status line. If the button already says `MCP*`, leave it alone for now. Pressing it again stops the shared server.
2. Start the client with `--mode attach`. Call `gbc_status` with `{}`. Compare `server_pid` with `(sb-posix:getpid)` in that desktop's Listener. Check `socket_path`, `rom_path` and `rom_crc32_hex`. Read `backend` separately from `model`. The test machine (`mock`) and the emulator (`sameboy`) can both identify as `cgb-e`.
3. Look for `mcp_transport` equal to `live-studio` and `studio_attached` equal to `true`. A PID alone can't distinguish two machines inside the same desktop. With `live-socket` the socket answered but the server's machine has no matching active Studio. With `headless` you're controlling a separate emulator.
4. To retarget a live connection, finish any outstanding requests, stop the shared listener and start it from the desired Studio. Reconnect and repeat the checks. This interrupts other clients of that listener.

The [toolbar](../apps/gbc-studio/studio-ui.lisp) starts one listener per Lisp image, passing it the machine from that window. In [the server](../apps/gbc-studio/mcp-server.lisp), `%mcp-resolve-attached-studio` compares this machine with the active Studio's machine. Opening a second Studio can change the answer without changing where the socket points. The active CHROMA program also lives in the image. Check `active_chroma_program` before a patch.

## Choose the launcher mode

| Flag | If the socket is available | If the socket is unavailable |
| --- | --- | --- |
| `--mode attach` | Bridge to the listener. Startup ROM and backend arguments won't change its machine. | Exit with an error. |
| `--mode headless` | Start an independent emulator. | Start an independent emulator. |
| `--mode auto` (default) | Attach unless you specified `--rom`, `--sym`, `--model` or `--backend`. Any of these requests a separate emulator. | Start an independent headless emulator and lazily attach to the live socket on later calls if headless has no ROM loaded yet (`rom_path` is `null`, `active_chroma_program` is `null`, `rom_crc32` is `0`). |

In `--mode auto`, an active headless debug session is never silently clobbered when Studio enables MCP later: once a ROM or CHROMA program is loaded in headless, calls keep routing to headless until you explicitly switch with `gbc_studio_ui` (`{"action": "attach"}` or `{"action": "reconnect"}`). If a live Studio socket closes while `--mode auto` is connected, any in-flight request IDs receive JSON-RPC `-32000` errors and subsequent calls reconnect automatically once Studio returns (or fall back cleanly to headless).

Both ends default to `$XDG_RUNTIME_DIR/generix/gbc-mcp.sock` and fall back to `/tmp/generix-gbc-mcp.sock`. For two logins choose a private directory per desktop. Set `generix.gbc-studio:*gbc-mcp-socket-path*` in each desktop before enabling MCP. Pass that same absolute path to the client with `--socket`. The `GENERIX_GBC_MCP_SOCKET` environment variable sets the launcher's default only. Don't unlink a live socket.

For a first headless check, run the following from the Generix checkout. The mock backend can answer status but can't run your game.

```sh
make gbc gamepad
printf '%s\n' '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"gbc_status","arguments":{}}}' |
  scripts/generix-gbc-mcp --mode headless --backend mock
```

Use `--backend sameboy` for emulation. The optional `make gbc-mcp-core` writes an executable SBCL image to `build/generix-gbc-mcp.core`. Rebuild it after changing the Lisp sources. To use the current source directly, pass `--core ''`. Headless `--no-chroma` also bypasses the core and leaves the CHROMA system unloaded.

## Configure a trusted client

Replace the example path with the absolute path to the launcher. These configurations require a live listener. For a separate machine, change `attach` to `headless`.

```json
{
  "mcpServers": {
    "generix-gbc": {
      "command": "/path/to/generix/scripts/generix-gbc-mcp",
      "args": ["--mode", "attach"]
    }
  }
}
```

```toml
[mcp_servers.generix-gbc]
command = "/path/to/generix/scripts/generix-gbc-mcp"
args = ["--mode", "attach"]
```

## Discover what this build can do

Ask for `tools/list` on this connection. The running image supplies the schemas, including any tools registered when CHROMA loaded. `resources/list` includes emulator snapshots such as `gbc://state/cpu`. `prompts/list` offers workflows such as `triage_gbc_crash`. Use `resources/read` and `prompts/get` to retrieve them.

- For a stopped game, start with `gbc_status`, `gbc_disassemble` and `gbc_read_memory`. For a visual check, `gbc_screenshot` can return an inline PNG.
- To drive menus and gameplay without alternating `gbc_step(buttons=...)` calls, use `gbc_tap` for a single hold+release tap (`buttons`, `hold_frames`, `release_frames`) or a multi-step `sequence` (`[{"buttons": ["down"]}, {"buttons": ["a"], "release_frames": 15}]`); in live Studio it executes cooperatively in bounded main-loop slices.
- To investigate a bad frame, compare `gbc_oam`, `gbc_tilemap` and `gbc_palettes`. For sound, `gbc_apu_status` describes the channels and `gbc_capture_audio` can export a WAV.
- For a CHROMA build, read `chroma_inspect_program` and `chroma_disassemble_proc` before trying `chroma_hot_patch`. The [field guide](chroma-guide.md) covers the editor and compiler.
- For a worked example, [Can one button press score twice?](https://github.com/cl-LILAC/generix-handbook/blob/main/examples/CHROMA.md#chapter-studio-automation) follows input from a client into the game's own memory. It explains how the button can be up while the game's last sample still says down.

Run `make test-gbc-mcp-stdio test-gbc-mcp-hardening` to exercise the protocol and live attachment paths in a development checkout.

### Two-cartridge link tests

Open LAB → LINK for two independent test LCDs. Pair ROM starts fresh copies of
the current cartridge in private CGB-E cores. Each pad button holds the named
input for three frame intervals and releases it for two. Use the frame buttons
to advance time without input. Unplug and Plug preserve RAM. Close discards
both copies. Loading another cartridge in the main debugger does not change
an existing pair. Pair again to test the new code.

The core and full MCP profiles include `gbc_link`. In a single session, try
these tool arguments in order after compiling a cartridge.

```json
{"action":"start"}
{"action":"step","frames":140}
{"action":"step","frames":3,"buttons_a":["a"],"buttons_b":["b"]}
{"action":"step","frames":5}
{"action":"read","side":"b","address":"$FF01","length":2}
{"action":"screenshot","side":"a","scale":2}
{"action":"disconnect"}
{"action":"step","frames":30}
{"action":"connect"}
{"action":"status"}
{"action":"close"}
```

Start also accepts `rom_a_path` and `rom_b_path` for independent files.
B defaults to A. Neither writes a battery file. The pair belongs to the
debugger machine and is shared with its attached Studio. Step accepts 1–180
intervals of 140,448 ticks at 8 MHz, with button arrays or masks for A and B.
Both masks release on return. For interactive use keep live batches short.
Status reports elapsed intervals, each CPU, SB, SC and clock bits driven
while plugged in. Eight clock bits alone do not prove a byte arrived. Read
the receiver's memory or inspect its screen. Both external clocks will wait
forever. Two internal clocks constitute a wiring error. Use a single clock
producer. Run `python3 tests/test-gbc-link.py` with a rebuilt SameBoy shim
for normal and fast bidirectional tests.
