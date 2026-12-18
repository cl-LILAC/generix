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
| `--mode auto` (default) | Attach unless you specified `--rom`, `--sym`, `--model` or `--backend`. Any of these requests a separate emulator. | Start an independent emulator. |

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
- To investigate a bad frame, compare `gbc_oam`, `gbc_tilemap` and `gbc_palettes`. For sound, `gbc_apu_status` describes the channels and `gbc_capture_audio` can export a WAV.
- For a CHROMA build, read `chroma_inspect_program` and `chroma_disassemble_proc` before trying `chroma_hot_patch`. The [field guide](chroma-guide.md) covers the editor and compiler.
- For a worked example, [Can one button press score twice?](https://github.com/cl-LILAC/generix-handbook/blob/main/examples/CHROMA.md#chapter-studio-automation) follows input from a client into the game's own memory. It explains how the button can be up while the game's last sample still says down.

Run `make test-gbc-mcp-stdio test-gbc-mcp-hardening` to exercise the protocol and live attachment paths in a development checkout.
