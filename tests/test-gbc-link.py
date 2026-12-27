"""Exercise the real SameBoy cable through CHROMA Studio's stdio MCP."""
import json
import pathlib
import subprocess
import tempfile

ROOT = pathlib.Path(__file__).resolve().parents[1]


def cartridge(path, value, control):
    # DI, wait a moment on the clock producer, arm SB/SC, await completion,
    # then expose the received byte and active-low A/B/Select/Start in WRAM.
    rom = bytearray(32768)
    rom[0x100:0x104] = bytes.fromhex("00 c3 50 01")
    rom[0x143] = 0x80
    rom[0x14d] = (-sum(rom[0x134:0x14d]) - 25) & 255
    delay = "06 ff 05 20 fd" if control & 1 else ""
    code = bytes.fromhex(f"""f3 af ea 00 c0 {delay} 3e {value:02x} e0 01 3e {control:02x} e0 02
                              f0 02 cb 7f 20 fa f0 01 ea 00 c0
                              3e 10 e0 00 f0 00 f0 00 e6 0f ea 01 c0 18 f1""")
    rom[0x150:0x150+len(code)] = code
    path.write_bytes(rom)
    return str(path)


def test_link():
    with tempfile.TemporaryDirectory() as directory, subprocess.Popen(
        [ROOT / "scripts/generix-gbc-mcp", "--mode", "headless"],
        stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True, cwd=ROOT
    ) as proc:
        def request(method, **params):
            request.serial += 1
            proc.stdin.write(json.dumps(dict(jsonrpc="2.0", method=method,
                                             params=params, id=request.serial)) + "\n")
            proc.stdin.flush()
            reply = json.loads(proc.stdout.readline())
            assert "error" not in reply, reply
            return reply["result"]
        request.serial = 0

        def call(name="gbc_link", **args):
            result = request("tools/call", name=name, arguments=args)
            assert not result.get("isError"), result
            return json.loads(result["content"][0]["text"])

        def read(side):
            return call(action="read", address=0xc000, side=side, length=2)["bytes"]

        try:
            request("initialize", protocolVersion="2025-06-18", capabilities={},
                    clientInfo={"name": "link-test", "version": "1"})
            proc.stdin.write('{"jsonrpc":"2.0","method":"notifications/initialized"}\n')
            assert "gbc_link" in [item["name"] for item in request("tools/list")["tools"]]
            tmp = pathlib.Path(directory)
            before = call("gbc_status")["cpu"]
            assert not call(action="status")["active"]
            for reverse in (False, True):
                a = cartridge(tmp / "a.gbc", 0xa5, 0x80 if reverse else 0x81)
                b = cartridge(tmp / "b.gbc", 0x3c, 0x83 if reverse else 0x80)
                call(action="start", rom_a_path=a, rom_b_path=b)
                status = call(action="step", frames=150, buttons_a=["a"], buttons_b=["b"])
                assert status["b" if reverse else "a"]["clock_bits"] == 8, status
                assert read("a") == [0x3c, 14], read("a")
                assert read("b") == [0xa5, 13], read("b")
                assert call(action="screenshot", side="b", include_image=False)["width"] == 160
                call(action="step")
                assert read("a")[1] == read("b")[1] == 15
            call(action="start", rom_a_path=b, rom_b_path=a)
            call(action="disconnect")
            call(action="step", frames=150)
            assert read("a")[0] == 255 and read("b")[0] == 0
            assert call(action="connect")["connected"]
            assert not call(action="close")["active"]
            assert call("gbc_status")["cpu"] == before
            print("PASS normal and fast crossover, per-side input, read, screen, unplug, reconnect and isolation")
        finally:
            proc.stdin.close()
            proc.wait(timeout=10)


if __name__ == "__main__":
    test_link()
