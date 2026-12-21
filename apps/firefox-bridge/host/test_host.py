#!/usr/bin/env python3
"""End-to-end tests for the Generix Firefox Native Messaging host."""

from __future__ import annotations

import importlib.util
import io
import json
import os
import socket
import struct
import sys
import tempfile
import threading
import time
import unittest

_HOST_PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)), "generix-firefox-host.py")
_SPEC = importlib.util.spec_from_file_location("generix_firefox_host", _HOST_PATH)
assert _SPEC is not None and _SPEC.loader is not None
hostmod = importlib.util.module_from_spec(_SPEC)
_SPEC.loader.exec_module(hostmod)


def encode_native(obj: dict) -> bytes:
    raw = json.dumps(obj).encode("utf-8")
    return struct.pack("<I", len(raw)) + raw


def read_native_from_stream(stream: io.BufferedReader) -> dict:
    hdr = stream.read(4)
    assert len(hdr) == 4, f"short header: {hdr!r}"
    (length,) = struct.unpack("<I", hdr)
    body = stream.read(length)
    assert len(body) == length, f"short body: {len(body)} != {length}"
    return json.loads(body.decode("utf-8"))


class PipePair:
    def __init__(self) -> None:
        r_fd, w_fd = os.pipe()
        self.reader = os.fdopen(r_fd, "rb", buffering=0)
        self.writer = os.fdopen(w_fd, "wb", buffering=0)

    def close(self) -> None:
        for stream in (self.reader, self.writer):
            try:
                stream.close()
            except OSError:
                pass


class TestFirefoxNativeHost(unittest.TestCase):
    def test_sexp_parser_accepts_pure_data_and_rejects_reader_eval(self) -> None:
        self.assertEqual(
            hostmod.parse_sexp('("focus-tab" "42" "3")'),
            ["focus-tab", "42", "3"],
        )
        self.assertEqual(
            hostmod.parse_sexp('("splice-tab" NIL)'),
            ["splice-tab", None],
        )
        self.assertEqual(
            hostmod.parse_sexp('("sync-theme" ("frame" "#FDFBF5" "toolbar" "#F4F1E8") "litho-stone")'),
            ["sync-theme", ["frame", "#FDFBF5", "toolbar", "#F4F1E8"], "litho-stone"],
        )
        self.assertEqual(
            hostmod.command_sexp_to_request(hostmod.parse_sexp('("navigate-tab" "https://clhs.lisp.se/" NIL)')),
            {"op": "navigate-tab", "url": "https://clhs.lisp.se/", "tabId": None},
        )
        self.assertEqual(
            hostmod.command_sexp_to_request(hostmod.parse_sexp('("tab-step" "prev")')),
            {"op": "tab-step", "direction": "prev"},
        )
        self.assertEqual(
            hostmod.command_sexp_to_request(hostmod.parse_sexp('("focus-tab-index" 3)')),
            {"op": "focus-tab-index", "index": 3},
        )
        self.assertEqual(
            hostmod.event_json_to_sexp({"event": "cycle-tab-bar"}),
            '("cycle-tab-bar")',
        )
        self.assertEqual(
            hostmod.command_sexp_to_request(hostmod.parse_sexp('("reopen-tab")')),
            {"op": "reopen-tab"},
        )
        self.assertEqual(
            hostmod.command_sexp_to_request(hostmod.parse_sexp('("detach-tab" "42")')),
            {"op": "detach-tab", "tabId": "42"},
        )
        self.assertEqual(
            hostmod.event_json_to_sexp({"event": "open-meta-run", "mode": "open-current", "prefill": ""}),
            '("open-meta-run" "open-current" "")',
        )
        self.assertEqual(
            hostmod.event_json_to_sexp({"event": "set-clipboard", "text": "https://example.com"}),
            '("set-clipboard" "https://example.com")',
        )
        for bad in (
            '#.(sb-ext:quit)',
            '("open-url" #.(+ 1 2))',
            '("open-url" "javascript:alert(1)")',
            '("eval" "(+ 1 2)")',
            '("focus-tab-index" 0)',
            '("focus-tab-index" "3")',
            "(unquoted-sym)",
        ):
            with self.assertRaises(hostmod.SexpParseError):
                parsed = hostmod.parse_sexp(bad)
                hostmod.command_sexp_to_request(parsed)

    def test_to_sexp_sanitizes_newlines_and_escapes(self) -> None:
        encoded = hostmod.to_sexp(["snapshot", "1", [["1", "2", 'Line1\n"Quoted"', "https://example.com", "active", ""]], [], []])
        self.assertNotIn("\n", encoded)
        self.assertIn('\\"Quoted\\"', encoded)

    def test_snapshot_encodes_tab_status_flags(self) -> None:
        encoded = hostmod.format_snapshot_sexp(
            {
                "activeId": "10",
                "tabs": [
                    {"id": "10", "windowId": "1", "title": "Docs", "url": "https://a.test/", "active": True, "pinned": True, "audible": True},
                    {"id": "11", "windowId": "1", "title": "Stream", "url": "https://b.test/", "muted": True, "loading": True},
                    {"id": "12", "windowId": "1", "title": "Plain", "url": "https://c.test/"},
                ],
                "bookmarks": [],
                "history": [],
            }
        )
        parsed = hostmod.parse_sexp(encoded)
        self.assertEqual(parsed[2][0][4], "active pinned audible")
        self.assertEqual(parsed[2][1][4], "muted loading")
        self.assertEqual(parsed[2][2][4], "")

    def test_live_bidirectional_sockets(self) -> None:
        with tempfile.TemporaryDirectory(prefix="gx-ff-host-") as tmp:
            bridge_sock = os.path.join(tmp, "firefox-bridge.sock")
            events_sock = os.path.join(tmp, "firefox-events.sock")

            # 1. Start a mock Generix passive event listener.
            received_events: list[str] = []
            event_seen = threading.Event()
            ev_srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
            ev_srv.bind(events_sock)
            ev_srv.listen(4)
            ev_srv.settimeout(3.0)

            def accept_event() -> None:
                try:
                    conn, _ = ev_srv.accept()
                    with conn:
                        data = conn.recv(65536).decode("utf-8").strip()
                        received_events.append(data)
                        conn.sendall(b'("ok")\n')
                        event_seen.set()
                except OSError:
                    pass

            ev_thread = threading.Thread(target=accept_event, daemon=True)
            ev_thread.start()

            # 2. Launch NativeBridgeHost over real OS pipes.
            to_host = PipePair()
            from_host = PipePair()
            host = hostmod.NativeBridgeHost(
                to_host.reader, from_host.writer, bridge_sock, events_sock
            )
            host_thread = threading.Thread(target=host.run, daemon=True)
            host_thread.start()

            # Wait for bridge_sock to bind.
            deadline = time.time() + 2.0
            while not os.path.exists(bridge_sock) and time.time() < deadline:
                time.sleep(0.02)
            self.assertTrue(os.path.exists(bridge_sock))

            # 3. Push a snapshot event from Firefox -> host -> Generix event socket.
            to_host.writer.write(
                encode_native(
                    {
                        "type": "event",
                        "event": "snapshot",
                        "activeId": "101",
                        "tabs": [
                            {
                                "id": "101",
                                "windowId": "7",
                                "title": "Common Lisp HyperSpec",
                                "url": "https://clhs.lisp.se/",
                                "active": True,
                                "pinned": False,
                            }
                        ],
                        "bookmarks": [],
                        "history": [],
                    }
                )
            )
            to_host.writer.flush()
            self.assertTrue(event_seen.wait(2.0), "Generix did not receive snapshot event")
            self.assertIn('"snapshot"', received_events[0])
            self.assertIn('"Common Lisp HyperSpec"', received_events[0])

            # 4. Send an outbound Generix -> Firefox focus-tab command over bridge_sock.
            def fake_extension_responder() -> None:
                req = read_native_from_stream(from_host.reader)
                self.assertEqual(req["type"], "request")
                self.assertEqual(req["op"], "focus-tab")
                self.assertEqual(req["tabId"], "101")
                self.assertEqual(req["windowId"], "7")
                to_host.writer.write(
                    encode_native(
                        {
                            "type": "response",
                            "reqId": req["reqId"],
                            "ok": True,
                            "title": "Common Lisp HyperSpec",
                            "windowId": "7",
                        }
                    )
                )
                to_host.writer.flush()

            ext_thread = threading.Thread(target=fake_extension_responder, daemon=True)
            ext_thread.start()

            cli = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
            cli.settimeout(3.0)
            cli.connect(bridge_sock)
            cli.sendall(b'("focus-tab" "101" "7")\n')
            reply = cli.recv(4096).decode("utf-8").strip()
            cli.close()
            ext_thread.join(timeout=2.0)

            self.assertEqual(reply, '("ok" "Common Lisp HyperSpec" "7")')

            # 5. Close Firefox stdin -> host exits cleanly and unlinks bridge_sock.
            to_host.writer.close()
            host_thread.join(timeout=2.0)
            self.assertFalse(host_thread.is_alive())
            self.assertFalse(os.path.exists(bridge_sock))

            ev_srv.close()
            to_host.close()
            from_host.close()


if __name__ == "__main__":
    unittest.main()
