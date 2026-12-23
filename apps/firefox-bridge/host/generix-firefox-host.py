#!/usr/bin/env python3
"""Persistent Firefox Native Messaging host for the Generix desktop bridge.

Translates Firefox's length-prefixed UTF-8 JSON Native Messaging frames to and
from Generix's strict, zero-eval S-expression Unix domain sockets:
  - Outbound events (Firefox -> Generix): $XDG_RUNTIME_DIR/generix/firefox-events.sock
  - Inbound commands (Generix -> Firefox): $XDG_RUNTIME_DIR/generix/firefox-bridge.sock
"""

from __future__ import annotations

import json
import os
import socket
import stat
import struct
import sys
import threading
import time
from typing import Any

MAX_NATIVE_BYTES = 1024 * 1024  # 1 MiB Firefox native messaging limit
MAX_CMD_BYTES = 65536
CMD_READ_TIMEOUT = 2.0
EVENT_TIMEOUT = 2.0
RESPONSE_TIMEOUT = 4.0


def runtime_generix_dir() -> str:
    xdg = os.environ.get("XDG_RUNTIME_DIR")
    if not xdg:
        xdg = f"/run/user/{os.getuid()}"
    return os.path.join(xdg, "generix")


def bridge_socket_path() -> str:
    return os.environ.get(
        "GENERIX_FIREFOX_SOCKET",
        os.path.join(runtime_generix_dir(), "firefox-bridge.sock"),
    )


def events_socket_path() -> str:
    return os.environ.get(
        "GENERIX_FIREFOX_EVENTS_SOCKET",
        os.path.join(runtime_generix_dir(), "firefox-events.sock"),
    )


def sanitize_str(value: Any, limit: int = 8192) -> str:
    if value is None:
        return ""
    text = str(value)
    if len(text) > limit:
        text = text[:limit]
    return text.replace("\x00", "")


def to_sexp(value: Any) -> str:
    """Serialize pure JSON-like Python data into a single-line Lisp S-expression."""
    if value is None or value is False:
        return "NIL"
    if value is True:
        return "T"
    if isinstance(value, int):
        return str(value)
    if isinstance(value, float):
        return repr(value)
    if isinstance(value, str):
        escaped = (
            value.replace("\x00", "")
            .replace("\\", "\\\\")
            .replace('"', '\\"')
            .replace("\r", " ")
            .replace("\n", "\\n")
        )
        # Keep wire protocol strictly single-line: control chars become spaces.
        cleaned = "".join(ch if ord(ch) >= 32 else " " for ch in escaped)
        return f'"{cleaned}"'
    if isinstance(value, (list, tuple)):
        return "(" + " ".join(to_sexp(item) for item in value) + ")"
    if isinstance(value, dict):
        items = []
        for k, v in value.items():
            items.append(to_sexp(str(k)))
            items.append(to_sexp(v))
        return "(" + " ".join(items) + ")"
    return to_sexp(str(value))


class SexpParseError(ValueError):
    """Raised when an incoming command line is not a valid pure-data S-expression."""


def parse_sexp(text: str) -> Any:
    """Parse a strict, pure-data S-expression (lists, strings, ints, NIL, T)."""
    n = len(text)
    pos = 0

    def skip_ws() -> None:
        nonlocal pos
        while pos < n and text[pos] in " \t\r\n":
            pos += 1

    def parse_value(depth: int) -> Any:
        nonlocal pos
        if depth > 16:
            raise SexpParseError("Nesting depth exceeded")
        skip_ws()
        if pos >= n:
            raise SexpParseError("Unexpected EOF")
        ch = text[pos]
        if ch == "(":
            pos += 1
            out = []
            while True:
                skip_ws()
                if pos >= n:
                    raise SexpParseError("Unterminated list")
                if text[pos] == ")":
                    pos += 1
                    return out
                out.append(parse_value(depth + 1))
        if ch == '"':
            pos += 1
            buf = []
            while pos < n:
                c = text[pos]
                pos += 1
                if c == '"':
                    return "".join(buf)
                if c == "\\":
                    if pos >= n:
                        raise SexpParseError("Unterminated escape")
                    nxt = text[pos]
                    pos += 1
                    buf.append(nxt)
                else:
                    buf.append(c)
            raise SexpParseError("Unterminated string")
        if ch in "#'`,;@)":
            raise SexpParseError(f"Disallowed reader syntax: {ch!r}")
        start = pos
        while pos < n and text[pos] not in " \t\r\n()\"":
            pos += 1
        token = text[start:pos]
        if not token:
            raise SexpParseError("Empty token")
        upper = token.upper()
        if upper == "NIL":
            return None
        if upper == "T":
            return True
        if token[0] in "+-0123456789" and all(c.isdigit() for c in token[1:]):
            try:
                return int(token, 10)
            except ValueError as exc:
                raise SexpParseError("Invalid integer") from exc
        raise SexpParseError(f"Disallowed symbol: {token!r}")

    val = parse_value(0)
    skip_ws()
    if pos != n:
        raise SexpParseError("Trailing tokens")
    return val


def format_snapshot_sexp(payload: dict[str, Any]) -> str:
    active_id = payload.get("activeId")
    active_val = sanitize_str(active_id, 128) if active_id is not None else None
    tabs = []
    for row in payload.get("tabs") or []:
        if isinstance(row, dict):
            flags = []
            if row.get("active"):
                flags.append("active")
            if row.get("pinned"):
                flags.append("pinned")
            if row.get("audible"):
                flags.append("audible")
            if row.get("muted"):
                flags.append("muted")
            if row.get("loading"):
                flags.append("loading")
            tabs.append(
                [
                    sanitize_str(row.get("id", ""), 64),
                    sanitize_str(row.get("windowId", ""), 64),
                    sanitize_str(row.get("title", ""), 512),
                    sanitize_str(row.get("url", ""), 4096),
                    " ".join(flags),
                    sanitize_str(row.get("excerpt", ""), 4096),
                ]
            )
    bookmarks = []
    for row in payload.get("bookmarks") or []:
        if isinstance(row, dict):
            bookmarks.append(
                [
                    sanitize_str(row.get("id", ""), 64),
                    sanitize_str(row.get("title", ""), 512),
                    sanitize_str(row.get("url", ""), 4096),
                    "",
                    "",
                ]
            )
    history = []
    for row in payload.get("history") or []:
        if isinstance(row, dict):
            history.append(
                [
                    sanitize_str(row.get("id", ""), 64),
                    sanitize_str(row.get("title", ""), 512),
                    sanitize_str(row.get("url", ""), 4096),
                    "",
                    "",
                ]
            )
    return to_sexp(["snapshot", active_val, tabs, bookmarks, history])


def format_tab_row_sexp(row: dict[str, Any]) -> list[Any]:
    return [
        sanitize_str(row.get("id", ""), 64),
        sanitize_str(row.get("windowId", ""), 64),
        sanitize_str(row.get("title", ""), 512),
        sanitize_str(row.get("url", ""), 4096),
        sanitize_str(row.get("mode", ""), 128),
        sanitize_str(row.get("excerpt", ""), 4096),
    ]


def event_json_to_sexp(msg: dict[str, Any]) -> str | None:
    ev = msg.get("event")
    if ev == "snapshot":
        return format_snapshot_sexp(msg)
    if ev in ("splice-workbench", "splice-notes", "present-agent", "inspect-tab"):
        row = msg.get("row")
        if not isinstance(row, dict):
            return None
        return to_sexp([ev, format_tab_row_sexp(row)])
    if ev in ("open-desk", "cycle-theme", "cycle-tab-bar"):
        return to_sexp([ev])
    if ev == "open-meta-run":
        mode = sanitize_str(msg.get("mode", "open-new"), 32)
        prefill = sanitize_str(msg.get("prefill", ""), 2048)
        return to_sexp(["open-meta-run", mode, prefill])
    if ev == "set-clipboard":
        return to_sexp(["set-clipboard", sanitize_str(msg.get("text", ""), 32768)])
    if ev == "hello":
        return to_sexp(["hello", sanitize_str(msg.get("version", "1.0"), 64)])
    return None


def command_sexp_to_request(parsed: Any) -> dict[str, Any]:
    if not isinstance(parsed, list) or not parsed or not isinstance(parsed[0], str):
        raise SexpParseError("Command must be a non-empty list starting with op string")
    op = parsed[0]
    if op == "snapshot":
        return {"op": "snapshot"}
    if op == "focus-tab":
        if len(parsed) < 2:
            raise SexpParseError("focus-tab requires tab-id")
        tab_id = sanitize_str(parsed[1], 64)
        win_id = sanitize_str(parsed[2], 64) if len(parsed) >= 3 and parsed[2] is not None else None
        return {"op": "focus-tab", "tabId": tab_id, "windowId": win_id}
    if op == "close-tab":
        if len(parsed) < 2:
            raise SexpParseError("close-tab requires tab-id")
        return {"op": "close-tab", "tabId": sanitize_str(parsed[1], 64)}
    if op == "open-url":
        if len(parsed) < 2 or not isinstance(parsed[1], str):
            raise SexpParseError("open-url requires url string")
        url = parsed[1]
        if not (url.startswith("http://") or url.startswith("https://")) or len(url) > 4096:
            raise SexpParseError("open-url requires http(s) URL")
        return {"op": "open-url", "url": url}
    if op == "navigate-tab":
        if len(parsed) < 2 or not isinstance(parsed[1], str):
            raise SexpParseError("navigate-tab requires url string")
        url = parsed[1]
        if not (url.startswith("http://") or url.startswith("https://")) or len(url) > 4096:
            raise SexpParseError("navigate-tab requires http(s) URL")
        tab_id = sanitize_str(parsed[2], 64) if len(parsed) >= 3 and parsed[2] is not None else None
        return {"op": "navigate-tab", "url": url, "tabId": tab_id}
    if op == "tab-step":
        direction = sanitize_str(parsed[1], 16) if len(parsed) >= 2 else "next"
        if direction not in ("next", "prev"):
            raise SexpParseError("tab-step direction must be next or prev")
        return {"op": "tab-step", "direction": direction}
    if op == "focus-tab-index":
        if len(parsed) < 2 or not isinstance(parsed[1], int) or not (1 <= parsed[1] <= 999):
            raise SexpParseError("focus-tab-index requires integer 1..999")
        return {"op": "focus-tab-index", "index": parsed[1]}
    if op == "reopen-tab":
        return {"op": "reopen-tab"}
    if op == "history-step":
        direction = sanitize_str(parsed[1], 16) if len(parsed) >= 2 else "back"
        if direction not in ("back", "forward"):
            raise SexpParseError("history-step direction must be back or forward")
        return {"op": "history-step", "direction": direction}
    if op == "reload-tab":
        bypass = bool(parsed[1]) if len(parsed) >= 2 else False
        return {"op": "reload-tab", "bypassCache": bypass}
    if op in ("toggle-pin", "toggle-mute", "duplicate-tab", "detach-tab"):
        tab_id = sanitize_str(parsed[1], 64) if len(parsed) >= 2 and parsed[1] is not None else None
        return {"op": op, "tabId": tab_id}
    if op == "splice-tab":
        tab_id = sanitize_str(parsed[1], 64) if len(parsed) >= 2 and parsed[1] is not None else None
        return {"op": "splice-tab", "tabId": tab_id}
    if op in ("ytm-like-state", "ytm-toggle-like"):
        return {"op": op}
    if op == "sync-theme":
        if len(parsed) < 2 or not isinstance(parsed[1], list):
            raise SexpParseError("sync-theme requires key-value list")
        pairs = parsed[1]
        if len(pairs) % 2 != 0:
            raise SexpParseError("sync-theme palette must have even length")
        colors: dict[str, str] = {}
        for i in range(0, len(pairs), 2):
            k = pairs[i]
            v = pairs[i + 1]
            if not isinstance(k, str) or not isinstance(v, str):
                raise SexpParseError("sync-theme entries must be strings")
            colors[k] = v
        name = sanitize_str(parsed[2], 128) if len(parsed) >= 3 and parsed[2] is not None else ""
        return {"op": "sync-theme", "colors": colors, "themeName": name}
    raise SexpParseError(f"Unsupported op: {op!r}")


def response_json_to_sexp(op: str, resp: dict[str, Any]) -> str:
    if not resp.get("ok"):
        return to_sexp(["error", sanitize_str(resp.get("error", "failed"), 256)])
    if op == "snapshot":
        return format_snapshot_sexp(resp)
    if op in ("focus-tab", "tab-step", "focus-tab-index", "detach-tab"):
        return to_sexp(
            [
                "ok",
                sanitize_str(resp.get("title", ""), 512),
                sanitize_str(resp.get("windowId", ""), 64),
            ]
        )
    if op in ("open-url", "navigate-tab", "reopen-tab"):
        return to_sexp(
            [
                "ok",
                sanitize_str(resp.get("id", ""), 64),
                sanitize_str(resp.get("title", ""), 512),
            ]
        )
    if op == "splice-tab":
        row = resp.get("row")
        if not isinstance(row, dict):
            return to_sexp(["error", "missing-row"])
        return to_sexp(["splice", format_tab_row_sexp(row)])
    if op in ("ytm-like-state", "ytm-toggle-like"):
        state = sanitize_str(resp.get("state", "unavailable"), 32)
        if state not in ("liked", "unliked", "unavailable"):
            state = "unavailable"
        return to_sexp(["ytm-like", state])
    return to_sexp(["ok"])


class NativeBridgeHost:
    def __init__(
        self,
        stdin_buf: Any,
        stdout_buf: Any,
        bridge_path: str,
        events_path: str,
    ) -> None:
        self.stdin_buf = stdin_buf
        self.stdout_buf = stdout_buf
        self.bridge_path = bridge_path
        self.events_path = events_path
        self.stdout_lock = threading.Lock()
        self.pending_lock = threading.Lock()
        self.pending: dict[int, tuple[threading.Event, list[dict[str, Any]]]] = {}
        self.next_req_id = 1
        self.stop_event = threading.Event()
        self.server_sock: socket.socket | None = None
        self.socket_identity: tuple[int, int] | None = None

    def send_native(self, obj: dict[str, Any]) -> None:
        raw = json.dumps(obj, separators=(",", ":")).encode("utf-8")
        if len(raw) > MAX_NATIVE_BYTES:
            return
        header = struct.pack("<I", len(raw))
        with self.stdout_lock:
            self.stdout_buf.write(header)
            self.stdout_buf.write(raw)
            self.stdout_buf.flush()

    def read_native(self) -> dict[str, Any] | None:
        header = self._read_exact(4)
        if not header:
            return None
        (length,) = struct.unpack("<I", header)
        if length == 0 or length > MAX_NATIVE_BYTES:
            return None
        payload = self._read_exact(length)
        if not payload:
            return None
        return json.loads(payload.decode("utf-8"))

    def _read_exact(self, count: int) -> bytes:
        chunks = []
        remaining = count
        while remaining > 0:
            data = self.stdin_buf.read(remaining)
            if not data:
                return b""
            chunks.append(data)
            remaining -= len(data)
        return b"".join(chunks)

    def push_event_to_generix(self, sexp_line: str) -> bool:
        path = self.events_path
        try:
            st = os.lstat(path)
            if not stat.S_ISSOCK(st.st_mode):
                return False
        except OSError:
            return False
        sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        sock.settimeout(EVENT_TIMEOUT)
        try:
            sock.connect(path)
            sock.sendall((sexp_line + "\n").encode("utf-8"))
            try:
                sock.shutdown(socket.SHUT_WR)
            except OSError:
                pass
            sock.recv(256)
            return True
        except OSError:
            return False
        finally:
            sock.close()

    def forward_request_to_firefox(self, req: dict[str, Any]) -> dict[str, Any]:
        with self.pending_lock:
            req_id = self.next_req_id
            self.next_req_id += 1
            ev = threading.Event()
            box: list[dict[str, Any]] = []
            self.pending[req_id] = (ev, box)
        try:
            msg = {"type": "request", "reqId": req_id, **req}
            self.send_native(msg)
            if not ev.wait(RESPONSE_TIMEOUT):
                return {"ok": False, "error": "timeout"}
            return box[0] if box else {"ok": False, "error": "empty-response"}
        finally:
            with self.pending_lock:
                self.pending.pop(req_id, None)

    def _bind_bridge_socket(self) -> None:
        parent = os.path.dirname(self.bridge_path)
        if parent:
            os.makedirs(parent, mode=0o700, exist_ok=True)
        try:
            st = os.lstat(self.bridge_path)
            if stat.S_ISSOCK(st.st_mode):
                os.unlink(self.bridge_path)
        except FileNotFoundError:
            pass
        sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        old_umask = os.umask(0o177)
        try:
            sock.bind(self.bridge_path)
        finally:
            os.umask(old_umask)
        os.chmod(self.bridge_path, 0o600)
        sock.listen(16)
        sock.settimeout(0.5)
        st = os.lstat(self.bridge_path)
        self.socket_identity = (st.st_dev, st.st_ino)
        self.server_sock = sock

    def _cleanup_bridge_socket(self) -> None:
        sock = self.server_sock
        self.server_sock = None
        if sock is not None:
            try:
                sock.close()
            except OSError:
                pass
        if self.socket_identity is not None:
            try:
                st = os.lstat(self.bridge_path)
                if (st.st_dev, st.st_ino) == self.socket_identity:
                    os.unlink(self.bridge_path)
            except OSError:
                pass
            self.socket_identity = None

    def _handle_client(self, conn: socket.socket) -> None:
        try:
            conn.settimeout(CMD_READ_TIMEOUT)
            buf = bytearray()
            while len(buf) < MAX_CMD_BYTES:
                chunk = conn.recv(4096)
                if not chunk:
                    break
                nl = chunk.find(b"\n")
                if nl >= 0:
                    buf.extend(chunk[:nl])
                    break
                buf.extend(chunk)
            line = buf.decode("utf-8", errors="replace").strip()
            if not line:
                return
            try:
                parsed = parse_sexp(line)
                req = command_sexp_to_request(parsed)
            except SexpParseError as exc:
                reply = to_sexp(["error", str(exc)])
            else:
                resp = self.forward_request_to_firefox(req)
                reply = response_json_to_sexp(req["op"], resp)
            conn.sendall((reply + "\n").encode("utf-8"))
        except OSError:
            pass
        finally:
            try:
                conn.close()
            except OSError:
                pass

    def _accept_loop(self) -> None:
        while not self.stop_event.is_set() and self.server_sock is not None:
            try:
                conn, _ = self.server_sock.accept()
            except socket.timeout:
                continue
            except OSError:
                if self.stop_event.is_set():
                    break
                time.sleep(0.05)
                continue
            worker = threading.Thread(
                target=self._handle_client, args=(conn,), daemon=True
            )
            worker.start()

    def run(self) -> int:
        self._bind_bridge_socket()
        accept_thread = threading.Thread(target=self._accept_loop, daemon=True)
        accept_thread.start()
        try:
            while not self.stop_event.is_set():
                msg = self.read_native()
                if msg is None:
                    break
                mtype = msg.get("type")
                if mtype == "response":
                    req_id = msg.get("reqId")
                    with self.pending_lock:
                        waiter = self.pending.get(req_id)
                    if waiter is not None:
                        ev, box = waiter
                        box.append(msg)
                        ev.set()
                elif mtype == "event":
                    sexp = event_json_to_sexp(msg)
                    if sexp is not None:
                        threading.Thread(
                            target=self.push_event_to_generix,
                            args=(sexp,),
                            daemon=True,
                        ).start()
        finally:
            self.stop_event.set()
            # Wake any pending requests immediately on shutdown.
            with self.pending_lock:
                for ev, box in self.pending.values():
                    box.append({"ok": False, "error": "host-closing"})
                    ev.set()
            self._cleanup_bridge_socket()
        return 0


def main() -> int:
    host = NativeBridgeHost(
        sys.stdin.buffer,
        sys.stdout.buffer,
        bridge_socket_path(),
        events_socket_path(),
    )
    return host.run()


if __name__ == "__main__":
    raise SystemExit(main())
