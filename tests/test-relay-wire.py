"""Exercise the real Relay worker with an independent, loopback-only v8 peer."""
import hashlib
import json
import os
from pathlib import Path
import queue
import socket
import ssl
import subprocess
import sys
import tempfile
import threading
import time
import zlib

DESKTOP = "127.0.0.1"
PHONE = "127.0.0.2"
ID = "a" * 32
RECV = ["kdeconnect." + name for name in ("share.request", "findmyphone.request",
        "notification.reply", "notification.request", "notification.action",
        "notification", "mpris")]
SEND = ["kdeconnect." + name for name in ("share.request", "battery", "notification",
        "connectivity_report", "clipboard", "mpris.request")]
PNG = Path("apps/relay/alpine.png").read_bytes()


def wire(kind, body, **extra):
    return (json.dumps(dict(id=123, type="kdeconnect." + kind, body=body, **extra)) + "\n").encode()


def public_key(path):
    pem = subprocess.check_output(["openssl", "x509", "-in", path, "-pubkey", "-noout"])
    return subprocess.check_output(["openssl", "pkey", "-pubin", "-outform", "DER"], input=pem)


def certificate():
    subprocess.run(["openssl", "req", "-newkey", "rsa:2048", "-x509", "-nodes",
                    "-subj", "/CN=" + ID, "-keyout", home/"key", "-out", home/"cert"],
                   stderr=subprocess.DEVNULL, check=True)


def secure(s, server=True):
    ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER if server else ssl.PROTOCOL_TLS_CLIENT)
    ctx.check_hostname = False
    ctx.load_cert_chain(home/"cert", home/"key")
    ctx.load_verify_locations(cafile=state/"identity.pem")
    ctx.verify_mode = ssl.CERT_REQUIRED
    return ctx.wrap_socket(s, server_side=server)


class Peer:
    def __init__(self, address=PHONE):
        self.events = queue.Queue()
        self.streams = []
        if address is None:
            return
        self.worker = subprocess.Popen(
            ["sbcl", "--noinform", "--dynamic-space-size", "192", "--script",
             "apps/relay/worker.lisp", address], stdin=subprocess.PIPE,
            stdout=subprocess.PIPE, env=dict(os.environ, HOME=str(home)))
        def consume():
            for line in self.worker.stdout:
                self.events.put(json.loads(line))
            self.events.put({"event": "exit"})
        threading.Thread(target=consume, daemon=True).start()

    def event(self, expected):
        e = self.events.get(timeout=8)
        assert e["event"] == expected, (expected, e)
        return e

    def op(self, op, **kw):
        self.worker.stdin.write((json.dumps(dict(op=op, **kw)) + "\n").encode())
        self.worker.stdin.flush()

    def connect(self, reverse=False, version=8, mismatch=False):
        identity = json.loads(udp.recv(8192))["body"]
        assert identity["protocolVersion"] == 8
        body = dict(deviceId=ID, deviceType="phone", deviceName="Fixture", protocolVersion=version,
                    incomingCapabilities=RECV, outgoingCapabilities=SEND, tcpPort=1730)
        if reverse:
            with socket.socket() as listener:
                listener.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
                listener.bind((PHONE, 1730))
                listener.listen()
                udp.sendto(wire("identity", body), (DESKTOP, 1716))
                sock, _ = listener.accept()
                with sock.makefile("rb", buffering=0) as clear:
                    assert json.loads(clear.readline())["body"]["targetDeviceId"] == ID
        else:
            sock = socket.create_connection((DESKTOP, identity["tcpPort"]), source_address=(PHONE, 0))
            sock.sendall(wire("identity", body))
        if version != 8:
            sock.close()
            return
        self.sock = secure(sock, not reverse)
        self.streams.append(self.sock)
        self.input = self.sock.makefile("rb")
        self.streams.append(self.input)
        if mismatch:
            try:
                assert not self.input.readline()
            except (BrokenPipeError, ConnectionResetError):
                pass
            return
        self.sock.sendall(wire("identity", body))
        assert self.packet("identity")["body"]["deviceId"] == identity["deviceId"]

    def packet(self, kind):
        msg = json.loads(self.input.readline())
        assert msg["type"] == "kdeconnect." + kind, msg
        return msg

    def close(self):
        for stream in reversed(self.streams):
            stream.close()
        self.worker.stdin.close()
        self.worker.wait(5)
        assert self.worker.returncode == 0


def test():
    certificate()
    p = Peer()
    p.connect()
    p.event("unpaired")
    p.op("configure", shares=True)
    p.sock.sendall(wire("share.request", {"url": "https://ignore.example"}))
    p.op("approve", token=1)
    p.event("notice")
    assert not (state/"peer").exists()
    stamp = int(time.time())
    p.sock.sendall(wire("pair", dict(pair=True, timestamp=stamp)))
    e = p.event("pair")
    keys = sorted(map(public_key, [state/"identity.pem", home/"cert"]), reverse=True)
    assert hashlib.sha256(b"".join(keys) + str(stamp).encode()).hexdigest()[:8].upper() == e["code"]
    p.op("approve", token=e["request"])
    assert p.packet("pair")["body"]["pair"]
    p.event("connected")
    assert (state/"peer").stat().st_mode & 0o077 == 0
    original = (state/"peer").read_bytes()
    p.op("ring")
    assert p.packet("findmyphone.request")["body"] == {}
    assert p.event("notice")["message"] == "Ring requested."
    p.op("ring")
    p.event("notice")
    p.sock.sendall(wire("battery", dict(currentCharge=82, isCharging=False)))
    assert p.event("battery")["charge"] == 82
    url = "https://trails.example/ridge"
    p.op("url", text=url)
    assert p.packet("share.request")["body"]["url"] == url
    p.event("sent")
    p.sock.sendall(wire("share.request", {"url": "file:///private"}) + wire("share.request", {"url": url}))
    assert p.event("url")["text"] == url
    print("PASS  Quarantine, independent comparison code, approval, ring cooldown, status and URLs")

    src = home / "Alpine.png"
    src.write_bytes(PNG)
    p.op("prepare", path=str(src), name=src.name, inode=-1)
    p.event("notice")
    p.event("consumed")
    p.op("prepare", path=str(src), name=src.name)
    token = p.event("ready")["token"]
    p.event("consumed")
    src.write_bytes(b"changed")
    p.op("send", token=token)
    offer = p.packet("share.request")
    assert offer["payloadSize"] == len(PNG)
    with secure(socket.create_connection((DESKTOP, offer["payloadTransferInfo"]["port"]),
                                         source_address=(PHONE, 0)), False) as data:
        assert data.makefile("rb").read() == PNG
    p.event("sent")
    def incoming(name="Lake.png", size=len(PNG), port=1742):
        p.sock.sendall(wire("share.request", {"filename": name}, payloadSize=size,
                            payloadTransferInfo={"port": port}))
    for options in (dict(name="../escape"), dict(size=16777217), dict(port=80), dict(port=1763)):
        incoming(**options)
        p.event("notice")
    with socket.socket() as listener:
        listener.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        listener.bind((PHONE, 1742))
        listener.listen()
        for payload in [PNG[:10], PNG, PNG]:
            incoming()
            with secure(listener.accept()[0]) as data:
                data.sendall(payload)
            if len(payload) < len(PNG):
                p.event("notice")
                continue
            token = p.event("file")["token"]
            dest = home/"Downloads/Relay/Lake.png"
            exists = dest.exists()
            p.op("save", token=token)
            p.event("notice" if exists else "saved")
            assert dest.read_bytes() == PNG and dest.stat().st_mode & 0o077 == 0
    print("PASS  Frozen PNG in both directions, traversal, size, bad port, truncation and duplicate save")
    alert = dict(id="chat", appName="Signal", title="Sample", text="message",
                 requestReplyId="once", isClearable=True, actions=["Mark as read", "Archive"])
    p.sock.sendall(wire("notification", alert) + wire("battery", {"currentCharge": 55}))
    p.event("battery")
    p.op("notify", id="generix-0", app="side2", title="Blocked", text="Forward is off")
    p.event("notice")
    p.op("configure", alerts=True, clips=True, media=True, forward=True)
    assert p.packet("notification.request")["body"] == {"request": True}
    p.op("discard-expired")
    p.event("notice")
    p.sock.sendall(wire("notification", alert) * 2)
    stale = p.event("notification")["token"]
    p.event("expired")
    notif = p.event("notification")
    assert notif["actions"] == ["Mark as read", "Archive"]
    token = notif["token"]
    p.op("action", token=token, text="Injected")
    p.event("notice")
    p.op("action", token=token, text="Mark as read")
    assert p.packet("notification.action")["body"] == dict(key="chat", action="Mark as read")
    assert p.event("acted")["action"] == "Mark as read"
    p.op("sync-alerts")
    assert p.packet("notification.request")["body"] == {"request": True}
    p.op("notify", id="generix-42", app="side2", title="Agent asks", text="Ready for review")
    fwd = p.packet("notification")["body"]
    assert fwd["id"] == "generix-42" and fwd["appName"] == "side2"
    assert fwd["title"] == "Agent asks" and fwd["text"] == "Ready for review"
    assert fwd["ticker"] == "Agent asks: Ready for review" and fwd["isClearable"] is True
    assert p.event("forwarded")["title"] == "Agent asks"
    p.op("reply", token=stale, text="old")
    p.event("notice")
    p.op("reply", token=token, text="yes")
    assert p.packet("notification.reply")["body"] == dict(requestReplyId="once", message="yes")
    p.event("replied")
    p.op("reply", token=token, text="again")
    p.event("notice")
    p.op("dismiss", token=token)
    assert p.packet("notification.request")["body"] == {"cancel": "chat"}
    p.event("expired")
    p.sock.sendall(wire("clipboard.connect", {"content": "ignore"}) + wire("clipboard", {"content": "ok"}))
    assert p.event("clip")["text"] == "ok"
    p.sock.sendall(wire("mpris.request", {"player": "LispAmp", "action": "Pause"}))
    assert p.event("player")["action"] == "Pause"
    p.close()
    print("PASS  Opt-in, replacement, single-use replies, dismissal, clipboard replay and player request")
    p = Peer()
    p.connect(reverse=True)
    p.event("connected")
    p.sock.sendall(b'{"type":"kdeconnect.pair","body":{"pair":true,"pair":false}}\n')
    p.event("offline")
    p.close()
    p = Peer()
    p.connect(version=7)
    p.event("offline")
    p.close()
    certificate()
    p = Peer()
    p.connect(mismatch=True)
    assert "certificate" in p.event("notice")["message"]
    p.event("offline")
    p.close()
    assert original == (state/"peer").read_bytes()
    p = Peer("forget")
    p.event("forgotten")
    p.close()
    assert not (state/"peer").exists()
    print("PASS  Reverse discovery, pin continuity, duplicate keys, downgrade, new certificate, offline forget")


def test_desktop():
    """Native UI, parent IPC, worker and TLS peer. Only the fixture approves."""
    (home/"fixture-only").touch()
    env = dict(os.environ, HOME=str(home), XDG_CONFIG_HOME=str(home/".config"),
               XDG_CACHE_HOME=os.environ.get("XDG_CACHE_HOME", str(Path.home()/".cache")))
    with subprocess.Popen(["sbcl", "--noinform", "--non-interactive", "--load",
                           "tests/relay-session.lisp"], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                          env=env, text=True) as desktop:
        codes = queue.Queue()
        def consume():
            for line in desktop.stdout:
                if line.startswith("COMPARE "):
                    codes.put(line.split()[1])
        threading.Thread(target=consume, daemon=True).start()
        udp.settimeout(60)
        p = Peer(None)
        try:
            p.connect()
            stamp = int(time.time())
            p.sock.sendall(wire("pair", dict(pair=True, timestamp=stamp)))
            keys = sorted(map(public_key, [state/"identity.pem", home/"cert"]), reverse=True)
            expected = hashlib.sha256(b"".join(keys) + str(stamp).encode()).hexdigest()[:8].upper()
            assert codes.get(timeout=8) == expected
            desktop.stdin.write("approve\n")
            desktop.stdin.flush()
            assert p.packet("pair")["body"]["pair"]
            p.sock.sendall(wire("battery", {"currentCharge": 71}))
            offer = p.packet("share.request")
            assert offer["body"]["filename"] == "Generix.png"
            with secure(socket.create_connection((DESKTOP, offer["payloadTransferInfo"]["port"]),
                                                 source_address=(PHONE, 0)), False) as data:
                image = data.makefile("rb").read()
                assert len(image) == offer["payloadSize"] and image.startswith(b"\x89PNG\r\n\x1a\n")
                # First row has no preceding Up filter row. Check the baked pixels.
                assert zlib.decompress(image[41:-16])[1:5] == b"\x11\x22\x33\xff"
            p.sock.sendall(wire("share.request", {"url": "https://trails.example/desk"}))
            assert desktop.wait(timeout=12) == 0
        finally:
            for stream in reversed(p.streams):
                stream.close()
            if desktop.poll() is None:
                desktop.kill()
    print("PASS  Headless Connect, comparison, screenshot, link, quiet connection and worker exit on lock")


if __name__ == "__main__":
    socket.setdefaulttimeout(6)
    with tempfile.TemporaryDirectory(dir=Path("build").resolve()) as sandbox, socket.socket(type=socket.SOCK_DGRAM) as udp:
        home = Path(sandbox)
        state = home/".local/state/generix/relay"
        udp.bind((PHONE, 1716))
        test()
        if "--desktop" in sys.argv:
            test_desktop()
