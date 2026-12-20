"""One anonymous NomadNet page through an existing shared RNS instance."""
import contextlib
import json
import os
import re
import sys
import tempfile
import threading
import time
from pathlib import Path

LIMIT = 65536


def fetch(rns, destination, path):
    deadline = time.monotonic() + 110

    def wait_for(condition, reason):
        while not condition():
            if time.monotonic() >= deadline:
                raise TimeoutError(reason)
            time.sleep(0.1)

    if not rns.Transport.has_path(destination):
        rns.Transport.request_path(destination)
        wait_for(lambda: rns.Transport.has_path(destination), "No path")
    identity = rns.Identity.recall(destination)
    if identity is None:
        raise ValueError("Unknown identity")
    dst = rns.Destination(identity, rns.Destination.OUT, rns.Destination.SINGLE,
                          "nomadnetwork", "node")
    if dst.hash != destination:
        raise ValueError("Destination mismatch")
    link = rns.Link(dst)
    done = threading.Event()
    results = []

    def received(receipt):
        results.append(receipt.response)
        done.set()

    try:
        wait_for(lambda: link.status == rns.Link.ACTIVE, "Link unavailable")
        receipt = link.request(path, response_callback=received,
                               failed_callback=lambda _: done.set(),
                               timeout=max(1, deadline - time.monotonic()),
                               max_response_size=LIMIT)
        if not receipt or not done.wait(max(0, deadline - time.monotonic())) or not results:
            raise ValueError("Page request failed")
        data = results[0]
        if hasattr(data, "read"):
            data = data.read(LIMIT + 1)
        if not isinstance(data, bytes) or len(data) > LIMIT:
            raise ValueError("Invalid or excessive Micron response")
        return data.decode("utf-8")
    finally:
        link.teardown()


def main():
    version, identifier, address, path = json.loads(sys.stdin.buffer.read(4096))
    try:
        if (version != 1 or not re.fullmatch("[a-f0-9]{32}", address)
                or not re.fullmatch(r"/page/[a-zA-Z0-9_.~/\-]+", path)
                or ".." in path.split("/")):
            raise ValueError("Invalid address")
        with contextlib.redirect_stdout(sys.stderr), tempfile.TemporaryDirectory() as d:
            import RNS
            name = os.getenv("GENERIX_FOLIO_INSTANCE", "default")
            if not re.fullmatch("[a-zA-Z0-9_-]{1,48}", name):
                raise ValueError("Invalid Reticulum instance name")
            # Optional RPC credential for the shared instance. The temporary
            # client never opens the daemon's own identity or interface config.
            key_path = os.getenv("GENERIX_FOLIO_RPC_KEY_FILE")
            rpc = ""
            if key_path:
                with open(key_path, encoding="ascii") as key_file:
                    key = key_file.read(128).strip()
                if not re.fullmatch("[a-fA-F0-9]{64}", key):
                    raise ValueError("Invalid RPC key file")
                rpc = f"rpc_key = {key}\n"
            Path(d, "config").write_text(
                "[reticulum]\nshare_instance = Yes\nenable_transport = No\n"
                f"instance_name = {name}\n{rpc}[logging]\nloglevel = 1\n[interfaces]\n", encoding="utf-8")
            instance = RNS.Reticulum(configdir=d, require_shared_instance=True)
            if not instance.is_connected_to_shared_instance:
                raise ValueError("No shared Reticulum instance")
            page = fetch(RNS, bytes.fromhex(address), path)
        result = ["ok", page]
    except (Exception, SystemExit) as exc:
        result = ["error", str(exc)[:120] or type(exc).__name__]
    print(json.dumps([1, identifier, *result], ensure_ascii=False), flush=True)


if __name__ == "__main__":
    main()
