"""Optional Linux integration check. Run with the station's RNS Python.

The daemon and clients use a unique abstract local socket, a disposable
configuration directory and no network or radio interfaces.
"""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time

PYTHON = [sys.executable, "-I", "-B"]
HELPER = Path(__file__).resolve().parents[1] / "apps/signal/snapshot.py"


def check(root):
    env = dict(os.environ, HOME=str(root), GENERIX_SIGNAL_CONFIG=str(root))
    config = root / "config"

    def read():
        out = subprocess.check_output([*PYTHON, HELPER], env=env, timeout=8)
        return json.loads(out)

    assert read() == {"error": "config"}
    assert not config.exists()
    config.write_text("[reticulum]\nshare_instance = no\n[interfaces]\n")
    assert read() == {"error": "sharing"}
    settings = (f"[reticulum]\ninstance_name = {root.name}\n"
                "share_instance = yes\nshared_instance_type = unix\n[interfaces]\n")
    config.write_text(settings)
    assert read() == {"error": "offline"}
    assert list(root.iterdir()) == [config]
    with subprocess.Popen([*PYTHON, "-c", "from RNS.Utilities.rnsd import main; main()",
                           "--config", root], env=env) as daemon:
        try:
            deadline = time.monotonic() + 8
            while not (root / "storage/transport_identity").exists():
                assert daemon.poll() is None and time.monotonic() < deadline
                time.sleep(0.05)
            # Startup writes the identity before the RPC listener binds.
            while time.monotonic() < deadline:
                reading = read()
                if "error" not in reading:
                    break
                time.sleep(0.1)
            assert reading == {"interfaces": [], "paths": []}, reading
            assert config.read_text() == settings
            assert daemon.poll() is None
        finally:
            daemon.terminate()
            try:
                daemon.wait(timeout=4)
            except subprocess.TimeoutExpired:
                daemon.kill()
    print("Signal shared instance, offline and isolation checks passed")


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="signal-") as folder:
        check(Path(folder))
