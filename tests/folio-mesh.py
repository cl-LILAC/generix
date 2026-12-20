"""Optional, local-only RNS integration check. Run with RNS 1.6.2 on Linux."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time

import RNS


def read_page(path, data, request_id, remote_identity, requested_at):
    if path == "/page/index.mu" and data is None and remote_identity is None:
        return b">Local fixture\nHello Folio"
    return b"Unexpected request"


def main():
    name = "folio-test-" + os.urandom(8).hex()
    if not RNS.vendor.platformutils.use_af_unix():
        raise RuntimeError("This test needs isolated AF_UNIX instances")
    with tempfile.TemporaryDirectory() as d:
        key = os.urandom(32).hex()
        key_path = Path(d, "rpc")
        key_path.write_text(key)
        Path(d, "config").write_text(
            f"[reticulum]\nshare_instance = Yes\ninstance_name = {name}\nrpc_key = {key}\n"
            "enable_transport = No\n[logging]\nloglevel = 1\n[interfaces]\n")
        instance = RNS.Reticulum(configdir=d)
        assert instance.is_shared_instance and instance.local_socket_path == name
        dst = RNS.Destination(RNS.Identity(), RNS.Destination.IN, RNS.Destination.SINGLE,
                              "nomadnetwork", "node")
        dst.register_request_handler("/page/index.mu", response_generator=read_page,
                                     allow=RNS.Destination.ALLOW_ALL)
        with subprocess.Popen([sys.executable, "-I", "apps/smallweb/reticulum.py"],
                              stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                              env=dict(os.environ, GENERIX_FOLIO_INSTANCE=name,
                                       GENERIX_FOLIO_RPC_KEY_FILE=str(key_path))) as reader:
            reader.stdin.write(json.dumps([1, 22, dst.hash.hex(), "/page/index.mu"]).encode())
            reader.stdin.close()
            try:
                for _ in range(40):
                    if reader.poll() is not None:
                        break
                    if _ % 4 == 1:
                        dst.announce()
                    time.sleep(1)
                reader.wait(timeout=2)
                result = json.loads(reader.stdout.read())
                assert result == [1, 22, "ok", ">Local fixture\nHello Folio"], result
                print("Anonymous Micron request passed over an isolated local RNS link.")
            finally:
                if reader.poll() is None:
                    reader.kill()


if __name__ == "__main__":
    main()
