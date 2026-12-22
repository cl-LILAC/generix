"""Run the Workbench Lisp API against a disposable local daemon and PTYs."""
import argparse
from contextlib import contextmanager
import os
from pathlib import Path
import subprocess
import tempfile
import time


@contextmanager
def running(exe, directory, env):
    ws = directory / "ws"
    proc = subprocess.Popen([exe, "--socket", directory / "ipc", "--no-holders",
                             "--ws-unix", ws, "--state-dir", directory / "state"], env=env)
    try:
        for _ in range(400):
            if ws.is_socket():
                break
            if proc.poll() is not None:
                raise RuntimeError("Private side2d exited")
            time.sleep(.01)
        if not ws.is_socket():
            raise TimeoutError("Private side2d failed to open its socket")
        yield
    finally:
        proc.terminate()
        try:
            proc.wait(timeout=5)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--bench", choices=("mock", "wlroots"),
                        help="Measure embedded PTY switching on a headless backend")
    parser.add_argument("--ptys", type=int, help="Workspace size for --bench (default 22)")
    parser.add_argument("--inject", action="store_true",
                        help="Inject pointer events through the display backend in --bench")
    options = parser.parse_args()
    if options.ptys is not None and (not options.bench or options.ptys < 3):
        parser.error("--ptys requires --bench and at least three PTYs")
    if options.inject and not options.bench:
        parser.error("--inject requires --bench")
    exe = Path(os.environ.get("SIDE2D", "../side2d/build/side2d")).resolve()
    if not exe.is_file():
        if options.bench or "SIDE2D" in os.environ or os.environ.get("CI"):
            raise FileNotFoundError(exe)
        print("Set SIDE2D to run the optional daemon integration test.")
        return
    with tempfile.TemporaryDirectory(prefix="gx-ws-", dir="/tmp") as td:
        root = Path(td)
        ws = root / "ws"
        env = {k: v for k, v in os.environ.items() if not k.startswith("SIDE2_")}
        env.update(HOME=td, XDG_RUNTIME_DIR=td, XDG_CONFIG_HOME=td, SIDE2_FLEET_FILE="/dev/null",
                   SIDE2_WS_SOCKET=str(ws), SIDE2_TEST_ROOT=td, SIDE2D=str(exe))
        command = ["sbcl", "--noinform", "--non-interactive", "--load", "tests/side2-integration.lisp"]
        if options.bench:
            env.update(SIDE2_BENCH=options.bench, SIDE2_BENCH_PTYS=str(options.ptys or 22),
                       XDG_STATE_HOME=td, XDG_DATA_HOME=td)
            if options.inject:
                env["SIDE2_BENCH_INJECT"] = "1"
            with running(exe, root, env):
                subprocess.run(command, env=env, timeout=120, check=True)
            return
        # Exercise the fleet administration API entirely within this directory.
        # The test daemon's ssh command can only reach the disposable peer.
        peer = root / "peer"
        peer.mkdir(mode=0o700)
        stub = root / "ssh"
        stub.write_text('#!/bin/sh\nexec "$TEST_EXE" ctl --socket "$TEST_IPC" connect\n')
        stub.chmod(0o700)
        peer_env = dict(env, HOME=str(peer), XDG_RUNTIME_DIR=str(peer), XDG_CONFIG_HOME=str(peer))
        hub_env = dict(env, PATH=td + os.pathsep + env["PATH"], TEST_EXE=str(exe),
                       TEST_IPC=str(peer / "ipc"))
        with running(exe, peer, peer_env), running(exe, root, hub_env):
            subprocess.run(command, env=env, timeout=120, check=True)


if __name__ == "__main__":
    main()
