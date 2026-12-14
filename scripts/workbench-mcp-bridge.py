#!/usr/bin/env python3
"""Zero-dependency stdio <-> Unix domain socket bridge for Generix Super-Workbench MCP.

Bridges newline-delimited JSON-RPC 2.0 frames between stdin/stdout and the
Generix Super-Workbench MCP server socket ($GENERIX_WORKBENCH_MCP_SOCKET,
$XDG_RUNTIME_DIR/generix/workbench-mcp.sock, fallback /tmp/generix-workbench-mcp.sock).
"""

import argparse
import os
import signal
import socket
import sys
import threading


def default_socket_path() -> str:
    env_override = os.environ.get("GENERIX_WORKBENCH_MCP_SOCKET", "").strip()
    if env_override:
        return env_override
    xdg = os.environ.get("XDG_RUNTIME_DIR", "").strip()
    if xdg:
        return os.path.join(xdg.rstrip("/"), "generix", "workbench-mcp.sock")
    return "/tmp/generix-workbench-mcp.sock"


def parse_args(argv: list[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Bridge MCP JSON-RPC over stdio to Generix Super-Workbench's Unix socket."
    )
    parser.add_argument(
        "--socket",
        "-s",
        default=default_socket_path(),
        help="Unix domain socket path (overrides GENERIX_WORKBENCH_MCP_SOCKET and XDG_RUNTIME_DIR).",
    )
    return parser.parse_args(argv)


def connect_unix_socket(path: str) -> socket.socket:
    sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    try:
        sock.connect(path)
        return sock
    except OSError as exc:
        sock.close()
        sys.stderr.write(
            f"generix-workbench-mcp-bridge: cannot connect to Generix Workbench MCP server at {path!r}: {exc}\n"
            "Make sure Generix Super-Workbench is running with "
            "(generix.workbench:start-workbench-mcp-server), "
            "or pass --socket / set GENERIX_WORKBENCH_MCP_SOCKET.\n"
        )
        sys.stderr.flush()
        sys.exit(1)


def pump_socket_to_stdout(sock: socket.socket, done: threading.Event) -> None:
    stdout = sys.stdout.buffer
    try:
        with sock.makefile("rb") as reader:
            for line in reader:
                if not line:
                    break
                stdout.write(line)
                stdout.flush()
    except (BrokenPipeError, OSError):
        pass
    finally:
        done.set()


def main(argv: list[str] | None = None) -> int:
    if hasattr(signal, "SIGPIPE"):
        signal.signal(signal.SIGPIPE, signal.SIG_DFL)

    args = parse_args(sys.argv[1:] if argv is None else argv)
    sock = connect_unix_socket(args.socket)
    done = threading.Event()

    reader_thread = threading.Thread(
        target=pump_socket_to_stdout,
        args=(sock, done),
        name="workbench-mcp-sock-reader",
        daemon=True,
    )
    reader_thread.start()

    stdin = sys.stdin.buffer
    try:
        for line in stdin:
            if done.is_set():
                break
            if not line.strip():
                continue
            if not line.endswith(b"\n"):
                line += b"\n"
            sock.sendall(line)
    except (BrokenPipeError, KeyboardInterrupt, OSError):
        pass
    finally:
        try:
            sock.shutdown(socket.SHUT_WR)
        except OSError:
            pass
        reader_thread.join(timeout=2.0)
        try:
            sock.close()
        except OSError:
            pass

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
