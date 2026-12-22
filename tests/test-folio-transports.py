"""No external network, DNS or RNS service required."""
from pathlib import Path
import importlib.util
import io
import socket
import ssl
import subprocess
import tempfile
import threading
import unittest

helper = Path("build/folio-tls")
spec = importlib.util.spec_from_file_location("mesh", "apps/smallweb/reticulum.py")
mesh = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mesh)


class Transports(unittest.TestCase):
    @unittest.skipUnless(helper.exists(), "optional OpenSSL helper not built")
    def test_peer_approval(self):
        with tempfile.TemporaryDirectory() as d, socket.socket() as server:
            server.bind(("127.0.0.1", 0))
            server.settimeout(5)
            server.listen()
            port = str(server.getsockname()[1])
            seen = []

            def certificate(name):
                key = str(Path(d, name + ".key"))
                cert = str(Path(d, name + ".pem"))
                subprocess.run(["openssl", "req", "-x509", "-newkey", "ec",
                                "-pkeyopt", "ec_paramgen_curve:P-256", "-nodes", "-subj",
                                "/CN=localhost", "-addext", "subjectAltName=DNS:localhost",
                                "-keyout", key, "-out", cert, "-days", "1"],
                               check=True, stderr=subprocess.PIPE)
                context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
                context.load_cert_chain(cert, key)
                return context

            def probe(context, pin="-", host="localhost", clean=True):
                def serve():
                    sock, _ = server.accept()
                    with context.wrap_socket(sock, server_side=True) as peer:
                        peer.settimeout(3)
                        data = peer.recv(2048)
                        seen.append(data)
                        if data:
                            peer.sendall(b"20 text/gemini\r")
                            peer.sendall(b"\n# Fixture")
                            if clean:
                                peer.unwrap().close()

                worker = threading.Thread(target=serve)
                worker.start()
                result = subprocess.run([helper, "127.0.0.1", host, port, pin],
                                        input=b"gemini://localhost/private\r\n",
                                        stdout=subprocess.PIPE, timeout=5)
                worker.join()
                return result

            first = certificate("one")
            pin = probe(first).stdout.splitlines()[0].decode().split()[1]
            self.assertEqual(len(pin), 64)
            self.assertEqual(probe(first, pin).stdout, b"OK\n20 text/gemini\r\n# Fixture")
            self.assertTrue(probe(certificate("two"), pin).stdout.startswith(b"KEY "))
            self.assertEqual(probe(first, pin, "different.example").returncode, 2)
            self.assertEqual(probe(first, pin, clean=False).returncode, 3)
            self.assertEqual(seen, [b"", b"gemini://localhost/private\r\n", b"", b"",
                                    b"gemini://localhost/private\r\n"])

            # Only a per-request opt-in may present a client identity. The
            # approved server key must be checked during the handshake.
            certificate("client")
            combined = Path(d, "identity.pem")
            combined.write_bytes(Path(d, "client.pem").read_bytes() + Path(d, "client.key").read_bytes())
            combined.chmod(0o600)

            def identify(context, expected):
                context.load_verify_locations(cafile=str(Path(d, "client.pem")))
                context.verify_mode = ssl.CERT_OPTIONAL
                received = []

                def serve():
                    sock, _ = server.accept()
                    try:
                        with context.wrap_socket(sock, server_side=True) as peer:
                            peer.settimeout(3)
                            received.append(bool(peer.getpeercert()))
                            if peer.recv(2048):
                                peer.sendall(b"20 text/gemini\r\nPrivate log")
                                peer.unwrap().close()
                    except (ssl.SSLError, ConnectionResetError):
                        received.append(False)

                worker = threading.Thread(target=serve)
                worker.start()
                result = subprocess.run([helper, "127.0.0.1", "localhost", port, pin, "--identity"],
                                        input=f"{combined}\ngemini://localhost/private\r\n".encode(),
                                        stdout=subprocess.PIPE, timeout=5)
                worker.join()
                self.assertEqual(received, [expected])
                self.assertEqual(result.returncode == 0, expected)
                if expected:
                    self.assertIn(b"Private log", result.stdout)

            identify(first, True)
            identify(certificate("different"), False)
            combined.chmod(0o644)
            identify(first, False)

    def test_anonymous_pages(self):
        class Fake:
            class Transport:
                has_path = staticmethod(lambda _: True)

            class Identity:
                recall = staticmethod(lambda _: "identity")

            class Destination:
                OUT = SINGLE = 1

                def __init__(self, *args):
                    self.hash = b"node"

            class Link:
                ACTIVE = status = 1
                closed = 0

                def __init__(self, dest):
                    self.dest = dest

                def request(self, path, response_callback, failed_callback, max_response_size, timeout):
                    if path != "/page/index.mu" or max_response_size != 65536:
                        raise AssertionError()
                    response_callback(self)
                    return self

                def teardown(self):
                    Fake.Link.closed += 1

        Fake.Link.response = io.BytesIO(b">Read only")
        self.assertEqual(mesh.fetch(Fake, b"node", "/page/index.mu"), ">Read only")
        Fake.Link.response = b"x" * 65537
        with self.assertRaises(ValueError):
            mesh.fetch(Fake, b"node", "/page/index.mu")
        self.assertEqual(Fake.Link.closed, 2)
        with self.assertRaises(ValueError):
            mesh.fetch(Fake, b"other", "/page/index.mu")


if __name__ == "__main__":
    unittest.main()
