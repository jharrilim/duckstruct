"""Servers for the TLS tests (tests/tls/mod.rs), each on a port of its own, and the
certificates they use, made in the current directory. Prints `name port` for each, then
runs until it's killed."""

import hashlib
import os
import socket
import ssl
import subprocess
import threading
import time


def openssl(*args):
    subprocess.run(["openssl", *args], check=True, capture_output=True)


def write(path, text):
    with open(path, "w") as f:
        f.write(text)


RSA = ["rsa:2048"]
EC = ["ec", "-pkeyopt", "ec_paramgen_curve:P-256"]


def authority(name):
    openssl("req", "-x509", "-newkey", *RSA, "-nodes", "-subj", "/CN=" + name, "-days", "30",
            "-keyout", name + ".key", "-out", name + ".pem")
    write(name + ".txt", "")
    write(name + ".cnf", "[ca]\ndefault_ca=d\n[d]\ndatabase=%s.txt\nnew_certs_dir=.\nrand_serial=yes\n"
          "policy=p\nunique_subject=no\n[p]\ncommonName=supplied\n" % name)


def certificate(name, names="DNS:localhost", key=EC, by="ca", days=(-30, 30), digest="sha256"):
    """A certificate for `names`, valid from `days[0]` days from now to `days[1]`."""
    when = lambda d: time.strftime("%Y%m%d%H%M%SZ", time.gmtime(time.time() + d * 86400))
    openssl("req", "-newkey", *key, "-nodes", "-subj", "/CN=" + name,
            "-keyout", name + ".key", "-out", name + ".csr")
    write(name + ".ext", "subjectAltName=" + names)
    openssl("ca", "-batch", "-notext", "-config", by + ".cnf", "-cert", by + ".pem",
            "-keyfile", by + ".key", "-in", name + ".csr", "-out", name + ".pem", "-md", digest,
            "-extfile", name + ".ext", "-startdate", when(days[0]), "-enddate", when(days[1]))


def serve(name, talk):
    """Runs `talk(connection)` for each connection to a new port."""
    listener = socket.socket()
    listener.bind(("127.0.0.1", 0))
    listener.listen(64)

    def accept():
        while True:
            connection, _ = listener.accept()
            connection.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
            threading.Thread(target=quietly, args=(talk, connection), daemon=True).start()

    threading.Thread(target=accept, daemon=True).start()
    print(name, listener.getsockname()[1], flush=True)


def quietly(talk, connection):
    try:
        talk(connection)
    except OSError:
        pass  # The other side gave up, as many of these tests have it do.
    finally:
        connection.close()


def tls(name, cert, answer, versions=None):
    """A TLS server: `answer(connection)` once the first line has been read."""
    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    if versions == ssl.TLSVersion.TLSv1_1:
        context.set_ciphers("ALL:@SECLEVEL=0")
    if versions:
        context.minimum_version = versions if versions != ssl.TLSVersion.TLSv1_1 else ssl.TLSVersion.TLSv1
        context.maximum_version = versions
    if cert == "weak":
        context.set_ciphers("DEFAULT:@SECLEVEL=0")
    context.load_cert_chain(cert + ".pem", cert + ".key")

    def talk(raw):
        with context.wrap_socket(raw, server_side=True, suppress_ragged_eofs=False) as connection:
            answer(connection)

    serve(name, talk)


def first_line(connection):
    line = b""
    while not line.endswith(b"\n"):
        line += connection.recv(1)
    return line.decode().strip()


def hello(connection):
    asked = first_line(connection)
    connection.sendall(("%s: %s\n" % (connection.version(), asked)).encode())
    connection.unwrap()


def big(connection):
    first_line(connection)
    data = bytes(i % 251 for i in range(1_000_000))
    connection.sendall(b"big\n" + data)
    connection.unwrap()


def upload(connection):
    """Reads as many bytes as the first line says, slowly at first, and gives their hash."""
    left = int(first_line(connection))
    digest = hashlib.sha256()
    time.sleep(0.2)
    while left:
        data = connection.recv(min(left, 65536))
        digest.update(data)
        left -= len(data)
    connection.sendall(("uploaded " + digest.hexdigest()[:16] + "\n").encode())
    connection.unwrap()


def cut(connection):
    first_line(connection)
    connection.sendall(b"all of this line\nhalf of th")
    # Closes the socket without TLS's goodbye.
    socket.socket(fileno=connection.detach()).close()


def not_tls(raw):
    raw.recv(1000)
    raw.sendall(b"HTTP/1.1 400 Bad Request\r\n\r\n")


authority("ca")
authority("stranger")
certificate("ec")
certificate("rsa", key=RSA)
certificate("ip", names="IP:127.0.0.1")
certificate("other", names="DNS:elsewhere.test")
certificate("expired", days=(-30, -1))
certificate("future", days=(2, 30))
certificate("unknown", by="stranger")
certificate("weak", digest="sha1")
openssl("req", "-x509", "-newkey", *EC, "-nodes", "-subj", "/CN=localhost", "-days", "30",
        "-addext", "subjectAltName=DNS:localhost", "-keyout", "self.key", "-out", "self.pem")

V = ssl.TLSVersion
tls("tls13", "ec", hello, V.TLSv1_3)
tls("tls12", "ec", hello, V.TLSv1_2)
tls("rsa13", "rsa", hello, V.TLSv1_3)
tls("rsa12", "rsa", hello, V.TLSv1_2)
tls("ip", "ip", hello)
tls("big", "ec", big)
tls("upload", "ec", upload)
tls("cut", "ec", cut)
for name in ["other", "expired", "future", "unknown", "weak", "self"]:
    tls(name, name, hello)
tls("tls11", "rsa", hello, V.TLSv1_1)
serve("not_tls", not_tls)
serve("hangs_up", lambda raw: raw.recv(1000))
serve("silent", lambda raw: time.sleep(60))
print("ready", 0, flush=True)
threading.Event().wait()
