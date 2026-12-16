"""Servers for the tests of TLS and of `http`'s client (tests/tls/mod.rs), each on a port of
its own, and the certificates they use, made in the current directory. Prints `name port` for each, then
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


def request(connection):
    """An HTTP request: its first line, headers and body."""
    data = b""
    while b"\r\n\r\n" not in data:
        data += some(connection)
    head, body = data.split(b"\r\n\r\n", 1)
    first, *headers = head.decode().split("\r\n")
    headers = dict(h.lower().split(": ", 1) for h in headers)
    while len(body) < int(headers.get("content-length", 0)):
        body += some(connection)
    return first, headers, body


def some(connection):
    data = connection.recv(65536)
    if not data:
        raise OSError("the other side is done")
    return data


def staying(answer):
    """Answers requests on a connection until the other side ends it. `answer(which, nth,
    method)` is given the connection's number, the request's on it, and its method, and
    gives what to send (with a status line), or None to close without answering."""
    connections = [0]

    def talk(connection):
        connections[0] += 1
        which, nth = connections[0], 0
        while True:
            first, headers, _ = request(connection)
            assert "connection" not in headers, headers
            nth += 1
            reply = answer(which, nth, first.split()[0])
            if reply is None:
                return
            connection.sendall(b"HTTP/1.1 200 OK\r\n" + reply)

    return talk


def numbers(which, nth, method=""):
    """The connection's number and the request's on it, with their length."""
    body = b"%d.%d" % (which, nth)
    return b"Content-Length: %d\r\n\r\n" % len(body) + body


def chunk(body):
    return b"%x\r\n%s\r\n" % (len(body), body)

def http(*parts, goodbye=True):
    """Answers a request with `parts`, each sent on its own, after the status."""

    def answer(connection):
        request(connection)
        connection.sendall(b"HTTP/1.1 200 OK\r\n")
        for part in parts:
            connection.sendall(part)
        if goodbye:
            connection.unwrap()
        else:
            socket.socket(fileno=connection.detach()).close()

    return answer


def once(connection):
    """Answers one request as if there could be more, then closes."""
    request(connection)
    connection.sendall(b"HTTP/1.1 200 OK\r\n" + numbers(0, 1))


def echo(connection):
    """Answers with the request's first line and host, and its body."""
    first, headers, body = request(connection)
    connection.sendall(("HTTP/1.1 201 Created\r\nX-Asked: %s\r\nX-Host: %s\r\nContent-Length: %d\r\n\r\n"
                        % (first, headers["host"], len(body))).encode() + body)
    connection.unwrap()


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
CHUNKS = b"Transfer-Encoding: chunked\r\n\r\n5\r\nquack\r\n3\r\n, 2\r\n0\r\n\r\n"
tls("echo", "ec", echo)
tls("length", "ec", http(b"Content-Length: 5\r\n\r\n", b"quack"))
tls("chunks", "ec", http(CHUNKS))
tls("to_the_end", "ec", http(b"\r\n", b"quack, ", b"quack"))
tls("length_cut", "ec", http(b"Content-Length: 5\r\n\r\nquack", goodbye=False))
tls("chunks_cut", "ec", http(CHUNKS, goodbye=False))
tls("to_the_end_cut", "ec", http(b"\r\n", b"quack, ", b"quack", goodbye=False))
tls("body_cut", "ec", http(b"Content-Length: 50\r\n\r\nquack", goodbye=False))
tls("headers_cut", "ec", http(b"Content-Len", goodbye=False))
tls("never_answers", "ec", lambda connection: time.sleep(60))
tls("stays", "ec", staying(numbers))
serve("stays_plain", staying(numbers))
serve("once", once)
# Each of these can't be used again, for a reason in its first answer.
serve("says_close", staying(lambda which, nth, _: b"Connection: Close\r\n" + numbers(which, nth)))
serve("two_lengths", staying(lambda which, nth, _: b"Transfer-Encoding: chunked\r\n" b"Content-Length: 3\r\n\r\n"
                             + chunk(b"%d.%d" % (which, nth)) + b"0\r\n\r\n"))
serve("says_more", staying(lambda which, nth, _: numbers(which, nth) + b"HTTP/1.1 200 OK\r\n"))
serve("chunked", staying(lambda which, nth, _: b"Transfer-Encoding: chunked\r\n\r\n"
                         + chunk(b"%d.%d" % (which, nth)) + b"0\r\nTrailer: x\r\n\r\n"))
# Closes as the second request on a connection arrives.
serve("closes_on_second", staying(lambda which, nth, _: numbers(which, nth) if nth == 1 else None))
tls("closes_on_second_tls", "ec", staying(lambda which, nth, _: numbers(which, nth) if nth == 1 else None))
serve("never_answers_second", staying(lambda which, nth, _: numbers(which, nth) if nth == 1 else time.sleep(60)))
serve("not_tls", not_tls)
serve("hangs_up", lambda raw: raw.recv(1000))
serve("silent", lambda raw: time.sleep(60))
print("ready", 0, flush=True)
threading.Event().wait()
