"""Servers for the tests of TLS, `http`'s client (tests/tls/mod.rs) and `websocket`'s (tests/websocket/mod.rs), each on a port of
its own, and the certificates they use, made in the current directory. Prints `name port` for each, then
runs until it's killed."""

import base64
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
    port = listener.getsockname()[1]
    print(name, port, flush=True)
    return port


def quietly(talk, connection):
    try:
        talk(connection)
    except (OSError, EOFError):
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

    return serve(name, talk)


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


def proxy(behind):
    """A proxy, which goes to nothing but `behind`, the port of a TLS server, whatever a tunnel is asked
    for. What it does goes by the tunnel's name. A request it's sent itself is answered with what
    it was, or if it's for `asked.test`, with the tunnels asked for since the last like it."""
    tunnels = []

    def talk(connection):
        while True:
            data = b""
            while not data.endswith(b"\r\n\r\n"):
                data += exactly(connection, 1)
            first, *headers = data.decode().strip().split("\r\n")
            headers = dict(h.split(": ", 1) for h in headers)
            method, target, _ = first.split(" ")
            who = base64.b64decode(headers.get("proxy-authorization", "Basic ").split(" ")[1]).decode() or "nobody"
            if method != "CONNECT":
                said = "%s for %s, host %s" % (target, who, headers["host"])
                if "asked.test" in target:
                    said = "; ".join(tunnels) or "no tunnels"
                    tunnels.clear()
                connection.sendall(("HTTP/1.1 200 OK\r\nContent-Length: %d\r\n\r\n%s" % (len(said), said)).encode())
                continue
            tunnels.append("%s for %s" % (target, who))
            assert headers["host"] == target
            if target.startswith("refused"):
                connection.sendall(b"HTTP/1.1 502 Bad Gateway\r\nContent-Length: 0\r\n\r\n")
                return
            if target.startswith("members") and who != "dot:p@ss:w%rd":
                connection.sendall(b"HTTP/1.1 407 Proxy Authentication Required\r\n\r\n")
                return
            if target.startswith("nonsense"):
                connection.sendall(b"quack\r\n\r\n")
                return
            if target.startswith("silent"):
                time.sleep(60)
            connection.sendall(b"HTTP/1.1 200 Connection established\r\nVia: us\r\n\r\n"
                               + (b"too soon" if target.startswith("early") else b""))
            server = socket.create_connection(("127.0.0.1", behind))
            back = threading.Thread(target=quietly, args=(lambda s: pass_on(s, connection), server), daemon=True)
            back.start()
            pass_on(connection, server)
            return

    return talk


def pass_on(source, to):
    while data := source.recv(65536):
        to.sendall(data)
    to.shutdown(socket.SHUT_WR)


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
certificate("tunnel", names="DNS:duck.test,DNS:members.test,DNS:early.test,IP:192.0.2.7")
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


# What each WebSocket client said, by the name its URL gave: each frame's kind and data.
said = {}


def frame(kind, data):
    n = len(data)
    size = bytes([n]) if n < 126 else b"\x7e" + n.to_bytes(2, "big") if n < 65536 else b"\x7f" + n.to_bytes(8, "big")
    return bytes([128 | kind]) + size + data


def exactly(connection, n):
    data = b""
    while len(data) < n:
        more = connection.recv(n - len(data))
        if not more:
            raise EOFError
        data += more
    return data


def listen_to(connection, name):
    """Writes down the client's frames, until it closes or goes."""
    heard = said[name] = []
    masks = set()
    try:
        while True:
            first, size = exactly(connection, 2)
            if not size & 128:
                heard.append("NOT MASKED")
                return
            n = size & 127
            if n > 125:
                n = int.from_bytes(exactly(connection, 2 if n == 126 else 8), "big")
            mask = exactly(connection, 4)
            masks.add(mask)
            data = bytes(b ^ mask[i % 4] for i, b in enumerate(exactly(connection, n)))
            heard.append("%d:%s" % (first & 15, data.hex() if n < 20 else "%d bytes" % n))
            if first & 15 == 8:
                return
    except (EOFError, OSError):
        heard.append("gone")
    finally:
        if len(masks) < len(heard) - 1:
            heard.append("SAME MASK")


def websocket(connection):
    """Does what the URL says: `/name/` and steps with `-` between. Hex is sent as it is, `t5`
    is a text message that long, `w50` waits that many milliseconds, `s` sends what the last
    client with that name said, and `x` hangs up. Or `/no/` and what's wrong with the answer."""
    head = b""
    while not head.endswith(b"\r\n\r\n"):
        head += exactly(connection, 1)
    lines = head.decode().split("\r\n")
    asked = dict(line.lower().split(": ", 1) if i else (line, "") for i, line in enumerate(lines) if ": " in line)
    key = next(line.split(": ", 1)[1] for line in lines if line.lower().startswith("sec-websocket-key"))
    _, name, steps = lines[0].split(" ")[1].split("/", 2)
    wrong = steps if name == "no" else ""
    if wrong == "answer":
        time.sleep(60)
    if wrong == "404":
        connection.sendall(b"HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n")
        return
    if wrong == "more":
        return
    accept = base64.b64encode(hashlib.sha1((key + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11").encode()).digest())
    if wrong == "key":
        accept = b"AAAA" + accept[4:]
    answer = b"HTTP/1.1 101 Switching Protocols\r\nSec-WebSocket-Accept: " + accept
    # (It may be a list, but Node takes only the one.)
    answer += b"\r\nConnection: %sUpgrade\r\n" % (b"" if asked.get("user-agent") == "node" else b"keep-alive, ")
    if wrong != "upgrade":
        answer += b"Upgrade: WebSocket\r\n"
    if wrong == "extension":
        answer += b"Sec-WebSocket-Extensions: permessage-deflate\r\n"
    if wrong == "protocol":
        answer += b"Sec-WebSocket-Protocol: swan\r\n"
    elif "sec-websocket-protocol" in asked:
        answer += b"Sec-WebSocket-Protocol: " + asked["sec-websocket-protocol"].split(", ")[-1].encode() + b"\r\n"
    # The first frames may come with the answer.
    out = answer + b"\r\n"
    for step in steps.split("-") if not wrong else []:
        if step == "":
            continue
        if step[0] == "w":
            connection.sendall(out)
            out = b""
            time.sleep(int(step[1:]) / 1000)
        elif step == "x":
            connection.sendall(out)
            return
        elif step == "s":
            for _ in range(200):
                if said.get(name) is not None and said[name] and said[name][-1].split(":")[0] in ("8", "gone", "SAME MASK", "NOT MASKED"):
                    break
                time.sleep(0.01)
            out += frame(1, " ".join(said.get(name, ["nothing"])).encode())
            name = "reader"
        elif step[0] == "t":
            out += frame(1, b"x" * int(step[1:]))
        else:
            out += bytes.fromhex(step)
    connection.sendall(out)
    listen_to(connection, name)


serve("proxy", proxy(tls("behind", "tunnel", staying(numbers))))
serve("websocket", websocket)
tls("websocket_tls", "ec", websocket)
serve("hangs_up", lambda raw: raw.recv(1000))
serve("silent", lambda raw: time.sleep(60))
print("ready", 0, flush=True)
threading.Event().wait()
