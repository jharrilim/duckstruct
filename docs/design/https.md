# HTTPS: `https://` in the `http` client, and HTTPS servers

Status: built, for the client, and later for servers (see "Servers").

## Goal

```duckstruct nocheck
use http::{ Client }

let client = Client { base: "https://api.example.com" }
let ducks = client.get("/ducks").await?
print(ducks.status)
```

This used to be `HttpError::Unsupported`, which ruled out most real APIs. Now an
`https://` URL works as an `http://` one does: nothing to import, turn on or install.

**In:** the client, TLS 1.2 and 1.3, checking the server's certificate and name.
**Out, for now:** servers (usually behind a proxy that does TLS; built later, see
"Servers"), client certificates, and HTTP/2. See "Later".

## Decisions

| | Proposed | Instead of |
|---|---|---|
| **Library** | Mbed TLS 4.1, bundled as source | the system's OpenSSL; rustls; BearSSL |
| **Trusted certificates** | the system's, or `SSL_CERT_FILE` | Mozilla's list, bundled |
| **Turning checks off** | not possible | an `insecure` option |
| **`net`** | no new public functions yet (`connect_tls` came later) | a public `connect_tls` |

### 1. The library: Mbed TLS 4.1, bundled

A new third-party dependency, approved (December 2026). It's C, licensed Apache 2.0 (or
GPL 2.0 or later), does TLS 1.2 and 1.3, and works over whatever reads and writes bytes,
which is what `net.c`'s non-blocking sockets need. 4.1 is a long-term branch, with fixes
until March 2029; 4.1.2 is its latest (November 2026).

It fits how `sqlite` is done: source in `crates/codegen/vendor/`, compiled once with the
user's C compiler, kept in the cache, and linked only into programs that use it. The
programs need nothing installed where they run. The sources and headers our options need
are 5.8 MB, against 9 MB for SQLite.

| | For | Against |
|---|---|---|
| **Mbed TLS, bundled** | As above | Security fixes are ours to take in, and need a rebuild of the program. Slower than OpenSSL. |
| **The system's OpenSSL** | No source to carry; the system updates it; fast | macOS has no OpenSSL to build with, so users would install one, and a program needs the same version wherever it runs |
| **rustls, by its C API** | Memory-safe; widely used | Needs Rust to build, or a prebuilt library for each platform inside `ds`; a program is linked by a C compiler alone today |
| **BearSSL** | Small and simple | No TLS 1.3, and no release since 2018 |
| **Each system's own** | Uses the keychain on macOS | Two implementations, and Linux has none |

**What it costs to keep:** Mbed TLS had two rounds of security fixes in 2026 (March and
July). Bundling means watching its advisories, and releasing when one matters.
`vendor/mbedtls/README.md` says how to update, as SQLite's does.

### 2. Trusted certificates: the system's

In order: the file `SSL_CERT_FILE` names, then the first of the places Linux
distributions and macOS keep them (`/etc/ssl/certs/ca-certificates.crt`,
`/etc/pki/tls/certs/ca-bundle.crt`, `/etc/ssl/ca-bundle.pem`,
`/etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem`, `/etc/ssl/cert.pem`). They're read
once, at the first `https` request.

- The system's list is kept up to date, and includes what a company adds to its machines.
  A bundled one goes stale inside every program already built.
- The cost: a small container image may have none. The error then says what to do:
  `no trusted certificates found: install ca-certificates, or set SSL_CERT_FILE`.
- On macOS, `/etc/ssl/cert.pem` is Apple's list. Certificates added to the keychain
  aren't in it; `SSL_CERT_FILE` is the way to use those.

### 3. Checks can't be turned off

There's no `insecure: true`. It's how test settings reach production, and the case for
it, a server of your own with a certificate of your own, is `SSL_CERT_FILE`.

### 4. `net` stays as it is

`http` reaches TLS through a hidden `__connect_tls_within`, beside `__connect_within`. A
public one can come when something needs it (Postgres will, and it starts TLS partway
through a connection, so designing for it now would be a guess).

Built since: `connect_tls(address)`, for a Discord bot, whose WebSocket starts with TLS. It's
`__connect_tls_within` with no limit, as `connect` has none: `within` gives it one. Starting
TLS on an open connection is still to come.

## What the program sees

- **URLs:** `https://host`, on port 443 unless given. `with_header`, `timeout`,
  `max_body`, and `base` are unchanged. `timeout` covers the handshake too.
- **Errors:** `HttpError::Unsupported` goes, as nothing gives it any more, and
  `InvalidUrl` says `not an http:// or https:// URL`. A response that's cut off is
  `BadResponse`, with the problem. `NetError` gains:

  ```duckstruct nocheck
  // The other side couldn't prove it's who it should be.
  Untrusted { host: string, reason: string },
  // TLS couldn't be set up or went wrong, and how. (First planned as `Secure`, which read
  // as if all was well.)
  Insecure { address: string, problem: string },
  ```

  Their messages read `can't trust example.com: its certificate has expired` (or `is for
  another name`, `isn't signed by anyone this system trusts`), and `no secure connection
  to example.com:443: the other side ended it`. Both are changes to
  public enums: a `match` on every `NetError` or `HttpError` variant needs updating.

## How it works

### `net.c` and `tls.c`

A connection gets an optional TLS state. `tls.c` has all that deals with Mbed TLS, and
never waits; `net.c` does the waiting, and keeps working on plain bytes: `buf` holds decrypted bytes, so `serve_reads`, lines and limits don't change.

- **Connecting:** once the TCP connection is made, the slot is a new kind, `HANDSHAKE`,
  until Mbed TLS is done. It says whether it waits to read or to write, which is what
  `poll()` watches for. The connecting deadline still applies. A failed handshake fails
  the connect, without trying the host's other addresses: they'd be the same server's.
- **Reading:** `receive` asks Mbed TLS instead of `recv`, and goes on until it has no
  more. It can hold decrypted bytes that `poll()` knows nothing about, so stopping early
  would hang. A session ticket arriving (TLS 1.3) isn't data: it asks again.
- **Writing:** `send_writes` gives Mbed TLS the bytes, at most 16 KiB taken at a time. A
  write that can't finish must be repeated with the same bytes, which the queue already
  keeps. Reading may need to write first, and the other way round, so `interest` uses
  what the last call asked for.
- **Arrived data comes first:** what a read wants and the connection's failure can arrive
  together (a site that ends without a goodbye), so a read is given what has arrived even
  if the connection has failed since. Reads used to fail at once, for plain TCP too.
- **No holding back:** TLS sends small messages one after another, and TCP would hold each
  until the one before was acknowledged, so `TCP_NODELAY` is set. It took a connection to a
  local server from 90 ms to 4 (half of that was the test server's own).
- **Closing:** `close` sends TLS's goodbye if it can without waiting. A connection that
  ends **without** the server's goodbye is an error, not an end: otherwise anyone on the
  way could cut a response short unnoticed. It only matters for a response with neither a
  length nor chunks, and is `BadResponse` there.
- **The name** is sent to the server (SNI) and checked against the certificate. An IP
  address is checked against the certificate's addresses.

The handshake's arithmetic runs on the main thread, so other tasks wait for it: about 1
to 4 ms at a time (measured). If that comes to matter, it can move to a helper thread, as
name lookups did.

### Linking

Every program that uses `http` gets `net`, and a plain server has no use for TLS. So TLS
is linked, and compiled the first time, only when the program can reach
`__net_connect_tls` (or, since servers, `__net_secure`). Without it `net.c` is compiled as now (`#ifdef DS_TLS`).

Whether it's called in the module isn't enough: today a program that uses `http` at all,
even only `url_encode`, contains every one of its functions, client and server. So the
LLVM backend first drops what `main` can't reach (LLVM's `internalize` and `globaldce`
passes, keeping `main` and the functions the C runtimes call), then looks at whether
`ds_net_connect_tls` is still there. That's worth having by itself:

| Program | Functions | Size |
|---|---|---|
| An `http` server | 296 → 98 | 348 KB → 209 KB |
| An `http` client | 266 → 107 | 347 KB → 209 KB |
| Only `url_encode` | 261 → 7 | 347 KB → 75 KB |

A program that uses `Client` always gets TLS, since its URLs aren't known until it runs.

The cache in `link.rs` was written for SQLite's one file. It's now general: a library's
name, files, where its headers are, and flags.

### Options

Options of our own (`mbedtls_config.h` and `mbedtls_crypto_config.h`, in
`crates/codegen/src/llvm`) turn on only: TLS 1.2 and 1.3 as a client, the modern ciphers
(AES-GCM, ChaCha20-Poly1305), key exchange with forward secrecy (X25519, P-256, P-384),
RSA and ECDSA certificates, and PEM files. No TLS 1.0 or 1.1, and no DTLS.

SHA-1 has to be on too, only so that old root certificates signed with it can be read: 41
of the 128 in macOS's list are, and a root's own signature isn't checked. Mbed TLS's
default rules still refuse SHA-1 anywhere else in a chain (tried, with
`sha1-intermediate.badssl.com`), and the tests check that.

## Tests

Nothing depends on the internet. `ds` had no TLS server, so a Rust test in
`tests/programs.rs` makes certificates with `openssl`, and runs servers written in Python
(`tests/tls/server.py`), which can end a connection badly on purpose. The test image has both.
`SSL_CERT_FILE` points the program at the test's own authority.

- **Works:** TLS 1.2 and 1.3; RSA and ECDSA; a body larger than 16 KiB each way; a body
  by length, by chunks, and to the end; many requests at once.
- **Refused:** an expired certificate, one for another name, one signed by an unknown
  authority, one signed by itself, one with SHA-1 in its chain, a TLS 1.1 server, and a
  server that isn't TLS.
- **Ends badly:** cut off in the handshake, in the body, and at the end with no goodbye;
  a server that never answers, against `timeout`.
- **No certificates:** `SSL_CERT_FILE` naming a file that isn't there.
- **Memory:** `live=0`, as for every program. Mbed TLS's own memory isn't in that count,
  so one test makes a few hundred requests and checks the process doesn't grow.
- **By hand, once:** a few real sites, on macOS and Linux.

## What the trial showed

Mbed TLS 4.1.2 with the options above, and a C program that fetches a page over a
non-blocking socket with `poll()`, on an Apple silicon Mac and on Linux (ARM, Debian 12).

| | macOS | Linux |
|---|---|---|
| Compiling it, once, on 8 cores | 2.4 s | 4.8 s |
| On one core | 12.9 s | 16.8 s |
| Added to a program, about | 240 KB | 200 KB |
| Reading the system's certificates | 1.8 ms | 2.4 ms |
| A handshake's work, in all | 1.5 to 5 ms | 1.3 to 5 ms |

- **Compile with several at once.** It's many files (110 in the trial, 63 since), so `ds` should run as many C compilers
  as there are cores.
- **It works with real sites**, over TLS 1.3 and 1.2, and refused each bad one tried:
  expired, for another name, signed by itself, by an unknown authority, with SHA-1 in its
  chain, and TLS 1.1. The reason is always there to report.
- **Big sites do leave out TLS's goodbye:** `www.google.com` ends without one. That has to
  be fine when the response says its length or is in chunks, as planned under "Closing".
- **Memory doesn't grow:** the same peak, 1.9 MB, for 20 connections and for 400.
- **It's fast enough:** 200 MB from a server on the same machine in half a second.

## Steps

Each is a branch with its tests and docs, and leaves everything working.

1. **Try it.** Done.
2. **Drop what a program can't reach** in the LLVM backend. Useful without the rest.
   Done: `keep_to_itself` in `crates/codegen/src/llvm/module.rs`.
3. **The vendored source and the general cache** in `link.rs`, with SQLite moved onto it,
   compiling several files at once. Done: 63 of its 110 C files are needed, 5.8 MB with
   their headers. `vendor/mbedtls/README.md` says where they're from and how to update.
4. **TLS in `net.c`**: `__connect_tls_within`, trusted certificates, and the errors. Done,
   with the tests of connections below (`tests/tls`).
5. **`https://` in `http`**, with the tests above. Done. Tried on real sites too: seventeen
   from a native program on Linux, and ten on a Mac with the C runtime alone.
6. **Docs**: the `http` and `net` reference pages, with what a container image needs. Done.

## Servers

Built after the client, for [jharrilim/duckstruct#53](https://github.com/jharrilim/duckstruct/issues/53):
a server binary with nothing in front of it (a webhook receiver, a service on a LAN, a dev
server).

```duckstruct nocheck
use http::{ Server, Request, text }
use file::{ read_bytes }

let cert = read_bytes("cert.pem").await?
let key = read_bytes("key.pem").await?
Server {}.get("/", f(req: Request) = text(200, "hi")).listen_tls("0.0.0.0:8443", cert, key).await?
```

| | Chosen | Instead of |
|---|---|---|
| **Surface** | `net::listen_tls(address, cert, key)`, and `Server.listen_tls` over it | an option on `Server`; a `Listener.secure` |
| **Certificate and key** | PEM `bytes`, the program reads them | paths |
| **The handshake** | done by the connection's first reads and writes | done in `accept` |
| **Errors** | `NetError::BadCertificate`, before listening | at the first connection |

- **`bytes`, not paths**, so a program can take them from anywhere (a file, the environment,
  a secret store) and `net` reads no files. Both are parsed, and the key checked against the
  certificate, before `listen_tls` returns, so a wrong pair is an error at start-up and not a
  failed handshake for every client.
- **Keys:** what Mbed TLS reads: RSA and ECDSA, as PKCS#8 or the older PEM forms. It reads no
  encrypted keys, and says so, with the `openssl` command that decrypts one.
- **The handshake isn't `accept`'s.** An accepted connection has TLS from the start, and
  Mbed TLS does the handshake inside the connection's first reads and writes, which go on
  as it reads and writes (`net.c` already waited on whatever TLS wants, for the client). So a
  client that connects and says nothing holds up no other, and the server's read timeouts
  (`idle`, for `http`) cover it without anything new. A client that doesn't speak TLS fails
  that read, and `http` closes the connection as for any read that fails.
- **ALPN:** `http/1.1` is offered, as the client does, so clients that ask don't fall back
  to guessing.
- **Size:** `ssl_tls12_server.c` and `ssl_tls13_server.c` join the vendored source, with
  `MBEDTLS_SSL_SRV_C`. A program that's only a client links them in but never reaches them.

**Tests** (`tests/tls`): a server from `listen_tls`, with Python's TLS (OpenSSL's) as the
client: TLS 1.2 and 1.3, two requests on one connection, a body of 500 kB each way, a client
that never starts its handshake while the others are served, and one that sends plain HTTP.
Each with an ECDSA key and an RSA one, as PKCS#8 and in the older forms. And the errors: a
key that isn't the certificate's, an encrypted one, and text that isn't PEM.

## Later

- **TLS for servers.** Done: see "Servers".
- **Several certificates by name (SNI)** for one server, and reloading them without a restart.
- **Starting TLS on an open connection**, for Postgres.
- **Keeping connections open** between requests. Done: see [http.md](http.md).
- **Client certificates.**
