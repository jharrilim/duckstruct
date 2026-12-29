//! TLS connections, and `http`'s client, from native programs, against servers on this
//! machine (tests/tls/server.py, with Python's and OpenSSL's TLS).

use super::servers::Servers;
use super::*;

/// Compiles `source` as a native program, in a folder of its own.
pub(super) fn build(name: &str, source: &str) -> (tempfile::TempDir, std::path::PathBuf) {
  let program = Program {
    name: name.to_string(),
    source: source.to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
    modules: Vec::new(),
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let compiler = Compiler::new().with_memory_report(true);
  let exe = build_llvm(compiler, &program, dir.path()).expect("builds");
  (dir, exe)
}

/// Connects to every address in `ADDRESSES` at once, sends each a line, and prints what
/// comes back: a line at a time, then why it ended.
const CLIENT: &str = r#"
use net::{ __connect_tls_within, Connection }
use os::{ env }

f lines(conn: Connection, so_far: string): Task<string> = match conn.read_line().await {
  Result::Ok(value) => match value {
    Option::Some(value) => lines(conn, so_far + " [" + value + "]").await,
    Option::None => so_far + " end",
  },
  Result::Err(error) => so_far + " " + error.message(),
}

f talk(address: string): Task<string> = match __connect_tls_within(address, 3000).await {
  Result::Ok(value) => {
    let _ = value.write_text("hello\n").await
    let said = lines(value, "").await
    value.close()
    said
  },
  Result::Err(error) => " " + error.message(),
}

let addresses = match env("ADDRESSES") { Option::Some(value) => value.split(","), Option::None => [] }
let talks = for address in addresses { talk(address) }
for said in talks |0| |n, i| {
  print(addresses[i] + said.await)
  n + 1
}
"#;

/// What `CLIENT` prints for each of `addresses`, and how much memory it has left.
fn talk(servers: &Servers, exe: &Path, trusted: &str, addresses: &[String]) -> Vec<String> {
  let (stdout, stderr) = run_with_stderr(
    Command::new(exe)
      .env("SSL_CERT_FILE", servers.path(trusted))
      .env("ADDRESSES", addresses.join(",")),
  )
  .expect("runs");
  assert!(stderr.contains("ds-memory: live=0 "), "{}", stderr);
  stdout.lines().map(str::to_string).collect()
}

#[test]
fn tls_connections() {
  let servers = Servers::start();
  let (_dir, exe) = build("tls_connections", CLIENT);
  let name = "can't trust localhost: its certificate ";
  let cases = [
    ("tls13", "[TLSv1.3: hello] end".to_string()),
    ("tls12", "[TLSv1.2: hello] end".to_string()),
    ("rsa13", "[TLSv1.3: hello] end".to_string()),
    ("rsa12", "[TLSv1.2: hello] end".to_string()),
    // What arrived before the end is still read.
    (
      "cut",
      "[all of this line] no secure connection to ADDRESS: the other side ended it without saying so, so part may be missing".to_string(),
    ),
    ("expired", format!("{name}has expired")),
    ("future", format!("{name}isn't valid yet")),
    ("other", format!("{name}is for another name")),
    ("ip", format!("{name}is for another name")),
    (
      "unknown",
      format!("{name}isn't signed by anyone this system trusts"),
    ),
    (
      "self",
      format!("{name}isn't signed by anyone this system trusts"),
    ),
    (
      "weak",
      format!("{name}is signed in a way that isn't safe any more"),
    ),
    (
      "tls11",
      "no secure connection to ADDRESS: the other side refused it".to_string(),
    ),
    (
      "not_tls",
      "no secure connection to ADDRESS: the other side sent something that isn't TLS".to_string(),
    ),
    (
      "hangs_up",
      "no secure connection to ADDRESS: the other side ended it".to_string(),
    ),
    ("silent", "timed out waiting for ADDRESS".to_string()),
  ];
  let addresses: Vec<String> = cases
    .iter()
    .map(|(server, _)| format!("localhost:{}", servers.port(server)))
    .collect();
  let expected: Vec<String> = cases
    .iter()
    .zip(&addresses)
    .map(|((_, says), address)| format!("{address} {}", says.replace("ADDRESS", address)))
    .collect();
  assert_eq!(talk(&servers, &exe, "ca.pem", &addresses), expected);

  // By its address, which the certificate must be for.
  let by_address = |server: &str| vec![format!("127.0.0.1:{}", servers.port(server))];
  let ip = by_address("ip");
  assert_eq!(
    talk(&servers, &exe, "ca.pem", &ip),
    vec![format!("{} [TLSv1.3: hello] end", ip[0])]
  );
  let ec = by_address("tls13");
  assert_eq!(
    talk(&servers, &exe, "ca.pem", &ec),
    vec![format!(
      "{} can't trust 127.0.0.1: its certificate is for another name",
      ec[0]
    )]
  );

  // With nobody to trust.
  let one = vec![addresses[0].clone()];
  assert_eq!(
    talk(&servers, &exe, "nothing.pem", &one),
    vec![format!(
      "{0} no secure connection to {0}: there are no certificates in the file SSL_CERT_FILE names",
      one[0]
    )]
  );
}

/// A connection that's closed gives back what TLS held for it, tens of kilobytes, which the
/// memory report doesn't count: after hundreds, one after another, the program is no bigger.
#[test]
fn tls_frees_its_connections() {
  let servers = Servers::start();
  let source = r#"
use net::{ connect_tls }
use os::{ env }

let port = match env("PORT") { Option::Some(value) => value, Option::None => "" }

f once(): Task<Result<number, NetError>> = {
  let conn = connect_tls("localhost:" + port).await?
  conn.write_text("hello\n").await?
  let said = conn.read_to_end().await?
  conn.close()
  said.length()
}

print(for i in 0..600 |0| |n| match once().await {
  Result::Ok(value) => n + 1,
  Result::Err(error) => n,
})
"#;
  let (_dir, exe) = build("tls_frees_its_connections", source);
  // Python's own memory is in the figure too, about 10 MB. `ru_maxrss` is in kilobytes on
  // Linux but in bytes on macOS.
  let script = "import resource, subprocess, sys
print(subprocess.run(sys.argv[1:], check=True, capture_output=True, text=True).stdout.strip())
peak = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss
print(peak // 1024 if sys.platform == 'darwin' else peak)";
  let (stdout, _) = run_with_stderr(
    Command::new("python3")
      .args(["-c", script])
      .arg(&exe)
      .env("SSL_CERT_FILE", servers.path("ca.pem"))
      .env("PORT", servers.port("tls13")),
  )
  .expect("runs");
  let (connections, peak) = stdout.trim().split_once('\n').expect("two lines");
  assert_eq!(connections, "600");
  let peak: usize = peak.parse().expect("a number of kilobytes");
  assert!(peak < 16_000, "it took {} kB", peak);
}

/// `connect_tls` gives `connect`'s errors as well as TLS's, and as it has no limit of its own,
/// `within` gives up on a server that never answers the handshake.
#[test]
fn connect_tls_gives_up() {
  let servers = Servers::start();
  let source = r#"
use net::{ connect_tls, listen }
use os::{ env }
use time::{ within }

f why(address: string): Task<string> = match connect_tls(address).await {
  Result::Ok(value) => { value.close(); "connected" },
  Result::Err(error) => error.message(),
}

print(why("nowhere").await)
let gone = listen("127.0.0.1:0").await?
let address = gone.address()
gone.close()
print(why(address).await == "connection refused by " + address)
for name in ["SILENT", "EXPIRED", "FINE"] {
  let port = match env(name) { Option::Some(value) => value, Option::None => "" }
  print(match within(1500, why("localhost:" + port)).await {
    Result::Ok(value) => value,
    Result::Err(error) => error.message(),
  })
}
"#;
  let (_dir, exe) = build("connect_tls_gives_up", source);
  let (stdout, stderr) = run_with_stderr(
    Command::new(&exe)
      .env("SSL_CERT_FILE", servers.path("ca.pem"))
      .env("SILENT", servers.port("silent"))
      .env("EXPIRED", servers.port("expired"))
      .env("FINE", servers.port("tls13")),
  )
  .expect("runs");
  assert!(stderr.contains("ds-memory: live=0 "), "{}", stderr);
  assert_eq!(
    stdout,
    "not an address: nowhere\ntrue\ntook longer than 1500 ms\n\
     can't trust localhost: its certificate has expired\nconnected\n"
  );
}

/// More than fits in a TLS record, or in what the system holds, both ways at once, with
/// reads of every kind.
#[test]
fn tls_carries_a_lot() {
  let servers = Servers::start();
  let source = r#"
use net::{ connect_tls }
use os::{ env }

f port(name: string): string = match env(name) { Option::Some(value) => "localhost:" + value, Option::None => "" }

f download(): Task<Result<string, NetError>> = {
  let conn = connect_tls(port("BIG")).await?
  conn.write_text("go\n").await?
  let first = conn.read_line().await?
  let exact = conn.read_exact(100000).await?
  let rest = conn.read_to_end().await?
  conn.close()
  let wrong = for b in exact.to_array() |0| |n, i| if b as i32 == i % 251 { n } else { n + 1 }
  let wrong_after = for b in rest.to_array() |0| |n, i| if b as i32 == (i + 100000) % 251 { n } else { n + 1 }
  let name = match first { Option::Some(value) => value, Option::None => "nothing" }
  "${name} ${exact.length() + rest.length()} bytes, ${wrong + wrong_after} wrong"
}

f upload(text: string): Task<Result<string, NetError>> = {
  let conn = connect_tls(port("UPLOAD")).await?
  conn.write_text("${text.length()}\n").await?
  conn.write_text(text).await?
  let said = conn.read_line().await?
  conn.close()
  match said { Option::Some(value) => value, Option::None => "nothing" }
}

let tasks = [download(), upload("0123456789".repeat(200000)), download(), upload("")]
for t in tasks |0| |n, i| {
  match t.await {
    Result::Ok(value) => print(value),
    Result::Err(error) => print(error.message()),
  }
  n + 1
}
"#;
  let (_dir, exe) = build("tls_carries_a_lot", source);
  let (stdout, stderr) = run_with_stderr(
    Command::new(&exe)
      .env("SSL_CERT_FILE", servers.path("ca.pem"))
      .env("BIG", servers.port("big"))
      .env("UPLOAD", servers.port("upload")),
  )
  .expect("runs");
  assert!(stderr.contains("ds-memory: live=0 "), "{}", stderr);
  assert_eq!(
    stdout,
    "big 1000000 bytes, 0 wrong\nuploaded HASH\nbig 1000000 bytes, 0 wrong\nuploaded e3b0c44298fc1c14\n"
      .replace("HASH", &sha256_of_digits())
  );
}

/// The start of the SHA-256 of what's uploaded, as Python works it out.
fn sha256_of_digits() -> String {
  let output = Command::new("python3")
    .arg("-c")
    .arg("import hashlib\nprint(hashlib.sha256(b'0123456789' * 200000).hexdigest()[:16])")
    .output()
    .expect("python3 runs");
  String::from_utf8(output.stdout).unwrap().trim().to_string()
}

/// `http`'s `Client` over `https://`.
#[test]
fn https_requests() {
  let servers = Servers::start();
  let source = r#"
use http::{ Client, Response }
use os::{ env }

struct Duck { name: string, quacks: number }

f shown(got: Result<Response, HttpError>): string = match got {
  Result::Ok(value) => value.status + " " + value.body.to_text_lossy(),
  Result::Err(error) => "error: " + error.message(),
}

f get(url: string): Task<string> = shown((Client { timeout: 3000 }).get(url).await)

let urls = match env("URLS") { Option::Some(value) => value.split(","), Option::None => [] }
let gets = for url in urls { get(url) }
for got in gets |0| |n, i| {
  print(got.await)
  n + 1
}

// The last is a server that answers with what it was sent.
let client = Client { base: urls[urls.length() - 1] }
let res = client.post("/ducks?all", Duck::to_json(Duck { name: "x".repeat(100000), quacks: 3 })).await?
let sent = match res.header("x-asked") { Option::Some(value) => value, Option::None => "" }
let host = match res.header("x-host") { Option::Some(value) => value, Option::None => "" }
print("${res.status} ${sent} ${host}")
let duck = Duck::decode(res.text()?)?
print("${duck.name.length()} ${duck.quacks}")
"#;
  let (_dir, exe) = build("https_requests", source);
  let url = |server: &str| format!("https://localhost:{}", servers.port(server));
  let cases = [
    ("length", "200 quack"),
    ("chunks", "200 quack, 2"),
    ("to_the_end", "200 quack, quack"),
    // All of it came, as its length or last chunk says.
    ("length_cut", "200 quack"),
    ("chunks_cut", "200 quack, 2"),
    // Nothing says whether all of it came.
    (
      "to_the_end_cut",
      "error: bad response from URL: the other side ended it without saying so, so part may be missing",
    ),
    (
      "body_cut",
      "error: bad response from URL: the other side ended it without saying so, so part may be missing",
    ),
    ("headers_cut", "error: bad response from URL: its headers don't parse"),
    ("never_answers", "error: timed out waiting for HOST"),
    ("silent", "error: timed out waiting for HOST"),
    ("expired", "error: can't trust localhost: its certificate has expired"),
    (
      "not_tls",
      "error: no secure connection to HOST: the other side sent something that isn't TLS",
    ),
    ("echo", "201 "),
  ];
  let urls: Vec<String> = cases.iter().map(|(server, _)| url(server)).collect();
  let mut expected = String::new();
  for ((_, says), url) in cases.iter().zip(&urls) {
    let host = url.strip_prefix("https://").unwrap();
    expected += &says.replace("URL", url).replace("HOST", host);
    expected.push('\n');
  }
  expected += &format!(
    "201 POST /ducks?all HTTP/1.1 localhost:{}\n100000 3\n",
    servers.port("echo")
  );
  let (stdout, stderr) = run_with_stderr(
    Command::new(&exe)
      .env("SSL_CERT_FILE", servers.path("ca.pem"))
      .env("URLS", urls.join(",")),
  )
  .expect("runs");
  assert_eq!(stdout, expected);
  assert!(stderr.contains("ds-memory: live=0 "), "{}", stderr);
}

/// A connection is used again for the next request to the same place, unless the server's
/// answer or what it did since says it can't be. Each server answers with the connection's
/// number and the request's on it.
#[test]
fn http_client_reuses_connections() {
  let servers = Servers::start();
  let source = r#"
use http::{ Client, Response }
use os::{ env }
use time::{ sleep }

let client = Client { timeout: 1500 }

f shown(got: Result<Response, HttpError>): string = match got {
  Result::Ok(value) => value.body.to_text_lossy(),
  Result::Err(error) => error.message(),
}

// Requests one after another, each `pause` milliseconds after the last.
f several(url: string, methods: [string], pause: number = 0): Task<string> =
  for method in methods |url| |acc, i| {
    if pause > 0 { sleep(pause).await }
    acc + " | " + shown(client.request(method, url).await)
  }

f url(name: string): string = match env(name) { Option::Some(value) => value, Option::None => "" }

for name in ["STAYS", "STAYS_PLAIN", "CHUNKED", "ONCE", "SAYS_CLOSE", "TWO_LENGTHS", "SAYS_MORE", "CLOSES_ON_SECOND", "CLOSES_ON_SECOND_TLS"] {
  // `ONCE` hangs up after its answer without saying it will. A POST sent before that's noticed
  // fails, rightly, as it isn't safe to send twice: so give it time to be.
  let pause = if name == "ONCE" { 300 } else { 0 }
  print(name + several(url(name), ["GET", "GET", "POST"], pause).await.slice(url(name).length()))
}
// A request that isn't safe to send twice isn't, and the next is on a new connection.
print("POSTED" + several(url("CLOSES_ON_SECOND"), ["GET", "POST", "GET"]).await.slice(url("CLOSES_ON_SECOND").length()))
// Nor is one that took too long.
print("SILENT" + several(url("NEVER_ANSWERS_SECOND"), ["GET", "GET", "GET"]).await.slice(url("NEVER_ANSWERS_SECOND").length()))
// No body to wait for.
print("HEAD" + several(url("STAYS_PLAIN"), ["GET"]).await.slice(url("STAYS_PLAIN").length()))

// Several at once each have their own, which the next several share.
let first = for n in 0..5 { client.get(url("STAYS") + "/" + n) }
for got in first |0| |n, i| { let _ = got.await; n + 1 }
let then = for n in 0..5 { client.get(url("STAYS") + "/" + n) }
let on_new = for got in then |0| |n, i| if shown(got.await).ends_with(".1") { n + 1 } else { n }
print("AT ONCE ${on_new} on new connections")
"#;
  let (_dir, exe) = build("http_client_reuses_connections", source);
  let mut command = Command::new(&exe);
  command.env("SSL_CERT_FILE", servers.path("ca.pem"));
  for (name, port) in &servers.ports {
    let scheme = if matches!(name.as_str(), "stays" | "closes_on_second_tls") {
      "https"
    } else {
      "http"
    };
    command.env(name.to_uppercase(), format!("{scheme}://localhost:{port}"));
  }
  let started = std::time::Instant::now();
  let (stdout, stderr) = run_with_stderr(&mut command).expect("runs");
  let bad = |scheme: &str, name: &str, problem: &str| {
    format!(
      "bad response from {scheme}://localhost:{}: {problem}",
      servers.port(name)
    )
  };
  let closes = bad(
    "http",
    "closes_on_second",
    "the server closed without answering",
  );
  let cuts = bad(
    "https",
    "closes_on_second_tls",
    "the other side ended it without saying so, so part may be missing",
  );
  let silent = servers.port("never_answers_second");
  assert_eq!(
    stdout,
    format!(
      "STAYS | 1.1 | 1.2 | 1.3
STAYS_PLAIN | 1.1 | 1.2 | 1.3
CHUNKED | 1.1 | 1.2 | 1.3
ONCE | 0.1 | 0.1 | 0.1
SAYS_CLOSE | 1.1 | 2.1 | 3.1
TWO_LENGTHS | 1.1 | 2.1 | 3.1
SAYS_MORE | 1.1 | 2.1 | 3.1
CLOSES_ON_SECOND | 1.1 | 2.1 | {closes}
CLOSES_ON_SECOND_TLS | 1.1 | 2.1 | {cuts}
POSTED | 3.1 | {closes} | 4.1
SILENT | 1.1 | timed out waiting for localhost:{silent} | 2.1
HEAD | 1.4
AT ONCE 0 on new connections
"
    )
  );
  assert!(stderr.contains("ds-memory: live=0 "), "{}", stderr);
  // The connections it still has don't keep it running.
  assert!(started.elapsed().as_secs() < 10, "{:?}", started.elapsed());
}

/// A body sent as it's made over TLS, more than anything on the way holds, while the client waits for
/// the answer: which is one more of it.
#[test]
fn http_client_uploads_over_tls() {
  let servers = Servers::start();
  let source = r#"
use http::{ Client, Sender }
use os::{ env }

let url = match env("URL") { Option::Some(value) => value, Option::None => "" }
let piece = (for i in 0..100000 { i % 251 }).to_bytes()
let all = for _ in 0..30 |b""| |all| all + piece
with let res = ((Client {}).upload("PUT", url, f(out: Sender) = for _ in 0..30 |0| |n| n + out.send_bytes(piece).await?, length = 3000000).await?) {
  print(res.status)
  print(res.read_all().await? == all)
}
"#;
  let (_dir, exe) = build("http_client_uploads_over_tls", source);
  let (stdout, stderr) = run_with_stderr(
    Command::new(&exe)
      .env("SSL_CERT_FILE", servers.path("ca.pem"))
      .env(
        "URL",
        format!("https://localhost:{}/", servers.port("echo")),
      ),
  )
  .expect("runs");
  assert!(stderr.contains("ds-memory: live=0 "), "{}", stderr);
  assert_eq!(stdout, "201\ntrue\n");
}

/// `http`'s client through a proxy (`tests/tls/server.py`'s): the one it's given, or the one the
/// environment says, and for which hosts.
#[test]
fn http_client_proxies() {
  let servers = Servers::start();
  let source = r#"
use http::{ Client, Proxy }
use os::{ args, env }

f shown(got: Result<string, HttpError>): string = match got {
  Result::Ok(value) => value,
  Result::Err(error) => error.message(),
}

let set = match env("SET") { Option::Some(value) => value, Option::None => "" }
let client = Client {
  timeout: 1500,
  proxy: if set == "" { Proxy::Environment } else if set == "off" { Proxy::Off } else { Proxy::At { url: set } },
}

// Each URL in turn; one after `open ` is read as it comes.
for url in args() {
  if url.starts_with("open ") {
    let got = with let s = (client.open("GET", url.slice(5)).await?) { s.read_all().await }
    print(shown(match got { Result::Ok(value) => Result::Ok("opened " + value.to_text_lossy()), Result::Err(error) => Result::Err(error) }))
  } else {
    let got = client.get(url).await
    print(shown(match got { Result::Ok(value) => Result::Ok(value.body.to_text_lossy()), Result::Err(error) => Result::Err(error) }))
  }
}
"#;
  let (_dir, exe) = build("http_client_proxies", source);
  let proxy = format!("127.0.0.1:{}", servers.port("proxy"));
  // What it prints for `urls`, with only these of the variables that say which proxy to use.
  let ask = |env: &[(&str, &str)], urls: &[&str]| {
    let mut command = Command::new(&exe);
    for name in ["https_proxy", "http_proxy", "all_proxy", "no_proxy"] {
      command
        .env_remove(name)
        .env_remove(name.to_ascii_uppercase());
    }
    let (stdout, stderr) = run_with_stderr(
      command
        .env("SSL_CERT_FILE", servers.path("ca.pem"))
        .envs(env.iter().map(|(k, v)| (k, v.replace("PROXY", &proxy))))
        .args(urls),
    )
    .expect("runs");
    assert!(stderr.contains("ds-memory: live=0 "), "{}", stderr);
    stdout.replace(&proxy, "PROXY")
  };
  let asked = "http://asked.test/";

  // One it's given: a tunnel for https, which is used again, and the whole URL for http.
  assert_eq!(
    ask(
      &[("SET", "http://PROXY"), ("NO_PROXY", "*")],
      &[
        "https://duck.test/a",
        "https://duck.test/b",
        "open https://duck.test/c",
        "https://192.0.2.7:8443/",
        asked,
        "http://duck.test/d?e=f",
        "open http://duck.test:81/",
        "http://localhost/here",
      ]
    ),
    "1.1\n1.2\nopened 2.1\n3.1\n\
     duck.test:443 for nobody; duck.test:443 for nobody; 192.0.2.7:8443 for nobody\n\
     http://duck.test/d?e=f for nobody, host duck.test\n\
     opened http://duck.test:81/ for nobody, host duck.test:81\n\
     http://localhost/here for nobody, host localhost\n"
  );
  // A user and password, which can have any characters, and which errors don't tell.
  let user = "http://dot:p%40ss%3Aw%25rd@PROXY";
  assert_eq!(
    ask(
      &[("SET", user)],
      &["https://members.test/", "http://duck.test/", asked]
    ),
    "4.1\nhttp://duck.test/ for dot:p@ss:w%rd, host duck.test\nmembers.test:443 for dot:p@ss:w%rd\n"
  );
  assert_eq!(
    ask(
      &[("SET", "http://dot:wrong@PROXY")],
      &[
        "https://members.test/",
        "https://refused.test/",
        "https://nonsense.test/",
        "https://early.test/",
        "https://silent.test/",
        // The server's certificate is still checked, against the name asked for.
        "https://elsewhere.test/",
      ]
    ),
    "the proxy http://PROXY: it answered 407 to a tunnel to members.test:443, as it wants another user or password\n\
     the proxy http://PROXY: it answered 502 to a tunnel to refused.test:443\n\
     the proxy http://PROXY: its answer can't be read: it isn't HTTP/1.1\n\
     no secure connection to early.test:443: something came before it had started\n\
     timed out waiting for PROXY\n\
     can't trust elsewhere.test: its certificate is for another name\n"
  );
  assert_eq!(
    ask(
      &[("SET", "socks5://dot:quack@PROXY")],
      &["http://duck.test/"]
    ),
    "the proxy socks5://PROXY: only `http://` proxies can be used\n"
  );

  // The environment's.
  let through = |env: &[(&str, &str)], url: &str| {
    // Straight to it fails at once, as no `.test` name is known.
    !ask(env, &[url]).starts_with("no such host")
  };
  for (name, https, http) in [
    ("https_proxy", true, false),
    ("HTTPS_PROXY", true, false),
    ("http_proxy", false, true),
    ("HTTP_PROXY", false, true),
    ("all_proxy", true, true),
    ("ALL_PROXY", true, true),
  ] {
    assert_eq!(
      through(&[(name, "PROXY")], "https://duck.test/"),
      https,
      "{name}"
    );
    assert_eq!(
      through(&[(name, "http://PROXY")], "http://duck.test/"),
      http,
      "{name}"
    );
    assert!(!through(
      &[(name, "PROXY"), ("SET", "off")],
      "http://duck.test/"
    ));
  }
  // Lowercase comes first, and what's for one kind of URL before what's for all.
  let gone = "http://127.0.0.1:1";
  assert!(ask(
    &[
      ("http_proxy", "PROXY"),
      ("HTTP_PROXY", gone),
      ("all_proxy", gone)
    ],
    &["http://duck.test/"]
  )
  .contains("for nobody"));
  assert!(ask(
    &[("http_proxy", gone), ("HTTP_PROXY", "PROXY")],
    &["http://duck.test/"]
  )
  .contains("refused"));
  // A server's CGI program has what a request's `Proxy:` header said as `HTTP_PROXY`.
  let cgi = ("REQUEST_METHOD", "GET");
  assert!(!through(
    &[cgi, ("HTTP_PROXY", "PROXY")],
    "http://duck.test/"
  ));
  assert!(through(
    &[cgi, ("http_proxy", "PROXY")],
    "http://duck.test/"
  ));
  assert!(through(
    &[cgi, ("HTTPS_PROXY", "PROXY")],
    "https://duck.test/"
  ));

  // One on this machine is never sent to a proxy the environment says.
  let plain = servers.port("stays_plain");
  for host in ["localhost", "127.0.0.1", "LOCALHOST"] {
    assert_eq!(
      ask(
        &[("http_proxy", gone)],
        &[&format!("http://{host}:{plain}/")]
      )
      .split('.')
      .nth(1),
      Some("1\n")
    );
  }
  // Nor is one `NO_PROXY` has.
  for (listed, url, direct) in [
    ("duck.test", "http://duck.test/", true),
    ("DUCK.test", "http://duck.TEST/", true),
    ("duck.test", "http://a.duck.test/", true),
    (".duck.test", "http://a.duck.test/", true),
    ("*.duck.test", "http://a.duck.test/", true),
    ("duck.test", "http://aduck.test/", false),
    ("goose.test, duck.test", "http://duck.test/", true),
    ("goose.test duck.test", "http://duck.test/", true),
    ("duck.test:81", "http://duck.test:81/", true),
    ("duck.test:81", "http://duck.test/", false),
    ("duck.test:80", "http://duck.test/", true),
    ("*", "http://duck.test/", true),
    ("", "http://duck.test/", false),
    (",", "http://duck.test/", false),
  ] {
    let env = [("http_proxy", "PROXY"), ("NO_PROXY", listed)];
    assert_eq!(!through(&env, url), direct, "{listed:?} {url}");
  }
  // (Addresses that nothing has: straight to one takes the client's whole time, or fails.)
  for (listed, url, direct) in [
    ("192.0.2.7", "http://192.0.2.7/", true),
    ("192.0.2.0/24", "http://192.0.2.7/", true),
    ("192.0.2.4/31", "http://192.0.2.7/", false),
    ("192.0.2.7:81", "http://192.0.2.7/", false),
    ("2001:db8::/32", "http://[2001:db8:1::7]/", true),
    ("2001:db8::7", "http://[2001:0db8:0:0:0:0:0:7]/", true),
    ("[2001:db8::7]:80", "http://[2001:db8::7]/", true),
    ("2001:db8::8", "http://[2001:db8::7]/", false),
    ("0.0.0.0/0", "http://[2001:db8::7]/", false),
  ] {
    let env = [("http_proxy", "PROXY"), ("NO_PROXY", listed)];
    assert_eq!(
      !ask(&env, &[url]).contains("for nobody"),
      direct,
      "{listed:?} {url}"
    );
  }
}

/// What `HTTPS_SERVER` is driven by: Python's TLS (OpenSSL's), as a client of each version, a
/// client that never starts its handshake, and one that doesn't speak TLS at all.
const HTTPS_CLIENTS: &str = r#"
import socket, ssl, subprocess, sys, time

exe, ca = sys.argv[1], sys.argv[2]
server = subprocess.Popen([exe], stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
port = int(server.stdout.readline().strip().rsplit(":", 1)[1])

def connect():
    return socket.create_connection(("127.0.0.1", port), timeout=5)

def secure(version=None):
    context = ssl.create_default_context(cafile=ca)
    # Our authority has no key usage, which Python's own strict checks want.
    context.verify_flags &= ~ssl.VERIFY_X509_STRICT
    if version:
        context.minimum_version = context.maximum_version = version
    context.set_alpn_protocols(["http/1.1"])
    return context.wrap_socket(connect(), server_hostname="localhost")

def response(conn):
    got = b""
    while b"\r\n\r\n" not in got:
        got += conn.recv(4096)
    head, body = got.split(b"\r\n\r\n", 1)
    length = int([l for l in head.split(b"\r\n") if l.lower().startswith(b"content-length:")][0].split(b":")[1])
    while len(body) < length:
        body += conn.recv(4096)
    return head.split(b"\r\n")[0].decode() + " " + body.decode()

# Holds up no one: it never says hello.
silent = connect()
started = time.time()

plain = connect()
plain.sendall(b"GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
said = b""
try:
    while True:
        part = plain.recv(4096)
        if not part:
            break
        said += part
except OSError:
    pass
print("plain HTTP gets", "an answer" if said.startswith(b"HTTP") else "no answer")

for version in [ssl.TLSVersion.TLSv1_2, ssl.TLSVersion.TLSv1_3]:
    conn = secure(version)
    for n in [1, 2]:
        conn.sendall(b"GET /?n=%d HTTP/1.1\r\nHost: localhost\r\n\r\n" % n)
        print(conn.version(), conn.selected_alpn_protocol(), response(conn))
    conn.close()

# A big body, both ways.
conn = secure()
body = b"quack" * 100000
conn.sendall(b"POST /echo HTTP/1.1\r\nHost: localhost\r\nContent-Length: %d\r\n\r\n" % len(body) + body)
print("echoed", response(conn) == "HTTP/1.1 200 OK " + body.decode())
conn.close()

# The silent one was cut off when its time ran out, not before.
silent.settimeout(5)
print("silent cut off", silent.recv(10) == b"", time.time() - started >= 0.9)

conn = secure()
conn.sendall(b"GET /stop HTTP/1.1\r\nHost: localhost\r\n\r\n")
print(response(conn))
out, err = server.communicate(timeout=10)
print(out.strip())
sys.stderr.write(err)
"#;

/// An HTTPS server: `Server.listen_tls`, here through `net::listen_tls` and `listen_on`.
const HTTPS_SERVER: &str = r#"
use http::{ Server, Request, Timeouts, text }
use net::{ listen_tls }
use file::{ read_bytes }
use os::{ env }

f var(name: string): string = match env(name) { Option::Some(value) => value, Option::None => "" }

let listener = listen_tls("127.0.0.1:0", read_bytes(var("CERT")).await?, read_bytes(var("KEY")).await?).await?
print(listener.address())
let server = Server {}
  .timeouts(Timeouts { idle: 1000, request: 1000 })
  .get("/", f (req: Request) = text(200, "hello " + match req.query_value("n") { Option::Some(value) => value, Option::None => "" }))
  .post("/echo", f (req: Request) = text(200, req.body.to_text_lossy()))
  .get("/stop", f (req: Request) = { listener.close(); text(200, "bye") })
let _ = server.listen_on(listener).await
print("stopped")
"#;

#[test]
fn https_server() {
  let servers = Servers::start();
  let (dir, exe) = build("https_server", HTTPS_SERVER);
  let expected = |name: &str| {
    format!(
      "plain HTTP gets no answer\n\
       TLSv1.2 http/1.1 HTTP/1.1 200 OK hello 1\n\
       TLSv1.2 http/1.1 HTTP/1.1 200 OK hello 2\n\
       TLSv1.3 http/1.1 HTTP/1.1 200 OK hello 1\n\
       TLSv1.3 http/1.1 HTTP/1.1 200 OK hello 2\n\
       echoed True\n\
       silent cut off True True\n\
       HTTP/1.1 200 OK bye\n\
       stopped\n{name}"
    )
  };
  // An ECDSA key and an RSA one, each as PKCS#8 and in the older form of its own.
  let older = dir.path().join("older.key");
  for (cert, traditional) in [("ec", false), ("ec", true), ("rsa", false), ("rsa", true)] {
    let mut key = servers.path(&format!("{cert}.key"));
    if traditional {
      let status = Command::new("openssl")
        .args(["pkey", "-traditional", "-in"])
        .arg(&key)
        .arg("-out")
        .arg(&older)
        .status()
        .expect("openssl runs");
      assert!(status.success());
      key = older.clone();
    }
    let (stdout, stderr) = run_with_stderr(
      Command::new("python3")
        .arg("-c")
        .arg(HTTPS_CLIENTS)
        .arg(&exe)
        .arg(servers.path("ca.pem"))
        .env("CERT", servers.path(&format!("{cert}.pem")))
        .env("KEY", &key),
    )
    .expect("runs");
    assert!(stderr.contains("ds-memory: live=0 "), "{}", stderr);
    assert_eq!(stdout, expected(""), "{cert} with {key:?}");
  }
}

/// What `listen_tls` says of a certificate or key it can't use.
#[test]
fn https_server_refuses_bad_keys() {
  let servers = Servers::start();
  let source = r#"
use http::{ Server }
use net::{ listen_tls }
use file::{ read_bytes }
use os::{ env }

f var(name: string): string = match env(name) { Option::Some(value) => value, Option::None => "" }
f file(name: string): Task<bytes> = match read_bytes(var("DIR") + "/" + name).await {
  Result::Ok(value) => value,
  Result::Err(error) => "".to_bytes(),
}

f tried(cert: bytes, key: bytes): Task<string> = match listen_tls("127.0.0.1:0", cert, key).await {
  Result::Ok(value) => { value.close(); "listening" },
  Result::Err(error) => error.message(),
}

let ec = file("ec.pem").await
let ec_key = file("ec.key").await
print(tried(ec, ec_key).await)
print(tried(ec, file("rsa.key").await).await)
print(tried("not a certificate".to_bytes(), ec_key).await)
print(tried(ec, "not a key".to_bytes()).await)
print(tried(ec, file("locked.key").await).await)
print(tried(ec_key, ec).await)
print(match listen_tls("nowhere", ec, ec_key).await {
  Result::Ok(value) => "listening",
  Result::Err(error) => error.message(),
})
// The server's own way, which gives the same errors.
print(match (Server {}).listen_tls("127.0.0.1:0", ec, file("rsa.key").await).await {
  Result::Ok(value) => "served",
  Result::Err(error) => error.message(),
})
"#;
  let (_dir, exe) = build("https_server_refuses_bad_keys", source);
  let status = Command::new("openssl")
    .args(["pkey", "-aes256", "-passout", "pass:quack", "-in"])
    .arg(servers.path("ec.key"))
    .arg("-out")
    .arg(servers.path("locked.key"))
    .status()
    .expect("openssl runs");
  assert!(status.success());
  let (stdout, stderr) =
    run_with_stderr(Command::new(&exe).env("DIR", servers.path(""))).expect("runs");
  assert!(stderr.contains("ds-memory: live=0 "), "{}", stderr);
  let on = "can't serve TLS on 127.0.0.1:0: ";
  assert_eq!(
    stdout,
    format!(
      "listening\n\
       {on}the private key isn't the one for the certificate\n\
       {on}the certificate can't be read: give it as PEM, its own first\n\
       {on}the private key can't be read: give it as PEM (PKCS#8, or SEC 1 or PKCS#1)\n\
       {on}the private key is encrypted: give it decrypted (`openssl pkey -in key.pem`)\n\
       {on}the certificate can't be read: give it as PEM, its own first\n\
       not an address: nowhere\n\
       {on}the private key isn't the one for the certificate\n"
    )
  );
}

/// Two threads that serve HTTPS, and four that ask them, all at once: what Mbed TLS keeps for the whole
/// program (its keys, its random numbers, the certificates it trusts) is shared by them. Watched by
/// ThreadSanitizer, where there is one.
#[test]
fn https_on_threads() {
  let source = r#"
use thread::{ thread }
use task::{ channel, cancel }
use http::{ Client, Server, Request, text }
use net::{ connect_tls, listen_tls }
use file::{ read_bytes }
use os::{ env }

f var(name: string): string = match env(name) { Option::Some(value) => value, Option::None => "" }
f asked(address: string, n: number): Task<string> = match (Client {}).get("https://localhost:" + address.split(":")[1] + "/?n=${n}").await {
  Result::Ok(value) => "${value.status} " + value.body.to_text_lossy(),
  Result::Err(error) => error.message(),
}

let cert = read_bytes(var("CERT")).await?
let key = read_bytes(var("KEY")).await?
let ready: Channel<string> = channel()
let site = Server {}.get("/", f(req: Request) = text(200, "hello " + match req.query_value("n") { Option::Some(value) => value, Option::None => "" }))
let servers = for i in 0..2 |[]| |all| all.push(thread(f(stop): Task<Result<number, Error>> = {
  let listener = listen_tls("127.0.0.1:0", cert, key).await?
  ready.send(listener.address())
  site.listen_on(listener).await?
  0
}))
let first = match ready.recv().await { Option::Some(value) => value, Option::None => "" }
let second = match ready.recv().await { Option::Some(value) => value, Option::None => "" }
let clients = for i in 0..4 |[]| |all| all.push(thread(f(stop) {
  let here = asked(first, i)
  let there = asked(second, i + 10)
  here.await + ", " + there.await + ", " + asked(first, i + 20).await
}))
for c in clients { print(c.await) }
for s in servers { print(cancel(s).await) }
// One server on several threads, and a connection that goes on after its listener is closed: it uses the
// certificate for as long as it's there.
let listener = listen_tls("127.0.0.1:0", cert, key).await?
let serving = site.threads(3).listen_on(listener)
let at = listener.address()
let asks = for i in 0..6 |[]| |all| all.push(asked(at, i))
for a in asks { print(a.await) }
let conn = connect_tls("localhost:" + at.split(":")[1]).await?
f once(): Task<Result<string, Error>> = {
  conn.write_text("GET /?n=9 HTTP/1.1\r\nhost: here\r\n\r\n").await?
  while true |0| |n| {
    match conn.read_line().await? { Option::Some(value) => if value == "" { break n } else { n + 1 }, Option::None => break n }
  }
  conn.read_exact(7).await?.to_text_lossy()
}
print(once().await?)
listener.close()
print(match serving.await { Result::Ok(value) => "ended", Result::Err(error) => error.message() })
print(once().await?)
conn.close()
"#;
  let servers = Servers::start();
  let program = Program {
    name: "https_on_threads".to_string(),
    source: source.to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
    modules: Vec::new(),
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let clang = Command::new("clang-22").arg("--version").output();
  let watched = clang.is_ok_and(|o| o.status.success());
  let compiler = Compiler::new().with_thread_sanitizer(watched);
  let exe = build_llvm(compiler, &program, dir.path()).expect("builds");
  let (stdout, _) = run_with_stderr(
    Command::new(&exe)
      .env("SSL_CERT_FILE", servers.path("ca.pem"))
      .env("CERT", servers.path("ec.pem"))
      .env("KEY", servers.path("ec.key")),
  )
  .expect("runs");
  let mut expected = String::new();
  for i in 0..4 {
    expected += &format!(
      "200 hello {i}, 200 hello {}, 200 hello {}\n",
      i + 10,
      i + 20
    );
  }
  expected += "true\ntrue\n";
  for i in 0..6 {
    expected += &format!("200 hello {i}\n");
  }
  expected += "hello 9\nthe socket is closed\nhello 9\n";
  assert_eq!(stdout, expected);
}
