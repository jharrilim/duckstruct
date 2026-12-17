//! TLS connections, and `http`'s client, from native programs, against servers on this
//! machine (tests/tls/server.py, with Python's and OpenSSL's TLS).

use super::*;
use std::collections::HashMap;
use std::io::{BufRead, BufReader};
use std::process::{Child, Stdio};

/// The servers, stopped when dropped, and the folder their certificates are in.
struct Servers {
  process: Child,
  ports: HashMap<String, String>,
  dir: tempfile::TempDir,
}

impl Servers {
  fn start() -> Self {
    let dir = tempfile::tempdir().expect("temp dir");
    let mut process = Command::new("python3")
      .arg("-Wignore")
      .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/tls/server.py"))
      .current_dir(dir.path())
      .stdout(Stdio::piped())
      .spawn()
      .expect("python3 runs");
    let mut ports = HashMap::new();
    for line in BufReader::new(process.stdout.take().unwrap()).lines() {
      let line = line.expect("reads a line");
      let (name, port) = line.split_once(' ').expect("a name and a port");
      if name == "ready" {
        break;
      }
      ports.insert(name.to_string(), port.to_string());
    }
    Servers {
      process,
      ports,
      dir,
    }
  }

  fn port(&self, name: &str) -> &str {
    &self.ports[name]
  }
}

impl Drop for Servers {
  fn drop(&mut self) {
    let _ = self.process.kill();
    let _ = self.process.wait();
  }
}

/// Compiles `source` as a native program, in a folder of its own.
fn build(name: &str, source: &str) -> (tempfile::TempDir, std::path::PathBuf) {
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
  Result::Ok { value } => match value {
    Option::Some { value } => lines(conn, so_far + " [" + value + "]").await,
    Option::None => so_far + " end",
  },
  Result::Err { error } => so_far + " " + error.message(),
}

f talk(address: string): Task<string> = match __connect_tls_within(address, 3000).await {
  Result::Ok { value } => {
    let _ = value.write_text("hello\n").await
    let said = lines(value, "").await
    value.close()
    said
  },
  Result::Err { error } => " " + error.message(),
}

let addresses = match env("ADDRESSES") { Option::Some { value } => value.split(","), Option::None => [] }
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
      .env("SSL_CERT_FILE", servers.dir.path().join(trusted))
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

let port = match env("PORT") { Option::Some { value } => value, Option::None => "" }

f once(): Task<Result<number, NetError>> = {
  let conn = connect_tls("localhost:" + port).await?
  conn.write_text("hello\n").await?
  let said = conn.read_to_end().await?
  conn.close()
  said.length()
}

print(for i in 0..600 |0| |n| match once().await {
  Result::Ok { value } => n + 1,
  Result::Err { error } => n,
})
"#;
  let (_dir, exe) = build("tls_frees_its_connections", source);
  // Python's own memory is in the figure too, about 10 MB.
  let script = "import resource, subprocess, sys
print(subprocess.run(sys.argv[1:], check=True, capture_output=True, text=True).stdout.strip())
print(resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss)";
  let (stdout, _) = run_with_stderr(
    Command::new("python3")
      .args(["-c", script])
      .arg(&exe)
      .env("SSL_CERT_FILE", servers.dir.path().join("ca.pem"))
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
  Result::Ok { value } => { value.close(); "connected" },
  Result::Err { error } => error.message(),
}

print(why("nowhere").await)
let gone = listen("127.0.0.1:0").await?
let address = gone.address()
gone.close()
print(why(address).await == "connection refused by " + address)
for name in ["SILENT", "EXPIRED", "FINE"] {
  let port = match env(name) { Option::Some { value } => value, Option::None => "" }
  print(match within(1500, why("localhost:" + port)).await {
    Result::Ok { value } => value,
    Result::Err { error } => error.message(),
  })
}
"#;
  let (_dir, exe) = build("connect_tls_gives_up", source);
  let (stdout, stderr) = run_with_stderr(
    Command::new(&exe)
      .env("SSL_CERT_FILE", servers.dir.path().join("ca.pem"))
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

f port(name: string): string = match env(name) { Option::Some { value } => "localhost:" + value, Option::None => "" }

f download(): Task<Result<string, NetError>> = {
  let conn = connect_tls(port("BIG")).await?
  conn.write_text("go\n").await?
  let first = conn.read_line().await?
  let exact = conn.read_exact(100000).await?
  let rest = conn.read_to_end().await?
  conn.close()
  let wrong = for b in exact.to_array() |0| |n, i| if b == i % 251 { n } else { n + 1 }
  let wrong_after = for b in rest.to_array() |0| |n, i| if b == (i + 100000) % 251 { n } else { n + 1 }
  let name = match first { Option::Some { value } => value, Option::None => "nothing" }
  "${name} ${exact.length() + rest.length()} bytes, ${wrong + wrong_after} wrong"
}

f upload(text: string): Task<Result<string, NetError>> = {
  let conn = connect_tls(port("UPLOAD")).await?
  conn.write_text("${text.length()}\n").await?
  conn.write_text(text).await?
  let said = conn.read_line().await?
  conn.close()
  match said { Option::Some { value } => value, Option::None => "nothing" }
}

let tasks = [download(), upload("0123456789".repeat(200000)), download(), upload("")]
for t in tasks |0| |n, i| {
  match t.await {
    Result::Ok { value } => print(value),
    Result::Err { error } => print(error.message()),
  }
  n + 1
}
"#;
  let (_dir, exe) = build("tls_carries_a_lot", source);
  let (stdout, stderr) = run_with_stderr(
    Command::new(&exe)
      .env("SSL_CERT_FILE", servers.dir.path().join("ca.pem"))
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
  Result::Ok { value } => value.status + " " + value.body.to_text_lossy(),
  Result::Err { error } => "error: " + error.message(),
}

f get(url: string): Task<string> = shown((Client { timeout: 3000 }).get(url).await)

let urls = match env("URLS") { Option::Some { value } => value.split(","), Option::None => [] }
let gets = for url in urls { get(url) }
for got in gets |0| |n, i| {
  print(got.await)
  n + 1
}

// The last is a server that answers with what it was sent.
let client = Client { base: urls[urls.length() - 1] }
let res = client.post("/ducks?all", Duck::to_json(Duck { name: "x".repeat(100000), quacks: 3 })).await?
let sent = match res.header("x-asked") { Option::Some { value } => value, Option::None => "" }
let host = match res.header("x-host") { Option::Some { value } => value, Option::None => "" }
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
      .env("SSL_CERT_FILE", servers.dir.path().join("ca.pem"))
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
  Result::Ok { value } => value.body.to_text_lossy(),
  Result::Err { error } => error.message(),
}

// Requests one after another, each `pause` milliseconds after the last.
f several(url: string, methods: [string], pause: number = 0): Task<string> =
  for method in methods |url| |acc, i| {
    if pause > 0 { sleep(pause).await }
    acc + " | " + shown(client.request(method, url).await)
  }

f url(name: string): string = match env(name) { Option::Some { value } => value, Option::None => "" }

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
  command.env("SSL_CERT_FILE", servers.dir.path().join("ca.pem"));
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
