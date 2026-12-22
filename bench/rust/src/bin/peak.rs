//! Not a benchmark: runs the program it's given, and prints the most memory it held to stderr.

extern "C" {
  fn getrusage(who: i32, usage: *mut [i64; 32]) -> i32;
}

const CHILDREN: i32 = -1;

fn main() {
  let mut args = std::env::args().skip(1);
  let status = std::process::Command::new(args.next().unwrap())
    .args(args)
    .status()
    .unwrap();
  // `struct rusage` is two times, each two words, then `ru_maxrss` (64-bit Linux and macOS).
  let mut usage = [0; 32];
  assert_eq!(unsafe { getrusage(CHILDREN, &mut usage) }, 0);
  eprintln!("{}", usage[4]);
  std::process::exit(status.code().unwrap_or(1));
}
