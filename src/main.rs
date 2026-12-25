/// Checking a program makes and frees millions of small things, which took a quarter of the time with
/// the C library's (`docs/design/checking-speed.md`). It's only for `ds` itself: what it compiles doesn't have it.
#[global_allocator]
static ALLOCATOR: mimalloc::MiMalloc = mimalloc::MiMalloc;

fn main() -> cli::CliResult<()> {
  cli::run()
}
