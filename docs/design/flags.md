# Flags: reading a program's arguments

Status: built, on both backends (issue #57). Pure Duckstruct: no leaves, no C.

## Goal

`os::args()` gives a program its arguments as strings. Almost every command-line program then
does the same work with them: `-v` and `--verbose`, `--out file.txt` and `--out=file.txt`,
`-vx` for two switches, a number that has to be a number, `--` to end the flags, a `--help`
that lists them, and commands (`tool clone url`). Written by hand each time, it's long, and
each program gets the corners a little differently.

```duckstruct nocheck
use flags::{ Flags, FlagError }
use os::{ args, eprint, exit }

let cli = Flags::new("fetch", "Downloads a page.")
  .switch("verbose", "v", "say more")
  .option("out", "o", "page.html", "where to save it")
  .number("retries", "r", 3, "how many times to try")
  .positional("url", "the page")

match cli.parse(args()) {
  Result::Ok(value) => ...value.on("verbose")...value.number("retries")...value.rest()...,
  Result::Err(FlagError::Help { text }) => print(text),
  Result::Err(error) => { eprint(error.message()); exit(2) },
}
```

## What you'd write

| | What it does |
|---|---|
| `Flags::new(name, about)` | a program's flags, with none yet |
| `.switch`, `.option`, `.optional`, `.number`, `.many` | a flag: on or off (and how many times), text, text that may be left out, a number, text given any number of times |
| `.positional(name, help)` | allows arguments that aren't flags, and names them in the help |
| `.command(name, flags)` | a command, with its own flags |
| `.parse(args)` | `Result<Parsed, FlagError>` |
| `.help()` | the text `--help` shows |
| `p.on`, `p.count`, `p.get`, `p.number`, `p.all`, `p.rest`, `p.after_dashes`, `p.command` | what was given |
| `p.as_json()` then `T::from_json` | every flag at once, as a struct of the program's own |

## Decisions

### 1. A builder, not a struct the library reads

Rust's `clap` reads a struct's fields. Duckstruct has no attributes to put the short name and
help on, and no reflection over a struct's fields to read them with. A builder says
everything about a flag in one call, and needs neither.

Typed results come back another way: `as_json()` gives a `Json` object with every flag by
name, and the program's own struct decodes it (`Options::from_json(p.as_json())`). A flag the
struct doesn't have is ignored; a field with no flag is a decode error, found the first time
the program runs.

The constructor is `Flags::new`. It was first `Flags::of`, as `new` was still a keyword,
kept only to report the old `new P { ... }`; it's an ordinary name now, and that old form is
recognised by the parser from the name instead.

### 2. Four kinds of flag

A switch, text, a number, and text given many times cover what programs ask for. A number is
checked by `to_number`, so `--retries x` is `FlagError::NotANumber` from `parse`, not a
failure later on. Every flag except `many` has a value whether it was given or not: a switch
is off, and an option or number has its default. So the getters return a plain value, not an
`Option`.

A program that needs to know whether a flag was given at all uses a default it can't mean
(`""`), or `count` for a switch.

**A fifth came later: `optional`,** a text that may be left out (`--color`, `--color=always`). Its
value has to be joined on, as in GNU's `getopt`, since `--color main` can't say whether `main` is
one. What it means alone is said where it's declared, so `get` still returns a plain text.

`rest` has what came after a `--` with what came before, as most programs want. For one where `--`
itself says something (`git checkout -- file`), `after_dashes` returns the arguments after it, or
`None` when there was none: `main --` and `main` differ.

### 3. Mistakes in the declarations stop the program; mistakes in the arguments are errors

Declaring `-v` twice, a name that starts with `-` or holds `=`, a short name of two letters,
or asking `p.get` for a flag declared as a number are mistakes in the program, which no
argument can fix. They `__stop` the program with a message that names the flag, the first
time it runs. What the user types is returned as a `FlagError`, for the program to report as
it likes.

### 4. Help is an error

`-h` and `--help` stop reading and return `FlagError::Help { text }`. The program prints it
and exits, usually with 0, as the other errors are printed and exit with 2. Making it an
error keeps `Parsed` free of a "help was asked for" state every program would have to check.
A program that declares its own `-h` (for `--human`, say) gets its flag; `--help` still
shows the help.

### 5. Commands parse the rest

The first argument that isn't a flag, when the program has commands, names one. Everything
after it is parsed by the command's own `Flags`, so `tool -v clone --depth 1 url` reads `-v`
as the tool's and `--depth` as `clone`'s. A program with commands that's given none gets
`FlagError::NoCommand`. `Command` is a plain struct, `{ name, flags }`, so a program matches on
`name`.

### 6. The usual corners

- `--name=value` and `--name value`; `-mvalue` and `-m value`.
- `-vx` is two switches; `-vmbig` is `-v -m big`.
- A flag's value is the next argument, whatever it starts with: `--retries -1` works.
- `--` ends the flags. A lone `-` is an argument (it often means standard input).
- Flags and other arguments can be mixed: `a -v b` leaves `a` and `b`.

Not done: `--no-verbose` to turn a switch off, values from the environment, and flags shared
by every command. Each can be added without changing what's here.

## Found along the way

`parse([])` on LLVM failed with "this position expects a boolean, but number was produced".
An empty literal array has no element kind, and the call was specialised on that unknown kind
instead of the `[string]` the parameter declares. The lowering now gives such an argument the
parameter's array kind before choosing a version (`settle_empty_arrays` in
`crates/codegen/src/llvm/mir/lower.rs`); `tests/programs/empty_array_argument.ds` covers it.
