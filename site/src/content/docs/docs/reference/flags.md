---
title: flags
description: A program's flags - switches, options, numbers, what's left and commands - read from its arguments, with the help that says what they are.
tableOfContents:
  maxHeadingLevel: 4
---

A program's flags, read from its arguments: switches (`-v`), options with a value
(`--model big`), numbers, flags given any number of times, what's left after them, and
commands with flags of their own. The same declaration writes the program's help.

```duckstruct nocheck
use flags::{ Flags, FlagError }
```

**Backends:** both. It reads the arguments it's given, so on a native build that's
`os::args()`.

A program declares its flags with [`Flags::new`](#flagsnew) and its methods, then
[`parse`](#flagsparse)s its arguments into a [`Parsed`](#parsed), whose methods read each
flag's value. What's wrong with the arguments is a [`FlagError`](#flagerror), and so is a
request for the help, `-h` or `--help`.

```duckstruct
use flags::{ Flags, FlagError }

let cli = Flags::new("grab", "Fetches pages.")
  .switch("verbose", "v", "Say more")
  .option("model", "m", "small", "Which model")
  .number("retries", "r", 3, "How many tries")
  .positional("urls", "Pages to fetch")

// A native program passes `os::args()`.
match cli.parse(["-v", "--retries", "5", "https://example.com"]) {
  Result::Ok(value) => {
    print(value.on("verbose"))         // true
    print(value.get("model"))          // small
    print(value.number("retries"))     // 5
    print(value.rest())                // ["https://example.com"]
  },
  Result::Err(error) => print(error.message()),
}
```

## Index

### Types

| Name | Description |
| --- | --- |
| [`Command`](#command) | A command given, and what its own flags said. |
| [`FlagError`](#flagerror) | Says why the arguments couldn't be read, or that they asked for the help. |
| [`Flags`](#flags) | What a program takes: its flags, what's left after them, and its commands. |
| [`Parsed`](#parsed) | What the arguments said: each flag's value, or its default, and what was left. |

## Types

### `Command`

```duckstruct nocheck
pub struct Command { name: string, flags: Parsed }
```

A command given, and what its own flags said. [`Parsed.command`](#parsedcommand) returns one.

### `FlagError`

```duckstruct nocheck
pub enum FlagError {
  Help { text: string },                       // -h or --help: the help
  Unknown { flag: string },                    // a flag that isn't one of the program's
  Missing { flag: string },                    // a flag that takes a value, with none after it
  NotANumber { flag: string, value: string },  // a number flag's value that isn't a number
  NoValue { flag: string },                    // a switch given a value: --verbose=yes
  Unexpected { arg: string },                  // an argument where none is taken, or not a command
  NoCommand {},                                // no command, where the program has commands
}
```

Says why the arguments couldn't be read, or that they asked for the help. It implements
`Error`: `message()` says what was wrong (``unknown flag `--nope` ``), and for `Help` it's the
help itself. A program usually prints the help and ends with 0 for `Help`, and prints the
message and ends with 2 for the others:

```duckstruct nocheck
match cli.parse(args()) {
  Result::Ok(value) => run(value),
  Result::Err(error) => match error {
    FlagError::Help { text } => print(text),
    _ => { eprint(error.message()); exit(2) },
  },
}
```

### `Flags`

```duckstruct nocheck
pub opaque struct Flags
```

What a program takes: its flags, what's left after them, and its commands. Made with
[`Flags::new`](#flagsnew), then a method for each flag, each returning the `Flags` with it
added.

A flag has a long name, given with `--` (`--verbose`), and a short one of one character, given
with `-` (`-v`), or `""` for none. **Stops the program** when a name or short name is declared
twice, when a name starts with `-` or has `=`, or when a short name isn't one character: these
are mistakes in the program, not in what it was given.

#### `Flags.command`

```duckstruct nocheck
f command(self, name: string, flags: Flags): Flags
```

Adds a command, with its own flags. The first argument that isn't a flag names the command, and
the arguments after it are its own, read by `flags`; the flags before it are the program's.
Once a program has commands, one must be given ([`FlagError::NoCommand`](#flagerror)).

Name the command's `Flags` as it's typed (`Flags::new("git clone", ...)`), as it's how its help
starts.

```duckstruct
use flags::{ Flags }

let git = Flags::new("git", "A version control system.")
  .switch("quiet", "q", "Say less")
  .command("clone", Flags::new("git clone", "Copies a repository.").positional("url", "Where from"))

match git.parse(["-q", "clone", "https://example.com/x"]) {
  Result::Ok(value) => match value.command() {
    Option::Some(command) => print(command.name + " " + command.flags.rest()[0]),   // clone https://example.com/x
    Option::None => print("none"),
  },
  Result::Err(error) => print(error.message()),
}
```

#### `Flags.help`

```duckstruct nocheck
f help(self): string
```

Returns the help: what the program does, how it's called, and its arguments, flags and
commands. [`FlagError::Help`](#flagerror) carries the same text.

```duckstruct
use flags::{ Flags }

print(Flags::new("tool", "Does a thing.").switch("all", "a", "Everything").help())
// tool - Does a thing.
//
// Usage: tool [flags]
//
// Flags:
//   -a, --all   Everything
//   -h, --help  Show this help
```

#### `Flags.many`

```duckstruct nocheck
f many(self, name: string, short: string, help: string): Flags
```

Adds a flag with a text that can be given any number of times. [`Parsed.all`](#parsedall)
returns every value given, in order, or `[]` if none was.

#### `Flags::new`

```duckstruct nocheck
f new(name: string, about: string): Flags
```

Returns a program's flags, with none yet. `name` and `about` start its help. `-h` and `--help`
are there without being declared, unless a flag of the program's has the name.

#### `Flags.number`

```duckstruct nocheck
f number(self, name: string, short: string, default: number, help: string): Flags
```

Adds a flag with a number, `default` unless it's given. Given more than once, the last one
counts. A value that isn't a number is [`FlagError::NotANumber`](#flagerror); the number is
read as `string.to_number` reads one.

#### `Flags.option`

```duckstruct nocheck
f option(self, name: string, short: string, default: string, help: string): Flags
```

Adds a flag with a text, `default` unless it's given. Given more than once, the last one
counts.

#### `Flags.optional`

```duckstruct nocheck
f optional(self, name: string, short: string, default: string, alone: string, help: string): Flags
```

Adds a flag with a text that may be left out: `default` unless the flag is given, and `alone` when
it's given without a text.

A text for it is joined on, as `--color=always` or `-calways`. After `--color` alone, the next
argument is its own, not the flag's value. [`Parsed.get`](#parsedget) returns the text.

```duckstruct
use flags::{ Flags }

let cli = Flags::new("log", "").optional("color", "c", "auto", "always", "when to use colors").positional("paths", "")
print(cli.parse([])?.get("color"))                   // auto
print(cli.parse(["--color", "src"])?.get("color"))   // always
print(cli.parse(["--color=never"])?.get("color"))    // never
```

#### `Flags.parse`

```duckstruct nocheck
f parse(self, args: [string]): Result<Parsed, FlagError>
```

Reads `args` by these flags, and returns what they said. See [Arguments](#arguments) for
what's read how.

**Errors:** a [`FlagError`](#flagerror) for a flag that isn't one, one without its value, a
number that isn't one, a switch given a value, an argument where none is taken, or no command
where one is needed. `FlagError::Help` when `-h` or `--help` is given, wherever.

#### `Flags.positional`

```duckstruct nocheck
f positional(self, name: string, help: string): Flags
```

Says the program takes arguments after its flags, named `name` in its help.
[`Parsed.rest`](#parsedrest) returns them. Without it, an argument that isn't a flag is
[`FlagError::Unexpected`](#flagerror).

#### `Flags.switch`

```duckstruct nocheck
f switch(self, name: string, short: string, help: string): Flags
```

Adds a flag that's on or off: off unless it's given. Given more than once, it counts
([`Parsed.count`](#parsedcount)), as `-vv` for more detail.

### `Parsed`

```duckstruct nocheck
pub opaque struct Parsed
```

What the arguments said: each flag's value, or its default, and what was left.
[`Flags.parse`](#flagsparse) returns one. Its methods read a flag by its long name.

**Stops the program** when the name isn't a flag of that kind: `get` of a switch, say, or of a
name that was never declared.

#### `Parsed.after_dashes`

```duckstruct nocheck
f after_dashes(self): Option<[string]>
```

Returns those of [`rest`](#parsedrest) that came after a `--`, or `None` when there was no `--`.

It's for a program where `--` says more than that the flags have ended. `git checkout main` changes
branch, and `git checkout -- main` brings back a file:

```duckstruct
use flags::{ Flags }

let cli = Flags::new("checkout", "").positional("what", "a branch, then files after `--`")
let given = cli.parse(["main", "--", "a.txt", "b.txt"])?
print(given.rest())             // ["main", "a.txt", "b.txt"]
print(given.after_dashes())     // Option::Some(["a.txt", "b.txt"])
print(cli.parse(["main"])?.after_dashes())   // Option::None
```

#### `Parsed.all`

```duckstruct nocheck
f all(self, name: string): [string]
```

Returns each value the [`many`](#flagsmany) flag `name` was given, in order.

#### `Parsed.as_json`

```duckstruct nocheck
f as_json(self): Json
```

Returns the flags as a JSON object, with a field for each flag in the order they were declared,
and one for what's left (named as [`positional`](#flagspositional) named it). A switch is a
boolean, an option a string, a number a number, and a `many` flag an array of strings.

So `Type::from_json` reads the flags into a struct of your own, whose fields are named as the
flags are:

```duckstruct
use flags::{ Flags }

struct Options { verbose: boolean, retries: number, files: [string] }

let cli = Flags::new("tool", "")
  .switch("verbose", "v", "Say more")
  .number("retries", "r", 3, "How many tries")
  .positional("files", "What to read")

match cli.parse(["-v", "a.txt"]) {
  Result::Ok(value) => print(Options::from_json(value.as_json())),
  // Result::Ok(Options { verbose: true, retries: 3, files: ["a.txt"] })
  Result::Err(error) => print(error.message()),
}
```

A command's flags are in the [`Command`](#command)'s `flags`, with their own `as_json`.

#### `Parsed.command`

```duckstruct nocheck
f command(self): Option<Command>
```

Returns the command given, if the program has [commands](#flagscommand), with what its own
flags said.

#### `Parsed.count`

```duckstruct nocheck
f count(self, name: string): number
```

Returns how many times the [switch](#flagsswitch) `name` was given: 2 for `-vv`.

#### `Parsed.get`

```duckstruct nocheck
f get(self, name: string): string
```

Returns the [option](#flagsoption) `name`'s value: the last one given, or its default. It's for an
[`optional`](#flagsoptional) flag too.

#### `Parsed.number`

```duckstruct nocheck
f number(self, name: string): number
```

Returns the [number](#flagsnumber) flag `name`'s value: the last one given, or its default.

#### `Parsed.on`

```duckstruct nocheck
f on(self, name: string): boolean
```

Returns whether the [switch](#flagsswitch) `name` was given.

#### `Parsed.rest`

```duckstruct nocheck
f rest(self): [string]
```

Returns the arguments left after the flags, in order, those after a `--` too. See
[`positional`](#flagspositional), and [`after_dashes`](#parsedafter_dashes) for only the last ones.

## Notes

### Arguments

[`Flags.parse`](#flagsparse) reads each argument in turn:

| Argument | Read as |
| --- | --- |
| `--name` | The switch `name`; the flag `name`, with the next argument as its value; or the [`optional`](#flagsoptional) flag `name`, without one |
| `--name=value` | The flag `name`, with `value` (which can be empty) |
| `-v` | The switch with the short name `v`; or that flag, with the next argument as its value |
| `-vn` | The switches `v` and `n`. A flag with a value among them takes the rest as its value: `-vmbig` is `-v -m big` |
| `-mbig` | The flag `-m` with the value `big` |
| `--` | The end of the flags: every argument after it is left over (see [`after_dashes`](#parsedafter_dashes)) |
| `-`, and anything else | Left over ([`positional`](#flagspositional)), or a command |

- A flag's value is the next argument, whatever it is, so `--retries -1` and `-m -x` work.
- Flags and what's left can be mixed: `a -v b` leaves `a` and `b`.
- `-h` and `--help` are [`FlagError::Help`](#flagerror) wherever they are, unless the program
  has its own flag by that name.

## See also

- [`os`](../os/#args) for `args()`, `exit` and `eprint`.
- [`json`](../json/#typefrom_json) for `Type::from_json`.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/flags.md).
