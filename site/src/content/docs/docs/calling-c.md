---
title: Calling C
description: Declaring C functions in an extern block, the types that cross into C and back, and what stops a program at the boundary.
---

A native program can call functions from the C library. Declare them in an `extern "c"`
block at the top of a file, then call them like any other function:

```duckstruct
extern "c" {
  f strlen(s: string): u64
  f getenv(name: string): Option<string>
}

print(strlen("duckstruct")) // 10
print(getenv("HOME"))       // Option::Some { value: "/home/duck" }
```

C functions need a native build. Compiling a program that has an `extern` block to
JavaScript is the error `ffi::native_only`, because a browser can't call C. That includes a
program that uses a module of its own with one.

## Declaring a function

Each function in the block is written as a Duckstruct function with no body. Every parameter
has a type, and the result's type comes after `:`; a function without one gives nothing
back. The function's name is the C symbol it calls. To call it by another name, write the
symbol after `=`:

```duckstruct
extern "c" {
  // C's `abs`, called `c_abs` here.
  f c_abs(n: i32): i32 = "abs"
  f srand(seed: u32)
}

print(c_abs(-42)) // 42
```

The only calling convention is `"c"`. Functions that take a variable number of arguments,
such as `printf`, can't be declared.

A C function belongs to the module that declares it. It can't be `pub`, so another module
reaches it only through a function of its module that calls it. That module is where the
care goes: its own functions can check what goes in, and decide what a C function's results
mean, before anything else sees them.

```duckstruct
extern "c" {
  f strlen(s: string): u64
}

// How many bytes `s` takes in UTF-8.
pub f byte_size(s: string): u64 = strlen(s)
```

A file can't declare the same C function twice, or define a function with the same name as
one it declares.

## Types at the boundary

| Duckstruct | C | Direction |
|---|---|---|
| `i8`, `i16`, `i32`, `i64` | `int8_t` to `int64_t` | both |
| `u8`, `u16`, `u32`, `u64` | `uint8_t` to `uint64_t` (`u64` for `size_t`) | both |
| `f32`, `f64` | `float`, `double` | both |
| `boolean` | `bool` | both |
| `string` | `const char *`, borrowed for the call | in |
| `string` | `const char *`, copied | back |
| `Option<string>` | `const char *` that may be NULL | back |
| `bytes` | `const uint8_t *` to the bytes, borrowed for the call | in |
| `[i32]` (any number type) | `const int32_t *` to the elements, borrowed for the call | in |

A `number` has no width in C, so it can't cross: write the C type's width. Neither can `f16`
or `bf16`. A literal argument takes the parameter's type, as it would in any call.

Arguments are only read. A string's characters already end with a NUL, so C gets them
without a copy. An array or `bytes` gives C a pointer to its first element, and not its
length: pass that as another argument. Nothing C is given may be kept after the call
returns.

A `string` that C gives back is copied, so C keeps what it gave. Copying it stops the
program when:

- it's NULL. Declare the result `Option<string>` when the function can give NULL, and NULL
  is `Option::None`.
- it isn't UTF-8, as every Duckstruct string is.

```duckstruct
extern "c" {
  f getenv(name: string): Option<string>
}

let editor = match getenv("EDITOR") {
  Option::Some { value } => value,
  Option::None => "vi",
}
print(editor)
```

## While C runs

A call into C runs on the thread that called it. Until it returns, the other tasks on that
thread wait.
