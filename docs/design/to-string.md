# How a program's own types are written

Status: built, on both backends.

## Goal

`print(price)` gives `Money { cents: 1250 }`, and `"${price}"` was an error. A number type has to print as a number: the `Decimal`, `Complex`
and big integers that [issue 64](https://github.com/jharrilim/duckstruct/issues/64) asks for need this as they need [operators](operators.md).

## Using it

```duckstruct nocheck
struct Money { cents: i64 }
impl ToString for Money { f to_string(self) = "${self.cents / 100}.${self.cents % 100}" }

let price = Money { cents: 1250 }
print(price)               // 12.50
print("it's ${price}")     // it's 12.50
print([price])             // [12.50]
```

## Decisions

1. **A trait of the prelude's,** `ToString`, with one method, `to_string(self): string`. A type with a `to_string` that isn't from it prints as it did.
   `Url` and `MediaType` had such a method, and now have it from the trait.
2. **One way to write a value, wherever it is.** `print`, `"${x}"`, a failed `assert`, and the values in an array, a map, a tuple or another struct. Rust and Python have two, for people and
   for programmers. That's twice the work for each type, and a list of prices would print as what it's made of. The price is that a failed `assert` can show two values that aren't equal with the same text, if
   `to_string` leaves out what differs.
3. **What's in it isn't quoted.** `[12.50]`, though a string in an array is `["12.50"]`: it isn't a string.
4. **Only structs and enums.** Numbers, strings and booleans implement it in the prelude, so that `f shown<T: ToString>(x: T)` takes them and `x.to_string()` works. Arrays and the other
   built-in types don't, as they don't go in a string.
5. **JSON doesn't use it.** `encode` writes what a type holds, which `decode` reads back.
6. **`+` doesn't use it.** `"a" + price` stays an error: `+` is for the types that have it.

## How it works

The checker leaves the value in the string or the call of `print` as it is, and code generators call the method its type has. So a value that may be of several types
needs nothing more, and neither does one that's inside another. Nothing's there to check such a call, so the method is checked when its impl is: for any value of the type, it has to give a
string.

- **LLVM** has a function for each kind of value that writes it (`mir/lower/text.rs`). That of a type with a `to_string` calls it.
- **JavaScript** has one in `values.js`, which asks the trait runtime whether the value's type has one. Only programs with such a type have that.

A string with such a value in it isn't taken to be pure, as its `to_string` may do something.

## Later

- **How many digits,** or how wide: `"${x}"` has no way to say so.
