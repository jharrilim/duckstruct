# Operators on a program's own types

Status: built, on both backends.

## Goal

A program can define a `Complex`, a `Money` or a `BigInt`, but until now not add two with `+`. It wrote `a.mul(b).add(c)`,
which reads in the order it happens and not as the formula it's from. The number types that
[issue 64](https://github.com/jharrilim/duckstruct/issues/64) asks for (`Complex`, `Decimal`, `Rational`, big integers) are much less use
without.

## Using it

```duckstruct nocheck
struct Money { cents: i64 }

impl Add for Money { f add(self, other: Money) = Money { cents: self.cents + other.cents } }
impl Mul for Money { f mul(self, by: i64) = Money { cents: self.cents * by } }
impl Compare for Money { f compare(self, other: Money) = if self.cents < other.cents { -1 } else if self.cents > other.cents { 1 } else { 0 } }

let price = Money { cents: 1050 }
print(price * 2 + price)       // Money { cents: 3150 }
print(price < price * 2)       // true
```

The prelude has a trait for each operator, with one method:

| Trait | Method | Gives |
|---|---|---|
| `Add` | `add(self, other)` | `a + b` |
| `Sub` | `sub(self, other)` | `a - b` |
| `Mul` | `mul(self, other)` | `a * b` |
| `Div` | `div(self, other)` | `a / b` |
| `Rem` | `rem(self, other)` | `a % b` |
| `Neg` | `neg(self)` | `-a` |
| `Compare` | `compare(self, other): i32` | `a < b`, `a <= b`, `a > b`, `a >= b` |

## Decisions

1. **A trait, not a method's name.** A `Set` has an `add` that takes a value and has nothing to do with `+`. Implementing `Add` says that `+` is
   meant. It's also what a parameter can ask for: `f sum<T: Add>(xs: [T])`.
2. **The left side decides.** `v * 2` is `Mul` for `v`'s type, and `2 * v` is a mistake, whose help says to put the `v` on the left. Rust looks at
   both sides and Python at the right side when the left won't do: either makes it harder to say which code runs, for the sake of one order of
   writing.
3. **Only structs and enums.** `impl Add for number` is an error. A number's `+` is the same in every file, and no module can change what
   another's arithmetic does.
4. **`==` stays what it is.** Two values are equal when all they hold is, for every type, and that's what a map's keys go by. A type where that's
   wrong (`Decimal`, if `1.0` and `1.00` were kept apart) has to hold its value one way.
5. **One method for the four comparisons,** which gives a number below 0, 0, or one above. So they can't disagree, and it's the number that a sort needs.
   `a <= b` isn't said of a type where some values have no order (a float's `NaN`): `compare` has to give one of the three.
6. **The result and the right side can be of any type.** `path / "bin"`, `time - time` giving a duration.
7. **Nothing happens without one.** `a += b` isn't in the language, and `!`, `&&`, `||`, indexing and the bitwise operators stay the built-in types'.
8. **An operator is known from its impl on,** as a method is: a typed value's `+` above the impl is an error, whose help says to move it.
9. **A program's own `trait Add` hides the prelude's,** as any of its names does, unless it's declared the same. Then `+` isn't given by it, and the error for `a + b` says why.
10. **A built-in type with an operator has the trait.** So `f least<T: Compare>(x: T, y: T)` takes two numbers, and `5 is Add` is `true`. [`simd`'s vectors](simd.md) count as built in: they have `Add`, `Sub`, `Mul`, `Div` and `Neg`, and can't be given others.

## How it's checked

`tycheck/src/inference/operators.rs`. The left side's type is one of these:

- **It has the trait.** `a + b` becomes a call of that impl's method, as `a.add(b)` does. Everything after that (known results, versions for
  argument types, inlining, reference counts) is what a call has. `a < b` is that call and `< 0`. The code is the same as the method's, so it costs the same.
- **Each of the types it may be has one** (an enum, `Whole | Text`): the implementation is picked when the program runs, as for a method.
- **Some of them do** (`Money | number`), or **it isn't known** (a parameter being checked for any argument): it stays an operator in the checked
  program, of a type worked out from each, or unknown. Its value decides.
- **None does:** the operator is the built-in types'. This is all that happens in a program with no impl of the trait, whose output is what it was.

Where a program has an impl of `Add`, an operand of unknown type plus a number may not be a number, so the checker knows less of a body before
it's called. It's checked again for each call's arguments, as always.

An operator on a value that may be a program's own type isn't taken to be pure, since its method may do something: it isn't left out or worked out
early.

## The backends

**LLVM** makes a version of a function for each kind of argument, so the left side's kind is known when an operator is lowered, and it's a direct call. A union's
members are each done in turn.

**JavaScript** has one body for a function, and versions of it where an argument holds numbers that aren't `f64`s. An argument of a type with an operator now gets a version too,
where the call is direct. The body for any argument asks the trait runtime (`Traits.add(a, b, "Add")`), which looks for an impl by the value's type and otherwise does
what was there before.

That showed a mistake older than operators. A method called on a value of unknown type (in a function given to another, `f(c) = [c.half()]`) ran the
body checked for any `self`, where `self.n / 2` is JavaScript's `/`: an `i32` of 7 halved to 3.5, and an `i64` stopped the program. The
runtime is now given the body checked for the type the impl is for, and turns a number written without a type into the `i64` a parameter asks for.

## Tests

- `tests/programs/operators.ds` (types that are known), `operators_by_value.ds` (types that aren't) and `impls_of_integers.ds`, on both backends.
- `tests/error_messages.rs`: a type without the operator, one whose impl is further down, the sides swapped, a built-in type's impl, a trait that hides
  the prelude's.
- `tests/tycheck.rs`: known results, what's pure, bounds.
- `llvm/tests.rs`: nothing is left in memory.

## Later

- **How a type is written as text,** by `print` and in `"${x}"`: a `Decimal` should print as `12.50`. It's the other half of what number types need.
- **`sort()` on a type with `Compare`,** and `max` and `min`, which take numbers and strings today.
- **Operators on `Tensor`,** which has `add` and `mul` as methods of its own.
- **Bitwise operators,** if a type turns up that wants them (big integers may).
