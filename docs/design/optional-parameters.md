# Optional parameters and named arguments

Status: done.

## Goal

```duckstruct
f connect(host: string, port: number = 80, retries: number = 3) = "${host}:${port} (${retries})"

print(connect("pond"))                        // pond:80 (3)
print(connect("pond", retries=5, port=8080))  // pond:8080 (5)
```

It came from `http`'s `Client`, where `client.get(url)` should also take a body without a
second method.

## Decisions

1. **Any parameter can be given by name, and none has to be.** `name=value`, after the
   arguments given by position. There's no marker for "only by name" or "only by position".
2. **The checker puts every call in full.** Before anything else about a call is checked,
   `crates/tycheck/src/inference/arguments.rs` matches its arguments to the parameters, in
   order, and adds the defaults. The rest of the checker and both backends see an ordinary
   call.
3. **So the callee has to be known by name**: a function called by its own name (or
   `module::name`), or a trait's method. A function that's a value (a parameter,
   `let g = foo`) is given all its arguments in order. Its type, `f(number): number`, has
   no names or defaults, and one function passed for another shouldn't change what a call
   means.
4. **A method's names and defaults are its trait's.** An `impl` can call its parameters
   something else, and the call may not know which `impl` it reaches. A default in an
   `impl` is an error.
5. **A default is a function**, `__ds_default_arg$connect$port`, as a struct field's is
   ([struct-defaults.md](struct-defaults.md)). It's checked once, its names mean what they
   do where the function is, and it's worked out at each call that needs it. It's placed
   before the function, so the function can call itself without the argument.
6. **A default can't use the other parameters.** They aren't in its function, and
   resolving the name outside instead would be a surprise, so it's an error.
7. **A default can't wait.** A call would become a task because of an argument it doesn't
   mention.
8. **Arguments run in the order written.** `f(b=next(), a=next())` calls the first `next`
   for `b`. When putting them in order would change that, they're worked out first, in
   hidden `let`s. Defaults run after the arguments that are given.
9. **A parameter without a default can follow one with**, and is then given by name.
10. **`ds fmt` writes `retries=5` in a call and `port: number = 80` in a definition.**

## Not handled

- Built-in functions and methods (`print`, `slice`) have no names.
- Enum variants and struct literals are as they were: fields are always named.
