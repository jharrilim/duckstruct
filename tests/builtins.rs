//! Every built-in method in the standard library's table is implemented by both backends,
//! so a program using one works on either.

use duckstruct_std::PRIMITIVE_METHODS;

#[test]
fn javascript_implements_every_builtin() {
  for m in PRIMITIVE_METHODS {
    assert!(
      codegen::js::builtins::implements(m.receiver, m.name),
      "the JavaScript backend doesn't implement {:?}'s `{}`",
      m.receiver,
      m.name
    );
  }
}

#[cfg(feature = "llvm")]
#[test]
fn llvm_implements_every_builtin() {
  for m in PRIMITIVE_METHODS {
    assert!(
      codegen::llvm::builtins::implements(m.receiver, m.name),
      "the LLVM backend doesn't implement {:?}'s `{}`",
      m.receiver,
      m.name
    );
  }
}
