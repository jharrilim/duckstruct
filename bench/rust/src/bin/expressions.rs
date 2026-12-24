enum Expr {
  Num(i32),
  Var(String),
  Add(Box<Expr>, Box<Expr>),
  Mul(Box<Expr>, Box<Expr>),
}

fn build(depth: i32) -> Expr {
  if depth == 0 {
    Expr::Num(3)
  } else if depth % 3 == 0 {
    Expr::Mul(
      Box::new(build(depth - 1)),
      Box::new(Expr::Var(format!("x{depth}"))),
    )
  } else {
    Expr::Add(Box::new(build(depth - 1)), Box::new(build(depth - 1)))
  }
}

fn value(e: &Expr, x: i32) -> i32 {
  match e {
    Expr::Num(n) => *n,
    Expr::Var(name) => {
      if name.len() > 2 {
        x
      } else {
        1
      }
    }
    Expr::Add(a, b) => (value(a, x) + value(b, x)) % 1009,
    Expr::Mul(a, b) => value(a, x) * value(b, x) % 1009,
  }
}

fn main() {
  let e = build(18);
  println!(
    "{}",
    (0..bench::size()).fold(0, |sum, x| (sum + value(&e, x)) % 100003)
  );
}
