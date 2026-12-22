enum Tree {
  Leaf,
  Node(Box<Tree>, Box<Tree>),
}

fn make(depth: i32) -> Tree {
  if depth == 0 {
    Tree::Leaf
  } else {
    Tree::Node(Box::new(make(depth - 1)), Box::new(make(depth - 1)))
  }
}

fn count(t: &Tree) -> i32 {
  match t {
    Tree::Leaf => 1,
    Tree::Node(left, right) => 1 + count(left) + count(right),
  }
}

fn main() {
  let n = bench::size();
  let kept = make(n);
  println!("{}", (0..20).fold(0, |acc, _| acc + count(&make(n - 1))));
  println!("{}", count(&kept));
}
