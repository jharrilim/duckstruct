#[allow(dead_code)]
struct Order {
  id: i32,
  customer: String,
  country: String,
  items: i32,
  total: i32,
  discount: i32,
  weight: i32,
  age: i32,
  orders: i32,
  returns: i32,
  express: bool,
  gift: bool,
}

enum Rule {
  All(Box<Rule>, Box<Rule>),
  Any(Box<Rule>, Box<Rule>),
  Not(Box<Rule>),
  Total { least: i32 },
  Weight { most: i32 },
  Items { least: i32, most: i32 },
  Known { orders: i32, returns: i32 },
  Express,
  Gift,
}

fn order(i: i32) -> Order {
  Order {
    id: i,
    customer: format!("customer {}", i % 97),
    country: if i % 3 == 0 { "CA" } else { "NZ" }.to_string(),
    items: i % 13 + 1,
    total: i * 7919 % 5000,
    discount: i % 30,
    weight: i * 31 % 900,
    age: i % 1000,
    orders: i * 17 % 40,
    returns: i % 7,
    express: i % 4 == 0,
    gift: i % 11 == 0,
  }
}

fn rule(depth: i32, i: i32) -> Rule {
  if depth == 0 {
    return match i % 6 {
      0 => Rule::Total {
        least: i * 37 % 4000,
      },
      1 => Rule::Weight { most: i * 53 % 900 },
      2 => Rule::Items {
        least: i % 5,
        most: i % 5 + 6,
      },
      3 => Rule::Known {
        orders: i % 20,
        returns: 4,
      },
      4 => Rule::Express,
      _ => Rule::Gift,
    };
  }
  let next = |i| Box::new(rule(depth - 1, i));
  match i % 5 {
    0 => Rule::Not(next(i + 1)),
    1 | 3 => Rule::All(next(i * 2 + 1), next(i * 2 + 2)),
    _ => Rule::Any(next(i * 2 + 1), next(i * 2 + 2)),
  }
}

fn fits(rule: &Rule, o: &Order) -> bool {
  match rule {
    Rule::All(a, b) => fits(a, o) && fits(b, o),
    Rule::Any(a, b) => fits(a, o) || fits(b, o),
    Rule::Not(a) => !fits(a, o),
    Rule::Total { least } => o.total - o.total / 100 * o.discount >= *least,
    Rule::Weight { most } => o.weight <= *most,
    Rule::Items { least, most } => o.items >= *least && o.items <= *most,
    Rule::Known { orders, returns } => o.orders >= *orders && o.returns <= *returns,
    Rule::Express => o.express,
    Rule::Gift => o.gift,
  }
}

fn matching(rules: &[Rule], orders: &[Order], round: i32) -> i32 {
  rules.iter().fold(0, |n, r| {
    orders.iter().fold(n, |n, o| {
      if fits(r, o) {
        (n + o.id + round) % 1000003
      } else {
        n
      }
    })
  })
}

fn main() {
  let orders: Vec<Order> = (0..2000).map(order).collect();
  let rules: Vec<Rule> = (0..40).map(|i| rule(6, i)).collect();
  println!(
    "{}",
    (0..bench::size()).fold(0, |n, round| (n + matching(&rules, &orders, round))
      % 1000003)
  );
}
