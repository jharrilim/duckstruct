//! How each part of the language is laid out.

use formatter::{format, Options};

#[track_caller]
fn check_with(options: Options, source: &str, expected: &str) {
  let formatted = format(source, &options).unwrap_or_else(|e| panic!("{e}"));
  assert_eq!(formatted, expected, "\n{formatted}");
  let again = format(&formatted, &options).unwrap_or_else(|e| panic!("{e}"));
  assert_eq!(again, formatted, "formatting twice");
}

#[track_caller]
fn check(source: &str, expected: &str) {
  check_with(Options::default(), source, expected);
}

/// At 40 columns.
#[track_caller]
fn check_narrow(source: &str, expected: &str) {
  let options = Options {
    width: 40,
    ..Options::default()
  };
  check_with(options, source, expected);
}

#[track_caller]
fn unchanged(source: &str) {
  check(source, source);
}

#[test]
fn tests() {
  check(
    "test   \"a\"   {assert( 1==1 )\nassert(b)}\ntest \"b\" { }\ntest describe( \"x\" ,f(it){ it(\"a\",f(){assert(c)}) })",
    "test \"a\" {\n  assert(1 == 1)\n  assert(b)\n}\ntest \"b\" {}\ntest describe(\"x\", f(it) { it(\"a\", f() { assert(c) }) })\n",
  );
  unchanged("// Before\ntest \"a\" {\n  // In it\n  assert(b)\n}\n");
}

#[test]
fn benchmarks() {
  check(
    "bench   \"a\"   {half( 4 )\nb}\nbench \"b\" { }\nbench group( \"x\" ,f(){ case(\"a\",f()=c) })",
    "bench \"a\" {\n  half(4)\n  b\n}\nbench \"b\" {}\nbench group(\"x\", f() { case(\"a\", f() = c) })\n",
  );
  unchanged("// Before\nbench \"a\" {\n  // In it\n  b\n}\n");
}

#[test]
fn spaces() {
  check(
    "let  a=1+2*-b\nlet c :number= ! d&&e[ 0 ]. g( 1,2 )?\nlet r = 1 .. n\nlet t=x  is  number",
    "let a = 1 + 2 * -b\nlet c: number = !d && e[0].g(1, 2)?\nlet r = 1..n\nlet t = x is number\n",
  );
  check(
    "await  h(x)\ng( ) .await\nsync  h()",
    "await h(x)\ng().await\nsync h()\n",
  );
  check("a :: b(c::d)", "a::b(c::d)\n");
}

#[test]
fn a_block_body_has_no_equals() {
  check("f g()={ a }", "f g() { a }\n");
  check(
    "pub f g(a:number):number = {\na\n}",
    "pub f g(a: number): number {\n  a\n}\n",
  );
  check("let h = f (x) = { x }", "let h = f(x) { x }\n");
  check("f g() = /* why */ { a }", "f g() /* why */ { a }\n");
  // Any other value keeps it, an object too.
  unchanged("f g(x) = match x { _ => 1 }\n");
  unchanged("f g(x) = if x { 1 } else { 2 }\n");
  unchanged("f g(n) = { name: n }\n");
  unchanged("f g(n) = { n, }\n");
}

#[test]
fn braces_written_open_stay_open() {
  unchanged("f g() { a }\n");
  check("f g() {\na }", "f g() {\n  a\n}\n");
  unchanged("let p = { x: 1 }\n");
  check("let p = {\nx: 1, y }", "let p = {\n  x: 1,\n  y,\n}\n");
  check("struct P {\n x: number }", "struct P {\n  x: number,\n}\n");
  check("f g() {}\nf h() {\n}", "f g() {}\nf h() {}\n");
}

#[test]
fn blocks_on_one_line_keep_their_semicolons() {
  unchanged("f g() { let a = 1; let b = 2; a + b }\n");
  check("f g() { let a = 1;\na }", "f g() {\n  let a = 1\n  a\n}\n");
  let semicolons = Options {
    semicolons: true,
    ..Options::default()
  };
  check_with(
    semicolons,
    "f g() {\n  let a = 1\n  print(a)\n  a\n}\ntrait T {\n  f a(self)\n  f b(self)\n}",
    "f g() {\n  let a = 1;\n  print(a);\n  a\n}\ntrait T {\n  f a(self);\n  f b(self);\n}\n",
  );
}

#[test]
fn default_values() {
  check(
    "struct S { a:number=1+2, b : [string]=[] c: f(number):number=f(x)=x }",
    "struct S { a: number = 1 + 2, b: [string] = [], c: f(number): number = f(x) = x }\n",
  );
  unchanged("struct S {\n  // why\n  a: number = 1, // one\n  b: Inner = Inner {},\n}\n");
  check_narrow(
    "struct S {\n  names: [string] = [\"duck\", \"goose\", \"swan\"],\n}",
    "struct S {\n  names: [string] = [\n    \"duck\",\n    \"goose\",\n    \"swan\",\n  ],\n}\n",
  );
  unchanged("let server = Server {}\n  .get(\"/\", home)\n  .listen(address)\n");
}

#[test]
fn parameter_defaults_and_named_arguments() {
  check(
    "f foo( x:number,y : number=1+2,z=[] )=x\ntrait T { f m(self,a:string=\"b\"):string }",
    "f foo(x: number, y: number = 1 + 2, z = []) = x\ntrait T { f m(self, a: string = \"b\"): string }\n",
  );
  check(
    "print(foo( 10,z = 20 , y= a==b ))",
    "print(foo(10, z=20, y=a == b))\n",
  );
  unchanged("server.get(\"/\", handler=f(req) {\n  let a = 1\n  a\n})\n");
  check_narrow(
    "f connect(address: string, timeout: number = 30000, retries = 3) = address",
    "f connect(\n  address: string,\n  timeout: number = 30000,\n  retries = 3,\n) = address\n",
  );
}

#[test]
fn declarations() {
  check(
    "pub opaque  struct Pair< A,B >{ a:A b:B }",
    "pub opaque struct Pair<A, B> { a: A, b: B }\n",
  );
  check(
    "enum Shape { Dot, Circle{r:number} }",
    "enum Shape { Dot, Circle { r: number } }\n",
  );
  check(
    "trait Shape {\n  f area(self);\n\n\n  f name(self):string;\n}",
    "trait Shape {\n  f area(self)\n\n  f name(self): string\n}\n",
  );
  check(
    "trait T { f a(self); f b(self); }",
    "trait T { f a(self); f b(self) }\n",
  );
  check(
    "impl T for P { f a(self) = 1 f b(self) = { 2 } }",
    "impl T for P {\n  f a(self) = 1\n  f b(self) { 2 }\n}\n",
  );
  unchanged("impl T for P { f a(self) = 1 }\n");
}

#[test]
fn uses() {
  check("use  a::b::{c,d}", "use a::b::{ c, d }\n");
  check("use   url\nuse a::b ;", "use url\nuse a::b\n");
  check("use a::{c   as  d,e}", "use a::{ c as d, e }\n");
  check_narrow(
    "use root::lib::shapes::{ circle, square, triangle }",
    "use root::lib::shapes::{\n  circle,\n  square,\n  triangle,\n}\n",
  );
}

#[test]
fn types() {
  check(
    "f g<T:Show>(a:[ number ]|string,b:{x:number,y:f(T,U):V}) : Option<Result<A,B>> = a",
    "f g<T: Show>(a: [number] | string, b: { x: number, y: f(T, U): V }): Option<Result<A, B>> = a\n",
  );
  unchanged("let g: (f(): number) | string = a\n");
}

#[test]
fn long_lists_have_an_item_to_a_line() {
  check_narrow(
    "let xs = [first_value, second_value, third_value]",
    "let xs = [\n  first_value,\n  second_value,\n  third_value,\n]\n",
  );
  check_narrow(
    "draw(first_value, second_value, third_value)",
    "draw(\n  first_value,\n  second_value,\n  third_value,\n)\n",
  );
  check_narrow(
    "f draw(first: number, second: number): [number] = first",
    "f draw(\n  first: number,\n  second: number,\n): [number] = first\n",
  );
  // Ones that fit are joined up.
  check("let xs = [\n  1,\n  2,\n]", "let xs = [1, 2]\n");
}

#[test]
fn a_last_argument_can_span_lines() {
  check(
    "xs.map(f (x) = {\nlet y = x\ny\n})",
    "xs.map(f(x) {\n  let y = x\n  y\n})\n",
  );
  check_narrow(
    "app.send(Message { title: \"hello\", body: text })",
    "app.send(Message {\n  title: \"hello\",\n  body: text,\n})\n",
  );
  // Not one before the last.
  check(
    "run(f(x) {\n  x\n}, 1)",
    "run(\n  f(x) {\n    x\n  },\n  1,\n)\n",
  );
}

#[test]
fn a_lone_string_is_not_moved() {
  unchanged_narrow("print(decode(\"a long string that goes past the width\"))\n");
}

#[track_caller]
fn unchanged_narrow(source: &str) {
  check_narrow(source, source);
}

#[test]
fn chains_of_calls() {
  unchanged("xs.map(g).filter(h)\n");
  unchanged("let app = app()\n  .get(\"/\", home)\n  .handler()\n");
  check_narrow(
    "let names = people.filter(is_adult).map(full_name_of)",
    "let names = people\n  .filter(is_adult)\n  .map(full_name_of)\n",
  );
  // A field or an `.await` stays with what it's on.
  check_narrow(
    "client.http.get(address).await?.body.to_text_lossy()",
    "client.http\n  .get(address).await?.body\n  .to_text_lossy()\n",
  );
}

#[test]
fn long_operations_break_before_operators() {
  check_narrow(
    "let total = first_value + second_value - third_value * 2",
    "let total =\n  first_value\n    + second_value\n    - third_value * 2\n",
  );
  check_narrow(
    "let total = first_value + second_value + 3",
    "let total =\n  first_value + second_value + 3\n",
  );
  check_narrow(
    "if first_value && second_value || third_value { a }",
    "if first_value && second_value\n  || third_value {\n  a\n}\n",
  );
}

#[test]
fn matches() {
  unchanged("let a = match b { 1 => 2, _ => 3 }\n");
  check(
    "match v {\n  number n where n>0=>n,\n  Point{x,y:[a,...rest]} => { a }\n\n  \"s\" => 1,\n  Option::None => 2 }"
      .replace("{ a }\n", "{ a },\n")
      .as_str(),
    "match v {\n  number n where n > 0 => n,\n  Point { x, y: [a, ...rest] } => { a },\n\n  \"s\" => 1,\n  Option::None => 2,\n}\n",
  );
  check_narrow(
    "match v {\n  Line { from, to } => distance(from, to) + 1,\n}",
    "match v {\n  Line { from, to } =>\n    distance(from, to) + 1,\n}\n",
  );
}

#[test]
fn patterns_of_several_values() {
  check(
    "match v {\n  1|2 | 3 => 1,\n  [\"a\"|\"b\", x] => 2,\n}",
    "match v {\n  1 | 2 | 3 => 1,\n  [\"a\" | \"b\", x] => 2,\n}\n",
  );
  check_narrow(
    "match v {\n  \"the first\" | \"the second\" | \"the third\" => 1,\n}",
    "match v {\n  \"the first\"\n    | \"the second\"\n    | \"the third\" => 1,\n}\n",
  );
}

#[test]
fn patterns_as_parameters() {
  check(
    "f g( (a,b) , { x,y : z }:P=q ,[ c,...d ]) = a+1E3",
    "f g((a, b), { x, y: z }: P = q, [c, ...d]) = a + 1E3\n",
  );
  check_narrow(
    "f g((first, second), { third, fourth }) = 1",
    "f g(\n  (first, second),\n  { third, fourth },\n) = 1\n",
  );
}

#[test]
fn guards() {
  check(
    "f g(x) {\n  let Option::Some(value)=x else{ 0 }\n  guard value>0 else{ 1 }\n  value\n}",
    "f g(x) {\n  let Option::Some(value) = x else { 0 }\n  guard value > 0 else { 1 }\n  value\n}\n",
  );
}

#[test]
fn ifs() {
  unchanged("let a = if b { 1 } else if c { 2 } else { 3 }\n");
  check(
    "if a {\n  b\n}\nelse {\n  c\n}",
    "if a {\n  b\n} else {\n  c\n}\n",
  );
  // All of the blocks break, or none.
  check(
    "if a { b } else {\n  c\n}",
    "if a {\n  b\n} else {\n  c\n}\n",
  );
  check_narrow(
    "let a = if condition { first } else { second }",
    "let a = if condition {\n  first\n} else {\n  second\n}\n",
  );
}

#[test]
fn ifs_with_a_branch_to_a_line_stay_so() {
  unchanged("f g(a) =\n  if a == 1 { 2 }\n  else if a == 2 { 3 }\n  else { 4 }\n");
  unchanged("f g(a) {\n  if a == 1 { 2 }\n  else { 4 }\n}\n");
  unchanged("if a { 2 }\nelse {\n  let b = 1\n  b\n}\n");
  // Not when a line would be too long.
  check_narrow(
    "if a { 2 }\nelse if a_long_name { another_long_name }\nelse { 3 }",
    "if a {\n  2\n} else if a_long_name {\n  another_long_name\n} else {\n  3\n}\n",
  );
}

#[test]
fn loops() {
  check(
    "for {w,h} in boxes where w>1 |[ ]| |acc,i| acc.push(w)",
    "for { w, h } in boxes where w > 1 |[]| |acc, i| acc.push(w)\n",
  );
  unchanged("for x in xs || |a| a + x\n");
  unchanged("while n < 3 |0| |n| { n + 1 }\n");
  check_narrow(
    "let t = for word in words |\"\"| |acc, i| acc + word",
    "let t = for word in words |\"\"| |acc, i|\n  acc + word\n",
  );
}

#[test]
fn with_let() {
  check(
    "with  let c=open( a ){ c.read( ) }",
    "with let c = open(a) { c.read() }\n",
  );
  check(
    "f ask(a) = with let c = open(a)? {\nc.write(a)?\n  c.read()? }",
    "f ask(a) = with let c = open(a)? {\n  c.write(a)?\n  c.read()?\n}\n",
  );
  unchanged("// Before\nwith let c = open() {\n  // In it\n  c.read()\n}\n");
}

#[test]
fn extern_blocks() {
  check(
    "extern   \"c\"   from \"moo\"{\n  f strlen( s : string ) : u64\n\n  // libc names it abs\n  f c_abs(n:i32):i32=   \"abs\";  f nothing()\n}",
    "extern \"c\" from \"moo\" {\n  f strlen(s: string): u64\n\n  // libc names it abs\n  f c_abs(n: i32): i32 = \"abs\"\n  f nothing()\n}\n",
  );
  check(
    "extern \"c\" {f abs(n: i32): i32}",
    "extern \"c\" { f abs(n: i32): i32 }\n",
  );
  check(
    "extern \"c\" {\n  type   File\n  f fclose(file:  take   File): i32\n  f frexp(x: f64, exp:out i32): f64\n}",
    "extern \"c\" {\n  type File\n  f fclose(file: take File): i32\n  f frexp(x: f64, exp: out i32): f64\n}\n",
  );
  check(
    "let t =   unsafe{ p.text() }",
    "let t = unsafe { p.text() }\n",
  );
  unchanged("let u = unsafe {\n  p.text()\n}\n");
  // `extern` and `from` are names everywhere else.
  unchanged("let extern = 1\nlet from = extern\n");
}

#[test]
fn extern_js_blocks() {
  check(
    "pub   extern \"js\"{\n  // What events go to\n  type A:B{\n  x :string\n\n  let y:i32=\"yY\"\n  f new( a:string,b ? :string ):A\n f go(self,n: ... (A|string))=\"gO\"  }\n  type Of=match{\"a\"=>A,_=>B}\n  let a:A\n  f b(k:string):Of<k>\n}",
    "pub extern \"js\" {\n  // What events go to\n  type A: B {\n    x: string\n\n    let y: i32 = \"yY\"\n    f new(a: string, b?: string): A\n    f go(self, n: ...(A | string)) = \"gO\"\n  }\n  type Of = match { \"a\" => A, _ => B }\n  let a: A\n  f b(k: string): Of<k>\n}\n",
  );
}

#[test]
fn extern_js_types() {
  check(
    "extern \"js\" {\n  type A:B={a ? :string=\"aName\";b:i32}\n  type C = {\n   a?:string\n // Needed\n   b:i32;c:i32}\n  type D={}\n  type E=\"a\"|\"b\"\n  type F=_\n  type G=[f32]\n  type H=G|bytes\n  type I=\"X.I\"{let  :: a : i32;f for( self ):[(string,string)]}\n}",
    "extern \"js\" {\n  type A: B = { a?: string = \"aName\"; b: i32 }\n  type C = {\n    a?: string\n    // Needed\n    b: i32\n    c: i32\n  }\n  type D = {}\n  type E = \"a\" | \"b\"\n  type F = _\n  type G = [f32]\n  type H = G | bytes\n  type I = \"X.I\" { let ::a: i32; f for(self): [(string, string)] }\n}\n",
  );
}

#[test]
fn setting_a_property() {
  check(
    "a . x=1\nf g(a){a.x=\"1\";a.y=a.x}",
    "a.x = 1\nf g(a) { a.x = \"1\"; a.y = a.x }\n",
  );
  check_narrow(
    "element.text_content = \"a long string\" + another",
    "element.text_content =\n  \"a long string\" + another\n",
  );
  check("cache . match( 1 )", "cache.match(1)\n");
}

#[test]
fn values_below_their_equals_stay_if_they_fit() {
  check("let a =\n  1", "let a = 1\n");
  let source = "f make(name: string): Duck =\n  Duck { name, quacks: 3 }\n";
  check_narrow(source, source);
  check_narrow(
    "let a_long_enough_name = another_name(1)",
    "let a_long_enough_name = another_name(1)\n",
  );
  check_narrow(
    "let a_long_enough_name = another_name(12)",
    "let a_long_enough_name =\n  another_name(12)\n",
  );
}

#[test]
fn line_breaks_with_meaning_stay() {
  unchanged("for x in xs\n  (x)\n");
  unchanged("if a\n  [1]\n");
  check("let a = b\n(c)\n[d]\n", "let a = b\n(c)\n[d]\n");
  unchanged("f g() {\n  break\n  a\n}\n");
}

#[test]
fn comments() {
  unchanged("// above\nlet total = a + b + c // after\n");
  unchanged("let xs = [1, 2] // after\n");
  unchanged("let xs = [\n  1, // one\n  // two\n  2,\n  // none\n]\n");
  unchanged("f g() {\n  // only\n}\n");
  unchanged("f g() { // why\n  a\n}\n");
  unchanged("f g(x: number, /* the second */ y: number) = x\n");
  unchanged("let a = 1 /* one */ + 2\n");
  unchanged("f g() =\n  // why\n  a\n");
  unchanged("let app = app()\n  // first\n  .get(a)\n  .get(b) // second\n");
  unchanged("if a { 1 }\n// otherwise\nelse { 2 }\n");
  check(
    "match a {\n  // one\n  1 => 2, // two\n  _ => 3 // three\n}",
    "match a {\n  // one\n  1 => 2, // two\n  _ => 3, // three\n}\n",
  );
}

#[test]
fn comments_in_the_middle_of_code_move_to_the_end_of_its_line() {
  check("let a = b + // why\n  c", "let a = b + c // why\n");
  check("let a = b +\n  // why\n  c", "let a = b + c // why\n");
  check("let a = // why\n  b", "let a = b // why\n");
}

#[test]
fn strings_are_never_touched() {
  unchanged("db.exec(\"create (\n  id\n)\")?\n");
  unchanged("print(\"${ {x: 1}.x } and ${a+b}\")\n");
}

/// Each level of nesting must not multiply the work: at 60 levels, this would never end.
#[test]
fn deep_nesting_is_not_slow() {
  let nested = |open: &str, close: &str| {
    let source = std::format!("let a = {}x{}", open.repeat(60), close.repeat(60));
    format(&source, &Options::default()).unwrap_or_else(|e| panic!("{e}"));
  };
  nested("g(", ")");
  nested("xs.map(f(x) = x).filter(g(1, ", "))");
  nested("f(x) { x + g(1, ", ") }");
  nested("if a { b } else { c + ", " }");
  nested("match a { _ => [1, (", ")] }");
  nested("for x in xs |0| |a| P { x, y: ", " }");
}

#[test]
fn tuples() {
  check(
    "let t:( i32,string )=( 1 ,\"a\" )\nlet one=( 1, )\nlet ( a,( b,_ ) )=t\nprint(t.0 ,(t))\nfor ( i ,x ) in xs { i }",
    "let t: (i32, string) = (1, \"a\")\nlet one = (1,)\nlet (a, (b, _)) = t\nprint(t.0, (t))\nfor (i, x) in xs { i }\n",
  );
  unchanged("match t {\n  (q, 0) => q,\n  (_, Option::Some(value)) => value,\n}\n");
  unchanged("let single: (string,) = (\"a\",)\n");
}

#[test]
fn tuple_structs() {
  check(
    "pub struct  Meters ( f64 , )\nopaque struct Id<A,B>( A ,B)\nenum Out<T>{ Good( T ),Bad }\nlet Meters( x ) = m\nf g( Pair( a,b ) ) = a",
    "pub struct Meters(f64)\nopaque struct Id<A, B>(A, B)\nenum Out<T> { Good(T), Bad }\nlet Meters(x) = m\nf g(Pair(a, b)) = a\n",
  );
  unchanged(
    "match o {\n  Out::Good(Meters(n)) => n,\n  Pair(a, (b,)) => b,\n  Out::Bad => 0,\n}\n",
  );
}

#[test]
fn struct_bases() {
  check(
    "let q=P{ ... p,x:1 }\nlet r=P{...g( 1 ),}",
    "let q = P { ...p, x: 1 }\nlet r = P { ...g(1) }\n",
  );
  check_narrow(
    "let q = Point { ...points[0], x: 1000, y: 2000 }",
    "let q = Point {\n  ...points[0],\n  x: 1000,\n  y: 2000,\n}\n",
  );
  check(
    "let q={ ... p,x:1 }\nlet r={...g( 1 ),}\nf go(p)={...p,x}",
    "let q = { ...p, x: 1 }\nlet r = { ...g(1) }\nf go(p) = { ...p, x }\n",
  );
  unchanged("let q = P {\n  // As it was\n  ...p, // all of it\n  x: 1,\n}\n");
}
