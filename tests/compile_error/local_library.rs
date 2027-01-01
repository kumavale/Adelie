//! `adelie.toml`の`path`で指定したライブラリ

use super::check_files;

const LIBRARY: &str = "pub struct Point { pub x: i32, y: i32 }
impl Point {
    pub fn new(x: i32) -> Point { Point { x: x, y: 0 } }
    fn hidden(&self) -> i32 { self.y }
}
pub enum Kind { A, B(i32) }
pub trait Show { fn show(&self) -> string; }
pub trait Mark {}
impl Show for Point { fn show(&self) -> string { \"point\" } }
fn private() {}
pub(crate) fn internal() {}
mod closed { pub fn f() {} }
pub mod open { pub(super) fn f() {} pub fn g() {} }
";

/// `[dependencies]`に`dependencies`を書いた`adelie.toml`と、`lib/lib.ad`の`LIBRARY`がある場合
#[track_caller]
fn check_with(
    dependencies: &str,
    source: &str,
    files: &[(&str, &str)],
    expects: &[&str],
) -> String {
    let manifest = format!("[dependencies]\n{dependencies}\n");
    let mut all = vec![
        ("adelie.toml", manifest.as_str()),
        ("test.ad", source),
        ("lib/lib.ad", LIBRARY),
    ];
    all.extend(files);
    check_files(&all, expects)
}

/// プログラムで`Lib`を使う場合
#[track_caller]
fn check_program(source: &str, expects: &[&str]) -> String {
    check_with("Lib = { path = \"lib\" }", source, &[], expects)
}

/// `lib/src/lib.ad`が`library`の場合。その中では、`Other`として`LIBRARY`を使える
#[track_caller]
fn check_library(library: &str, expects: &[&str]) {
    let files = [
        ("adelie.toml", "[dependencies]\nLib = { path = \"lib\" }\n"),
        ("test.ad", "fn main() { Lib::x(); }"),
        (
            "lib/adelie.toml",
            "[dependencies]\nOther = { path = \"../other\" }\n",
        ),
        ("lib/src/lib.ad", library),
        ("other/lib.ad", LIBRARY),
    ];
    check_files(&files, expects);
}

/// `pub`のものだけが、ライブラリの外から使える
#[test]
fn private_items() {
    check_program(
        "use Lib::internal;
use Lib::closed::f;
fn main() {}",
        &[
            "error[E0205]: function `internal` is private\n --> test.ad:1:5\n",
            "error[E0205]: module `closed` is private\n --> test.ad:2:5\n",
        ],
    );
    check_program(
        "fn main() { Lib::private(); }
fn a() { Lib::closed::f(); }
fn b() { Lib::open::f(); }",
        &[
            "error[E0205]: function `private` is private\n --> test.ad:1:13\n",
            "error[E0205]: module `closed` is private\n --> test.ad:2:10\n",
            "error[E0205]: function `f` is private\n --> test.ad:3:10\n",
        ],
    );
    check_program(
        "fn main() {
    let point = Lib::Point::new(1);
    println!(point.y);
    println!(point.hidden());
}",
        &[
            "error[E0205]: field `y` of struct `Point` is private\n --> test.ad:3:20\n",
            "error[E0205]: method `hidden` is private\n --> test.ad:4:20\n",
        ],
    );
}

#[test]
fn unknown_names() {
    check_program(
        "use Lib::Pointt;
use Libb::Point;
fn main() {}",
        &[
            "error[E0203]: unresolved import `Lib::Pointt`\n --> test.ad:1:5\n",
            "help: there is a similar name: `Point`\n",
            "error[E0203]: unresolved import `Libb::Point`: use of undeclared crate or module `Libb`\n --> test.ad:2:5\n",
            "help: there is a similar name: `Lib`\n",
        ],
    );
    check_program(
        "fn main() { let _ = Point::new(1); }",
        &["help: consider importing it: `use Lib::Point;`\n"],
    );
    check_program(
        "fn main() { println!(Lib::Point::new(1).show()); }",
        &["help: the trait must be in scope: `use Lib::Show;`\n"],
    );
    check_with(
        "\"Taro.Lib\" = { path = \"lib\" }",
        "use Taro::Lib::Pointt;
use Taro::Libb::Point;
fn main() { let _ = Point::new(1); }",
        &[],
        &[
            "error[E0203]: unresolved import `Taro::Lib::Pointt`\n --> test.ad:1:5\n",
            "help: there is a similar name: `Point`\n",
            "error[E0203]: unresolved import `Taro::Libb::Point`",
        ],
    );
    check_with(
        "\"Taro.Lib\" = { path = \"lib\" }",
        "fn main() { let _ = Point::new(1); }",
        &[],
        &["help: consider importing it: `use Taro::Lib::Point;`\n"],
    );
}

/// ライブラリが使っているライブラリの名前は、そのライブラリの中だけで使える
#[test]
fn names_of_other_libraries() {
    let files = [
        (
            "lib/adelie.toml",
            "[package]\nmain = \"lib.ad\"\n[dependencies]\nOther = { path = \"../other\" }\n",
        ),
        (
            "other/lib.ad",
            "pub fn f() {}\npub trait T { fn t(&self); }\nimpl T for i32 { fn t(&self) {} }",
        ),
    ];
    check_with(
        "Lib = { path = \"lib\" }",
        "use Other::f;
fn main() { f(); }",
        &files,
        &[
            "error[E0203]: unresolved import `Other::f`: use of undeclared crate or module `Other`\n",
        ],
    );
    check_with(
        "Lib = { path = \"lib\" }",
        "fn main() { 1.t(); }",
        &files,
        &[
            "help: it is a function of the trait `T`, but the library `Other` is not written in `adelie.toml`\n",
        ],
    );
}

/// 同じ名前の型は、どのライブラリのものかを表示する
#[test]
fn types_with_same_name() {
    check_with(
        "A = { path = \"lib\" }\nB = { path = \"b\" }",
        "fn f(point: A::Point) {}
fn main() { f(B::Point(1)); f(B::point()); f(Point(2)); }
struct Point(i32);",
        &[
            ("b/adelie.toml", "[dependencies]\nA = { path = \"../c\" }\n"),
            (
                "b/src/lib.ad",
                "pub struct Point(pub i32);\npub fn point() -> A::Point { A::Point(1) }",
            ),
            ("c/lib.ad", "pub struct Point(pub i32);"),
        ],
        &[
            "error[E0301]: expected `A::Point`, found `B::Point`\n --> test.ad:2:15\n",
            "error[E0301]: expected `A::Point`, found `A#2::Point`\n --> test.ad:2:31\n",
            "error[E0301]: expected `A::Point`, found `crate::Point`\n --> test.ad:2:46\n",
        ],
    );
}

/// ライブラリの名前は、それを使う場所の、他のものの名前と区別できなければならない
#[test]
fn conflicting_names() {
    check_with(
        "Lib = { path = \"lib\" }\n\"Taro.Lib\" = { path = \"lib\" }\nOption = { path = \"lib\" }",
        "mod Lib {}
struct Taro {}
fn main() {}",
        &[],
        &[
            "error[E0803]: the name `Lib` is also defined in `test.ad`
 --> adelie.toml:2:1
2 | Lib = { path = \"lib\" }
  | ^^^
  = help: write another name before `=`, and use it in the program
",
            "error[E0803]: the name `Taro` is also defined in `test.ad`\n --> adelie.toml:3:1\n",
            "error[E0803]: the name `Option` is used by the standard library\n --> adelie.toml:4:1\n",
        ],
    );
    check_with(
        "Lib = { path = \"lib\" }",
        "fn main() {}",
        &[
            (
                "lib/adelie.toml",
                "[dependencies]\nPoint = { path = \"../b\" }",
            ),
            ("lib/src/lib.ad", "struct Point;"),
            ("b/lib.ad", ""),
        ],
        &[
            "error[E0803]: the name `Point` is also defined in `lib/src/lib.ad`\n --> lib/adelie.toml:2:1\n",
        ],
    );
    check_with(
        "Taro = { path = \"lib\" }\n\"Taro.open\" = { path = \"b\" }",
        "fn main() { Taro::open::g(); }",
        &[("b/lib.ad", "")],
        &["`Taro::open` is ambiguous, because it is a library, and also in the library `Taro`"],
    );
}

#[test]
fn library_not_found() {
    check_with(
        "A = { path = \"a\" }\nB = { path = \"../b/\" }\nC = { path = \"c\" }\nD = { path = \"c/src\" }\nE = { path = \"e\" }",
        "fn main() {}",
        &[
            ("a/main.ad", ""),
            ("c/adelie.toml", ""),
            ("c/lib.ad", ""),
            ("c/src/main.ad", ""),
            ("e/adelie.toml", "[package]\nmain = \"a.ad\""),
            ("e/src/lib.ad", ""),
        ],
        &[
            "error[E0803]: the library `a/lib.ad` is not found
 --> adelie.toml:2:14
2 | A = { path = \"a\" }
  |              ^^^
  = help: the path is relative to the directory of `adelie.toml`, and a library contains `adelie.toml` and `src/lib.ad`, or only `lib.ad`
",
            "error[E0803]: the library `../b/lib.ad` is not found\n --> adelie.toml:3:14\n",
            "error[E0803]: the library `c/src/lib.ad` is not found
 --> adelie.toml:4:14
4 | C = { path = \"c\" }
  |              ^^^
  = help: move the source files to `src`, or write `main = \"lib.ad\"` in `[package]` of `c/adelie.toml`
",
            "error[E0803]: the library `c/src/lib.ad` is not found\n --> adelie.toml:5:14\n",
            "error[E0803]: the library `e/lib.ad` is not found\n --> adelie.toml:6:14\n",
        ],
    );
}

/// 互いに使っているライブラリ
#[test]
fn library_uses_itself() {
    check_with(
        "Lib = { path = \"lib\" }",
        "fn main() {}",
        &[
            ("lib/adelie.toml", "[dependencies]\nB = { path = \"../b\" }"),
            ("lib/src/lib.ad", ""),
            ("b/src/lib.ad", ""),
            (
                "b/adelie.toml",
                "[dependencies]\nC = { path = \"../lib/\" }",
            ),
        ],
        &[
            "error[E0803]: the library uses itself: `Lib` -> `B` -> `C`\n --> lib/../b/adelie.toml:2:14\n",
        ],
    );
    check_with(
        "Lib = { path = \".\" }",
        "fn main() {}",
        &[("src/lib.ad", "")],
        &["error[E0803]: the library uses itself: `Lib` -> `Lib`\n --> ./adelie.toml:2:16\n"],
    );
}

/// 深すぎる場合に、スタックがあふれないようにする
#[test]
fn deep_libraries() {
    let names = (0..120).map(|i| {
        let manifest = format!("[dependencies]\nLib = {{ path = \"../l{}\" }}\n", i + 1);
        [
            (format!("l{i}/adelie.toml"), manifest),
            (format!("l{i}/src/lib.ad"), String::new()),
        ]
    });
    let files = names.flatten().collect::<Vec<_>>();
    let files = files
        .iter()
        .map(|(path, text)| (path.as_str(), text.as_str()));
    check_with(
        "Lib = { path = \"l0\" }",
        "fn main() {}",
        &files.collect::<Vec<_>>(),
        &["error[E0803]: the libraries are nested too deeply\n"],
    );
}

/// ライブラリの中の誤りは、そのファイルの場所と一緒に表示する
#[test]
fn errors_in_library() {
    check_library(
        "mod a;
pub fn x() -> i32 { \"\" }",
        &[
            "error[E0208]: file not found for module `a`\n --> lib/src/lib.ad:1:5\n",
            "lib/src/a.ad",
        ],
    );
    check_library(
        "pub fn x() -> i32 { \"\" }
fn y() { Lib::x(); }
fn z() { crate::main(); }
fn w() -> string { include_str!(\"../../test.ad\") }",
        &[
            "error[E0208]: `../../test.ad` is outside the directory of the program\n --> lib/src/lib.ad:4:33\n",
            "help: only the files in the directory of `lib/adelie.toml` can be embedded\n",
        ],
    );
    check_library(
        "pub fn x() -> i32 { \"\" }",
        &["error[E0301]: ", " --> lib/src/lib.ad:1:21\n"],
    );
    check_library(
        "use crate::main as m;
use Lib::x as y;
pub fn x() {}",
        &[
            "error[E0203]: unresolved import `crate::main`\n --> lib/src/lib.ad:1:5\n",
            "error[E0203]: unresolved import `Lib::x`: use of undeclared crate or module `Lib`\n --> lib/src/lib.ad:2:5\n",
        ],
    );
    check_with(
        "Lib = { path = \"lib\" }",
        "fn main() {}",
        &[("lib/adelie.toml", "[dependencies]\nA = 1")],
        &[" --> lib/adelie.toml:2:5\n"],
    );
}

/// 他のライブラリの型には、`impl`を書けない
#[test]
fn inherent_impl() {
    check_program(
        "use Lib::Kind;
impl Lib::Point { fn a(&self) {} }
impl Kind { fn a(&self) {} }
fn main() {}",
        &[
            "error[E0405]: cannot write `impl` for `Point`, which is defined in the library `Lib`
 --> test.ad:2:6
2 | impl Lib::Point { fn a(&self) {} }
  |      ^^^^^^^^^^
  = help: define a trait, and implement it: `impl MyTrait for Point { .. }`
",
            "error[E0405]: cannot write `impl` for `Kind`, which is defined in the library `Lib`\n --> test.ad:3:6\n",
        ],
    );
}

/// 値の扱い方を決めるトレイトは、型を定義したライブラリだけが実装できる
#[test]
fn traits_about_values() {
    check_program(
        "impl Drop for Lib::Point { fn drop(&mut self) {} }
impl Send for Lib::Kind {}
impl Copy for Lib::Point {}
impl Clone for Lib::Point { fn clone(&self) -> Lib::Point { Lib::Point::new(1) } }
fn main() {}",
        &[
            "error[E0405]: cannot implement `Drop` for `Point`
 --> test.ad:1:6
1 | impl Drop for Lib::Point { fn drop(&mut self) {} }
  |      ^^^^^^^^^^^^^^^^^^^
  = help: only the library `Lib` can implement it, because `Point` is defined there
",
            "error[E0405]: cannot implement `Send` for `Kind`\n --> test.ad:2:6\n",
            "error[E0405]: cannot implement `Copy` for `Point`\n --> test.ad:3:6\n",
        ],
    );
}

#[test]
fn conflicting_impl() {
    check_program(
        "impl Lib::Show for Lib::Point { fn show(&self) -> string { \"\" } }
fn main() {}",
        &[
            "error[E0404]: conflicting implementations of the trait `Show` for `Point`\n --> test.ad:1:6\n",
            "help: it is implemented in the library `Lib`\n",
        ],
    );
}

/// 他のライブラリの型には、`derive`を書けないので、勧めない
#[test]
fn suggested_impl() {
    check_program(
        "fn main() { println!(\"{:?}\", Lib::Point::new(1)); }",
        &["help: implement the trait: `impl std::fmt::Debug for Point { .. }`\n"],
    );
    let stderr = check_program(
        "fn f(point: Lib::Point) {}
fn main() { let point = Lib::Point::new(1); f(point); f(point); }",
        &["error[E0601]: use of moved value: `point`\n --> test.ad:2:57\n"],
    );
    assert!(!stderr.contains("help:"), "{stderr}");
}

/// ライブラリは、他のライブラリの型に、他のライブラリのトレイトを実装できない
#[test]
fn foreign_impl_in_library() {
    check_library(
        "pub fn x() {}
struct Own(i32);
trait Mine {}
impl Display for Other::Point { fn to_string(&self) -> string { \"\" } }
impl Other::Show for i32 { fn show(&self) -> string { \"\" } }
impl Other::Show for Vec<Own> { fn show(&self) -> string { \"\" } }
impl From<bool> for Vec<i32> { fn from(value: bool) -> Vec<i32> { Vec::new() } }",
        &[
            "error[E0405]: a library cannot implement the trait `Display` for `Point`
 --> lib/src/lib.ad:4:6
4 | impl Display for Other::Point { fn to_string(&self) -> string { \"\" } }
  |      ^^^^^^^^^^^^^^^^^^^^^^^^
  = help: either the trait or the type must be defined in this library, because another library may have the same `impl`. Define a struct that contains the value
",
            "error[E0405]: a library cannot implement the trait `Show` for `i32`\n --> lib/src/lib.ad:5:6\n",
            "error[E0405]: a library cannot implement the trait `Show` for `Vec<Own>`\n --> lib/src/lib.ad:6:6\n",
            "error[E0405]: a library cannot implement the trait `From<bool>` for `Vec<i32>`\n --> lib/src/lib.ad:7:6\n",
        ],
    );
    // 型引数だけの型は、どのライブラリの型にもなる
    check_library(
        "pub fn x() {}
impl<T> Other::Mark for T {}",
        &[
            "error[E0405]: a library cannot implement the trait `Mark` for `T`\n --> lib/src/lib.ad:2:9\n",
        ],
    );
}
