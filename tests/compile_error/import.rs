//! `use`の宣言

use super::check;

#[track_caller]
fn check_use(input: &str, expects: &[&str]) {
    check(
        &format!(
            "{input}\nmod a {{ pub fn f() {{}} pub fn g() {{}} pub struct S {{}} pub enum E {{ X }} pub mod b {{ pub fn f() {{}} }} }} mod c {{ pub fn f() {{}} }} fn main() {{}}"
        ),
        expects,
    );
}

#[test]
fn unresolved() {
    check_use(
        "use a::x;",
        &[
            "error[E0032]: unresolved import `a::x`\n",
            "test.ad:1:5\n",
            "due to 1 previous error",
        ],
    );
    check_use(
        "use a::{f, x};",
        &[
            "unresolved import `a::x`\n",
            "test.ad:1:12\n",
            "due to 1 previous error",
        ],
    );
    check_use("use x;", &["unresolved import `x`\n"]);
    check_use(
        "use x::f;",
        &["unresolved import `x::f`: use of undeclared crate or module `x`\n"],
    );
    check_use(
        "use a::x::f;",
        &["unresolved import `a::x::f`: could not find `x` in `a`\n"],
    );
    check_use("use a::x::*;", &["unresolved import `a::x`"]);
    check_use(
        "use super::a;",
        &["unresolved import `super::a`: there are too many leading `super` keywords\n"],
    );
    check_use("use a::E::Y;", &["unresolved import `a::E::Y`"]);
    check_use(
        "use a::S::x;",
        &["unresolved import `a::S::x`: `S` is not a module or an enum\n"],
    );
    // モジュールの中では、そのモジュールからのパスになる
    check_use(
        "mod d { use a::f; }",
        &["unresolved import `a::f`: use of undeclared crate or module `a`\n"],
    );
    // 取り込めなかった名前を使っている場所では、エラーを繰り返さない
    check_use(
        "use a::T; fn h(t: T) -> T { t }",
        &["unresolved import `a::T`", "due to 1 previous error"],
    );
    check_use(
        "use x::*; fn h(t: T) {}",
        &["unresolved import `x`", "due to 1 previous error"],
    );
    check_use(
        "fn h() { use a::x; x(); }",
        &["unresolved import `a::x`", "due to 1 previous error"],
    );
}

#[test]
fn circular() {
    check_use(
        "use self::x; mod d {}",
        &[
            "unresolved import `self::x`: it refers to itself\n",
            "due to 1 previous error",
        ],
    );
    check_use(
        "use d::x; mod d { use super::x; }",
        &["unresolved import `d::x`", "unresolved import `super::x`"],
    );
    check_use(
        "use d::*; mod d { use super::*; } fn h() { x(); }",
        &["error[E0013]", "`x`", "due to 1 previous error"],
    );
    check_use(
        "use d::x; use x::d;",
        &["unresolved import `d::x`", "due to 1 previous error"],
    );
    check_use(
        "use d::*; use x::*;",
        &["unresolved import `d`", "due to 1 previous error"],
    );
    check_use(
        "use d::x as y; mod d { use super::z as x; }",
        &["unresolved import `super::z`", "due to 1 previous error"],
    );
}

#[test]
fn duplicated() {
    check_use(
        "use a::f; use c::f;",
        &[
            "`f` is defined multiple times",
            "test.ad:1:15\n",
            "due to 1 previous error",
        ],
    );
    check_use(
        "use a::f; fn f() {}",
        &["`f` is defined multiple times", "test.ad:1:5\n"],
    );
    check_use("use a::S; struct S {}", &["`S` is defined multiple times"]);
    check_use("use a::b as c;", &["`c` is defined multiple times"]);
    check_use(
        "mod d {} mod d {}",
        &["`d` is defined multiple times", "test.ad:1:10\n"],
    );
    check_use(
        "mod d {} struct d {}",
        &["`d` is defined multiple times", "test.ad:1:10\n"],
    );
    check_use(
        "enum d {} mod d {}",
        &["`d` is defined multiple times", "test.ad:1:11\n"],
    );
}

#[test]
fn ambiguous() {
    check_use(
        "use a::*; use c::*; fn h() { f(); }",
        &[
            "`f` is ambiguous",
            "test.ad:1:30\n",
            "help:",
            "`use crate::a::f;`",
            "`use crate::c::f;`",
        ],
    );
}

/// 外側の変数と同じ名前の関数を、ブロックの中で取り込んだ場合
#[test]
fn outer_variable() {
    check_use(
        "fn h(f: i32) { { use a::f;\nf; f; } }",
        &[
            "`f` is ambiguous: it is a variable outside of this block, and a function imported in this block",
            "help:",
            "test.ad:2:1\n",
            "due to 1 previous error",
        ],
    );
    check_use(
        "fn h() { let X = 1; || { use a::E::*;\nprintln!(\"{X}\"); }; }",
        &["and a variant imported", "test.ad:2:10\n"],
    );
    // 関数や値ではないものと、使っていない変数は、同じ名前でもよい
    check_use(
        "fn h(b: i32, S: i32, f: i32) { use a::*; println!(b); println!(S); { let f = f; println!(f); } }",
        &["`f` is ambiguous", "due to 1 previous error"],
    );
}

#[test]
fn invalid_target() {
    check_use("use a::S::*;", &["`S` is not a module or an enum"]);
    check_use(
        "use d::S::h; mod d { pub struct S {} impl S { pub fn h() {} } }",
        &["unresolved import `d::S::h`: `S` is not a module or an enum\n"],
    );
    check_use(
        "use crate;",
        &["`crate` must be imported with a name: `use crate as name;`"],
    );
    check_use("use a::{self as self};", &["error[E0003]"]);
    check_use(
        "mod d { use super; }",
        &["`super` must be imported with a name"],
    );
    check_use(
        "use crate::{self};",
        &["`crate` must be imported with a name"],
    );
}

#[test]
fn syntax() {
    check_use("use a::f", &["error[E0001]: expected `;`, found `mod`"]);
    check_use("use a::;", &["error[E0003]", "due to 1 previous error"]);
    check_use("use ;", &["error[E0003]", "due to 1 previous error"]);
    check_use("use *;", &["error[E0003]", "due to 1 previous error"]);
    check_use("use a::1;", &["error[E0003]", "due to 1 previous error"]);
    check_use(
        "use a::{f g};",
        &["error[E0008]", "due to 1 previous error"],
    );
    check_use("use a::b::self;", &["error[E0003]", "`self`"]);
    check_use("use a::crate::f;", &["error[E0003]", "`crate`"]);
    check("fn main() {} use a", &["error[E0001]"]);
    check("fn main() {} use a::{", &["unclosed delimiter"]);
    check("fn main() {} use", &["error[E0003]"]);
}

/// `use`で取り込んだ名前は、そのブロックの中だけで使える
#[test]
fn block() {
    check_use(
        "fn h() { { use a::f; f(); } f(); }",
        &["error[E0013]", "test.ad:1:29\n", "due to 1 previous error"],
    );
    check_use(
        "fn h() { use a::f; } fn i() { f(); }",
        &["error[E0013]", "test.ad:1:31\n"],
    );
    check_use(
        "fn h() { use a::f; use c::f; }",
        &["`f` is defined multiple times"],
    );
}

/// 別のモジュールにある場合は、取り込む方法を表示する
#[test]
fn suggestion() {
    check_use(
        "fn h() { g(); }",
        &[
            "error[E0013]",
            "help: consider importing it: `use crate::a::g;`",
        ],
    );
    check_use(
        "fn h(s: S) {}",
        &[
            "error[E0016]",
            "help: consider importing it: `use crate::a::S;`",
        ],
    );
    check_use(
        "fn h() { f(); }",
        &[
            "help: consider importing one of these: `use crate::a::f;`, `use crate::a::b::f;`, `use crate::c::f;`",
        ],
    );
    check_use(
        "fn h() { E::X; }",
        &["undeclared crate or module `E`", "`use crate::a::E;`"],
    );
    check_use("fn i() {} mod d { fn h() { i(); } }", &["`use crate::i;`"]);
    check(
        "#[link(name=\"A.dll\")] extern { mod N { mod M { class C {} } } } fn f(c: C) {} fn main() {}",
        &["error[E0016]", "`use crate::N::M::C;`"],
    );
}
