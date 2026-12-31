//! `pub`と公開範囲

use super::check;

#[test]
fn private_item() {
    check(
        "mod m { fn f() {} } fn main() { m::f(); }",
        &[
            "error[E0205]: function `f` is private\n",
            "test.ad:1:33\n",
            "due to 1 previous error",
        ],
    );
    check(
        "mod m { struct S {} } fn f(s: m::S) {} fn main() {}",
        &[
            "error[E0205]: struct `S` is private\n",
            "test.ad:1:31\n",
            "due to 1 previous error",
        ],
    );
    check(
        "mod m { struct S {} } fn main() { let s = m::S {}; }",
        &["struct `S` is private\n"],
    );
    check(
        "mod m { struct S {} } impl m::S {} fn main() {}",
        &["struct `S` is private\n", "due to 1 previous error"],
    );
    check(
        "mod m { enum E { A } } fn main() { m::E::A; }",
        &["enum `E` is private\n", "due to 1 previous error"],
    );
    // 途中のモジュールが見えない場合
    check(
        "mod m { mod n { pub fn f() {} } } fn main() { m::n::f(); }",
        &["module `n` is private\n", "due to 1 previous error"],
    );
    // 兄弟のモジュールや、その中のモジュールからも見えない
    check(
        "mod m { fn f() {} } mod n { mod o { fn g() { crate::m::f(); } } } fn main() {}",
        &["function `f` is private\n", "test.ad:1:46\n"],
    );
    // 内側のモジュールにあるものは、外側からは見えない
    check(
        "mod m { mod n { fn f() {} } fn g() { n::f(); } } fn main() {}",
        &["function `f` is private\n", "test.ad:1:38\n"],
    );
}

#[test]
fn private_member() {
    let m = "mod m { pub struct S { a: i32, pub b: i32 } impl S { pub fn new() -> S { S { a: 1, b: 2 } } fn f() {} fn g(&self) {} } }";
    check(
        &format!("fn main() {{ m::S::f(); }} {m}"),
        &[
            "associated function `f` is private\n",
            "due to 1 previous error",
        ],
    );
    check(
        &format!("fn main() {{ m::S::new().g(); }} {m}"),
        &["method `g` is private\n", "due to 1 previous error"],
    );
    check(
        &format!("fn main() {{ m::S::g(&m::S::new()); }} {m}"),
        &["associated function `g` is private\n"],
    );
    check(
        &format!("fn main() {{ println!(m::S::new().a); }} {m}"),
        &[
            "field `a` of struct `S` is private\n",
            "due to 1 previous error",
        ],
    );
    check(
        &format!("fn main() {{ let mut s = m::S::new(); s.a = 1; }} {m}"),
        &[
            "field `a` of struct `S` is private\n",
            "due to 1 previous error",
        ],
    );
    check(
        &format!("fn main() {{ let mut s = m::S::new(); s.a += 1; }} {m}"),
        &["field `a` of struct `S` is private\n"],
    );
    check(
        &format!("fn main() {{ let s = m::S {{ a: 1, b: 2 }}; }} {m}"),
        &[
            "field `a` of struct `S` is private\n",
            "test.ad:1:28\n",
            "due to 1 previous error",
        ],
    );
    // 別のモジュールに書いた`impl`の関数は、そのモジュールの中だけで使える
    check(
        "struct S {} mod m { impl super::S { fn f() {} } } fn main() { S::f(); }",
        &["associated function `f` is private\n"],
    );
    check(
        "mod n { pub struct S { a: i32 } } mod m { impl super::n::S { fn f(&self) -> i32 { self.a } } } fn main() {}",
        &["field `a` of struct `S` is private\n"],
    );
    // クロージャの中
    check(
        &format!("fn main() {{ let f = || println!(m::S::new().a); }} {m}"),
        &["field `a` of struct `S` is private\n"],
    );
}

#[test]
fn private_import() {
    check(
        "mod m { fn f() {} } use m::f; fn main() { f(); }",
        &[
            "function `f` is private\n",
            "test.ad:1:25\n",
            "due to 1 previous error",
        ],
    );
    check(
        "mod m { mod n { pub fn f() {} } } use m::n::f; fn main() {}",
        &["module `n` is private\n", "due to 1 previous error"],
    );
    // `*`では、見えるものだけを取り込む
    check(
        "mod m { fn f() {} pub fn g() {} } use m::*; fn main() { g(); f(); }",
        &[
            "error[E0201]",
            "`f`",
            "test.ad:1:62\n",
            "due to 1 previous error",
        ],
    );
    // `use`で取り込んだ名前も、`pub`を付けない場合は、取り込んだモジュールの中だけで使える
    check(
        "mod m { pub fn f() {} } mod n { use super::m::f; } fn main() { n::f(); }",
        &[
            "function import `f` is private\n",
            "due to 1 previous error",
        ],
    );
    check(
        "mod m { pub fn f() {} } mod n { use super::m; } use n::m; fn main() {}",
        &["module import `m` is private\n"],
    );
    check(
        "mod m { pub fn f() {} } mod n { use super::m::*; } fn main() { n::f(); }",
        &["function import `f` is private\n"],
    );
}

/// `pub use`で、元の名前よりも公開範囲を広げることはできない
#[test]
fn re_export() {
    check(
        "mod m { fn f() {} pub use self::f as g; } fn main() {}",
        &[
            "function `f` is private, and cannot be re-exported\n",
            "test.ad:1:27\n",
            "due to 1 previous error",
        ],
    );
    check(
        "mod m { pub mod n { pub(super) enum E { A } } pub use n::E::A; } fn main() {}",
        &["variant `A` is private, and cannot be re-exported\n"],
    );
    check(
        "mod m { mod n { pub(super) fn f() {} pub fn g() {} } pub use n::*; } fn main() { m::g(); m::f(); }",
        &[
            "function import `f` is private\n",
            "due to 1 previous error",
        ],
    );
    // 関数とモジュールの片方だけが見える場合は、見えるものだけを公開する
    check(
        "mod m { mod f { pub fn g() {} } pub fn f() {} pub use self::f as h; } fn main() { m::h(); m::h::g(); }",
        &["module import `h` is private\n", "due to 1 previous error"],
    );
}

#[test]
fn restricted() {
    check(
        "mod m { pub mod n { pub(super) fn f() {} } } fn main() { m::n::f(); }",
        &["function `f` is private\n"],
    );
    check(
        "mod m { pub mod n { pub(self) fn f() {} } fn g() { n::f(); } } fn main() {}",
        &["function `f` is private\n"],
    );
    check(
        "mod m { pub mod n { pub mod o { pub(in crate::m) fn f() {} } } } fn main() { m::n::o::f(); }",
        &["function `f` is private\n"],
    );
    check(
        "mod m { pub struct S { pub(self) a: i32 } impl S { pub(crate) fn new() -> S { S { a: 1 } } } } fn main() { m::S::new().a; }",
        &["field `a` of struct `S` is private\n"],
    );
    check(
        "pub(super) fn f() {} fn main() {}",
        &[
            "too many leading `super` keywords",
            "test.ad:1:5\n",
            "due to 1 previous error",
        ],
    );
    check(
        "mod m { pub(in crate::n) fn f() {} } mod n {} fn main() {}",
        &[
            "visibilities can only be restricted to ancestor modules\n",
            "test.ad:1:16\n",
            "due to 1 previous error",
        ],
    );
    check(
        "mod m { pub(crate::m) fn f() {} } fn main() {}",
        &["expected `crate`, `self`, `super` or `in`, found `crate::m`\n"],
    );
    check(
        "mod m { pub(m) fn f() {} } fn main() {}",
        &["expected `crate`, `self`, `super` or `in`, found `m`\n"],
    );
    check("pub() fn f() {} fn main() {}", &["error[E0101]", "`)`"]);
    check("pub(crate fn f() {} fn main() {}", &["unclosed delimiter"]);
}

#[test]
fn not_permitted() {
    check(
        "struct S {} pub impl S {} fn main() {}",
        &["`pub` is not permitted on `impl`\n", "test.ad:1:13\n"],
    );
    check(
        "#[link(name=\"A.dll\")] pub extern {} fn main() {}",
        &["`pub` is not permitted on `extern`\n"],
    );
    check(
        "#[link(name=\"A.dll\")] extern { pub(self) class C {} } fn main() {}",
        &["items in an extern block are always public\n"],
    );
    check("fn main() { pub let a = 1; }", &["`pub`"]);
    check("fn main() {} pub", &["error[E0101]"]);
    check("fn main() {} pub pub fn f() {}", &["error[E0101]", "`pub`"]);
    check("struct S { pub } fn main() {}", &["error[E0101]", "`}`"]);
    check(
        "struct S {} impl S { pub } fn main() {}",
        &["error[E0101]", "`fn`"],
    );
}

/// 見えないものを取り込む方法は表示しない
#[test]
fn suggestion() {
    check(
        "mod m { fn f() {} } mod n { pub fn f() {} } fn main() { f(); }",
        &["help: consider importing it: `use crate::n::f;`\n"],
    );
    let stderr = check(
        "mod m { fn f() {} mod n { pub fn f() {} } } fn main() { f(); }",
        &["error[E0201]"],
    );
    assert!(!stderr.contains("help:"), "{stderr}");
}
