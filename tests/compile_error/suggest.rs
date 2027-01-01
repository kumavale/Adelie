//! 見つからない名前の直し方の案内

use super::check;

/// `stmts`が、`error`というエラーと、`help`という案内になることを確認する
#[track_caller]
fn check_help(stmts: &str, error: &str, help: &str) {
    check_items("", stmts, error, help);
}

/// `items`は、`main`の外に書くもの
#[track_caller]
fn check_items(items: &str, stmts: &str, error: &str, help: &str) {
    let source = format!("{items}\nfn main() {{ {stmts} }}");
    let help = format!("= help: {help}\n");
    check(&source, &[error, &help, "due to 1 previous error"]);
}

/// 似ている名前がない場合や、使えない場合は、案内しない
#[track_caller]
fn check_no_help(items: &str, stmts: &str, error: &str) {
    let stderr = check(&format!("{items}\nfn main() {{ {stmts} }}"), &[error]);
    assert!(!stderr.contains("= help"), "{stderr}");
}

#[test]
fn similar_variable() {
    let error = "cannot find value `cuont` in this scope";
    let help = "there is a similar name: `count`";
    check_help("let count = 1; println!(cuont);", error, help);
    check_help("let mut count = 1; cuont = 2; count;", error, help);
    // クロージャの外側の変数と、引数
    check_help("let count = 1; let f = || cuont + 1; f();", error, help);
    check_help("let f = |count: i32| || cuont; f(1);", error, help);
    check_items(
        "const COUNT: i32 = 1;",
        "println!(CUONT);",
        "`CUONT`",
        "there is a similar name: `COUNT`",
    );
    // 使えなくなった変数
    check_no_help("", "{ let count = 1; println!(count); } cuont;", error);
    // 短い名前は、1文字違えば別の名前になる
    check_no_help("", "let x = 1; let y = x + z;", "cannot find value `z`");
    check_no_help("", "let red = 1; blue;", "cannot find value `blue`");
}

#[test]
fn similar_function() {
    let module = "mod inner { pub fn visible() {} fn hidden() {} }";
    let error = "cannot find function `visble` in this scope";
    let help = "there is a similar name: `visible`";
    check_items(module, "inner::visble();", error, help);
    check_items(&format!("{module} use inner::*;"), "visble();", error, help);
    check_items(
        &format!("{module} use inner::visible;"),
        "visble();",
        error,
        help,
    );
    check_items(
        module,
        "iner::visible();",
        "use of undeclared crate or module `iner`",
        "there is a similar name: `inner`",
    );
    check_no_help(module, "inner::hiden();", "cannot find function `hiden`");
    // 関数の中の関数と、関数が入っている変数
    let error = "cannot find function `cuont` in this scope";
    let help = "there is a similar name: `count`";
    check_help("cuont(); fn count() {}", error, help);
    check_help("let count = || 1; cuont();", error, help);
    check_no_help("", "let count = 1; cuont();", error);
    check_help(
        "Smoe(1);",
        "function `Smoe`",
        "there is a similar name: `Some`",
    );
}

#[test]
fn similar_type() {
    let items = "struct Point { x: i32 } mod inner { pub struct Line { x: i32 } } enum Color { Red, Blue(i32) }";
    let check = |stmts: &str, name: &str, help: &str| {
        let help = format!("there is a similar name: `{help}`");
        check_items(items, stmts, &format!("`{name}`"), &help);
    };
    check("let p: Pont;", "Pont", "Point");
    check("Pont { x: 1 };", "Pont", "Point");
    check("Pont(1);", "Pont", "Point");
    check("use System::Drawing::*; Siez { Width: 1 };", "Siez", "Size");
    check("let l: inner::Lien;", "Lien", "Line");
    check("let n: Optoin<i32>;", "Optoin", "Option");
    check("let s: strng;", "strng", "string");
    check("Color::Rde;", "Rde", "Red");
    check("Color::Bleu(1);", "Bleu", "Blue");
    check(
        "match Color::Red { Color::Rde => (), _ => () }",
        "Rde",
        "Red",
    );
    check("match Some(1) { Smoe(_) => (), _ => () }", "Smoe", "Some");
    check(
        "match Color::Red { Colr::Red => (), _ => () }",
        "Colr",
        "Color",
    );
    // パターンでは、変数や関数は使えない
    check(
        "let points = Point { x: 1 }; let Pozint { x } = points;",
        "Pozint",
        "Point",
    );
    // モジュールは、型として使えない
    check_no_help(items, "let l: Inner;", "`Inner`");
}

#[test]
fn similar_trait_and_import() {
    check_items(
        "trait Shape {} impl Shpae for i32 {}",
        "",
        "cannot find the trait `Shpae` in this scope",
        "there is a similar name: `Shape`",
    );
    check_items(
        "trait Shape { fn area(&self); }",
        "Shape::aera(&1);",
        "could not find `aera` in the trait `Shape`",
        "there is a similar name: `area`",
    );
    // .NETのクラスは、トレイトとしては使えない
    check_no_help(
        "impl Convert for i32 {}",
        "",
        "cannot find the trait `Convert` in this scope",
    );
    for (path, name) in [
        ("std::colections::HashMap", "collections"),
        ("std::collections::HashMpa", "HashMap"),
        ("std::process::exti", "exit"),
        ("System::Consle", "Console"),
        ("System::Environment::SpecialFoldr", "SpecialFolder"),
        ("std::colections::*", "collections"),
        ("Optoin::*", "Option"),
    ] {
        check_items(
            &format!("use {path};"),
            "",
            &format!("unresolved import `{}`", path.trim_end_matches("::*")),
            &format!("there is a similar name: `{name}`"),
        );
    }
}

#[test]
fn similar_member() {
    let items = "mod inner {
            pub struct S { pub count: i32, hidden: i32 }
            impl S {
                pub fn new() -> S { let s = S { count: 1, hidden: 1 }; s.secret(s.hidden); s }
                pub fn update(&self) {}
                fn secret(&self, x: i32) { println!(x); }
            }
        }
        use inner::S;";
    let check = |stmts: &str, error: &str, help: &str| {
        check_items(
            items,
            stmts,
            error,
            &format!("there is a similar name: `{help}`"),
        );
    };
    check("S::new().cuont;", "no field `cuont`", "count");
    check("S::new().updaet();", "no method named `updaet`", "update");
    check("S::nwe();", "no method named `nwe`", "new");
    check("Vec::from([1]).psuh(1);", "no method named `psuh`", "push");
    check("Vec::form([1]);", "`form`", "from");
    check(
        "[1].iter().mpa(|x: i32| x);",
        "no method named `mpa`",
        "map",
    );
    check_no_help(items, "S::new().hiden;", "no field `hiden`");
    check_no_help(items, "S::new().secert(1);", "no method named `secert`");
    // `Shape`を取り込んでいない場合は、使えない
    let shape = "mod inner { pub trait Shape { fn area(&self) -> i32; }
        impl Shape for i32 { fn area(&self) -> i32 { *self } } }";
    check_no_help(shape, "1.aera();", "no method named `aera`");
}

#[test]
fn members_of_other_languages() {
    for (stmt, help) in [
        ("\"a\".length();", "use `len()` instead"),
        ("\"a\".lenght();", "use `len()` instead"),
        ("\"a\".Length;", "use `len()` instead"),
        ("\"a\".substring(1);", "use `get(..)` instead"),
        ("Vec::from([1]).size();", "use `len()` instead"),
        ("Vec::from([1]).Count;", "use `len()` instead"),
        ("Vec::from([1]).add(1);", "use `push(..)` instead"),
        ("[1].length;", "use `len()` instead"),
        ("[1].iter().Select(|x: i32| x);", "use `map(..)` instead"),
        ("\"a\".len;", "to call the method, write `len()`"),
        (
            "let mut s = \"a\"; s.push_str(\"b\");",
            "a string cannot be changed, so use `+=` to add to it",
        ),
        ("Vec::from([1]).sort_unstable();", "use `sort()` instead"),
        (
            "(0..<3).SelectMany(|x| 0..<x);",
            "use `flat_map(..)` instead",
        ),
        ("(0..<3).len();", "use `count()` instead"),
    ] {
        check_help(stmt, "error[E0202]: ", help);
    }
    // 同じ意味のメソッドがない型
    check_no_help("", "Some(1).length();", "no method named `length`");
}

/// 同じ意味のメソッドはないが、別の書き方ができるもの
#[test]
fn other_ways() {
    for (stmts, name, help) in [
        (
            "(0..<3).for_each(|x| println!(x));",
            "for_each",
            "use `for` instead: `for x in items { .. }`",
        ),
        (
            "(0..<3).nth(1);",
            "nth",
            "write `.skip(n).next()` to get the `n`-th value",
        ),
        (
            "let v = Vec::from([1]); v.iter().product();",
            "product",
            "write `.fold(1, |x, y| x * y)` to multiply all values",
        ),
        (
            "let mut v = Vec::from([1]); v.iter_mut();",
            "iter_mut",
            "write `for x in &mut v { .. }` to change the elements",
        ),
        (
            "Vec::from([1]).rev();",
            "rev",
            "write `.iter().rev()` or `.into_iter().rev()`",
        ),
        (
            "[1].peekable();",
            "peekable",
            "keep the next value in a variable: `let mut next = items.next();`",
        ),
        (
            "Vec::from([1]).to_string();",
            "to_string",
            "use `format!(\"{x:?}\")` or `.join(\", \")` to convert the elements to a string",
        ),
        (
            "\"a\".to_owned();",
            "to_owned",
            "a `string` can be used as it is, so remove the call",
        ),
        (
            "\"1\".to_i64();",
            "to_i64",
            "write `x.parse::<i64>()`, which returns a `Result`",
        ),
        (
            "1.toFloat();",
            "toFloat",
            "write `x as f64` to convert the value",
        ),
        (
            "1.5.to_int();",
            "to_int",
            "write `x as i32` to convert the value",
        ),
        (
            "2.sqrt();",
            "sqrt",
            "convert the integer first: `(x as f64).sqrt()`",
        ),
    ] {
        check_help(
            stmts,
            &format!("no method named `{name}` found for type"),
            help,
        );
    }
}

/// 標準ライブラリの中だけで使うメソッドは、表示しない
#[test]
fn private_methods_of_std() {
    for (call, help) in [
        ("m.add(1, 2)", "use `insert(..)` instead"),
        (
            "m.find(|x| true)",
            "use `.iter()` to get the iterator over the items",
        ),
    ] {
        check_items(
            "use std::collections::HashMap;",
            &format!("let mut m = HashMap::from([(1, 2)]); {call};"),
            "no method named `",
            help,
        );
    }
}

#[test]
fn types_of_other_languages() {
    for (name, ty) in [
        ("int", "i32"),
        ("usize", "i32"),
        ("long", "i64"),
        ("double", "f64"),
        ("String", "string"),
        ("str", "string"),
        ("Int32", "i32"),
        ("List<i32>", "Vec"),
    ] {
        check_help(
            &format!("let x: {name};"),
            "cannot find struct, variant or union type",
            &format!("use `{ty}` instead"),
        );
    }
    for stmt in ["String::from(\"a\");", "String::new();"] {
        check_help(
            stmt,
            "use of undeclared crate or module `String`",
            "write only the literal: the type of `\"a\"` is `string`",
        );
    }
    // .NETの関数を使う場合は、取り込む
    check_help(
        "String::Join(\",\", \"a\");",
        "use of undeclared crate or module `String`",
        "consider importing it: `use System::String;`",
    );
    // 同じ名前の型を定義した場合は、それを使う
    check(
        "struct List { x: i32 } fn main() { let l: List = 1; }",
        &["expected `List`, found `{integer}`"],
    );
}

#[test]
fn values_of_other_languages() {
    let null = "there is no null: use `Option`, and write `None` if there is no value";
    check_help("let x = null;", "cannot find value `null`", null);
    check_help("let x = True;", "cannot find value `True`", "write `true`");
    let items = |body: &str| {
        format!(
            "struct S {{ count: i32 }}
            impl S {{ fn get(&self) -> i32 {{ self.count }} fn f(&self) -> i32 {{ {body} }} }}"
        )
    };
    for (body, help) in [
        ("this.count", "write `self`"),
        ("count", "to use the field, write `self.count`"),
        (
            "let f = || count; f()",
            "to use the field, write `self.count`",
        ),
        // `std::http::get`を取り込む案内よりも優先する
        ("get()", "to call the method, write `self.get()`"),
    ] {
        check_items(&items(body), "S { count: 1 }.f();", "in this scope", help);
    }
    // `self`がない関数
    check_no_help(
        "struct S { count: i32 } impl S { fn f() -> i32 { count } }",
        "S { count: S::f() };",
        "cannot find value `count`",
    );
}

#[test]
fn unknown_macros() {
    let check = |stmt: &str, name: &str, help: &str| {
        let error = format!("cannot find macro `{name}` in this scope");
        check_help(stmt, &error, help);
    };
    let vec = "use `Vec::from([..])` or `Vec::new()`";
    check("let v = vec![1, 2];", "vec", vec);
    check("let v = vec![Foo::new(); 3];", "vec", vec);
    check("let v = vec!{};", "vec", vec);
    check(
        "prntln!(\"{}\", a b);",
        "prntln",
        "there is a similar name: `println!`",
    );
    check("todo!();", "todo", "use `panic!(..)` instead");
    // 括弧の中は、式ではないこともある
    check_no_help("", "foo! { a => [b c], (d) }", "cannot find macro `foo`");
}

#[test]
fn new_and_var() {
    check_help(
        "let d = new System::DateTime(2026, 1, 1);",
        "`new` is not used to create an object",
        "remove `new`, and write only the type and the arguments",
    );
    check_help(
        "var x = 1;",
        "`var` is not used to declare a variable",
        "write `let`, or `let mut` if the value changes",
    );
}

#[test]
fn constructors_of_dotnet() {
    let error = "no method named `new` found for type";
    check_help(
        "System::DateTime::new(2026, 1, 1);",
        error,
        "write `System::DateTime(..)` to create the object",
    );
    check_help(
        "System::Text::StringBuilder::new();",
        error,
        "write `System::Text::StringBuilder()` to create the object",
    );
    // 引数の数が同じコンストラクタがない
    check_no_help("", "System::DateTime::new(1, 2, 3, 4, 5);", error);
    check_no_help("", "System::Math::new();", error);
    check_items(
        "struct Point { x: i32 }",
        "Point::new(1);",
        error,
        "write the names of its fields: `Point { .. }`",
    );
}

#[test]
fn properties_of_dotnet() {
    let uses = "use System::{Console, DateTime, Text::StringBuilder};";
    for (stmt, help) in [
        (
            "DateTime::Now;",
            "call `DateTime::get_Now()` to read the property",
        ),
        (
            "DateTime::Now();",
            "call `DateTime::get_Now()` to read the property",
        ),
        (
            "DateTime(2026, 1, 1).Year;",
            "call `get_Year()` to read the property",
        ),
        (
            "DateTime(2026, 1, 1).Year();",
            "call `get_Year()` to read the property",
        ),
        (
            "DateTime(2026, 1, 1).Yaer;",
            "call `get_Year()` to read the property",
        ),
        (
            "Console::Title = \"a\";",
            "call `Console::set_Title(..)` to change the property",
        ),
        (
            "StringBuilder().Capacity = 1;",
            "call `set_Capacity(..)` to change the property",
        ),
        (
            "let mut d = DateTime(2026, 1, 1); d.Year = 1;",
            "the property `Year` is read-only",
        ),
        (
            "Console::WritLine(\"a\");",
            "there is a similar name: `WriteLine`",
        ),
        (
            "StringBuilder().Apend(\"a\");",
            "there is a similar name: `Append`",
        ),
    ] {
        check_items(uses, stmt, "error[E0", help);
    }
    // 値が必要なプロパティ
    check_no_help(uses, "DateTime::Year;", "cannot find value `Year`");
    let info = "System::Text::Json::Serialization::Metadata::JsonPropertyInfoValues";
    check_help(
        &format!("let v = {info}::<i32>(); v.IsPublic = true;"),
        "no field `IsPublic`",
        "write it in `{ }` when the object is created: `JsonPropertyInfoValues<i32> { IsPublic: .. }`",
    );
}

#[test]
#[cfg_attr(not(windows), ignore = "Windows Forms is available only on Windows")]
fn events_of_windows_forms() {
    let help = "`Click` is an event: call `add_Click(..)` to add a function to it, and `remove_Click(..)` to remove it";
    for stmt in [
        "button.Click += || ();",
        "button.Click -= f;",
        "button.Clik;",
    ] {
        check_items(
            "use System::Windows::Forms::*; fn f() {}",
            &format!("let button = Button(); {stmt}"),
            "no field `Cli",
            help,
        );
    }
    check_help(
        "System::Windows::Forms::Button::new();",
        "no method named `new` found for type `Button`",
        "write `System::Windows::Forms::Button()` to create the object",
    );
}
