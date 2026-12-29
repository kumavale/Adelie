//! `System.IDisposable`を実装している.NETのクラスの値の所有権

use super::check;

const HEADER: &str = concat!(
    "use System::IO::{MemoryStream, Stream, StreamWriter}; use System::Object; ",
    "struct Pair { a: MemoryStream, b: MemoryStream } ",
    "impl Pair { fn set(&mut self) { self.a = new(); } fn get(&self) {} } ",
    "struct Log { a: MemoryStream } impl Drop for Log { fn drop(&mut self) {} } ",
    "fn new() -> MemoryStream { MemoryStream::.ctor() } ",
    "fn pair() -> Pair { Pair { a: new(), b: new() } } ",
    "fn own(_x: MemoryStream) {} fn share(_x: Shared<MemoryStream>) {} fn lend(_x: &MemoryStream) {}",
);

fn check_main(main: &str, expects: &[&str]) {
    let source = format!("{HEADER}\nfn main() {{\n{main}\n}}");
    check(&source, expects);
}

/// 移動した値は使えない
#[test]
fn use_of_moved_value() {
    for main in [
        "let x = new(); let y = x;\nx.Flush(); y.Flush();",
        "let x = new(); own(x);\nx.Flush();",
        "let x = new(); let y = Shared::leak(x);\nx.Flush(); y.Flush();",
        "let x = new(); let y = x as Stream;\nx.Flush(); y.Flush();",
    ] {
        check_main(
            main,
            &[
                "use of moved value: `x`",
                "test.ad:4:1\n",
                "due to 1 previous error",
            ],
        );
    }
}

/// .NETに渡した値は、移動できない
#[test]
fn move_after_hand_over() {
    check_main(
        "let x = new(); let w = StreamWriter::.ctor(x); w.Flush();\nown(x);",
        &[
            "cannot move `x`, because its ownership was passed to .NET",
            "test.ad:4:5\n",
            "use `Shared::new(&x)` to refer to the value without owning it",
            "due to 1 previous error",
        ],
    );
    check_main(
        "let x = pair(); new().CopyTo(x.a);\ndrop(x);",
        &[
            "cannot move `x`, because the ownership of `x.a` was passed to .NET",
            "test.ad:4:6\n",
            "write `&x.a` when passing it to .NET, to keep the ownership",
            "due to 1 previous error",
        ],
    );
    // 途中の分岐や、ループの前の回で渡した場合
    check_main(
        "let x = new(); if x.get_CanRead() { new().CopyTo(x); }\nown(x);",
        &["cannot move `x`", "test.ad:4:5\n"],
    );
    check_main(
        "let x = new(); for i in 0..<2 { if i == 1 {\nown(x); return; } new().CopyTo(x); }",
        &["cannot move `x`", "test.ad:4:5\n"],
    );
    check_main(
        "let x = Some(new()); if let Some(y) = x { new().CopyTo(y);\nown(y); }",
        &["cannot move `y`", "test.ad:4:5\n"],
    );
}

/// 中の値を入れ替えられる参照を作ると、.NETが使っている値を破棄してしまう
#[test]
fn mutable_borrow_after_hand_over() {
    for (action, column) in [("x.set();", 1), ("let y = &mut x; y.get();", 14)] {
        check_main(
            &format!("let mut x = pair(); new().CopyTo(x.a);\n{action}"),
            &[
                "cannot borrow `x` as mutable, because the ownership of `x.a` was passed to .NET",
                &format!("test.ad:4:{column}\n"),
                "write `&x.a` when passing it to .NET, to keep the ownership",
                "due to 1 previous error",
            ],
        );
    }
    check(
        &format!(
            "{HEADER}\nfn main() {{ let mut x = new(); new().CopyTo(x); std::mem::swap(&mut x, &mut new()); }}"
        ),
        &["cannot borrow `x` as mutable, because its ownership was passed to .NET"],
    );
}

/// クロージャは、値を渡した後でも呼び出せる
#[test]
fn closures_after_hand_over() {
    let message = "because its ownership was passed to .NET";
    for main in [
        "let mut x = new(); let f = || {\nx = new(); }; f(); new().CopyTo(x);",
        "let mut x = new(); new().CopyTo(x); let f = || {\nx = new(); }; f();",
        "let mut x = new(); let f = || { let g = || {\nx = new(); }; g(); }; f(); new().CopyTo(x);",
    ] {
        check_main(
            main,
            &[
                &format!("cannot assign to `x` in a closure, {message}"),
                "test.ad:4:1\n",
                "due to 1 previous error",
            ],
        );
    }
    check_main(
        "let mut x = pair(); let f = || {\nx.set(); }; f(); new().CopyTo(x.a); new().CopyTo(x.b);",
        &[
            "cannot borrow `x` as mutable, because the ownership of `x.a` was passed to .NET",
            "test.ad:4:1\n",
            "due to 1 previous error",
        ],
    );
}

/// 所有権を渡せない場所にある値は、参照を渡す
#[test]
fn hand_over_from_borrowed() {
    let help = |name: &str| format!("write `{name}` to pass it without the ownership");
    for (setup, place, name, reason, help) in [
        (
            "let y = pair(); let x = &y;",
            "x.a",
            "x.a",
            "because it is in a reference",
            help("&x.a"),
        ),
        (
            "let y = new(); let x = &y;",
            "*x",
            "*x",
            "because it is in a reference",
            help("x"),
        ),
        (
            "let mut x = Vec::new(); x.push(new());",
            "x[0]",
            "x[..]",
            "because it is in `Vec`",
            help("&x[..]"),
        ),
        (
            "let x = [new()];",
            "x[0]",
            "x[..]",
            "because it is in an array",
            help("&x[..]"),
        ),
        (
            "let x = Log { a: new() };",
            "x.a",
            "x.a",
            "because `Log` implements `Drop`",
            help("&x.a"),
        ),
    ] {
        check_main(
            &format!("{setup}\nnew().CopyTo({place});"),
            &[
                &format!("cannot pass the ownership of `{name}` to .NET, {reason}"),
                "test.ad:4:1",
                &help,
                "due to 1 previous error",
            ],
        );
    }
    check_main(
        "let x = new(); let f = || {\nnew().CopyTo(x); }; f();",
        &[
            "cannot pass the ownership of `x` to .NET, because the closure may be called more than once",
            "test.ad:4:14\n",
            &help("&x"),
            "due to 1 previous error",
        ],
    );
}

/// 所有している値と、所有していない値は、別の型
#[test]
fn mismatched_ownership() {
    let help = "use `Shared::new(&x)` to refer to the value without owning it, or `Shared::leak(x)` to give up the ownership";
    let not_owned = "the value is not owned by this program. If it is not necessary to own it, write the type `Shared<Stream>`";
    for (main, expect, actual, help) in [
        (
            "share(new());",
            "Shared<MemoryStream>",
            "MemoryStream",
            help,
        ),
        (
            "let x = new(); share(&x);",
            "Shared<MemoryStream>",
            "&MemoryStream",
            help,
        ),
        (
            "let x: Shared<MemoryStream> = new(); x.Flush();",
            "Shared<MemoryStream>",
            "MemoryStream",
            help,
        ),
        (
            "let x: Stream = StreamWriter::.ctor(new()).get_BaseStream(); x.Flush();",
            "Stream",
            "Shared<Stream>",
            not_owned,
        ),
        (
            "let x: Object = new(); x.ToString();",
            "Object",
            "MemoryStream",
            "use `x as System::Object` to refer to the value without owning it",
        ),
    ] {
        check_main(
            main,
            &[
                &format!("expected `{expect}`, found `{actual}`"),
                help,
                "test.ad:3:",
                "due to 1 previous error",
            ],
        );
    }
    // 継承元の型の変数に、別の型の値を入れられてしまう
    check(
        "fn f(x: &mut System::Object) { *x = 1 as System::Object; }\nfn main() { let mut x = System::Text::StringBuilder::.ctor(); f(&mut x); }",
        &[
            "expected `&mut Object`, found `&mut StringBuilder`",
            "test.ad:2:65\n",
        ],
    );
}

#[test]
fn shared() {
    let not_disposable =
        "cannot be used in `Shared`, because it is not a .NET class that implements `IDisposable`";
    for (ty, help) in [
        ("i32", None),
        ("System::Text::StringBuilder", Some("StringBuilder")),
        ("System::IDisposable", Some("IDisposable")),
    ] {
        let name = ty.rsplit("::").next().unwrap();
        let help = help.map(|name| format!("write `{name}` instead"));
        check(
            &format!("struct S {{ x: Shared<{ty}> }} fn main() {{}}"),
            &[
                &format!("`{name}` {not_disposable}"),
                help.as_deref().unwrap_or("test.ad:1:15\n"),
                "due to 1 previous error",
            ],
        );
    }
    check(
        "fn f<T>(_x: Shared<T>) {} fn main() {}",
        &[&format!("`T` {not_disposable}"), "test.ad:1:13\n"],
    );
    for (value, expect, found, help) in [
        (
            "Shared::new(new())",
            "a reference to a value",
            "MemoryStream",
            "write `Shared::new(&x)`, or `Shared::leak(x)` to give up the ownership",
        ),
        (
            "Shared::leak(&new())",
            "a value",
            "&MemoryStream",
            "it takes the ownership of the value",
        ),
        (
            "Shared::new(&Shared::leak(new()))",
            "a reference to a value",
            "&Shared<MemoryStream>",
            "the type is already `Shared<MemoryStream>`, so use the value as it is",
        ),
        (
            "Shared::new(&1)",
            "a reference to a value",
            "&{integer}",
            "",
        ),
    ] {
        let name = value.split('(').next().unwrap();
        check_main(
            &format!("{value};"),
            &[
                &format!(
                    "`{name}` takes {expect} of a .NET class that implements `IDisposable`, found `{found}`"
                ),
                help,
                "due to 1 previous error",
            ],
        );
    }
    check_main(
        "Shared::make();",
        &["no method named `make` found for type `Shared`"],
    );
    check_main("Shared::new();", &["test.ad:3:1\n"]);
}

/// 渡しても、`Dispose`を呼び出せなくなる値
#[test]
fn containers() {
    check_main(
        "let mut x = Vec::new(); x.push(new());\nSystem::Collections::ArrayList::.ctor(x);",
        &[
            "cannot pass a value of type `Vec<MemoryStream>` to .NET, because its `Dispose` would not be called",
            "test.ad:4:39\n",
            "due to 1 previous error",
        ],
    );
    // .NETのジェネリックは、値を複製して返すことがある
    let message = |name: &str| {
        format!(
            "cannot use `MemoryStream` in `{name}` of .NET, because .NET does not know when to call its `Dispose`"
        )
    };
    for (expr, name) in [
        ("System::Linq::Enumerable::First(&v)", "First"),
        ("System::Linq::Enumerable::Select(&v, |x| 1)", "Select"),
        ("System::Lazy::.ctor(|| new())", "Lazy"),
    ] {
        check_main(
            &format!("let mut v = Vec::new(); v.push(new());\n{expr};"),
            &[
                &message(name),
                "test.ad:4:1\n",
                "use values of the type `Shared<MemoryStream>`, or a `for` loop",
                "due to 1 previous error",
            ],
        );
    }
}

/// `Shared`ではなく、書いた型の名前で説明する
#[test]
fn members() {
    let no_method = |name: &str| format!("no method named `{name}` found for type `MemoryStream`");
    check_main(
        "new().size();",
        &[&no_method("size"), "due to 1 previous error"],
    );
    check_main(
        "new().clone();",
        &[&no_method("clone"), "due to 1 previous error"],
    );
    check_main(
        "new().drop();",
        &[
            &no_method("drop"),
            "write `drop(x)` to dispose of the value early",
        ],
    );
    check_main("new().size;", &["no field `size` on type `MemoryStream`"]);
    check_main(
        "Stream::.ctor();",
        &["cannot create an instance of `Stream`, because it is abstract or static"],
    );
    check_main(
        "MemoryStream::.ctor(\"\", \"\");",
        &["no overload of `.ctor`"],
    );
    check(
        "impl Drop for System::IO::MemoryStream { fn drop(&mut self) {} } fn main() {}",
        &["cannot implement `Drop` for `MemoryStream`"],
    );
}
