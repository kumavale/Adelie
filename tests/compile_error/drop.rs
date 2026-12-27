use super::check;

const HEADER: &str = concat!(
    "struct L { id: i32, v: Vec<i32> } ",
    "impl Drop for L { fn drop(&mut self) { println!(self.id); } } ",
    "impl L { fn id(&self) -> &i32 { &self.id } } ",
    "fn new() -> L { L { id: 1, v: Vec::new() } } ",
    "enum E { A(L), B(Vec<i32>) } impl Drop for E { fn drop(&mut self) {} }",
);

fn check_main(main: &str, expects: &[&str]) {
    let source = format!("{HEADER}\nfn main() {{\n{main}\n}}");
    check(&source, expects);
}

/// `drop`メソッドは、値を使い終わった時にだけ呼び出される
#[test]
fn explicit_call() {
    let message = "cannot call `drop` of the trait `Drop` directly";
    let help = "Use the function `drop(x)` to drop the value earlier";
    for (call, position) in [
        ("a.drop();", "test.ad:4:3\n"),
        ("Drop::drop(&mut a);", "test.ad:4:1\n"),
        ("L::drop(&mut a);", "test.ad:4:1\n"),
        ("let mut b = &mut a; b.drop();", "test.ad:4:23\n"),
    ] {
        let main = format!("let mut a = new();\n{call}");
        check_main(&main, &[message, help, position, "due to 1 previous error"]);
    }
    check(
        "fn f<T: Drop>(mut x: T) { x.drop(); } fn main() {}",
        &[message, "test.ad:1:29\n"],
    );
}

/// `drop(x)`で移動した値は、もう使えない
#[test]
fn use_after_drop() {
    check_main(
        "let a = new(); drop(a);\nprintln!(a.id);",
        &["use of moved value", "test.ad:4:10\n"],
    );
}

/// `drop`で使う値なので、一部だけを移動できない
#[test]
fn move_out() {
    let message =
        "cannot move a value of type `Vec<i32>` out of `L`, because `L` implements `Drop`";
    for (main, position) in [
        ("let a = new();\nlet v = a.v;", "test.ad:4:11\n"),
        ("let a = 0;\nlet v = new().v;", "test.ad:4:15\n"),
        ("let a = (new(), 1);\nlet v = a.0.v;", "test.ad:4:13\n"),
        ("let a = Box::new(new());\nlet v = a.v;", "test.ad:4:11\n"),
        ("let a = new();\nlet L { v, .. } = a;", "test.ad:4:5\n"),
        ("let a = 0;\nlet L { v, .. } = new();", "test.ad:4:5\n"),
        (
            "let a = 0;\nmatch new() { L { v, .. } => () }",
            "test.ad:4:15\n",
        ),
    ] {
        check_main(main, &[message, position, "`std::mem::replace`"]);
    }
    check_main(
        "match E::B(Vec::new()) {\nE::A(l) => (), E::B(v) => () }",
        &[
            "cannot move a value of type `L` out of `E`, because `E` implements `Drop`",
            "cannot move a value of type `Vec<i32>` out of `E`, because `E` implements `Drop`",
            "test.ad:4:1\n",
            "test.ad:4:16\n",
        ],
    );
    // 参照と、コピーする値は使える
    check_main(
        "let a = new(); let L { id, .. } = a; let v = &a.v; println!(id + a.id + v.len());\nlet x: i32 = \"\";",
        &["test.ad:4:", "due to 1 previous error"],
    );
}

/// 一時的な値は、文の終わりで後始末するので、その参照は残せない
#[test]
fn temporaries() {
    let message = "the temporary value does not live long enough";
    check_main(
        "let id = new().id();\nprintln!(*id);",
        &[
            message,
            "test.ad:3:16\n",
            "store the value in a variable first",
        ],
    );
    check_main(
        "let mut id = &0;\nid = new().id();\nprintln!(*id);",
        &[message, "test.ad:4:12\n"],
    );
    check_main(
        "let id = { new().id() };\nprintln!(*id);",
        &[message, "test.ad:3:18\n"],
    );
}

/// `Drop`を実装できる型
#[test]
fn implementation() {
    let cannot = |ty: &str| format!("cannot implement `Drop` for `{ty}`");
    for (ty, item) in [
        ("i32", ""),
        ("C", "enum C { Red, Green }"),
        ("(i32, i32)", ""),
        ("Vec<i32>", ""),
        ("StringBuilder", "use System::Text::StringBuilder;"),
    ] {
        check(
            &format!("impl Drop for {ty} {{\nfn drop(&mut self) {{}} }} {item} fn main() {{}}"),
            &[&cannot(ty), "test.ad:1:6\n"],
        );
    }
    let all = "`Drop` must be implemented for all generic arguments of the type";
    for item in [
        "impl Drop for S<i32, i32>",
        "impl<T> Drop for S<T, i32>",
        "impl<T> Drop for S<T, T>",
        "impl<T: Copy, U> Drop for S<T, U>",
        "impl<T, U> Drop for S<T, U> where U: Display",
    ] {
        check(
            &format!(
                "struct S<T, U> {{ t: T, u: U }}\n{item} {{ fn drop(&mut self) {{}} }} fn main() {{}}"
            ),
            &[all, "write `impl<T> Drop for S<T>`, without any bounds"],
        );
    }
    check(
        "#[derive(Copy)] struct S {}\nimpl Drop for S { fn drop(&mut self) {} } fn main() {}",
        &[
            "cannot implement `Drop` for `S`, because it implements `Copy`",
            "test.ad:2:6\n",
        ],
    );
    for item in [
        "#[derive(Copy)] struct S<T> { x: T }",
        "#[derive(Copy)] enum S<T> { A(T), B }",
        "struct S<T> { x: T } impl<T: Copy> Copy for S<T> {}",
        "struct S<T> { x: T } impl Copy for S<i32> {}",
    ] {
        check(
            &format!("{item}\nimpl<T> Drop for S<T> {{ fn drop(&mut self) {{}} }} fn main() {{}}"),
            &[
                "cannot implement `Drop` for `S<T>`, because it implements `Copy`",
                "test.ad:2:9\n",
            ],
        );
    }
    check(
        "#[derive(Copy)] struct S { l: L } struct L {}\nimpl Drop for L { fn drop(&mut self) {} } fn main() {}",
        &["`Copy`", "test.ad:1:10\n"],
    );
    check(
        "#[derive(Drop)] struct S {} fn main() {}",
        &["the trait `Drop` cannot be derived", "test.ad:1:10\n"],
    );
}

/// クロージャが参照する変数は、いつまで使うのか分からない
#[test]
fn closure() {
    let message = |name: &str, ty: &str| {
        format!("cannot use `{name}` in a closure, because the type `{ty}` needs `Drop`")
    };
    check_main(
        "let a = new();\nlet f = || a.id; println!(f());",
        &[&message("a", "L"), "test.ad:3:5\n"],
    );
    check_main(
        "let a = Some((new(), true));\nlet f = || a.is_some(); println!(f());",
        &[&message("a", "Option<(L, bool)>"), "test.ad:3:5\n"],
    );
    // 型引数は、`Drop`が必要な型になる可能性がある
    let message = |name: &str, param: &str| {
        format!(
            "cannot use `{name}` in a closure, because `{param}` may be a type that needs `Drop`"
        )
    };
    for (func, name, param, position) in [
        (
            "fn f<T>(x: T) {\nlet g = || x.ToString(); g(); }",
            "x",
            "T",
            "test.ad:2:12\n",
        ),
        (
            "fn f<T, U: Copy>(x: T, y: U) {\nlet v = [(y, Some(x))]; let g = || v.len(); g(); }",
            "v",
            "T",
            "test.ad:2:5\n",
        ),
        (
            "fn f<T: Clone>(x: &T) -> fn() -> string {\nlet y = x.clone(); || (|| y.ToString())() }",
            "y",
            "T",
            "test.ad:2:5\n",
        ),
        (
            "fn f<T>(x: T) {\nlet v = (x, System::IO::MemoryStream::.ctor()); let g = || v.1.Flush(); g(); }",
            "v",
            "T",
            "test.ad:2:5\n",
        ),
    ] {
        check(
            &format!("{func} fn main() {{}}"),
            &[
                &message(name, param),
                position,
                &format!("add a bound to the generic parameter: `{param}: Copy`"),
                "due to 1 previous error",
            ],
        );
    }
}

/// .NETに渡した値は、いつ使い終わるのか分からない
#[test]
fn foreign() {
    let message = |ty: &str| {
        format!(
            "cannot pass a value of type `{ty}` to .NET, because its `Drop` would not be called"
        )
    };
    check_main(
        "System::Console::WriteLine(new());",
        &[&message("L"), "test.ad:3:28\n"],
    );
    check_main(
        "let a = new() as System::Object;",
        &[&message("L"), "test.ad:3:9\n"],
    );
    check_main(
        "let mut a = Vec::new(); a.push(new());\nSystem::GC::KeepAlive(a);",
        &[&message("Vec<L>"), "test.ad:4:23\n"],
    );
}

/// 値の後始末をしない.NETのメソッドで、`Vec`の値を取り除いたり、複製したりできない
#[test]
fn vec_methods() {
    let message = |name: &str| {
        format!(
            "cannot call the .NET method `{name}` of `Vec<L>`, because it does not call `Drop` of the items"
        )
    };
    for (call, name) in [
        ("a.Clear()", "Clear"),
        ("a.RemoveAt(0)", "RemoveAt"),
        ("a.get_Item(0)", "get_Item"),
        ("a.ToArray()", "ToArray"),
    ] {
        check_main(
            &format!("let mut a = Vec::new(); a.push(new());\n{call};"),
            &[
                &message(name),
                "test.ad:4:3\n",
                "use `remove`, `truncate`, `clear`",
            ],
        );
    }
    check(
        "fn main() { let mut v = Vec::new(); v.push(1);\nv.insert(\"a\", 1); v.truncate(\"b\"); }",
        &[
            "test.ad:2:10\n",
            "test.ad:2:30\n",
            "due to 2 previous errors",
        ],
    );
    check(
        "fn main() { let mut v = Vec::new(); v.push(1);\nv.insert(1); v.remove(); v.clear(1); }",
        &["this function takes 2 arguments but 1 argument was supplied"],
    );
    check(
        "fn main() { let mut v = Vec::new(); v.push(1); let a = &v[0];\nv.clear(); println!(*a); }",
        &[
            "cannot borrow `v` as mutable because it is already borrowed",
            "test.ad:2:3\n",
        ],
    );
}

/// .NETが値を複製すると、同じ値の`drop`を何度も呼び出してしまう
#[test]
fn foreign_generics() {
    for (expr, name, ty) in [
        ("System::Linq::Enumerable::First(&v)", "First", "L"),
        (
            "System::Linq::Enumerable::Select(&[1], |x| new())",
            "Select",
            "L",
        ),
        ("System::Lazy::.ctor(|| (true, new()))", "Lazy", "(bool, L)"),
        (
            "System::Collections::Generic::Dictionary::<string, L>::.ctor()",
            "Dictionary",
            "L",
        ),
    ] {
        check_main(
            &format!("let mut v = Vec::new(); v.push(new());\n{expr};"),
            &[
                &format!(
                    "cannot use `{ty}` in `{name}` of .NET, because .NET does not know when to call its `Drop`"
                ),
                "test.ad:4:1\n",
                "use a `for` loop, or only the values that .NET needs",
                "due to 1 previous error",
            ],
        );
    }
    check_main(
        "let mut v = Vec::new(); v.push(new());\nlet a = System::Collections::ArrayList::.ctor(&v);\na.get_Item(0) as L;",
        &[
            "cannot take a value of type `L` out of a .NET object, because its `Drop` would be called more than once",
            "test.ad:5:1\n",
        ],
    );
}

/// 型引数は、`Copy`を実装していなければ、`Drop`が必要な型になる可能性がある
#[test]
fn foreign_type_params() {
    const DICTIONARY: &str = "System::Collections::Generic::Dictionary";
    let use_in = |ty: &str, name: &str| format!("use `{ty}` in `{name}` of .NET");
    for (func, param, action, position) in [
        (
            "fn f<T>(v: &Vec<T>) -> T {\nSystem::Linq::Enumerable::First(v) }".to_string(),
            "T",
            use_in("T", "First"),
            "test.ad:2:1\n",
        ),
        (
            format!("fn f<K, U, V: Copy>() {{\n{DICTIONARY}::<string, (V, fn(U) -> V, Option<K>)>::.ctor(); }}"),
            "K",
            use_in("(V, fn(U) -> V, Option<K>)", "Dictionary"),
            "test.ad:2:1\n",
        ),
        (
            "struct S<T> { v: Vec<T> } impl<T> S<T> { fn f(&self) {\nself.v.ToArray(); } }"
                .to_string(),
            "T",
            "call the .NET method `ToArray` of `Vec<T>`".to_string(),
            "test.ad:2:8\n",
        ),
        (
            "fn f<I: Iterator>(i: I) {\nlet g = |v: Vec<I::Item>| System::Linq::Enumerable::Count(&v); g(i.collect()); }"
                .to_string(),
            "I::Item",
            use_in("I::Item", "Count"),
            "test.ad:2:27\n",
        ),
        (
            "trait Tr { fn f(self) {\nlet _o = self as System::Object; } } impl Tr for i32 {}"
                .to_string(),
            "Self",
            "pass a value of type `Self` to .NET".to_string(),
            "test.ad:2:10\n",
        ),
        (
            "fn f<T>(o: System::Object) -> T {\no as T }".to_string(),
            "T",
            "take a value of type `T` out of a .NET object".to_string(),
            "test.ad:2:1\n",
        ),
    ] {
        check(
            &format!("{func} fn main() {{}}"),
            &[
                &format!(
                    "cannot {action}, because `{param}` may be a type that needs `Drop`"
                ),
                position,
                &format!("add a bound to the generic parameter: `{param}: Copy`"),
            ],
        );
    }
    // 条件を加えた関数には、`Drop`を実装した値を渡せない
    check_main(
        "let mut v = Vec::new(); v.push(new());\nfirst(&v); } fn first<T: Copy>(v: &Vec<T>) -> T { System::Linq::Enumerable::First(v)",
        &[
            "the trait `Copy` is not implemented for `L`",
            "test.ad:4:1\n",
        ],
    );
}

/// `a += b`は、`a`の値を`add`に渡してから、新しい値を入れる。
/// `add`で例外が発生すると、参照の先などには元の値が残るので、後始末を2回行ってしまう
#[test]
fn compound_assignment() {
    let header = "struct A { n: i32 }
        impl Drop for A { fn drop(&mut self) {} }
        impl std::ops::Add for A { fn add(self, other: A) -> A { A { n: self.n + other.n } } }
        struct B { a: A }";
    for (func, message, position) in [
        (
            "fn f(r: &mut A) {\n*r += A { n: 1 }; }",
            "cannot move a value of type `A` out of a reference",
            "test.ad:6:1\n",
        ),
        (
            "fn f(v: &mut Vec<A>) {\nv[0] += A { n: 1 }; }",
            "cannot move a value of type `A` out of `Vec`",
            "test.ad:6:2\n",
        ),
        (
            "fn f(b: &mut B) {\nb.a += A { n: 1 }; }",
            "cannot move a value of type `A` out of a reference",
            "test.ad:6:3\n",
        ),
        (
            "fn f<T: std::ops::Add>(r: &mut T, x: T) {\n*r += x; }",
            "cannot move a value of type `T` out of a reference",
            "test.ad:6:1\n",
        ),
    ] {
        let stderr = check(
            &format!("{header}\n{func} fn main() {{}}"),
            &[message, position],
        );
        // `Drop`を実装している型は、`Copy`を実装できない
        assert!(!stderr.contains("Copy)"), "{stderr}");
    }
}
