use super::check;

/// `main`の中に、`stmts`だけを書いたプログラム
#[track_caller]
fn check_main(stmts: &str, expects: &[&str]) -> String {
    let source = format!(
        "use std::sync::{{channel, Mutex}}; use std::thread; use System::Text::StringBuilder; use System::Threading::Tasks::{{Parallel, Task}};
struct Job {{ f: fn() + Send }} struct Pair<T> {{ a: T, b: i32 }}
fn each(f: fn(i32)) {{ f(1); }} fn run(f: fn() + Send) {{ thread::spawn(f); }}
fn main() {{ {stmts} }}"
    );
    check(&source, expects)
}

/// エラーが1つだけであることも確認する
#[track_caller]
fn check_one(stmts: &str, expects: &[&str]) {
    let errors = check_main(stmts, expects);
    let count = errors
        .matches("could not compile due to 1 previous error")
        .count();
    assert_eq!(count, 1, "{errors}");
}

/// `+ Send`は、括弧の外側には書けない
#[test]
fn send_after_brackets() {
    for ty in ["(fn()) + Send", "(dyn Show) + Send"] {
        check(
            &format!("trait Show {{}} fn f(x: {ty}) {{}} fn main() {{}}"),
            &["error[E0101]: expected `,` or `)`, found `+`"],
        );
    }
}

#[test]
fn changes_in_thread() {
    let changes = "the closure changes `count`, but it runs on another thread";
    let help = "help: return the result from the closure, or use the types in `std::sync`, such as `Mutex`";
    check_one(
        "let mut count = 0; thread::spawn(|| { count += 1; }).join().unwrap(); println!(count);",
        &[changes, help, "test.ad:4:46"],
    );
    check_one(
        "let mut v = Vec::from([1]); thread::spawn(|| v.push(2));",
        &["the closure changes `v`, but it runs on another thread"],
    );
    check_one(
        "let mut p = Pair { a: 1, b: 2 }; thread::spawn(|| p.b = 3);",
        &["the closure changes `p.b`, but it runs on another thread"],
    );
    check_one("let mut count = 0; run(|| count += 1);", &[changes]);
    check_one(
        "let mut count = 0; let job = Job { f: || count += 1 };",
        &[changes],
    );
    check_one(
        "let mut count = 0; let f = || count += 1; thread::spawn(f);",
        &[changes, "test.ad:4:40"],
    );
    check_one(
        "let mut count = 0; let f: fn() + Send = || count += 1; f();",
        &[changes],
    );
    check_one(
        "let mut count = 0; let v: Vec<fn() + Send> = Vec::from([|| count += 1]);",
        &[changes],
    );
    check_one(
        "let mut count = 0; thread::spawn_with(1, |n| count = n);",
        &[changes],
    );
    check_one(
        "let mut count = 0; thread::spawn(|| { let p = &mut count; *p = 1; });",
        &[changes],
    );
    // 移動は、変更としては報告しない
    check_one(
        "let v = Vec::from([1]); thread::spawn(|| { let w = v; w.len() });",
        &["cannot move `v` out of a closure"],
    );
    // 中にある別のクロージャが変える場合
    check_one(
        "let mut count = 0; thread::spawn(|| { let add = || count += 1; add(); });",
        &[changes, "test.ad:4:46"],
    );
    check_one(
        "let mut count = 0; let add = || count += 1; thread::spawn(|| add());",
        &[changes, "test.ad:4:42"],
    );
    check_one(
        "let mut count = 0; let start = || { thread::spawn(|| count += 1); }; start();",
        &[changes],
    );
    check_one(
        "let mut count = 0; let r = Task::Run(|| Task::Run(|| { count += 1; 1 }));",
        &[changes, "test.ad:4:63"],
    );
}

#[test]
fn changes_outside_thread() {
    let changes = "cannot change `n` because another thread may be using it";
    let help = "help: the closure created at line 4 uses `n`. Copy the value to another variable for the closure, or use `std::sync::Mutex`";
    check_one(
        "let mut n = 0; let h = thread::spawn(|| n); n = 1; h.join().unwrap();",
        &[changes, help, "test.ad:4:57"],
    );
    // スレッドが終わったかどうかは分からない
    check_one(
        "let mut n = 0; thread::spawn(|| n).join().unwrap(); n += 1;",
        &[changes],
    );
    check_one(
        "let mut n = 0; let f: fn() -> i32 + Send = || n; n += 1; f();",
        &[changes],
    );
    check_one(
        "let mut n = 0; thread::spawn(|| n); let p = &mut n; *p = 1;",
        &[changes],
    );
    check_one(
        "let mut v = Vec::from([1]); thread::spawn(|| v.len()); v.push(1);",
        &["cannot change `v` because another thread may be using it"],
    );
    check_one(
        "let v = Vec::from([1]); thread::spawn(|| v.len()); let mut w = v; w.push(1);",
        &["cannot move `v` because another thread may be using it"],
    );
    check_one(
        "let mut p = Pair { a: 1, b: 2 }; thread::spawn(|| p.a); p.b = 1; p.a = 3;",
        &["cannot change `p.a` because another thread may be using it"],
    );
    // 前の繰り返しで始めたスレッドがある場合
    check_one(
        "let mut n = 0; loop { n += 1; thread::spawn(|| n); }",
        &[changes],
    );
    check_one(
        "let mut n = 0; if n == 0 { thread::spawn(|| n); } n = 2;",
        &[changes],
    );
    // 他のクロージャを通して使う場合
    check_one(
        "let mut n = 0; let get = || n; thread::spawn(|| get()); n = 1;",
        &[changes],
    );
    check_one(
        "let mut n = 0; let start = || { thread::spawn(|| n); }; n = 1; start(); n = 2;",
        &[changes, "test.ad:4:85"],
    );
    check_one(
        "let mut n = 0; let start = || { n += 1; thread::spawn(|| n); }; start(); start();",
        &[changes, "test.ad:4:45"],
    );
    // 最後まで実行しないクロージャも、例外が発生した後で、もう1度呼び出せる
    check_one(
        "let mut n = 0; let f = || { n += 1; thread::spawn(|| n); loop { \"a\".Substring(2); } }; f();",
        &[changes, "test.ad:4:41"],
    );
    // 変更するフィールドと、別のスレッドで使うフィールドが違う場合
    check_one(
        "let mut p = Pair { a: 1, b: 2 }; let f = || { p.a += 1; thread::spawn(|| p.b); let q = &p; q.b; };
thread::spawn(|| p.a); f();",
        &["the closure cannot change `p.a` because another thread may be using it", "test.ad:5:24"],
    );
    check(
        "use std::thread; fn main() { let mut a = (1, 2); let f = || { a.0 += 1; thread::spawn(|| a.1); }; f(); f(); a.0 = 5; a.1 = 6; }",
        &[
            "cannot change `a.1` because another thread may be using it",
            "due to 1 previous error",
        ],
    );
    // 値を変える参照がある場合
    check_one(
        "let mut n = 0; let p = &mut n; let f: fn() -> i32 + Send = || n; *p = 1;",
        &["the closure cannot use `n` because it is mutably borrowed"],
    );
}

#[test]
fn other_closures() {
    // 呼び出す時に変わる
    let runs = "the closure cannot change `n` because another thread may be using it";
    check_one(
        "let mut n = 0; let add = || n += 1; add(); thread::spawn(|| n); add();",
        &[runs, "test.ad:4:77"],
    );
    check_one(
        "let mut n = 0; thread::spawn(|| n); each(|i| n += i);",
        &[runs],
    );
    check_main(
        "let mut n = 0; thread::spawn(|| n); let add = || n += 1; let v = Vec::from([add]); v[0]();",
        &[runs],
    );
    // 他の関数に渡したクロージャは、いつでも呼び出せる
    let kept =
        "cannot use `n` on another thread, because another closure may change it at the same time";
    let help = "help: the closure created at line 4 changes it. Copy the value to another variable first, or use `std::sync::Mutex`";
    check_one(
        "let mut n = 0; each(|i| n += i); thread::spawn(|| n);",
        &[kept, help, "test.ad:4:60"],
    );
    check_one(
        "let mut n = 0; System::AppDomain::get_CurrentDomain().add_ProcessExit(|sender, e| n += 1); thread::spawn(|| n);",
        &[kept],
    );
    check_one(
        "let mut n = 0; let set = |f: fn(i32)| each(f); set(|i| n += i); thread::spawn(|| n);",
        &[kept],
    );
    check(
        "use std::thread; fn f() -> (fn(), fn()) { let mut n = 0; (|| { thread::spawn(|| n); }, || n += 1) } fn main() {}",
        &[kept],
    );
    check(
        "use std::thread; fn f(v: &mut Vec<fn()>) -> fn() { let mut n = 0; v.push(|| n += 1); || { thread::spawn(|| n); } } fn main() {}",
        &["another thread may be using it"],
    );
    // メソッドに渡した場合も同じ
    for item in ["struct T {}", "enum T { A }", "enum T { A(i32) }"] {
        let method = "fn keep(f: fn()) { System::AppDomain::get_CurrentDomain().add_ProcessExit(|_, _| f()); }";
        check(
            &format!(
                "{item} impl T {{ {method} }}\nfn main() {{ let mut n = 0; T::keep(|| n += 1); std::thread::spawn(|| n); }}"
            ),
            &[kept, "test.ad:2:"],
        );
    }
}

#[test]
fn values() {
    let builder = "`StringBuilder` may not work on several threads at the same time. Create it in the closure instead";
    check_one(
        "let b = StringBuilder(); thread::spawn(|| b.Append(\"a\").get_Length());",
        &[
            "cannot use `b` on another thread, because `Send` is not implemented for `StringBuilder`",
            builder,
            "test.ad:4:55",
        ],
    );
    check_one(
        "let p = Pair { a: StringBuilder(), b: 1 }; thread::spawn(|| p.b);",
        &[
            "`Send` is not implemented for `Pair<StringBuilder>`",
            "it contains `StringBuilder`, which may not work on several threads at the same time",
        ],
    );
    check_one(
        "thread::spawn_with(StringBuilder(), |b| {});",
        &[
            "the trait `Send` is not implemented for `StringBuilder`",
            builder,
        ],
    );
    check_one(
        "thread::spawn(|| StringBuilder());",
        &["the trait `Send` is not implemented for `StringBuilder`"],
    );
    // 中の値を、他のスレッドも使える場合
    check_one(
        "let m = Mutex::new(StringBuilder()); thread::spawn(|| m.lock(|b| b.get_Length()));",
        &["`Send` is not implemented for `Mutex<StringBuilder>`"],
    );
    check_one(
        "let v = Vec::from([1]); thread::spawn_with(v.iter(), |v| {});",
        &[
            "the trait `Send` is not implemented for `IntoIter<",
            "help: the iterator may refer to a `Vec` of this thread. Use `.collect()` to pass the items",
        ],
    );
    check(
        "use std::{sync::channel, thread}; fn main() { let (tx, rx) = channel::<fn()>(); thread::spawn_with(tx, |tx| {}); }",
        &[
            "`Receiver<fn()>` cannot contain a closure without `+ Send`",
            "the trait `Send` is not implemented for `fn()`",
        ],
    );
    check(
        "use std::thread; fn f<T>(v: Vec<T>) { thread::spawn_with(v, |v| {}); } fn main() {}",
        &[
            "the trait `Send` is not implemented for `Vec<T>`",
            "help: add a bound to the generic parameter: `T: Send`",
        ],
    );
    check(
        "use std::thread; fn f<T: Copy>(v: T) { thread::spawn(|| { let w = v; }); } fn main() {}",
        &[
            "cannot use `v` on another thread, because `Send` is not implemented for `T`",
            "`T: Send`",
        ],
    );
    // 大きくなり続ける型
    check(
        "struct A<T> { next: Option<Box<A<(T, T)>>> } fn f<T: Send>(v: T) {} fn main() { f(A::<i32> { next: None }); }",
        &["error"],
    );
}

#[test]
fn function_types() {
    let help = "help: `fn()` may change the variables that it uses. Write the type of the closure as `fn() + Send`";
    let mismatch = "error[E0301]: expected `fn() + Send`, found `fn()`";
    check_one("let f: fn() = || {}; thread::spawn(f);", &[mismatch, help]);
    check_one(
        "let f: fn() = || {}; let g: fn() + Send = f;",
        &[mismatch, help],
    );
    check_one("let f: fn() = || {}; Job { f };", &[mismatch, help]);
    check_one(
        "let f: fn() = || {}; let mut g: fn() + Send = || {}; g = f;",
        &[mismatch, help],
    );
    check_one("let f = || {}; let g: fn() = f; run(f);", &[mismatch, help]);
    check_one(
        "let f: fn() = || {}; thread::spawn(|| f());",
        &["`Send` is not implemented for `fn()`", help],
    );
    check_one(
        "let f: fn() = || {}; Task::Run(f);",
        &["no overload of `Run` takes `(fn())`", help],
    );
    check_one(
        "let f: fn() = || {}; f as fn() + Send;",
        &["error[E0308]: cannot cast as `fn() + Send`"],
    );
    check_one(
        "let f = (|| {}) as System::Object; f as fn() + Send;",
        &[
            "cannot take a value of type `fn() + Send` out of a .NET object, because the closure may change the variables that it uses",
            "help: write the type without `Send`",
        ],
    );
    check_one(
        "let f: fn() = || {}; let g: &(fn() + Send) = &f;",
        &["error[E0301]: expected `&(fn() + Send)`, found `&fn()`"],
    );
    // `&mut`の先には、`fn()`型の値を入れられる
    check_one(
        "let mut f: fn() + Send = || {}; let g: &mut fn() = &mut f;",
        &["error[E0301]: expected `&mut fn()`, found `&mut (fn() + Send)`"],
    );
    check_one(
        "let mut f: Box<fn() + Send> = Box::new(|| {}); let g: &mut Box<fn()> = &mut f;",
        &["error[E0301]"],
    );
    check_one(
        "let f: Vec<fn() + Send> = Vec::new(); let g: Vec<fn()> = f;",
        &["error[E0301]: expected `Vec<fn()>`, found `Vec<fn() + Send>`"],
    );
    check(
        "fn f() -> fn() + Send { let g: fn() = || {}; g } fn main() {}",
        &[mismatch],
    );
    check(
        "fn f<T>(f: fn() -> T + Send) -> i32 { f } fn main() {}",
        &["error[E0301]: expected `i32`, found `fn() -> T + Send`"],
    );
}

#[test]
fn syntax() {
    let only = "only `Send` can be added to a function type";
    check(
        "fn f(f: fn() + Copy) {} fn main() {}",
        &[only, "test.ad:1:16"],
    );
    check(
        "struct S { f: fn() -> i32 + Send + Send } fn main() {}",
        &["error"],
    );
    check("fn f(f: fn() + ) {} fn main() {}", &["error"]);
    check(
        "fn f(f: &fn() + Send) {} fn main() {}",
        &[
            "`+ Send` cannot be written after a reference",
            "help: enclose the function type in parentheses: `&(fn(..) + Send)`",
        ],
    );
    check(
        "fn f(f: &mut fn() + Send) {} fn main() {}",
        &["`&mut (fn(..) + Send)`"],
    );
    check(
        "fn f(n: i32 + Send) {} fn main() {}",
        &["expected `,` or `)`, found `+`"],
    );
}

#[test]
fn implementations() {
    let program =
        |item: &str| format!("struct S {{ x: i32 }} enum E {{ A }} {item} fn main() {{}}");
    let only = "help: it can be implemented only for the structs and the enums in the program";
    let only_std =
        "help: only the standard library can implement it, because `HashSet<i32>` is defined there";
    for (ty, help) in [
        ("Vec<S>", only),
        ("System::Text::StringBuilder", only),
        ("fn()", only),
        ("std::collections::HashSet<i32>", only_std),
    ] {
        let expect = ty.rsplit("::").next().unwrap();
        check(
            &program(&format!("impl Send for {ty} {{}}")),
            &[&format!("cannot implement `Send` for `{expect}`"), help],
        );
    }
    check(
        &program("impl Send for i32 {}"),
        &["conflicting implementations of the trait `Send` for `i32`"],
    );
    check(
        &program("impl<T> Send for T {}"),
        &["conflicting implementations of the trait `Send` for `T`"],
    );
    check(
        &program("#[derive(Send)] struct T {}"),
        &["the trait `Send` cannot be derived"],
    );
    // 参照は、他のスレッドが使っている間に、参照先の値がなくなることがある
    let reference =
        "help: references cannot be used by other threads. Store the value itself instead";
    for (item, found, help) in [
        ("struct R { s: &S }", "&S", reference),
        ("struct R { s: Vec<Option<&S>> }", "&S", reference),
        ("enum R { A(&S), B }", "&S", reference),
        (
            "struct R { i: std::vec::IntoIter<i32> }",
            "IntoIter<i32>",
            reference,
        ),
        (
            "struct R { f: System::Predicate<i32> }",
            "Predicate<i32>",
            reference,
        ),
        ("struct R { o: System::Object }", "Object", reference),
        (
            "struct R { f: fn() -> i32 }",
            "fn() -> i32",
            "Write the type of the closure as `fn() -> i32 + Send`",
        ),
    ] {
        check(
            &program(&format!("{item} impl Send for R {{}}")),
            &[
                &format!("cannot implement `Send` for `R`, because it contains `{found}`"),
                help,
            ],
        );
    }
    for (item, main, message) in [
        (
            "",
            "let s = S { x: 1 }; f(G { x: &s });",
            "the trait `Send` is not implemented for `G<&S>`",
        ),
        (
            "fn g<T>(x: T) { f(G { x }); }",
            "",
            "the trait `Send` is not implemented for `G<T>`",
        ),
        (
            "",
            "let g = G { x: || 1 }; std::thread::spawn(|| (g.x)());",
            "cannot use `g` on another thread",
        ),
    ] {
        check(
            &format!(
                "struct S {{ x: i32 }} struct G<T> {{ x: T }} impl<T> Send for G<T> {{}} fn f<T: Send>(x: T) {{}} {item} fn main() {{ {main} }}"
            ),
            &[message],
        );
    }
    // 条件を満たさない`impl`がある場合は、フィールドの型だけでは決まらない
    check(
        "struct S<T> { x: i32, y: Option<T> } impl<T: Copy> Send for S<T> {} struct N {} fn f<T: Send>() {} fn main() { f::<S<N>>(); }",
        &["the trait `Copy` is not implemented for `N`"],
    );
}

/// `&`を通して中の値を変えられる型には、外側の変数を参照するクロージャを入れられない
#[test]
fn shared_closure() {
    let help = "help: `fn() -> i32` may change the variables that it uses. Write the type of the closure as `fn() -> i32 + Send`";
    check_one(
        "let m: Mutex<fn() -> i32> = Mutex::new(|| 0); { let v = Vec::from([1]); m.lock(|f| { *f = || v.len(); }); let w = v; } m.lock(|f| f());",
        &[
            "`Mutex<fn() -> i32>` cannot contain a closure without `+ Send`",
            help,
        ],
    );
    check(
        "fn main() { let v = Vec::from([1]); let (tx, rx) = std::sync::channel(); tx.send(|| v.len()).unwrap(); let w = v; rx.recv().unwrap()(); }",
        &[
            "`Receiver<fn() -> i32>` cannot contain a closure without `+ Send`",
            "`Sender<fn() -> i32>` cannot contain a closure without `+ Send`",
            help,
        ],
    );
    check_one(
        "let m: Mutex<System::Predicate<i32>> = Mutex::new(|i| true);",
        &["`Mutex<Predicate<i32>>` cannot contain a reference"],
    );
    check(
        "struct S { f: fn() -> i32 } fn main() { let m = std::sync::Mutex::new(S { f: || 1 }); }",
        &["`Mutex<S>` cannot contain a closure without `+ Send`", help],
    );
    check(
        "fn f<T>(x: T) { let m = std::sync::Mutex::new(x); } fn main() { let g: fn() -> i32 = || 1; f(g); }",
        &[
            "`f` uses `Mutex<fn() -> i32>`, which cannot contain a closure without `+ Send`",
            help,
        ],
    );
}

#[test]
fn library() {
    let changes = "the closure changes `n`, but it runs on another thread";
    check_one(
        "let mut n = 0; Parallel::For(0, 10, |i| n += i);",
        &[changes],
    );
    check_one(
        "let mut n = 0; Task::Run(|| { n += 1; }).Wait();",
        &[changes],
    );
    check_one(
        "let mut n = 0; let t = System::Threading::Thread(|| n += 1);",
        &[changes],
    );
    check_one(
        "let mut n = 0; let f: System::Threading::ThreadStart = || n += 1;",
        &[changes],
    );
    check_one(
        "let mut n = 0; Task::Run(|| 1).ContinueWith(|t| { n += 1; });",
        &[changes],
    );
    check_one(
        "let mut n = 0; System::Linq::ParallelEnumerable::ForAll(System::Linq::ParallelEnumerable::AsParallel::<i32>(&Vec::from([1])), |i: i32| n += i);",
        &[changes],
    );
    check_one(
        "let mut n = 0; Task::Run(|| n); n = 1;",
        &["cannot change `n` because another thread may be using it"],
    );
    check_one(
        "let d: System::Collections::Generic::Dictionary<i32, i32> = System::Collections::Generic::Dictionary(); Parallel::For(0, 10, |i| d.Add(i, i));",
        &["`Send` is not implemented for `Dictionary<i32, i32>`"],
    );
    // `extern`で宣言した場合
    check(
        "#[link(name=\"System.Runtime.dll\", publickeytoken=\"B0 3F 5F 7F 11 D5 0A 3A\")] extern { mod System { mod Threading { mod Tasks { class Task {} impl Task { fn .ctor(f: fn()) {} } } } } }
fn main() { let mut n = 0; System::Threading::Tasks::Task(|| { n += 1; }); }",
        &[changes],
    );
}
