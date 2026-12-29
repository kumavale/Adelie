use super::check;

fn check_main(stmts: &str, expect: &[&str]) {
    let uses =
        "use System::{Drawing::*, Text::StringBuilder}; use System::Diagnostics::ProcessStartInfo;";
    check(&format!("{uses}\nfn main() {{ {stmts} }}"), expect);
}

#[test]
fn constructors() {
    check_main(
        "StringBuilder(true);",
        &[
            "no overload of `StringBuilder` takes `(bool)`",
            "test.ad:2:13\n",
        ],
    );
    // `(1, 2)`のような引数は、1つしかない場合でも、それぞれ確かめる
    check_main(
        "Point(1, \"\");",
        &["no overload of `Point`", "`(i32, i32)`"],
    );
    check_main(
        "System::TimeZoneInfo();",
        &["`TimeZoneInfo` has no public constructor", "test.ad:2:13\n"],
    );
    check_main(
        "System::Math();",
        &["cannot create an instance of `Math`, because it is abstract or static"],
    );
    check_main(
        "Point::<i32>(1, 2);",
        &["`Point` takes no generic arguments"],
    );
    check_main(
        "let d = System::Collections::Generic::Dictionary();",
        &["type annotations needed for `d`"],
    );
    check_main(
        "let size = Size;",
        &["cannot use the constructor `Size` as a value"],
    );
    check_main(
        "let size = Size { Width: 1 }; size = Size(1, 2); size.get_Width();",
        &["error[E0028]"],
    );
}

/// ILでの名前では呼び出せない
#[test]
fn ctor() {
    check_main(
        "StringBuilder::.ctor(\"a\");",
        &[
            "a constructor cannot be called by the name `.ctor`",
            "`StringBuilder(..)`",
            "test.ad:2:28\n",
            "due to 1 previous error",
        ],
    );
    check_main(
        "System::Text::StringBuilder::.ctor;",
        &["`System::Text::StringBuilder(..)`"],
    );
    check_main("let s = StringBuilder(); s.ctor();", &["error[E0014]"]);
    check_main("let s = StringBuilder(); s..ctor();", &["error"]);
}

/// .NETの型ではない場合は、値の作り方を案内する
#[test]
fn other_types() {
    check(
        "struct P { x: i32 } fn main() { P(1); }",
        &["error[E0013]", "`P { .. }`", "test.ad:1:33\n"],
    );
    check(
        "struct P {} impl P { fn new() -> Self { P {} } } fn main() { P(); }",
        &["error[E0013]", "`P::new(..)`"],
    );
    check_main("Vec();", &["error[E0013]", "`Vec::new(..)`"]);
    check(
        "enum E { A(i32) } fn main() { E(1); }",
        &["error[E0013]", "`E`"],
    );
    check_main("System::DayOfWeek();", &["error[E0013]", "`DayOfWeek`"]);
    let message = "`( )` and `{ }` can be used together only to create .NET objects";
    check(
        "struct P { x: i32 } fn main() { P(1) { x: 1 }; }",
        &[message, "test.ad:1:33\n"],
    );
    check(
        "enum E { A(i32) } fn main() { E::A(1) { x: 1 }; }",
        &[message],
    );
    check("fn f() {} fn main() { f() { x: 1 }; }", &["error[E0016]"]);
}

#[test]
fn unknown_names() {
    check_main(
        "StringBuilder { Capasity: 1, Zzzz: 2 };",
        &[
            "no property, event or field named `Capasity` found for type `StringBuilder`",
            "there is a similar name: `Capacity`",
            "test.ad:2:29\n",
            "named `Zzzz` found",
            "test.ad:2:42\n",
            "due to 2 previous errors",
        ],
    );
    // メソッドは、設定できない
    check_main(
        "StringBuilder { Append: \"a\" };",
        &["no property, event or field named `Append`"],
    );
    // 大文字と小文字だけが違う名前
    check_main("StringBuilder { capacity: 1 };", &["`Capacity`"]);
    check_main(
        "StringBuilder { Length: 1, Length: 2 };",
        &["`Length` is written more than once", "test.ad:2:40\n"],
    );
    check_main("StringBuilder { Length };", &["error[E0007]", "`Length`"]);
    check(
        "use System::ValueTuple; fn main() { ValueTuple::<i32, i32> { Item1: 3, Item2: 4 }; }",
        &["a tuple cannot be created with `{ }`"],
    );
}

#[test]
fn values() {
    check_main(
        "StringBuilder { Capacity: \"\" };",
        &["error[E0012]", "expected `i32`", "test.ad:2:39\n"],
    );
    check_main(
        "StringBuilder(\"a\") { Capacity: s.len() }; let s = \"\";",
        &["error[E0007]", "`s`"],
    );
    check_main(
        "let text = StringBuilder { Capacity: text.get_Length() };",
        &["error[E0007]", "`text`"],
    );
    check_main(
        "StringBuilder { Capacity: 1, ..StringBuilder() };",
        &[
            "`..` can be used only for the fields of a struct",
            "test.ad:2:44\n",
        ],
    );
    check_main(
        "System::Numerics::Vector2 { X: 1.0 };",
        &["error[E0017]", "`Y`"],
    );
}

#[test]
fn read_only() {
    check_main(
        "StringBuilder { MaxCapacity: 1 };",
        &[
            "`MaxCapacity` of `StringBuilder` is read-only",
            "test.ad:2:29\n",
        ],
    );
    let expect = &[
        "`ArgumentList` of `ProcessStartInfo` is read-only",
        "write the items to add to it in `[ ]`: `ArgumentList: [..]`",
    ];
    check_main(
        "let list = [\"a\"]; ProcessStartInfo { ArgumentList: list };",
        expect,
    );
    check_main("ProcessStartInfo { ArgumentList: [\"a\"; 2] };", expect);
    check_main(
        "ProcessStartInfo { ArgumentList: [\"a\", 1] };",
        &["error[E0012]", "expected `string`", "test.ad:2:52\n"],
    );
}

#[test]
fn events() {
    let check_items = |handler: &str, expect: &[&str]| {
        check(
            &format!(
                "use System::Collections::ObjectModel::ObservableCollection;
                fn main() {{ let n = 0; ObservableCollection::<i32> {{ CollectionChanged: {handler} }}; }}"
            ),
            expect,
        );
    };
    check_items("1", &["error[E0012]"]);
    check_items(
        "|a| {}",
        &["must take `(Object, NotifyCollectionChangedEventArgs)`"],
    );
    check_items("|| n += 1", &["error[E0028]", "`n`"]);
    check_items("|| 1", &["error[E0012]", "expected `()`"]);
    // 省略できるのは、.NETのイベントに加えるクロージャの引数だけ
    check(
        "struct A {} impl A { fn add_x(&self, f: fn(i32)) { f(1); } } fn main() { A {}.add_x(|| {}); }",
        &["must take `(i32)`"],
    );
    check_main(
        "let f: System::EventHandler = || {};",
        &["must take `(Object, EventArgs)`"],
    );
}

#[test]
fn constants() {
    check_main("const P: Point = Point(1, 2);", &["error"]);
    check(
        "use System::Drawing::Point; const P: Point = Point(1, 2); fn main() {}",
        &["cannot call a function in a constant", "test.ad:1:46\n"],
    );
    check(
        "use System::Drawing::Point; const P: Point = Point { X: 1 }; fn main() {}",
        &[
            "cannot create a .NET object in a constant",
            "test.ad:1:46\n",
        ],
    );
}

/// 条件の後ろの`{`は、ブロックの始まりになる
#[test]
fn conditions() {
    check_main(
        "if StringBuilder(\"a\") { Length: 1 }.get_Length() == 1 {}",
        &["error"],
    );
    check_main("match StringBuilder { Length: 1 } { _ => {} }", &["error"]);
}

/// 型を見つけられない場合は、型について報告する
#[test]
fn unresolved_types() {
    check(
        "use System::Threading::*; use System::Timers::*; fn main() { Timer(); }",
        &["`Timer` is ambiguous", "`use System::Timers::Timer;`"],
    );
    check(
        "fn main() { StringBuilder(\"a\"); }",
        &[
            "cannot find function `StringBuilder`",
            "consider importing it: `use System::Text::StringBuilder;`",
        ],
    );
    check(
        "mod m { type P = System::Drawing::Point; } fn main() { m::P(1, 2); }",
        &["error[E0031]", "`P`", "test.ad:1:56\n"],
    );
    check(
        "mod m { pub struct A { x: i32 } } fn main() { m::A(1); }",
        &["error[E0013]", "test.ad:1:47\n"],
    );
    check(
        "fn main() { System::IO(1); }",
        &["cannot find function `IO`", "test.ad:1:13\n"],
    );
}
