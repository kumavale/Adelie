//! 自作のdllを使うプログラム。dllは、このディレクトリの`.il`から作る

use super::{compile_file, copy_dir, ilasm, output_dir, run, tests_dir};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

/// `names`の`.il`を、`test`の出力先のdllにする
fn assemble(test: &str, names: &[&str]) -> PathBuf {
    let dir = output_dir(test);
    copy_dir(&tests_dir().join("linked"), &dir);
    assemble_in(&dir, names);
    dir
}

/// `dir`にある、`names`の`.il`をdllにする
fn assemble_in(dir: &Path, names: &[&str]) {
    for name in names {
        run(Command::new(ilasm())
            .args(["-QUIET", "-NOLOGO", "-DLL"])
            .args([&format!("-OUTPUT={name}.dll"), &format!("{name}.il")])
            .current_dir(dir));
    }
}

/// `items`と、`stmts`を実行する`main`だけのプログラム。`main`の中は3行目になる
fn write_program(dir: &Path, names: &[&str], items: &str, stmts: &str) {
    let links = names
        .iter()
        .map(|name| format!("#[link(name=\"{name}.dll\")] extern {{}} "))
        .collect::<String>();
    let source = format!("{links}{items}\nfn main() {{\n{stmts}\n}}\n");
    fs::write(dir.join("main.ad"), source).unwrap();
}

/// コンパイラが出力する`adelie_std.dll`と同じ名前の、別のライブラリを使う`.dll`は、実行した時に落ちるので、エラーにする
#[test]
fn library_named_like_std() {
    let dir = output_dir("library_named_like_std");
    let il = [
        (
            "adelie_std",
            ".assembly extern System.Runtime {} .assembly adelie_std {}
.class public Fake.Penguin extends [System.Runtime]System.Object {}",
        ),
        (
            "Bird",
            ".assembly extern adelie_std {} .assembly Bird {}
.class public Bird.Bird extends [adelie_std]Fake.Penguin {}",
        ),
    ];
    for (name, il) in il {
        fs::write(dir.join(name).with_extension("il"), il).unwrap();
    }
    assemble_in(&dir, &il.map(|(name, _)| name));
    write_program(&dir, &["Bird"], "use Bird::Bird;", "Bird();");
    let mut command = Command::new(env!("CARGO_BIN_EXE_adelie"));
    let output = command
        .args(["check", "main.ad"])
        .current_dir(&dir)
        .output();
    let output = output.unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "{stderr}");
    let message = "is used by the compiler, but it is a different library";
    assert!(stderr.contains(message), "{stderr}");
}

/// `stmts`を実行すると、`expect`を出力することを確認する
#[track_caller]
fn check_output(dir: &Path, names: &[&str], items: &str, stmts: &str, expect: &str) {
    write_program(dir, names, items, stmts);
    let stdout = run(&mut compile_file(dir, "main"));
    assert_eq!(stdout.replace("\r\n", "\n"), expect);
}

/// `stmt`が、`column`文字目の`message`というエラーになることを確認する
#[track_caller]
fn check_error(dir: &Path, names: &[&str], stmt: &str, message: &str, column: usize) {
    write_program(dir, names, "", stmt);
    let mut command = Command::new(env!("CARGO_BIN_EXE_adelie"));
    let output = command.args(["check", "main.ad"]).current_dir(dir).output();
    let output = output.unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "{stmt}\n{stderr}");
    let position = format!(" --> main.ad:3:{column}\n");
    let has_error = stderr
        .replace("\r\n", "\n")
        .split("\nerror")
        .any(|error| error.contains(message) && error.contains(&position));
    assert!(has_error, "{stmt}\n{stderr}");
}

/// この言語では表せない型引数を持つ型を継承していても、型引数を使わない関数は使える
#[test]
fn unsupported_type_args() {
    let names = &["Test-Members"];
    let dir = &assemble("unsupported_type_args", names);
    check_output(
        dir,
        names,
        "use Members::*;",
        "let mut handlers = Handlers(); handlers.Clear(); println!(handlers.get_Count());
        println!(\"{} {}\", Grid().Rank(), Grid::Name(1));",
        "0\n2 table\n",
    );
    for (stmt, member, column) in [
        ("Members::Grid().Fill(1);", "Fill", 17),
        ("Members::Grid().Size;", "Size", 17),
        ("Members::Grid::Tables;", "Tables", 1),
    ] {
        let message = format!(
            "`{member}` of `{}` is not supported yet, because it uses an unsupported generic argument of `Table<..>`",
            if member == "Fill" {
                "Grid"
            } else {
                "Table<..>"
            }
        );
        check_error(dir, names, stmt, &message, column);
    }
}

/// 別のdllにある、同じ名前の型は、別の型になる
#[test]
fn same_names() {
    let names = &["Test-SameA", "Test-SameB"];
    let dir = &assemble("same_names", names);
    check_output(
        dir,
        names,
        "",
        "println!(\"{} {}\", Same::A::Create().OnlyA(), Same::B::Create().OnlyB());
        println!(Same::B::Take(Same::B::Create()));",
        "1 2\n2\n",
    );
    check_output(
        dir,
        names,
        "use Same::{Same, A};",
        "println!(\"{} {}\", Same::One(), A::Create().OnlyA());",
        "1 1\n",
    );
    check_error(
        dir,
        names,
        "Same::B::Take(Same::A::Create());",
        "expected `[Test-SameB]Same.Helper`, found `[Test-SameA]Same.Helper`",
        15,
    );
    check_error(
        dir,
        names,
        "Same::Helper();",
        "`Same::Helper` is ambiguous, because it is in both `Test-SameA.dll` and `Test-SameB.dll`",
        1,
    );
    // .NETのライブラリの型とも区別する
    check_error(
        dir,
        names,
        "Same::A::Create(); System::Random::Create().Next(1);",
        "expected `string`, found `{integer}`",
        50,
    );
}

/// `System`にはない`ValueType`や`Enum`を継承した型は、普通のクラスになる
#[test]
fn classes_named_like_value_types() {
    let names = &["Test-Members"];
    let dir = &assemble("classes_named_like_value_types", names);
    check_output(
        dir,
        names,
        "use Members::*;",
        "println!(\"{} {}\", Enum().Name(), Color().Name());",
        "class class\n",
    );
}

/// 継承元のフィールドを隠すフィールドがある場合は、それを使う
#[test]
fn hidden_fields() {
    let names = &["Test-Members"];
    let dir = &assemble("hidden_fields", names);
    check_output(
        dir,
        names,
        "use Members::*;",
        "let mut derived = Derived(); println!(derived.Value);
        derived.Value = \"changed\";
        println!(\"{} {}\", derived.Value, (derived as Base).Value);
        derived.Items.push(5); derived.Items.Add(6); println!(derived.Items.len());",
        "derived\nchanged 1\n2\n",
    );
    // 使えないフィールドの代わりに、継承元のフィールドを使ってはならない
    check_error(
        dir,
        names,
        "Members::Derived().Other;",
        "`Other` of `Derived` is not supported yet, because it uses `[i32]`",
        20,
    );
    check_error(
        dir,
        names,
        "let mut derived = Members::Derived(); derived.Items = Vec::new();",
        "`derived.Items` is a `readonly` field",
        39,
    );
}

/// 使い終わると`Dispose`を呼び出すクラスの、フィールドへの代入
#[test]
fn fields_of_owned_values() {
    let names = &["Test-Members"];
    let dir = &assemble("fields_of_owned_values", names);
    check_output(
        dir,
        names,
        "use Members::Resource;
        struct Holder { inner: Resource }
        fn same(resource: &mut Resource) -> &mut Resource { resource }
        fn append(resource: &mut Resource, text: string) { resource.Name += text; }",
        "let mut a = Resource(); a.Name = \"a\"; a.Name += \"1\"; append(&mut a, \"2\");
        let mut b = Holder { inner: Resource() }; b.inner.Name = \"b\";
        let mut c = [Resource()]; c[0].Name = \"c\";
        let mut d = Box::new(Resource()); d.Name = \"d\";
        let mut e = Resource(); same(&mut e).Name = \"e\";",
        "dispose e\ndispose d\ndispose c\ndispose b\ndispose a12\n",
    );
    check_error(
        dir,
        names,
        "let a = Members::Resource(); a.Name = \"a\";",
        "cannot assign to field `Name`, as `a` is not declared as mutable",
        30,
    );
}

/// 値の大きさが違う`enum`と、使えない`enum`
#[test]
fn enums() {
    let names = &["Test-Members"];
    let dir = &assemble("enums", names);
    check_output(
        dir,
        names,
        "use Members::{Signed, Unsigned};",
        "println!(\"{} {}\", (200 as Signed) as i32, Signed::Last as i64);
        println!(\"{} {}\", (70000 as Unsigned) as i32, Unsigned::Last as i64);
        println!((65535 as Unsigned) == Unsigned::Last);",
        "-56 -1\n4464 65535\nTrue\n",
    );
    check_error(
        dir,
        names,
        "Members::Table::<i32>().GetKind();",
        "`GetKind` of `Table<i32>` is not supported yet, because it uses an enum in a generic type",
        25,
    );
    check_error(
        dir,
        names,
        "Members::Table::Kind::Wide;",
        "`Kind` is not supported yet, because it is an enum in a generic type",
        1,
    );
}

/// 他の型の中にある型も、外側の型がない場合と同じように扱う
#[test]
fn nested_types() {
    let names = &["Test-Members"];
    let dir = &assemble("nested_types", names);
    check_output(
        dir,
        names,
        "use Members::Resource;
        struct Holder { inner: Resource::Inner }
        fn named(name: string) -> Resource::Inner {
            let mut inner = Resource::Inner(); inner.Name = name; inner
        }",
        "{ let _a = named(\"a\"); }
        let _b = Holder { inner: named(\"b\") };
        let c = named(\"c\"); let d = Shared::new(&c); println!(d.Name);
        let _e = named(\"e\") as Resource;
        std::mem::drop(named(\"f\"));",
        "dispose a\nc\ndispose f\ndispose e\ndispose c\ndispose b\n",
    );
    check_error(
        dir,
        names,
        "let a = Members::Resource::Inner(); let _b = a; a.Name;",
        "use of moved value: `a`",
        49,
    );
    check_error(
        dir,
        names,
        "let mut v = Vec::new(); v.push(1); let show: Members::Resource::Callback = || println!(v.len()); let w = &mut v; show.Invoke(); w.clear();",
        "the closure cannot use `v` because it is mutably borrowed",
        119,
    );
}

/// 使えないものは、その理由を説明する
#[test]
fn unsupported_members() {
    let names = &["Test-Members"];
    let dir = &assemble("unsupported_members", names);
    check_output(
        dir,
        names,
        "",
        "println!(Members::Unusable::Number);",
        "3\n",
    );
    for (stmt, member, reason, column) in [
        (
            "Members::Unusable::Volatile;",
            "Volatile",
            "it uses the `volatile` modifier",
            1,
        ),
        ("Members::Unusable::Null;", "Null", "its value is `null`", 1),
        (
            "Members::Unusable().Init(1);",
            "Init",
            "it uses an `init` accessor",
            21,
        ),
        (
            "Members::Unusable::In(1);",
            "In",
            "it uses a read-only reference",
            1,
        ),
        (
            "Members::Unusable::Const(1);",
            "Const",
            "it uses a custom modifier",
            1,
        ),
    ] {
        let message = format!("`{member}` of `Unusable` is not supported yet, because {reason}");
        check_error(dir, names, stmt, &message, column);
    }
    check_error(
        dir,
        names,
        "let read: Members::Resource::Reader = |n| println!(n); read.Invoke(&1);",
        "`Resource::Reader` uses an `in` parameter, which is not supported by closures yet",
        39,
    );
}

/// `init`のプロパティは、オブジェクトを作る時にだけ設定できる
#[test]
fn init_only_properties() {
    let names = &["Test-Members"];
    let dir = &assemble("init_only_properties", names);
    check_output(
        dir,
        names,
        "use Members::{Area, Person, Student};",
        "let person = Person { Name: \"a\", Tag: 'x' };
        println!(\"{} {}\", person.get_Name(), person.get_Tag());
        let student = Student { Tag: 5, Name: \"b\" };
        println!(\"{} {}\", student.get_Name(), student.get_Tag());
        println!(\"{} {}\", Area { Width: 3 }.get_Width(), Area().get_Width());",
        "a x\nb 5\n3 0\n",
    );
    for (stmt, name, column) in [
        ("let s = Members::Student(); s.set_Tag(1);", "Tag", 31),
        ("Members::Student { Tag: 1 }.set_Name(\"\");", "Name", 29),
        (
            "let p = Members::Person::<i32>(); Members::Person::set_Tag(&p, 1);",
            "Tag",
            35,
        ),
        ("let mut a = Members::Area(); a.set_Width(1);", "Width", 32),
    ] {
        let message = format!("`{name}` can be set only when the object is created");
        check_error(dir, names, stmt, &message, column);
    }
}

/// 関数の名前を渡して追加したイベントハンドラは、同じ名前を渡して取り除ける
#[test]
fn events() {
    let names = &["Test-Members"];
    let dir = &assemble("events", names);
    check_output(
        dir,
        names,
        "fn on_click() { println!(\"function\"); }",
        "let button = Members::Button();
        button.add_Click(on_click); button.Click();
        button.remove_Click(on_click); button.Click();
        let closure = || println!(\"closure\");
        button.add_Click(closure); button.add_Click(on_click); button.Click();
        button.remove_Click(closure); button.Click();",
        "function\nclosure\nfunction\nfunction\n",
    );
}

/// どちらを呼び出すのかが決まらない場合は、dllに書かれた順番で選んではならない
#[test]
fn ambiguous_calls() {
    let names = &["Test-Members"];
    let dir = &assemble("ambiguous_calls", names);
    check_output(
        dir,
        names,
        "use Members::*;",
        "let both = Both() as IBoth;
        println!(\"{} {} {}\", (both as ILeft).Get(), (both as IRight).Get(), both.Same());
        println!(Both::Pair(1, 2 as System::Object));
        println!(Both::Pair(1, \"a\"));
        println!(Both::One(both as IRight));",
        "1 2 4\nint, object\nint, object\nright\n",
    );
    for (stmt, message, column) in [
        (
            "(Members::Both() as Members::IBoth).Get();",
            "the call of `Get` is ambiguous, because both `ILeft` and `IRight` have it",
            37,
        ),
        (
            "Members::Both::Pair(1, 2);",
            "both `(i32, Object)` and `(Object, i32)` can take the arguments",
            1,
        ),
        (
            "Members::Both::One(Members::Both());",
            "both `(ILeft)` and `(IRight)` can take the arguments",
            1,
        ),
    ] {
        check_error(dir, names, stmt, message, column);
    }
}

/// 宣言で大きさを指定している構造体と、自分自身を含む、誤った構造体。.NETは読み込めないが、コンパイルは終わる
#[test]
fn large_values() {
    let names = &["Test-Members"];
    let dir = &assemble("large_values", names);
    for name in ["Large", "Endless", "Growing<i32>"] {
        let stmt = format!("let v = Vec::<Members::{name}>::new(); println!(v.len());");
        let message = format!("the items of `Vec<{name}>` are too large, because");
        check_error(dir, names, &stmt, &message, 9);
    }
    let stmt = "let v = Vec::<Members::Spreading<i32, i32>>::new(); println!(v.len());";
    write_program(dir, names, "", stmt);
    let mut command = Command::new(env!("CARGO_BIN_EXE_adelie"));
    let output = command.args(["check", "main.ad"]).current_dir(dir).output();
    assert!(output.unwrap().status.success());
}

/// 省略できる引数の既定値と、引数の名前
#[test]
fn default_values() {
    let names = &["Test-Defaults"];
    let dir = &assemble("default_values", names);
    check_output(
        dir,
        names,
        "use Defaults::Level;\nuse Defaults::Size;\nuse Defaults::Values; ",
        "    println!(Values().Name);
    println!(Values(name: \"a\").Name);
    println!(Values { Name: \"b\" }.Name);
    println!(Values::Numbers());
    println!(Values::Numbers(e: 0.5, a: 3));
    println!(Values::Others());
    println!(Values::Others(c: Level::Low));
    println!(Values::Nulls::<i32>());
    println!(Values::Nulls::<string>(b: 1));
    println!(Values::Sum(rest: 5));
    println!(Values::Sum(rest: 5, size: Size { Width: 1, Height: 2 }));
    println!(Values::Default::<i32>());
    println!(Values::Default(x: 2));
    println!(Values::Choose(1));
    println!(Values::Choose(1, b: 2));
    println!(Values::Choose(\"a\"));
    println!(Values::Choose('a'));
    println!(Values::Names(5, 1, 10));",
        "none\na\nb\n-1 4000000000 5000000000 1.5 -2.5\n3 4000000000 5000000000 1.5 0.5\n\
         True A High\nTrue A Low\nTrue\nFalse\n5\n7\n0\n2\none\ntwo\nstring\nobject\n14\n",
    );
    for name in [
        "NoValue",
        "WrongType",
        "WrongSize",
        "NotOptional",
        "Reference",
        "Generic::<i32>",
    ] {
        let stmt = format!("Defaults::Values::{name}();");
        let message = "this function takes 1 argument but 0 arguments were supplied";
        check_error(dir, names, &stmt, message, 1);
    }
}
