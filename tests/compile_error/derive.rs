use super::check;

#[test]
fn unknown_trait() {
    let not_derivable = |name: &str| format!("the trait `{name}` cannot be derived");
    let check_struct = |name: &str, help: &str| {
        check(
            &format!("#[derive(Copy, {name})]\nstruct S {{}} fn main() {{}}"),
            &[&not_derivable(name), "help:", help, "test.ad:1:16\n"],
        );
    };
    check_struct(
        "Foo",
        "`Clone`, `Copy`, `Debug`, `Default`, `Eq`, `From`, `FromJson`, `Hash`, `Ord` and `ToJson` can be derived",
    );
    check_struct("PartialEq", "derive `Eq` instead");
    check_struct("PartialOrd", "derive `Ord` instead");
    check_struct("Display", "`impl Display for S { .. }`");
}

#[test]
fn target() {
    let expect = "`derive` can be used only for the structs and the enums in the program";
    for item in [
        "fn f() {}",
        "trait A {}",
        "mod m {}",
        "struct S {} #[derive(Eq)] impl S {}",
        "use std::env;",
    ] {
        check(&format!("#[derive(Eq)] {item} fn main() {{}}"), &[expect]);
    }
    check(
        "#[link(name=\"System.Runtime.dll\")] extern {\n#[derive(Eq)] struct A {} } fn main() {}",
        &[expect, "test.ad:2:3\n"],
    );
}

#[test]
fn default_value() {
    check(
        "#[derive(Default)] enum E { A, B } fn main() {}",
        &[
            "no default value is specified for the enum `E`",
            "help:",
            "write `#[default]`",
            "test.ad:1:10\n",
        ],
    );
    check(
        "#[derive(Default)]\nenum E { #[default] A, #[default] B } fn main() {}",
        &["`A` is already the default value of `E`", "test.ad:2:24\n"],
    );
    check(
        "#[derive(Eq)]\nenum E { #[default] A, B } fn main() {}",
        &[
            "`#[default]` of `A` is not used",
            "help:",
            "add `#[derive(Default)]` to `E`",
            "test.ad:2:1\n",
        ],
    );
    check(
        "enum E {\n#[foo] A, B } fn main() {}",
        &["the attribute `foo` cannot be used", "test.ad:2:3\n"],
    );
}

/// 全てのフィールドの型が、同じトレイトを実装している必要がある
#[test]
fn fields() {
    let check_field = |ty: &str, name: &str, expects: &[&str]| {
        let source = format!(
            "struct N {{}}\n#[derive({name})] struct S {{ x: i32, y: {ty} }} fn main() {{}}"
        );
        check(
            &source,
            &[
                &[
                    format!("cannot derive `{name}` for `S`").as_str(),
                    "of the field `y`",
                    "test.ad:2:10\n",
                ],
                expects,
            ]
            .concat(),
        );
    };
    for name in ["Eq", "Clone", "Copy", "Default"] {
        check_field(
            "N",
            name,
            &[
                "the type `N`",
                "help:",
                &format!("add `#[derive({name})]` to `N`"),
            ],
        );
    }
    check_field(
        "Vec<N>",
        "Eq",
        &["the type `Vec<N>`", "help:", "add `#[derive(Eq)]` to `N`"],
    );
    check_field("Vec<i32>", "Copy", &["the type `Vec<i32>`"]);
    check_field(
        "System::DateTime",
        "Default",
        &[
            "the type `DateTime`",
            "help:",
            "`impl Default for DateTime { .. }`",
        ],
    );
    check_field("fn()", "Eq", &["the type `fn()`"]);
    check(
        "struct N {}\n#[derive(Clone)] struct S<T> { x: T, y: Vec<N> } fn main() {}",
        &[
            "cannot derive `Clone` for `S<T>`",
            "the type `Vec<N>` of the field `y`",
            "test.ad:2:10\n",
        ],
    );
}

#[test]
fn conflict() {
    check(
        "#[derive(Eq, Ord, Eq)] struct S {} fn main() {}",
        &[
            "conflicting implementations of the trait `Eq` for `S`",
            "test.ad:1:19\n",
        ],
    );
    check(
        "#[derive(Eq)] struct S {}\nimpl Eq for S { fn eq(&self, x: &S) -> bool { true } } fn main() {}",
        &[
            "conflicting implementations of the trait `Eq` for `S`",
            "help:",
            "also implemented by `#[derive(Eq)]`",
            "test.ad:2:6\n",
        ],
    );
    check(
        "#[derive(Ord)] struct S {} fn main() {}",
        &[
            "the trait `Eq` is not implemented for `S`",
            "help:",
            "`#[derive(Eq, Ord)]`",
            "test.ad:1:10\n",
        ],
    );
}

#[test]
fn syntax() {
    check(
        "#[derive]\nstruct S {} fn main() {}",
        &["error[E0001]", "expected `(`", "test.ad:1:9\n"],
    );
    check(
        "#[derive(Eq Ord)]\nstruct S {} fn main() {}",
        &["error[E0001]", "expected `)`", "test.ad:1:13\n"],
    );
    check(
        "#[derive(1)]\nstruct S {} fn main() {}",
        &["error[E0003]", "test.ad:1:10\n"],
    );
    check(
        "#[derive(Eq)\nstruct S {} fn main() {}",
        &["unclosed delimiter", "test.ad:1:2\n"],
    );
    check(
        "struct S { #[default] x: i32 } fn main() {}",
        &["error[E0003]", "test.ad:1:12\n"],
    );
}
