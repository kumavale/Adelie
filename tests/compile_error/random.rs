//! `std::random`

use super::check;

fn check_main(source: &str, expects: &[&str]) {
    check(
        &format!("use std::random::{{self, Rng}};\nfn main() {{ {source} }}"),
        expects,
    );
}

/// 標準ライブラリの中だけで使うトレイトは、実装する方法の代わりに、使える型を説明する
#[test]
fn unsupported_types() {
    for (stmt, message, help) in [
        (
            "random::range(1);",
            "the trait `Bounds` is not implemented for `i32`",
            "it is implemented only for `Range<T>` and `RangeInclusive<T>`",
        ),
        (
            "random::range(\"a\"..<\"b\");",
            "the trait `Uniform` is not implemented for `string`",
            "it is implemented only for `i8`, ",
        ),
        (
            "random::shuffle(&mut (1..<3));",
            "the trait `Items` is not implemented for `Range<i32>`",
            "it is implemented only for `Vec<T>` and `[T; _]`",
        ),
    ] {
        check_main(stmt, &[message, help, "test.ad:2:13\n"]);
    }
    check_main(
        "random::choose(&(1..<3));",
        &["error[E0301]", "`&Range<{integer}>`", "`&[_]`"],
    );
    check_main(
        "random::choose(&[Vec::from([1])]);",
        &["the trait `Copy` is not implemented for `Vec<{integer}>`"],
    );
}

#[test]
fn arguments() {
    check_main(
        "let v = [1]; random::shuffle(&mut v);",
        &["error[E0603]", "`v` is not declared as mutable"],
    );
    check_main(
        "let rng = Rng::new(); rng.chance(0.5);",
        &["error[E0603]", "`rng` is not declared as mutable"],
    );
    check_main(
        "random::range(1u8..<300);",
        &["literal out of range for `u8`"],
    );
    check_main(
        "let x: string = random::range(1..<3);",
        &["expected `string`, found `{integer}`"],
    );
}
