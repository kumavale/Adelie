//! 文字列を変換する`parse`

use super::check;

fn check_main(source: &str, expects: &[&str]) {
    check(
        &format!("fn main() {{ {source} }} struct A {{ n: i32 }}"),
        expects,
    );
}

/// 変換する型が分からない場合
#[test]
fn unknown_type() {
    check_main(
        "\"1\".parse();",
        &[
            "type annotations needed for the generic arguments of `parse`",
            "test.ad:1:17\n",
            "`parse::<i32>`",
        ],
    );
    check_main(
        "let a = \"1\".parse().unwrap();",
        &["type annotations needed for `a`", "test.ad:1:17\n"],
    );
}

/// 変換できない型の場合。エラーの型が決まらないことではなく、`FromStr`がないことを報告する
#[test]
fn not_implemented() {
    for stmt in [
        "let a: A = \"1\".parse().unwrap();",
        "let a = \"1\".parse::<A>();",
        "let a = \"1\".parse::<A>().unwrap_err();",
        "if let Err(e) = \"1\".parse::<A>() { println!(e); }",
    ] {
        check_main(
            stmt,
            &[
                "the trait `FromStr` is not implemented for `A`",
                "help: implement the trait: `impl std::str::FromStr for A { .. }`",
            ],
        );
    }
}

#[test]
fn mismatch() {
    check_main(
        "let a: i32 = \"1\".parse();",
        &["expected `i32`, found `Result<_, _>`"],
    );
    check_main(
        "let a: Result<i32, string> = \"1\".parse();",
        &["expected the associated type `Err` of `i32` to be `string`, found `ParseError`"],
    );
    check_main(
        "\"1\".parse::<i32, i32>();",
        &["`parse` takes 1 generic argument but 2 generic arguments"],
    );
}
