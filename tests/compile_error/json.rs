use super::check;

#[test]
fn derive() {
    check(
        "struct A {}\n#[derive(ToJson, FromJson)]\nstruct B { a: Vec<A> } fn main() {}",
        &[
            "cannot derive `ToJson` for `B`, because the type `Vec<A>` of the field `a` does not implement it",
            "help:",
            "add `#[derive(ToJson)]` to `A`",
            "test.ad:2:10\n",
            "cannot derive `FromJson` for `B`",
            "add `#[derive(FromJson)]` to `A`",
            "test.ad:2:18\n",
        ],
    );
    // 配列の長さは型から決まらないので、JSONの配列の長さと合うか調べられない
    check(
        "#[derive(ToJson, FromJson)]\nenum E { A([i32; 2]) } fn main() {}",
        &[
            "cannot derive `FromJson` for `E`, because the type `[i32; 2]` of the field `A.0` does not implement it",
            "test.ad:1:18\n",
        ],
    );
    check(
        "use std::json::{ToJson, Value};\n#[derive(ToJson)] struct S {}\nimpl ToJson for S { fn to_json(&self) -> Value { Value::Null } } fn main() {}",
        &[
            "conflicting implementations of the trait `ToJson` for `S`",
            "test.ad:3:6\n",
        ],
    );
}

#[test]
fn not_implemented() {
    check(
        "struct A {}\nfn main() { println!(std::json::to_string(&A {})); }",
        &[
            "the trait `ToJson` is not implemented for `A`",
            "help:",
            "add `#[derive(ToJson)]` to `A`",
            "test.ad:2:22\n",
        ],
    );
    check(
        "struct A {}\nfn main() { println!(std::json::parse::<Vec<A>>(\"[]\").is_ok()); }",
        &[
            "the trait `FromJson` is not implemented for",
            "add `#[derive(FromJson)]` to `A`",
            "test.ad:2:22\n",
        ],
    );
}

#[test]
fn names() {
    check(
        "fn main() { println!(1.to_json()); }",
        &[
            "no method named `to_json`",
            "help:",
            "use std::json::ToJson;",
            "test.ad:1:24\n",
        ],
    );
    // `Number`と`Object`は、正しくない値を作れない
    check(
        "fn main() { println!(std::json::Number { text: \"x\" }); }",
        &["field `text` of struct `Number` is private"],
    );
    check(
        "use std::json::Object;\nfn main() { println!(Object::new().members.get_Count()); }",
        &["field `members` of struct `Object` is private"],
    );
}
