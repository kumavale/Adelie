use super::check;

#[test]
fn members() {
    let types = "struct S { n: i32, v: Vec<i32> } impl S { fn add(&mut self) {} } fn new() -> Box<S> { Box::new(S { n: 1, v: Vec::new() }) } fn eat(v: Vec<i32>) {}";
    let check_main = |stmts: &str, expects: &[&str]| {
        check(
            &format!("fn main() {{ let b = new(); {stmts} }} {types}"),
            expects,
        )
    };
    check_main(
        "b.f();",
        &["no method named `f` found for type `S`", "test.ad:1:30\n"],
    );
    check_main("b.m;", &["no field `m` on type `S`"]);
    check_main(
        "b.n = 1;",
        &[
            "error[E0603]",
            "cannot assign to field `n`, as `b` is not declared as mutable",
        ],
    );
    check_main(
        "b.add();",
        &["error[E0603]", "`b` is not declared as mutable"],
    );
    check_main(
        "new().n = 1;",
        &["cannot assign to field `n` of a temporary value"],
    );
    check_main("eat(b.v); eat(b.v);", &["use of moved value: `(*b).v`"]);
    check_main("let c = b; b.n;", &["use of moved value: `b`"]);
    check_main(
        "let f = |s: &S| 1; f(&b);",
        &[
            "error[E0301]",
            "help: to use the content of `Box`, write `&**x`",
        ],
    );
    check_main(
        "let mut c = b; let f = |s: &mut S| s.n = 1; let r = &mut c; f(r);",
        &["help: to use the content of `Box`, write `&mut **x`"],
    );
    check_main(
        "let r = &b; eat(r.v);",
        &["cannot move a value of type `Vec<i32>` out of a reference"],
    );
}
