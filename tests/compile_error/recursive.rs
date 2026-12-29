//! 自分自身を含む、構造体と`enum`

use super::check;

/// 同じ型の値が必ず中に入るので、値を作れない型
#[test]
fn endless() {
    let message = |name: &str, reason: &str| {
        format!("a value of the {name} can never be created, because {reason}")
    };
    let field = |name: &str, field: &str, ty: &str| {
        message(
            name,
            &format!("its field `{field}` always needs another `{ty}`"),
        )
    };
    let variants = |name: &str| message(name, "all of its variants need another recursive value");
    check(
        "struct A { x: i32, next: A } fn main() {}",
        &[
            &field("struct `A`", "next", "A"),
            "help: use `Option<A>` or `Vec<A>` for the field",
            "test.ad:1:8\n",
            "due to 1 previous error",
        ],
    );
    check(
        "struct A { x: B } struct B { x: A } fn main() {}",
        &[
            &field("struct `A`", "x", "B"),
            &field("struct `B`", "x", "A"),
        ],
    );
    check(
        "struct S { t: (i32, S) } fn main() {}",
        &[&field("struct `S`", "t", "(i32, S)")],
    );
    check(
        "enum E { A(E), B { x: i32, y: E } } fn main() {}",
        &[
            &variants("enum `E`"),
            "help: add a variant that does not contain the enum",
            "test.ad:1:6\n",
            "due to 1 previous error",
        ],
    );
    check(
        "enum E { A(S), B(E) } struct S { e: E } fn main() {}",
        &[&variants("enum `E`"), &field("struct `S`", "e", "E")],
    );
    // 型引数の値が、中に必ず入る場合
    check(
        "struct A { x: B<A> } struct B<T> { x: C<i32, T> } struct C<T, U> { x: Vec<T>, y: U } fn main() {}",
        &[&field("struct `A`", "x", "B<A>"), "due to 1 previous error"],
    );
    check(
        "struct A { x: W<A> } enum W<T> { L(T), R { a: i32, b: T } } fn main() {}",
        &[&field("struct `A`", "x", "W<A>")],
    );
    check(
        "struct A { x: W<W<A>> } struct W<T> { v: T } fn main() {}",
        &[&field("struct `A`", "x", "W<W<A>>")],
    );
    check(
        "struct A<T> { x: A<A<T>> } fn main() {}",
        &[
            &field("struct `A`", "x", "A<A<T>>"),
            "the struct `A` contains itself with generic arguments that grow without end",
        ],
    );
}

/// 中の値は別の場所にあるので、`Copy`は実装できない
#[test]
fn copy() {
    check(
        "#[derive(Copy)] struct A { x: i32, next: Option<A> } fn main() {}",
        &[
            "cannot derive `Copy` for `A`, because the field `next` can contain another `A`",
            "help: use `Clone` instead",
            "due to 1 previous error",
        ],
    );
    check(
        "enum L { Node(i32, L), End } impl Copy for L {} fn main() {}",
        &["cannot implement `Copy` for `L`, because the field `Node.1` can contain another `L`"],
    );
    check(
        "#[derive(Copy)] struct A<T> { x: T, b: Option<B<T>> } #[derive(Copy)] struct B<T> { a: (A<T>, i32) } fn main() {}",
        &[
            "for `A<T>`, because the field `b` can contain another `A<T>`",
            "for `B<T>`, because the field `a` can contain another `B<T>`",
        ],
    );
    // `Copy`を実装することは案内しない
    let output = check(
        "struct A { x: i32, next: Option<A> } fn f(_a: A) {} fn main() { let a = A { x: 1, next: None }; f(a); f(a); }",
        &["use of moved value: `a`"],
    );
    assert!(!output.contains("Copy"), "{output}");
}

/// 値を別の場所に入れても、所有権の規則は変わらない
#[test]
fn ownership() {
    let check = |body: &str, expected: &[&str]| {
        let decl = "struct A { x: i32, next: Option<A> } enum L { Node(i32, L), End }";
        check(
            &format!(
                "{decl}\nfn main() {{ let mut a = A {{ x: 1, next: None }}; let l = L::Node(1, L::End); {body} }}"
            ),
            expected,
        );
    };
    check(
        "let b = a.next; println!(a.next.is_some()); println!(b.is_some());",
        &["use of moved value: `a.next`"],
    );
    check(
        "let r = &a.next; a.next = None; println!(r.is_none());",
        &["cannot assign to `a.next` because it is borrowed"],
    );
    check(
        "if let L::Node(_, rest) = l { match rest { _ => () } } match &l { _ => () }",
        &["use of moved value: `l`"],
    );
    check("let r = &a; let b = r.next;", &["cannot move"]);
}
