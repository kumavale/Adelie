//! 配列と`Vec`のパターン

use super::check;

const ONE: &str = "due to 1 previous error";

#[track_caller]
fn check_main(stmts: &str, expect: &[&str]) {
    check(&format!("fn main() {{ {stmts} }}"), expect);
}

/// `let`のパターンと、調べる値。パターンは2行目になる
#[test]
fn shapes() {
    for (pattern, value, messages) in [
        (
            "[a, b]",
            "[1, 2, 3]",
            &[
                "this pattern has 2 elements, but the array has 3",
                "write `_` for each element that is not used, or `..` for the rest",
            ][..],
        ),
        (
            "[a]",
            "[1; 0]",
            &["this pattern has 1 element, but the array has 0"],
        ),
        (
            "[a, .., b]",
            "[1]",
            &["this pattern has at least 2 elements, but the array has 1"],
        ),
        (
            "[a, b]",
            "\"ab\"",
            &["expected an array or a `Vec`, found `string`"],
        ),
        (
            "[a, b]",
            "(1, 2)",
            &["expected an array or a `Vec`, found `({integer}, {integer})`"],
        ),
        (
            "[a, b]",
            "Box::new([1, 2])",
            &[
                "expected an array or a `Vec`, found `Box<[{integer}; 2]>`",
                "match on the value in the `Box`: `match &*x { .. }`",
            ],
        ),
        (
            "mut [a, b]",
            "[1, 2]",
            &["`mut` must be written before each"],
        ),
        (
            "[a, 1, ..]",
            "[1, 2]",
            &["must match all of the values, but `[_, ..<=0]` and `[_, 2..]` are not covered"],
        ),
        (
            "[a, b]",
            "Vec::from([1])",
            &["must match all of the values, but `[]`, `[_]` and `[_, _, _, ..]` are not covered"],
        ),
    ] {
        let expect = [messages, &["test.ad:2:1\n", ONE]].concat();
        check_main(&format!("let \n{pattern} = {value};"), &expect);
    }
    let elements = vec!["_"; 1001].join(", ");
    check_main(
        &format!("let \n[{elements}] = [0; 1001];"),
        &[
            "a pattern can have at most 1000 elements, but this has 1001",
            "test.ad:2:1\n",
            ONE,
        ],
    );
}

#[test]
fn rest() {
    check_main(
        "let [a, \na] = [1, 2];",
        &[
            "the variable `a` is declared more than once",
            "test.ad:2:1\n",
            ONE,
        ],
    );
    check_main(
        "let [.., a, \n..] = [1, 2];",
        &["`..` can be used only once in `[ ]`", "test.ad:2:1\n", ONE],
    );
    check_main(
        "let mut a = 1; [.., a, \n..] = [1, 2];",
        &["`..` can be used only once in `[ ]`", "test.ad:2:1\n", ONE],
    );
    check_main(
        "let (a, rest @ \n..) = (1, 2); 1;",
        &[
            "the rest of the values cannot be stored in a variable",
            "`[first, rest @ ..]`",
            "test.ad:2:1\n",
            ONE,
        ],
    );
    for value in ["[1, 2]", "Vec::from([1])", "&mut Vec::from([1])"] {
        check_main(
            &format!("let [a, \nrest @ ..] = {value} else {{ return; }}; 1;"),
            &[
                "the rest of the elements can be stored only as a reference",
                "`match &v { .. }`",
                "test.ad:2:1\n",
                ONE,
            ],
        );
    }
    check_main(
        "let [a @ .., \nb @ ..] = &[1, 2]; 1;",
        &["`..` can be used only once in `[ ]`", "test.ad:2:5\n", ONE],
    );
    check_main(
        "let [a, \na @ ..] = &[1, 2]; 1;",
        &[
            "the variable `a` is declared more than once",
            "test.ad:2:1\n",
            ONE,
        ],
    );
    check_main(
        "let [a, \n..5] = [1, 2]; 1;",
        &[
            "`..` does not show whether the range includes its end",
            "test.ad:2:1\n",
            ONE,
        ],
    );
}

/// `items`の値を、`arms`で調べた時に、足りない値
#[test]
fn exhaustiveness() {
    for (items, arms, missing) in [
        (
            "Vec<i32>",
            "[1, ..] => {}, [_, _] => {}",
            "`[]`, `[..<=0]`, `[2..]` and 2 more are",
        ),
        ("Vec<i32>", "[_, ..] => {}", "`[]` is"),
        ("Vec<i32>", "[] => {}, [_, .., _] => {}", "`[_]` is"),
        (
            "Vec<string>",
            "[] => {}, [\"a\"] => {}, [_, .., \"b\"] => {}",
            "`[_]` and `[_, .., _]` are",
        ),
        (
            "Vec<bool>",
            "[] => {}, [true, ..] => {}, [.., true] => {}, [false] => {}",
            "`[false, .., false]` is",
        ),
        (
            "Vec<Vec<bool>>",
            "[] | [[], ..] | [_, _, ..] => {}, [[true, ..]] => {}",
            "`[[false, ..]]` is",
        ),
        (
            "[bool; 3]",
            "[true, ..] => {}, [.., true] => {}",
            "`[false, .., false]` is",
        ),
        (
            "[bool; 2]",
            "[true, _] => {}, [_, true] => {}",
            "`[false, false]` is",
        ),
        (
            "Option<[bool; 1]>",
            "None => {}, Some([true]) => {}",
            "`Option::Some([false])` is",
        ),
    ] {
        check(
            &format!("fn f(items: {items}) {{ match \nitems {{ {arms} }} }} fn main() {{}}"),
            &[
                &format!("non-exhaustive patterns: {missing} not covered"),
                "test.ad:2:1\n",
                ONE,
            ],
        );
    }
    for (items, above, pattern) in [
        ("Vec<i32>", "[] => {}, [_, ..] => {}", "[_, _]"),
        ("Vec<i32>", "[_, ..] => {}", "[.., 1]"),
        ("Vec<i32>", "[..] => {}", "[]"),
        ("Vec<i32>", "[1, ..] => {}, [_, 2] => {}", "[1, 2]"),
        ("[i32; 2]", "[_, ..] => {}", "[1, 2]"),
        ("[i32; 2]", "[1, _] => {}", "[1, .., 2]"),
        ("[i32; 0]", "[] => {}", "[..]"),
    ] {
        check(
            &format!(
                "fn f(items: {items}) {{ match items {{ {above}, \n{pattern} => {{}}, _ => {{}} }} }} fn main() {{}}"
            ),
            &[
                "unreachable pattern: the patterns above match all of its values",
                "test.ad:2:1\n",
                ONE,
            ],
        );
    }
    // 組み合わせが多すぎる場合も、終わる
    let row = |i: usize| {
        let items = (0..25).map(|j| if i == j { "[true, ..], " } else { "_, " });
        format!("[{}..] => {{}}, ", items.collect::<String>())
    };
    let rows = (0..25).map(row).collect::<String>();
    check(
        &format!(
            "fn f(v: Vec<Vec<bool>>) {{ match \nv {{ {rows} [.., [true]] => {{}} }} }} fn main() {{}}"
        ),
        &[
            "the patterns for this value are too complex to check",
            "test.ad:2:1\n",
        ],
    );
}

/// 当てはまらない値を扱えない場所
#[test]
fn irrefutable() {
    for (source, name, help) in [
        (
            "fn main() { for \n[a] in Vec::from([Vec::from([1])]) {} }",
            "`for`",
            "use a variable, and `if let` in the body of the loop",
        ),
        (
            "fn main() { let mut a = 1; \n[a] = Vec::from([1]); }",
            "an assignment",
            "assign the variables in the body of `if let`",
        ),
        (
            "fn f(\n[a]: Vec<i32>) {} fn main() {}",
            "a parameter",
            "use a variable, and `match` in the body of the function",
        ),
    ] {
        check(
            source,
            &[
                &format!("the pattern of {name} must match all of the values"),
                "but `[]` and `[_, _, ..]` are not covered",
                help,
                "test.ad:2:1\n",
                ONE,
            ],
        );
    }
}

/// `Copy`ではない要素の移動と、参照
#[test]
fn moves() {
    let moved = "use of moved value: `v`";
    let on_ref = "to use it without moving, match on a reference: `match &x { .. }`";
    for (stmts, messages) in [
        (
            "let v = [N { n: 1 }, N { n: 2 }]; let [a, _] = v; \nv[1].n;",
            &[moved][..],
        ),
        (
            "let v = Vec::from([N { n: 1 }]); if let [a, ..] = v {} \nv.len();",
            &[moved],
        ),
        (
            "let v = Vec::from([N { n: 1 }]); let v = &v; if let [\na, ..] = *v {}",
            &["cannot move a value of type `N` out of a reference", on_ref],
        ),
        (
            "let v = [[N { n: 1 }]]; let [\na] = v[0];",
            &["cannot move a value of type `N` out of an array", on_ref],
        ),
        (
            "let v = [N { n: 1 }]; let f = || { let [\na] = v; a.n }; f();",
            &["cannot move `v` out of a closure"],
        ),
        (
            "let mut v = Vec::from([1]); if let [a, ..] = &v { v.\npush(*a); println!(*a); }",
            &["cannot borrow `v` as mutable because it is already borrowed"],
        ),
        (
            "let v = Vec::from([1]); if let [a, ..] = \n&mut v { *a = 1; }",
            &["`v` is not declared as mutable"],
        ),
    ] {
        let source = format!("struct N {{ n: i32 }} fn main() {{ {stmts} }}");
        let expect = [messages, &["test.ad:2:1\n"]].concat();
        check(&source, &expect);
    }
}
