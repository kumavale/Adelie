//! 引数の名前と、省略できる引数

use super::check;

/// `call`を呼び出した時のエラー。`call`は5文字目から始まる。`rest`は、位置と、その後に続く説明
#[track_caller]
fn check_call(items: &str, call: &str, column: usize, messages: &[&str]) {
    let position = format!("test.ad:3:{column}\n");
    let expect = [messages, &[&position, "due to 1 previous error"]].concat();
    check(&format!("{items}\nfn main() {{\n    {call};\n}}"), &expect);
}

#[test]
fn names() {
    let items = "fn f(first: i32, second: string = \"\") {}";
    for (call, column, messages) in [
        (
            "f(firts: 1)",
            7,
            &[
                "`f` has no parameter named `firts`",
                "there is a similar name: `first`",
            ][..],
        ),
        (
            "f(1, x: 2)",
            10,
            &[
                "`f` has no parameter named `x`",
                "the names of its parameters are `first` and `second`",
            ],
        ),
        (
            "f(1, first: 2)",
            10,
            &[
                "the argument `first` is passed more than once",
                "argument 1 is also passed to it",
            ],
        ),
        (
            "f(second: \"a\", first: 1, second: \"b\")",
            30,
            &["the argument `second` is passed more than once"],
        ),
        (
            "f(second: \"a\", 1)",
            20,
            &[
                "an argument without a name cannot follow an argument with one",
                "write the name of its parameter too, or move it before `second`",
            ],
        ),
        (
            "f(first = 1)",
            7,
            &[
                "use `:` instead of `=` to pass an argument by name",
                "write `first: ..`",
            ],
        ),
        (
            "f(second: 1, first: 1)",
            15,
            &["expected `string`, found `{integer}`"],
        ),
        ("f(second: \"a\")", 5, &["the argument `first` is missing"]),
        ("f()", 5, &["the argument `first` is missing"]),
        (
            "f(1, \"a\", 2)",
            5,
            &["this function takes at most 2 arguments but 3 arguments were supplied"],
        ),
    ] {
        check_call(items, call, column, messages);
    }
    let items = "fn f(a: i32, b: i32, _: i32, c: ...i32) {} fn g() {}";
    for (call, column, message) in [
        (
            "f(b: 1)",
            5,
            "takes at least 3 arguments but 1 argument was",
        ),
        ("f(a: 1, b: 2)", 5, "at least 3 arguments but 2 arguments"),
        ("f(1, 2, 3, 4, c: 5)", 19, "`c` is passed more than once"),
        ("f(1, c: Vec::new())", 5, "takes at least 3 arguments"),
        ("g(x: 1)", 7, "`g` has no parameter named `x`"),
    ] {
        check_call(items, call, column, &[message]);
    }
}

/// 名前を書けない関数
#[test]
fn unnamed() {
    for (call, column, name) in [
        ("Some(value: 1)", 10, "`Some`"),
        ("Box::new(value: 1)", 14, "`new`"),
        ("Vec::from([1]).push(item: 1)", 25, "`push`"),
        ("Vec::from([1]).len(x: 1)", 24, "`len`"),
        ("(|x: i32| x)(x: 1)", 18, "a value of a function type"),
        ("println!(\"{}\", x: 1)", 20, "a macro"),
    ] {
        let message = format!("the arguments of {name} cannot have names");
        check_call("", call, column, &[&message, "remove `"]);
    }
}

#[test]
fn methods() {
    let items = "struct A {} impl A { fn f(&self, a: i32) {} fn g(&self, a: i32 = 1) {} }";
    for (call, column, message) in [
        ("A::f(&A {})", 5, "takes 2 arguments but 1 argument was"),
        (
            "A::g()",
            5,
            "takes at least 1 argument but 0 arguments were",
        ),
        ("A::g(&A {}, 1, 2)", 5, "takes at most 1 argument but 2 arg"),
        (
            "A::f(a: 1)",
            5,
            "pass the value of `self` first, without a name",
        ),
        (
            "A {}.f()",
            10,
            "takes 1 argument but 0 arguments were supplied",
        ),
    ] {
        check_call(items, call, column, &[message]);
    }
}

/// .NETのオーバーロードのあるメソッド
#[test]
fn overloads() {
    for (call, column, messages) in [
        (
            "\"a\".Substring(lenght: 1, startIndex: 0)",
            19,
            &[
                "`Substring` has no parameter named `lenght`",
                "there is a similar name: `length`",
            ][..],
        ),
        (
            "\"a\".Substring(length: 1)",
            9,
            &[
                "no overload of `Substring` takes `(length: {integer})`",
                "available: `(startIndex: i32)`, `(startIndex: i32, length: i32)`",
            ],
        ),
        (
            "System::Text::Json::Nodes::JsonNode::Parse(1)",
            5,
            &["`(string, Nullable<JsonNodeOptions> = .., JsonDocumentOptions = ..)`"],
        ),
    ] {
        check_call("", call, column, messages);
    }
}

/// 既定値の宣言
#[test]
fn default_values() {
    const NOT_GENERIC: &str =
        "a parameter whose type depends on a generic parameter cannot have a default value";
    for (item, column, messages) in [
        (
            "fn f(a: i32 = 1, b: i32) {}",
            18,
            &[
                "a parameter without a default value cannot follow a parameter with one",
                "write its default value too, or change the order of the parameters",
            ][..],
        ),
        (
            "fn f(a: i32 = \"x\") {}",
            15,
            &["expected `i32`, found `string`"],
        ),
        (
            "fn f(a: i32, b: i32 = a) {}",
            23,
            &[
                "cannot use the variable `a` in a default value",
                "receive an `Option` whose default value is `None`",
            ],
        ),
        (
            "fn f(a: i32 = g()) {} fn g() -> i32 { 1 }",
            15,
            &["cannot call a function in a default value"],
        ),
        ("fn f(a: i32 = 1 / 0) {}", 15, &["zero"]),
        ("fn f(a: u8 = 256) {}", 14, &["`u8`"]),
        (
            "fn f(a: ...i32 = 1) {}",
            18,
            &["a variadic parameter cannot have a default value"],
        ),
        ("fn f<T>(a: T, b: Option<T> = None) {}", 30, &[NOT_GENERIC]),
        ("trait T { fn f(&self, a: Self = 1); }", 33, &[NOT_GENERIC]),
        (
            "struct S<T> { x: T } impl<T> S<T> { fn f(x: Vec<T> = 1) {} }",
            54,
            &[NOT_GENERIC],
        ),
        (
            "struct D {} impl Drop for D { fn drop(&mut self) {} } fn f(d: D = D {}) {}",
            67,
            &["a value of type `D` cannot be a default value, because it implements `Drop`"],
        ),
        (
            "trait T { fn f(a: i32); } impl T for i32 { fn f(a: i32 = 1) {} }",
            58,
            &["default values must be written in the declaration of the trait"],
        ),
        (
            "fn g() { let f = |x: i32 = 1| x; }",
            26,
            &["a closure cannot have default values"],
        ),
        ("fn f(a: i32 = ) {}", 15, &["expected"]),
    ] {
        let position = format!("test.ad:1:{column}\n");
        let expect = [messages, &[&position]].concat();
        check(&format!("{item}\nfn main() {{}}"), &expect);
    }
}
