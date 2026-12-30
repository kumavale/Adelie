use super::check;

#[test]
fn length() {
    check(
        "fn main() { let a: [i32; 3] = [1, 2]; }",
        &[
            "error[E0012]: expected `[i32; 3]`, found `[i32; 2]`",
            "test.ad:1:17\n",
        ],
    );
    check(
        "fn f(a: &[i32; 2]) {} fn main() { f(&[1, 2, 3]); }",
        &[
            "error[E0012]: expected `&[i32; 2]`, found `&[i32; 3]`",
            "test.ad:1:37\n",
        ],
    );
    check(
        "fn main() { [1, 2] == [1, 2, 3]; }",
        &["error[E0024]", "`[{integer}; 2]` == `[{integer}; 3]`"],
    );
    let help = "help: use `Vec` if the length is decided when the program runs";
    check(
        "fn main() { let n = 3; let a = [0; n]; }",
        &[
            "the length of an array must be a constant, but `n` is a variable",
            "test.ad:1:36\n",
            help,
        ],
    );
    check(
        "fn main() { let a = [0; f()]; } fn f() -> i32 { 1 }",
        &[
            "cannot call a function in the length of an array, because it must be a constant",
            "test.ad:1:25\n",
            help,
        ],
    );
    check(
        "fn main() { [0; -1]; }",
        &[
            "the length of an array cannot be negative",
            "test.ad:1:17\n",
            "help: the length is `-1`",
        ],
    );
    check(
        "fn main() { [0; \"a\"]; }",
        &["error[E0012]: expected `i32`, found `string`"],
    );
    check(
        "struct S { a: [i32; x?] } fn main() {}",
        &["test.ad:1:21\n", "due to 1 previous error"],
    );
    check(
        "fn f(a: [i32; ]) {} fn main() {}",
        &[
            "the length of the array is missing",
            "due to 1 previous error",
        ],
    );
    check(
        "fn f(a: [i32; 1 2]) {} fn main() {}",
        &["expected `]`, found `2`", "due to 1 previous error"],
    );
    // 標準ライブラリだけで使える書き方
    check(
        "fn f(a: [i32; _]) {} fn main() {}",
        &["test.ad:1:15\n", "due to 1 previous error"],
    );
    let too_long = "the length of an array must be at most 2147483591";
    check(
        "fn main() { [0; 2147483592]; }",
        &[too_long, "test.ad:1:17\n"],
    );
    check(
        "fn f(a: [i32; 99999999999999999999999999]) {} fn main() {}",
        &[too_long, "test.ad:1:15\n"],
    );
}

#[test]
fn index() {
    check(
        "fn main() { let a = [1, 2]; a[2]; }",
        &[
            "index out of bounds: the length is 2, but the index is 2",
            "test.ad:1:31\n",
        ],
    );
    check(
        "fn main() { let mut a = [1, 2]; a[-1] = 0; }",
        &["but the index is -1", "test.ad:1:35\n"],
    );
    check(
        "fn main() { let a = [1, 2]; a[\"0\"]; }",
        &["error[E0012]", "test.ad:1:31\n"],
    );
}

#[test]
fn items() {
    check(
        "fn main() { let a = [1, \"x\"]; }",
        &[
            "error[E0012]: expected `{integer}`, found `string`",
            "test.ad:1:25\n",
        ],
    );
    check(
        "fn main() { let a: [string; 2] = [\"a\", 1]; }",
        &[
            "error[E0012]: expected `string`, found `{integer}`",
            "test.ad:1:40\n",
        ],
    );
    check(
        "fn main() { let a = []; }",
        &["type annotations needed", "due to 1 previous error"],
    );
    check(
        "fn main() { []; }",
        &["type annotations needed", "test.ad:1:13\n"],
    );
    check(
        "fn main() { let mut x = 1; let a = [&mut x]; }",
        &[
            "cannot store a `&mut` reference in an array",
            "help: a `&mut` reference can only be used as a variable, a parameter or a result",
            "test.ad:1:36\n",
        ],
    );
    check(
        "fn main() { let v: Vec<i32> = Vec::new(); let a = [v; 3]; }",
        &[
            "cannot repeat a value of type `Vec<i32>`, because it does not implement `Copy`",
            "test.ad:1:52\n",
        ],
    );
}

#[test]
fn ownership() {
    check(
        "fn main() { let a = [1, 2]; let b = a; a[0]; }",
        &["use of moved value: `a`", "test.ad:1:40\n"],
    );
    check(
        "fn main() { let a = [Vec::<i32>::new()]; let b = a[0]; }",
        &[
            "cannot move a value of type `Vec<i32>` out of an array",
            "test.ad:1:51\n",
        ],
    );
    check(
        "fn main() { let a = [1, 2]; for x in a {} for x in a {} }",
        &[
            "use of moved value: `a`",
            "iterate over a reference: `for .. in &a`",
        ],
    );
    check(
        "fn main() { let a = [1, 2]; a[0] = 3; }",
        &[
            "error[E0030]: cannot assign to an element of an array",
            "test.ad:1:29\n",
        ],
    );
    check(
        "fn f() -> &[i32; 2] { let a = [1, 2]; &a } fn main() {}",
        &["cannot return a reference to the local variable `a`"],
    );
    check(
        "struct S {} fn main() { let a = [S {}]; for x in a.iter() { let _s: S = x; } }",
        &["expected `S`, found `&S`"],
    );
}

#[test]
fn syntax() {
    check(
        "fn f(a: [i32]) {} fn main() {}",
        &[
            "a slice can be used only as a reference",
            "write `&[T]` to refer to elements",
            "test.ad:1:9\n",
            "due to 1 previous error",
        ],
    );
    check(
        "fn main() { [1 2]; }",
        &[
            "error[E0008]: expected `,` or `]`, found `2`",
            "due to 1 previous error",
        ],
    );
    check(
        "fn f(a: [i32, 3]) {} fn main() {}",
        &["error[E0001]: expected `;`, found `,`"],
    );
    check("fn main() { [1, 2; 3]; }", &["error[E0008]", "found `;`"]);
    check("fn main() { let a = [1, 2", &["unclosed delimiter"]);
    check(
        "fn main() { let mut a = [1]; a.push(2); }",
        &["error[E0014]: no method named `push` found for type `[{integer}; 1]`"],
    );
}

#[test]
fn traits() {
    check(
        "trait T {} impl<A> T for [A; 3] {} impl T for [i32; 3] {} fn main() {}",
        &["conflicting implementations of the trait `T` for `[i32; 3]`"],
    );
    check(
        "#[derive(Default)] struct S { a: [i32; 3] } fn main() {}",
        &["cannot derive `Default` for `S`", "`[i32; 3]`"],
    );
}
