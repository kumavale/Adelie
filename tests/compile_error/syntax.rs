use super::check;

#[test]
fn delimiters() {
    check(
        "fn main() {\n    println!(1;\n}\n",
        &[
            "expected `)`, but got `}`",
            "test.ad:3:1\n",
            "unclosed delimiter",
            "test.ad:2:13\n",
        ],
    );
    check(
        "fn main() {}\n}\n",
        &["unexpected closing delimiter: `}`", "test.ad:2:1\n"],
    );
    check(
        "fn main() { foo(1,",
        &["unclosed delimiter", "test.ad:1:16\n"],
    );
}

#[test]
fn deep_nesting() {
    let nest = |before: &str, center: &str, after: &str| {
        [&before.repeat(5000), center, &after.repeat(5000)].concat()
    };
    for expr in [
        nest("(", "1", ")"),
        nest("-", "1", ""),
        nest("|| ", "1", ""),
        nest("f(", "1", ")"),
        nest("println!(", "1", ")"),
        nest("a = ", "1", ""),
        nest("", "1", " + 1"),
        nest("", "true", " || true"),
        nest("true && ", "true", ""),
        nest("", "1", " as i32"),
        nest("", "1", ".clone()"),
        nest("", "1", "[0]"),
        nest("", "1", "?"),
        nest("{", "", "}"),
        nest("if true {", "", "}"),
        nest("", "if true {}", " else if true {}"),
        nest("match 1 { _ => ", "1", "}"),
        nest("loop {", "", "}"),
        format!("match 1 {{ {} => 1 }}", nest("Some(", "1", ")")),
        format!("1 as {}", nest("Vec<", "i32", ">")),
        format!("1 as {}", nest("fn() -> ", "i32", "")),
    ] {
        check(
            &format!("fn main() {{ let mut a = 1; let b = {expr}; }}"),
            &["the code is nested too deeply", "the limit is 500 levels"],
        );
    }
    let main = "fn main() {}\n";
    for item in [
        nest("mod a {", "", "}"),
        format!("use {};", nest("a::{", "b", "}")),
    ] {
        check(
            &format!("{main}{item}"),
            &["the code is nested too deeply", "test.ad:2:"],
        );
    }
}

#[test]
fn long_line() {
    let source = format!("fn main() {{{}let a: i32 = 'x'; }}", " ".repeat(100000));
    check(&source, &["error[E0012]", "test.ad:1:100016\n"]);
}

#[test]
fn end_of_file() {
    check("fn main()", &["expected `{`, but got `end of file`"]);
    check(
        "fn main() {} struct A",
        &["expected `{`, but got `end of file`"],
    );
    check(
        "fn main() {} enum A",
        &["expected `{`, but got `end of file`"],
    );
    check(
        "fn main() {} mod a",
        &["expected `{`, but got `end of file`"],
    );
    check(
        "fn main() {} fn",
        &["expected identifier, but got `end of file`"],
    );
}
