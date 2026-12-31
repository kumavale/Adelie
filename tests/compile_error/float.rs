use super::check;

#[test]
fn mismatched() {
    check("fn main() { let a: f32 = 1.0f64; }", &["error[E0301]"]);
    check("fn main() { let a: f64 = 1.0f32; }", &["error[E0301]"]);
    check("fn main() { let a: f64 = 1; }", &["error[E0301]"]);
    check("fn main() { 1.0f32 + 1.0f64; }", &["error[E0301]"]);
    check("fn main() { true as f64; }", &["error[E0308]"]);
}

#[test]
fn out_of_range() {
    let zeros = "0".repeat(400);
    for (literal, ty) in [
        (format!("1{zeros}.0"), "f64"),
        (format!("1{}.0f32", &zeros[..39]), "f32"),
    ] {
        check(
            &format!("fn main() {{ \n{literal}; }}"),
            &[
                &format!("literal out of range for `{ty}`"),
                "test.ad:2:1\n",
                "due to 1 previous error",
            ],
        );
    }
}
