use super::check;

#[test]
fn mismatched() {
    check("fn main() { let a: f32 = 1.0f64; }", &["error[E0012]"]);
    check("fn main() { let a: f64 = 1.0f32; }", &["error[E0012]"]);
    check("fn main() { let a: f64 = 1; }", &["error[E0012]"]);
    check("fn main() { 1.0f32 + 1.0f64; }", &["error[E0012]"]);
    check("fn main() { true as f64; }", &["error[E0020]"]);
}
