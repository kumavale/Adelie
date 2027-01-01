//! `adelie fmt`のテスト

use std::fs;
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};

/// 標準入力の`source`を整形する
fn run_stdin(args: &[&str], source: &str) -> Output {
    let mut child = Command::new(env!("CARGO_BIN_EXE_adelie"))
        .args(["fmt", "-"])
        .args(args)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(source.as_bytes())
        .unwrap();
    child.wait_with_output().unwrap()
}

#[track_caller]
fn format(source: &str) -> String {
    let output = run_stdin(&[], source);
    assert!(output.status.success(), "{source}\n{output:?}");
    String::from_utf8(output.stdout).unwrap()
}

/// `source`を整形すると`expected`になり、もう一度整形しても変わらない
#[track_caller]
fn check(source: &str, expected: &str) {
    assert_eq!(format(source), expected);
    assert_eq!(format(expected), expected);
}

/// `fn main() { .. }`の中の1行の書き方
#[track_caller]
fn check_line(source: &str, expected: &str) {
    check(
        &format!("fn main() {{\n{source}\n}}"),
        &format!("fn main() {{\n    {expected}\n}}\n"),
    );
}

#[test]
fn operators() {
    for (source, expected) in [
        ("let a=1+2 * -b;", "let a = 1 + 2 * -b;"),
        ("a+=& b;", "a += &b;"),
        ("a = * b-*c;", "a = *b - *c;"),
        ("a = b&c&&d|e||!f;", "a = b & c && d | e || !f;"),
        ("a = b>>1>>=2;", "a = b >> 1 >>= 2;"),
        ("a = b > > c;", "a = b > > c;"),
        ("a>=b; a> =b;", "a >= b; a > = b;"),
        ("a = & & b; a = &&b;", "a = & &b; a = &&b;"),
        ("return-1;", "return -1;"),
        ("if a {} -1;", "if a {} -1;"),
        (
            "let a = if b { 1 } else { 2 }-1;",
            "let a = if b { 1 } else { 2 } - 1;",
        ),
        ("for i in 0 ..<n+1 {}", "for i in 0..<n + 1 {}"),
        ("v[ 1 .. ]; v[..]; v[..<-1];", "v[1..]; v[..]; v[..<-1];"),
        (
            "match a { 1.. if b => c, 1..=>d }"
                .replace("..=>", ".. =>")
                .as_str(),
            "match a { 1.. if b => c, 1.. => d }",
        ),
        ("a . b ( ) ? . c [ 0 ] ( 1 );", "a.b()?.c[0](1);"),
        (
            "a.0 .1; 10i64 .abs(); 1. .abs();",
            "a.0.1; 10i64.abs(); 1. .abs();",
        ),
        ("a as i32<b; self.a<b;", "a as i32 < b; self.a < b;"),
    ] {
        check_line(source, expected);
    }
}

#[test]
fn delimiters() {
    for (source, expected) in [
        ("f( a,b , );", "f(a, b,);"),
        ("let a = [ 0 ;3 ];", "let a = [0; 3];"),
        ("println ! ( \"a\",1 );", "println!(\"a\", 1);"),
        ("let a=A{b:1,..c};", "let a = A { b: 1, ..c };"),
        ("let a = { };", "let a = {};"),
        ("f({a}); f(&{a});", "f({ a }); f(&{ a });"),
        ("A{a:1}.f();", "A { a: 1 }.f();"),
        ("if(a){b}else if(c){d}", "if (a) { b } else if (c) { d }"),
        ("'a:loop{break 'a;}", "'a: loop { break 'a; }"),
        ("{;}", "{ ; }"),
    ] {
        check_line(source, expected);
    }
    check(
        "use a :: { b , c::{d,e} , f::* } ;pub  use g;",
        "use a::{b, c::{d, e}, f::*}; pub use g;\n",
    );
    check(
        "#[ derive( Eq,Clone ) ]struct A(pub( crate )i32,);",
        "#[derive(Eq, Clone)] struct A(pub(crate) i32,);\n",
    );
    check(
        "#[link(name=\"a\")]extern{impl A{fn .ctor( a:i32 ){}}}",
        "#[link(name = \"a\")] extern { impl A { fn .ctor(a: i32) {} } }\n",
    );
}

/// 型引数の`<`と、比較の`<`は、周りのトークンから区別する
#[test]
fn generics() {
    for (source, expected) in [
        ("let a:Vec< Vec<i32> >=b;", "let a: Vec<Vec<i32>> = b;"),
        ("let a:Vec<Vec<i32>>=b;", "let a: Vec<Vec<i32>> = b;"),
        ("a::< [i32;3] , _ >(1);", "a::<[i32; 3], _>(1);"),
        ("if a<b&&c>d {}", "if a < b && c > d {}"),
        ("f(a<b,c>d);", "f(a < b, c > d);"),
        ("f(a<b,c>(d));", "f(a < b, c > (d));"),
        ("f(a<b,c>-d);", "f(a < b, c > -d);"),
        ("f(A<b,C>=d);", "f(A < b, C >= d);"),
        ("let a = b as Vec<T>;", "let a = b as Vec<T>;"),
        ("let a = <T as A>::b;", "let a = <T as A>::b;"),
        ("a::< <T as A>::B>();", "a::< <T as A>::B>();"),
        ("let a:fn( &T )->Vec<T>=b;", "let a: fn(&T) -> Vec<T> = b;"),
    ] {
        check_line(source, expected);
    }
    check(
        "impl < T:Copy+Eq > A < T,Output=B<T> > for [ T ]where T:C{}",
        "impl<T: Copy + Eq> A<T, Output = B<T>> for [T] where T: C {}\n",
    );
    check("impl<T>[T] {}", "impl<T> [T] {}\n");
    check("impl<T>(T,) {}", "impl<T> (T,) {}\n");
    check(
        "fn f<A,B>( a:&mut A )->!{}",
        "fn f<A, B>(a: &mut A) -> ! {}\n",
    );
    check("fn f()->&dyn A;", "fn f() -> &dyn A;\n");
}

#[test]
fn closures() {
    for (source, expected) in [
        ("let a=| x,y:i32 |x+y;", "let a = |x, y: i32| x + y;"),
        ("f(||1);", "f(|| 1);"),
        ("f(|(a,b)|-a);", "f(|(a, b)| -a);"),
        ("f(a|b,c|d);", "f(a | b, c | d);"),
        ("f(|_|{a});", "f(|_| { a });"),
        ("let a=| |1;", "let a = | | 1;"),
    ] {
        check_line(source, expected);
    }
}

#[test]
fn patterns() {
    check(
        "fn main(){match a{\n|1|2=>{},\nA{b,..}|B(_)if c=>1,\nd@1..<=3=>-1,\n[a,..,b]=>{}\n..<0=>a,\n}}",
        "\
fn main() { match a {
    | 1 | 2 => {},
    A { b, .. } | B(_) if c => 1,
    d @ 1..<=3 => -1,
    [a, .., b] => {}
    ..<0 => a,
} }
",
    );
}

#[test]
fn indentation() {
    let expected = "\
use a::{
    b,
    c::{
        d,
    },
};

/// text
#[derive(Clone)]
pub(crate) struct A<T>
where
    T: B,
    T: C,
{
    /// text
    pub(crate) a: i32,
    b: T,
}

pub(crate) fn f(
    a: i32,
    b: fn(i32) -> i32,
) -> i32 {
    if a
        && b
    {
        c
    } else if let A { a } = b {
        c;
    }
    let a =
        if b { 1 } else { 2 };
    let a = b
        + c
        + d(
            1,
        );
    let a = match b {
        A { a }
        | B => 1,
        C
            if a
            && b =>
        {
            1
        }
        D =>
            2,
        E => {
            3
        }
        // comment
    };
    a.b(|c| {
        d
    }, e(
        f,
    ))
    .g();
    a
        // comment
        .b()
        .c(|d| {
            e
        })
        .f();
    #[test]
    fn g<
        A,
        B,
    >() {}
    match a {
        A => 1,
    }
    *b = 1;
    (a, b) = (
        c, d,
    );
}

// comment
";
    // 字下げを全てなくしても、元に戻る
    let lines = expected.lines().map(str::trim_start);
    check(&lines.collect::<Vec<_>>().join("\n"), expected);
}

/// 改行する場所を変えるのは、`{`と`else`の前と、中に何もない括弧だけ
#[test]
fn line_breaks() {
    check(
        "\
fn f()
{
if a
{
b
}
else
{
}
let a =
{
c
};
foo(
{
d
}, A
{
b: 1 })
}
",
        "\
fn f() {
    if a {
        b
    } else {}
    let a = {
        c
    };
    foo(
        {
            d
        }, A {
            b: 1 })
}
",
    );
    // コメントは、他の行に移さない
    let source = "fn f() // a\n{ // b\n    if c {} // d\n    else {\n        // e\n    }\n}\n";
    check(source, source);
}

#[test]
fn empty_lines() {
    check(
        "\n\n// a\n\n\n\nfn main() {\n\n\n    a;\n\n\n    b; \n  \n}\n\n\n",
        "// a\n\nfn main() {\n    a;\n\n    b;\n}\n",
    );
    check("", "");
    check("\n \n", "");
    check("// a", "// a\n");
}

#[test]
fn comments() {
    check(
        "fn main(){//a\n1;   // b\n/* c */2;/*d*/f(/* e */1,/* f */);\n  /* g\n   h */\n}  ",
        "\
fn main() { //a
    1; // b
    /* c */ 2; /*d*/ f(/* e */ 1, /* f */);
    /* g
   h */
}
",
    );
    // そろえてあるコメントは、そろえたままにする
    check(
        "fn main() {\n  a;      // a\n  bbb=1;  // b\n  c; // c\n\n  d;   // d\n}\n",
        "fn main() {\n    a;       // a\n    bbb = 1; // b\n    c; // c\n\n    d; // d\n}\n",
    );
    check(
        "fn main() {\n  \"あ\";  // a\n  a;     // b\n}\n",
        "fn main() {\n    \"あ\"; // a\n    a;    // b\n}\n",
    );
}

/// 文字列の中は変えない
#[test]
fn strings() {
    let source = "fn main() {\n    f(\"a  {b+c}\n  d  \", r#\"\n\"  \"#, ' ', b' ');\n}\n";
    check(source, source);
}

#[test]
fn line_endings() {
    check("fn main() {\r\n a;}", "fn main() {\r\n    a; }\r\n");
    check("fn main() {\n a;\r\n}\r\n", "fn main() {\n    a;\n}\n");
}

/// 字句解析のエラーや、対応していない括弧がある場合は、整形しない
#[test]
fn wrong_sources() {
    for (source, message) in [
        ("fn main() {", "this file contains an unclosed delimiter"),
        ("fn main() )", "unexpected closing delimiter: `)`"),
        ("fn main() { \"a }", "unterminated"),
        ("/* a", "unterminated block comment"),
    ] {
        let output = run_stdin(&[], source);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(1), "{source}");
        assert!(output.stdout.is_empty(), "{source}");
        assert!(stderr.contains(message), "{stderr}");
    }
    // 構文エラーがあっても、整形できる
    check("fn (] {}".replace(']', ")").as_str(), "fn() {}\n");
    check("a < b < c <", "a < b < c <\n");
}

/// 何重にも入れ子になっていても、時間がかかりすぎたり、巨大な出力になったりしない
#[test]
fn deep_sources() {
    let count = 3000;
    for (begin, end) in [
        ("(\n", "\n)"),
        ("a<", ""),
        ("|(", ")"),
        ("{", "}"),
        ("a::<", ">"),
    ] {
        let source = begin.repeat(count) + "x" + &end.repeat(count);
        let output = format(&source);
        assert!(output.len() < count * 1000, "{begin}: {}", output.len());
        assert_eq!(format(&output), output, "{begin}");
    }
}

/// テストごとの、空のディレクトリ
fn work_dir(name: &str) -> PathBuf {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join("fmt")
        .join(name);
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).unwrap();
    dir
}

fn run(dir: &Path, args: &[&str]) -> (Option<i32>, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_adelie"))
        .arg("fmt")
        .args(args)
        .current_dir(dir)
        .stdin(Stdio::null())
        .output()
        .unwrap();
    assert!(output.stdout.is_empty(), "{output:?}");
    let stderr = String::from_utf8(output.stderr).unwrap();
    (output.status.code(), stderr.replace("\r\n", "\n"))
}

#[test]
fn files() {
    let dir = work_dir("files");
    fs::create_dir(dir.join("a")).unwrap();
    let files = [
        (
            "main.ad",
            "\u{feff}mod a;fn main(){}\n",
            "\u{feff}mod a; fn main() {}\n",
        ),
        ("a.ad", "mod b;\nmod c;\n", "mod b;\nmod c;\n"),
        ("a/b.ad", "fn f( ){}\n", "fn f() {}\n"),
        ("a/c.ad", "fn  f() {}\n", "fn f() {}\n"),
        ("other.ad", "fn  f(){}", "fn  f(){}"),
    ];
    for (path, source, _) in files {
        fs::write(dir.join(path), source).unwrap();
    }

    let (code, stderr) = run(&dir, &["--check", "main.ad"]);
    assert_eq!(code, Some(1));
    for expected in [
        "Formatting 'main.ad'\n",
        "error[E0907]: this line is not formatted\n --> main.ad:1:1\n",
        " --> a/b.ad:1:1\n",
        " --> a/c.ad:1:1\n",
        "help: write it as `fn f() {}`",
        "error: 3 files are not formatted: use `adelie fmt` to format\n",
    ] {
        assert!(stderr.contains(expected), "{expected}: {stderr}");
    }
    for (path, source, _) in files {
        assert_eq!(fs::read_to_string(dir.join(path)).unwrap(), source);
    }

    let (code, stderr) = run(&dir, &["-q", "main.ad"]);
    assert_eq!((code, stderr.as_str()), (Some(0), ""));
    for (path, _, expected) in files {
        assert_eq!(fs::read_to_string(dir.join(path)).unwrap(), expected);
    }
    assert_eq!(
        run(&dir, &["-q", "--check", "main.ad"]),
        (Some(0), String::new())
    );

    // 最初のファイル以外を指定した場合は、`mod b;`のファイルを探す場所が分からないので、そのファイルだけを整形する
    fs::write(dir.join("a.ad"), "mod  b;\nmod c;\n").unwrap();
    assert_eq!(
        run(&dir, &["-q", "a.ad", "other.ad"]),
        (Some(0), String::new())
    );
    assert_eq!(
        fs::read_to_string(dir.join("a.ad")).unwrap(),
        "mod b;\nmod c;\n"
    );
    assert_eq!(
        fs::read_to_string(dir.join("other.ad")).unwrap(),
        "fn f() {}\n"
    );
}

/// 1つでもエラーがある場合は、どのファイルも変えない
#[test]
fn errors() {
    let dir = work_dir("errors");
    fs::write(dir.join("a.ad"), "fn f( ) {}").unwrap();
    fs::write(dir.join("b.ad"), "fn f( ) {").unwrap();
    for (args, message) in [
        (["a.ad", "b.ad"], "this file contains an unclosed delimiter"),
        (["a.ad", "c.ad"], "error[E0902]: c.ad: "),
    ] {
        let (code, stderr) = run(&dir, &args);
        assert_eq!(code, Some(1));
        assert!(stderr.contains(message), "{stderr}");
    }
    assert_eq!(fs::read_to_string(dir.join("a.ad")).unwrap(), "fn f( ) {}");
}

#[test]
fn stdin_check() {
    for (source, code) in [("fn f() {}\n", 0), ("fn f() {}", 1)] {
        let output = run_stdin(&["--check"], source);
        assert_eq!(output.status.code(), Some(code));
        assert!(output.stdout.is_empty());
    }
}

/// `dir`の中の、拡張子が`extension`のファイル
fn find_files(dir: &Path, extension: &str, found: &mut Vec<PathBuf>) {
    for entry in fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() {
            find_files(&path, extension, found);
        } else if path.extension().is_some_and(|found| found == extension) {
            found.push(path);
        }
    }
}

/// 標準ライブラリ、サンプル、テスト、ベンチマークと、文法の見本は、整形してある。違う場合は、`cargo run -- fmt <FILE>`で整形する
#[test]
fn repository() {
    let mut found = vec![];
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    for dir in ["library", "examples", "tests", "benches", "src"] {
        find_files(&root.join(dir), "ad", &mut found);
    }
    assert!(found.len() > 150, "{}", found.len());
    // コメントの前後に空白を入れない書き方を確かめるためのファイル
    found.retain(|path| !path.ends_with("tests/comment.ad"));
    // Windowsでは、コマンドの長さに上限がある
    let paths = found.iter().map(|path| path.strip_prefix(root).unwrap());
    let args = ["-q", "--check"].into_iter();
    let args = args.chain(paths.map(|path| path.to_str().unwrap()));
    let (code, stderr) = run(root, &args.collect::<Vec<_>>());
    assert_eq!(code, Some(0), "{stderr}");
}

/// ドキュメントの中のコードも、整形してある
#[test]
fn docs() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut found = vec![];
    find_files(&root.join("docs/src"), "md", &mut found);
    find_files(&root.join("library/std"), "ad", &mut found);
    let dir = work_dir("docs");
    let mut codes = vec![];
    for path in found {
        let source = fs::read_to_string(&path).unwrap();
        // コードの始まりの行の、```` ``` ````より前の部分
        let mut prefix = None;
        for (i, line) in source.lines().enumerate() {
            match prefix {
                None => {
                    let start = line.split_once("```rust").filter(|(_, kind)| {
                        // `ignore`のコードも整形しておく
                        kind.is_empty() || kind.starts_with(',')
                    });
                    if let Some((found, _)) = start {
                        prefix = Some(found);
                        codes.push((format!("{}:{}", path.display(), i + 2), String::new()));
                    }
                }
                Some(found) if line.strip_prefix(found) == Some("```") => prefix = None,
                Some(found) => {
                    // `///`だけの行もある
                    let line = line.strip_prefix(found).unwrap_or_default();
                    let (_, code) = codes.last_mut().unwrap();
                    *code += &format!("{line}\n");
                }
            }
        }
    }
    assert!(codes.len() > 400, "{}", codes.len());
    let names = (0..codes.len()).map(|i| format!("{i}.ad"));
    let names = names.collect::<Vec<_>>();
    for (name, (_, code)) in names.iter().zip(&codes) {
        fs::write(dir.join(name), code).unwrap();
    }
    let args = ["-q", "--check"].into_iter();
    let args = args.chain(names.iter().map(String::as_str));
    let (_, stderr) = run(&dir, &args.collect::<Vec<_>>());
    let is_wrong = |name: &String| stderr.contains(&format!("--> {name}:"));
    let wrong = names.iter().zip(&codes).filter(|(name, _)| is_wrong(name));
    let wrong = wrong.map(|(_, (position, _))| position).collect::<Vec<_>>();
    assert!(wrong.is_empty(), "{wrong:#?}\n{stderr}");
}
