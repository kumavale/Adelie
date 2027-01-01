//! コンパイラが見つけた直し方(`error::Fix`)を、ファイルの編集に変える。
//! 確実に直せない書き方の場合は、何も提案しない

mod expr;
mod insert;

use crate::doc::reader::Reader;
use crate::error::{Errors, Fix, Place, printable};
use crate::lsp::edit::{Edits, TextEdit};
use crate::lsp::position::Lines;
use crate::lsp::worker::QuickFix;
use crate::source::{self, Source, SourceFile, canonicalize};
use crate::syntax::keyword::Keyword;
use crate::syntax::token::{Delimiter, LiteralKind, Token, TokenKind};
use std::cell::{OnceCell, RefCell};
use std::collections::HashMap;
use std::ops::Range;
use std::path::{Path, PathBuf};
use std::rc::Rc;

/// 直し方の名前に表示するコードの、長さの上限
const MAX_SHOWN: usize = 50;

/// 誤りのあるファイル
pub struct ErrorFile<'e> {
    /// `canonicalize`したパス
    pub key: PathBuf,
    pub lines: Lines<'e>,
    file: &'e SourceFile,
    /// 直し方がある場合だけ、字句解析をする
    source: OnceCell<Source>,
}

impl<'e> ErrorFile<'e> {
    fn new(file: &'e SourceFile) -> Self {
        ErrorFile {
            key: canonicalize(&file.path),
            lines: Lines::new(&file.text),
            file,
            source: OnceCell::new(),
        }
    }

    fn source(&self) -> &Source {
        self.source.get_or_init(|| {
            let errors = Rc::new(RefCell::new(Errors::new()));
            source::tokenize(self.file.path.clone(), self.file.text.clone(), &errors)
        })
    }
}

/// 誤りのあるファイルの一覧。キーは、エラーの中のパス
#[derive(Default)]
pub struct ErrorFiles<'e>(HashMap<&'e str, ErrorFile<'e>>);

impl<'e> ErrorFiles<'e> {
    /// `place`があるファイル。標準ライブラリは、コンパイラに埋め込まれていて、ファイルを開けないので`None`
    pub fn get(&mut self, place: &'e Place) -> Option<&ErrorFile<'e>> {
        let file = &*place.file;
        let is_file = Path::new(&file.path).is_absolute();
        is_file.then(|| {
            &*self
                .0
                .entry(&file.path)
                .or_insert_with(|| ErrorFile::new(file))
        })
    }

    /// `place`にある誤りを、`fix`で直す編集
    pub fn convert(&mut self, place: &'e Place, fix: &'e Fix) -> Option<QuickFix> {
        // 宣言は、誤りとは別のファイルにあることもある
        let place = match fix {
            Fix::Mutable(place) | Fix::Derive(place, _) => place,
            _ => place,
        };
        let file = self.get(place)?;
        let (title, changes) = Converter::new(file.source()).convert(&place.bytes, fix)?;
        let mut edits = Edits::default();
        for (bytes, text) in changes {
            let range = [bytes.start, bytes.end].map(|offset| file.lines.position(offset));
            if !edits.add(&file.key, TextEdit { range, text }) {
                return None;
            }
        }
        Some(QuickFix {
            title: printable(&title),
            edits,
        })
    }
}

/// 書き換える範囲と、新しい内容
type Change = (Range<usize>, String);

struct Converter<'s> {
    reader: Reader<'s>,
    tokens: &'s [Token],
    text: &'s str,
}

impl<'s> Converter<'s> {
    fn new(source: &'s Source) -> Self {
        Converter {
            reader: Reader::new(source),
            tokens: &source.tokens,
            text: &source.file.text,
        }
    }

    /// 直し方の名前と、その編集
    fn convert(&self, place: &Range<usize>, fix: &Fix) -> Option<(String, Vec<Change>)> {
        match fix {
            Fix::Name { from, to } => self.rename(place, from, to),
            Fix::Expr(template) => {
                let (old, new) = self.rewrite(place, template)?;
                Some((self.title_of_change(&old, &new), vec![(old, new)]))
            }
            Fix::Replace(text) => self.replace(place, text),
            Fix::Append(text) => {
                let at = self.find(place)?.end.checked_sub(1)?;
                let end = self.tokens[at].bytes.end;
                Some((format!("Add `{text}`"), vec![(end..end, text.clone())]))
            }
            Fix::Import(path) => {
                let change = self.import(place, path)?;
                Some((format!("Import `{path}`"), vec![change]))
            }
            Fix::Mutable(_) => {
                let name = self.find(place).filter(|found| found.len() == 1)?;
                let start = self.tokens[name.start].bytes.start;
                let reference = match self.kind_before(name.start) {
                    TokenKind::And => "&",
                    _ => "",
                };
                let name = self.text.get(place.clone())?;
                let title = format!("Change `{reference}{name}` to `{reference}mut {name}`");
                Some((title, vec![(start..start, "mut ".to_string())]))
            }
            Fix::Derive(_, traits) => {
                let name = self.text.get(place.clone())?;
                let change = self.derive(place, traits)?;
                Some((
                    format!("Add `#[derive({traits})]` to `{name}`"),
                    vec![change],
                ))
            }
            Fix::Bound { param, of_trait } => {
                let change = self.bound(place, param, of_trait)?;
                let title = format!("Add the bound `{param}: {of_trait}`");
                Some((title, vec![change]))
            }
            Fix::Arms(patterns) => {
                let title = match &patterns[..] {
                    [pattern] => format!("Add the arm for `{pattern}`"),
                    _ => "Add the missing arms".to_string(),
                };
                Some((title, self.arms(place, patterns)?))
            }
        }
    }

    fn kind(&self, idx: usize) -> &'s TokenKind {
        self.reader.kind_at(idx)
    }

    /// `idx`の前のトークン。ない場合は、`Eof`として扱う
    fn kind_before(&self, idx: usize) -> &'s TokenKind {
        idx.checked_sub(1)
            .map_or(&TokenKind::Eof, |idx| self.kind(idx))
    }

    /// `place`にちょうど重なるトークン。書式文字列の中などの場合は`None`
    fn find(&self, place: &Range<usize>) -> Option<Range<usize>> {
        let start = self
            .tokens
            .partition_point(|token| token.bytes.start < place.start);
        let end = self
            .tokens
            .partition_point(|token| token.bytes.end <= place.end);
        let (first, last) = (
            self.tokens.get(start)?,
            self.tokens.get(end.checked_sub(1)?)?,
        );
        let is_same = first.bytes.start == place.start && last.bytes.end == place.end;
        (is_same && start < end && first.kind != TokenKind::Eof).then_some(start..end)
    }

    fn text_of(&self, tokens: &Range<usize>) -> Option<&'s str> {
        let last = self.tokens.get(tokens.end.checked_sub(1)?)?;
        let start = self.tokens.get(tokens.start)?.bytes.start;
        self.text.get(start..last.bytes.end)
    }

    fn title_of_change(&self, old: &Range<usize>, new: &str) -> String {
        let old = self.text.get(old.clone()).unwrap_or_default();
        let is_short = |text: &str| text.chars().count() <= MAX_SHOWN && !text.contains('\n');
        if is_short(old) && is_short(new) {
            format!("Change `{}` to `{}`", old.trim(), new.trim())
        } else {
            let new = new.split_whitespace().collect::<Vec<_>>().join(" ");
            let shown = new.chars().take(MAX_SHOWN).collect::<String>();
            format!("Change it to `{shown}..`")
        }
    }

    /// 名前`from`を`to`に変える。`to`は、`len()`などの呼び出しのこともある
    fn rename(&self, place: &Range<usize>, from: &str, to: &str) -> Option<(String, Vec<Change>)> {
        let found = self.find(place)?;
        let mut names = (found.clone()).filter(|idx| self.text_of(&(*idx..idx + 1)) == Some(from));
        let Some(name) = names.next() else {
            return self.rename_in_string(&found, from, to);
        };
        if names.next().is_some() {
            return None;
        }
        if to.strip_prefix('_') == Some(from) && self.is_assigned(name, from) {
            return None;
        }
        let is_called = *self.kind(name + 1) == TokenKind::OpenDelim(Delimiter::Parenthesis);
        let to = match to.split_once('(') {
            Some(("", _)) if is_called => return None,
            Some((name, _)) if is_called => name,
            // 引数は、利用者が考える必要がある
            Some((_, args)) if args != ")" => return None,
            _ => to,
        };
        let change = (self.tokens[name].bytes.clone(), to.to_string());
        Some((format!("Change `{from}` to `{to}`"), vec![change]))
    }

    /// 書式文字列の中の`{from}`を、`{to}`に変える。誤りは、文字列の場所で報告する
    fn rename_in_string(
        &self,
        found: &Range<usize>,
        from: &str,
        to: &str,
    ) -> Option<(String, Vec<Change>)> {
        let is_string = matches!(
            self.kind(found.start),
            TokenKind::Literal(LiteralKind::String(_))
        );
        let text = self
            .text_of(found)
            .filter(|_| is_string && found.len() == 1)?;
        let is_end = |c: Option<char>| !c.is_some_and(|c| c.is_ascii_alphanumeric() || c == '_');
        let begin = format!("{{{from}");
        let mut names = text.match_indices(&begin).filter_map(|(at, matched)| {
            let end = at + matched.len();
            is_end(text[end..].chars().next()).then_some(at + 1..end)
        });
        let name = names.next().filter(|_| names.next().is_none())?;
        let start = self.tokens[found.start].bytes.start;
        let change = (start + name.start..start + name.end, to.to_string());
        Some((format!("Change `{from}` to `{to}`"), vec![change]))
    }

    /// `declared`で宣言した、使われていない変数`name`に、後で値を入れているか
    fn is_assigned(&self, declared: usize, name: &str) -> bool {
        const BRACE: TokenKind = TokenKind::OpenDelim(Delimiter::Brace);
        let open = self.enclosing_open(declared);
        let mut end = open.map_or(self.tokens.len(), |open| self.reader.skip_group(open));
        if open.is_some_and(|open| *self.kind(open) == TokenKind::OpenDelim(Delimiter::Parenthesis))
        {
            // 仮引数は、関数の中で使う
            end = (self.reader).skip_group(self.reader.find_from(end, |kind| *kind == BRACE));
        }
        let is_name = |idx: &usize| {
            matches!(self.kind(*idx), TokenKind::Identifier(other) if other == name)
                && *self.kind_before(*idx) != TokenKind::Dot
                && *self.kind(idx + 1) != TokenKind::Colon
        };
        // 同じ名前の変数を、もう一度宣言した後は、別の変数になる
        let is_declared = |idx: usize| {
            matches!(
                self.kind_before(idx),
                TokenKind::Keyword(Keyword::Let | Keyword::Mut)
            )
        };
        let mut names = (declared + 1..end).filter(is_name);
        names.next().is_some_and(|idx| !is_declared(idx))
    }

    /// `idx`のトークンを直接囲む、開き括弧の位置
    fn enclosing_open(&self, idx: usize) -> Option<usize> {
        let mut depth = 0usize;
        (0..idx).rev().find(|idx| match self.kind(*idx) {
            TokenKind::CloseDelim(_) => {
                depth += 1;
                false
            }
            TokenKind::OpenDelim(_) if depth > 0 => {
                depth -= 1;
                false
            }
            kind => matches!(kind, TokenKind::OpenDelim(_)),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::STACK_SIZE;
    use crate::error::Code;
    use crate::lsp::edit::apply;
    use crate::lsp::project::Target;
    use crate::lsp::worker::{Diagnostic, check};
    use crate::source::EditedFiles;
    use crate::syntax::grammar::corpus;
    use crate::syntax::parser::MainFunction;
    use std::num::NonZero;
    use std::sync::Mutex;
    use std::thread;

    /// いくつおきのプログラムで調べるか。全てのプログラムで調べる場合は、1にする
    const STEP: usize = 97;

    struct Checker {
        std_source: Source,
        target: Target,
        key: PathBuf,
    }

    impl Checker {
        fn new() -> Self {
            let root = env!("CARGO_MANIFEST_DIR").replace('\\', "/");
            let main = format!("{root}/tests/fixed.ad");
            Checker {
                std_source: source::load_std(&Rc::new(RefCell::new(Errors::new()))),
                key: canonicalize(&main),
                target: Target::Program {
                    main,
                    main_function: MainFunction::Optional,
                },
            }
        }

        fn check(&self, text: &str) -> Vec<Diagnostic> {
            let edited = EditedFiles([(self.key.clone(), text.into())].into());
            let diagnostics = check(&self.target, &edited, &self.std_source).diagnostics;
            diagnostics.into_iter().map(|(_, found)| found).collect()
        }

        fn apply(&self, text: &str, fix: &QuickFix) -> String {
            apply(text, fix.edits.of(&self.key))
        }
    }

    /// 直し方を適用した後の、書き方
    #[test]
    fn edits() {
        let checker = Checker::new();
        for (text, title, expect) in [
            // 名前
            (
                "fn main() { println!([1].lenght()); }",
                "Change `lenght` to `len`",
                "fn main() { println!([1].len()); }",
            ),
            (
                "fn main() { let count = 1; println!(\"{}, {cuont}\", count); }",
                "Change `cuont` to `count`",
                "fn main() { let count = 1; println!(\"{}, {count}\", count); }",
            ),
            (
                "struct S { x: i32 }\nfn f(s: S) { let S { x } = s; }",
                "Change `x` to `x: _`",
                "struct S { x: i32 }\nfn f(s: S) { let S { x: _ } = s; }",
            ),
            // 式
            (
                "fn f(a: i32, b: i32) -> f64 { a + b }",
                "Change `a + b` to `(a + b) as f64`",
                "fn f(a: i32, b: i32) -> f64 { (a + b) as f64 }",
            ),
            (
                "fn main() { let _x: f64 = 1; }",
                "Change `1` to `1.0`",
                "fn main() { let _x: f64 = 1.0; }",
            ),
            (
                "fn f(v: &Vec<i32>) -> Option<i32> { v[0] }",
                "Change `v[0]` to `Some(v[0])`",
                "fn f(v: &Vec<i32>) -> Option<i32> { Some(v[0]) }",
            ),
            (
                "struct S { x: string }\nfn f(x: i32) -> S { S { x } }",
                "Change `x` to `x: x.to_string()`",
                "struct S { x: string }\nfn f(x: i32) -> S { S { x: x.to_string() } }",
            ),
            (
                "fn f(x: i32) -> string { x }",
                "Change `x` to `x.to_string()`",
                "fn f(x: i32) -> string { x.to_string() }",
            ),
            // 他の言語の書き方
            (
                "fn main() { let mut x = 1; x++; println!(x); }",
                "Change `++` to `+= 1`",
                "fn main() { let mut x = 1; x += 1; println!(x); }",
            ),
            ("static fn f() {}", "Remove `static`", "fn f() {}"),
            // `use`
            (
                "//! About\n\n// The main function\nfn main() { exit(1); }\n",
                "Import `std::process::exit`",
                "//! About\n\nuse std::process::exit;\n\n// The main function\nfn main() { exit(1); }\n",
            ),
            (
                "use std::fs; // files\r\n\r\nmod m {\r\n    fn f() { exit(1); }\r\n}\r\n",
                "Import `std::process::exit`",
                "use std::fs; // files\r\n\r\nmod m {\r\n    use std::process::exit;\r\n\r\n    fn f() { exit(1); }\r\n}\r\n",
            ),
            (
                "use std::fs; // files\n\nfn main() { exit(1); }\n",
                "Import `std::process::exit`",
                "use std::fs; // files\nuse std::process::exit;\n\nfn main() { exit(1); }\n",
            ),
            // 宣言
            (
                "fn f(v: Vec<i32>) { v.push(1); }",
                "Change `v` to `mut v`",
                "fn f(mut v: Vec<i32>) { v.push(1); }",
            ),
            (
                "struct S { x: i32 }\nimpl S { fn f(&self) { self.x = 1; } }",
                "Change `&self` to `&mut self`",
                "struct S { x: i32 }\nimpl S { fn f(&mut self) { self.x = 1; } }",
            ),
            (
                "/// A point\n#[derive(Debug)]\npub struct P { x: i32 }\nfn f(p: &P) -> P { *p }",
                "Add `#[derive(Copy)]` to `P`",
                "/// A point\n#[derive(Debug, Copy)]\npub struct P { x: i32 }\nfn f(p: &P) -> P { *p }",
            ),
            (
                "mod m {\n    pub struct P { x: i32 }\n}\nfn f(p: &m::P) -> m::P { *p }",
                "Add `#[derive(Copy)]` to `P`",
                "mod m {\n    #[derive(Copy)]\n    pub struct P { x: i32 }\n}\nfn f(p: &m::P) -> m::P { *p }",
            ),
            (
                "fn f<K, T>(x: &T, _: K) -> T { *x }",
                "Add the bound `T: Copy`",
                "fn f<K, T: Copy>(x: &T, _: K) -> T { *x }",
            ),
            (
                "fn f<T: From<Vec<i32>>>(x: &T) -> T { *x }",
                "Add the bound `T: Copy`",
                "fn f<T: From<Vec<i32>> + Copy>(x: &T) -> T { *x }",
            ),
            // `match`の分岐
            (
                "fn f(x: Option<i32>) {\n    match x {\n        Some(1) => ()\n    }\n}",
                "Add the missing arms",
                "fn f(x: Option<i32>) {\n    match x {\n        Some(1) => (),\n        None => panic!(\"not implemented\"),\n        Some(..<=0) => panic!(\"not implemented\"),\n        Some(2..) => panic!(\"not implemented\"),\n    }\n}",
            ),
            (
                "enum E { A, B }\nfn f(x: E) { match x { E::A => {} } }",
                "Add the arm for `E::B`",
                "enum E { A, B }\nfn f(x: E) { match x { E::A => {} E::B => panic!(\"not implemented\"), } }",
            ),
        ] {
            let found = checker.check(text);
            let mut fixes = found.iter().flat_map(|diagnostic| &diagnostic.fixes);
            let fixed = fixes
                .find(|fix| fix.title == title)
                .map(|fix| checker.apply(text, fix));
            assert_eq!(fixed.as_deref(), Some(expect), "{text}\n{found:#?}");
        }
    }

    /// 直し方を適用すると、その誤りがなくなって、構文も壊れない
    #[test]
    fn programs() {
        let programs = corpus::programs().into_iter().filter(|(place, text)| {
            // `tests`と`examples`のプログラムには、誤りがない。エラーのメッセージは、プログラムではない
            let is_code = text.contains([';', '{', '(', '=']) && !text.contains('`');
            !place.contains(".ad:") && is_code
        });
        // 関数の中身だけを書いたものもある
        let programs = programs.flat_map(|(place, text)| {
            let has_main = text.contains("fn main");
            let body = (!has_main).then(|| format!("fn main() {{\n    {text}\n}}\n"));
            let all = [Some(text), body].into_iter().flatten();
            all.map(|text| (place.clone(), text)).collect::<Vec<_>>()
        });
        let programs = Mutex::new(programs.step_by(STEP).collect::<Vec<_>>());
        let failures = Mutex::new(vec![]);
        let run = || {
            let checker = Checker::new();
            loop {
                let Some((place, text)) = programs.lock().unwrap().pop() else {
                    return;
                };
                let before = checker.check(&text);
                let fixes = before.iter().flat_map(|found| {
                    let fixes = found.fixes.iter();
                    fixes.map(move |fix| (found, fix))
                });
                for (diagnostic, fix) in fixes {
                    let fixed = checker.apply(&text, fix);
                    let after = checker.check(&fixed);
                    let count = |all: &[Diagnostic]| {
                        let all = all.iter();
                        all.filter(|other| other.message == diagnostic.message)
                            .count()
                    };
                    let mut broken = after.iter().filter(|other| {
                        let is_broken = matches!(
                            other.code,
                            Some(
                                Code::UnexpectedToken | Code::UnclosedDelimiter | Code::CompilerBug
                            )
                        );
                        // マクロの引数は、名前が正しい場合だけ調べる
                        let is_macro = diagnostic.message.starts_with("cannot find macro");
                        is_broken
                            && !is_macro
                            && before.iter().all(|old| old.message != other.message)
                    });
                    let broken = broken.next().map_or("", |broken| &broken.message);
                    if count(&after) >= count(&before) || !broken.is_empty() {
                        failures.lock().unwrap().push(format!(
                            "{place}: {}\n{}\n{broken}\n{fixed}",
                            fix.title, diagnostic.message
                        ));
                    }
                }
            }
        };
        thread::scope(|scope| {
            for _ in 0..thread::available_parallelism().map_or(1, NonZero::get) {
                let builder = thread::Builder::new().stack_size(STACK_SIZE);
                builder.spawn_scoped(scope, run).unwrap();
            }
        });
        let failures = failures.into_inner().unwrap();
        assert!(failures.is_empty(), "{}", failures.join("\n\n"));
    }
}
