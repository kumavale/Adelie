//! エラーと警告の報告

use crate::analysis::typing::try_op::is_result;
use crate::program::traits::send::suggest_sent;
use crate::program::types::{RefKind, Type};
use crate::snippet::snippet;
use crate::syntax::ast::BinaryOpKind;
use crate::syntax::token::{Token, TokenKind};
use std::cell::RefCell;
use std::fmt::Display;
use std::io::{self, Write};

/// エラーは`Errors`に報告済みなので、`Err`は値を持たない
pub type Result<T> = std::result::Result<T, ()>;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum AdErrorKind {
    Warning,
    Deny,
}

#[derive(Debug)]
pub struct AdError {
    kind: AdErrorKind,
    code: Option<usize>,
    message: String,
    snippet: String,
    /// 直し方
    help: Option<String>,
    /// コンパイラの中で、エラーを報告した場所
    #[cfg(debug_assertions)]
    reported_at: &'static std::panic::Location<'static>,
}

/// これ以上続けられないエラーを報告した後に、処理を打ち切るためのもの。`main`で受け止める
pub struct FatalError;

impl FatalError {
    pub fn raise(self) -> ! {
        // `panic!`とは違い、メッセージは表示されない
        std::panic::resume_unwind(Box::new(self))
    }
}

#[derive(Debug)]
pub struct Errors {
    errors: Vec<AdError>,
}

impl Errors {
    pub fn new() -> Self {
        Self { errors: vec![] }
    }

    pub fn any_deny(&self) -> bool {
        self.errors.iter().any(|e| e.kind == AdErrorKind::Deny)
    }

    pub fn err_count(&self) -> usize {
        self.errors.iter().fold(0, |acc, x| {
            if x.kind == AdErrorKind::Deny {
                acc + 1
            } else {
                acc
            }
        })
    }

    pub fn display(&self, color: bool) {
        for aderr in &self.errors {
            print_message(
                &message_with_error_code(aderr.kind, aderr.code, &aderr.message),
                color,
            );
            if !aderr.snippet.is_empty() {
                print_message(&aderr.snippet, color);
            }
            if let Some(help) = &aderr.help {
                print_message(&format!("\x1b[34m  =\x1b[0m help: {help}"), color);
            }
            #[cfg(debug_assertions)]
            print_line(&format!("[reported at {}]", aderr.reported_at));
            print_line("");
        }
    }
}

/// エラーを報告する場所
#[derive(Clone, Copy)]
pub struct Location<'a> {
    errors: &'a RefCell<Errors>,
    token: &'a [Token],
}

impl<'a> Location<'a> {
    pub fn new(errors: &'a RefCell<Errors>, token: &'a [Token]) -> Self {
        Self { errors, token }
    }

    pub fn token(self) -> &'a [Token] {
        self.token
    }

    /// 既にエラーを報告したか
    pub fn any_deny(self) -> bool {
        self.errors.borrow().any_deny()
    }

    /// 最後に報告したエラーに、直し方を付け加える
    pub fn help(self, message: &str) {
        if let Some(error) = self.errors.borrow_mut().errors.last_mut() {
            error.help = Some(printable(message));
        }
    }

    #[track_caller]
    fn report(self, kind: AdErrorKind, code: Option<usize>, message: String) {
        self.errors.borrow_mut().errors.push(AdError {
            kind,
            code,
            message: printable(&message),
            snippet: snippet(self.token),
            help: None,
            #[cfg(debug_assertions)]
            reported_at: std::panic::Location::caller(),
        });
    }
}

/// ソースの中の場所がないエラーを表示する
pub fn print_error(message: &str, color: bool) {
    print_message(
        &message_with_error_code(AdErrorKind::Deny, None, &printable(message)),
        color,
    );
}

/// ソースの中の場所がない警告を表示する
pub fn print_warning(message: &str, color: bool) {
    print_message(
        &message_with_error_code(AdErrorKind::Warning, None, &printable(message)),
        color,
    );
}

/// 端末を制御する文字を、目に見える文字に置き換える。
/// ソースやファイルの名前に入っているエスケープシーケンスで、端末の表示を書き換えられるのを防ぐ
pub fn printable(text: &str) -> String {
    let printable = |c| match c {
        '\n' | '\t' => c,
        // 制御文字を表す記号は、同じ順番に並んでいる。e.g. `␛`
        '\0'..='\x1f' => char::from_u32('\u{2400}' as u32 + c as u32).unwrap_or(c),
        '\x7f' => '\u{2421}',
        _ if c.is_control() || is_bidi_control(c) => char::REPLACEMENT_CHARACTER,
        _ => c,
    };
    text.replace("\r\n", "\n").chars().map(printable).collect()
}

/// 文字を並べる向きを変える文字か。これを使うと、ソースを、実際とは違う内容に見せかけることができる
pub fn is_bidi_control(c: char) -> bool {
    matches!(c, '\u{202a}'..='\u{202e}' | '\u{2066}'..='\u{2069}')
}

/// `message`の色は、エスケープシーケンスで書く。`color`が`false`の場合は、取り除いて表示する
fn print_message(message: &str, color: bool) {
    print_colored(io::stderr(), message, color);
}

/// 標準エラー出力に、1行を表示する
pub fn print_line(line: &str) {
    print_colored(io::stderr(), line, true);
}

/// 色を付けた1行を、`output`に表示する。`color`が`false`の場合は、色を取り除く。
/// `head`などが途中で読むのをやめると、表示できなくなるが、コンパイルには影響しないので無視する
pub fn print_colored(mut output: impl Write, line: &str, color: bool) {
    let _ = if color {
        writeln!(output, "{line}")
    } else {
        writeln!(output, "{}", remove_colors(line))
    };
}

fn remove_colors(message: &str) -> String {
    let mut parts = message.split("\x1b[");
    let first = parts.next().unwrap_or_default().to_string();
    parts.fold(first, |text, part| {
        text + part.split_once('m').map_or(part, |(_, rest)| rest)
    })
}

fn message_with_error_code(kind: AdErrorKind, code: Option<usize>, msg: &str) -> String {
    let kindmsg = match kind {
        AdErrorKind::Warning => "\x1b[33mwarning",
        AdErrorKind::Deny => "\x1b[31merror",
    };
    if let Some(code) = code {
        format!("{}[E{:04}]\x1b[0m: {}", kindmsg, code, msg)
    } else {
        format!("{}\x1b[0m: {}", kindmsg, msg)
    }
}

/// `1 argument`、`2 arguments`など
pub fn count_noun(count: usize, noun: &str) -> String {
    let plural = if count == 1 { "" } else { "s" };
    format!("{count} {noun}{plural}")
}

/// `` `i32`, `string`, and `bool` ``など。`word`は、最後の名前の前に書く語
pub fn list(names: &[impl Display], word: &str) -> String {
    let names = names.iter().map(|name| format!("`{name}`"));
    let names = names.collect::<Vec<_>>();
    match &names[..] {
        [] => String::new(),
        [name] => name.clone(),
        [first, second] => format!("{first} {word} {second}"),
        [others @ .., last] => format!("{}, {word} {last}", others.join(", ")),
    }
}

/// `1 argument was supplied`など
pub fn supplied(count: usize, noun: &str) -> String {
    let verb = if count == 1 { "was" } else { "were" };
    format!("{} {verb} supplied", count_noun(count, noun))
}

/// any message with warning
#[allow(dead_code)]
#[track_caller]
pub fn warning(at: Location, message: &str) {
    at.report(AdErrorKind::Warning, None, message.to_string());
}

/// any message with error
#[track_caller]
pub fn e0000(at: Location, message: &str) {
    at.report(AdErrorKind::Deny, None, message.to_string());
}

/// エラーに表示する、実際に書かれているトークン
fn found(at: Location) -> String {
    match &at.token[0].kind {
        TokenKind::Eof => "end of file".to_string(),
        kind => format!("`{kind}`"),
    }
}

/// expected `{}`, found {}
#[track_caller]
pub fn e0001(at: Location, expect: TokenKind) {
    let message = format!("expected `{expect}`, found {}", found(at));
    at.report(AdErrorKind::Deny, Some(1), message);
}

/// expected a type, found {}
#[track_caller]
pub fn e0002(at: Location) {
    let message = format!("expected a type, found {}", found(at));
    at.report(AdErrorKind::Deny, Some(2), message);
}

/// expected an identifier, found {}
#[track_caller]
pub fn e0003(at: Location) {
    let message = format!("expected an identifier, found {}", found(at));
    at.report(AdErrorKind::Deny, Some(3), message);
}

/// expected an item, found {}
#[track_caller]
pub fn e0004(at: Location) {
    let message = format!("expected an item, found {}", found(at));
    at.report(AdErrorKind::Deny, Some(4), message);
}

/// the name `{}` is defined multiple times
#[track_caller]
pub fn e0005(at: Location, ident: &str) {
    let message = format!("the name `{}` is defined multiple times", ident);
    at.report(AdErrorKind::Deny, Some(5), message);
}

/// expected an expression, found {}
#[track_caller]
pub fn e0006(at: Location) {
    let message = format!("expected an expression, found {}", found(at));
    at.report(AdErrorKind::Deny, Some(6), message);
}

/// cannot find value `{}` in this scope
#[track_caller]
pub fn e0007(at: Location, ident: &str) {
    let message = format!("cannot find value `{}` in this scope", ident);
    at.report(AdErrorKind::Deny, Some(7), message);
}

/// expected `,` or `{}`, found {}。`close`は、`,`で区切った並びの終わり
#[track_caller]
pub fn e0008(at: Location, close: TokenKind) {
    let message = format!("expected `,` or `{close}`, found {}", found(at));
    at.report(AdErrorKind::Deny, Some(8), message);
}

/// `Result`を使わずに捨てる場合の、直し方
pub const UNUSED_RESULT: &str = "handle it with `?`, `match` or `unwrap()`, or call `.ignore()` to ignore the failure intentionally";

/// expected `{type}`, found `{type}`
#[track_caller]
pub fn e0012(at: Location, expect: &Type, actual: &Type) {
    let message = if expect.to_string() == actual.to_string() {
        // 別のモジュールにある、同じ名前の型
        format!("expected `{:#}`, found `{:#}`", expect, actual)
    } else {
        format!("expected `{}`, found `{}`", expect, actual)
    };
    at.report(AdErrorKind::Deny, Some(12), message);
    if let (Type::Ptr(kind, expect), Type::Ptr(_, actual)) = (expect, actual)
        && let Type::Box(content) = actual.get_type()
        && content == *expect
    {
        at.help(match kind {
            RefKind::Shared => "to use the content of `Box`, write `&**x`",
            RefKind::Mut => "to use the content of `Box`, write `&mut **x`",
        });
    }
    if expect.slices_inside(actual) {
        at.help("write `&v[..]` to convert it to a slice before it is stored in another value");
    }
    if *expect == Type::Unit && is_result(actual) {
        at.help(UNUSED_RESULT);
    }
    if let Some(help) = suggest_sent(expect, actual) {
        at.help(&help);
    }
    if let (Type::Ptr(RefKind::Mut, expect), Type::Ptr(RefKind::Shared, actual)) = (expect, actual)
        && expect.get_type().accepts(&actual.get_type())
    {
        at.help("write `&mut` instead of `&` to allow changing the value");
    }
    if let Some(help) = suggest_dyn(expect, actual) {
        at.help(&help);
    }
    if let Type::Ptr(kind, expect) = expect
        && !matches!(actual, Type::Ptr(..))
        && let expect = expect.get_type()
        && (expect.has_unknown() || expect.accepts_erased(actual))
    {
        at.help(&format!(
            "add `{}` to pass a reference to the value",
            kind.to_string().trim_end()
        ));
    }
    let (expect, actual) = (expect.clone().auto_deref(), actual.clone().auto_deref());
    if matches!(actual, Type::Owned(_))
        && matches!(&expect, Type::Class(kind, ..) if kind.is_disposable())
    {
        at.help("use `Shared::new(&x)` to refer to the value without owning it, or `Shared::leak(x)` to give up the ownership");
    } else if matches!(actual, Type::Owned(_)) && expect == Type::system_class("Object") {
        at.help("use `x as System::Object` to refer to the value without owning it");
    } else if let Type::Owned(class) = &expect
        && class.is_type(&actual)
    {
        at.help(&format!(
            "the value is not owned by this program. If it is not necessary to own it, write the type `{actual}`"
        ));
    }
}

/// `dyn Shape`への変換が必要なのに、変換できない場合の、直し方
fn suggest_dyn(expect: &Type, actual: &Type) -> Option<String> {
    let referred = |ty: &Type| match ty {
        Type::Ptr(kind, ty) => Some((*kind, ty.get_type())),
        _ => None,
    };
    match (referred(expect), referred(actual)) {
        (Some((RefKind::Mut, ty @ Type::Dyn(_))), Some((RefKind::Mut, _))) => Some(format!(
            "the value must be converted before it is borrowed. Store it in a variable first: `let mut x: {ty} = ..;`"
        )),
        (None, Some((_, ty))) if expect.as_dyn().is_some() && expect.accepts_erased(&ty) => Some(
            format!("`{expect}` owns the value, so pass the value itself instead of the reference"),
        ),
        (None, None) if expect.as_dyn().is_none() => {
            let ty = expect.find_dyn().filter(|_| actual.find_dyn().is_none())?;
            Some(format!(
                "only the value itself is converted automatically. Convert each value when it is stored: `x as {ty}`"
            ))
        }
        _ => None,
    }
}

/// cannot find function `{}` in this scope
#[track_caller]
pub fn e0013(at: Location, ident: &str) {
    let message = format!("cannot find function `{}` in this scope", ident);
    at.report(AdErrorKind::Deny, Some(13), message);
}

/// no method named `{}` found for type `{}` in the current scope
#[track_caller]
pub fn e0014(at: Location, method: &str, ty: &str) {
    let message = format!(
        "no method named `{}` found for type `{}` in the current scope",
        method, ty
    );
    at.report(AdErrorKind::Deny, Some(14), message);
}

/// no field `{}` on type `{}`
#[track_caller]
pub fn e0015(at: Location, field: &str, stname: &str) {
    let message = format!("no field `{}` on type `{}`", field, stname);
    at.report(AdErrorKind::Deny, Some(15), message);
}

/// cannot find struct, variant or union type `{}` in this scope
#[track_caller]
pub fn e0016(at: Location, ident: &str) {
    let message = format!(
        "cannot find struct, variant or union type `{}` in this scope",
        ident
    );
    at.report(AdErrorKind::Deny, Some(16), message);
}

/// missing field{s} {} in initializer of `{}`。`fields`は、`count`個のフィールドの名前
#[track_caller]
pub fn e0017(at: Location, fields: &str, count: usize, stname: &str) {
    let plural = if count == 1 { "" } else { "s" };
    let message = format!("missing field{plural} {fields} in initializer of `{stname}`");
    at.report(AdErrorKind::Deny, Some(17), message);
}

/// `if` may be missing an `else` clause: expected `()`, found `{}`
#[track_caller]
pub fn e0018(at: Location, then_type: &Type) {
    let message =
        format!("`if` may be missing an `else` clause: expected `()`, found `{then_type}`");
    at.report(AdErrorKind::Deny, Some(18), message);
    if is_result(then_type) {
        return at.help(UNUSED_RESULT);
    }
    at.help(
        "without `else`, the value is `()`: add `;` to discard the value, or add `else { .. }`",
    );
}

/// invalid left-hand side of assignment
#[track_caller]
pub fn e0019(at: Location) {
    let message = "invalid left-hand side of assignment".to_string();
    at.report(AdErrorKind::Deny, Some(19), message);
}

/// cannot cast as `{}`
#[track_caller]
pub fn e0020(at: Location, ty: &Type) {
    let message = format!("cannot cast as `{}`", ty);
    at.report(AdErrorKind::Deny, Some(20), message);
}

/// cannot apply unary operator `-` to type `{}`
#[track_caller]
pub fn e0021(at: Location, ty: &Type) {
    let message = format!("cannot apply unary operator `-` to type `{}`", ty);
    at.report(AdErrorKind::Deny, Some(21), message);
}

/// type `{}` cannot be dereferenced
#[track_caller]
pub fn e0022(at: Location, ty: &Type) {
    let message = format!("type `{}` cannot be dereferenced", ty);
    at.report(AdErrorKind::Deny, Some(22), message);
}

/// cannot [+-*/%] `{}` to `{}`
#[track_caller]
pub fn e0023(at: Location, kind: BinaryOpKind, lty: &Type, rty: &Type) {
    let message = match kind {
        BinaryOpKind::Add => format!("cannot add `{}` to `{}`", rty, lty),
        BinaryOpKind::Sub => format!("cannot subtract `{}` from `{}`", rty, lty),
        BinaryOpKind::Mul => format!("cannot multiply `{}` by `{}`", lty, rty),
        BinaryOpKind::Div => format!("cannot divide `{}` by `{}`", lty, rty),
        BinaryOpKind::Rem => format!(
            "cannot calculate the remainder of `{}` divided by `{}`",
            lty, rty
        ),
        _ => unreachable!(),
    };
    at.report(AdErrorKind::Deny, Some(23), message);
}

/// no implementation for `{}` {op} `{}`
#[track_caller]
pub fn e0024(at: Location, kind: BinaryOpKind, lty: &Type, rty: &Type) {
    let message = format!("no implementation for `{}` {} `{}`", lty, kind, rty);
    at.report(AdErrorKind::Deny, Some(24), message);
}

/// use of possibly-uninitialized variable: `{}`
#[track_caller]
pub fn e0027(at: Location, ident: &str) {
    let message = format!("use of possibly-uninitialized variable: `{}`", ident);
    at.report(AdErrorKind::Deny, Some(27), message);
}

/// cannot assign twice to immutable variable: `{}`
#[track_caller]
pub fn e0028(at: Location, ident: &str) {
    let message = format!("cannot assign twice to immutable variable: `{}`", ident);
    at.report(AdErrorKind::Deny, Some(28), message);
}

/// 関数が受け取る引数の数
#[derive(Clone, Copy, Debug)]
pub enum ArgCount {
    Exactly(usize),
    AtLeast(usize),
    AtMost(usize),
}

/// this function takes {} argument{s} but {} argument{s} were supplied
#[track_caller]
pub fn e0029(at: Location, expect: ArgCount, actual: usize) {
    let (limit, expect) = match expect {
        ArgCount::Exactly(count) => ("", count),
        ArgCount::AtLeast(count) => ("at least ", count),
        ArgCount::AtMost(count) => ("at most ", count),
    };
    let message = format!(
        "this function takes {limit}{} but {}",
        count_noun(expect, "argument"),
        supplied(actual, "argument")
    );
    at.report(AdErrorKind::Deny, Some(29), message);
}

/// cannot {}, as `{}` is not declared as mutable
#[track_caller]
pub fn e0030(at: Location, action: &str, reason: &str) {
    let message = format!("cannot {action}, as {reason}");
    at.report(AdErrorKind::Deny, Some(30), message);
}

/// {} is private
#[track_caller]
pub fn e0031(at: Location, item: &str) {
    let message = format!("{item} is private");
    at.report(AdErrorKind::Deny, Some(31), message);
}

/// unresolved import `{}`
#[track_caller]
pub fn e0032(at: Location, path: &str, reason: Option<&str>) {
    let mut message = format!("unresolved import `{path}`");
    if let Some(reason) = reason {
        message += &format!(": {reason}");
    }
    at.report(AdErrorKind::Deny, Some(32), message);
}

/// file not found for module `{}`
#[track_caller]
pub fn e0033(at: Location, name: &str) {
    let message = format!("file not found for module `{name}`");
    at.report(AdErrorKind::Deny, Some(33), message);
}
