//! エラーと警告の報告

use crate::program::types::Type;
use crate::syntax::ast::BinaryOpKind;
use crate::syntax::token::{Token, TokenKind};
use crate::utils::Digits;
use std::cell::RefCell;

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
    near_by: String,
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
            if !aderr.near_by.is_empty() {
                print_message(&aderr.near_by, color);
            }
            if let Some(help) = &aderr.help {
                print_message(&format!("\x1b[34m  =\x1b[0m help: {help}"), color);
            }
            #[cfg(debug_assertions)]
            eprintln!("[reported at {}]", aderr.reported_at);
            eprintln!();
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
            near_by: nearby(self.token).unwrap_or_default(),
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
    if color {
        eprintln!("{message}");
    } else {
        eprintln!("{}", remove_colors(message));
    }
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

/// expected `{}`, but got `{}`
#[track_caller]
pub fn e0001(at: Location, expect: TokenKind) {
    let message = format!("expected `{}`, but got `{}`", expect, at.token[0].kind);
    at.report(AdErrorKind::Deny, Some(1), message);
}

/// expected type, but got `{}`
#[track_caller]
pub fn e0002(at: Location) {
    let message = format!("expected type, but got `{}`", at.token[0].kind);
    at.report(AdErrorKind::Deny, Some(2), message);
}

/// expected identifier, but got `{}`
#[track_caller]
pub fn e0003(at: Location) {
    let message = format!("expected identifier, but got `{}`", at.token[0].kind);
    at.report(AdErrorKind::Deny, Some(3), message);
}

/// expected item, but got `{}`
#[track_caller]
pub fn e0004(at: Location) {
    let message = format!("expected item, but got `{}`", at.token[0].kind);
    at.report(AdErrorKind::Deny, Some(4), message);
}

/// tha name is defined multiple times
#[track_caller]
pub fn e0005(at: Location, ident: &str) {
    let message = format!("the name `{}` is defined multiple times", ident);
    at.report(AdErrorKind::Deny, Some(5), message);
}

/// unknown start of token `{}`
#[track_caller]
pub fn e0006(at: Location) {
    let message = format!("unknown start of token `{}`", at.token[0].kind);
    at.report(AdErrorKind::Deny, Some(6), message);
}

/// cannot find value `{}` in this scope
#[track_caller]
pub fn e0007(at: Location, ident: &str) {
    let message = format!("cannot find value `{}` in this scope", ident);
    at.report(AdErrorKind::Deny, Some(7), message);
}

/// expected `,`, or `}}`, found `{}`
#[track_caller]
pub fn e0008(at: Location) {
    let message = format!("expected `,`, or `}}`, found `{}`", at.token[0].kind);
    at.report(AdErrorKind::Deny, Some(8), message);
}

/// expected one of `!`, `(`, `)`, `+`, `,`, `::`, or `<`, found `{}`
#[track_caller]
pub fn e0009(at: Location) {
    let message = format!(
        "expected one of `!`, `(`, `)`, `+`, `,`, `::`, or `<`, found `{}`",
        at.token[0].kind
    );
    at.report(AdErrorKind::Deny, Some(9), message);
}

/// expected one of `)`, `,`, `.`, `?`, or an operator, found `{}`
#[track_caller]
pub fn e0010(at: Location) {
    let message = format!(
        "expected one of `)`, `,`, `.`, `?`, or an operator, found `{}`",
        at.token[0].kind
    );
    at.report(AdErrorKind::Deny, Some(10), message);
}

/// expect `{type}`, found `{type}`
#[track_caller]
pub fn e0012(at: Location, expect: &Type, actual: &Type) {
    let message = if cfg!(debug_assertions) {
        format!("expect `{:?}`, found `{:?}`", expect, actual)
    } else if expect.to_string() == actual.to_string() {
        // 別のモジュールにある、同じ名前の型
        format!("expect `{:#}`, found `{:#}`", expect, actual)
    } else {
        format!("expect `{}`, found `{}`", expect, actual)
    };
    at.report(AdErrorKind::Deny, Some(12), message);
    if let (Type::Ptr(expect), Type::Ptr(actual)) = (expect, actual)
        && let Type::Box(content) = actual.get_type()
        && content == *expect
    {
        at.help("to use the content of `Box`, write `&**x`");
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

/// `if` may be missing an `else` clause
#[track_caller]
pub fn e0018(at: Location, then_type: &Type) {
    let mut message = "`if` may be missing an `else` clause\n".to_string();
    // ↓TODO: message details
    message += &format!("              expect `()`, found `{}`", then_type);
    at.report(AdErrorKind::Deny, Some(18), message);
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
        BinaryOpKind::Rem => format!("cannot mod `{}` by `{}`", lty, rty),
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

/// this function takes {} argument[s] but {} argument[s] were supplied
#[track_caller]
pub fn e0029(at: Location, expect: usize, actual: usize) {
    let message =
        format!("this function takes {expect} argument but {actual} argument were supplied");
    at.report(AdErrorKind::Deny, Some(29), message);
}

/// cannot {}, as `{}` is not declared as mutable
#[track_caller]
pub fn e0030(at: Location, action: &str, variable: &str) {
    let message = format!("cannot {action}, as `{variable}` is not declared as mutable");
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

fn nearby(token: &[Token]) -> Result<String> {
    let begin = &token.first().ok_or(())?;
    let end = &token.last().ok_or(())?;
    let path = printable(&begin.file.path);
    let lines = begin
        .file
        .text
        .lines()
        .take(end.line)
        .map(printable)
        .collect::<Vec<_>>();
    let digits = usize::digits(end.line);
    // `{:1$}`で指定できる幅には、上限がある
    let indent = " ".repeat(begin.cur.start);
    let mut message = String::new();

    message += &format!(
        "\x1b[34m{1:>0$}-->\x1b[0m {2}:{3}:{4}\n",
        digits,
        "",
        path,
        begin.line,
        begin.cur.start + 1
    );
    if begin.line == end.line {
        let target_len = end.cur.end - begin.cur.start;
        message += &format!(
            "\x1b[34m{1:>0$} |\x1b[0m {2}\n",
            digits,
            begin.line,
            lines.get(begin.line - 1).ok_or(())?
        );
        message += &format!(
            "\x1b[34m{1:>0$} |\x1b[0m {2}\x1b[31m{3}\x1b[0m",
            digits,
            "",
            indent,
            "^".repeat(target_len)
        );
    } else {
        // TODO: 行数が多い場合は、途中を省略する
        message += if end.line - begin.line < 10 {
            "[TODO: multiple line error message]\n"
        } else {
            "[TODO: multiple line split error message]\n"
        };
        message += &format!(
            "\x1b[34m{1:>0$} |\x1b[0m {2}\n",
            digits,
            begin.line,
            lines.get(begin.line - 1).ok_or(())?
        );
        message += &format!(
            "\x1b[34m{1:>0$} |\x1b[0m {2}\x1b[31m{3}\x1b[0m\n",
            digits,
            "",
            indent,
            "^".repeat(begin.kind.to_string().len())
        );
        for line in begin.line + 1..=end.line {
            message += &format!(
                "\x1b[34m{1:>0$} |\x1b[0m {2}\n",
                digits,
                line,
                lines.get(line - 1).ok_or(())?
            );
        }
        message += &format!(
            "\x1b[34m{1:>0$} |\x1b[0m {1:2$}\x1b[31m{3}\x1b[0m",
            digits,
            "",
            end.cur.start,
            "^".repeat(end.kind.to_string().len())
        );
    }

    Ok(message)
}
