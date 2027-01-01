//! エラーと警告の報告

mod code;
mod convert;
mod fix;

pub use code::{Code, explain, explain_all};
pub use convert::{DEREF_HELP, suggest_common_type};
pub use fix::{Fix, Help};

use crate::analysis::typing::try_op::is_result;
use crate::error::convert::suggest_conversion;
use crate::program::namespace::show_block_names;
use crate::program::object::Object;
use crate::program::traits::send::suggest_sent;
use crate::program::types::{RefKind, Type};
use crate::snippet::snippet;
use crate::source::SourceFile;
use crate::syntax::ast::BinaryOpKind;
use crate::syntax::token::{Token, TokenKind};
use std::cell::RefCell;
use std::fmt::Display;
use std::io::{self, Write};
use std::ops::Range;
use std::rc::Rc;

/// エラーは`Errors`に報告済みなので、`Err`は値を持たない
pub type Result<T> = std::result::Result<T, ()>;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum AdErrorKind {
    Warning,
    Deny,
}

#[derive(Debug)]
pub struct AdError {
    pub kind: AdErrorKind,
    pub code: Code,
    pub message: String,
    /// ソースの中の場所がない場合は`None`
    pub place: Option<Place>,
    snippet: String,
    /// 直し方
    pub help: Option<String>,
    /// エディタがそのまま適用できる直し方
    pub fixes: Vec<Fix>,
    /// コンパイラの中で、エラーを報告した場所
    #[cfg(debug_assertions)]
    reported_at: &'static std::panic::Location<'static>,
}

/// エラーか、定義の場所
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Place {
    pub file: Rc<SourceFile>,
    pub bytes: Range<usize>,
}

impl Place {
    /// この場所に書いてあるもの
    pub fn text(&self) -> Option<&str> {
        self.file.text.get(self.bytes.clone())
    }

    pub fn of(token: &[Token]) -> Option<Self> {
        let (first, last) = (token.first()?, token.last()?);
        Some(Place {
            file: Rc::clone(&first.file),
            bytes: first.bytes.start..last.bytes.end.max(first.bytes.start),
        })
    }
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

    /// 最初のエラーの番号
    pub fn first_code(&self) -> Option<Code> {
        let mut errors = self.errors.iter();
        let first = errors.find(|e| e.kind == AdErrorKind::Deny)?;
        Some(first.code)
    }

    /// 最初のエラーの番号と、メッセージと、位置
    #[cfg(test)]
    pub fn first(&self) -> Option<(Code, &str, Range<usize>)> {
        let first = self.iter().find(|e| e.kind == AdErrorKind::Deny)?;
        let bytes = first.place.as_ref().map(|place| place.bytes.clone());
        Some((first.code, &first.message, bytes.unwrap_or_default()))
    }

    pub fn iter(&self) -> impl Iterator<Item = &AdError> {
        self.errors.iter()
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
        self.suggest(message);
    }

    /// `help`と同じ。エディタでそのまま適用できる直し方も付け加える
    pub fn suggest(self, help: impl Into<Help>) {
        let Help { message, fixes } = help.into();
        if let Some(error) = self.errors.borrow_mut().errors.last_mut() {
            error.help = Some(printable(&message));
            error.fixes = fixes;
        }
    }

    /// 最後に報告したエラーに直し方がなければ、`help`を付け加える
    pub fn help_if_none(self, help: Option<Help>) {
        let has_help = |error: &AdError| error.help.is_some();
        if let Some(help) = help
            && !self.errors.borrow().errors.last().is_some_and(has_help)
        {
            self.suggest(help);
        }
    }

    /// 最後に報告したエラーに、エディタがそのまま適用できる直し方を付け加える。
    /// メッセージから分かることなので、`help`には表示しない
    pub fn fix(self, fix: Fix) {
        if let Some(error) = self.errors.borrow_mut().errors.last_mut() {
            error.fixes.push(fix);
        }
    }

    /// 変数`obj`の宣言に`mut`を付ける直し方を、`fix`と同じように付け加える
    pub fn fix_declaration(self, obj: &Object) {
        if let Some(place) = &obj.declared_at {
            self.fix(Fix::Mutable(place.clone()));
        }
    }

    #[track_caller]
    fn report(self, kind: AdErrorKind, code: Code, message: &str) {
        self.errors.borrow_mut().errors.push(AdError {
            kind,
            code,
            message: printable(message),
            place: Place::of(self.token),
            snippet: snippet(self.token),
            help: None,
            fixes: vec![],
            #[cfg(debug_assertions)]
            reported_at: std::panic::Location::caller(),
        });
    }
}

/// まだ表示していないエラー。ソースの中の場所がないものと、後で場所を付けて報告するもの
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Failure {
    pub code: Code,
    pub message: String,
}

impl Failure {
    pub fn new(code: Code, message: impl Into<String>) -> Self {
        Failure {
            code,
            message: message.into(),
        }
    }

    /// `path`を読み書きできない場合
    pub fn file(path: impl Display, error: &io::Error) -> Self {
        Failure::new(Code::FileAccess, format!("{path}: {error}"))
    }

    #[track_caller]
    pub fn report(&self, at: Location) {
        report_error(at, self.code, &self.message);
    }

    pub fn print(&self, color: bool) {
        self.print_as(AdErrorKind::Deny, color);
    }

    pub fn print_warning(&self, color: bool) {
        self.print_as(AdErrorKind::Warning, color);
    }

    fn print_as(&self, kind: AdErrorKind, color: bool) {
        let message = message_with_error_code(kind, self.code, &printable(&self.message));
        print_message(&message, color);
    }
}

/// 何に失敗したかを、番号を付けずに表示する。`code`は、原因のエラーの番号
pub fn print_summary(message: &str, code: Code, color: bool) {
    print_message(
        &format!("\x1b[31merror\x1b[0m: {}", printable(message)),
        color,
    );
    print_explain(code);
}

/// 原因と直し方を調べる方法を表示する
pub fn print_explain(code: Code) {
    print_line(&format!(
        "\nfor more information, try `adelie explain {code}`"
    ));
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

fn message_with_error_code(kind: AdErrorKind, code: Code, msg: &str) -> String {
    let kindmsg = match kind {
        AdErrorKind::Warning => "\x1b[33mwarning",
        AdErrorKind::Deny => "\x1b[31merror",
    };
    format!("{kindmsg}[{code}]\x1b[0m: {msg}")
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

/// 警告を報告する
#[track_caller]
pub fn warn(at: Location, code: Code, message: &str) {
    at.report(AdErrorKind::Warning, code, message);
}

/// エラーを報告する。よく使うものは、下の関数で報告する
#[track_caller]
pub fn report_error(at: Location, code: Code, message: &str) {
    at.report(AdErrorKind::Deny, code, message);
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
pub fn expected_token(at: Location, expect: TokenKind) {
    let message = format!("expected `{expect}`, found {}", found(at));
    report_error(at, Code::UnexpectedToken, &message);
}

/// expected {what}, found {}
#[track_caller]
pub fn expected(at: Location, what: &str) {
    let message = format!("expected {what}, found {}", found(at));
    report_error(at, Code::UnexpectedToken, &message);
}

/// the name `{}` is defined multiple times
#[track_caller]
pub fn duplicate_name(at: Location, ident: &str) {
    let message = format!("the name `{}` is defined multiple times", ident);
    report_error(at, Code::DuplicateName, &message);
}

/// cannot find value `{}` in this scope
#[track_caller]
pub fn value_not_found(at: Location, ident: &str) {
    let message = format!("cannot find value `{}` in this scope", ident);
    report_error(at, Code::NameNotFound, &message);
}

/// expected `,` or `{}`, found {}。`close`は、`,`で区切った並びの終わり
#[track_caller]
pub fn expected_comma_or(at: Location, close: TokenKind) {
    let message = format!("expected `,` or `{close}`, found {}", found(at));
    report_error(at, Code::UnexpectedToken, &message);
}

/// `Result`を使わずに捨てる場合の、直し方
pub const UNUSED_RESULT: &str = "handle it with `?`, `match` or `unwrap()`, or call `.ignore()` to ignore the failure intentionally";

/// expected `{type}`, found `{type}`
#[track_caller]
pub fn mismatched_types(at: Location, expect: &Type, actual: &Type) {
    mismatched_without_conversion(at, expect, actual);
    at.help_if_none(suggest_conversion(expect, actual, at.token()));
}

/// `mismatched_types`と同じ。値を変換する方法は表示しない
#[track_caller]
pub fn mismatched_without_conversion(at: Location, expect: &Type, actual: &Type) {
    let message = if expect.to_string() == actual.to_string() {
        // 別のモジュールか関数にある、同じ名前の型
        show_block_names(&format!("expected `{:#}`, found `{:#}`", expect, actual))
    } else {
        format!("expected `{}`, found `{}`", expect, actual)
    };
    report_error(at, Code::MismatchedTypes, &message);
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
        && (expect.may_equal(actual) || expect.accepts_erased(actual))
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
pub fn function_not_found(at: Location, ident: &str) {
    let message = format!("cannot find function `{}` in this scope", ident);
    report_error(at, Code::NameNotFound, &message);
}

/// no method named `{}` found for type `{}` in the current scope
#[track_caller]
pub fn method_not_found(at: Location, method: &str, ty: &str) {
    let message = format!(
        "no method named `{}` found for type `{}` in the current scope",
        method, ty
    );
    report_error(at, Code::MemberNotFound, &message);
}

/// no field `{}` on type `{}`
#[track_caller]
pub fn field_not_found(at: Location, field: &str, stname: &str) {
    let message = format!("no field `{}` on type `{}`", field, stname);
    report_error(at, Code::MemberNotFound, &message);
}

/// cannot find struct, variant or union type `{}` in this scope
#[track_caller]
pub fn type_not_found(at: Location, ident: &str) {
    let message = format!(
        "cannot find struct, variant or union type `{}` in this scope",
        ident
    );
    report_error(at, Code::NameNotFound, &message);
}

/// missing field{s} {} in initializer of `{}`。`fields`は、`count`個のフィールドの名前
#[track_caller]
pub fn missing_fields(at: Location, fields: &str, count: usize, stname: &str) {
    let plural = if count == 1 { "" } else { "s" };
    let message = format!("missing field{plural} {fields} in initializer of `{stname}`");
    report_error(at, Code::WrongFields, &message);
}

/// `if` may be missing an `else` clause: expected `()`, found `{}`
#[track_caller]
pub fn missing_else(at: Location, then_type: &Type) {
    let message =
        format!("`if` may be missing an `else` clause: expected `()`, found `{then_type}`");
    report_error(at, Code::MismatchedTypes, &message);
    if is_result(then_type) {
        return at.help(UNUSED_RESULT);
    }
    at.help(
        "without `else`, the value is `()`: add `;` to discard the value, or add `else { .. }`",
    );
}

/// invalid left-hand side of assignment
#[track_caller]
pub fn invalid_assignment(at: Location) {
    let message = "invalid left-hand side of assignment".to_string();
    report_error(at, Code::InvalidAssignment, &message);
}

/// cannot cast as `{}`
#[track_caller]
pub fn cannot_cast(at: Location, ty: &Type) {
    let message = format!("cannot cast as `{}`", ty);
    report_error(at, Code::InvalidCast, &message);
}

/// cannot apply unary operator `-` to type `{}`
#[track_caller]
pub fn cannot_negate(at: Location, ty: &Type) {
    let message = format!("cannot apply unary operator `-` to type `{}`", ty);
    report_error(at, Code::InvalidOperand, &message);
}

/// type `{}` cannot be dereferenced
#[track_caller]
pub fn cannot_dereference(at: Location, ty: &Type) {
    let message = format!("type `{}` cannot be dereferenced", ty);
    report_error(at, Code::InvalidOperand, &message);
}

/// cannot [+-*/%] `{}` to `{}`
#[track_caller]
pub fn cannot_calculate(at: Location, kind: BinaryOpKind, lty: &Type, rty: &Type) {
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
    report_error(at, Code::InvalidOperand, &message);
}

/// no implementation for `{}` {op} `{}`
#[track_caller]
pub fn no_operator(at: Location, kind: BinaryOpKind, lty: &Type, rty: &Type) {
    let message = format!("no implementation for `{}` {} `{}`", lty, kind, rty);
    report_error(at, Code::InvalidOperand, &message);
}

/// use of possibly-uninitialized variable: `{}`
#[track_caller]
pub fn uninitialized(at: Location, ident: &str) {
    let message = format!("use of possibly-uninitialized variable: `{}`", ident);
    report_error(at, Code::Uninitialized, &message);
}

/// cannot assign twice to immutable variable: `{}`
#[track_caller]
pub fn assigned_twice(at: Location, ident: &str) {
    let message = format!("cannot assign twice to immutable variable: `{}`", ident);
    report_error(at, Code::NotMutable, &message);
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
pub fn wrong_arg_count(at: Location, expect: ArgCount, actual: usize) {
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
    report_error(at, Code::WrongArgCount, &message);
}

/// cannot {}, as `{}` is not declared as mutable
#[track_caller]
pub fn not_mutable(at: Location, action: &str, reason: &str) {
    let message = format!("cannot {action}, as {reason}");
    report_error(at, Code::NotMutable, &message);
}

/// {} is private
#[track_caller]
pub fn private_item(at: Location, item: &str) {
    let message = format!("{item} is private");
    report_error(at, Code::PrivateItem, &message);
}

/// unresolved import `{}`
#[track_caller]
pub fn unresolved_import(at: Location, path: &str, reason: Option<&Failure>) {
    let mut message = format!("unresolved import `{path}`");
    let mut code = Code::UnresolvedPath;
    if let Some(reason) = reason {
        message += &format!(": {}", reason.message);
        code = reason.code;
    }
    report_error(at, code, &message);
}

/// file not found for module `{}`
#[track_caller]
pub fn module_file_not_found(at: Location, name: &str) {
    let message = format!("file not found for module `{name}`");
    report_error(at, Code::FileNotLoaded, &message);
}
