//! 空白の入れ方を決めるための、トークンの種類

use crate::formatter::piece::Piece;
use crate::syntax::keyword::Keyword;
use crate::syntax::lexer;
use crate::syntax::token::{Delimiter, LiteralKind, TokenKind};

/// 型引数の`<`に対応する`>`や、クロージャの引数の`|`に対応する`|`を探す、トークンの数。
/// `a < b`の場合に、ファイルの最後まで何度も調べないようにする
const MAX_LOOKAHEAD: usize = 1000;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Role {
    /// 名前、値、型など
    Word,
    /// 後ろに値や型を書く、キーワード
    Keyword,
    /// `-x`の`-`のように、後ろの値に付ける記号
    Prefix,
    /// `a + b`の`+`のように、両側に空白を入れる記号
    Binary,
    /// `>>`の2文字目のように、前の記号の続き
    Joined,
    /// `x?`の`?`や、`println!`の`!`
    Postfix,
    /// `.`と`::`
    Path,
    /// `..`や`..<`
    Range,
    /// `,`、`;`、`:`
    Separator,
    Open(Group),
    Close(Group),
    /// 引数のないクロージャの`||`
    NoParams,
    Comment,
}

/// 括弧の種類
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Group {
    Parenthesis,
    Bracket,
    /// 内側に空白を入れる`{ }`
    Block,
    /// `use a::{b, c}`の`{ }`
    Use,
    /// 型引数の`< >`
    Generics,
    /// `impl<T>`の`< >`
    ImplGenerics,
    /// クロージャの引数の`| |`
    Params,
}

impl Role {
    /// 後ろに`(`や`[`などを続けて書けるか
    fn is_callable(self) -> bool {
        match self {
            Role::Word | Role::Postfix => true,
            Role::Close(group) => !matches!(
                group,
                Group::Block | Group::Use | Group::ImplGenerics | Group::Params
            ),
            _ => false,
        }
    }

    /// 後ろの`-`などが、2つの値の間に書いた記号になるか
    pub fn is_value(self) -> bool {
        self.is_callable() || self == Role::Close(Group::Block)
    }
}

/// `prev`と`next`の間に、空白を入れるか
fn has_space(prev: Role, next: Role) -> bool {
    use Group::{Block, Bracket, Generics, ImplGenerics, Parenthesis};
    match (prev, next) {
        (Role::Open(Block), Role::Close(Block)) => false,
        (_, Role::Binary | Role::Close(Block)) | (Role::Open(Block), _) => true,
        (_, Role::Joined | Role::Postfix | Role::Separator | Role::Close(_)) => false,
        (Role::Prefix | Role::Path | Role::Open(_), _) => false,
        // `1.. if a => ..`
        (Role::Range, next) => matches!(next, Role::Open(Block) | Role::Keyword),
        (_, Role::Path | Role::Range) => !prev.is_value(),
        (_, Role::Open(Parenthesis | Bracket | Generics)) => !prev.is_callable(),
        (_, Role::Open(ImplGenerics)) => false,
        _ => true,
    }
}

/// `prev`と`next`の間に入れる空白。`roles`は、それぞれの種類
pub fn space(roles: [Role; 2], prev: &Piece, next: &Piece) -> &'static str {
    let is_number = prev.token.is_some_and(|token| {
        matches!(
            token.kind,
            TokenKind::Literal(LiteralKind::Integer(_) | LiteralKind::Float(_))
        )
    });
    // `ctor`という名前のフィールドの、`a.ctor`
    let is_field = next.text == ".ctor" && roles[0].is_value();
    // `10i64`
    if is_field || is_number && roles[1] == Role::Word && !next.is_separated {
        return "";
    }
    // `1. .abs()`、`1 .0`
    let is_decimal =
        is_number && next.text.starts_with('.') && (prev.text.ends_with('.') || next.text == ".");
    let is_required = next.is_separated
        && roles[1] != Role::Comment
        && (lexer::is_joined(prev.text, next.text) || is_decimal);
    if has_space(roles[0], roles[1]) || is_required {
        " "
    } else {
        ""
    }
}

/// `pieces[idx]`より後ろにあるトークンと、`pieces`の中の位置
pub fn tokens_after<'a>(
    pieces: &'a [Piece],
    idx: usize,
) -> impl Iterator<Item = (usize, &'a TokenKind)> {
    let pieces = pieces.iter().enumerate().skip(idx + 1);
    pieces.filter_map(|(i, piece)| Some((i, &piece.token?.kind)))
}

/// `|`から始まるクロージャの引数の、終わりの`|`があるか
pub fn has_params_end(pieces: &[Piece], idx: usize) -> bool {
    let mut depth = 0;
    for (_, kind) in tokens_after(pieces, idx).take(MAX_LOOKAHEAD) {
        match kind {
            TokenKind::OpenDelim(_) => depth += 1,
            TokenKind::CloseDelim(_) if depth == 0 => return false,
            TokenKind::CloseDelim(_) => depth -= 1,
            TokenKind::Or if depth == 0 => return true,
            TokenKind::Semi | TokenKind::FatArrow if depth == 0 => return false,
            _ => (),
        }
    }
    false
}

/// `pieces[idx]`の`<`が、比較ではなく、型引数の始まりか。`prev`は、その前にある2つのトークンで、
/// `has_value`は、それが値の終わりになるか
pub fn is_generics(
    pieces: &[Piece],
    idx: usize,
    prev: [Option<&TokenKind>; 2],
    has_value: bool,
) -> bool {
    let is_type = match prev {
        // `f::<i32>`、`impl<T>`
        [_, Some(TokenKind::PathSep)] => true,
        [_, Some(TokenKind::Keyword(Keyword::Impl | Keyword::Fn))] => true,
        // `fn f<T>`、`struct A<T>`
        [
            Some(TokenKind::Keyword(keyword)),
            Some(TokenKind::Identifier(_)),
        ] => matches!(
            keyword,
            Keyword::Fn | Keyword::Struct | Keyword::Enum | Keyword::Trait | Keyword::Class
        ),
        [
            _,
            Some(TokenKind::Identifier(_) | TokenKind::Keyword(Keyword::SelfUpper)),
        ] => false,
        _ if has_value => return false,
        // `<T as Trait>::f`
        _ => true,
    };
    // 定数の名前は、全て大文字になる
    let is_type_name = matches!(
        prev[1],
        Some(TokenKind::Identifier(name))
            if name.starts_with(char::is_uppercase) && name.contains(char::is_lowercase)
    );
    let mut depth = 1;
    let mut delims = 0;
    let mut tokens = tokens_after(pieces, idx).take(MAX_LOOKAHEAD);
    while let Some((end, kind)) = tokens.next() {
        match kind {
            TokenKind::OpenDelim(Delimiter::Brace) => return false,
            TokenKind::OpenDelim(_) => delims += 1,
            TokenKind::CloseDelim(_) if delims == 0 => return false,
            TokenKind::CloseDelim(_) => delims -= 1,
            TokenKind::Lt if delims == 0 => depth += 1,
            TokenKind::Gt if delims == 0 && depth > 1 => depth -= 1,
            TokenKind::Gt if delims == 0 => {
                return is_type
                    || tokens.next().is_none_or(|(next, kind)| {
                        // `f(a < b, c >= d)`。`let a: Vec<i32>=b;`の場合もある
                        let is_operator = *kind == TokenKind::Assign
                            && !pieces[next].is_separated
                            && next == end + 1;
                        !(is_operator && !is_type_name || begins_value(kind))
                    });
            }
            // `[i32; 3]`
            TokenKind::Semi | TokenKind::Literal(_) if delims > 0 => (),
            TokenKind::Identifier(_)
            | TokenKind::Underscore
            | TokenKind::Type(_)
            | TokenKind::Label(_)
            | TokenKind::PathSep
            | TokenKind::Comma
            | TokenKind::Colon
            | TokenKind::And
            | TokenKind::Not
            | TokenKind::Plus
            | TokenKind::Assign
            | TokenKind::RArrow
            | TokenKind::Lt
            | TokenKind::Gt
            | TokenKind::Keyword(
                Keyword::As
                | Keyword::Crate
                | Keyword::Dyn
                | Keyword::Fn
                | Keyword::Impl
                | Keyword::Mut
                | Keyword::SelfUpper
                | Keyword::Super,
            ) => (),
            _ => return false,
        }
    }
    false
}

/// 値の始まりになるか。`a < b, c > d`の`>`の後ろを調べる
fn begins_value(kind: &TokenKind) -> bool {
    match kind {
        TokenKind::Keyword(keyword) => !matches!(
            keyword,
            Keyword::As | Keyword::Else | Keyword::For | Keyword::In | Keyword::Where
        ),
        TokenKind::OpenDelim(delim) => *delim != Delimiter::Brace,
        TokenKind::Identifier(_)
        | TokenKind::Literal(_)
        | TokenKind::Type(_)
        | TokenKind::Label(_)
        | TokenKind::Minus
        | TokenKind::Star
        | TokenKind::And
        | TokenKind::Not => true,
        _ => false,
    }
}
