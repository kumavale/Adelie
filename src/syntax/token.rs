//! トークン

use crate::program::types::{Float, Numeric, Type};
use crate::source::SourceFile;
use crate::syntax::keyword::Keyword;
use std::fmt;
use std::ops::Range;
use std::rc::Rc;

#[derive(Clone, Debug, PartialEq)]
pub struct Token {
    pub kind: TokenKind,
    pub cur: Range<usize>,
    pub line: usize,
    pub file: Rc<SourceFile>,
    /// `file`の中の、バイト単位の位置
    pub bytes: Range<usize>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum TokenKind {
    Plus,    // +
    Minus,   // -
    Star,    // *
    Slash,   // /
    Percent, // %

    Caret, // ^
    Not,   // !
    And,   // &
    Or,    // |

    AndAnd, // &&
    OrOr,   // ||

    Shl, // <<
    Shr, // >>

    Pound,    // #
    Question, // ?
    At,       // @

    /// An opening delimiter (e.g., `{`).
    OpenDelim(Delimiter),
    /// An closing delimiter (e.g., `}`).
    CloseDelim(Delimiter),

    EqEq,    // ==
    Lt,      // <
    Le,      // <=
    Ne,      // !=
    Gt,      // >
    Ge,      // >=
    CaretEq, // ^=
    AndEq,   // &=
    OrEq,    // |=
    ShlEq,   // <<=
    ShrEq,   // >>=

    Assign,    // =
    PlusEq,    // +=
    MinusEq,   // -=
    StarEq,    // *=
    SlashEq,   // /=
    PercentEq, // %=

    Dot,     // .
    Comma,   // ,
    Semi,    // ;
    Colon,   // :
    PathSep, // ::

    DotDot,    // ..
    DotDotLt,  // ..<
    DotDotLe,  // ..<=
    DotDotEq,  // ..= 使えないが、`..<=`と書くことを案内する
    DotDotDot, // ...

    RArrow,   // ->
    FatArrow, // =>

    Keyword(Keyword),
    Identifier(String), // [a-zA-Z_][0-9a-zA-Z_]*
    /// `_`。名前としては使えない
    Underscore,
    /// ループの名前。`'`は含まない
    Label(String),
    Literal(LiteralKind),
    Type(Primitive),

    #[allow(dead_code)]
    Comment(CommentKind), // TODO

    Unknown(String),
    Eof,
}

/// `i32`のように、名前が決まっている型。トークンは数が多いので、大きい`Type`の代わりに使う
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Primitive {
    Numeric(Numeric),
    Float(Float),
    Bool,
    Char,
    String,
}

impl From<Primitive> for Type {
    fn from(ty: Primitive) -> Type {
        match ty {
            Primitive::Numeric(ty) => Type::Numeric(ty),
            Primitive::Float(ty) => Type::Float(ty),
            Primitive::Bool => Type::Bool,
            Primitive::Char => Type::Char,
            Primitive::String => Type::String,
        }
    }
}

impl fmt::Display for Primitive {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        Type::from(*self).fmt(f)
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum LiteralKind {
    Char(char),
    String(String),
    /// `b'a'`
    Byte(u8),
    Integer(i128),
    Float(String),
}

impl fmt::Display for LiteralKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            LiteralKind::Char(c) => write!(f, "{:?}", c),
            LiteralKind::String(s) => write!(f, "{:?}", s),
            LiteralKind::Byte(byte) => write!(f, "b{:?}", char::from(*byte)),
            LiteralKind::Integer(i) => write!(f, "{}", i),
            LiteralKind::Float(s) => write!(f, "{}", s),
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CommentKind {
    #[allow(dead_code)]
    LineComment(String), // TODO
    #[allow(dead_code)]
    BlockComment(String), // TODO
}

impl fmt::Display for CommentKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            CommentKind::LineComment(s) => write!(f, "{}", s),
            CommentKind::BlockComment(s) => write!(f, "{}", s),
        }
    }
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum Delimiter {
    /// `( ... )`
    Parenthesis,
    /// `{ ... }`
    Brace,
    /// `[ ... ]`
    Bracket,
}

impl fmt::Display for TokenKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            TokenKind::Plus => write!(f, "+"),
            TokenKind::Minus => write!(f, "-"),
            TokenKind::Star => write!(f, "*"),
            TokenKind::Slash => write!(f, "/"),
            TokenKind::Percent => write!(f, "%"),

            TokenKind::Caret => write!(f, "^"),
            TokenKind::Not => write!(f, "!"),
            TokenKind::And => write!(f, "&"),
            TokenKind::Or => write!(f, "|"),

            TokenKind::AndAnd => write!(f, "&&"),
            TokenKind::OrOr => write!(f, "||"),

            TokenKind::Shl => write!(f, "<<"),
            TokenKind::Shr => write!(f, ">>"),

            TokenKind::Pound => write!(f, "#"),
            TokenKind::Question => write!(f, "?"),
            TokenKind::At => write!(f, "@"),

            TokenKind::OpenDelim(Delimiter::Parenthesis) => write!(f, "("),
            TokenKind::OpenDelim(Delimiter::Brace) => write!(f, "{{"),
            TokenKind::OpenDelim(Delimiter::Bracket) => write!(f, "["),
            TokenKind::CloseDelim(Delimiter::Parenthesis) => write!(f, ")"),
            TokenKind::CloseDelim(Delimiter::Brace) => write!(f, "}}"),
            TokenKind::CloseDelim(Delimiter::Bracket) => write!(f, "]"),

            TokenKind::EqEq => write!(f, "=="),
            TokenKind::Lt => write!(f, "<"),
            TokenKind::Le => write!(f, "<="),
            TokenKind::Ne => write!(f, "!="),
            TokenKind::Gt => write!(f, ">"),
            TokenKind::Ge => write!(f, ">="),
            TokenKind::CaretEq => write!(f, "^="),
            TokenKind::AndEq => write!(f, "&="),
            TokenKind::OrEq => write!(f, "|="),
            TokenKind::ShlEq => write!(f, "<<="),
            TokenKind::ShrEq => write!(f, ">>="),

            TokenKind::Assign => write!(f, "="),
            TokenKind::PlusEq => write!(f, "+="),
            TokenKind::MinusEq => write!(f, "-="),
            TokenKind::StarEq => write!(f, "*="),
            TokenKind::SlashEq => write!(f, "/="),
            TokenKind::PercentEq => write!(f, "%="),

            TokenKind::Dot => write!(f, "."),
            TokenKind::Comma => write!(f, ","),
            TokenKind::Semi => write!(f, ";"),
            TokenKind::Colon => write!(f, ":"),
            TokenKind::PathSep => write!(f, "::"),

            TokenKind::DotDot => write!(f, ".."),
            TokenKind::DotDotLt => write!(f, "..<"),
            TokenKind::DotDotLe => write!(f, "..<="),
            TokenKind::DotDotEq => write!(f, "..="),
            TokenKind::DotDotDot => write!(f, "..."),

            TokenKind::RArrow => write!(f, "->"),
            TokenKind::FatArrow => write!(f, "=>"),

            TokenKind::Keyword(kw) => write!(f, "{}", kw),
            TokenKind::Identifier(id) => write!(f, "{}", id),
            TokenKind::Underscore => write!(f, "_"),
            TokenKind::Label(name) => write!(f, "'{}", name),
            TokenKind::Literal(li) => write!(f, "{}", li),
            TokenKind::Type(ty) => write!(f, "{}", ty),
            TokenKind::Comment(co) => write!(f, "{}", co),

            TokenKind::Unknown(s) => write!(f, "{}", s),
            TokenKind::Eof => write!(f, "end of file"),
        }
    }
}
