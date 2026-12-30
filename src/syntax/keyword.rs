//! キーワード

use std::fmt;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Keyword {
    As,
    Class,
    Crate,
    Ctor,
    Break,
    Continue,
    Dyn,
    Else,
    Enum,
    Extern,
    False,
    Fn,
    For,
    If,
    In,
    Impl,
    Let,
    Loop,
    Match,
    Pub,
    Mod,
    Mut,
    SelfLower,
    SelfUpper,
    Return,
    Struct,
    Super,
    Trait,
    True,
    Use,
    Where,
    While,
}

/// 識別子と同じ形をしているキーワード。`.ctor`は含まない
pub const KEYWORDS: [(&str, Keyword); 31] = [
    ("as", Keyword::As),
    ("break", Keyword::Break),
    ("class", Keyword::Class),
    ("continue", Keyword::Continue),
    ("crate", Keyword::Crate),
    ("dyn", Keyword::Dyn),
    ("else", Keyword::Else),
    ("enum", Keyword::Enum),
    ("extern", Keyword::Extern),
    ("false", Keyword::False),
    ("fn", Keyword::Fn),
    ("for", Keyword::For),
    ("if", Keyword::If),
    ("impl", Keyword::Impl),
    ("in", Keyword::In),
    ("let", Keyword::Let),
    ("loop", Keyword::Loop),
    ("match", Keyword::Match),
    ("mod", Keyword::Mod),
    ("mut", Keyword::Mut),
    ("pub", Keyword::Pub),
    ("return", Keyword::Return),
    ("self", Keyword::SelfLower),
    ("Self", Keyword::SelfUpper),
    ("struct", Keyword::Struct),
    ("super", Keyword::Super),
    ("trait", Keyword::Trait),
    ("true", Keyword::True),
    ("use", Keyword::Use),
    ("where", Keyword::Where),
    ("while", Keyword::While),
];

impl fmt::Display for Keyword {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let found = KEYWORDS.iter().find(|(_, keyword)| keyword == self);
        f.write_str(found.map_or(".ctor", |(name, _)| name))
    }
}
