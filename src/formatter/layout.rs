//! 行の字下げと、トークンの種類を決める
//!
//! 改行する場所は、書いた人が決める。ただし、`{ }`の中に何もない場合や、`else`と`{`の前では、改行しない。行の字下げは、
//! - 括弧の中では、その括弧を開いた行よりも1つ深くする。閉じる括弧で始まる行は、開いた行と同じにする
//! - 文や要素の途中で改行した場合は、2行目からを1つ深くする
//!
//! ように決める

use crate::formatter::piece::Piece;
use crate::formatter::role::{Group, Role, has_params_end, is_generics, tokens_after};
use crate::syntax::keyword::Keyword;
use crate::syntax::token::{Delimiter, TokenKind};

/// トークンかコメントの、整形した後の書き方
#[derive(Clone, Copy, Debug)]
pub struct Placement {
    pub role: Role,
    /// 行の先頭になる場合の、字下げの深さ
    pub indent: Option<usize>,
}

/// 文や、`,`で区切った要素
#[derive(Clone, Default)]
struct Item {
    /// 属性以外のトークンを読んだか
    is_started: bool,
    kind: Option<ItemKind>,
    /// 2行目からの字下げをしたか
    is_continued: bool,
    /// 属性を読んでいる途中か
    is_attribute: bool,
    /// `match`の分岐の、`=>`を読んだか
    has_arrow: bool,
    /// `match`を読んだ後で、まだ`{`を読んでいないか
    is_match: bool,
    /// `where`を読んだか。その後ろの`,`は、要素を区切らない
    has_where: bool,
    /// `if`や`fn`などを書いた行の字下げ。`{`で始まる行と、その`}`で始まる行は、これに合わせる
    block_indent: Option<usize>,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ItemKind {
    /// `if`や`fn`など、`}`で終わるもの
    Block,
    Use,
    Other,
}

struct Frame {
    /// ファイルの全体の場合は`None`
    group: Option<Group>,
    /// 中の行の字下げ
    indent: usize,
    /// 閉じる括弧で始まる行の字下げ
    outer: usize,
    is_match: bool,
    item: Item,
}

struct Layout<'p, 'a> {
    pieces: &'p [Piece<'a>],
    /// それぞれの、後ろにある最初のトークン
    next: Vec<Option<&'a TokenKind>>,
    frames: Vec<Frame>,
    /// 前にある2つのトークン
    prev: [Option<&'a TokenKind>; 2],
    prev_role: Option<Role>,
    /// 今の行の字下げ
    indent: usize,
    /// 今の行が、閉じる括弧で始まるか
    begins_with_close: bool,
    /// `>>=`のように、前の記号とつなげるトークンの、残りの数
    joined: usize,
}

/// 括弧は、対応していなければならない
pub fn lay_out(pieces: &[Piece]) -> Vec<Placement> {
    let file = Frame {
        group: None,
        indent: 0,
        outer: 0,
        is_match: false,
        item: Item::default(),
    };
    let mut next = vec![None; pieces.len()];
    for i in (1..pieces.len()).rev() {
        next[i - 1] = pieces[i].token.map(|token| &token.kind).or(next[i]);
    }
    let mut layout = Layout {
        pieces,
        next,
        frames: vec![file],
        prev: [None; 2],
        prev_role: None,
        indent: 0,
        begins_with_close: false,
        joined: 0,
    };
    (0..pieces.len()).map(|i| layout.place(i)).collect()
}

impl<'a> Layout<'_, 'a> {
    fn top(&self) -> &Frame {
        // ファイルの全体を表すものは、取り除かない
        &self.frames[self.frames.len() - 1]
    }

    fn item(&mut self) -> &mut Item {
        let last = self.frames.len() - 1;
        &mut self.frames[last].item
    }

    fn place(&mut self, idx: usize) -> Placement {
        let piece = &self.pieces[idx];
        let is_first = idx == 0 || piece.newlines > 0;
        let is_first = is_first && !self.joins_line(idx);
        let Some(token) = piece.token else {
            // コメントは、次の行に合わせる
            let next = self.next[idx];
            let is_end = next.is_none_or(|kind| matches!(kind, TokenKind::CloseDelim(_)));
            let indent = match next {
                Some(kind) if !is_end => self.indent_of(kind).0,
                _ => self.top().indent,
            };
            return Placement {
                role: Role::Comment,
                indent: is_first.then_some(indent),
            };
        };
        let kind = &token.kind;
        if is_first {
            let (indent, is_continued) = self.indent_of(kind);
            self.item().is_continued |= is_continued;
            self.indent = indent;
            self.begins_with_close = self.closes(kind);
        }
        let role = self.role(idx, kind);
        self.update(idx, kind, role);
        self.prev = [self.prev[1], Some(kind)];
        self.prev_role = Some(role);
        Placement {
            role,
            indent: is_first.then_some(self.indent),
        }
    }

    /// 書いた人が改行していても、前の行に続けるか
    fn joins_line(&self, idx: usize) -> bool {
        let is_after_token = idx > 0 && self.pieces[idx - 1].token.is_some();
        let Some(token) = self.pieces[idx].token.filter(|_| is_after_token) else {
            return false;
        };
        let item = &self.top().item;
        match token.kind {
            TokenKind::Keyword(Keyword::Else) => {
                item.is_started && self.prev_role == Some(Role::Close(Group::Block))
            }
            // 条件や引数が複数行になる場合は、`{`を次の行に書いた方が、中身と区別しやすい
            TokenKind::OpenDelim(Delimiter::Brace) => {
                item.is_started && !item.is_continued && !item.has_where
            }
            _ => self.closes(&token.kind) && matches!(self.prev_role, Some(Role::Open(_))),
        }
    }

    /// 今の括弧を閉じるか。型引数の`>`と、クロージャの引数の`|`は、開いた時に対応するものを確かめている
    fn closes(&self, kind: &TokenKind) -> bool {
        match self.top().group {
            Some(Group::Generics | Group::ImplGenerics) => *kind == TokenKind::Gt,
            Some(Group::Params) => *kind == TokenKind::Or,
            _ => matches!(kind, TokenKind::CloseDelim(_)),
        }
    }

    /// `kind`で始まる行の字下げと、文や要素の途中として深くしたか
    fn indent_of(&self, kind: &TokenKind) -> (usize, bool) {
        let frame = self.top();
        let item = &frame.item;
        if self.closes(kind) {
            return (frame.outer, false);
        }
        if !item.is_started {
            return (frame.indent, false);
        }
        match kind {
            TokenKind::OpenDelim(Delimiter::Brace) | TokenKind::Keyword(Keyword::Else) => {
                (item.block_indent.unwrap_or(frame.indent), false)
            }
            TokenKind::Keyword(Keyword::Where) => (frame.indent, false),
            // `match`の分岐のパターン
            TokenKind::Or if frame.is_match && !item.has_arrow => (frame.indent, false),
            // 複数行の値に続くメソッドは、値の最後の行に合わせる
            TokenKind::Dot | TokenKind::Question
                if !item.is_continued && self.begins_with_close && self.indent == frame.indent =>
            {
                (frame.indent, false)
            }
            _ => (frame.indent + 1, true),
        }
    }

    fn role(&mut self, idx: usize, kind: &'a TokenKind) -> Role {
        if self.joined > 0 {
            self.joined -= 1;
            return Role::Joined;
        }
        let item = &self.top().item;
        let has_value = item.is_started && self.prev_role.is_some_and(Role::is_value);
        let is_pattern = self.top().is_match && !item.has_arrow;
        let next = self.next[idx];
        match kind {
            TokenKind::OpenDelim(Delimiter::Parenthesis) => Role::Open(Group::Parenthesis),
            TokenKind::OpenDelim(Delimiter::Bracket) => Role::Open(Group::Bracket),
            TokenKind::OpenDelim(Delimiter::Brace) => {
                let is_use =
                    item.kind == Some(ItemKind::Use) || self.top().group == Some(Group::Use);
                Role::Open(if is_use { Group::Use } else { Group::Block })
            }
            _ if self.closes(kind) => self.top().group.map_or(Role::Word, Role::Close),
            TokenKind::Comma | TokenKind::Semi | TokenKind::Colon => Role::Separator,
            TokenKind::Dot | TokenKind::PathSep => Role::Path,
            TokenKind::DotDot
            | TokenKind::DotDotLt
            | TokenKind::DotDotLe
            | TokenKind::DotDotEq
            | TokenKind::DotDotDot => Role::Range,
            TokenKind::Question if has_value => Role::Postfix,
            // `println!(..)`
            TokenKind::Not if has_value => Role::Postfix,
            // `-> !`
            TokenKind::Not if next.is_none_or(ends_type) => Role::Word,
            TokenKind::Pound | TokenKind::Question | TokenKind::Not => Role::Prefix,
            TokenKind::Minus | TokenKind::Star | TokenKind::And | TokenKind::AndAnd
                if !has_value =>
            {
                Role::Prefix
            }
            TokenKind::OrOr if !has_value => Role::NoParams,
            // `| A | B => ..`の、最初の`|`
            TokenKind::Or if is_pattern && !item.is_started => Role::Keyword,
            TokenKind::Or if !has_value && has_params_end(self.pieces, idx) => {
                Role::Open(Group::Params)
            }
            TokenKind::Lt if is_generics(self.pieces, idx, self.prev, has_value) => {
                let is_impl = self.prev[1] == Some(&TokenKind::Keyword(Keyword::Impl));
                Role::Open(if is_impl {
                    Group::ImplGenerics
                } else {
                    Group::Generics
                })
            }
            TokenKind::Gt => {
                self.joined = self.count_joined(idx);
                Role::Binary
            }
            TokenKind::Keyword(keyword) => keyword_role(*keyword, next),
            TokenKind::Identifier(_)
            | TokenKind::Underscore
            | TokenKind::Label(_)
            | TokenKind::Literal(_)
            | TokenKind::Type(_)
            | TokenKind::Comment(_)
            | TokenKind::Unknown(_)
            | TokenKind::CloseDelim(_)
            | TokenKind::Eof => Role::Word,
            _ => Role::Binary,
        }
    }

    /// `>`と、すぐ後ろにあるトークンを、`>>`や`>>=`や`>=`として読む場合の、後ろのトークンの数
    fn count_joined(&self, idx: usize) -> usize {
        let mut kinds = tokens_after(self.pieces, idx)
            .take(2)
            .zip(idx + 1..)
            .take_while(|((i, _), expected)| i == expected && !self.pieces[*i].is_separated)
            .map(|((_, kind), _)| kind);
        match [kinds.next(), kinds.next()] {
            [Some(TokenKind::Gt), Some(TokenKind::Assign)] => 2,
            [Some(TokenKind::Gt | TokenKind::Assign), _] => 1,
            _ => 0,
        }
    }

    /// 読んだトークンに合わせて、状態を変える
    fn update(&mut self, idx: usize, kind: &TokenKind, role: Role) {
        if let Role::Close(group) = role {
            return self.close(idx, group);
        }
        let indent = self.indent;
        // `pub(crate)`
        let is_visibility = self.prev[1] == Some(&TokenKind::Keyword(Keyword::Pub))
            && *kind == TokenKind::OpenDelim(Delimiter::Parenthesis);
        let item = self.item();
        if *kind == TokenKind::Pound {
            item.is_attribute = true;
        }
        if item.is_attribute {
            if let Role::Open(group) = role {
                self.open(group, indent, false);
            }
            return;
        }
        if item.kind.is_none() && !is_visibility {
            item.kind = item_kind(kind);
        }
        item.is_started = true;
        match kind {
            TokenKind::Keyword(Keyword::Match) => {
                item.is_match = true;
                item.block_indent.get_or_insert(indent);
            }
            TokenKind::Keyword(Keyword::Where) => item.has_where = true,
            TokenKind::Keyword(keyword) if begins_block(*keyword) || *keyword == Keyword::Else => {
                item.block_indent.get_or_insert(indent);
            }
            TokenKind::Assign if item.kind != Some(ItemKind::Block) => item.block_indent = None,
            TokenKind::FatArrow => {
                item.has_arrow = true;
                item.kind = None;
                item.block_indent = None;
            }
            TokenKind::Comma if !item.has_where => *item = Item::default(),
            TokenKind::Semi => *item = Item::default(),
            _ => (),
        }
        if let Role::Open(group) = role {
            let item = self.item();
            let is_block = group == Group::Block;
            let is_match = is_block && std::mem::take(&mut item.is_match);
            let outer = item.block_indent.filter(|_| is_block).unwrap_or(indent);
            self.open(group, outer, is_match);
        }
    }

    fn open(&mut self, group: Group, outer: usize, is_match: bool) {
        self.frames.push(Frame {
            group: Some(group),
            indent: outer + 1,
            outer,
            is_match,
            item: Item::default(),
        });
    }

    fn close(&mut self, idx: usize, group: Group) {
        self.frames.pop();
        let next = self.next[idx];
        let item = self.item();
        if item.is_attribute {
            item.is_attribute = false;
        } else if group == Group::Block
            && item.kind == Some(ItemKind::Block)
            && !next.is_some_and(continues_block)
        {
            *item = Item::default();
        }
    }
}

/// `if`などの`}`の後ろに`next`がある場合に、文が続くか。`if let A { x } = a {`の、パターンの`}`のこともある
fn continues_block(next: &TokenKind) -> bool {
    matches!(
        next,
        TokenKind::Keyword(Keyword::Else | Keyword::In)
            | TokenKind::Dot
            | TokenKind::Question
            | TokenKind::Assign
            | TokenKind::Or
    )
}

/// 文の先頭の`kind`から分かる、文の種類。`pub`などの場合は、次のトークンで決める
fn item_kind(kind: &TokenKind) -> Option<ItemKind> {
    match kind {
        TokenKind::Keyword(Keyword::Pub) | TokenKind::Label(_) | TokenKind::Colon => None,
        TokenKind::Keyword(Keyword::Use) => Some(ItemKind::Use),
        TokenKind::Keyword(Keyword::Match) | TokenKind::OpenDelim(Delimiter::Brace) => {
            Some(ItemKind::Block)
        }
        TokenKind::Keyword(keyword) if begins_block(*keyword) => Some(ItemKind::Block),
        _ => Some(ItemKind::Other),
    }
}

/// `match`以外の、後ろに`{ }`を書くキーワードか
fn begins_block(keyword: Keyword) -> bool {
    matches!(
        keyword,
        Keyword::Class
            | Keyword::Enum
            | Keyword::Extern
            | Keyword::Fn
            | Keyword::For
            | Keyword::If
            | Keyword::Impl
            | Keyword::Loop
            | Keyword::Mod
            | Keyword::Struct
            | Keyword::Trait
            | Keyword::While
    )
}

fn keyword_role(keyword: Keyword, next: Option<&TokenKind>) -> Role {
    let is_open = matches!(next, Some(TokenKind::OpenDelim(Delimiter::Parenthesis)));
    let is_word = match keyword {
        Keyword::Crate
        | Keyword::Ctor
        | Keyword::False
        | Keyword::SelfLower
        | Keyword::SelfUpper
        | Keyword::Super
        | Keyword::True => true,
        // `fn(i32)`、`pub(crate)`
        Keyword::Fn | Keyword::Pub => is_open,
        Keyword::Impl => next == Some(&TokenKind::Lt),
        _ => false,
    };
    if is_word { Role::Word } else { Role::Keyword }
}

/// 型`!`の後ろになるか
fn ends_type(next: &TokenKind) -> bool {
    matches!(
        next,
        TokenKind::OpenDelim(Delimiter::Brace)
            | TokenKind::CloseDelim(_)
            | TokenKind::Semi
            | TokenKind::Comma
            | TokenKind::Gt
            | TokenKind::Or
            | TokenKind::Assign
            | TokenKind::Keyword(Keyword::Where)
    )
}
