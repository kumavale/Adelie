//! 項目の前に書く、属性と`pub`
//!
//! ```text
//! OuterAttr :
//!     `#` `[` MetaItem `]`
//! MetaItem :
//!     IDENTIFIER `(` IDENTIFIER `=` STRING_LITERAL ( `,` IDENTIFIER `=` STRING_LITERAL ) * `)`
//!   | `derive` `(` ( IDENTIFIER ( `,` IDENTIFIER ) * `,` ? ) ? `)`
//!   | TestAttr
//!   | `builtin`
//!   | `hidden`
//! Visibility :
//!     `pub`
//!   | `pub` `(` ( `crate` | `self` | `super` | `in` SimplePath ) `)`
//! ```

use crate::error::{Code, Location, expected, expected_token, report_error};
use crate::program::class::ClassKind;
use crate::program::krate::crate_root;
use crate::program::namespace::{Visibility, enclosing_module};
use crate::program::traits::StdTrait;
use crate::standard::is_std;
use crate::syntax::derive;
use crate::syntax::item::{AttrItem, Attribute, Item, ItemKind};
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::Parser;
use crate::syntax::token::{Delimiter, Token, TokenKind};

/// `publickeytoken`に書いた、8バイトの16進数。空白は無視する
pub fn parse_public_key_token(token: &str) -> Option<[u8; 8]> {
    let digits = token
        .chars()
        .filter(|c| !c.is_ascii_whitespace())
        .map(|c| c.to_digit(16).map(|digit| digit as u8))
        .collect::<Option<Vec<_>>>()?;
    let bytes = digits.chunks(2).map(|pair| match pair {
        [high, low] => Some(high << 4 | low),
        _ => None,
    });
    bytes.collect::<Option<Vec<_>>>()?.try_into().ok()
}

impl<'a> Parser<'a> {
    pub(super) fn parse_item_with_attrs(&mut self) -> Option<Item<'a>> {
        let (attrs, is_test) = loop {
            while self.is_std_item_attr("builtin") {
                self.skip_item();
            }
            if self.is_std_item_attr("hidden") {
                self.parse_std_attr();
            }
            let mut attrs = vec![];
            while self.eat(TokenKind::Pound) {
                attrs.extend(self.parse_outer_attr());
            }
            let is_test = self.is_test(&attrs);
            if !is_test || self.tests.is_some() {
                break (attrs, is_test);
            }
            self.skip_item();
        };
        let vis_idx = self.idx;
        let mut vis = self.parse_visibility();
        if self.is_local() {
            vis = Visibility::within(&self.current_mod);
        }
        let begin = self.idx;
        let err_count = self.errors.borrow().err_count();
        if begin != vis_idx
            && matches!(
                self.token_kind(),
                TokenKind::Keyword(Keyword::Impl | Keyword::Extern)
            )
        {
            report_error(
                self.at(vis_idx..begin),
                Code::MisplacedItem,
                &format!("`pub` is not permitted on `{}`", self.token_kind()),
            );
        } else if begin != vis_idx && self.is_local() {
            let at = self.at(vis_idx..begin);
            report_error(
                at,
                Code::MisplacedItem,
                "`pub` cannot be used in a function",
            );
            at.help("the items in a function can be used only in the same block");
        }
        if self.is_local() && self.is_unsupported_item() {
            self.skip_unsupported_item();
            return None;
        }
        let kind = if self.eat_const() {
            if self.is_foreign {
                report_error(
                    self.prev(),
                    Code::InvalidExtern,
                    "a constant cannot be declared in an extern block",
                );
                self.prev().help("declare it outside");
            }
            ItemKind::Fn(Box::new(self.parse_item_const()))
        } else if self.is_type_alias(self.idx) {
            ItemKind::Alias(self.parse_item_type())
        } else if self.eat_keyword(Keyword::Struct) {
            ItemKind::Class(self.parse_item_class(ClassKind::Struct))
        } else if self.eat_keyword(Keyword::Class) {
            ItemKind::Class(self.parse_item_class(ClassKind::Class))
        } else if self.eat_keyword(Keyword::Enum) {
            self.parse_item_enum()
        } else if self.eat_keyword(Keyword::Trait) {
            ItemKind::Trait(self.parse_item_trait())
        } else if self.eat_keyword(Keyword::Impl) {
            self.parse_item_impl();
            ItemKind::Impl
        } else if self.eat_keyword(Keyword::Use) {
            self.parse_item_use(&vis);
            ItemKind::Use
        } else if self.eat_keyword(Keyword::Mod) {
            self.parse_item_mod()
        } else if self.eat_keyword(Keyword::Extern) {
            ItemKind::ForeignMod(self.parse_item_foreign_mod(&attrs))
        } else if self.eat_keyword(Keyword::Fn) {
            ItemKind::Fn(Box::new(self.parse_item_fn()))
        } else {
            if begin != vis_idx
                || !attrs.is_empty()
                || !self.is_eof() && !self.check(TokenKind::CloseDelim(Delimiter::Brace))
            {
                expected(self.here(), "an item");
                if matches!(self.token_kind(), TokenKind::Identifier(name) if name == "static") {
                    self.here().help("use `const` for a constant, or pass the value to the functions that need it");
                }
            }
            return None;
        };
        let is_valid = self.errors.borrow().err_count() == err_count;
        if is_test {
            self.push_test(&attrs, &kind);
        }
        for attr in &attrs {
            if let AttrItem::Derive(idx, traits) = &attr.item {
                self.derive_traits(&kind, *idx, traits, is_valid);
            }
        }
        if let Some((name, default)) = kind.default_variant()
            && !attrs.iter().any(|attr| attr.derives("Default"))
        {
            report_error(
                self.at(begin..begin + 2),
                Code::InvalidAttribute,
                &format!("`#[default]` of `{default}` is not used"),
            );
            self.at(begin..begin + 2)
                .help(&format!("add `#[derive(Default)]` to `{name}`"));
        }
        // 名前の前でファイルが終わる場合でも、名前の位置のトークンまで含める
        Some(Item {
            attrs,
            vis,
            kind,
            token: &self.tokens[begin..self.idx.max(begin + 2)],
        })
    }

    /// `#[derive(..)]`に書いたトレイトを、`item`に実装する。`idx`は、`derive`のトークンの位置。
    /// `is_valid`は、`item`にエラーがないか
    fn derive_traits(
        &mut self,
        item: &ItemKind<'a>,
        idx: usize,
        traits: &[(String, usize)],
        is_valid: bool,
    ) {
        let (name, has_default) = match item {
            ItemKind::Class(cl) if !self.is_foreign => (
                &cl.name,
                cl.variants.is_none() || item.default_variant().is_some(),
            ),
            ItemKind::Enum(ed) if !self.is_foreign => (&ed.name, ed.default.is_some()),
            _ => {
                report_error(
                    self.at(idx..=idx),
                    Code::CannotDerive,
                    "`derive` can be used only for the structs and the enums in the program",
                );
                return;
            }
        };
        let mut derived = vec![];
        for (of_trait, idx) in traits {
            let token = &self.tokens[*idx];
            let at = Location::new(&self.errors, std::slice::from_ref(token));
            match StdTrait::from_name(of_trait) {
                Some(StdTrait::Default) if !has_default => {
                    report_error(
                        at,
                        Code::InvalidAttribute,
                        &format!("no default value is specified for the enum `{name}`"),
                    );
                    at.help("write `#[default]` before one of its values");
                }
                Some(StdTrait::From) if !item.has_inner() => {
                    report_error(
                        at,
                        Code::CannotDerive,
                        &format!(
                            "`From` cannot be derived for `{name}`, because it is not an enum with a value that has exactly one field without a name"
                        ),
                    );
                    at.help(&format!(
                        "implement the trait: `impl From<..> for {name} {{ .. }}`"
                    ));
                }
                Some(of_trait) if of_trait.is_derivable() => derived.push((of_trait, token)),
                Some(of_trait) if of_trait.is_derivable_for_newtype() => {
                    if matches!(item, ItemKind::Class(cl) if cl.newtype.is_some()) {
                        derived.push((of_trait, token));
                        continue;
                    }
                    let (_, of_trait) = of_trait.location();
                    report_error(
                        at,
                        Code::CannotDerive,
                        &format!(
                            "`{of_trait}` can be derived only for a struct that has one field without a name, such as `struct Meters(f64);`"
                        ),
                    );
                    at.help(&format!(
                        "implement the trait: `impl std::ops::{of_trait} for {name} {{ .. }}`"
                    ));
                }
                of_std => {
                    report_error(
                        at,
                        Code::CannotDerive,
                        &format!("the trait `{of_trait}` cannot be derived"),
                    );
                    at.help(&match of_trait.as_str() {
                        "PartialEq" => "derive `Eq` instead: `f64` also implements it".to_string(),
                        "PartialOrd" => {
                            "derive `Ord` instead: `f64` also implements it".to_string()
                        }
                        _ if of_std.is_some_and(StdTrait::is_operator) => format!(
                            "implement the trait: `impl std::ops::{of_trait} for {name} {{ .. }}`"
                        ),
                        _ if of_std.is_some() => {
                            format!("implement the trait: `impl {of_trait} for {name} {{ .. }}`")
                        }
                        _ => {
                            "`Clone`, `Copy`, `Debug`, `Default`, `Eq`, `From`, `FromJson`, `Hash`, `Ord` and `ToJson` can be derived"
                                .to_string()
                        }
                    });
                }
            }
        }
        if is_valid && !derived.is_empty() {
            let source = self.source.derived[&idx].get_or_init(|| {
                derive::implement(item, &derived, is_std(&self.current_mod), &self.errors)
            });
            self.is_derived = true;
            self.parse_source(source);
            self.is_derived = false;
        }
    }

    /// 公開範囲。省略した場合は、解析中のモジュールの中だけで使える
    pub(super) fn parse_visibility(&mut self) -> Visibility {
        let begin = self.idx;
        let is_pub = self.eat_keyword(Keyword::Pub);
        let module = if is_pub && self.eat(TokenKind::OpenDelim(Delimiter::Parenthesis)) {
            let module = self.parse_restriction();
            self.expect(TokenKind::CloseDelim(Delimiter::Parenthesis));
            module
        } else if is_pub {
            Some(vec![])
        } else {
            None
        };
        if self.is_foreign {
            // .NETの型は、どこからでも使える
            if module.is_some_and(|module| !module.is_empty()) {
                report_error(
                    self.at(begin..self.idx),
                    Code::InvalidExtern,
                    "items in an extern block are always public",
                );
            }
            return Visibility::PUBLIC;
        }
        // 関数の中の型の値は、その型を書いたブロックの外でも使えるので、フィールドもモジュールの中で使えるようにする
        module.map_or_else(
            || Visibility::within(enclosing_module(&self.current_mod)),
            |module| Visibility::within(&module),
        )
    }

    /// `pub(..)`の`(`の後に書いた、名前を使えるモジュール。誤りがある場合は`None`
    fn parse_restriction(&mut self) -> Option<Vec<String>> {
        let has_in = self.eat_keyword(Keyword::In);
        let begin = self.idx;
        let segments = self.parse_path().segments;
        if segments.iter().any(String::is_empty) {
            return None;
        }
        let at = self.at(begin..self.idx);
        let path = segments.join("::");
        if !has_in && !matches!(path.as_str(), "crate" | "self" | "super") {
            report_error(
                at,
                Code::UnexpectedToken,
                &format!("expected `crate`, `self`, `super` or `in`, found `{path}`"),
            );
            return None;
        }
        let mut module = self.current_mod.clone();
        let root = crate_root(&module).len();
        for segment in segments {
            match segment.as_str() {
                "crate" => module.truncate(root),
                "self" => (),
                "super" if module.len() > root => _ = module.pop(),
                "super" => {
                    report_error(
                        at,
                        Code::UnresolvedPath,
                        "failed to resolve: there are too many leading `super` keywords",
                    );
                    return None;
                }
                _ => module.push(segment),
            }
        }
        if !self.current_mod.starts_with(&module) {
            report_error(
                at,
                Code::UnresolvedPath,
                "visibilities can only be restricted to ancestor modules",
            );
            return None;
        }
        Some(module)
    }

    /// `#[link(name = "..")]`か`#[derive(Copy, Eq)]`の、`#`より後ろ
    fn parse_outer_attr(&mut self) -> Option<Attribute> {
        let mut kvs = vec![];
        if !self.eat(TokenKind::OpenDelim(Delimiter::Bracket)) {
            expected_token(self.here(), TokenKind::OpenDelim(Delimiter::Bracket));
            while self.eat(TokenKind::Pound) {}
            return None;
        }
        let begin = self.idx;
        let ident = self.expect_ident();
        if ident == "test" {
            return Some(self.parse_test_attr());
        }
        // `#[lang(..)]`は、標準ライブラリだけで使う
        let is_lang = ident == "lang" && is_std(&self.current_mod);
        if !matches!(ident.as_str(), "derive" | "link") && !is_lang {
            if !ident.is_empty() {
                let message = format!("cannot find attribute `{ident}` in this scope");
                report_error(self.prev(), Code::InvalidAttribute, &message);
            }
            self.close_delimiter(Delimiter::Bracket);
            return None;
        }
        self.expect(TokenKind::OpenDelim(Delimiter::Parenthesis));
        if ident == "derive" {
            let mut traits = vec![];
            while !self.eat_close(Delimiter::Parenthesis) {
                let of_trait = self.expect_ident();
                if of_trait.is_empty() {
                    self.close_delimiter(Delimiter::Parenthesis);
                    break;
                }
                traits.push((of_trait, self.idx - 1));
                if !self.eat(TokenKind::Comma)
                    && !self.check(TokenKind::CloseDelim(Delimiter::Parenthesis))
                {
                    expected_token(self.here(), TokenKind::CloseDelim(Delimiter::Parenthesis));
                    self.close_delimiter(Delimiter::Parenthesis);
                    break;
                }
            }
            self.expect(TokenKind::CloseDelim(Delimiter::Bracket));
            return Some(Attribute {
                item: AttrItem::Derive(begin, traits),
            });
        }
        loop {
            let key = self.expect_ident();
            self.expect(TokenKind::Assign);
            kvs.push((key, self.expect_string_literal()));
            if !self.eat(TokenKind::Comma) {
                break;
            }
        }
        self.expect(TokenKind::CloseDelim(Delimiter::Parenthesis));
        self.expect(TokenKind::CloseDelim(Delimiter::Bracket));
        if !is_lang
            && !self.check(TokenKind::Pound)
            && !self.check(TokenKind::Keyword(Keyword::Extern))
        {
            report_error(
                self.at(begin..self.idx - 1),
                Code::InvalidAttribute,
                "`#[link(..)]` can be used only for an `extern` block",
            );
        }
        Some(Attribute {
            item: AttrItem::Delimited(ident, kvs),
        })
    }

    /// `#[default]`の、`#`より後ろ。`default`の場合は`true`を返す
    pub(super) fn parse_default_attr(&mut self) -> bool {
        self.expect(TokenKind::OpenDelim(Delimiter::Bracket));
        let begin = self.idx;
        let name = self.expect_ident();
        if !matches!(name.as_str(), "" | "default") {
            report_error(
                self.at(begin..=begin),
                Code::InvalidAttribute,
                &format!("the attribute `{name}` cannot be used for a value of an enum"),
            );
        }
        self.expect(TokenKind::CloseDelim(Delimiter::Bracket));
        name == "default"
    }

    /// `adelie doc`のために、標準ライブラリの項目に付ける属性か
    /// - `#[builtin]`: 中身がコンパイラにあるものの宣言。コンパイルする時は読み飛ばす
    /// - `#[hidden]`: 公開しているが、利用者が直接使うものではないので、ドキュメントに載せない
    fn is_std_item_attr(&self, name: &str) -> bool {
        self.is_std_attr()
            && matches!(
                &self.tokens[self.idx + 1..],
                [_, Token { kind: TokenKind::Identifier(ident), .. }, ..] if ident == name
            )
    }

    /// 括弧の外にある、次の`;`か`{ .. }`の後まで読み飛ばす
    fn skip_item(&mut self) {
        let mut depth = 0;
        while !self.is_eof() {
            let kind = self.token_kind();
            match kind {
                TokenKind::OpenDelim(_) => depth += 1,
                TokenKind::CloseDelim(_) => depth -= 1,
                _ => (),
            }
            self.bump();
            let is_last = matches!(
                kind,
                TokenKind::Semi | TokenKind::CloseDelim(Delimiter::Brace)
            );
            if depth <= 0 && is_last {
                return;
            }
        }
    }

    /// 標準ライブラリだけで使う、`#[inline]`などの始まりか
    pub(super) fn is_std_attr(&self) -> bool {
        is_std(&self.current_mod) && self.check(TokenKind::Pound)
    }

    /// `#[inline]`など。中の名前を返す
    pub(super) fn parse_std_attr(&mut self) -> String {
        self.bump();
        self.expect(TokenKind::OpenDelim(Delimiter::Bracket));
        let name = self.expect_ident();
        self.expect(TokenKind::CloseDelim(Delimiter::Bracket));
        name
    }
}
