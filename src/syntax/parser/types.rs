//! 型と、名前のパス

use crate::error::{Code, Location, Place, expected, expected_comma_or, report_error};
use crate::program::assoc::{AssocItem, AssocType, assoc_name};
use crate::program::class::{Impl, ImplKind};
use crate::program::names::{Context, Symbol};
use crate::program::resolve::named_type::NamedType;
use crate::program::resolve::suggest::NameUse;
use crate::program::types::{
    FnKind, MAX_FN_PARAMS, MAX_TUPLE_LEN, MUT_REF_USAGE, RRType, RefKind, Type,
};
use crate::standard::{SLICE, SLICE_MODULE, STD_MODULE, is_std};
use crate::syntax::ast::Path;
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::Parser;
use crate::syntax::token::{Delimiter, Token, TokenKind};
use std::slice;

impl<'a> Parser<'a> {
    /// 関数の中で書く型。推論できる部分は、`_`で省略できる
    pub(super) fn inferred_type(&mut self) -> Option<RRType> {
        self.allow_placeholder = true;
        let ty = self.any_type();
        self.allow_placeholder = false;
        ty
    }

    /// `fn() + Send`も書ける場所の型
    pub(super) fn any_type(&mut self) -> Option<RRType> {
        let begin = self.idx;
        let is_enclosed = self.check(TokenKind::OpenDelim(Delimiter::Parenthesis));
        let ty = self.type_no_bounds()?;
        if is_enclosed || !self.check(TokenKind::Plus) {
            return Some(ty);
        }
        let (kind, inner) = match ty.get_type() {
            Type::Ptr(kind, inner) => (Some(kind), inner),
            _ => (None, ty.clone()),
        };
        // 名前で指定した型は、まだトレイトの名前が分からない。中の型を先に解析しているので、最後のものになる
        let is_dyn = (self.named_types.last())
            .is_some_and(|found| found.dyn_kind.is_some() && found.ty.is_same(&inner));
        let sent = match inner.get_type() {
            Type::Fn(_, params, rettype) => RRType::new(Type::Fn(FnKind::Send, params, rettype)),
            _ if is_dyn => inner,
            _ => return Some(ty),
        };
        self.bump();
        let bound_idx = self.idx;
        let bound = self.parse_path(NameUse::Trait);
        let at = self.at(bound_idx..self.idx);
        let (name, example) = if is_dyn {
            ("`dyn` type", "dyn Trait")
        } else {
            ("function type", "fn(..)")
        };
        if !matches!(&bound.segments[..], [name] if name == "Send") {
            report_error(
                at,
                Code::InvalidBound,
                &format!("only `Send` can be added to a {name}"),
            );
            if is_dyn {
                at.help("define a trait that has both as supertraits: `trait Both: A + B {}`");
            }
        } else if let Some(kind) = kind {
            let at = self.at(begin..self.idx);
            report_error(
                at,
                Code::InvalidBound,
                "`+ Send` cannot be written after a reference",
            );
            at.help(&format!(
                "enclose the {name} in parentheses: `{kind}({example} + Send)`"
            ));
        }
        if is_dyn && let Some(found) = self.named_types.last_mut() {
            found.dyn_kind = Some(FnKind::Send);
        }
        Some(sent)
    }

    /// `()`があれば読み進める
    pub(super) fn eat_unit(&mut self) -> bool {
        let is_unit = matches!(
            &self.tokens[self.idx..],
            [
                Token {
                    kind: TokenKind::OpenDelim(Delimiter::Parenthesis),
                    ..
                },
                Token {
                    kind: TokenKind::CloseDelim(Delimiter::Parenthesis),
                    ..
                },
                ..
            ]
        );
        if is_unit {
            self.idx += 2;
        }
        is_unit
    }

    pub(super) fn type_no_bounds(&mut self) -> Option<RRType> {
        self.nested(Self::parse_type)
    }

    /// `&`の後ろの`mut`
    pub(super) fn parse_ref_kind(&mut self) -> RefKind {
        if self.eat_keyword(Keyword::Mut) {
            RefKind::Mut
        } else {
            RefKind::Shared
        }
    }

    /// `&`の後ろ
    fn reference_type(&mut self) -> Option<RRType> {
        let kind = self.parse_ref_kind();
        if self.eat(TokenKind::OpenDelim(Delimiter::Bracket)) {
            return self.nested(|this| this.parse_array_type(Some(kind)));
        }
        Some(RRType::new(Type::Ptr(kind, self.type_no_bounds()?)))
    }

    fn parse_type(&mut self) -> Option<RRType> {
        if self.eat(TokenKind::And) {
            self.reference_type()
        } else if self.eat(TokenKind::AndAnd) {
            let inner = self.reference_type()?;
            Some(RRType::new(Type::Ptr(RefKind::Shared, inner)))
        } else if let TokenKind::Type(ty) = self.token_kind() {
            self.bump();
            Some(RRType::new((*ty).into()))
        } else if self.eat_unit() {
            Some(RRType::new(Type::Unit))
        } else if self.eat(TokenKind::OpenDelim(Delimiter::Parenthesis)) {
            self.parse_tuple_type()
        } else if self.eat(TokenKind::OpenDelim(Delimiter::Bracket)) {
            self.parse_array_type(None)
        } else if self.eat_keyword(Keyword::SelfUpper) {
            let self_ty = self.self_type()?.self_ty.clone();
            self.note_self_type(self.idx - 1);
            Some(if self.eat(TokenKind::PathSep) {
                self.self_assoc_type()
            } else {
                self_ty
            })
        } else if self.eat_keyword(Keyword::Fn) {
            self.parse_fn_type()
        } else if self.eat_keyword(Keyword::Dyn) {
            self.parse_dyn_type()
        } else if self.eat(TokenKind::Underscore) {
            if !self.allow_placeholder {
                report_error(
                    self.prev(),
                    Code::MisplacedItem,
                    "the placeholder `_` is not allowed in the types of items",
                );
            }
            Some(RRType::new(Type::Unknown))
        } else if self.is_path_start() {
            let begin = self.idx;
            let path = self.parse_path(NameUse::Type);
            if let [name] = &path.segments[..]
                && let Some(param) = self
                    .type_params
                    .iter()
                    .find(|param| param.name == *name)
                    .cloned()
            {
                if !self.parse_type_arguments()?.is_empty() {
                    self.report_generic_args(name, begin);
                }
                return Some(RRType::new(Type::Param(param)));
            }
            if let [param, name, rest @ ..] = &path.segments[..]
                && self.type_params.iter().any(|other| other.name == *param)
            {
                if !rest.is_empty() {
                    report_error(
                        self.at(begin..self.idx),
                        Code::NotSupportedYet,
                        &format!("the associated types of `{param}::{name}` are not supported yet"),
                    );
                    self.at(begin..self.idx).help(&format!(
                        "use another generic parameter, such as `T` of `{param}: Trait<{name} = T>`"
                    ));
                }
                let ty = self.assoc_type(param, name, begin);
                if !self.parse_type_arguments()?.is_empty() {
                    self.report_generic_args(&format!("{param}::{name}"), begin);
                }
                return Some(ty);
            }
            let args = self.parse_type_arguments()?;
            Some(self.named_type(path, args, false, &self.tokens[begin..self.idx]))
        } else {
            expected(self.here(), "a type");
            None
        }
    }

    /// 次の型が、`(T, U)`や`[T; 3]`のように、名前のない型か
    pub(super) fn is_builtin_type(&self) -> bool {
        matches!(
            self.token_kind(),
            TokenKind::OpenDelim(Delimiter::Parenthesis | Delimiter::Bracket)
                | TokenKind::And
                | TokenKind::AndAnd
                | TokenKind::Keyword(Keyword::Fn)
        )
    }

    /// `(T, U)`の、`(`より後ろ。`(T)`は、`T`と同じ型になる
    fn parse_tuple_type(&mut self) -> Option<RRType> {
        let begin = self.idx - 1;
        let mut types = vec![];
        let mut has_comma = false;
        while !self.eat_close(Delimiter::Parenthesis) {
            let type_idx = self.idx;
            let ty = self.any_type()?;
            let type_end = self.idx;
            has_comma = self.eat(TokenKind::Comma);
            if ty.get_type().is_mut_ref() && (has_comma || !types.is_empty()) {
                let at = self.at(type_idx..type_end);
                report_error(
                    at,
                    Code::InvalidMutReference,
                    "cannot store a `&mut` reference in a tuple",
                );
                at.help(MUT_REF_USAGE);
            }
            types.push(ty);
            if !has_comma && !self.check(TokenKind::CloseDelim(Delimiter::Parenthesis)) {
                expected_comma_or(self.here(), TokenKind::CloseDelim(Delimiter::Parenthesis));
                self.close_delimiter(Delimiter::Parenthesis);
                break;
            }
        }
        if types.len() == 1 && !has_comma {
            return types.pop();
        }
        self.check_tuple_len(begin, types.len());
        Some(RRType::new(Type::Tuple(types)))
    }

    /// `begin`から始まるタプルの、値の数を調べる
    pub(super) fn check_tuple_len(&self, begin: usize, len: usize) {
        if len > MAX_TUPLE_LEN {
            let at = self.at(begin..self.idx);
            report_error(
                at,
                Code::LimitExceeded,
                &format!("a tuple can have at most {MAX_TUPLE_LEN} values, but this has {len}"),
            );
            at.help("define a struct, so that each value has a name");
        }
    }

    /// `[T; 3]`か`[T]`の、`[`より後ろ。`&`の後ろの場合は、`reference`は参照の種類
    fn parse_array_type(&mut self, reference: Option<RefKind>) -> Option<RRType> {
        let begin = self.idx - 1;
        let ty = self.any_type()?;
        if self.eat(TokenKind::CloseDelim(Delimiter::Bracket)) {
            return Some(self.slice_type(reference, ty, begin));
        }
        self.expect(TokenKind::Semi);
        let is_any = is_std(&self.current_mod) && self.check(TokenKind::Underscore);
        let len = if is_any {
            self.bump();
            self.expect(TokenKind::CloseDelim(Delimiter::Bracket));
            None
        } else {
            Some(self.parse_array_len())
        };
        let ty = RRType::new(Type::Array(ty, len));
        Some(match reference {
            Some(kind) => RRType::new(Type::Ptr(kind, ty)),
            None => ty,
        })
    }

    /// `&[T]`。`ty`は`T`で、`begin`は`[`の位置
    fn slice_type(&mut self, reference: Option<RefKind>, ty: RRType, begin: usize) -> RRType {
        let at = self.at(begin..self.idx);
        match reference {
            Some(RefKind::Shared) if ty.get_type().is_mut_ref() => {
                report_error(
                    at,
                    Code::InvalidMutReference,
                    "cannot store a `&mut` reference in a slice",
                );
                at.help(MUT_REF_USAGE);
            }
            Some(RefKind::Shared) => {
                let path = if is_std(&self.current_mod) {
                    // 標準ライブラリの型は、書いたモジュールごとに読み込む
                    let segments = ["crate", SLICE_MODULE, SLICE];
                    self.path(segments.map(str::to_string).to_vec())
                } else {
                    // `std`という名前のモジュールを宣言していても、標準ライブラリの型を探す
                    Path {
                        scope: vec![STD_MODULE.to_string(), SLICE_MODULE.to_string()],
                        ..self.path(vec![SLICE.to_string()])
                    }
                };
                return self.named_type(path, vec![ty], false, &self.tokens[begin..self.idx]);
            }
            Some(RefKind::Mut) => {
                report_error(
                    at,
                    Code::InvalidSlice,
                    "a slice cannot be changed, so there is no `&mut [T]`",
                );
                at.help("use `&mut Vec<T>` to change the elements");
            }
            None => {
                report_error(
                    at,
                    Code::InvalidSlice,
                    "a slice can be used only as a reference",
                );
                at.help("write `&[T]` to refer to elements, `[T; 3]` for an array, or `Vec<T>`");
            }
        }
        let ty = RRType::new(Type::Vec(ty));
        reference.map_or(ty.clone(), |kind| RRType::new(Type::Ptr(kind, ty)))
    }

    /// 型引数を持たない型に、型引数を書いたことを報告する。`begin`は、型の位置
    fn report_generic_args(&self, name: &str, begin: usize) {
        report_error(
            self.at(begin..self.idx),
            Code::WrongGenericArgCount,
            &format!("`{name}` takes no generic arguments"),
        );
    }

    /// 型引数`param`の、`name`という名前の関連型。`begin`は、`param`の位置
    pub(super) fn assoc_type(&mut self, param: &str, name: &str, begin: usize) -> RRType {
        let assoc_type = AssocType::new(param, name, &self.tokens[begin..self.idx]);
        let ty = assoc_type.ty.clone();
        self.assoc_types.push(assoc_type);
        ty
    }

    /// `Self::Item`の、`::`より後ろ
    pub(super) fn self_assoc_type(&mut self) -> RRType {
        let begin = self.idx - 2;
        let name = self.expect_ident();
        let token = &self.tokens[begin..self.idx];
        self.note_context(self.idx - 1, |this| {
            let assoc = this.current_impl.iter().flat_map(|im| &im.assoc);
            let assoc = assoc.filter(|item| !item.is_implied).filter_map(|item| {
                let place = Place::of(slice::from_ref(item.token.last()?))?;
                Some((item.name.clone(), Symbol::AssocItem(place)))
            });
            Context::AssocType(assoc.collect())
        });
        let im = self.current_impl.as_mut().unwrap();
        // 継承元のトレイトの型引数などは、関連型より前に書く
        let is_in_body = im.kind != ImplKind::TraitDef || !im.bounds.is_empty();
        if im.kind == ImplKind::TraitDef && is_in_body && !name.is_empty() {
            // 関数の条件から決まることと、継承元のトレイトに宣言していることもある
            return self.assoc_type("Self", &name, begin);
        }
        if let Some(item) = im.assoc.iter().find(|item| item.name == name) {
            let ty = item.ty.clone();
            if let [.., declared] = item.token
                && let Some(place) = Place::of(slice::from_ref(declared))
            {
                self.note(self.idx - 1, || Symbol::AssocItem(place));
            }
            return ty;
        }
        let invalid = RRType::new(Type::RRIdent(format!("Self::{name}")));
        if im.kind == ImplKind::Trait && !name.is_empty() {
            // 継承元のトレイトの`impl`に書いた型は、後で調べる
            im.assoc.push(AssocItem {
                name,
                ty: invalid.clone(),
                token,
                is_implied: true,
            });
            if let Some(place) = Place::of(&token[token.len() - 1..]) {
                self.note(self.idx - 1, || Symbol::AssocItem(place));
            }
        } else if im.kind == ImplKind::TraitDef && !name.is_empty() {
            let at = Location::new(&self.errors, token);
            report_error(
                at,
                Code::MisplacedItem,
                &format!("cannot use the associated type `{name}` before the body of the trait"),
            );
        } else if !name.is_empty() {
            report_error(
                Location::new(&self.errors, token),
                Code::MisplacedItem,
                &format!("`Self::{name}` can be used only in a trait and its implementations"),
            );
        }
        invalid
    }

    /// 式の中の`I::Item::f`の、`::Item`。関連型に属する関数を使う場合だけ、読み進める
    pub(super) fn eat_assoc_segment(&mut self) -> bool {
        let is_assoc = matches!(
            &self.tokens[self.idx..],
            [
                Token {
                    kind: TokenKind::PathSep,
                    ..
                },
                Token {
                    kind: TokenKind::Identifier(_),
                    ..
                },
                Token {
                    kind: TokenKind::PathSep,
                    ..
                },
                Token {
                    kind: TokenKind::Identifier(_),
                    ..
                },
                ..
            ]
        );
        if is_assoc {
            self.bump();
        }
        is_assoc
    }

    /// 型の宣言には条件を書けないので、`I::Item`を使えない
    pub(super) fn reject_assoc_types(&mut self, kind: &str) {
        for AssocType {
            ty,
            param,
            name,
            token,
        } in std::mem::take(&mut self.assoc_types)
        {
            let at = Location::new(&self.errors, token);
            report_error(
                at,
                Code::NameNotFound,
                &format!("cannot find the associated type `{name}` of `{param}`"),
            );
            at.help(&format!(
                "bounds are not allowed for {kind}, so add another generic parameter for the type"
            ));
            ty.set_type(Type::RRIdent(assoc_name(&param, &name)));
        }
    }

    /// `fn(i32, name: string) -> bool`の、`fn`より後ろ
    fn parse_fn_type(&mut self) -> Option<RRType> {
        let begin = self.idx - 1;
        let mut params = vec![];
        self.expect(TokenKind::OpenDelim(Delimiter::Parenthesis));
        while !self.eat_close(Delimiter::Parenthesis) {
            // 仮引数の名前は、読む人への説明になるだけで、意味はない
            if let [
                Token {
                    kind: TokenKind::Identifier(_),
                    ..
                },
                Token {
                    kind: TokenKind::Colon,
                    ..
                },
                ..,
            ] = &self.tokens[self.idx..]
            {
                self.idx += 2;
            }
            let param_idx = self.idx;
            let param = self.any_type()?;
            if let Type::Ptr(RefKind::Mut, ty) = param.get_type()
                && ty.get_type().is_mut_ref()
            {
                report_error(
                    self.at(param_idx..self.idx),
                    Code::NotSupportedYet,
                    "function values with `&mut &mut` are not supported yet",
                );
            }
            params.push(param);
            if !self.eat(TokenKind::Comma)
                && !self.check(TokenKind::CloseDelim(Delimiter::Parenthesis))
            {
                expected_comma_or(self.here(), TokenKind::CloseDelim(Delimiter::Parenthesis));
                self.close_delimiter(Delimiter::Parenthesis);
                break;
            }
        }
        self.check_fn_params(begin, params.len());
        let rettype = if self.eat(TokenKind::RArrow) {
            self.parse_return_type(Self::type_no_bounds)?
        } else {
            RRType::new(Type::Unit)
        };
        Some(RRType::new(Type::Fn(FnKind::Local, params, rettype)))
    }

    /// `begin`から始まる`fn`型やクロージャの、仮引数の数を調べる
    pub(super) fn check_fn_params(&self, begin: usize, count: usize) {
        if count > MAX_FN_PARAMS {
            report_error(
                self.at(begin..self.idx),
                Code::LimitExceeded,
                &format!(
                    "a function value can take at most {MAX_FN_PARAMS} parameters, but this takes {count}"
                ),
            );
        }
    }

    /// 戻り値の型の、`->`より後ろ。`!`以外の型は、`parse`で読む
    pub(super) fn parse_return_type(
        &mut self,
        parse: fn(&mut Self) -> Option<RRType>,
    ) -> Option<RRType> {
        if self.eat(TokenKind::Not) {
            Some(RRType::new(Type::Never))
        } else {
            parse(self)
        }
    }

    /// `Self`が表す型の`impl`。`Self`は既に読んでいる
    pub(super) fn self_type(&self) -> Option<&Impl<'a>> {
        if self.current_impl.is_none() {
            report_error(
                self.prev(),
                Code::MisplacedItem,
                "`Self` is only available in impls",
            );
            self.prev().help("write the name of the type instead");
        }
        self.current_impl.as_ref()
    }

    /// 型のパス
    pub(super) fn parse_path(&mut self, usage: NameUse) -> Path {
        let first = self.expect_segment(&[]);
        self.parse_path_rest(self.path(vec![first]), usage)
    }

    /// 解析中のモジュールに書いたパス
    pub(super) fn path(&self, segments: Vec<String>) -> Path {
        Path {
            scope: self.current_mod.clone(),
            is_outer: self.outer_names.contains(&segments[0]),
            segments,
            base: None,
            generics: vec![],
        }
    }

    pub(super) fn is_path_start(&self) -> bool {
        matches!(
            self.token_kind(),
            TokenKind::Identifier(_)
                | TokenKind::Keyword(Keyword::Crate | Keyword::SelfLower | Keyword::Super)
        )
    }

    /// パスの続き。`path`は、既に読んだ部分。式の中では、`::`の後ろに型引数を書ける
    pub(super) fn parse_path_rest(&mut self, mut path: Path, usage: NameUse) -> Path {
        let is_expr = !usage.is_type();
        // `Self`の場合は、1つのトークンが、複数の名前のあるパスを表すこともある
        let (known, mut written) = (path.segments.len(), vec![self.idx.saturating_sub(1)]);
        // `Self`は、型引数も表す
        if is_expr
            && path.generics_from_end(0).is_some()
            && self.check(TokenKind::PathSep)
            && self.tokens[self.idx + 1].kind == TokenKind::Lt
        {
            let begin = self.idx - 1;
            self.bump();
            self.parse_inferred_type_arguments();
            self.report_generic_args("Self", begin);
        }
        while self.eat(TokenKind::PathSep) {
            if is_expr && self.check(TokenKind::Lt) && path.generics_from_end(0).is_none() {
                let begin = self.idx - 2;
                let args = self.parse_inferred_type_arguments();
                // `i32`のような型と、関数の型引数
                if let [name] = &path.segments[..]
                    && (path.base.is_some()
                        || self.type_params.iter().any(|param| param.name == *name))
                {
                    self.report_generic_args(name, begin);
                }
                path.generics.push((path.segments.len() - 1, args));
                continue;
            }
            if self.eat_keyword(Keyword::Ctor) {
                report_error(
                    self.prev(),
                    Code::InvalidExtern,
                    "a constructor cannot be called by the name `.ctor`",
                );
                let name = path.segments.join("::");
                self.prev()
                    .help(&format!("call the type to create its value: `{name}(..)`"));
                continue;
            }
            let segment = self.expect_segment(&path.segments);
            path.segments.push(segment);
            written.push(self.idx - 1);
        }
        if written.len() + known == path.segments.len() + 1 {
            self.note_path(&path, &written, usage);
        }
        path
    }

    /// パスの次の名前。`segments`は、その前にある名前
    pub(super) fn expect_segment(&mut self, segments: &[String]) -> String {
        let is_allowed = match self.token_kind() {
            TokenKind::Keyword(Keyword::Crate | Keyword::SelfLower) => segments.is_empty(),
            // `self::super::super::a`のように、先頭にだけ書ける
            TokenKind::Keyword(Keyword::Super) => segments
                .iter()
                .all(|segment| matches!(segment.as_str(), "self" | "super")),
            _ => false,
        };
        if is_allowed {
            self.bump();
            return self.tokens[self.idx - 1].kind.to_string();
        }
        self.expect_ident()
    }

    /// エラーを報告した後で、型引数の終わりまで読み飛ばす
    pub(super) fn skip_to_gt(&mut self) {
        while !matches!(self.token_kind(), TokenKind::OpenDelim(_))
            && !self.is_eof()
            && !self.eat(TokenKind::Gt)
        {
            self.bump();
        }
    }

    /// `Box<T>`の`<T>`。ない場合は空になる
    pub(super) fn parse_type_arguments(&mut self) -> Option<Vec<RRType>> {
        let mut args = vec![];
        if !self.eat(TokenKind::Lt) {
            return Some(args);
        }
        loop {
            args.push(self.any_type()?);
            if !self.eat(TokenKind::Comma) || self.check(TokenKind::Gt) {
                break;
            }
        }
        self.expect(TokenKind::Gt);
        Some(args)
    }

    /// 式の中に書いた型引数。推論できる部分は、`_`で省略できる
    pub(super) fn parse_inferred_type_arguments(&mut self) -> Vec<RRType> {
        self.allow_placeholder = true;
        let args = self.parse_type_arguments();
        self.allow_placeholder = false;
        args.unwrap_or_default()
    }

    /// `enum`、`struct`、`class`のいずれかの型。名前を示す仮の型を返して、`Program::resolve_type`で置き換える。
    /// `is_inferred`は、型引数を全て省略できるか
    pub(super) fn named_type(
        &mut self,
        path: Path,
        args: Vec<RRType>,
        is_inferred: bool,
        token: &'a [Token],
    ) -> RRType {
        let ty = RRType::new(Type::RRIdent(path.name().to_string()));
        self.named_types.push(NamedType {
            ty: ty.clone(),
            implementor: None,
            path,
            args,
            assoc: vec![],
            is_inferred,
            dyn_kind: None,
            token,
        });
        ty
    }
}
