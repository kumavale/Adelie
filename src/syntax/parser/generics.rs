//! 型引数の宣言
//!
//! ```text
//! GenericParams :
//!     `<` ( GenericParam ( `,` GenericParam ) * `,` ? ) ? `>`
//! GenericParam :
//!     IDENTIFIER ( `:` Bounds ) ?
//! Bounds :
//!     TraitBound ( `+` TraitBound ) *
//! TraitBound :
//!     SimplePath ( `<` ( Type `,` ) * ( IDENTIFIER `=` Type `,` ) * `>` ) ?
//! WhereClause :
//!     `where` ( Type `:` Bounds ( `,` Type `:` Bounds ) * `,` ? ) ?
//! ```

use crate::error::{Code, Location, expected_token, report_error};
use crate::program::assoc::AssocItem;
use crate::program::resolve::named_type::NamedType;
use crate::program::traits::Bound;
use crate::program::types::{FnKind, RRType, Type, TypeParam};
use crate::syntax::ast::Path;
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::Parser;
use crate::syntax::token::{Delimiter, TokenKind};

impl<'a> Parser<'a> {
    /// `fn f<T: Show>`や`struct S<T>`の`<..>`と、その条件。宣言の解析を終えるまで、型引数を使えるようにする。
    /// `params`は、既に宣言した型引数
    pub(super) fn parse_generic_params(
        &mut self,
        is_method: bool,
        mut params: Vec<TypeParam>,
    ) -> (Vec<TypeParam>, Vec<Bound>) {
        let begin = self.idx;
        let mut bounds = vec![];
        if !self.eat(TokenKind::Lt) {
            return (params, bounds);
        }
        // `<I: Iterator<Item = T>, T>`のように、条件には、後ろで宣言する型引数も書ける
        let outer = self.type_params.clone();
        let names = self.generic_param_names(begin).into_iter().enumerate();
        self.type_params.extend(names.map(|(i, name)| TypeParam {
            name,
            index: params.len() + i,
            is_method,
        }));
        while !self.eat(TokenKind::Gt) {
            let name = self.expect_ident();
            if name.is_empty() {
                self.skip_to_gt();
                break;
            }
            if outer.iter().chain(&params).any(|param| param.name == name) {
                report_error(
                    self.prev(),
                    Code::DuplicateName,
                    &format!("the name `{name}` is already used for a generic parameter"),
                );
            }
            let param = TypeParam {
                name,
                index: params.len(),
                is_method,
            };
            params.push(param.clone());
            if self.eat(TokenKind::Colon) {
                bounds.extend(
                    self.parse_bounds(&RRType::new(Type::Param(param.clone())), &param.name),
                );
            }
            if !self.eat(TokenKind::Comma) && !self.check(TokenKind::Gt) {
                expected_token(self.here(), TokenKind::Gt);
                self.skip_to_gt();
                break;
            }
        }
        if self.is_foreign {
            report_error(
                self.at(begin..self.idx),
                Code::InvalidExtern,
                "generic parameters are not allowed in `extern` blocks",
            );
            self.prev()
                .help("the types in a `.dll` can be used without declaring them");
        }
        (params, bounds)
    }

    /// `begin`から始まる`<T: Show, U>`で宣言する、型引数の名前
    fn generic_param_names(&self, begin: usize) -> Vec<String> {
        let mut depth = 0;
        let mut names = vec![];
        for tokens in self.tokens[begin..].windows(2) {
            match tokens[0].kind {
                TokenKind::Lt | TokenKind::OpenDelim(_) => depth += 1,
                TokenKind::Gt | TokenKind::CloseDelim(_) => depth -= 1,
                _ => (),
            }
            if depth == 0 {
                break;
            }
            if depth == 1
                && matches!(tokens[0].kind, TokenKind::Lt | TokenKind::Comma)
                && let TokenKind::Identifier(name) = &tokens[1].kind
            {
                names.push(name.clone());
            }
        }
        names
    }

    /// `T: A + B`の、`:`より後ろ。`name`は、条件を満たさなければならない型`ty`の書き方
    fn parse_bounds(&mut self, ty: &RRType, name: &str) -> Vec<Bound> {
        let mut bounds: Vec<Bound> = vec![];
        loop {
            let begin = self.idx;
            let Some((of_trait, assoc)) = self.parse_trait_name(ty, true) else {
                break;
            };
            let path = self.tokens[begin..self.idx]
                .iter()
                .map(|token| token.kind.to_string())
                .collect::<String>();
            // 識別子には使えない文字を含むので、型引数の名前とは重ならない
            let witness = TypeParam {
                name: format!("{name}: {path}"),
                index: 0,
                is_method: true,
            };
            bounds.push(Bound {
                ty: ty.clone(),
                of_trait,
                assoc,
                witness,
            });
            if !self.eat(TokenKind::Plus) {
                break;
            }
        }
        bounds
    }

    /// 条件や`impl`に書いた、`implementor`型が実装するトレイト。条件の場合は、`Iterator<Item = i32>`のように関連型を指定できる
    pub(super) fn parse_trait_name(
        &mut self,
        implementor: &RRType,
        is_bound: bool,
    ) -> Option<(RRType, Vec<(String, RRType)>)> {
        let begin = self.idx;
        let path = self.parse_trait_path()?;
        let token = &self.tokens[begin..self.idx];
        let (args, assoc) = self.parse_trait_arguments();
        if let Some(item) = assoc.first().filter(|_| !is_bound) {
            let at = Location::new(&self.errors, item.token);
            report_error(
                at,
                Code::MisplacedItem,
                "the associated types can be written only in a bound",
            );
            at.help(&format!(
                "write it in the `impl`, such as `type {} = i32;`",
                item.name
            ));
        }
        let ty = RRType::new(Type::RRIdent(path.name().to_string()));
        let types = assoc
            .iter()
            .map(|item| (item.name.clone(), item.ty.clone()))
            .collect();
        self.named_types.push(NamedType {
            ty: ty.clone(),
            implementor: Some(implementor.clone()),
            path,
            args,
            assoc,
            is_inferred: false,
            dyn_kind: None,
            token,
        });
        Some((ty, types))
    }

    /// トレイトの名前。ない場合は、エラーを報告する
    fn parse_trait_path(&mut self) -> Option<Path> {
        if self.is_path_start() {
            return Some(self.parse_path());
        }
        report_error(
            self.here(),
            Code::WrongKindOfName,
            &format!("expected a trait, found `{}`", self.token_kind()),
        );
        if matches!(self.token_kind(), TokenKind::Type(_)) {
            self.bump();
        }
        None
    }

    /// `dyn Iterator<Item = i32>`の、`dyn`より後ろ。`+ Send`は、`any_type`で解析する
    pub(super) fn parse_dyn_type(&mut self) -> Option<RRType> {
        let begin = self.idx - 1;
        let path = self.parse_trait_path()?;
        let (args, assoc) = self.parse_trait_arguments();
        let ty = RRType::new(Type::RRIdent(path.name().to_string()));
        self.named_types.push(NamedType {
            ty: ty.clone(),
            implementor: None,
            path,
            args,
            assoc,
            is_inferred: false,
            dyn_kind: Some(FnKind::Local),
            token: &self.tokens[begin..self.idx],
        });
        Some(ty)
    }

    /// `Convert<string>`の型引数と、`Iterator<Item = i32>`の関連型。ない場合は空になる
    fn parse_trait_arguments(&mut self) -> (Vec<RRType>, Vec<AssocItem<'a>>) {
        let (mut args, mut assoc) = (vec![], vec![]);
        if !self.eat(TokenKind::Lt) {
            return (args, assoc);
        }
        loop {
            let begin = self.idx;
            let is_assoc = matches!(self.token_kind(), TokenKind::Identifier(_))
                && self
                    .tokens
                    .get(begin + 1)
                    .is_some_and(|token| token.kind == TokenKind::Assign);
            let name = is_assoc.then(|| self.expect_ident());
            if is_assoc {
                self.expect(TokenKind::Assign);
            }
            let Some(ty) = self.any_type() else {
                break;
            };
            let token = &self.tokens[begin..self.idx];
            if let Some(name) = name {
                assoc.push(AssocItem {
                    name,
                    ty,
                    token,
                    is_implied: false,
                });
            } else if assoc.is_empty() {
                args.push(ty);
            } else {
                report_error(
                    Location::new(&self.errors, token),
                    Code::UnexpectedToken,
                    "write the generic arguments before the associated types",
                );
            }
            if !self.eat(TokenKind::Comma) || self.check(TokenKind::Gt) {
                break;
            }
        }
        self.expect(TokenKind::Gt);
        (args, assoc)
    }

    /// `where T: Show, U: A + B`。ない場合は空になる
    pub(super) fn parse_where_clause(&mut self) -> Vec<Bound> {
        let mut bounds = vec![];
        if !self.eat_keyword(Keyword::Where) {
            return bounds;
        }
        if self.is_foreign {
            report_error(
                self.prev(),
                Code::InvalidExtern,
                "`where` is not allowed in `extern` blocks",
            );
        }
        while !matches!(
            self.token_kind(),
            TokenKind::OpenDelim(Delimiter::Brace) | TokenKind::Semi | TokenKind::Eof
        ) {
            let begin = self.idx;
            let ty = self.any_type();
            let name = self.tokens[begin..self.idx]
                .iter()
                .map(|token| token.kind.to_string())
                .collect::<String>();
            if let Some(ty) = &ty
                && matches!(ty.get_type(), Type::Ptr(..))
            {
                let at = self.at(begin..self.idx);
                report_error(
                    at,
                    Code::InvalidBound,
                    "a bound cannot be written for a reference",
                );
                at.help("write it for the type without `&`");
            }
            if let Some(ty) = ty
                && self.eat(TokenKind::Colon)
            {
                bounds.extend(self.parse_bounds(&ty, &name));
                if self.eat(TokenKind::Comma)
                    || matches!(
                        self.token_kind(),
                        TokenKind::OpenDelim(Delimiter::Brace) | TokenKind::Semi
                    )
                {
                    continue;
                }
                expected_token(self.here(), TokenKind::OpenDelim(Delimiter::Brace));
            } else if self.idx > begin {
                expected_token(self.here(), TokenKind::Colon);
            }
            while !matches!(
                self.token_kind(),
                TokenKind::OpenDelim(Delimiter::Brace) | TokenKind::Semi | TokenKind::Eof
            ) {
                self.bump();
            }
        }
        bounds
    }

    /// 条件の実装を受け取る型引数を、`begin`から始まる番号で、解析中の場所で使えるようにする
    pub(super) fn declare_bounds(
        &mut self,
        bounds: Vec<Bound>,
        begin: usize,
        is_method: bool,
    ) -> Vec<Bound> {
        let mut declared: Vec<Bound> = vec![];
        for Bound {
            ty,
            of_trait,
            assoc,
            witness,
        } in bounds
        {
            // 同じ条件を2回書いてもよい
            if !self
                .type_params
                .iter()
                .any(|param| param.name == witness.name)
            {
                let witness = TypeParam {
                    index: begin + declared.len(),
                    is_method,
                    ..witness
                };
                self.type_params.push(witness.clone());
                declared.push(Bound {
                    ty,
                    of_trait,
                    assoc,
                    witness,
                });
            }
        }
        declared
    }

    /// 構造体か`enum`、型の別名の型引数。`kind`は、エラーに表示する、型の種類
    pub(super) fn parse_type_generics(&mut self, name: &str, kind: &str) -> Vec<TypeParam> {
        let begin = self.idx;
        let (generics, bounds) = self.parse_generic_params(false, vec![]);
        if !bounds.is_empty() || self.check(TokenKind::Keyword(Keyword::Where)) {
            self.parse_where_clause();
            report_error(
                self.at(begin..self.idx),
                Code::InvalidBound,
                &format!("bounds are not allowed for {kind}"),
            );
            self.prev().help(&if kind == "a type alias" {
                "write them on the functions that use the type".to_string()
            } else {
                format!("write them on `impl`, such as `impl<T: Show> {name}<T>`")
            });
        }
        generics
    }
}
