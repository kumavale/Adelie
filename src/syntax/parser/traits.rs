//! トレイトの宣言と、`impl`

use crate::error::{Code, Location, Place, duplicate_name, expected_token, report_error};
use crate::program::assoc::{AssocItem, assoc_name, is_assoc_name};
use crate::program::class::{Impl, ImplKind};
use crate::program::names::{Context, Symbol};
use crate::program::namespace::Visibility;
use crate::program::object::FindSymbol;
use crate::program::resolve::named_type::NamedType;
use crate::program::resolve::suggest::NameUse;
use crate::program::traits::{Bound, TraitDef, TraitImpl, TraitParam};
use crate::program::types::{RRType, Type, TypeParam};
use crate::standard::is_std;
use crate::syntax::ast::Path;
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::Parser;
use crate::syntax::repair::is_item_start;
use crate::syntax::token::{Delimiter, Token, TokenKind};
use std::collections::HashSet;
use std::rc::Rc;

/// `impl<T, U> A<U, T>`のように、`impl`の対象の型の型引数`args`が、全ての型に当てはまるか
fn is_for_all(args: &[RRType]) -> bool {
    let mut names = HashSet::new();
    args.iter().all(|arg| match arg.get_type() {
        Type::Param(param) => !is_assoc_name(&param.name) && names.insert(param.name),
        _ => false,
    })
}

impl<'a> Parser<'a> {
    /// トレイトの宣言
    pub(super) fn parse_item_trait(&mut self) -> TraitDef<'a> {
        let name_idx = self.idx;
        let name = self.expect_ident();
        let mut tr = TraitDef {
            name,
            path: self.type_path(),
            vis: Visibility::PUBLIC,
            params: vec![],
            supertraits: vec![],
            assoc: vec![],
            inherited: vec![],
            functions: vec![],
            declared_at: Place::of(&self.tokens[name_idx..=name_idx]),
        };
        // 宣言の中の関数は、`Self: Show`を満たす型引数`Self`を受け取る関数になる
        let param = TypeParam {
            name: "Self".to_string(),
            index: 0,
            is_method: true,
        };
        let self_ty = RRType::new(Type::Param(param.clone()));
        let witness = TypeParam {
            name: format!("Self: {}", tr.name),
            index: 0,
            is_method: true,
        };
        self.type_params.push(param);
        // `Self`は、型引数の既定の型や、継承元のトレイトの型引数にも書ける
        self.current_impl = Some(Impl {
            kind: ImplKind::TraitDef,
            path: Path {
                base: Some(self_ty.clone()),
                ..self.path(vec!["Self".to_string()])
            },
            self_ty: self_ty.clone(),
            is_foreign: false,
            extension_params: None,
            bounds: vec![],
            assoc: vec![],
            assoc_types: vec![],
            functions: vec![],
        });
        tr.params = self.parse_trait_params();
        if self.eat(TokenKind::Colon) {
            loop {
                let begin = self.idx;
                let Some((ty, _)) = self.parse_trait_name(&self_ty, false) else {
                    break;
                };
                tr.supertraits.push((ty, &self.tokens[begin..self.idx]));
                if !self.eat(TokenKind::Plus) {
                    break;
                }
            }
        }
        self.current_impl.as_mut().unwrap().bounds.push(Bound {
            ty: self_ty,
            of_trait: RRType::new(tr.ty()),
            assoc: vec![],
            witness,
        });
        Impl {
            assoc: tr.assoc,
            functions: tr.functions,
            ..
        } = self.parse_impl_body();
        tr
    }

    /// `trait Mul<Rhs = Self>`の`<Rhs = Self>`。ない場合は空になる
    fn parse_trait_params(&mut self) -> Vec<TraitParam> {
        let mut params: Vec<TraitParam> = vec![];
        if !self.eat(TokenKind::Lt) {
            return params;
        }
        while !self.eat(TokenKind::Gt) {
            let name = self.expect_ident();
            if name.is_empty() {
                self.skip_to_gt();
                break;
            }
            let at = self.idx - 1;
            if params.iter().any(|param| param.name == name) {
                report_error(
                    self.prev(),
                    Code::DuplicateName,
                    &format!("the name `{name}` is already used for a generic parameter"),
                );
            }
            if self.check(TokenKind::Colon) {
                report_error(
                    self.here(),
                    Code::NotSupportedYet,
                    "bounds of the generic parameters of a trait are not supported yet",
                );
                self.here().help(&format!(
                    "write it on the functions that need it, such as `where {name}: Display`"
                ));
                self.skip_to_gt();
                break;
            }
            let first_type = self.named_types.len();
            let default = if self.eat(TokenKind::Assign) {
                self.any_type()
            } else {
                None
            };
            let types = self.named_types.split_off(first_type);
            self.default_types.extend(types);
            if default.is_none() && params.iter().any(|param| param.default.is_some()) {
                report_error(
                    self.at(at..=at),
                    Code::InvalidParam,
                    "generic parameters with a default type must come after the others",
                );
            }
            // トレイトの関数は、`Self`の次の型引数として受け取る
            self.type_params.push(TypeParam {
                name: name.clone(),
                index: self.type_params.len(),
                is_method: true,
            });
            self.note_type_param(at);
            params.push(TraitParam { name, default });
            if !self.eat(TokenKind::Comma) && !self.check(TokenKind::Gt) {
                expected_token(self.here(), TokenKind::Gt);
                self.skip_to_gt();
                break;
            }
        }
        params
    }

    /// `impl Show for S { .. }`の、`impl`の型引数より後ろ
    fn parse_trait_impl(&mut self, generics: Vec<TypeParam>, mut bounds: Vec<Bound>) {
        let begin = self.idx;
        // `impl Add for S`の`Add`は、`S`が決まってから`Add<S>`になる
        let implementor = RRType::new(Type::Unknown);
        let of_trait = self.parse_trait_name(&implementor, false);
        self.expect(TokenKind::Keyword(Keyword::For));
        let ty_idx = self.idx;
        let self_ty = self.type_no_bounds().unwrap_or_else(|| {
            self.bump();
            RRType::new(Type::Unknown)
        });
        implementor.set_same(&self_ty);
        let token = &self.tokens[begin..self.idx];
        if self.is_foreign {
            report_error(
                self.at(begin..self.idx),
                Code::InvalidExtern,
                "an implementation of a trait is not supported in `extern` blocks",
            );
        }
        let path = match self.named_types.last() {
            Some(named_type)
                if named_type.ty.is_same(&self_ty) && named_type.dyn_kind.is_none() =>
            {
                let NamedType { path, args, .. } = named_type;
                let args = if args.is_empty() {
                    vec![]
                } else {
                    vec![(path.segments.len() - 1, args.clone())]
                };
                Path {
                    generics: args,
                    ..path.clone()
                }
            }
            _ => {
                let name = self.tokens[ty_idx..self.idx]
                    .iter()
                    .map(|token| token.kind.to_string())
                    .collect();
                Path {
                    base: Some(self_ty.clone()),
                    ..self.path(vec![name])
                }
            }
        };
        bounds.extend(self.parse_where_clause());
        let bounds = self.declare_bounds(bounds, generics.len(), false);
        self.current_impl = Some(Impl {
            kind: ImplKind::Trait,
            path,
            self_ty,
            is_foreign: false,
            extension_params: None,
            bounds,
            assoc: vec![],
            assoc_types: vec![],
            functions: vec![],
        });
        let Impl {
            self_ty,
            bounds,
            assoc,
            assoc_types,
            functions,
            ..
        } = self.parse_impl_body();
        if let Some((of_trait, _)) = of_trait {
            let scope = self.current_mod.clone();
            let is_derived = self.is_derived;
            self.trait_impls.push(Rc::new(TraitImpl {
                of_trait,
                self_ty,
                generics,
                bounds,
                assoc,
                assoc_types,
                functions,
                scope,
                is_derived,
                is_dyn: false,
                token,
            }));
        }
    }

    /// `{ fn f(&self) { .. } .. }`。中の関数を`current_impl`に入れて返す
    fn parse_impl_body(&mut self) -> Impl<'a> {
        let kind = self.current_impl.as_ref().unwrap().kind;
        self.eat_other_bases();
        if !self.check(TokenKind::OpenDelim(Delimiter::Brace)) && !self.is_eof() {
            expected_token(self.here(), TokenKind::OpenDelim(Delimiter::Brace));
            self.here()
                .help("write `{ }` even if there are no functions");
            self.eat(TokenKind::Semi);
            return self.leave_impl();
        }
        self.expect(TokenKind::OpenDelim(Delimiter::Brace));
        self.parse_assoc_items();
        loop {
            if self.eat_other_member() {
                continue;
            }
            if !self.is_member() {
                self.note_context(self.idx, |_| Context::Item { is_member: true });
                // 誤りがある場合は、その後ろの関数なども読む
                if self.is_tolerant && self.skip_to(is_item_start) {
                    continue;
                }
                break;
            }
            if self.is_assoc_item() {
                self.skip_assoc_item();
                continue;
            }
            let attr = if self.is_std_attr() {
                self.parse_std_attr()
            } else {
                String::new()
            };
            let begin = self.idx;
            let vis = self.parse_visibility();
            if self.idx != begin && kind != ImplKind::Inherent {
                report_error(
                    self.at(begin..self.idx),
                    Code::MisplacedItem,
                    "`pub` is not permitted on the functions of a trait, because they are as visible as the trait",
                );
            }
            let mut func = if self.eat_const() {
                self.parse_assoc_const()
            } else {
                self.expect(TokenKind::Keyword(Keyword::Fn));
                self.parse_item_fn()
            };
            func.vis = vis;
            func.is_inline = attr == "inline";
            func.is_final = attr == "final";
            func.has_copying = attr == "copied";
            // トレイトの`impl`の場合は、トレイトの宣言と比べる時に調べる
            if kind != ImplKind::Trait
                && !func.is_ctor
                && self
                    .current_impl
                    .as_ref()
                    .unwrap()
                    .functions
                    .find(&func.name)
                    .is_some()
            {
                duplicate_name(Location::new(&self.errors, func.token), &func.name);
            }
            self.current_impl
                .as_mut()
                .unwrap()
                .functions
                .push(Rc::new(func));
        }
        let close = TokenKind::CloseDelim(Delimiter::Brace);
        if self.check(close.clone()) || self.is_eof() {
            self.expect(close);
        } else {
            expected_token(self.here(), close);
            self.close_delimiter(Delimiter::Brace);
        }
        self.leave_impl()
    }

    /// 解析中の`impl`か`trait`を終えて、`current_impl`を返す
    fn leave_impl(&mut self) -> Impl<'a> {
        self.type_params.clear();
        Impl {
            assoc_types: std::mem::take(&mut self.assoc_types),
            ..self.current_impl.take().unwrap()
        }
    }

    /// 次のトークンが、`impl`か`trait`の中に書けるものの始まりか
    fn is_member(&self) -> bool {
        matches!(
            self.token_kind(),
            TokenKind::Keyword(Keyword::Fn | Keyword::Pub)
        ) || self.is_assoc_item()
            || self.is_const(self.idx)
            || self.is_std_attr()
    }

    /// `type`は予約語ではない
    fn is_assoc_item(&self) -> bool {
        matches!(self.token_kind(), TokenKind::Identifier(name) if name == "type")
    }

    /// `parse_assoc_items`で既に解析した、`type Item = [i32; 3];`などを読み飛ばす
    fn skip_assoc_item(&mut self) {
        let mut depth = 0;
        while !self.is_eof() {
            match self.token_kind() {
                TokenKind::OpenDelim(_) => depth += 1,
                TokenKind::CloseDelim(_) if depth == 0 => return,
                TokenKind::CloseDelim(_) => depth -= 1,
                TokenKind::Semi if depth == 0 => {
                    self.bump();
                    return;
                }
                _ => (),
            }
            self.bump();
        }
    }

    /// `parse_impl_body`の中の関連型。関数より後ろに書いてもよいので、先に全てを解析する
    fn parse_assoc_items(&mut self) {
        let begin = self.idx;
        let mut depth = 0;
        while !self.is_eof() {
            let is_item_start = matches!(
                self.tokens[self.idx - 1].kind,
                TokenKind::OpenDelim(_) | TokenKind::CloseDelim(_) | TokenKind::Semi
            );
            match self.token_kind() {
                TokenKind::OpenDelim(_) => depth += 1,
                TokenKind::CloseDelim(_) if depth == 0 => break,
                TokenKind::CloseDelim(_) => depth -= 1,
                _ if depth == 0 && is_item_start && self.is_assoc_item() => {
                    self.parse_assoc_item();
                    continue;
                }
                _ => (),
            }
            self.bump();
        }
        self.idx = begin;
    }

    /// `type Item = i32;`か、トレイトの宣言の中の`type Item;`
    fn parse_assoc_item(&mut self) {
        let begin = self.idx;
        let err_count = self.errors.borrow().err_count();
        self.bump();
        let name = self.expect_ident();
        let token = &self.tokens[begin..self.idx];
        if let Some(place) = Place::of(&token[token.len() - 1..]) {
            self.note(self.idx - 1, || Symbol::AssocItem(place));
        }
        let at = Location::new(&self.errors, token);
        let kind = self.current_impl.as_ref().unwrap().kind;
        let ty = match kind {
            ImplKind::Inherent => {
                report_error(
                    at,
                    Code::MisplacedItem,
                    "associated types can be written only in a trait and its implementations",
                );
                None
            }
            ImplKind::Trait => {
                self.expect(TokenKind::Assign);
                self.any_type()
            }
            ImplKind::TraitDef => {
                if self.check(TokenKind::Colon) {
                    report_error(
                        at,
                        Code::NotSupportedYet,
                        "bounds of associated types are not supported yet",
                    );
                    at.help(&format!("write it on the functions that need it, such as `where Self::{name}: Display`"));
                } else if self.check(TokenKind::Assign) {
                    report_error(
                        at,
                        Code::NotSupportedYet,
                        "default types of associated types are not supported yet",
                    );
                } else if self
                    .current_impl
                    .as_ref()
                    .unwrap()
                    .assoc
                    .iter()
                    .any(|item| item.name == name)
                {
                    duplicate_name(at, &name);
                }
                // トレイトの関数は、`Self`の次の型引数として受け取る
                let param = TypeParam {
                    name: assoc_name("Self", &name),
                    index: self.type_params.len(),
                    is_method: true,
                };
                self.type_params.push(param.clone());
                let ty = RRType::new(Type::Param(param));
                self.current_impl.as_mut().unwrap().bounds[0]
                    .assoc
                    .push((name.clone(), ty.clone()));
                Some(ty)
            }
        };
        if let Some(ty) = ty {
            self.current_impl.as_mut().unwrap().assoc.push(AssocItem {
                name,
                ty,
                token,
                is_implied: false,
            });
        }
        if self.eat(TokenKind::Semi) {
            return;
        }
        if self.errors.borrow().err_count() == err_count {
            expected_token(self.here(), TokenKind::Semi);
        }
        while !matches!(
            self.token_kind(),
            TokenKind::Semi | TokenKind::CloseDelim(Delimiter::Brace) | TokenKind::Eof
        ) {
            self.bump();
        }
        self.eat(TokenKind::Semi);
    }

    /// `ty`に含まれる型引数を、`type_params`にある、同じ名前のものに置き換える
    fn renumber_params(&self, ty: &RRType) {
        match ty.get_type() {
            Type::Param(param) => self
                .type_params
                .iter()
                .filter(|other| other.name == param.name)
                .for_each(|other| ty.set_type(Type::Param(other.clone()))),
            ty => ty
                .contents()
                .into_iter()
                .for_each(|ty| self.renumber_params(ty)),
        }
    }

    /// 標準ライブラリの、`impl<T> Vec<T>`か`impl<T> [T; _]`の、型引数の前か
    fn extends_elements(&self) -> bool {
        if !is_std(&self.current_mod) || !self.check(TokenKind::Lt) {
            return false;
        }
        let mut depth = 0;
        let is_end = |token: &Token| {
            match token.kind {
                TokenKind::Lt => depth += 1,
                TokenKind::Gt => depth -= 1,
                _ => (),
            }
            depth == 0
        };
        let Some(end) = self.tokens[self.idx..].iter().position(is_end) else {
            return false;
        };
        let rest = &self.tokens[self.idx + end + 1..];
        let mut head =
            (rest.iter()).take_while(|token| token.kind != TokenKind::OpenDelim(Delimiter::Brace));
        !head.any(|token| token.kind == TokenKind::Keyword(Keyword::For))
            && match rest.first().map(|token| &token.kind) {
                Some(TokenKind::Identifier(name)) => name == "Vec",
                Some(TokenKind::OpenDelim(delimiter)) => *delimiter == Delimiter::Bracket,
                _ => false,
            }
    }

    /// `impl Trait for Type`の、`Trait`の前か
    fn has_trait_name(&self) -> bool {
        let mut depth = 0;
        for token in &self.tokens[self.idx..] {
            match token.kind {
                TokenKind::Keyword(Keyword::For) if depth == 0 => return true,
                TokenKind::OpenDelim(Delimiter::Brace) | TokenKind::Semi if depth == 0 => {
                    return false;
                }
                // `Trait<[i32; 3]>`の`;`では終わらない
                TokenKind::OpenDelim(_) => depth += 1,
                TokenKind::CloseDelim(_) => depth -= 1,
                _ => (),
            }
        }
        false
    }

    pub(super) fn parse_item_impl(&mut self) {
        let first_type = self.named_types.len();
        let extends_elements = self.extends_elements();
        let (generics, mut bounds) = self.parse_generic_params(extends_elements, vec![]);
        if self.has_trait_name() {
            return self.parse_trait_impl(generics, bounds);
        }
        let begin = self.idx;
        let mut extends = if let TokenKind::Type(ty) = self.token_kind() {
            Some(Type::from(*ty))
        } else {
            None
        };
        let (path, self_ty);
        let mut is_builtin = false;
        let mut is_extension = extends.is_some() || extends_elements;
        if let Some(ty) = &extends {
            if !is_std(&self.current_mod) {
                report_error(
                    self.here(),
                    Code::CannotImplement,
                    &format!("cannot write `impl` for `{ty}`, which is a primitive type"),
                );
            }
            self.bump();
            path = self.path(vec![ty.to_string()]);
            self_ty = RRType::new(ty.clone());
        } else if extends_elements {
            // 要素の型は、必ず型引数にする
            let ty = if self.check(TokenKind::OpenDelim(Delimiter::Bracket)) {
                self.type_no_bounds()
                    .map_or(Type::Unknown, |ty| ty.get_type())
            } else {
                self.bump();
                let args = self.parse_type_arguments().unwrap_or_default();
                args.first()
                    .map_or(Type::Unknown, |arg| Type::Vec(arg.clone()))
            };
            path = self.path(vec!["Self".to_string()]);
            self_ty = RRType::new(ty.clone());
            extends = Some(ty);
        } else if self.is_builtin_type() || self.check(TokenKind::Keyword(Keyword::Dyn)) {
            let is_dyn = self.check(TokenKind::Keyword(Keyword::Dyn));
            self_ty = self
                .type_no_bounds()
                .unwrap_or_else(|| RRType::new(Type::Unknown));
            is_builtin = true;
            // `dyn`の後ろに書いた名前は、まだ何を指すのか分からない
            let name = match self.named_types.last().filter(|_| is_dyn) {
                Some(found) => format!("dyn {}", found.path.name()),
                None => self_ty.get_type().to_string(),
            };
            let at = self.at(begin..self.idx.max(begin + 1));
            let reason = if is_dyn {
                ""
            } else {
                ", which is a built-in type"
            };
            report_error(
                at,
                Code::CannotImplement,
                &format!("cannot write `impl` for `{name}`{reason}"),
            );
            at.help(if is_dyn {
                "write the functions in the trait instead"
            } else {
                "define a trait, and implement it: `impl Trait for Type { .. }`"
            });
            path = self.path(vec![name]);
        } else {
            let mut ty_path = self.parse_path(NameUse::TypeOrTrait);
            let args = self.parse_type_arguments().unwrap_or_default();
            let token = &self.tokens[begin..self.idx.max(begin + 1)];
            is_extension = !is_for_all(&args);
            if is_extension {
                // 関数の型引数になる
                (self.type_params.iter_mut()).for_each(|param| param.is_method = true);
            } else {
                // `impl<T, U> A<U, T>`のように、宣言とは違う順番でもよい。ILでは、構造体での番号で表す
                for (index, arg) in args.iter().enumerate() {
                    let Type::Param(param) = arg.get_type() else {
                        unreachable!()
                    };
                    self.type_params
                        .iter_mut()
                        .filter(|other| other.name == param.name)
                        .for_each(|other| other.index = index);
                }
                self.type_params.sort_by_key(|param| param.index);
            }
            args.iter().for_each(|arg| self.renumber_params(arg));
            // `I: Iterator<Item = A<T>>`の`A<T>`は、名前が指す型に、まだ置き換えていない
            let written = self.named_types[first_type..].iter();
            written
                .flat_map(|named_type| &named_type.args)
                .chain(bounds.iter().flat_map(|bound| {
                    let assoc = bound.assoc.iter().map(|(_, ty)| ty);
                    [&bound.ty].into_iter().chain(assoc)
                }))
                .for_each(|ty| self.renumber_params(ty));
            self_ty = self.named_type(ty_path.clone(), args.clone(), false, token);
            if !args.is_empty() || !generics.is_empty() {
                self.generic_impls.push((self_ty.clone(), generics, token));
            }
            if !args.is_empty() {
                // `Self::new`は、`A::<T>::new`と同じ
                ty_path.generics.push((ty_path.segments.len() - 1, args));
            }
            path = ty_path;
        }
        let token = &self.tokens[begin - 1..self.idx.max(begin + 1)];
        bounds.extend(self.parse_where_clause());
        let is_foreign = self.is_foreign;
        self.current_impl = Some(Impl {
            kind: ImplKind::Inherent,
            path,
            self_ty,
            is_foreign,
            extension_params: is_extension.then_some(self.type_params.len()),
            bounds,
            assoc: vec![],
            assoc_types: vec![],
            functions: vec![],
        });
        let mut impl_item = self.parse_impl_body();
        if is_builtin {
            // 既にエラーを報告している
        } else if extends.is_some() {
            impl_item
                .functions
                .iter_mut()
                .for_each(|func| Rc::get_mut(func).unwrap().extends = extends.clone());
            self.extensions.push(impl_item);
        } else {
            self.impls.push((impl_item, token));
        }
    }
}
