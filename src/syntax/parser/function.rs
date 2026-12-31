//! 関数の宣言とクロージャ
//!
//! ```text
//! Function :
//!     FunctionSignature BlockExpression
//! FunctionSignature :
//!     `fn` IDENTIFIER GenericParams ? `(` FunctionParameters ? `)` FunctionReturnType ? WhereClause ?
//! FunctionParameters :
//!     SelfParam ? FunctionParam ( `,` FunctionParam ) * `,` ?
//! SelfParam :
//!     `&` ? `mut` ? `self`
//! FunctionParam :
//!     ( `mut` ? IDENTIFIER | PatternWithoutOr ) `:` Type ( `=` Expression ) ?
//!   | `mut` ? IDENTIFIER `:` `...` Type
//! FunctionReturnType :
//!     `->` Type
//! LambdaExpression :
//!     ( `||` | `|` LambdaParams ? `|` ) ( Expression | FunctionReturnType BlockExpression )
//! LambdaParams :
//!     LambdaParam ( `,` LambdaParam ) * `,` ?
//! LambdaParam :
//!     ( `mut` ? IDENTIFIER | PatternWithoutOr ) ( `:` Type ) ?
//! ```

use crate::error::{
    Code, Location, duplicate_name, expected_comma_or, expected_token, report_error,
};
use crate::program::argument::{DefaultValue, default_name};
use crate::program::class::{Impl, ImplKind};
use crate::program::function::{Capture, Closure, Function};
use crate::program::namespace::Visibility;
use crate::program::object::{Object, ObjectKind};
use crate::program::types::{RRType, Type};
use crate::standard::is_std;
use crate::syntax::ast::Node;
use crate::syntax::builder::{
    new_empty_node, new_lambda_node, new_let_node, new_let_pattern_node, new_variable_node,
};
use crate::syntax::item::{Item, ItemKind};
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::{FunctionScope, Parser};
use crate::syntax::pattern::MatchKind;
use crate::syntax::token::{Delimiter, TokenKind};
use std::cell::RefCell;
use std::rc::Rc;

impl<'a> Parser<'a> {
    pub(super) fn parse_item_fn(&mut self) -> Function<'a> {
        let is_ctor = self.eat_keyword(Keyword::Ctor);
        let outer_assoc_types = std::mem::take(&mut self.assoc_types);
        let token = &self.tokens[self.idx..=self.idx];
        let ident = if is_ctor {
            ".ctor".to_string()
        } else {
            self.expect_ident()
        };
        self.enter_function(Function::new(&ident, self.current_mod.clone(), is_ctor));
        let generics_idx = self.idx;
        let outer_type_params = self.type_params.len();
        let (impl_kind, impl_bounds) = self
            .current_impl
            .as_ref()
            .map_or((ImplKind::Inherent, vec![]), |im| {
                (im.kind, im.bounds.clone())
            });
        // トレイトの宣言の中の関数は、`Self`を1つ目の型引数とする
        let extension_params = (self.current_impl.as_ref()).and_then(|im| im.extension_params);
        let params = if impl_kind == ImplKind::TraitDef || extension_params.is_some() {
            self.type_params.clone()
        } else {
            vec![]
        };
        self.current_fn_mut().impl_params = extension_params.unwrap_or(0);
        let (generics, mut bounds) = self.parse_generic_params(true, params);
        self.current_fn_mut().generics = generics;
        if self.is_main_function() && !self.current_fn().generics.is_empty() {
            report_error(
                self.at(generics_idx..self.idx),
                Code::InvalidMain,
                "`main` cannot have generic parameters",
            );
        }
        if is_ctor {
            if !self.is_foreign {
                report_error(
                    self.prev(),
                    Code::InvalidExtern,
                    "`.ctor` must be inside an extern block",
                );
            } else if let Some(self_ty) = self.current_impl.as_ref().map(|im| im.self_ty.clone()) {
                self.current_fn_mut().rettype = self_ty;
            } else {
                report_error(self.prev(), Code::InvalidExtern, "`.ctor` must be an impl");
            }
        }

        let start_paren = self.idx;
        let params = self.parse_fn_params();
        if self.is_main_function() && !params.is_empty() {
            report_error(
                self.at(start_paren..self.idx),
                Code::InvalidMain,
                "`main` cannot take arguments",
            );
        }
        for param in params {
            self.current_fn_mut().symbol_table.borrow_mut().push(param);
        }

        if is_ctor && self.check(TokenKind::RArrow) {
            report_error(
                self.here(),
                Code::InvalidExtern,
                "`.ctor` cannot have a return type",
            );
        }
        if self.eat(TokenKind::RArrow) || self.eat_other_return_arrow() {
            let begin = self.idx;
            if let Some(ty) = self.parse_return_type(Self::any_type) {
                if self.is_main_function() {
                    self.main_rettype = &self.tokens[begin..self.idx];
                }
                self.current_fn_mut().rettype = ty;
            }
        }

        let where_idx = self.idx;
        bounds.extend(self.parse_where_clause());
        if self.is_main_function() && where_idx < self.idx {
            report_error(
                self.at(where_idx..self.idx),
                Code::InvalidMain,
                "`main` cannot have a `where` clause",
            );
        }
        // トレイトの`impl`以外では、ILでの条件の実装は、それぞれの関数が受け取る
        let (outer, inner) = if impl_kind == ImplKind::Trait {
            (impl_bounds, vec![])
        } else {
            (vec![], impl_bounds)
        };
        let bounds = self.declare_bounds(
            [inner, bounds].concat(),
            self.current_fn().generics.len(),
            true,
        );
        // 標準ライブラリの関数には、本体が`std.il`にあるものもある
        let can_omit_body = impl_kind == ImplKind::TraitDef || is_std(&self.current_mod);
        let has_body = !can_omit_body || !self.eat(TokenKind::Semi);
        if (!has_body || self.is_foreign)
            && let Some(node) = self.functions.last().unwrap().prologue.first()
        {
            let at = Location::new(&self.errors, node.token);
            report_error(
                at,
                Code::InvalidParam,
                "a pattern cannot be used in the parameters of a function without a body",
            );
            at.help("write the name of the parameter instead");
        }
        let func = self.current_fn_mut();
        (func.bounds, func.impl_bounds, func.has_body, func.token) =
            (bounds, outer, has_body, token);
        func.is_trait_fn = impl_kind != ImplKind::Inherent;

        let body = if has_body && self.eat_other_fn_body() {
            new_empty_node()
        } else if has_body {
            self.expect(TokenKind::OpenDelim(Delimiter::Brace));
            self.parse_block_expr()
        } else {
            new_empty_node()
        };
        self.type_params.truncate(outer_type_params);
        self.current_fn_mut().assoc_types =
            std::mem::replace(&mut self.assoc_types, outer_assoc_types);
        self.leave_function(body).0
    }

    fn parse_fn_params(&mut self) -> Vec<Rc<RefCell<Object>>> {
        let mut params = vec![];
        let paren = self.idx;
        let mut variadic = 0..0;
        self.expect(TokenKind::OpenDelim(Delimiter::Parenthesis));
        while !self.eat_close(Delimiter::Parenthesis) {
            let begin = self.idx;
            if self.current_fn().is_variadic {
                report_error(
                    self.at(variadic.clone()),
                    Code::InvalidParam,
                    "a variadic parameter must be the last parameter",
                );
                self.current_fn_mut().is_variadic = false;
            }
            if let Some(param) = self.parse_self_param() {
                if !params.is_empty() {
                    report_error(
                        self.at(begin..self.idx),
                        Code::InvalidParam,
                        "`self` must be the first parameter",
                    );
                }
                params.push(param);
            } else {
                if let Some(param) = self.parse_param(&params, params.len(), false) {
                    self.parse_default(&param, &params, begin);
                    params.push(param);
                }
                variadic = begin..self.idx;
            }
            if !self.eat(TokenKind::Comma)
                && !self.check(TokenKind::CloseDelim(Delimiter::Parenthesis))
            {
                expected_comma_or(self.here(), TokenKind::CloseDelim(Delimiter::Parenthesis));
                self.close_delimiter(Delimiter::Parenthesis);
                break;
            }
        }
        self.check_param_count(paren, params.len(), "a function", "parameters");
        params
    }

    /// `self`、`mut self`、`&self`、`&mut self`。他の仮引数の場合は、何も読まない
    fn parse_self_param(&mut self) -> Option<Rc<RefCell<Object>>> {
        let begin = self.idx;
        let kind = self.eat(TokenKind::And).then(|| self.parse_ref_kind());
        // 参照の場合の`mut`は、変数ではなく、参照の種類を表す
        let is_mutable = kind.is_none() && self.eat_keyword(Keyword::Mut);
        // `self::A(x): self::A`は、普通の仮引数になる
        let is_path = self.tokens[self.idx + 1..]
            .first()
            .is_some_and(|token| token.kind == TokenKind::PathSep);
        if is_path || !self.eat_keyword(Keyword::SelfLower) {
            self.idx = begin;
            return None;
        }
        // (&self) -> (self: &Self)
        self.current_fn_mut().is_static = false;
        let self_ty = if let Some(im) = &self.current_impl {
            im.self_ty.clone()
        } else {
            report_error(
                self.prev(),
                Code::InvalidParam,
                "`self` parameter is only allowed in methods",
            );
            RRType::new(Type::Unknown)
        };
        if self.is_foreign && kind.is_none() {
            report_error(
                self.prev(),
                Code::InvalidExtern,
                "a method in an extern block must take `&self` or `&mut self`",
            );
        }
        if self.check(TokenKind::Colon) {
            report_error(
                self.here(),
                Code::InvalidParam,
                "the type of `self` cannot be specified",
            );
            self.here().help("write `self`, `&self` or `&mut self`");
            self.bump();
            self.type_no_bounds();
        }
        let ty = match kind {
            Some(kind) => RRType::new(Type::Ptr(kind, self_ty)),
            None => self_ty,
        };
        let param = Object::new_param("self".to_string(), 0, ty, is_mutable);
        param.borrow_mut().is_address = kind.is_some();
        Some(param)
    }

    /// 関数やクロージャの仮引数。`params`は、これまでに解析したもの
    /// `is_inferred`は、型を省略できるかどうか
    fn parse_param(
        &mut self,
        params: &[Rc<RefCell<Object>>],
        offset: usize,
        is_inferred: bool,
    ) -> Option<Rc<RefCell<Object>>> {
        let is_caller_location = self.is_std_attr() && self.parse_std_attr() == "caller_location";
        if self.eat(TokenKind::And) {
            report_error(
                self.at(self.idx - 1..=self.idx),
                Code::InvalidParam,
                "variable declaration cannot be a reference",
            );
        }
        if self.is_destructuring() {
            return self.parse_param_pattern(params, offset, is_inferred);
        }
        if self.report_type_before_name("a parameter") {
            self.idx += 2;
            return None;
        }
        let is_mutable = self.eat_keyword(Keyword::Mut);
        let ident = self.expect_variable_name(is_mutable);
        if ident.is_empty() {
            self.bump();
            return None;
        }
        if self.is_param_name(params, &ident) {
            duplicate_name(self.prev(), &ident);
        }
        self.check_variable_name(&ident, &self.tokens[self.idx - 1..self.idx]);
        let ty = if self.check(TokenKind::Colon)
            && self.tokens[self.idx + 1].kind == TokenKind::DotDotDot
        {
            self.parse_variadic_type(is_inferred)?
        } else {
            self.parse_param_type(is_inferred)?
        };
        let param = Object::new_param(ident, offset, ty, is_mutable);
        param.borrow_mut().is_caller_location = is_caller_location;
        Some(param)
    }

    /// 仮引数`param`の型より後ろの、`= 値`。`params`は、これまでに解析したもので、`begin`は、`param`の始まり。
    /// 値は、関数を書いたモジュールの定数として登録する
    fn parse_default(
        &mut self,
        param: &Rc<RefCell<Object>>,
        params: &[Rc<RefCell<Object>>],
        begin: usize,
    ) {
        if !self.eat(TokenKind::Assign) {
            if let Some(last) = params.last()
                && last.borrow().default.is_some()
                && !self.current_fn().is_variadic
            {
                let at = self.at(begin..self.idx);
                report_error(
                    at,
                    Code::InvalidParam,
                    "a parameter without a default value cannot follow a parameter with one",
                );
                at.help("write its default value too, or change the order of the parameters");
            }
            return;
        }
        let value_idx = self.idx;
        let ty = param.borrow().ty.clone();
        let outer_names = self.outer_names.clone();
        let names = params.iter().map(|param| param.borrow().name.clone());
        self.outer_names.extend(names);
        let name = default_name();
        let mut func = self.parse_constant(&name, ty, &[]);
        self.outer_names = outer_names;
        func.token = &self.tokens[value_idx..self.idx.max(value_idx + 1)];

        let is_trait_impl = |im: &Impl| im.kind == ImplKind::Trait;
        let error = if self.current_fn().is_variadic {
            Some((
                "a variadic parameter cannot have a default value",
                "remove it, as the parameter receives no values if the arguments are omitted",
            ))
        } else if self.is_foreign {
            Some((
                "a function in an extern block cannot have default values",
                "remove it, and pass the argument in every call",
            ))
        } else if self.current_impl.as_ref().is_some_and(is_trait_impl) {
            Some((
                "default values must be written in the declaration of the trait",
                "remove it, as every call uses the value in the declaration",
            ))
        } else {
            None
        };
        if let Some((message, help)) = error {
            let at = Location::new(&self.errors, func.token);
            report_error(at, Code::InvalidParam, message);
            at.help(help);
            return;
        }
        let module = self.current_mod.clone();
        param.borrow_mut().default = Some(Rc::new(DefaultValue::Constant {
            module: module.clone(),
            name,
        }));
        let item = Item {
            attrs: vec![],
            vis: Visibility::within(&module),
            token: func.token,
            kind: ItemKind::Fn(Box::new(func)),
        };
        self.local_items.push((module, item));
    }

    /// `name`が、既に解析した仮引数か、そのパターンの中の変数の名前か
    fn is_param_name(&self, params: &[Rc<RefCell<Object>>], name: &str) -> bool {
        let symbol_table = self.current_fn().symbol_table.borrow();
        let mut names = params.iter().chain(symbol_table.scopes.iter().flatten());
        names.any(|obj| obj.borrow().name == name)
    }

    /// `(a, b): (i32, i32)`のように、値の一部を変数に入れる仮引数。
    /// 名前のない仮引数を宣言して、本体の先頭で、`let`と同じように変数に入れる
    fn parse_param_pattern(
        &mut self,
        params: &[Rc<RefCell<Object>>],
        offset: usize,
        is_inferred: bool,
    ) -> Option<Rc<RefCell<Object>>> {
        let begin = self.idx;
        let named = self.variables.len();
        let destructuring = self.parse_destructuring();
        // 名前のある仮引数と同じように、使わなくてもよい
        self.variables.truncate(named);
        let Some((pattern, variables)) = destructuring else {
            self.skip_until(begin, |kind| {
                matches!(kind, TokenKind::Comma | TokenKind::Or)
            });
            return None;
        };
        let token = pattern.token;
        for variable in &variables {
            let name = &variable.borrow().name;
            if self.is_param_name(params, name) {
                duplicate_name(Location::new(&self.errors, token), name);
            }
        }
        self.declare_variables(variables);
        let ty = self.parse_param_type(is_inferred)?;
        let name = format!("<pattern>{}", crate::seq!());
        let param = Object::new_param(name, offset, ty.clone(), false);
        let value = new_variable_node(&param, token);
        let node = new_let_pattern_node(MatchKind::Param, pattern, ty, value, None, token);
        self.functions.last_mut().unwrap().prologue.push(node);
        Some(param)
    }

    /// 仮引数の型。`is_inferred`は、型を省略できるかどうか
    fn parse_param_type(&mut self, is_inferred: bool) -> Option<RRType> {
        if is_inferred && !self.check(TokenKind::Colon) {
            return Some(RRType::new(Type::Unknown));
        }
        if !self.eat(TokenKind::Colon) {
            expected_token(self.here(), TokenKind::Colon);
            let is_this = matches!(&self.tokens[self.idx - 1].kind, TokenKind::Identifier(name) if name == "this");
            self.here().help(if is_this {
                "write `self`, `&self` or `&mut self`"
            } else {
                "write the type after the name of the parameter: `x: i32`"
            });
            self.skip_until(self.idx, |kind| *kind == TokenKind::Comma);
            return None;
        }
        if is_inferred {
            self.inferred_type()
        } else {
            self.any_type()
        }
    }

    /// `values: ...i32`の、`:`から後ろ
    fn parse_variadic_type(&mut self, is_closure: bool) -> Option<RRType> {
        self.bump();
        let begin = self.idx;
        self.bump();
        let ty = self.any_type()?;
        let at = self.at(begin..self.idx);
        if is_closure {
            report_error(
                at,
                Code::InvalidParam,
                "a closure cannot have a variadic parameter",
            );
        } else if self.is_foreign {
            report_error(
                at,
                Code::InvalidExtern,
                "a function in an extern block cannot have a variadic parameter",
            );
        } else if ty.get_type().is_mut_ref() {
            report_error(
                at,
                Code::InvalidParam,
                "a variadic parameter cannot receive `&mut` references",
            );
        }
        self.current_fn_mut().is_variadic = !is_closure;
        Some(RRType::new(Type::Vec(ty)))
    }

    fn parse_lambda_params(&mut self) -> Vec<Rc<RefCell<Object>>> {
        let mut params = vec![];
        while !self.eat(TokenKind::Or) {
            // ILでは、クロージャのクラスのインスタンスが1つ目の引数になる
            let begin = self.idx;
            params.extend(self.parse_param(&params, params.len() + 1, true));
            if self.check(TokenKind::Assign) {
                report_error(
                    self.here(),
                    Code::InvalidParam,
                    "a closure cannot have default values",
                );
                self.here()
                    .help("declare a function with `fn`, or pass the argument in every call");
                self.skip_until(begin, |kind| {
                    matches!(kind, TokenKind::Comma | TokenKind::Or)
                });
            }
            if !self.eat(TokenKind::Comma) && !self.check(TokenKind::Or) {
                expected_comma_or(self.here(), TokenKind::Or);
                break;
            }
        }
        params
    }

    /// クロージャの、最初の`|`か`||`より後ろ。`has_params`は、`||`ではなく`|`で始まるか
    pub(super) fn parse_lambda_expr(&mut self, has_params: bool) -> Node<'a> {
        let begin = self.idx - 1;
        let name = format!("<{}>closure_{}", self.functions[0].func.name, crate::seq!());
        self.enter_function(Function::new(&name, self.current_mod.clone(), false));
        let params = if has_params {
            self.parse_lambda_params()
        } else {
            vec![]
        };
        self.check_fn_params(begin, params.len());
        let rettype = if self.eat(TokenKind::RArrow) {
            self.allow_placeholder = true;
            let named_types = self.named_types.len();
            let rettype = self.parse_return_type(Self::any_type);
            self.allow_placeholder = false;
            if !self.check(TokenKind::OpenDelim(Delimiter::Brace)) {
                expected_token(self.here(), TokenKind::OpenDelim(Delimiter::Brace));
                self.prev()
                    .help("a closure with a return type needs a block: `|x| -> i32 { x + 1 }`");
                // 型として読んだ部分は、式かもしれないので、調べずに、最後まで読み飛ばす
                self.named_types.truncate(named_types);
                self.skip_until(self.idx, |kind| {
                    matches!(kind, TokenKind::Comma | TokenKind::Semi)
                });
                self.leave_function(new_empty_node());
                return new_empty_node();
            }
            rettype
        } else {
            None
        };
        let has_rettype = rettype.is_some();
        let rettype = rettype.unwrap_or_else(|| RRType::new(Type::Unknown));
        let ty = RRType::new(Type::Closure(
            params
                .iter()
                .map(|param| param.borrow().ty.clone())
                .collect(),
            rettype.clone(),
        ));
        let func = self.current_fn_mut();
        func.is_static = false;
        func.rettype = rettype;
        for param in params {
            func.symbol_table.borrow_mut().push(param);
        }
        // クロージャの中から、外側のループは抜けられない
        let outer_loops = std::mem::take(&mut self.loops);
        // 結果の型を書いた場合の本体は、ブロックだけになる
        let body = if has_rettype {
            self.expect(TokenKind::OpenDelim(Delimiter::Brace));
            self.parse_block_expr()
        } else {
            self.parse_expr()
        };
        self.loops = outer_loops;
        let (func, captures) = self.leave_function(body);
        let token = &self.tokens[begin..self.idx];
        let generics = self.type_params.clone();
        self.functions[0].func.closures.push(Rc::new(Closure {
            func,
            captures,
            generics,
            token,
            ty,
        }));
        new_lambda_node(name, token)
    }

    /// ローカル変数か引数を探す。クロージャの中では、外側の関数の変数も参照できる
    pub(super) fn find_variable(&mut self, name: &str) -> Option<Rc<RefCell<Object>>> {
        let (depth, obj) = self.find_nearest_variable(name)?;
        if depth + 1 < self.functions.len() {
            self.capture_variable(depth, &obj);
        }
        obj.borrow_mut().reads += 1;
        Some(obj)
    }

    /// 解析中のクロージャから、`depth`番目の関数の変数を参照する。間にあるクロージャも、同じ変数を参照する
    fn capture_variable(&mut self, depth: usize, obj: &Rc<RefCell<Object>>) {
        let token = &self.tokens[self.idx - 1..self.idx];
        if obj.borrow().is_param() {
            // 引数は、関数の先頭で別の変数にコピーする
            let FunctionScope { func, prologue, .. } = &mut self.functions[depth];
            let param = Rc::new(RefCell::new(obj.borrow().clone()));
            func.symbol_table
                .borrow_mut()
                .replace(obj, Rc::clone(&param));
            prologue.push(new_let_node(
                Rc::clone(obj),
                Some(new_variable_node(&param, token)),
                token,
            ));
            let mut obj = obj.borrow_mut();
            obj.kind = ObjectKind::Local;
            obj.assigned = false;
        }
        obj.borrow_mut().cell.get_or_insert_with(|| crate::seq!());
        for closure in &mut self.functions[depth + 1..] {
            if !closure
                .captures
                .iter()
                .any(|capture| Rc::ptr_eq(&capture.obj, obj))
            {
                closure.captures.push(Capture {
                    obj: Rc::clone(obj),
                    token,
                });
            }
        }
    }
}
