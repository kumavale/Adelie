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
//!     `mut` ? IDENTIFIER `:` Type
//! FunctionReturnType :
//!     `->` Type
//! LambdaExpression :
//!     ( `||` | `|` LambdaParams ? `|` ) ( Expression | FunctionReturnType BlockExpression )
//! LambdaParams :
//!     LambdaParam ( `,` LambdaParam ) * `,` ?
//! LambdaParam :
//!     `mut` ? IDENTIFIER ( `:` Type ) ?
//! ```

use crate::error::{e0000, e0001, e0005, e0009};
use crate::program::class::ImplKind;
use crate::program::function::{Capture, Closure, Function};
use crate::program::object::{FindSymbol, Object, ObjectKind};
use crate::program::types::{RRType, Type};
use crate::syntax::ast::Node;
use crate::syntax::builder::{new_empty_node, new_lambda_node, new_let_node, new_variable_node};
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::{FunctionScope, Parser};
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
        let params = if impl_kind == ImplKind::TraitDef {
            self.type_params.clone()
        } else {
            vec![]
        };
        let (generics, mut bounds) = self.parse_generic_params(true, params);
        self.current_fn_mut().generics = generics;
        if self.is_main_function() && !self.current_fn().generics.is_empty() {
            e0000(
                self.at(generics_idx..self.idx),
                "`main` cannot have generic parameters",
            );
        }
        if is_ctor {
            if !self.is_foreign {
                e0000(self.prev(), "`.ctor` must be inside an extern block");
            } else if let Some(self_ty) = self.current_impl.as_ref().map(|im| im.self_ty.clone()) {
                self.current_fn_mut().rettype = self_ty;
            } else {
                e0000(self.prev(), "`.ctor` must be an impl");
            }
        }

        let start_paren = self.idx;
        let params = self.parse_fn_params();
        if self.is_main_function() && !params.is_empty() {
            e0000(
                self.at(start_paren..self.idx),
                "`main` cannot take arguments",
            );
        }
        for param in params {
            self.current_fn_mut().symbol_table.borrow_mut().push(param);
        }

        if is_ctor && self.check(TokenKind::RArrow) {
            e0000(self.here(), "`.ctor` cannot have a return type");
        }
        if self.eat(TokenKind::RArrow)
            && let Some(ty) = self.parse_return_type()
        {
            if self.is_main_function() && ty.get_type() != Type::Unit {
                // TODO: std::process::Termination
                e0000(self.prev(), "`main` can only return `()`");
            }
            self.current_fn_mut().rettype = ty;
        }

        let where_idx = self.idx;
        bounds.extend(self.parse_where_clause());
        if self.is_main_function() && where_idx < self.idx {
            e0000(
                self.at(where_idx..self.idx),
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
        let has_body = impl_kind != ImplKind::TraitDef || !self.eat(TokenKind::Semi);
        let func = self.current_fn_mut();
        (func.bounds, func.impl_bounds, func.has_body, func.token) =
            (bounds, outer, has_body, token);
        func.is_trait_fn = impl_kind != ImplKind::Inherent;

        let body = if has_body {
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
        self.expect(TokenKind::OpenDelim(Delimiter::Parenthesis));
        while !self.eat_close(Delimiter::Parenthesis) {
            let begin = self.idx;
            if let Some(param) = self.parse_self_param() {
                if !params.is_empty() {
                    e0000(
                        self.at(begin..self.idx),
                        "`self` must be the first parameter",
                    );
                }
                params.push(param);
            } else {
                params.extend(self.parse_param(&params, params.len(), false));
            }
            if !self.eat(TokenKind::Comma)
                && !self.check(TokenKind::CloseDelim(Delimiter::Parenthesis))
            {
                e0009(self.here());
                self.close_delimiter(Delimiter::Parenthesis);
                break;
            }
        }
        params
    }

    /// `self`、`mut self`、`&self`、`&mut self`。他の仮引数の場合は、何も読まない
    fn parse_self_param(&mut self) -> Option<Rc<RefCell<Object>>> {
        let begin = self.idx;
        let is_reference = self.eat(TokenKind::And);
        let is_mutable = self.eat_keyword(Keyword::Mut);
        if !self.eat_keyword(Keyword::SelfLower) {
            self.idx = begin;
            return None;
        }
        // (&self) -> (self: &Self)
        self.current_fn_mut().is_static = false;
        let self_ty = if let Some(im) = &self.current_impl {
            im.self_ty.clone()
        } else {
            e0000(self.prev(), "`self` parameter is only allowed in methods");
            RRType::new(Type::Unknown)
        };
        if self.is_foreign && !is_reference {
            e0000(
                self.prev(),
                "a method in an extern block must take `&self` or `&mut self`",
            );
        }
        if self.check(TokenKind::Colon) {
            e0000(self.here(), "the type of `self` cannot be specified");
            self.here().help("write `self`, `&self` or `&mut self`");
            self.bump();
            self.type_no_bounds();
        }
        let ty = if is_reference {
            RRType::new(Type::Ptr(self_ty))
        } else {
            self_ty
        };
        Some(Object::new_param("self".to_string(), 0, ty, is_mutable))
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
            e0000(
                self.at(self.idx - 1..=self.idx),
                "variable declaration cannot be a reference",
            );
        }
        let is_mutable = self.eat_keyword(Keyword::Mut);
        let ident = match &*self.expect_ident() {
            "" => {
                self.bump();
                return None;
            }
            "_" => format!("<ignored>param_{}", crate::seq!()),
            ident => ident.to_string(),
        };
        if params.iter().any(|param| param.borrow().name == ident) {
            e0005(self.prev(), &ident);
        }
        let ty = if is_inferred && !self.check(TokenKind::Colon) {
            RRType::new(Type::Unknown)
        } else {
            self.expect(TokenKind::Colon);
            if is_inferred {
                self.inferred_type()?
            } else {
                self.type_no_bounds()?
            }
        };
        let param = Object::new_param(ident, offset, ty, is_mutable);
        param.borrow_mut().is_caller_location = is_caller_location;
        Some(param)
    }

    pub(super) fn parse_lambda_params(&mut self) -> Vec<Rc<RefCell<Object>>> {
        let mut params = vec![];
        while !self.eat(TokenKind::Or) {
            // ILでは、クロージャのクラスのインスタンスが1つ目の引数になる
            params.extend(self.parse_param(&params, params.len() + 1, true));
            if !self.eat(TokenKind::Comma) && !self.check(TokenKind::Or) {
                e0009(self.here());
                break;
            }
        }
        params
    }

    /// クロージャの、仮引数より後ろ。`begin`は、クロージャの始まり
    pub(super) fn parse_lambda_expr(
        &mut self,
        begin: usize,
        params: Vec<Rc<RefCell<Object>>>,
    ) -> Node<'a> {
        self.check_fn_params(begin, params.len());
        let rettype = if self.eat(TokenKind::RArrow) {
            self.allow_placeholder = true;
            let rettype = self.parse_return_type();
            self.allow_placeholder = false;
            if !self.check(TokenKind::OpenDelim(Delimiter::Brace)) {
                e0001(self.here(), TokenKind::OpenDelim(Delimiter::Brace));
                self.prev()
                    .help("a closure with a return type needs a block: `|x| -> i32 { x + 1 }`");
            }
            rettype
        } else {
            None
        }
        .unwrap_or_else(|| RRType::new(Type::Unknown));
        let name = format!("<{}>closure_{}", self.functions[0].func.name, crate::seq!());
        let ty = RRType::new(Type::Closure(
            params
                .iter()
                .map(|param| param.borrow().ty.clone())
                .collect(),
            rettype.clone(),
        ));
        let mut func = Function::new(&name, self.current_mod.clone(), false);
        func.is_static = false;
        func.rettype = rettype;
        for param in params {
            func.symbol_table.borrow_mut().push(param);
        }
        self.enter_function(func);
        // クロージャの中から、外側のループは抜けられない
        let outer_loops = std::mem::take(&mut self.loops);
        let body = self.parse_expr();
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
        let (depth, obj) =
            self.functions
                .iter()
                .enumerate()
                .rev()
                .find_map(|(depth, function)| {
                    Some((
                        depth,
                        Rc::clone(function.func.symbol_table.borrow().find(name)?),
                    ))
                })?;
        if depth + 1 < self.functions.len() {
            self.capture_variable(depth, &obj);
        }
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
