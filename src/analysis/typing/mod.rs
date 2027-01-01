//! 型検査。式の型を推論して、合っているかを調べる

mod argument;
pub mod builtin;
mod call;
pub mod closure;
mod control;
mod field;
pub mod for_loop;
pub mod index;
pub mod infer;
mod method;
mod operator;
mod overload;
pub mod pattern;
pub mod try_op;
mod value;

use crate::analysis::typing::builtin::typing_builtin;
use crate::analysis::typing::call::{typing_call, typing_call_value};
use crate::analysis::typing::closure::typing_lambda;
use crate::analysis::typing::control::{
    typing_block, typing_if, typing_loop, typing_match, typing_return, typing_while,
};
use crate::analysis::typing::field::{typing_field, typing_struct};
use crate::analysis::typing::for_loop::typing_for;
use crate::analysis::typing::index::typing_array_ref;
use crate::analysis::typing::infer::{retry_projections, type_inference};
use crate::analysis::typing::method::{MethodName, typing_method};
use crate::analysis::typing::operator::{
    typing_assign, typing_binaryop, typing_cast, typing_shortcircuitop, typing_unaryop,
};
use crate::analysis::typing::pattern::typing_let_pattern;
use crate::analysis::typing::try_op::typing_try;
use crate::analysis::typing::value::{
    typing_array, typing_let, typing_path, typing_range, typing_repeat, typing_tuple,
    typing_variable,
};
use crate::error::{Code, Result, report_error};
use crate::program::Program;
use crate::program::object::{Object, ObjectKind, SymbolTable};
use crate::program::resolve::suggest::NameUse;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{Access, Node, NodeKind};
use std::cell::RefCell;
use std::rc::Rc;

/// 型検査
/// 型推論
///
/// `access`は、`gen_il`に渡すものと同じでなければならない
pub fn typing(
    node: Node,
    st: &RefCell<SymbolTable>,
    p: &Program,
    access: Access,
) -> Result<RRType> {
    typing_expected(node, st, p, access, None)
}

/// `expect`型の場所に入れる値の型検査。`expect`が`dyn Shape`を含む場合は、`[circle, square]`の要素や、
/// `if`の分岐の値などを、それぞれ変換できるように、中の式にも`expect`の一部を伝える。
/// 他の場合は、`typing`と同じ結果になる
fn typing_into(
    node: Node,
    st: &RefCell<SymbolTable>,
    p: &Program,
    expect: &RRType,
) -> Result<RRType> {
    let expect = expect.with_type(Type::has_dyn).then_some(expect);
    typing_expected(node, st, p, Access::Value, expect)
}

/// `expect`は、`typing_into`から伝える、`dyn Shape`を含む型
fn typing_expected(
    node: Node,
    st: &RefCell<SymbolTable>,
    p: &Program,
    access: Access,
    expect: Option<&RRType>,
) -> Result<RRType> {
    if !p.is_tolerant {
        return typing_node(node, st, p, access, expect);
    }
    let depth = st.borrow().scopes.len();
    let result = typing_node(node, st, p, access, expect);
    Ok(result.unwrap_or_else(|()| {
        // 途中でやめたブロックのスコープ
        st.borrow_mut().scopes.truncate(depth);
        RRType::new(Type::Unknown)
    }))
}

/// `Program::is_tolerant`の場合は、誤りがあっても続ける
fn recover(p: &Program, result: Result<()>) -> Result<()> {
    result.or(if p.is_tolerant { Ok(()) } else { Err(()) })
}

fn typing_node(
    node: Node,
    st: &RefCell<SymbolTable>,
    p: &Program,
    access: Access,
    expect: Option<&RRType>,
) -> Result<RRType> {
    let is_place = node.place_test();
    let is_range_index = node.is_range_index();
    let token = node.token;
    let ty = match node.kind {
        NodeKind::Integer { ty, .. } | NodeKind::Float { ty, .. } | NodeKind::String { ty, .. } => {
            Ok(ty)
        }
        NodeKind::Lambda { name } => Ok(typing_lambda(token, p, &name, expect)),
        NodeKind::Builtin { kind, args } => typing_builtin(token, st, p, kind, args),
        NodeKind::Let { obj, init } => typing_let(token, st, p, obj, init),
        NodeKind::LetPattern {
            pattern,
            ty,
            init,
            els,
            ..
        } => typing_let_pattern(st, p, &pattern, &ty, *init, els),
        NodeKind::Call { path, args, callee } => {
            typing_call(token, st, p, &path, args, &callee, expect)
        }
        NodeKind::Method {
            expr,
            ident,
            generics,
            args,
            scope,
            callee,
            derefs,
        } => typing_method(
            token,
            st,
            p,
            *expr,
            MethodName {
                ident: &ident,
                generics: generics.as_ref(),
                scope: &scope,
            },
            args,
            &callee,
            &derefs,
        ),
        NodeKind::CallValue {
            expr,
            path,
            args,
            callee,
        } => typing_call_value(token, st, p, *expr, path, args, &callee),
        NodeKind::Struct {
            obj,
            path,
            names,
            values,
            base,
            constructor,
            ..
        } => {
            let base = base.as_deref();
            typing_struct(
                token,
                st,
                p,
                obj,
                &path,
                &names,
                values,
                base,
                &constructor,
                expect,
            )
        }
        NodeKind::Field {
            expr,
            ident,
            derefs,
        } => typing_field(token, st, p, *expr, &ident, &derefs),
        NodeKind::Variable { obj } => typing_variable(token, st, p, &obj),
        NodeKind::ArrayRef { expr, idx, callee } => {
            typing_array_ref(token, st, p, *expr, *idx, &callee)
        }
        NodeKind::Array { ty, items } => {
            expect_item(p, expect, &ty);
            typing_array(st, p, ty, items)
        }
        NodeKind::Tuple { items } => typing_tuple(st, p, items),
        NodeKind::Repeat { ty, value, len } => {
            expect_item(p, expect, &ty);
            typing_repeat(st, p, ty, *value, len)
        }
        NodeKind::Path { path, value } => typing_path(token, p, &path, &value, NameUse::Value),
        NodeKind::Block { stmts } => typing_block(st, p, stmts, expect),
        NodeKind::If {
            cond,
            then,
            els,
            result,
        } => {
            expect.iter().for_each(|expect| result.set_same(expect));
            typing_if(st, p, *cond, *then, els, &result)
        }
        NodeKind::Match {
            kind,
            expr,
            ty,
            result,
            arms,
        } => {
            expect.iter().for_each(|expect| result.set_same(expect));
            typing_match(st, p, kind, *expr, &ty, arms, &result)
        }
        NodeKind::While { cond, then, .. } => typing_while(st, p, *cond, *then),
        NodeKind::Loop {
            then, has_break, ..
        } => typing_loop(st, p, *then, has_break),
        NodeKind::For {
            iter, call, arm, ..
        } => typing_for(st, p, *iter, &call, *arm),
        NodeKind::Range {
            begin,
            end,
            is_inclusive,
            callee,
        } => typing_range(token, st, p, *begin, *end, is_inclusive, &callee),
        NodeKind::Assign { lhs, rhs } => typing_assign(token, st, p, *lhs, *rhs),
        NodeKind::Return { expr, func_retty } => typing_return(st, p, expr, func_retty),
        NodeKind::Cast { ty: new_type, expr } => typing_cast(st, p, new_type, *expr),
        NodeKind::UnaryOp { kind, expr } => typing_unaryop(token, st, p, kind, *expr, expect),
        NodeKind::BinaryOp { kind, lhs, rhs } => typing_binaryop(token, st, p, kind, *lhs, *rhs),
        NodeKind::ShortCircuitOp { lhs, rhs, .. } => typing_shortcircuitop(st, p, *lhs, *rhs),
        NodeKind::Semi { expr } => {
            typing(*expr, st, p, Access::Value).map(|ty| ty.get_type().without_value())
        }
        NodeKind::Break { .. } | NodeKind::Continue { .. } => Ok(RRType::new(Type::Never)),
        NodeKind::Try {
            expr,
            ty,
            func_retty,
            conversion,
        } => typing_try(token, st, p, *expr, &ty, &func_retty, &conversion),
        // 構文の誤りがある式の代わりになるもの
        NodeKind::Empty if p.is_tolerant && token.is_empty() => Ok(RRType::new(Type::Unknown)),
        NodeKind::Empty => Ok(RRType::new(Type::Unit)),
    };
    if let Ok(ty) = &ty {
        if ty.get_type().is_too_large() {
            report_error(
                p.at(token),
                Code::LimitExceeded,
                "the type of this expression is too large",
            );
            return Err(());
        }
        if ty.get_type().has_unknown() {
            let growing = (ty.clone(), token.to_vec());
            p.growing_types.borrow_mut().push(growing);
        }
        if ty.clone().auto_deref().is_type(&Type::Unknown) {
            retry_projections(p);
        }
    }
    if is_range_index
        && let Ok(ty) = &ty
        && ty.get_type().slice_item().is_some()
    {
        if access == Access::Value {
            report_error(
                p.at(token),
                Code::InvalidSlice,
                "a slice can be used only as a reference",
            );
            p.at(token).help("write `&` before it, such as `&v[1..<3]`");
            return Err(());
        }
        // `&v[1..<3]`は、`v[1..<3]`と同じ意味になる
        if access == Access::Address {
            return Ok(ty.clone());
        }
    }
    if access != Access::Value && !is_place() {
        let name = p.next_temporary();
        // `S::get(Default::default())`のように、まだ決まっていない型が、後で値型になることもある
        if let Ok(ty) = &ty
            && (ty.is_type(&Type::Unknown) || access.needs_address(&ty.get_type()))
        {
            declare_temporary(st, name, ty);
        }
    }
    ty
}

/// `expect`型の場所に入れる`[a, b]`の、要素の型`item`を決める
fn expect_item(p: &Program, expect: Option<&RRType>, item: &RRType) {
    if let Some(expect) = expect.and_then(|expect| expect.get_type().element()) {
        type_inference(p, &expect, item);
    }
}

/// `ty`型の値を入れる、一時的な変数
pub fn declare_temporary(st: &RefCell<SymbolTable>, name: String, ty: &RRType) {
    declare_matched(st, name, ty, false);
}

/// パターンで調べる値を入れる、一時的な変数。`is_address`は、`Object::is_address`
pub fn declare_matched(st: &RefCell<SymbolTable>, name: String, ty: &RRType, is_address: bool) {
    let offset = st.borrow().offset(ObjectKind::Local);
    let mut obj = Object::new(name, offset, ObjectKind::Local, ty.clone(), false);
    obj.is_address = is_address;
    st.borrow_mut().push(Rc::new(RefCell::new(obj)));
}
