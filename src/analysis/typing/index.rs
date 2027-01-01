//! `x[i]`

use crate::analysis::node_type::type_of;
use crate::analysis::typing::infer::{check_known, type_inference};
use crate::analysis::typing::method::{MethodName, declare_receiver, typing_candidates};
use crate::analysis::typing::{declare_temporary, typing};
use crate::error::{Code, Result, mismatched_types, report_error};
use crate::program::Program;
use crate::program::callee::{Callee, CalleeCell};
use crate::program::class::ClassKind;
use crate::program::function::Function;
use crate::program::member::takes_mut_self;
use crate::program::object::SymbolTable;
use crate::program::traits::StdTrait;
use crate::program::types::{Numeric, RRType, RefKind, Type};
use crate::standard::is_std;
use crate::syntax::ast::{Access, INDEX_METHOD, INDEX_MUT_METHOD, Node, NodeKind, UnaryOpKind};
use crate::syntax::token::Token;
use std::borrow::Cow;
use std::cell::RefCell;

/// `ty`型の値の`x[i]`で呼び出す関数。`Vec`と配列の場合と、使えない場合は`None`
fn index_fn(p: &Program, ty: &RRType) -> Option<Callee> {
    let actual = &ty.get_type();
    if matches!(actual, Type::Unknown | Type::Never) {
        return None;
    }
    if p.has_builtin_index(actual) {
        // 標準ライブラリの型の関数は、呼び出した場所を受け取って、エラーに表示する
        return p.find_own_method(actual, INDEX_METHOD);
    }
    let of_trait = StdTrait::Index.with_args(vec![RRType::new(Type::Unknown)]);
    let tr = p.find_trait(&of_trait)?;
    p.may_implement(actual, &of_trait)
        .then(|| Callee::of_actual_trait(&tr, &tr.functions[0], ty, &of_trait))
}

pub(super) fn typing_array_ref(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    expr: Node,
    idx: Node,
    callee: &CalleeCell,
) -> Result<RRType> {
    let is_place = expr.place_test();
    let receiver_ty = typing(expr, st, p, Access::Receiver)?;
    let temporary = (!is_place()).then(|| p.last_temporary());
    let ty = receiver_ty.clone().auto_deref();
    if let Some(candidate) = index_fn(p, &ty) {
        let method = MethodName {
            ident: INDEX_METHOD,
            generics: None,
            scope: &[],
        };
        let args = vec![idx].into();
        let ty = typing_candidates(token, st, p, vec![candidate], method, args, callee)?;
        declare_receiver(st, temporary, &receiver_ty, callee);
        // `*x.index(i)`の、`x.index(i)`の値の分
        let name = p.next_temporary();
        if Access::Receiver.needs_address(&ty.get_type()) {
            declare_temporary(st, name, &ty);
        }
        let Type::Ptr(_, ty) = ty.get_type() else {
            unreachable!()
        };
        return Ok(ty);
    }

    let ty = ty.get_type();
    let Some(item_ty) = ty.element() else {
        check_known(p.at(token), &ty)?;
        let at = p.at(token);
        report_error(
            at,
            Code::NotIndexable,
            &format!("cannot index into a value of type `{ty}`"),
        );
        if let Type::Box(content) = &ty
            && (content.get_type().element().is_some() || index_fn(p, content).is_some())
        {
            at.help("add `*` to use the value in the `Box`, such as `(*x)[..]`");
        } else if ty == Type::String {
            at.help("write `x.chars()[..]` to get a character, or use a range such as `x[0..<2]`");
        } else if matches!(&ty, Type::Param(_))
            || matches!(&ty, Type::Class(ClassKind::Struct, None, path, ..) if !is_std(path))
        {
            let index_ty = typing(idx, st, p, Access::Value)?;
            let of_trait = StdTrait::Index.with_args(vec![index_ty]);
            if let Some(help) = p.suggest_impl(&ty, &of_trait) {
                at.suggest(help);
            }
        }
        return Err(());
    };
    let idx_token = idx.token;
    let constant = match idx.kind {
        NodeKind::Integer { num, .. } => Some(num),
        _ => None,
    };
    let idx_ty = typing(idx, st, p, Access::Value)?;
    type_inference(p, &RRType::new(Type::Numeric(Numeric::I32)), &idx_ty);
    let idx_ty = idx_ty.get_type();
    if !Type::Numeric(Numeric::I32).accepts(&idx_ty) {
        let at = p.at(idx_token);
        mismatched_types(at, &Type::Numeric(Numeric::I32), &idx_ty);
        match &idx_ty {
            Type::Class(_, None, path, name, ..) if is_std(path) && name.starts_with("Range") => {
                at.help("write the range in `[ ]`, such as `&v[a..<b]`, or use `get_range`");
            }
            Type::Tuple(types) if item_ty.get_type().element().is_some() => {
                let indexes = "[..]".repeat(types.len());
                at.help(&format!("write each index in its own `[ ]`: `x{indexes}`"));
            }
            _ => (),
        }
        return Err(());
    }
    if let (Type::Array(_, Some(len)), Some(index)) = (&ty, constant)
        && let len = len.get()
        && !(0..len as i128).contains(&index)
    {
        report_error(
            p.at(idx_token),
            Code::OutOfRange,
            &format!("index out of bounds: the length is {len}, but the index is {index}"),
        );
        return Err(());
    }
    Ok(item_ty)
}

/// 標準ライブラリの型の`x[i]`の値を、変更できるか。`callee`は、`x[i]`で呼び出す関数
pub(super) fn is_changeable(p: &Program, callee: &Callee) -> bool {
    let has_index_mut = |owner| p.find_own_method(owner, INDEX_MUT_METHOD).is_some();
    callee.of_trait.is_some() || callee.owner.as_ref().is_some_and(has_index_mut)
}

/// `grid[x, y] = 1`のように値を変更する場合は、`index`の代わりに`index_mut`を呼び出すようにする。
/// `infer_function`の後で、1回だけ呼び出す
pub fn choose_index_fns(p: &Program, func: &Function) {
    let closures = func.closures.iter().map(|closure| &closure.func);
    for func in [func].into_iter().chain(closures) {
        visit(p, &mut func.statements.borrow_mut());
    }
}

fn visit(p: &Program, node: &mut Node) {
    node.children_mut()
        .into_iter()
        .for_each(|child| visit(p, child));
    match &mut node.kind {
        NodeKind::For { iter, call, .. } => {
            if let Some(result) = iter.iter_call(call) {
                **iter = result;
                // 書き換えるのは1回だけ
                call.callee = CalleeCell::default();
            }
        }
        NodeKind::Assign { lhs, .. } => change(p, lhs),
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Ref(RefKind::Mut),
            expr,
        } => change(p, expr),
        NodeKind::Method {
            expr,
            ident,
            callee,
            derefs,
            ..
        } if takes_mut_self(ident, callee.borrow().as_ref()) => {
            change(p, &expr.dereferenced(derefs));
        }
        _ => (),
    }
}

/// `node`が表す場所の値を変更できるように、その途中にある`x[i]`で呼び出す関数を選ぶ
fn change(p: &Program, node: &Node) {
    let expr = match &node.kind {
        NodeKind::Field { expr, derefs, .. } => expr.dereferenced(derefs),
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Deref,
            expr,
        } => Cow::Borrowed(&**expr),
        NodeKind::ArrayRef { expr, callee, .. } => {
            if callee.borrow().is_some() && !choose_index_mut(p, node.token, callee) {
                return;
            }
            Cow::Borrowed(&**expr)
        }
        _ => return,
    };
    let is_object =
        |ty: Type| matches!(ty.auto_deref(), Type::Class(kind, ..) if kind != ClassKind::Struct);
    match type_of(p, &expr) {
        // 変更できないことは、`analysis/borrow`で報告する
        None | Some(Type::Ptr(RefKind::Shared, _)) => (),
        // .NETのオブジェクトは、参照から変更できる
        Some(ty) if is_object(ty.clone()) => (),
        Some(_) => change(p, &expr),
    }
}

/// `callee`を`index_mut`にする。使えない場合は`false`を返す
fn choose_index_mut(p: &Program, token: &[Token], callee: &CalleeCell) -> bool {
    let Some(index) = callee.borrow().clone() else {
        return false;
    };
    let (self_ty, index_ty) = match (&index.of_trait, &index.owner) {
        (Some(_), _) => (&index.type_args[0], &index.type_args[1]),
        (None, Some(owner)) => {
            let index_mut = p.find_own_method(owner, INDEX_MUT_METHOD);
            let is_found = index_mut.is_some();
            if is_found {
                callee.replace(index_mut);
            }
            // 使えないことは、`analysis/borrow`で報告する
            return is_found;
        }
        (None, None) => return false,
    };
    let of_trait = StdTrait::IndexMut.with_args(vec![index_ty.clone()]);
    let self_ty = self_ty.get_type();
    if p.check_implemented(&self_ty, &of_trait).is_err() {
        let at = p.at(token);
        report_error(
            at,
            Code::NotIndexable,
            &format!(
                "cannot change this value, because `{of_trait}` is not implemented for `{self_ty}`"
            ),
        );
        if let Some(help) = p.suggest_impl(&self_ty, &of_trait) {
            at.suggest(help);
        }
        return false;
    }
    // `IndexMut`は`Index`を継承しているので、型引数の並びは同じになる
    let tr = p.find_trait(&of_trait).expect("declared in `std`");
    let index_mut = Callee::of_trait(tr.ty(), &tr.functions[0], index.type_args[0].clone());
    callee.replace(Some(index_mut.instantiate(index.type_args)));
    true
}
