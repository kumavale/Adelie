//! 参照の、ILでの表し方
//!
//! - `&mut T`は、.NETの参照(`T&`)になる。.NETの参照は、変数と引数以外には入れられない
//! - `&T`は、参照先の値のコピーを`library/std.il`の`ref`に入れた、普通の値になる。フィールドにも、型引数にもできる。
//!   `&T`がある間は、元の値を変更できないので、コピーと元の値は区別できない。元の値がなくなっても、壊れたメモリを読むことはない。
//!   値の後始末は、元の値だけで行う
//!
//! メソッドの`&self`と、.NETの関数に渡す`&T`は、呼び出している間しか使わないので、コピーせずに.NETの参照で渡す

use crate::analysis::node_type::type_of;
use crate::codegen::call::push_il_static;
use crate::codegen::inst::{IlField, IlMethod, Inst};
use crate::codegen::variable::push_il_load_indirect;
use crate::program::Program;
use crate::program::types::{RRType, RefKind, Type};
use crate::syntax::ast::Node;

/// `&T`の先にある参照の型。`& &mut T`からは値を変更できないので、`& &T`と同じものとして扱う
pub(super) fn shared(ty: &Type) -> Type {
    match ty {
        Type::Ptr(_, target) => Type::Ptr(RefKind::Shared, RRType::new(shared(&target.get_type()))),
        ty => ty.clone(),
    }
}

/// `kind`の参照の先にある、`target`型の値の型
pub(super) fn target_of(kind: RefKind, target: &RRType) -> Type {
    match kind {
        RefKind::Shared => shared(&target.get_type()),
        RefKind::Mut => target.get_type(),
    }
}

fn ref_ty(target: &Type) -> Type {
    Type::Ptr(RefKind::Shared, RRType::new(target.clone()))
}

/// `&T`の、参照先の値を入れたフィールド
fn ref_content(target: &Type) -> IlField {
    IlField {
        ty: "!0".to_string(),
        owner: ref_ty(target).to_ilstr(),
        name: "value".to_string(),
    }
}

/// スタックにある`target`型の値を、その値への`&T`に置き換える
pub(super) fn push_il_new_ref(p: &Program, target: &Type) {
    p.push_il(Inst::Newobj(IlMethod::constructor(
        &ref_ty(target).to_ilstr(),
        &["!0"],
    )));
}

/// スタックにある.NETの参照を、同じ`target`型の値への`&T`に置き換える
pub(super) fn push_il_share(p: &Program, target: &Type) {
    match target {
        Type::Ptr(kind @ RefKind::Mut, inner) => {
            push_il_load_indirect(p, target);
            push_il_share(p, &target_of(*kind, inner));
        }
        target => push_il_load_indirect(p, target),
    }
    push_il_new_ref(p, target);
}

/// スタックにある、`&T`か`&mut T`が入っている場所への.NETの参照を、参照先への.NETの参照に置き換える。参照先の型を返す
pub(super) fn push_il_target(p: &Program, kind: RefKind, target: &RRType) -> Type {
    p.push_il(match kind {
        RefKind::Shared => Inst::Ldflda(ref_content(&target.get_type())),
        RefKind::Mut => Inst::LdindI,
    });
    target_of(kind, target)
}

/// スタックにある、`ty`型の値が入っている場所のアドレスを、参照ではない値のアドレスに置き換える。値の型を返す
pub(super) fn push_il_place_target(p: &Program, mut ty: Type) -> Type {
    while let Type::Ptr(kind, target) = &ty {
        ty = push_il_target(p, *kind, target);
    }
    ty
}

/// スタックにある`kind`の参照を、その先の値に置き換える。値の型を返す
pub(super) fn push_il_load_target(p: &Program, kind: RefKind, target: &RRType) -> Type {
    let ty = target_of(kind, target);
    match kind {
        RefKind::Shared => p.push_il(Inst::Ldfld(ref_content(&ty))),
        RefKind::Mut => push_il_load_indirect(p, &ty),
    }
    ty
}

/// スタックにある`ty`型の値が参照の場合は、参照先の値に置き換える。値の型を返す
pub fn push_il_deref(p: &Program, ty: &Type) -> Type {
    let mut ty = ty.clone();
    while let Type::Ptr(kind, target) = &ty {
        ty = push_il_load_target(p, *kind, target);
    }
    ty
}

/// `ty`型の参照が指す場所のアドレスを、参照ではない値のアドレスに置き換える。値の型を返す
pub(super) fn push_il_innermost(p: &Program, ty: Type) -> Type {
    match ty {
        Type::Ptr(kind, target) => push_il_place_target(p, target_of(kind, &target)),
        ty => ty,
    }
}

/// スタックにある`ty`型の値を、`&`の先に入れられる値に置き換える。値の型を返す
pub(super) fn push_il_shared(p: &Program, ty: &Type) -> Type {
    let expect = shared(ty);
    push_il_reborrow(p, &expect, ty);
    expect
}

/// 何重の参照か。`&[T]`も、値への参照として数える
fn depth_of(ty: &Type) -> usize {
    match ty {
        Type::Ptr(_, target) => 1 + depth_of(&target.get_type()),
        ty => ty.slice_item().is_some().into(),
    }
}

/// 比べる2つの値の型の、片方だけが`&[T]`の場合などに、両方を変換する型
pub(super) fn common_slice(p: &Program, lhs: &Node, rhs: &Node) -> Option<Type> {
    let (lhs, rhs) = (type_of(p, lhs)?, type_of(p, rhs)?);
    let ty = lhs.unify(&rhs)?;
    let has_slice = |ty: &Type| ty.clone().auto_deref().slice_item().is_some();
    (has_slice(&ty) && !(has_slice(&lhs) && has_slice(&rhs))).then(|| ty.auto_deref())
}

/// スタックにある`ty`型の、比べる値を、参照ではない値に置き換える。`slice`は、`common_slice`の結果。値の型を返す
pub(super) fn push_il_compared(p: &Program, ty: &Type, slice: Option<&Type>) -> Type {
    match slice {
        Some(slice) if slice.accepts(ty) => {
            push_il_reborrow(p, slice, ty);
            slice.clone()
        }
        _ => push_il_deref(p, ty),
    }
}

/// スタックにある`actual`型の値が参照の場合は、`expect`型の参照に変換する。
/// `&mut T`と`&&T`は`&T`として、継承した型の値への参照は、継承元の型の値への参照として、
/// `&Vec<T>`と`&[T; N]`は`&[T]`として使える
pub(super) fn push_il_reborrow(p: &Program, expect: &Type, actual: &Type) {
    if let (Some(item), Type::Ptr(kind, target)) = (expect.slice_item(), actual) {
        let target_ty = target_of(*kind, target);
        let name = match target_ty {
            Type::Vec(_) => "slice::of_vec",
            Type::Array(..) => "slice::of_array",
            _ => {
                let ty = push_il_load_target(p, *kind, target);
                return push_il_reborrow(p, expect, &ty);
            }
        };
        if *kind == RefKind::Mut {
            push_il_share(p, &target_ty);
        }
        let callee = p.runtime_callee(name, vec![item.clone()]);
        return push_il_static(p, Inst::Call, &callee);
    }
    let (Type::Ptr(RefKind::Shared, to), Type::Ptr(kind, from)) = (expect, actual) else {
        return;
    };
    if depth_of(expect) < depth_of(actual) {
        let ty = push_il_load_target(p, *kind, from);
        return push_il_reborrow(p, expect, &ty);
    }
    let (to, from) = (target_of(RefKind::Shared, to), target_of(*kind, from));
    match kind {
        RefKind::Mut => push_il_share(p, &from),
        RefKind::Shared if to.to_ilstr() == from.to_ilstr() => return,
        RefKind::Shared => (),
    }
    if to.to_ilstr() != shared(&from).to_ilstr() {
        p.push_il(Inst::Ldfld(ref_content(&from)));
        push_il_reborrow(p, &to, &from);
        push_il_new_ref(p, &to);
    }
}
