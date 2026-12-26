//! 変数、参照、要素

use crate::codegen::call::{gen_il_call, push_il_new_delegate, push_il_static};
use crate::codegen::check::{check_callee, check_type};
use crate::codegen::literal::push_il_ldstr;
use crate::codegen::unit::push_il_drop_unit;
use crate::codegen::{gen_il_operand, gen_il_receiver};
use crate::error::{Result, e0000};
use crate::program::Program;
use crate::program::function::Closure;
use crate::program::library::member::Constant;
use crate::program::object::Object;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{Access, Node, PathValue};
use crate::syntax::token::Token;

/// スタックにある`ty`型の値が参照の場合は、参照先の値に置き換える。値の型を返す
pub fn push_il_deref(p: &Program, ty: &Type) -> Type {
    let mut ty = ty.clone();
    while let Type::Ptr(target) = ty {
        ty = target.get_type();
        push_il_load_indirect(p, &ty);
    }
    ty
}

/// スタックにあるアドレスから、`ty`型の値を取り出す
pub fn push_il_load_indirect(p: &Program, ty: &Type) {
    p.push_il_text(match ty {
        Type::Ptr(_) => "ldind.i".to_string(),
        ty => format!("ldobj {}", ty.to_ilstr()),
    });
}

/// スタックにあるアドレスに、`ty`型の値を入れる
pub(super) fn push_il_store_indirect(p: &Program, ty: &Type) {
    p.push_il_text(match ty {
        Type::Ptr(_) => "stind.i".to_string(),
        ty => format!("stobj {}", ty.to_ilstr()),
    });
}

/// 宣言した変数を使えるようにする
fn push_il_declare(p: &Program, obj: &Object) {
    if obj.cell.is_some() {
        // 実行するたびに新しい変数になる。ループの中で作ったクロージャは、それぞれ別の変数を参照する
        p.push_il_text(format!(
            "newobj instance void {}::.ctor()",
            obj.ty.get_type().to_il_cell()
        ));
        p.push_il_text(format!("stloc {}", obj.offset));
    }
}

/// 変数を宣言して、`push_value`が積む値を入れる
pub fn push_il_bind(p: &Program, obj: &Object, push_value: impl FnOnce()) {
    push_il_declare(p, obj);
    if obj.cell.is_some() {
        push_il_load_cell(p, obj);
    }
    push_value();
    push_il_store(p, obj);
}

pub(super) fn gen_il_let(
    token: &[Token],
    p: &Program,
    obj: &Object,
    init: Option<Box<Node>>,
) -> Result<RRType> {
    push_il_declare(p, obj);
    let Some(init) = init else {
        return Ok(RRType::new(Type::Unit));
    };
    Ok(gen_il_store(token, p, obj, *init)?.without_value())
}

/// 変数に`value`の値を入れる。`value`の型を返す
pub(super) fn gen_il_store(
    token: &[Token],
    p: &Program,
    obj: &Object,
    value: Node,
) -> Result<Type> {
    let is_shared = obj.cell.is_some();
    if is_shared {
        push_il_load_cell(p, obj);
    }
    let ty = gen_il_operand(value, p, is_shared as usize)?;
    check_type(p.at(token), &obj.ty.get_type(), &ty.get_type());
    push_il_store(p, obj);
    Ok(ty.get_type())
}

/// スタックにある値を変数に入れる。クロージャが参照する変数の場合は、値の下に`cell`を積んでおく必要がある
fn push_il_store(p: &Program, obj: &Object) {
    if obj.cell.is_some() {
        p.push_il_text(format!(
            "stfld !0 {}::'value'",
            obj.ty.get_type().to_il_cell()
        ));
    } else {
        p.push_il_text(format!(
            "{} {}",
            if obj.is_param() { "starg" } else { "stloc" },
            obj.offset
        ));
    }
}

/// クロージャが参照する変数の、値が入っている`cell`
pub(super) fn push_il_load_cell(p: &Program, obj: &Object) {
    match &*p.current_closure.borrow() {
        Some(closure) if closure.captures(obj) => {
            p.push_il_text("ldarg.0");
            p.push_il_text(format!("ldfld {}", il_captured(closure, obj)));
        }
        _ => p.push_il_text(format!("ldloc {}", obj.offset)),
    }
}

/// `closure`のクラスにある、変数`obj`の`cell`を入れるフィールド
pub(super) fn il_captured(closure: &Closure, obj: &Object) -> String {
    let ty = closure.to_declared(&obj.ty).get_type();
    format!(
        "{} {}::'{}'",
        ty.to_il_cell(),
        closure.to_il_owner(),
        obj.capture_name()
    )
}

pub(super) fn gen_il_variable(p: &Program, access: Access, obj: &Object) -> RRType {
    if access == Access::Value && obj.ty.is_type(&Type::Unit) {
        return obj.ty.clone();
    }
    if obj.cell.is_some() {
        push_il_load_cell(p, obj);
        let inst = if access.needs_address(&obj.ty.get_type()) {
            "ldflda"
        } else {
            "ldfld"
        };
        p.push_il_text(format!(
            "{inst} !0 {}::'value'",
            obj.ty.get_type().to_il_cell()
        ));
    } else if obj.is_param() && obj.is_self() && p.takes_self_value.get() {
        p.push_il_text("ldarga 0");
    } else if access.needs_address(&obj.ty.get_type()) {
        p.push_il_text(format!(
            "{} {}",
            if obj.is_param() { "ldarga" } else { "ldloca" },
            obj.offset
        ));
    } else {
        p.push_il_text(format!(
            "{} {}",
            if obj.is_param() { "ldarg" } else { "ldloc" },
            obj.offset
        ));
    }
    obj.ty.clone()
}

/// `expr[idx]`の値かアドレスを積む
pub(super) fn gen_il_array_ref(
    p: &Program,
    access: Access,
    expr: Node,
    idx: Node,
) -> Result<RRType> {
    let vec_ty = gen_il_receiver(expr, p)?;
    gen_il_operand(idx, p, 1)?;
    let Type::Vec(ty) = &vec_ty else {
        unreachable!()
    };
    let is_address = access.needs_address(&ty.get_type());
    push_il_element(p, &vec_ty, is_address);
    if !is_address {
        push_il_drop_unit(p, ty);
    }
    Ok(ty.clone())
}

/// スタックにある`Vec`と番号を、その要素の値かアドレスに置き換える
pub fn push_il_element(p: &Program, vec_ty: &Type, is_address: bool) {
    p.push_il_text(if is_address {
        let params = "class [System.Collections]System.Collections.Generic.List`1<!!0>, int32";
        format!(
            "call !!0& [adelie_std]std::'element'<{}>({params})",
            vec_ty.type_args()[0].to_ilstr()
        )
    } else {
        format!("call instance !0 {}::get_Item(int32)", vec_ty.to_ilstr())
    });
}

/// `expr[idx]`に`value`の値を入れる
pub(super) fn gen_il_store_element(
    token: &[Token],
    p: &Program,
    expr: Node,
    idx: Node,
    value: Node,
) -> Result<()> {
    let vec_ty = gen_il_receiver(expr, p)?;
    gen_il_operand(idx, p, 1)?;
    let ty = gen_il_operand(value, p, 2)?;
    let Type::Vec(elem_ty) = &vec_ty else {
        unreachable!()
    };
    check_type(p.at(token), &elem_ty.get_type(), &ty.get_type());
    p.push_il_text(format!(
        "call instance void {}::set_Item(int32, !0)",
        vec_ty.to_ilstr()
    ));
    Ok(())
}

pub(super) fn gen_il_path(token: &[Token], p: &Program, value: PathValue) -> Result<RRType> {
    match value {
        PathValue::Variant(ed, field) => {
            p.push_il_text(format!(
                "{} {}",
                if ed.is_long { "ldc.i8" } else { "ldc.i4" },
                field.value
            ));
            Ok(RRType::new(ed.ty()))
        }
        PathValue::Constructor(constructor) => gen_il_call(token, p, constructor, vec![]),
        PathValue::StaticField(field) => {
            if field.owner.has_unknown() {
                e0000(
                    p.at(token),
                    &format!(
                        "type annotations needed for the generic arguments of `{}`",
                        field.owner
                    ),
                );
                return Err(());
            }
            match &field.constant {
                Some(Constant::I32(value)) => p.push_il_text(format!("ldc.i4 {value}")),
                Some(Constant::I64(value)) => p.push_il_text(format!("ldc.i8 {value}")),
                // `NaN`なども表せるように、ビット列で書く
                Some(Constant::F32(value)) => {
                    p.push_il_text(format!("ldc.r4 float32(0x{:08X})", value.to_bits()))
                }
                Some(Constant::F64(value)) => {
                    p.push_il_text(format!("ldc.r8 float64(0x{:016X})", value.to_bits()))
                }
                Some(Constant::String(value)) => push_il_ldstr(p, value),
                None => p.push_il_text(format!(
                    "ldsfld {} {}::'{}'",
                    field.declared.to_ilstr(),
                    field.owner.to_il_owner(),
                    field.name
                )),
            }
            push_il_drop_unit(p, &field.ty);
            Ok(field.ty)
        }
        PathValue::Function(mut callee, ty) => {
            check_callee(p.at(token), p, &mut callee)?;
            // `self`を受け取らない関数の場合は、インスタンスの代わりに`null`を渡す
            p.push_il_text("ldnull");
            push_il_static(p, "ldftn", &callee);
            push_il_new_delegate(
                p.at(token),
                p,
                &ty.get_type(),
                &callee.rettype.get_type(),
                callee.returns_value(),
            )?;
            Ok(ty)
        }
    }
}
