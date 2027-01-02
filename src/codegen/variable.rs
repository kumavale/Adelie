//! 変数、参照、要素

use crate::codegen::builtin::push_il_location;
use crate::codegen::call::{gen_il_call, push_il_new_delegate, push_il_static};
use crate::codegen::check::{Discarded, check_callee, push_il_checked};
use crate::codegen::debug::push_il_declared;
use crate::codegen::downcast::{check_downcast_value, downcast_type};
use crate::codegen::drops::SlotId;
use crate::codegen::inst::{IlField, IlMethod, Inst};
use crate::codegen::reference::push_il_share;
use crate::codegen::shared::push_il_shared_fn;
use crate::codegen::unit::push_il_drop_unit;
use crate::codegen::{drops, gen_il, gen_il_operand, gen_il_receiver, gen_il_stacked};
use crate::error::{Code, Result, report_error};
use crate::program::Program;
use crate::program::class::EnumDef;
use crate::program::function::Closure;
use crate::program::il_types::il_type_args;
use crate::program::library::member::Constant;
use crate::program::object::{EnumObject, Object};
use crate::program::types::{RRType, RefKind, Type};
use crate::syntax::ast::{Access, Node, NodeKind, PathValue};
use crate::syntax::token::Token;

/// スタックにあるアドレスから、`ty`型の値を取り出す
pub fn push_il_load_indirect(p: &Program, ty: &Type) {
    p.push_il(match ty {
        ty if ty.is_il_reference() => Inst::LdindI,
        ty => Inst::Ldobj(ty.to_ilstr()),
    });
}

/// スタックにあるアドレスに、`ty`型の値を入れる命令
fn store_indirect(ty: &Type) -> Inst {
    match ty {
        ty if ty.is_il_reference() => Inst::StindI,
        ty => Inst::Stobj(ty.to_ilstr()),
    }
}

/// 代入の左辺が表す場所の、元の値の後始末をどのように行うか
pub(super) struct Target<'a> {
    /// 左辺の、ソースの中の場所
    token: &'a [Token],
    /// 変数の一部の値を、全体とは別に入れた場所
    slots: Vec<SlotId>,
    /// `a += b`のように、元の値を既に使っているか
    is_compound: bool,
}

impl<'a> Target<'a> {
    pub fn new(p: &Program, lhs: &Node<'a>, rhs: &Node) -> Self {
        // `a += b`は、`a = a + b`に置き換えている
        let is_compound = matches!(
            &rhs.kind,
            NodeKind::BinaryOp { lhs: old, .. } if std::ptr::eq(old.token, lhs.token)
        );
        Target {
            token: lhs.token,
            slots: drops::find_assigned(p, lhs),
            is_compound,
        }
    }

    /// スタックにある`ty`型の値のアドレスと、新しい値を使って、値を置き換える
    pub fn push_il_store(&self, p: &Program, ty: &Type) {
        let store = store_indirect(ty);
        if self.slots.is_empty() && !self.is_compound {
            return drops::push_il_replace(p, ty, store);
        }
        drops::push_il_assign(p, ty, &self.slots, || p.push_il(store));
    }
}

/// 宣言した変数を使えるようにする
fn push_il_declare(p: &Program, obj: &Object) {
    if obj.is_in_cell() {
        // 実行するたびに新しい変数になる。ループの中で作ったクロージャは、それぞれ別の変数を参照する
        p.push_il(Inst::Newobj(IlMethod::constructor(
            &obj.ty.get_type().to_il_cell(),
            &[],
        )));
        p.push_il(Inst::Stloc(obj.offset.to_string()));
    }
}

/// 変数を宣言して、`push_value`が積む値を入れる
pub fn push_il_bind(p: &Program, obj: &Object, push_value: impl FnOnce()) {
    push_il_declare(p, obj);
    if obj.is_in_cell() {
        push_il_load_captured(p, obj);
    }
    push_value();
    push_il_store(p, obj);
    push_il_declared(p, obj);
}

pub(super) fn gen_il_let(
    token: &[Token],
    p: &Program,
    obj: &Object,
    init: Option<Box<Node>>,
) -> Result<RRType> {
    push_il_declare(p, obj);
    let Some(init) = init else {
        drops::declare(p, obj);
        push_il_declared(p, obj);
        return Ok(RRType::new(Type::Unit));
    };
    let is_place = init.denotes_place();
    let access = if obj.is_ignored() && is_place {
        Access::Read
    } else {
        Access::Value
    };
    drops::extend_temporary(p, &init);
    if obj.holds_address() {
        let ty = gen_il(*init, p, Access::Reference)?;
        push_il_store(p, obj);
        push_il_declared(p, obj);
        return Ok(ty.get_type().without_value());
    }
    let discarded = obj.is_ignored().then(|| Discarded::new(p, &init));
    let ty = gen_il_new_value(token, p, obj, *init, access)?;
    if let Some(discarded) = discarded {
        discarded.check_result(&ty);
    }
    push_il_store(p, obj);
    push_il_declared(p, obj);
    if !obj.is_ignored() {
        drops::declare_owned(p, obj);
    } else if !is_place && !obj.is_captured() {
        // `let _ = f();`の値は、文の終わりで使い終わる
        drops::own_temporary(p, &obj.offset.to_string(), &ty, false);
    }
    Ok(ty.without_value())
}

/// 変数に入れる値を積む。値の型を返す
fn gen_il_new_value(
    token: &[Token],
    p: &Program,
    obj: &Object,
    value: Node,
    access: Access,
) -> Result<Type> {
    let is_shared = obj.is_in_cell();
    if is_shared {
        push_il_load_captured(p, obj);
    }
    let ty = gen_il_stacked(value, p, is_shared as usize, access)?;
    Ok(push_il_checked(
        p,
        token,
        &obj.ty.get_type(),
        &ty.get_type(),
    ))
}

/// 宣言した後の変数に、`value`の値を入れる
pub(super) fn gen_il_store(token: &[Token], p: &Program, obj: &Object, value: Node) -> Result<()> {
    let obj_ty = obj.ty.get_type();
    if drops::is_captured(p, obj) && drops::is_droppable(p, &obj_ty) {
        // 変数を宣言した関数とは違い、必ず値が入っている
        push_il_load_captured(p, obj);
        p.push_il(Inst::Ldflda(cell_value(obj)));
        let ty = gen_il_operand(value, p, 1)?;
        push_il_checked(p, token, &obj_ty, &ty.get_type());
        drops::push_il_replace(p, &obj_ty, store_indirect(&obj_ty));
        return Ok(());
    }
    gen_il_new_value(token, p, obj, value, Access::Value)?;
    let slots = drops::find_slots(p, obj, &[]);
    drops::push_il_assign(p, &obj_ty, &slots, || push_il_store(p, obj));
    Ok(())
}

/// スタックにある値を変数に入れる。クロージャが参照する変数の場合は、値の下に`cell`を積んでおく必要がある
fn push_il_store(p: &Program, obj: &Object) {
    if obj.is_in_cell() {
        p.push_il(Inst::Stfld(cell_value(obj)));
    } else if obj.is_param() {
        p.push_il(Inst::Starg(obj.offset));
    } else {
        p.push_il(Inst::Stloc(obj.offset.to_string()));
    }
}

/// クロージャが参照する変数の値を入れる、`cell`のフィールド
fn cell_value(obj: &Object) -> IlField {
    IlField {
        ty: "!0".to_string(),
        owner: obj.ty.get_type().to_il_cell(),
        name: "value".to_string(),
    }
}

/// クロージャが参照する変数の、値か、値が入っている`cell`
pub(super) fn push_il_load_captured(p: &Program, obj: &Object) {
    push_il_captured(p, obj, false);
}

/// クロージャが参照する変数の、値か`cell`が入っている場所から、その中身かアドレスを積む
fn push_il_captured(p: &Program, obj: &Object, is_address: bool) {
    match &*p.current_closure.borrow() {
        Some(closure) if closure.captures(obj) => {
            let field = il_captured(closure, obj);
            p.push_il(Inst::Ldarg(0));
            p.push_il(if is_address {
                Inst::Ldflda(field)
            } else {
                Inst::Ldfld(field)
            });
        }
        _ if is_address => p.push_il(Inst::Ldloca(obj.offset.to_string())),
        _ => p.push_il(Inst::Ldloc(obj.offset.to_string())),
    }
}

/// `closure`のクラスにある、変数`obj`の値か`cell`を入れるフィールド
pub(super) fn il_captured(closure: &Closure, obj: &Object) -> IlField {
    let ty = closure.to_declared(&obj.ty);
    IlField {
        ty: if obj.is_in_cell() {
            ty.get_type().to_il_cell()
        } else {
            ty.to_ilstr()
        },
        owner: closure.to_il_owner(),
        name: obj.capture_name(),
    }
}

/// `Object::holds_address`の変数に入っている、参照先のアドレスを積む
pub(super) fn push_il_variable_target(p: &Program, obj: &Object) {
    p.push_il(if obj.is_self() && p.takes_self_value.get() {
        Inst::Ldarga(0)
    } else if obj.is_param() {
        Inst::Ldarg(obj.offset)
    } else {
        Inst::Ldloc(obj.offset.to_string())
    });
}

pub(super) fn gen_il_variable(p: &Program, access: Access, obj: &Object) -> RRType {
    if access == Access::Value && obj.ty.is_type(&Type::Unit) {
        return obj.ty.clone();
    }
    if let Type::Ptr(RefKind::Shared, target) = obj.ty.get_type()
        && obj.holds_address()
    {
        push_il_variable_target(p, obj);
        push_il_share(p, &target.get_type());
        return obj.ty.clone();
    }
    let is_address = access.needs_address(&obj.ty.get_type());
    let is_param = obj.is_param();
    if obj.is_in_cell() {
        push_il_load_captured(p, obj);
        p.push_il(if is_address {
            Inst::Ldflda(cell_value(obj))
        } else {
            Inst::Ldfld(cell_value(obj))
        });
    } else if obj.is_captured() {
        push_il_captured(p, obj, is_address);
    } else if obj.holds_address() && !is_address {
        push_il_variable_target(p, obj);
    } else {
        p.push_il(match (is_param, is_address) {
            (true, true) => Inst::Ldarga(obj.offset),
            (true, false) => Inst::Ldarg(obj.offset),
            (false, true) => Inst::Ldloca(obj.offset.to_string()),
            (false, false) => Inst::Ldloc(obj.offset.to_string()),
        });
    }
    obj.ty.clone()
}

/// `expr[idx]`の値かアドレスを積む
pub(super) fn gen_il_array_ref(
    token: &[Token],
    p: &Program,
    access: Access,
    expr: Node,
    idx: Node,
) -> Result<RRType> {
    let is_literal = matches!(idx.kind, NodeKind::Integer { .. });
    let container = gen_il_receiver(expr, p)?;
    gen_il_operand(idx, p, 1)?;
    let ty = container.element().ok_or(())?;
    let is_address = access.needs_address(&ty.get_type());
    if is_literal && matches!(container, Type::Array(..)) {
        // 範囲の外の場合は、型検査でエラーになっている
        push_il_element(p, &container, is_address);
    } else {
        push_il_location(p, token);
        let (name, rettype) = if is_address {
            ("item_ref", "!!0&")
        } else {
            ("item", "!!0")
        };
        let items = il_items(&container);
        p.push_il(Inst::Call(IlMethod {
            type_args: il_type_args(std::slice::from_ref(&ty)),
            ..IlMethod::new(
                rettype,
                "[adelie_std]std",
                name,
                &[items, "int32", "string"],
            )
        }));
    }
    if !is_address {
        push_il_drop_unit(p, &ty);
    }
    Ok(ty)
}

/// 要素の型を`!!0`で表した、`Vec`か配列の`container`の、ILでの型
fn il_items(container: &Type) -> &'static str {
    match container {
        Type::Array(..) => "!!0[]",
        _ => "class [System.Collections]System.Collections.Generic.List`1<!!0>",
    }
}

/// スタックにある`Vec`か配列を、その長さに置き換える
pub fn push_il_len(p: &Program, container: &Type) {
    if matches!(container, Type::Array(..)) {
        return p.push_il_insts(&[Inst::Ldlen, Inst::ConvI4]);
    }
    p.push_il(Inst::Call(IlMethod::instance(
        "int32",
        &container.to_ilstr(),
        "get_Count",
        &[],
    )));
}

/// スタックにある`Vec`か配列と番号を、その要素の値かアドレスに置き換える。番号は、範囲の中になっていなければならない
pub fn push_il_element(p: &Program, container: &Type, is_address: bool) {
    p.push_il(match container {
        Type::Array(ty, _) if is_address => Inst::Ldelema(ty.to_ilstr()),
        Type::Array(ty, _) => Inst::Ldelem(ty.to_ilstr()),
        Type::Vec(ty) if is_address => Inst::Call(IlMethod {
            type_args: il_type_args(std::slice::from_ref(ty)),
            ..IlMethod::new(
                "!!0&",
                "[adelie_std]std",
                "element",
                &[il_items(container), "int32"],
            )
        }),
        vec_ty => Inst::Call(IlMethod::instance(
            "!0",
            &vec_ty.to_ilstr(),
            "get_Item",
            &["int32"],
        )),
    });
}

/// `expr[idx]`に`value`の値を入れる
pub(super) fn gen_il_store_element(
    token: &[Token],
    p: &Program,
    expr: Node,
    idx: Node,
    value: Node,
    target: &Target,
) -> Result<()> {
    let container = gen_il_receiver(expr, p)?;
    gen_il_operand(idx, p, 1)?;
    let ty = gen_il_operand(value, p, 2)?;
    let elem_ty = container.element().ok_or(())?;
    push_il_checked(p, token, &elem_ty.get_type(), &ty.get_type());
    if target.is_compound {
        // 元の値を使う時に、番号を調べている
        p.push_il(match &container {
            Type::Array(ty, _) => Inst::Stelem(ty.to_ilstr()),
            vec_ty => Inst::Call(IlMethod::instance(
                "void",
                &vec_ty.to_ilstr(),
                "set_Item",
                &["int32", "!0"],
            )),
        });
    } else {
        push_il_location(p, target.token);
        drops::push_il_replace_item(p, il_items(&container), &elem_ty.get_type());
    }
    Ok(())
}

/// フィールドのない`enum`の値を積む命令
pub(super) fn enum_value(p: &Program, ed: &EnumDef, field: &EnumObject) -> Inst {
    integer_inst(p, &ed.ty(), field.value.into())
}

/// ILで整数になる、`ty`型の値を積む命令。符号のない大きな値は、同じビットの負の数で書く
pub(super) fn integer_inst(p: &Program, ty: &Type, num: i128) -> Inst {
    let is_long = match ty {
        Type::Numeric(ty) => ty.is_long(),
        Type::Enum(..) => p.enum_repr(ty).is_long(),
        _ => false,
    };
    if is_long {
        Inst::LdcI8(num as i64)
    } else {
        Inst::LdcI4(num as i32)
    }
}

/// .NETの`const`のフィールドか、既定値の値を積む命令
pub(super) fn library_constant_inst(constant: &Constant) -> Inst {
    match constant {
        Constant::I32(value) => Inst::LdcI4(*value),
        Constant::I64(value) => Inst::LdcI8(*value),
        Constant::F32(value) => Inst::LdcR4(*value),
        Constant::F64(value) => Inst::LdcR8(*value),
        Constant::String(value) => Inst::Ldstr(value.clone()),
    }
}

pub(super) fn gen_il_path(token: &[Token], p: &Program, value: PathValue) -> Result<RRType> {
    match value {
        PathValue::Variant(ed, field) => {
            p.push_il(enum_value(p, &ed, &field));
            Ok(RRType::new(ed.ty()))
        }
        PathValue::Constructor(constructor) => gen_il_call(token, p, constructor, vec![]),
        PathValue::Constant(_) => unreachable!("`gen_il_constant`で処理している"),
        PathValue::StaticField(field) => {
            if field.owner.has_unknown() {
                report_error(
                    p.at(token),
                    Code::UnknownType,
                    &format!(
                        "type annotations needed for the generic arguments of `{}`",
                        field.owner
                    ),
                );
                return Err(());
            }
            p.push_il(match &field.constant {
                Some(constant) => library_constant_inst(constant),
                None => Inst::Ldsfld(IlField {
                    ty: field.declared.to_ilstr(),
                    owner: field.owner.to_il_owner(),
                    name: field.name.clone(),
                }),
            });
            push_il_drop_unit(p, &field.ty);
            Ok(field.ty)
        }
        PathValue::Function(mut callee, ty) => {
            check_callee(p.at(token), p, &mut callee)?;
            if let Some(ty) = downcast_type(&callee) {
                check_downcast_value(p.at(token), &ty)?;
            }
            let mut result = Ok(());
            let create = p.capture_il(|| {
                // `self`を受け取らない関数の場合は、インスタンスの代わりに`null`を渡す。
                // 呼び出した場所を受け取る関数の場合は、この場所が1つ目の引数になる
                if callee.takes_location {
                    push_il_location(p, token);
                } else {
                    p.push_il(Inst::Ldnull);
                }
                push_il_static(p, Inst::Ldftn, &callee);
                let rettype = callee.rettype.get_type();
                let returns_value = callee.returns_value();
                let at = p.at(token);
                result = push_il_new_delegate(at, p, &ty.get_type(), &rettype, returns_value);
            });
            result?;
            push_il_shared_fn(p, &callee, &ty.get_type(), &create);
            Ok(ty)
        }
    }
}
