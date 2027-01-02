//! 1回だけ作って使い回すデリゲート。
//!
//! 変数を参照しないクロージャや、関数の名前から作ったデリゲートは、いつ作っても同じ動作をする。
//! 式を通るたびに作ると、ループの中では特に遅くなるので、最初に作ったものを静的なフィールドに保存する

use crate::codegen::il::{IlClass, IlClassKind};
use crate::codegen::inst::{IlField, Inst};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::function::Closure;
use crate::program::il_types::SHARED_DELEGATE;
use crate::program::types::Type;
use std::collections::BTreeMap;

/// 関数の名前から作ったデリゲート。作る命令から、フィールドの番号と型を調べる
pub type SharedFns = BTreeMap<String, (usize, String)>;

/// `create`で作るデリゲートを、`field`に保存して積む。保存したものがある場合は、それを積む
fn push_il_shared(p: &Program, field: IlField, create: &[Inst]) {
    let created = format!("IL_created{}", crate::seq!());
    p.push_il_insts(&[
        Inst::Ldsfld(field.clone()),
        Inst::Dup,
        Inst::Brtrue(created.clone()),
        Inst::Pop,
    ]);
    p.push_il_insts(create);
    // 2つのスレッドで同時に作っても、どちらも同じ動作をするので、どちらが残ってもよい
    p.push_il_insts(&[Inst::Dup, Inst::Stsfld(field), Inst::Label(created)]);
}

/// 変数を参照しない`closure`のデリゲートを、`create`で1回だけ作って積む
pub(super) fn push_il_shared_closure(p: &Program, closure: &Closure, create: &[Inst]) {
    let field = IlField {
        ty: closure.to_declared(&closure.ty).get_type().to_ilstr(),
        owner: closure.to_il_owner(),
        name: SHARED_DELEGATE.to_string(),
    };
    push_il_shared(p, field, create);
}

/// 関数`callee`から作る`ty`型のデリゲートを、`create`で1回だけ作って積む。
/// 呼び出す関数が型引数で変わる場合と、呼び出した場所を渡す場合は、使い回さない
pub(super) fn push_il_shared_fn(p: &Program, callee: &Callee, ty: &Type, create: &[Inst]) {
    let args = callee.type_args.iter().chain(&callee.witnesses);
    let is_generic = ty.uses_any_param()
        || callee.owner.as_ref().is_some_and(Type::uses_any_param)
        || args.into_iter().any(|arg| arg.get_type().uses_any_param());
    if is_generic || callee.takes_location {
        return p.push_il_insts(create);
    }
    let key = create.iter().map(|inst| format!("{inst}\n")).collect();
    let mut shared = p.shared_fns.borrow_mut();
    let next = shared.len();
    let (index, ty) = shared.entry(key).or_insert_with(|| (next, ty.to_ilstr()));
    let field = IlField {
        ty: ty.clone(),
        owner: format!("'{SHARED_DELEGATE}'"),
        name: index.to_string(),
    };
    push_il_shared(p, field, create);
}

/// `push_il_shared_fn`で作ったデリゲートを入れるクラス
pub(super) fn gen_shared_fns(shared: &SharedFns) -> IlClass {
    let field = |(index, ty): &(usize, String)| format!(".field assembly static {ty} '{index}'");
    IlClass {
        name: SHARED_DELEGATE.to_string(),
        generics: vec![],
        kind: IlClassKind::Static,
        interfaces: vec![],
        fields: shared.values().map(field).collect(),
        funcs: vec![],
        glue: vec![],
    }
}
