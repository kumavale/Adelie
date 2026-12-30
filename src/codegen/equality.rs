//! `Eq`を自分で実装した型の、`Equals`と`GetHashCode`
//!
//! .NETのライブラリは、`Dictionary`のキーを探す時などに、この2つを使って値を比べる。
//! `#[derive(Eq)]`の場合は、フィールドを1つずつ比べるので、.NETの既定の動作と変わらない

use crate::codegen::call::{push_il_call_runtime, push_il_trait_fn};
use crate::codegen::il::{IlFunc, IlFuncKind};
use crate::codegen::inst::{IlMethod, Inst};
use crate::codegen::reference::{push_il_new_ref, push_il_share};
use crate::error::{Location, Result};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::class::Class;
use crate::program::traits::StdTrait;
use crate::program::types::{RRType, Type};
use crate::standard::is_std;

/// 比べる相手を入れる変数
const OTHER: &str = "other";

/// `cl`の、`Equals`と`GetHashCode`。`Eq`を自分で実装していない型の場合は空になる
pub fn gen_equality(p: &Program, cl: &Class) -> Vec<IlFunc> {
    let ty = cl.ty();
    let Some(im) = p.find_own_impl(&ty, StdTrait::Eq) else {
        return vec![];
    };
    let at = p.at(im.token);
    let (equals, hash) = if p.implements(&ty, StdTrait::Eq) {
        let mut result = Ok(());
        let equals = p.capture_il(|| result = push_il_equals(at, p, &ty));
        let hash = p.capture_il(|| result = result.and_then(|_| push_il_hash(at, p, &ty)));
        if result.is_err() {
            return vec![];
        }
        (equals, hash)
    } else if is_std(&cl.path) {
        return vec![];
    } else {
        // 型引数の`Eq`の実装は、.NETから呼び出される時には分からない。間違った結果になるよりは、例外にする
        let message = format!(
            ".NET cannot use the implementation of `Eq` for `{ty}`, because it depends on the type arguments"
        );
        let exception = "class [System.Runtime]System.NotSupportedException";
        let throw = vec![
            Inst::Ldstr(message),
            Inst::Newobj(IlMethod::constructor(exception, &["string"])),
            Inst::Throw,
        ];
        (throw.clone(), throw)
    };
    let locals = vec![format!("{} '{OTHER}'", ty.to_ilstr())];
    vec![
        gen_override("Equals", "bool", vec!["object".to_string()], locals, equals),
        gen_override("GetHashCode", "int32", vec![], vec![], hash),
    ]
}

/// `System.Object`の`name`メソッドの代わりになる関数
fn gen_override(
    name: &'static str,
    rettype: &str,
    params: Vec<String>,
    locals: Vec<String>,
    insts: Vec<Inst>,
) -> IlFunc {
    IlFunc {
        // 同じ名前の関数を、自分で宣言することもできる
        name: format!("<{name}>"),
        kind: IlFuncKind::Object(name),
        is_static: false,
        is_entrypoint: false,
        is_sta_thread: false,
        is_inline: false,
        generics: vec![],
        rettype: rettype.to_string(),
        params,
        locals,
        insts,
        slots: vec![],
    }
}

/// 同じ型の値の場合だけ、`eq`で比べる
fn push_il_equals(at: Location, p: &Program, ty: &Type) -> Result<()> {
    let end = "IL_other_type";
    p.push_il_insts(&[
        Inst::Ldarg(1),
        Inst::Isinst(ty.to_ilstr()),
        Inst::Brfalse(end.to_string()),
        Inst::Ldarg(1),
        Inst::UnboxAny(ty.to_ilstr()),
        Inst::Stloc(OTHER.to_string()),
        Inst::Ldarg(0),
        Inst::Ldloc(OTHER.to_string()),
    ]);
    push_il_new_ref(p, ty);
    let tr = p.find_trait(&StdTrait::Eq.ty()).unwrap();
    let callee = Callee::of_trait(tr.ty(), &tr.functions[0], RRType::new(ty.clone()));
    push_il_trait_fn(at, p, callee)?;
    p.push_il_insts(&[Inst::Ret, Inst::Label(end.to_string()), Inst::LdcI4(0)]);
    Ok(())
}

/// `Hash`を実装していない場合は、全ての値を同じハッシュにする。探すのは遅くなるが、結果は正しい
fn push_il_hash(at: Location, p: &Program, ty: &Type) -> Result<()> {
    if !p.implements(ty, StdTrait::Hash) {
        p.push_il(Inst::LdcI4(0));
        return Ok(());
    }
    p.push_il(Inst::Ldarg(0));
    push_il_share(p, ty);
    push_il_call_runtime(at, p, "hash::hash_of", &[ty])
}
