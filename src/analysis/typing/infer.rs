//! 型推論

use crate::analysis::typing::closure::{
    check_callable, delegate_signature, infer_body, infer_closures, infer_default_delegate,
    infer_delegate, takes_same,
};
use crate::error::{Location, Result, e0000};
use crate::program::callee::Callee;
use crate::program::function::Function;
use crate::program::types::{Float, Numeric, RRType, Type, TypeArgs};
use crate::program::{Declaration, Program};

/// 型推論。`target`の型が決まっていない場合は、`source`と同じ型にする
pub fn type_inference(p: &Program, source: &RRType, target: &RRType) {
    match (&source.get_type(), &target.get_type()) {
        // ライブラリの関数の`System.Action`は、プログラムでは`fn`型になる
        (Type::Action(params), _) => type_inference(
            p,
            &RRType::new(Type::Fn(params.clone(), RRType::new(Type::Unit))),
            target,
        ),
        (_, Type::Action(params)) => type_inference(
            p,
            source,
            &RRType::new(Type::Fn(params.clone(), RRType::new(Type::Unit))),
        ),
        (Type::Never, _) => (),
        (_, Type::Unknown)
        | (Type::Numeric(..), Type::Numeric(Numeric::Integer))
        | (Type::Float(..), Type::Float(Float::F)) => {
            // `v.push(v)`のように、自分自身を含む型は作れない
            if !source.contains(target) {
                target.set_same(source);
            }
        }
        (Type::Unknown, _) => (),
        (Type::Closure(lparams, lret), Type::Closure(rparams, rret)) => {
            if lparams.len() == rparams.len() {
                lparams
                    .iter()
                    .zip(rparams)
                    .for_each(|(l, r)| type_inference_both(p, l, r));
                infer_rettype(p, lret, rret);
                infer_rettype(p, rret, lret);
                // 型が合わない場合は、別の型のままにして、`gen_il`でエラーにする
                if lparams == rparams && lret == rret {
                    target.set_same(source);
                }
                infer_closures(p);
            }
        }
        (_, Type::Closure(params, rettype)) => infer_delegate(p, source, target, params, rettype),
        (Type::Fn(lparams, lret), Type::Fn(rparams, rret)) if lparams.len() == rparams.len() => {
            lparams
                .iter()
                .zip(rparams)
                .chain([(lret, rret)])
                .for_each(|(l, r)| type_inference(p, l, r));
        }
        (Type::Tuple(l), Type::Tuple(r)) if l.len() == r.len() => {
            l.iter().zip(r).for_each(|(l, r)| type_inference(p, l, r));
        }
        (Type::Box(l), Type::Box(r))
        | (Type::Owned(l), Type::Owned(r))
        | (Type::Vec(l), Type::Vec(r))
        | (Type::ForeignArray(l), Type::Vec(r))
        | (Type::Vec(l), Type::ForeignArray(r))
        | (Type::Array(l, _), Type::Array(r, _) | Type::ForeignArray(r))
        | (Type::ForeignArray(l), Type::Array(r, _))
        | (Type::Ptr(_, l), Type::Ptr(_, r)) => type_inference(p, l, r),
        // `Vec`と配列は、参照のまま`IEnumerable<T>`などとして渡せる
        (Type::Class(..) | Type::ForeignArray(_), Type::Ptr(_, r))
            if r.get_type().element().is_some() =>
        {
            type_inference(p, source, r)
        }
        (Type::Ptr(_, l), Type::Class(..) | Type::ForeignArray(_))
            if l.get_type().element().is_some() =>
        {
            type_inference(p, l, target)
        }
        (l, r)
            if [l, r]
                .iter()
                .any(|ty| matches!(ty, Type::Class(.., args) if !args.is_empty())) =>
        {
            common_args(p, l, r)
                .iter()
                .for_each(|(l, r)| type_inference(p, l, r));
        }
        _ => (), // Do nothing
    }
}

/// 同じジェネリックな型か、片方がもう片方を継承している場合の、対応する型引数の組
fn common_args(p: &Program, l: &Type, r: &Type) -> Vec<(RRType, RRType)> {
    let zip = |l: Vec<RRType>, r: Vec<RRType>| l.into_iter().zip(r).collect();
    if l.is_same_definition(r) {
        return zip(l.type_args(), r.type_args());
    }
    let Ok(library) = (if l.is_foreign() && r.is_foreign() {
        p.library()
    } else {
        Err("")
    }) else {
        return vec![];
    };
    if let Some(args) = library.args_as(l, r) {
        zip(args, r.type_args())
    } else if let Some(args) = library.args_as(r, l) {
        zip(l.type_args(), args)
    } else {
        vec![]
    }
}

/// 両方の型を、お互いから推論する
pub fn type_inference_both(p: &Program, l: &RRType, r: &RRType) {
    type_inference(p, l, r);
    type_inference(p, r, l);
}

/// クロージャの戻り値の型を、`expect`から推論する。戻らないクロージャは、どの型を返す場所にも入れられる
pub(super) fn infer_rettype(p: &Program, expect: &RRType, rettype: &RRType) {
    if rettype.get_type() != Type::Never {
        type_inference_both(p, expect, rettype);
    } else if !expect.contains(rettype) {
        rettype.set_same(expect);
    }
}

/// 初期値の式が`return`などで終わり、別の値を入れることもない変数の型を、`!`にする
pub(super) fn infer_never(p: &Program, ty: &RRType) {
    let is_unknown = ty.get_type() == Type::Unknown;
    if is_unknown
        && p.declared
            .borrow()
            .iter()
            .any(|other| other.diverges && other.obj.borrow().ty.contains(ty))
    {
        ty.set_type(Type::Never);
    }
}

/// 関数と、その中のクロージャの型検査をする
pub fn infer_function(p: &Program, func: &Function) -> Result<()> {
    let err_count = p.errors.borrow().err_count();
    infer_body(p, func)?;
    for Declaration { obj, .. } in &*p.declared.borrow() {
        infer_never(p, &obj.borrow().ty);
    }
    // 後から型が決まった仮引数もある
    infer_closures(p);
    if p.errors.borrow().err_count() - err_count > p.closure_errors.get() {
        // 型が決まらないのは、報告したエラーが原因かもしれない
        return Err(());
    }
    p.projections
        .borrow()
        .iter()
        .for_each(|callee| infer_assoc_types(p, callee));
    infer_closures(p);
    // デリゲートの型が決まらなかったもの。型を決めると、その中にあるクロージャが見つかることもある
    let next = || {
        p.callables
            .borrow()
            .iter()
            .find(|callable| matches!(callable.ty.get_type(), Type::Closure(..)))
            .cloned()
    };
    while let Some(callable) = next() {
        infer_default_delegate(p, &callable.ty)?;
    }
    p.callables
        .borrow()
        .iter()
        .try_for_each(|callable| check_callable(p, callable))
}

/// `from`型の値を`to`型の引数に渡せる場合は、変換の大きさを返す
pub(super) fn conversion(p: &Program, from: &Type, to: &Type) -> Option<usize> {
    let Type::Closure(params, rettype) = from else {
        return p.conversion(from, to);
    };
    let expect = match delegate_signature(p, to) {
        Ok(expect) => expect,
        Err(None) => return p.conversion(&Type::Fn(params.clone(), rettype.clone()), to),
        Err(Some(_)) => return None,
    };
    let (rettype, expect_ret) = (rettype.get_type(), expect.rettype.get_type());
    if !takes_same(&expect.params, params)
        || !rettype.may_equal(&expect_ret) && rettype != Type::Never
    {
        return None;
    }
    Some(p.conversion(&rettype, &expect_ret).unwrap_or(0))
}

/// `expect`型を返すデリゲートのクロージャが、`actual`型を返してもよいか。`Box<T>`は、.NETでは`System.Object`を継承したクラスになる
pub fn returns_same(expect: &Type, actual: &Type) -> bool {
    actual.may_equal(expect) || matches!(actual, Type::Box(_)) && expect.is_object()
}

/// `callee`の条件に関連型がある場合は、推論する。型引数がまだ決まっていない場合は、関数の最後で、もう1度推論する
pub fn push_projection(p: &Program, callee: &Callee) {
    if callee
        .declared
        .as_ref()
        .is_some_and(|declared| declared.bounds.iter().any(|bound| !bound.assoc.is_empty()))
    {
        infer_assoc_types(p, callee);
        p.projections.borrow_mut().push(callee.clone());
    }
}

/// `I: Iterator`の`I::Item`のような関連型を、`I`の型の`impl`から決める
pub fn infer_assoc_types(p: &Program, callee: &Callee) {
    let Some(declared) = &callee.declared else {
        return;
    };
    let of_type = callee
        .owner
        .as_ref()
        .map(|owner| owner.type_args())
        .unwrap_or_default();
    let args = TypeArgs {
        of_type: &of_type,
        of_method: &callee.type_args,
    };
    for bound in declared
        .bounds
        .iter()
        .filter(|bound| !bound.assoc.is_empty())
    {
        let (ty, of_trait) = (bound.ty.substitute(args), bound.of_trait.get_type());
        // リテラルの型によって、関連型が変わることもある
        let default = match ty.get_type() {
            Type::Numeric(Numeric::Integer) => Some(Type::Numeric(Numeric::I32)),
            Type::Float(Float::F) => Some(Type::Float(Float::F64)),
            _ => None,
        };
        if let Some(default) = default {
            type_inference(
                p,
                &RRType::new(p.literal_type(&ty.get_type(), &of_trait).unwrap_or(default)),
                &ty,
            );
        }
        for ((_, expect), actual) in bound.assoc.iter().zip(
            p.infer_assoc_types(&ty.get_type(), &of_trait)
                .unwrap_or_default(),
        ) {
            type_inference_both(p, &expect.substitute(args), &actual);
        }
    }
}

/// `ty`型の値が指す先の型
/// 型によって意味が変わる式では、その値の型が決まっていなければならない
pub fn check_known(at: Location, ty: &Type) -> Result<()> {
    if *ty != Type::Unknown {
        return Ok(());
    }
    e0000(at, "type annotations needed");
    at.help("the type of this value must be known at this point");
    Err(())
}
