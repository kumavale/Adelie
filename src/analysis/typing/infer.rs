//! 型推論

use crate::analysis::typing::closure::{
    check_callable, delegate_signature, find_sent_callable, infer_body, infer_closures,
    infer_default_delegate, infer_delegate, takes_same,
};
use crate::error::{Code, Location, Result, report_error};
use crate::program::callee::{Callee, Conversion, Projection};
use crate::program::function::Function;
use crate::program::member::Callable;
use crate::program::traits::{Bound, StdTrait};
use crate::program::types::{Float, FnKind, Numeric, RRType, Type, TypeArgs};
use crate::program::{Declaration, Program};
use std::cell::Cell;
use std::rc::Rc;

/// 1回の型推論で、継承関係を調べる回数の上限。
/// `class C : I<C>`と`C`のように、継承元の型引数を推論するために、同じことを推論する必要がある型もある
const MAX_INHERITANCE_STEPS: usize = 100;

/// 型推論。`target`の型が決まっていない場合は、`source`と同じ型にする
pub fn type_inference(p: &Program, source: &RRType, target: &RRType) {
    infer_within(p, source, target, &Cell::new(MAX_INHERITANCE_STEPS));
}

/// `rest`は、継承関係を調べる残りの回数
fn infer_within(p: &Program, source: &RRType, target: &RRType, rest: &Cell<usize>) {
    if source.is_same(target) && !source.with_type(|ty| matches!(ty, Type::Closure(..))) {
        return;
    }
    if let Some((l, r)) = slice_items(&source.get_type(), &target.get_type()) {
        return infer_within(p, &l, &r, rest);
    }
    match (&source.get_type(), &target.get_type()) {
        // ライブラリの関数の`System.Action`は、プログラムでは`fn`型になる
        (Type::Action(kind, params), _) => infer_within(
            p,
            &RRType::new(Type::Fn(*kind, params.clone(), RRType::new(Type::Unit))),
            target,
            rest,
        ),
        (_, Type::Action(kind, params)) => infer_within(
            p,
            source,
            &RRType::new(Type::Fn(*kind, params.clone(), RRType::new(Type::Unit))),
            rest,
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
        (Type::Fn(_, lparams, lret), Type::Fn(_, rparams, rret))
            if lparams.len() == rparams.len() =>
        {
            lparams
                .iter()
                .zip(rparams)
                .chain([(lret, rret)])
                .for_each(|(l, r)| infer_within(p, l, r, rest));
        }
        (Type::Tuple(l), Type::Tuple(r)) if l.len() == r.len() => {
            l.iter()
                .zip(r)
                .for_each(|(l, r)| infer_within(p, l, r, rest));
        }
        (Type::Box(l), Type::Box(r))
        | (Type::Owned(l), Type::Owned(r))
        | (Type::Vec(l), Type::Vec(r))
        | (Type::ForeignArray(l), Type::Vec(r))
        | (Type::Vec(l), Type::ForeignArray(r))
        | (Type::Array(l, _), Type::Array(r, _) | Type::ForeignArray(r))
        | (Type::ForeignArray(l), Type::Array(r, _))
        // `if b { &v } else { &[] }`のような分岐の値は、`&[T]`になる
        | (Type::Vec(l), Type::Array(r, _))
        | (Type::Array(l, _), Type::Vec(r))
        | (Type::Ptr(_, l), Type::Ptr(_, r)) => infer_within(p, l, r, rest),
        // `Vec`と配列は、参照のまま`IEnumerable<T>`などとして渡せる
        (Type::Class(..) | Type::ForeignArray(_), Type::Ptr(_, r))
            if r.get_type().element().is_some() =>
        {
            infer_within(p, source, r, rest)
        }
        (Type::Ptr(_, l), Type::Class(..) | Type::ForeignArray(_))
            if l.get_type().element().is_some() =>
        {
            infer_within(p, l, target, rest)
        }
        (Type::Dyn(l), Type::Dyn(r)) if l.is_same_definition(r) => {
            (l.args.iter())
                .zip(&r.args)
                .for_each(|(l, r)| infer_within(p, l, r, rest));
        }
        // `dyn Shape`に変換する値の型は、変わらない
        (l, r) if let Some((content, of)) = l.erased_as(r).or_else(|| r.erased_as(l)) => {
            if of.args.iter().any(|arg| arg.get_type().has_unknown()) {
                let assoc = p.infer_assoc_types(&RRType::new(content), &of.of_trait(), false);
                (of.assoc_types())
                    .zip(assoc.unwrap_or_default())
                    .for_each(|((_, expect), actual)| infer_within(p, &actual, expect, rest));
            }
        }
        (l, r)
            if [l, r]
                .iter()
                .any(|ty| matches!(ty, Type::Class(.., args) if !args.is_empty())) =>
        {
            let args = common_args(p, l, r, rest);
            if args.is_empty() {
                p.note_mismatch(source, target);
            }
            args.iter().for_each(|(l, r)| infer_within(p, l, r, rest));
        }
        _ => p.note_mismatch(source, target),
    }
}

/// 片方が`&[T]`で、もう片方が`&Vec<T>`や`&&[T]`などの場合の、対応する要素の型の組
fn slice_items(l: &Type, r: &Type) -> Option<(RRType, RRType)> {
    /// `&[T]`として使える参照の、`T`
    fn referred(ty: &Type) -> Option<RRType> {
        let Type::Ptr(_, target) = ty else {
            return None;
        };
        let target = target.get_type();
        let item = target.element().or_else(|| target.slice_item().cloned());
        item.or_else(|| referred(&target))
    }
    if let Some(item) = l.slice_item() {
        return Some((item.clone(), referred(r)?));
    }
    Some((referred(l)?, r.slice_item()?.clone()))
}

/// 同じジェネリックな型か、片方がもう片方を継承している場合の、対応する型引数の組
fn common_args(p: &Program, l: &Type, r: &Type, rest: &Cell<usize>) -> Vec<(RRType, RRType)> {
    let zip = |l: Vec<RRType>, r: Vec<RRType>| l.into_iter().zip(r).collect();
    if l.is_same_definition(r) {
        return zip(l.type_args(), r.type_args());
    }
    if !l.is_foreign() || !r.is_foreign() || rest.get() == 0 {
        return vec![];
    }
    rest.set(rest.get() - 1);
    let Ok(library) = p.library() else {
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

/// 型検査をした後の代入などで、大きくなりすぎた型がないかを調べる
fn check_sizes(p: &Program) -> Result<()> {
    let types = p.growing_types.borrow();
    match types.iter().find(|(ty, _)| ty.get_type().is_too_large()) {
        Some((_, token)) => {
            report_error(
                p.at(token),
                Code::LimitExceeded,
                "the type of this expression is too large",
            );
            Err(())
        }
        None => Ok(()),
    }
}

/// 関数と、その中のクロージャの型検査をする
pub fn infer_function(p: &Program, func: &Function) -> Result<()> {
    let err_count = p.errors.borrow().err_count();
    infer_body(p, func)?;
    check_sizes(p)?;
    for Declaration { obj, .. } in &*p.declared.borrow() {
        infer_never(p, &obj.borrow().ty);
    }
    // 後から型が決まった仮引数もある
    infer_closures(p);
    check_sizes(p)?;
    if p.errors.borrow().err_count() - err_count > p.closure_errors.get() {
        // 型が決まらないのは、報告したエラーが原因かもしれない
        return Err(());
    }
    infer_projections(p);
    infer_closures(p);
    // デリゲートの型が決まらなかったもの。型を決めると、その中にあるクロージャが見つかることもある
    let next = || {
        p.callables
            .borrow()
            .iter()
            .find(|callable| matches!(callable.ty.get_type(), Type::Closure(..)))
            .cloned()
    };
    loop {
        let (ty, kind) = if let Some(ty) = find_sent_callable(p) {
            (ty, FnKind::Send)
        } else if let Some(callable) = next() {
            (callable.ty, FnKind::Local)
        } else {
            break;
        };
        infer_default_delegate(p, &ty, kind)?;
    }
    check_sizes(p)?;
    p.callables
        .borrow()
        .iter()
        .try_for_each(|callable| check_callable(p, callable))
}

/// 誤りのある関数の、分かる部分の型を決める
pub fn infer_tolerantly(p: &Program, func: &Function) {
    let _ = infer_body(p, func);
    infer_closures(p);
    infer_projections(p);
    // 仮引数の型が決まらなかったものも、本体の中の、分かる部分の型を決める
    loop {
        infer_closures(p);
        let Some(closure) = p.pending_closures.borrow_mut().pop() else {
            break;
        };
        let _ = infer_body(p, &closure.func);
    }
    let callables = p.callables.borrow().clone();
    for Callable { ty, .. } in callables {
        if matches!(ty.get_type(), Type::Closure(..)) {
            let _ = infer_default_delegate(p, &ty, FnKind::Local);
        }
    }
}

/// `from`型の値を`to`型の引数に渡せる場合は、変換の大きさを返す
pub(super) fn conversion(p: &Program, from: &Type, to: &Type) -> Option<usize> {
    let Type::Closure(params, rettype) = from else {
        return p.conversion(from, to);
    };
    let expect = match delegate_signature(p, to) {
        Ok(expect) => expect,
        Err(None) => {
            let from = Type::Fn(FnKind::Send, params.clone(), rettype.clone());
            return p.conversion(&from, to);
        }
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

/// `callee`の条件に、関連型か型引数のあるトレイトがある場合は、推論する。型引数がまだ決まっていない場合は、
/// 型が必要になった時と、関数の最後に、もう1度推論する
pub fn push_projection(p: &Program, callee: &Callee) {
    if callee
        .declared
        .as_ref()
        .is_some_and(|declared| !declared.bounds.is_empty())
    {
        let is_decided = Cell::new(infer_assoc_types(p, callee));
        p.projections.borrow_mut().push(Rc::new(Projection {
            callee: callee.clone(),
            is_decided,
        }));
    }
}

/// 条件のある関数の呼び出しを、順番に`f`に渡す。`f`で推論した型によって、クロージャの中の呼び出しが増えることもある
fn for_each_projection(p: &Program, mut f: impl FnMut(&Projection)) {
    for i in 0.. {
        let Some(item) = p.projections.borrow().get(i).cloned() else {
            return;
        };
        f(&item);
    }
}

/// まだ決まっていない関連型を、もう1度推論する。新しく決まったものがあるかを返す
pub fn retry_projections(p: &Program) -> bool {
    let mut is_changed = false;
    for_each_projection(p, |Projection { callee, is_decided }| {
        if !is_decided.get() {
            is_decided.set(infer_assoc_types(p, callee));
            is_changed |= is_decided.get();
        }
    });
    for_each_conversion(p, |item| is_changed |= decide_conversion(p, item));
    is_changed
}

/// `?`で返すエラーのうち、変換するかどうかが決まっていないものを、順番に`f`に渡す
fn for_each_conversion(p: &Program, mut f: impl FnMut(&Conversion)) {
    for i in 0.. {
        let Some(item) = p.conversions.borrow().get(i).cloned() else {
            return;
        };
        if !item.is_decided.get() {
            f(&item);
        }
    }
}

/// `?`で返すエラーを、変換するかどうかを決める。型が決まっていない場合は、後でもう1度試す。決まったかを返す
pub(super) fn decide_conversion(p: &Program, conversion: &Conversion) -> bool {
    let Conversion {
        from,
        to,
        is_decided,
        callee,
    } = conversion;
    let (from_ty, to_ty) = (from.get_type(), to.get_type());
    if to_ty == Type::Unknown || from_ty != Type::Unknown && is_same_error(&from_ty, &to_ty) {
        type_inference_both(p, to, from);
    } else if from_ty.is_undecided() {
        return false;
    } else if let of_trait = StdTrait::From.with_args(vec![from.clone()])
        && p.check_implemented(&to_ty, &of_trait).is_ok()
    {
        let tr = p.find_trait(&of_trait).unwrap();
        let convert = Callee::of_actual_trait(&tr, &tr.functions[0], to, &of_trait);
        push_projection(p, &convert);
        callee.replace(Some(convert));
    }
    is_decided.set(true);
    true
}

/// `from`型のエラーを、変換せずに、`to`型のエラーとして返せるか
fn is_same_error(from: &Type, to: &Type) -> bool {
    to.may_equal(from) || to.accepts(from)
}

/// 関数の最後まで決まらなかった、`?`で返すエラーの1つを、関数のエラーと同じ型にする
fn settle_conversion(p: &Program) -> bool {
    let mut is_changed = false;
    for_each_conversion(p, |item| {
        if !is_changed {
            is_changed = true;
            if !decide_literals_in(&item.from) {
                type_inference_both(p, &item.to, &item.from);
                item.is_decided.set(true);
            }
        }
    });
    is_changed
}

/// 関数の最後で、まだ決まっていない型を、呼び出した関数の条件から決める
fn infer_projections(p: &Program) {
    for_each_projection(p, |item| infer_from_impls(p, &item.callee));
    // 1回ごとに、関連型の決まっていない関数か、型の決まっていないリテラルが減る
    while retry_projections(p) || decide_literals(p) || settle_conversion(p) {}
    // トレイトを実装していない場合は、`check_callee`で、呼び出した場所に報告する。
    // その前に、関連型が決まらないことを報告しないようにする
    for_each_projection(p, |item| {
        if item.is_decided.get() {
            return;
        }
        for_each_bound(&item.callee, |bound, args| {
            let ty = bound.ty.substitute(args).get_type();
            if !p.may_implement(&ty, &bound.of_trait.substitute(args).get_type()) {
                (bound.assoc.iter())
                    .map(|(_, assoc)| assoc.substitute(args))
                    .filter(|assoc| assoc.is_type(&Type::Unknown))
                    .for_each(|assoc| assoc.set_type(Type::Unit));
            }
        });
    });
}

/// `callee`の条件に当てはまる`impl`が1つしかない場合は、決まっていない型を、その`impl`から決める
fn infer_from_impls(p: &Program, callee: &Callee) {
    for_each_bound(callee, |bound, args| {
        let (ty, of_trait) = (
            bound.ty.substitute(args),
            bound.of_trait.substitute(args).get_type(),
        );
        if ty.get_type().is_undecided() || of_trait.is_undecided() {
            p.infer_assoc_types(&ty, &of_trait, true);
        }
    });
}

/// 関連型か、当てはまる`impl`が、リテラルの型によって変わる場合は、リテラルの型を`i32`か`f64`にする。
/// 新しく決まったものがあるかを返す
fn decide_literals(p: &Program) -> bool {
    let mut is_changed = false;
    for_each_projection(p, |item| {
        if !is_changed && !item.is_decided.get() {
            for_each_bound(&item.callee, |bound, args| {
                let of_trait = bound.of_trait.get_type();
                if !bound.assoc.is_empty() || !of_trait.type_args().is_empty() {
                    is_changed |= decide_literals_in(&bound.ty.substitute(args));
                }
                for arg in of_trait.type_args() {
                    is_changed |= decide_literals_in(&arg.substitute(args));
                }
            });
        }
    });
    is_changed
}

/// `ty`型に含まれる、リテラルの型を決める
fn decide_literals_in(ty: &RRType) -> bool {
    let default = match ty.get_type() {
        Type::Numeric(Numeric::Integer) => Type::Numeric(Numeric::I32),
        Type::Float(Float::F) => Type::Float(Float::F64),
        actual => {
            let contents = actual.contents().into_iter();
            return contents.fold(false, |is_changed, ty| decide_literals_in(ty) | is_changed);
        }
    };
    ty.set_type(default);
    true
}

/// `callee`の、それぞれの条件を`f`に渡す。条件に含まれる型引数は、`f`に渡す`TypeArgs`に置き換える
fn for_each_bound(callee: &Callee, mut f: impl FnMut(&Bound, TypeArgs)) {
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
    declared.bounds.iter().for_each(|bound| f(bound, args));
}

/// `I: Iterator`の`I::Item`のような関連型と、`T: Mul<U>`の`U`のようなトレイトの型引数を、`I`や`T`の型の`impl`から決める。
/// 全て決まったかを返す
pub fn infer_assoc_types(p: &Program, callee: &Callee) -> bool {
    let mut is_decided = true;
    for_each_bound(callee, |bound, args| {
        let of_trait = bound.of_trait.substitute(args).get_type();
        if bound.assoc.is_empty() && of_trait.type_args().is_empty() {
            return;
        }
        let ty = bound.ty.substitute(args);
        // リテラルの型によって、関連型が変わることもある
        let default = match ty.get_type() {
            Type::Numeric(Numeric::Integer) => Some(Type::Numeric(Numeric::I32)),
            Type::Float(Float::F) => Some(Type::Float(Float::F64)),
            _ => None,
        };
        if let Some(default) = default.filter(|_| !bound.assoc.is_empty()) {
            type_inference(
                p,
                &RRType::new(p.literal_type(&ty.get_type(), &of_trait).unwrap_or(default)),
                &ty,
            );
        }
        let assoc = p.infer_assoc_types(&ty, &of_trait, false);
        is_decided &= assoc.is_some() && !of_trait.is_undecided();
        for ((_, expect), actual) in bound.assoc.iter().zip(assoc.unwrap_or_default()) {
            type_inference_both(p, &expect.substitute(args), &actual);
            is_decided &= !actual.get_type().has_unknown();
        }
    });
    is_decided
}

/// `ty`型の値が指す先の型
/// 型によって意味が変わる式では、その値の型が決まっていなければならない
pub fn check_known(at: Location, ty: &Type) -> Result<()> {
    if *ty != Type::Unknown {
        return Ok(());
    }
    report_error(at, Code::UnknownType, "type annotations needed");
    at.help("the type of this value must be known at this point");
    Err(())
}
