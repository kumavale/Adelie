//! `for`文の型検査。値の取り出し方は、`codegen/for_loop.rs`で説明している

use crate::analysis::typing::infer::{
    check_known, infer_assoc_types, push_projection, type_inference_both,
};
use crate::analysis::typing::pattern::typing_pattern;
use crate::analysis::typing::value::range_callee;
use crate::analysis::typing::{declare_matched, declare_temporary, typing};
use crate::error::{Code, Result, report_error};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::object::SymbolTable;
use crate::program::traits::StdTrait;
use crate::program::traits::search::Unsatisfied;
use crate::program::types::{Numeric, RRType, RefKind, Type};
use crate::standard::is_std;
use crate::syntax::ast::{Access, Node, NodeKind};
use crate::syntax::pattern::{Arm, PatternKind};
use crate::syntax::token::Token;
use std::cell::RefCell;

pub fn typing_for(st: &RefCell<SymbolTable>, p: &Program, iter: Node, arm: Arm) -> Result<RRType> {
    let (ty, is_address) = typing_iter(st, p, iter)?;
    st.borrow_mut().enter_scope();
    typing_pattern(p, st, &arm.pattern, &ty, None)?;
    if let PatternKind::Variable(obj) = &arm.pattern.kind
        && is_address
    {
        obj.borrow_mut().is_address = true;
    }
    typing(arm.body, st, p, Access::Value)?;
    st.borrow_mut().leave_scope();
    Ok(if ty.get_type() == Type::Never {
        ty
    } else {
        RRType::new(Type::Unit)
    })
}

/// 繰り返す値の型検査。1回ごとの値の型と、値の代わりに参照先のアドレスを使うか(`Object::is_address`)を返す
fn typing_iter(st: &RefCell<SymbolTable>, p: &Program, iter: Node) -> Result<(RRType, bool)> {
    let declare = |ty: &RRType| declare_temporary(st, p.next_temporary(), ty);
    let index_ty = RRType::new(Type::Numeric(Numeric::I32));
    let token = iter.token;
    let ty = if let NodeKind::Range {
        begin,
        end,
        is_inclusive,
        callee,
    } = iter.kind
    {
        let begin_ty = typing(*begin, st, p, Access::Value)?;
        declare(&begin_ty);
        let end_ty = typing(*end, st, p, Access::Value)?;
        declare(&end_ty);
        type_inference_both(p, &begin_ty, &end_ty);
        let ty = begin_ty.get_type();
        if end_ty.get_type() == Type::Never {
            return Ok((end_ty, false));
        }
        if matches!(ty, Type::Numeric(_) | Type::Char) || !p.implements(&ty, StdTrait::Step) {
            return Ok((begin_ty, false));
        }
        // 型引数などの場合は、範囲の値を作って繰り返す
        let range = range_callee(p, begin_ty, is_inclusive);
        callee.borrow_mut().insert(range).result_type()
    } else {
        typing(iter, st, p, Access::Value)?
    };
    let item_ty = match ty.get_type().auto_deref() {
        Type::Never => return Ok((ty, false)),
        Type::Vec(item_ty) | Type::Array(item_ty, _) => match ty.get_type().ref_kind() {
            Some(kind) => RRType::new(Type::Ptr(kind, item_ty)),
            None => item_ty,
        },
        other => {
            check_known(p.at(token), &other)?;
            if !matches!(ty.get_type(), Type::Ptr(..))
                && p.may_implement(&other, &StdTrait::Iterator.ty())
            {
                let next = iterator_next(p, &other);
                push_projection(p, &next);
                let item_ty = next.result_type().get_type().type_args()[0].clone();
                [&ty, &next.result_type(), &item_ty]
                    .into_iter()
                    .for_each(declare);
                return Ok((item_ty, false));
            }
            if p.may_implement(&other, &StdTrait::Collection.ty()) {
                match ty.get_type() {
                    Type::Ptr(RefKind::Shared, _) => {
                        let item_ty = collection_fn(p, &other, "at").result_type();
                        // `&&map`の場合は、内側の参照を使う
                        let mut items_ty = ty;
                        while let Type::Ptr(_, target) = items_ty.get_type()
                            && matches!(target.get_type(), Type::Ptr(..))
                        {
                            items_ty = target;
                        }
                        [&items_ty, &index_ty, &item_ty]
                            .into_iter()
                            .for_each(declare);
                        return Ok((item_ty, false));
                    }
                    Type::Ptr(RefKind::Mut, _) => {}
                    _ => {
                        let items_ty = collection_fn(p, &other, "into_items").result_type();
                        let next = iterator_next(p, &items_ty.get_type());
                        let item_ty = next.result_type().get_type().type_args()[0].clone();
                        [&items_ty, &next.result_type(), &item_ty]
                            .into_iter()
                            .for_each(declare);
                        return Ok((item_ty, false));
                    }
                }
            }
            if let Some(enumeration) = Enumeration::new(p, token, &other.into_shared()) {
                let enumeration = enumeration?;
                declare(&enumeration.start.rettype);
                declare(&enumeration.item_ty());
                return Ok((enumeration.item_ty(), false));
            }
            report_iter(p, token, &ty.get_type());
            return Err(());
        }
    };
    let is_address = ty.get_type().ref_kind() == Some(RefKind::Shared);
    declare(&ty.auto_deref());
    declare(&index_ty);

    declare_matched(st, p.next_temporary(), &item_ty, is_address);
    Ok((item_ty, is_address))
}

/// `Iterator`を実装している`ty`型の`next`
pub fn iterator_next(p: &Program, ty: &Type) -> Callee {
    trait_fn(p, StdTrait::Iterator, "next", ty)
}

/// `library/std/slice.ad`の`Collection`を実装している`ty`型の、`name`という名前の関数
pub fn collection_fn(p: &Program, ty: &Type, name: &str) -> Callee {
    trait_fn(p, StdTrait::Collection, name, ty)
}

fn trait_fn(p: &Program, of_trait: StdTrait, name: &str, ty: &Type) -> Callee {
    let tr = p.find_trait(&of_trait.ty()).unwrap();
    let func = tr.find_fn(name).unwrap();
    let callee = Callee::of_trait(tr.ty(), &func, RRType::new(ty.clone()));
    infer_assoc_types(p, &callee);
    callee
}

/// .NETのコレクションから、値を1つずつ取り出す関数
pub struct Enumeration {
    /// `IEnumerable<T>`の`GetEnumerator`
    pub start: Callee,
    /// `IEnumerator<T>`の`get_Current`
    pub current: Callee,
}

impl Enumeration {
    /// `ty`型の値が`IEnumerable<T>`を実装していない場合は`None`
    pub fn new(p: &Program, token: &[Token], ty: &Type) -> Option<Result<Self>> {
        let library = p
            .library()
            .ok()
            .filter(|_| ty.is_foreign() && *ty != Type::String)?;
        let mut enumerables = library.enumerables(ty);
        if enumerables.len() > 1 {
            let list = enumerables
                .iter()
                .map(|ty| format!("`{ty}`"))
                .collect::<Vec<_>>()
                .join(", ");
            report_error(
                p.at(token),
                Code::UnknownType,
                &format!("cannot decide the type of the items, because `{ty}` implements {list}"),
            );
            p.at(token)
                .help("convert the value to one of them with `as`");
            return Some(Err(()));
        }
        let enumerable = enumerables.pop()?;
        if enumerable.has_unknown() && !ty.has_unknown() {
            report_error(
                p.at(token),
                Code::NotSupportedYet,
                &format!(
                    "cannot iterate over a value of type `{ty}`, because the type of its items is not supported yet"
                ),
            );
            return Some(Err(()));
        }
        // 継承元のインターフェースにも同じ名前の関数があるが、継承先のものが先に並んでいる
        let find =
            |ty: &Type, name: &str| library.find_functions(ty, name).ok()?.into_iter().next();
        let start = find(&enumerable, "GetEnumerator")?;
        let current = find(&start.rettype.get_type(), "get_Current")?;
        Some(Ok(Enumeration { start, current }))
    }

    /// 取り出した値の型
    fn item_ty(&self) -> RRType {
        self.current.result_type()
    }
}

/// `for`で繰り返せない値を報告する
pub fn report_iter(p: &Program, token: &[Token], ty: &Type) {
    report_error(
        p.at(token),
        Code::NotIterable,
        &format!("cannot iterate over a value of type `{ty}`"),
    );
    let of_trait = StdTrait::Iterator.ty();
    let is_untyped = |ty: &Type| {
        ty.is_foreign()
            && p.library()
                .is_ok_and(|library| library.is_untyped_enumerable(ty))
    };
    let help = match ty.clone().auto_deref() {
        Type::Numeric(_) => {
            let end = if let [token] = token { token.kind.to_string() } else { "n".to_string() };
            format!("use a range: `0..<{end}`")
        }
        Type::String => "use `.chars()` to iterate over the characters".to_string(),
        Type::Class(_, None, path, name, ..) if is_std(&path) && name == "Option" => "use `if let` to get the value".to_string(),
        inner if matches!(ty, Type::Ptr(RefKind::Mut, _)) && p.implements(&inner, StdTrait::Collection) => {
            "use `&` instead of `&mut`. To change the values, use the methods such as `modify`".to_string()
        }
        inner if matches!(ty, Type::Ptr(..)) && p.check_implemented(&inner, &of_trait).is_ok() => {
            "iterate over the value instead of the reference to it, or use `while let Some(x) = value.next()`".to_string()
        }
        ty if is_untyped(&ty) => {
            "the type of its items is unknown. Specify it with `System::Linq::Enumerable::Cast::<T>(..)`".to_string()
        }
        ty => {
            let suggest = |causes: Vec<Unsatisfied>| p.suggest_cause(&causes);
            let help = p.check_implemented(&ty, &of_trait).err().filter(|_| !ty.is_foreign()).and_then(suggest);
            help.unwrap_or_else(|| {
                "it must be a range, an array, `Vec`, or a value that implements `Iterator` or `System::Collections::Generic::IEnumerable`".to_string()
            })
        }
    };
    p.at(token).help(&help);
}
