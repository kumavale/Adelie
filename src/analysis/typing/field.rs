//! 構造体と`enum`の値と、そのフィールド。`{ }`の中のフィールドは名前で対応させるので、順番は自由に書ける

use crate::analysis::typing::call::typing_args;
use crate::analysis::typing::infer::{check_known, type_inference, type_inference_both};
use crate::analysis::typing::method::typing_receiver;
use crate::analysis::typing::pattern::{check_delimiter, report_field_count};
use crate::analysis::typing::{typing, typing_into};
use crate::error::{
    Code, Location, Result, field_not_found, mismatched_types, missing_fields, private_item,
    report_error, type_not_found,
};
use crate::program::Program;
use crate::program::argument::Arrangement;
use crate::program::callee::{Callee, CalleeCell, Derefs};
use crate::program::class::Class;
use crate::program::names::{Context, Symbol};
use crate::program::object::{Object, SymbolTable};
use crate::program::resolve::suggest::NameUse;
use crate::program::resolve::{Def, NameKind};
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{Access, Args, FieldName, Node, Path, StructBase};
use crate::syntax::token::{Delimiter, Token};
use crate::utils::remove_seq;
use std::cell::RefCell;
use std::rc::Rc;

/// `def`の`enum`の値を作る関数。`delimiter`は、フィールドを囲んだ括弧
pub(super) fn find_constructor(
    at: Location,
    p: &Program,
    path: &Path,
    def: &Def,
    delimiter: Option<Delimiter>,
) -> Result<Callee> {
    let Def::Constructor(cl, index) = def else {
        check_delimiter(at, path, "enum value", None, delimiter)?;
        return Err(());
    };
    find_variant(at, p, path, cl, *index, delimiter)
}

/// `path`が指す、`cl`の`index`番目の値を作る関数。`delimiter`は、フィールドを囲んだ括弧
pub(super) fn find_variant(
    at: Location,
    p: &Program,
    path: &Path,
    cl: &Rc<RefCell<Class>>,
    index: usize,
    delimiter: Option<Delimiter>,
) -> Result<Callee> {
    let cl = cl.borrow();
    let variant = cl.variant(index);
    check_delimiter(at, path, cl.variant_kind(), variant.delimiter, delimiter)?;
    if cl.newtype.is_some() {
        check_field_visibility(at, p, &cl.name, &variant.fields[0].borrow());
    }
    p.constructor(path, &cl, index)
        .map_err(|failure| failure.report(at))
}

/// `E::A(..)`と、`struct Meters(f64);`の`Meters(..)`
#[allow(clippy::too_many_arguments)]
pub(super) fn typing_constructor(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    path: &Path,
    constructor: Callee,
    args: Args,
    callee: &CalleeCell,
    expect: Option<&RRType>,
) -> Result<RRType> {
    if constructor.params.len() != args.values.len() {
        report_field_count(
            p.at(token),
            "value",
            path.name(),
            args.values.len(),
            constructor.params.len(),
        );
        return Err(());
    }
    let func = callee
        .borrow_mut()
        .insert(typing_args(
            token,
            st,
            p,
            path.name(),
            vec![constructor],
            args,
            expect,
        )?)
        .clone();
    Ok(func.result_type())
}

/// `E::A { x: 1 }`。値を作る関数を決める
#[allow(clippy::too_many_arguments)]
fn typing_variant(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    path: &Path,
    def: &Def,
    names: &[FieldName],
    values: Vec<Node>,
    constructor: &CalleeCell,
    expect: Option<&RRType>,
) -> Result<RRType> {
    let callee = find_constructor(p.at(token), p, path, def, Some(Delimiter::Brace))?;
    let Def::Constructor(cl, index) = def else {
        return Err(());
    };
    let declared = cl.borrow().variant(*index).fields.clone();
    let owner = path.segments.join("::");
    let indexes = find_fields(p, &owner, names, &declared)?;
    check_missing(p.at(token), p, &owner, &indexes, &declared)?;

    // 値は、書いた順番に型検査をして、書いた順番に計算する
    let sources = (0..declared.len()).map(|field| indexes.iter().position(|i| *i == field));
    let callee = Callee {
        arrangement: Some(Arrangement::new(sources.collect())),
        ..callee
    };
    let callee = typing_args(
        token,
        st,
        p,
        path.name(),
        vec![callee],
        values.into(),
        expect,
    )?;
    let ty = callee.result_type();
    constructor.replace(Some(callee));
    Ok(ty)
}

#[allow(clippy::too_many_arguments)]
pub(super) fn typing_struct(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    obj: Rc<RefCell<Object>>,
    path: &Path,
    names: &[FieldName],
    values: Vec<Node>,
    base: Option<&StructBase>,
    constructor: &CalleeCell,
    expect: Option<&RRType>,
) -> Result<RRType> {
    let ty = obj.borrow().ty.clone();
    if matches!(ty.get_type(), Type::RRIdent(_))
        && let Ok(def @ (Def::Constructor(..) | Def::Variant(..))) =
            p.resolve(path, NameKind::Value)
    {
        if let Some(base) = base {
            let at = p.at(base.expr.token);
            report_error(
                at,
                Code::WrongFields,
                "`..` can be used only for the fields of a struct",
            );
            at.help("write all the fields of the value of an enum");
            return Err(());
        }
        ty.set_same(&typing_variant(
            token,
            st,
            p,
            path,
            &def,
            names,
            values,
            constructor,
            expect,
        )?);
        return Ok(ty);
    }
    if let Some(variant) = p.variant_names(&ty.get_type()).first() {
        report_error(
            p.at(token),
            Code::WrongKindOfName,
            &format!("expected a struct, found enum `{}`", path.name()),
        );
        p.at(token).help(&format!(
            "write one of its values, such as `{}::{variant}`",
            path.segments.join("::")
        ));
        return Err(());
    }
    if let Type::Tuple(_) = ty.get_type() {
        report_error(
            p.at(token),
            Code::WrongKindOfName,
            "a tuple cannot be created with `{ }`",
        );
        p.at(token).help("write the values in `( )`: `(a, b)`");
        return Err(());
    }
    if let Some(cl) = p.find_class(&ty.get_type())
        && cl.borrow().newtype.is_some()
    {
        find_variant(p.at(token), p, path, &cl, 0, Some(Delimiter::Brace))?;
    }
    let Some(fields) = p.struct_fields(&ty.get_type()) else {
        if matches!(ty.get_type(), Type::Class(_, Some(_), ..) | Type::Owned(_))
            || ty.get_type().dotnet_name().is_some()
        {
            report_error(
                p.at(token),
                Code::WrongKindOfName,
                &format!("`{}` is not a struct", ty.get_type()),
            );
        } else {
            type_not_found(p.at(token), &remove_seq(&obj.borrow().name));
        }
        return Err(());
    };
    let name = ty.get_type().to_string();
    let indexes = find_fields(p, &name, names, &fields)?;
    if base.is_none() {
        check_missing(p.at(token), p, &name, &indexes, &fields)?;
    }
    let rest = unwritten_fields(&indexes, &fields);
    if let Some(expect) = expect {
        type_inference(p, expect, &ty);
    }
    for (value, index) in values.into_iter().zip(indexes) {
        let field_ty = fields[index].borrow().ty.clone();
        let ty = typing_into(value, st, p, &field_ty)?;
        type_inference_both(p, &field_ty, &ty);
    }
    if let Some(base) = base {
        typing_base(st, p, base, &ty, &rest)?;
    }
    st.borrow_mut().push(obj);
    Ok(ty)
}

/// `ty`型の構造体の値の、`..base`。`fields`は、値を書いていないフィールド
fn typing_base(
    st: &RefCell<SymbolTable>,
    p: &Program,
    base: &StructBase,
    ty: &RRType,
    fields: &[Rc<RefCell<Object>>],
) -> Result<()> {
    let at = p.at(base.expr.token);
    // 変数の中の場所なので、一時的な変数は使わない
    let base_ty = typing(base.expr.clone(), st, p, Access::Value)?;
    type_inference_both(p, ty, &base_ty);
    let (expect, actual) = (ty.get_type(), base_ty.get_type());
    if !expect.accepts(&actual) {
        mismatched_types(at, &expect, &actual);
        if expect.accepts(&actual.auto_deref()) {
            at.help("write `*` to use the value that the reference refers to: `..*value`");
        }
        return Err(());
    }
    if fields.is_empty() {
        report_error(
            at,
            Code::WrongFields,
            "this value is not used, because all of the fields are written",
        );
        at.help("remove `..` and the value after it");
        return Err(());
    }
    for field in fields {
        let name = field.borrow().name.clone();
        typing(base.field(&name), st, p, Access::Value)?;
        base.rest.borrow_mut().push(name);
    }
    Ok(())
}

/// 型検査をしているモジュールから、`class_name`型のフィールドが見えない場合は、エラーを報告する
pub fn check_field_visibility(at: Location, p: &Program, class_name: &str, field: &Object) {
    if !field.vis.is_visible_from(&p.current_mod.borrow()) {
        private_item(
            at,
            &format!("field `{}` of struct `{class_name}`", field.name),
        );
    }
}

/// `parent_ty`型のフィールドを探す。見つからない場合は、エラーを報告する。`usage`は、フィールドの使い方
pub(super) fn find_field(
    at: Location,
    p: &Program,
    parent_ty: &Type,
    ident: &str,
    usage: NameUse,
) -> Result<Rc<RefCell<Object>>> {
    check_known(at, parent_ty)?;
    if let Some((owner, field)) = p.find_field(parent_ty, ident) {
        if let Type::Class(_, _, _, name, ..) = &owner {
            check_field_visibility(at, p, name, &field.borrow());
        }
        return Ok(field);
    }
    if parent_ty.is_foreign()
        && let Some(failure) = p.explain_field(parent_ty, ident)
    {
        failure.report(at);
        return Err(());
    }
    field_not_found(at, ident, &parent_ty.clone().into_owned().to_string());
    if let Type::Tuple(types) = parent_ty {
        at.help(&match types.len() {
            1 => "the only field of this tuple is `0`".to_string(),
            2 => "the fields of this tuple are `0` and `1`".to_string(),
            len => format!("the fields of this tuple are `0` to `{}`", len - 1),
        });
    }
    if !p.variant_names(parent_ty).is_empty() {
        at.help("use `match` to get the fields of the value of an enum");
    }
    let scope = p.current_mod.borrow().clone();
    if let Some(help) = p.suggest_member(parent_ty, ident, usage, &scope) {
        at.suggest(help);
    }
    Err(())
}

/// `Box`と`Type::Owned`には、フィールドがない。中身のフィールドを使う
pub(super) fn is_not_container(ty: &RRType) -> bool {
    !matches!(ty.get_type(), Type::Box(_) | Type::Owned(_))
}

pub(super) fn typing_field(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    expr: Node,
    ident: &str,
    derefs: &Derefs,
) -> Result<RRType> {
    let parent_ty = typing_receiver(expr, st, p, ident, derefs, is_not_container)?
        .get_type()
        .auto_deref();
    let field = find_field(p.at(token), p, &parent_ty, ident, NameUse::Value)?;
    p.note(token, ident, || Symbol::Object(Rc::clone(&field)));
    Ok(field.borrow().ty.clone())
}

/// `` `x` ``や`` `x` and `y` ``のように、エラーに表示する名前
fn list(fields: &[Rc<RefCell<Object>>]) -> String {
    let names = fields
        .iter()
        .map(|field| format!("`{}`", field.borrow().name))
        .collect::<Vec<_>>();
    match &names[..] {
        [names @ .., last] if !names.is_empty() => format!("{} and {last}", names.join(", ")),
        _ => names.concat(),
    }
}

/// `names`が、それぞれ何番目のフィールドを指すか。`owner`は、エラーに表示する、構造体や`enum`の値の名前
pub fn find_fields(
    p: &Program,
    owner: &str,
    names: &[FieldName],
    declared: &[Rc<RefCell<Object>>],
) -> Result<Vec<usize>> {
    let mut indexes = vec![];
    for FieldName { name, .. } in names {
        p.note_context(name, || {
            let is_written = |field: &Object| {
                names
                    .iter()
                    .any(|FieldName { name, .. }| *name == field.name)
            };
            let mut fields = visible_fields(p, declared.iter());
            fields.retain(|field| !is_written(&field.borrow()));
            Context::Field(fields)
        });
    }
    for FieldName { name, token } in names {
        let at = p.at(token);
        let Some(index) = declared
            .iter()
            .position(|field| field.borrow().name == *name)
        else {
            field_not_found(at, name, owner);
            let visible = visible_fields(p, declared.iter());
            if visible.is_empty() {
                at.help(&format!("`{owner}` has no fields that can be used here"));
            } else {
                at.help(&format!("`{owner}` has {}", list(&visible)));
            }
            return Err(());
        };
        if indexes.contains(&index) {
            report_error(
                at,
                Code::WrongFields,
                &format!("the field `{name}` is written more than once"),
            );
            return Err(());
        }
        check_field_visibility(at, p, owner, &declared[index].borrow());
        p.note(token, name, || Symbol::Object(Rc::clone(&declared[index])));
        indexes.push(index);
    }
    Ok(indexes)
}

/// 型検査をしているモジュールから見えるフィールド
fn visible_fields<'f>(
    p: &Program,
    fields: impl Iterator<Item = &'f Rc<RefCell<Object>>>,
) -> Vec<Rc<RefCell<Object>>> {
    fields
        .filter(|field| field.borrow().vis.is_visible_from(&p.current_mod.borrow()))
        .map(Rc::clone)
        .collect()
}

/// 値を作る時に書いていないフィールドがある場合は、エラーを報告する。`indexes`は、`find_fields`の結果
pub fn check_missing(
    at: Location,
    p: &Program,
    owner: &str,
    indexes: &[usize],
    declared: &[Rc<RefCell<Object>>],
) -> Result<()> {
    let missing = unwritten_fields(indexes, declared);
    if missing.is_empty() {
        return Ok(());
    }
    let visible = visible_fields(p, missing.iter());
    if visible.is_empty() {
        check_field_visibility(at, p, owner, &missing[0].borrow());
    } else {
        missing_fields(at, &list(&visible), visible.len(), owner);
    }
    Err(())
}

/// パターンに書いていないフィールドがある場合は、エラーを報告する。`..`がある場合は、呼び出す必要はない
pub fn check_missing_patterns(
    at: Location,
    p: &Program,
    owner: &str,
    indexes: &[usize],
    declared: &[Rc<RefCell<Object>>],
) -> Result<()> {
    let missing = unwritten_fields(indexes, declared);
    if missing.is_empty() {
        return Ok(());
    }
    let visible = visible_fields(p, missing.iter());
    if let Some(field) = visible.first() {
        let plural = if visible.len() == 1 { "" } else { "s" };
        report_error(
            at,
            Code::WrongPatternFields,
            &format!(
                "this pattern does not have the field{plural} {} of `{owner}`",
                list(&visible)
            ),
        );
        at.help(&format!(
            "write `{}: _` for a field that is not used, or `..` for the rest of the fields",
            field.borrow().name
        ));
    } else {
        report_error(
            at,
            Code::PrivateItem,
            &format!("`{owner}` has private fields that cannot be used here"),
        );
        at.help("write `..` at the end of the fields");
    }
    Err(())
}

fn unwritten_fields(
    indexes: &[usize],
    declared: &[Rc<RefCell<Object>>],
) -> Vec<Rc<RefCell<Object>>> {
    let is_missing = |(i, _): &(usize, &Rc<RefCell<Object>>)| !indexes.contains(i);
    let missing = declared.iter().enumerate().filter(is_missing);
    missing.map(|(_, field)| Rc::clone(field)).collect()
}
