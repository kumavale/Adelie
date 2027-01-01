//! パターンの型検査。全ての値に当てはまる分岐があるかどうかは、`analysis/coverage.rs`で調べる

use crate::analysis::typing::field::{check_missing_patterns, find_fields, find_variant};
use crate::analysis::typing::infer::{check_known, type_inference_both};
use crate::analysis::typing::{declare_matched, declare_temporary, recover, typing, typing_into};
use crate::error::{Code, Location, Result, mismatched_without_conversion, report_error};
use crate::program::class::{Class, ClassKind};
use crate::program::member::list_items;
use crate::program::object::{Object, SymbolTable};
use crate::program::resolve::suggest::NameUse;
use crate::program::resolve::{Def, NameKind, wrong_arity};
use crate::program::types::{ArrayLen, RRType, RefKind, Type, TypeArgs};
use crate::program::{Declaration, Program};
use crate::syntax::ast::{Access, Node, NodeKind, Path};
use crate::syntax::pattern::{Constructor, ListShape, Pattern, PatternFields, PatternKind};
use crate::syntax::token::{Delimiter, Token};
use std::cell::RefCell;
use std::rc::Rc;

const MATCH_BOX: &str = "match on the value in the `Box`: `match &*x { .. }`";

impl Constructor {
    /// `ty`型の値の、パターンで取り出せるフィールド
    pub fn fields(&self, p: &Program, ty: &Type) -> Vec<Rc<RefCell<Object>>> {
        match self {
            Constructor::Struct => p.struct_fields(ty).unwrap_or_default(),
            Constructor::Value(..) | Constructor::Constant(_) => vec![],
            Constructor::Variant(index) => p.variant_fields(ty, *index),
            Constructor::List(shape) => list_items(ty, shape.count()),
        }
    }
}

/// `path`の値のフィールドを囲んだ括弧`actual`が、宣言した時の`expect`と違う場合は、エラーを報告する。
/// `kind`は、値の種類
pub fn check_delimiter(
    at: Location,
    path: &Path,
    kind: &str,
    expect: Option<Delimiter>,
    actual: Option<Delimiter>,
) -> Result<()> {
    if expect == actual {
        return Ok(());
    }
    let (name, full_name) = (path.name(), path.segments.join("::"));
    let (fields, delimiters) = match expect {
        None => {
            report_error(
                at,
                Code::WrongPatternFields,
                &format!("the {kind} `{name}` has no fields"),
            );
            at.help(&format!("remove the fields: `{full_name}`"));
            return Err(());
        }
        Some(Delimiter::Brace) => (" { .. }", "{ }"),
        Some(_) => ("(..)", "( )"),
    };
    report_error(
        at,
        Code::WrongPatternFields,
        &format!("the fields of the {kind} `{name}` must be written in `{delimiters}`"),
    );
    at.help(&format!("write `{full_name}{fields}`"));
    Err(())
}

/// `name`の`actual`個のフィールドを書いたが、`expect`個のフィールドが必要であることを報告する
pub fn report_field_count(at: Location, target: &str, name: &str, actual: usize, expect: usize) {
    let count = |count: usize| format!("{count} field{}", if count == 1 { "" } else { "s" });
    report_error(
        at,
        Code::WrongPatternFields,
        &format!(
            "this {target} has {}, but `{name}` has {}",
            count(actual),
            count(expect)
        ),
    );
}

/// `let (a, b) = t;`。`ty`は、`init`の型。`els`は、当てはまらない場合に実行するブロック
pub(super) fn typing_let_pattern(
    st: &RefCell<SymbolTable>,
    p: &Program,
    pattern: &Pattern,
    ty: &RRType,
    init: Node,
    els: Option<Box<Node>>,
) -> Result<RRType> {
    let is_address = init.is_fixed_variable();
    let init_ty = typing_into(init, st, p, ty)?;
    if ty.is_type(&Type::Unknown) {
        ty.set_same(&init_ty);
    } else {
        type_inference_both(p, ty, &init_ty);
    }
    declare_matched(st, p.next_temporary(), ty, is_address);
    recover(p, typing_pattern(p, st, pattern, ty, None))?;
    if let Some(els) = els {
        typing(*els, st, p, Access::Value)?;
    }
    Ok(init_ty.get_type().without_value())
}

/// パターンの型検査。`ty`は、調べる値の型。`outer`は、参照の先にある値を調べている場合の、参照の種類。
/// その場合、変数は`ty`型の値への参照になる。`ty`が参照でも同じなので、`Option<T>`の`T`が何であっても変わらない
pub fn typing_pattern(
    p: &Program,
    st: &RefCell<SymbolTable>,
    pattern: &Pattern,
    ty: &RRType,
    outer: Option<RefKind>,
) -> Result<()> {
    // `&mut`の先にある`&T`の先は、変更できない
    let ref_kind = ty.get_type().ref_kind().or(outer);
    let target = ty.clone().auto_deref();
    let is_slice = target.get_type().slice_item().is_some();
    let ref_kind = if is_slice {
        Some(RefKind::Shared)
    } else {
        ref_kind
    };
    match &pattern.kind {
        PatternKind::Wildcard => Ok(()),
        PatternKind::Unit => {
            unify_pattern(p.at(pattern.token), p, &RRType::new(Type::Unit), &target)
        }
        PatternKind::Variable(obj) => typing_pattern_variable(p, st, pattern.token, obj, ty, outer),
        PatternKind::At(variable, content) => {
            typing_pattern(p, st, content, ty, outer)?;
            typing_pattern(p, st, variable, ty, outer)
        }
        PatternKind::Literal(node) => {
            let own_ty = typing((**node).clone(), st, p, Access::Value)?;
            unify_pattern(p.at(pattern.token), p, &own_ty, &target)
        }
        PatternKind::Range { begin, end, .. } => {
            for node in begin.iter().chain(end) {
                let own_ty = typing((**node).clone(), st, p, Access::Value)?;
                check_range_end(p, node, &own_ty.get_type())?;
                unify_pattern(p.at(node.token), p, &own_ty, &target)?;
            }
            Ok(())
        }
        PatternKind::Constructor {
            path,
            fields,
            found,
        } => {
            let delimiter = fields.as_ref().map(|fields| fields.delimiter);
            let at = p.at(pattern.token);
            let (constructor, own_ty) = match (path, fields) {
                (Some(path), _) => find_constructor(at, p, path, delimiter, &target.get_type())?,
                (None, Some(fields)) if fields.delimiter == Delimiter::Bracket => {
                    let shape = fields.list_shape();
                    (Constructor::List(shape), list_type(at, shape, &target)?)
                }
                (None, _) => (
                    Constructor::Struct,
                    tuple_type(at, fields.as_ref(), &target)?,
                ),
            };
            unify_pattern(at, p, &own_ty, &target).inspect_err(|()| {
                if let Some(path) = path {
                    suggest_variant(at, p, path, &target.get_type());
                }
            })?;
            if let Some(fields) = fields {
                let own_ty = own_ty.get_type();
                let declared = constructor.fields(p, &own_ty);
                let owner = match (&constructor, path) {
                    (Constructor::Struct, _) | (_, None) => own_ty.to_string(),
                    (_, Some(path)) => path.segments.join("::"),
                };
                let indexes = if fields.delimiter == Delimiter::Brace {
                    let indexes = find_fields(p, &owner, &fields.names, &declared)?;
                    if fields.rest.is_none() {
                        check_missing_patterns(at, p, &owner, &indexes, &declared)?;
                    }
                    indexes
                } else {
                    let name = path.as_ref().map_or(&*owner, |path| path.name());
                    find_positions(at, name, fields, declared.len())?
                };
                fields.indexes.replace(indexes);
                if is_slice {
                    declare_items(st, fields, &own_ty);
                }
                if let Some(rest) = &fields.rest_variable {
                    typing_rest(p, st, rest, &own_ty, ref_kind)?;
                }
                for (field, pattern) in fields.zip(&declared) {
                    let ref_kind = ref_kind.map(|kind| match field.borrow().is_readonly {
                        true => RefKind::Shared,
                        false => kind,
                    });
                    typing_pattern(p, st, pattern, &field.borrow().ty, ref_kind)?;
                }
            }
            found.replace(Some(constructor));
            Ok(())
        }
        PatternKind::Or(patterns) => patterns
            .iter()
            .try_for_each(|pattern| typing_pattern(p, st, pattern, ty, outer)),
    }
}

/// `&[T]`の要素は、`&T`を変数に入れてから調べる
fn declare_items(st: &RefCell<SymbolTable>, fields: &PatternFields, ty: &Type) {
    let Some(item) = ty.slice_item() else { return };
    let ty = RRType::new(Type::Ptr(RefKind::Shared, item.clone()));
    let declare = |_| {
        // `objs`は減らないので、同じ関数の中では、他の変数の名前と同じにならない
        let name = format!("item${}", st.borrow().objs.len());
        declare_temporary(st, name.clone(), &ty);
        name
    };
    let names = fields.patterns.iter().map(declare).collect();
    fields.items.replace(names);
}

/// `list`型の値を調べる`[first, rest @ ..]`の、`rest`
fn typing_rest(
    p: &Program,
    st: &RefCell<SymbolTable>,
    rest: &Pattern,
    list: &Type,
    ref_kind: Option<RefKind>,
) -> Result<()> {
    let (PatternKind::Variable(obj), Some(item)) =
        (&rest.kind, list.element().or(list.slice_item().cloned()))
    else {
        unreachable!()
    };
    if ref_kind != Some(RefKind::Shared) {
        let at = p.at(rest.token);
        report_error(
            at,
            Code::InvalidPattern,
            "the rest of the elements can be stored only as a reference",
        );
        at.help("match on a reference to the value, such as `match &v { .. }`");
        return Err(());
    }
    let ty = RRType::new(Type::slice(item));
    typing_pattern_variable(p, st, rest.token, obj, &ty, None)
}

fn typing_pattern_variable(
    p: &Program,
    st: &RefCell<SymbolTable>,
    token: &[Token],
    obj: &Rc<RefCell<Object>>,
    ty: &RRType,
    outer: Option<RefKind>,
) -> Result<()> {
    let ty = match outer {
        Some(kind) => {
            obj.borrow_mut().is_address = kind == RefKind::Shared;
            RRType::new(Type::Ptr(kind, ty.clone()))
        }
        None => ty.clone(),
    };
    if obj.borrow().is_mutable() && outer.is_some() {
        report_error(
            p.at(token),
            Code::InvalidPattern,
            "`mut` cannot be used here, because the variable refers to a part of the matched value",
        );
        p.at(token)
            .help("copy the value into another variable in the arm: `let mut x = *x;`");
        return Err(());
    }
    let var_ty = obj.borrow().ty.clone();
    type_inference_both(p, &var_ty, &ty);
    if st.borrow().objs.iter().any(|other| Rc::ptr_eq(other, obj)) {
        // `|`の前のパターンで宣言した変数
        let (expect, actual) = (var_ty.get_type(), ty.get_type());
        if !expect.accepts(&actual) {
            mismatched_without_conversion(p.at(token), &expect, &actual);
            p.at(token)
                .help("a variable must have the same type in all the patterns separated by `|`");
            return Err(());
        }
        return Ok(());
    }
    p.declared.borrow_mut().push(Declaration {
        obj: Rc::clone(obj),
        token: token.to_vec(),
        diverges: ty.get_type() == Type::Never,
    });
    st.borrow_mut().push(Rc::clone(obj));
    Ok(())
}

/// タプルのパターン`fields`で調べられる値の型。`ty`は、調べる値の型
fn tuple_type(at: Location, fields: Option<&PatternFields>, ty: &RRType) -> Result<RRType> {
    let own_ty = |ty: Type| {
        let written = fields.map_or(0, |fields| fields.patterns.len());
        RRType::new(Type::Tuple(
            (0..written).map(|_| RRType::new(ty.clone())).collect(),
        ))
    };
    match ty.get_type() {
        // 数が違う場合は、`find_positions`で報告する
        Type::Tuple(_) => Ok(ty.clone()),
        Type::Never => Ok(own_ty(Type::Never)),
        ty => {
            // `..`がある場合は、値の数が分からない
            if fields.is_some_and(|fields| fields.rest.is_some()) {
                check_known(at, &ty)?;
            }
            Ok(own_ty(Type::Unknown))
        }
    }
}

/// 配列か`Vec`のパターン`shape`で調べられる値の型。`ty`は、調べる値の型
fn list_type(at: Location, shape: ListShape, ty: &RRType) -> Result<RRType> {
    let content = match ty.get_type() {
        Type::Array(_, Some(len)) if !shape.accepts(len.get()) => {
            report_list_len(at, shape, len.get());
            return Err(());
        }
        Type::Vec(_) | Type::Array(..) => return Ok(ty.clone()),
        list if list.slice_item().is_some() => return Ok(ty.clone()),
        Type::Never => {
            let len = ArrayLen::new(shape.count());
            return Ok(RRType::new(Type::Array(
                RRType::new(Type::Never),
                Some(len),
            )));
        }
        Type::Box(content) => Some(content.get_type()),
        _ => None,
    };
    let ty = ty.get_type();
    check_known(at, &ty)?;
    let message = format!("expected an array or a `Vec`, found `{ty}`");
    report_error(at, Code::InvalidPattern, &message);
    if content.is_some_and(|content| content.element().is_some()) {
        at.help(MATCH_BOX);
    }
    Err(())
}

/// 長さが`len`の配列に、当てはまることのないパターンを書いたことを報告する
fn report_list_len(at: Location, shape: ListShape, len: usize) {
    let written = shape.count();
    let at_least = if shape.has_rest { "at least " } else { "" };
    let elements = if written == 1 { "element" } else { "elements" };
    let message =
        format!("this pattern has {at_least}{written} {elements}, but the array has {len}");
    report_error(at, Code::WrongPatternFields, &message);
    if written < len {
        at.help(
            "write `_` for each element that is not used, or `..` for the rest of the elements",
        );
    }
}

/// `path`が、`ty`とは別の`enum`の値だが、`ty`にも同じ名前の値がある場合の説明
fn suggest_variant(at: Location, p: &Program, path: &Path, ty: &Type) {
    let name = path.name();
    if path.segments.len() == 1 && p.variant_names(ty).iter().any(|other| other == name) {
        at.help(&format!(
            "write the name of the enum: `{}::{name}`",
            name_without_args(ty)
        ));
    }
}

/// 値の範囲の端に書いた`node`が、`ty`型の数値か文字かを調べる。リテラルの場合は、構文解析で調べている
fn check_range_end(p: &Program, node: &Node, ty: &Type) -> Result<()> {
    let NodeKind::Path { path, .. } = &node.kind else {
        return Ok(());
    };
    let at = p.at(node.token);
    if node.constant().is_none() {
        report_error(
            at,
            Code::InvalidPattern,
            &format!("`{}` is not a constant", path.name()),
        );
        return Err(());
    }
    if !matches!(ty, Type::Numeric(_) | Type::Float(_) | Type::Char) {
        report_error(
            at,
            Code::InvalidPattern,
            "only numbers and characters can be used in a range",
        );
        return Err(());
    }
    Ok(())
}

/// パターンの型`own_ty`と、調べる値の型`ty`を、同じ型にする
fn unify_pattern(at: Location, p: &Program, own_ty: &RRType, ty: &RRType) -> Result<()> {
    type_inference_both(p, own_ty, ty);
    let (expect, actual) = (ty.get_type(), own_ty.get_type());
    if expect == Type::Never || expect.accepts(&actual) {
        return Ok(());
    }
    mismatched_without_conversion(at, &expect, &actual);
    if let Type::Box(content) = expect
        && content.get_type().may_equal(&actual)
    {
        at.help(MATCH_BOX);
    }
    Err(())
}

/// `struct Meters(f64);`の`cl`を指すパターン`path`の、値を作る関数と型
fn newtype_type(
    at: Location,
    p: &Program,
    path: &Path,
    cl: &Rc<RefCell<Class>>,
    delimiter: Option<Delimiter>,
) -> Result<(Constructor, RRType)> {
    let constructor = find_variant(at, p, path, cl, 0, delimiter)?;
    Ok((Constructor::Struct, constructor.rettype))
}

/// `path`が指す`enum`の値か構造体と、その型。`ty`は、調べる値の型
fn find_constructor(
    at: Location,
    p: &Program,
    path: &Path,
    delimiter: Option<Delimiter>,
    ty: &Type,
) -> Result<(Constructor, RRType)> {
    let name = path.name();
    let (constructor, own_ty) = if let (Some(base), [_]) = (&path.base, &path.segments[..]) {
        // `Self { .. }`
        (Constructor::Struct, base.clone())
    } else {
        // 同じ名前の型と値がある場合は、書き方に合う方を使う
        let kinds = if delimiter == Some(Delimiter::Brace) {
            [NameKind::Type, NameKind::Value]
        } else {
            [NameKind::Value, NameKind::Type]
        };
        let kind = kinds
            .into_iter()
            .find(|kind| p.find_def(path, *kind).is_ok())
            .unwrap_or(NameKind::Value);
        let def = p.resolve(path, kind).map_err(|e| {
            let not_found = |at: Location, _| {
                report_error(
                    at, Code::NameNotFound,
                    &format!("cannot find the enum value, the struct or the constant `{name}` in this scope"),
                );
                if p.variant_names(ty).iter().any(|variant| variant == name) {
                    at.help(&format!(
                        "write the name of the enum: `{}::{name}`",
                        name_without_args(ty)
                    ));
                } else if path.segments.len() == 1 && delimiter.is_none() {
                    at.help(
                        "in a pattern, the name of a variable must start with a lowercase letter",
                    );
                }
            };
            e.report(at, not_found, || {
                let is_variant = path.segments.len() == 1
                    && p.variant_names(ty).iter().any(|variant| variant == name);
                let suggest = || p.suggest_name(path, NameUse::Pattern);
                (!is_variant).then(suggest).flatten()
            })
        })?;
        match def {
            Def::Variant(ed, field) => {
                check_delimiter(at, path, "enum value", None, delimiter)?;
                let ty = RRType::new(ed.ty());
                return Ok((Constructor::Value(ed, field), ty));
            }
            Def::Fn(func) | Def::AssociatedFn(_, func) if func.is_const => {
                if delimiter.is_some() {
                    let message = format!("the constant `{name}` has no fields");
                    report_error(at, Code::WrongPatternFields, &message);
                    return Err(());
                }
                let constant = p.constant(&func).ok_or(())?;
                if constant.is_aggregate() {
                    report_error(
                        at,
                        Code::InvalidPattern,
                        &format!("the constant `{name}` cannot be used in a pattern"),
                    );
                    at.help("only numbers, characters, `bool`, strings and enum values without fields can be used. Compare the other values with `==`");
                    return Err(());
                }
                let ty = RRType::new(constant.ty.clone());
                return Ok((Constructor::Constant(constant), ty));
            }
            Def::Class(cl) | Def::Constructor(cl, _) if cl.borrow().newtype.is_some() => {
                return newtype_type(at, p, path, &cl, delimiter);
            }
            Def::Constructor(cl, index) => {
                let constructor = find_variant(at, p, path, &cl, index, delimiter)?;
                return Ok((Constructor::Variant(index), constructor.rettype));
            }
            Def::Class(cl)
                if cl.borrow().kind == ClassKind::Struct
                    && cl.borrow().lang.is_none()
                    && cl.borrow().variants.is_none() =>
            {
                (
                    Constructor::Struct,
                    instantiate(at, path, &cl.borrow().ty())?,
                )
            }
            Def::LibraryType(types) if types[0].is_valuetype() => {
                (Constructor::Struct, instantiate(at, path, &types[0])?)
            }
            Def::Alias(alias)
                if let ty = alias.ty.get_type()
                    && p.variant_names(&ty).is_empty()
                    && p.struct_fields(&ty).is_some() =>
            {
                if let Some(cl) = p.find_class(&ty)
                    && cl.borrow().newtype.is_some()
                {
                    return newtype_type(at, p, path, &cl, delimiter);
                }
                check_arity(at, path, alias.generics.len())?;
                let ty = alias.instantiate(path.generics_from_end(0));
                (Constructor::Struct, RRType::new(ty))
            }
            def => {
                report_error(
                    at,
                    Code::InvalidPattern,
                    &format!(
                        "expected an enum value or a struct, found {} `{name}`",
                        def.kind_name()
                    ),
                );
                return Err(());
            }
        }
    };
    if delimiter != Some(Delimiter::Brace) {
        report_error(
            at,
            Code::WrongPatternFields,
            &format!("the pattern of the struct `{name}` must have its fields"),
        );
        at.help(&format!(
            "write the patterns of the fields: `{name} {{ x, .. }}`"
        ));
        return Err(());
    }
    Ok((constructor, own_ty))
}

/// 型引数を除いた、型の名前
pub fn name_without_args(ty: &Type) -> String {
    let name = ty.to_string();
    name.split('<').next().unwrap_or(&name).to_string()
}

/// `path`の最後の名前に型引数を書いた場合は、`count`個かを調べる
fn check_arity(at: Location, path: &Path, count: usize) -> Result<()> {
    match path.generics_from_end(0) {
        Some(args) if args.len() != count => {
            wrong_arity(path.name(), &[count], args.len()).report(at);
            Err(())
        }
        _ => Ok(()),
    }
}

/// `path`に型引数を書いた場合はそれを使い、書いていない場合は型推論で決める
fn instantiate(at: Location, path: &Path, ty: &Type) -> Result<RRType> {
    let count = ty.type_args().len();
    check_arity(at, path, count)?;
    let args = path
        .generics_from_end(0)
        .cloned()
        .unwrap_or_else(|| (0..count).map(|_| RRType::new(Type::Unknown)).collect());
    Ok(RRType::new(ty.substitute(TypeArgs {
        of_type: &args,
        of_method: &[],
    })))
}

/// `( )`の中のそれぞれのパターンが、`count`個のうち何番目のフィールドに対応するか。`name`は、エラーに表示する名前
fn find_positions(
    at: Location,
    name: &str,
    fields: &PatternFields,
    count: usize,
) -> Result<Vec<usize>> {
    let written = fields.patterns.len();
    if written > count || fields.rest.is_none() && written < count {
        report_field_count(at, "pattern", name, written, count);
        if written < count {
            at.help(
                "write `_` for each field that is not used, or `..` for the rest of the fields",
            );
        }
        return Err(());
    }
    let begin = fields.rest.unwrap_or(written);
    let skipped = count - written;
    let index = |i: usize| if i < begin { i } else { i + skipped };
    Ok((0..written).map(index).collect())
}
