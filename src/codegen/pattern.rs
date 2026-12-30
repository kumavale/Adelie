//! パターンに当てはまるかを調べて、変数に値を入れる
//!
//! パターンは上から順番に調べて、値が当てはまる最初の分岐を実行する。
//! 参照の先にある値を調べる場合は、変数には、値の代わりに参照を入れる

use crate::codegen::call::push_il_static;
use crate::codegen::constant::push_il_constant;
use crate::codegen::drops::{self, SlotId, Temporary};
use crate::codegen::field::push_il_ldfld;
use crate::codegen::gen_il;
use crate::codegen::inst::{IlField, Inst};
use crate::codegen::operator::string_fn;
use crate::codegen::reference::{
    push_il_deref, push_il_innermost, push_il_new_ref, push_il_place_target, push_il_reborrow,
    push_il_share, push_il_target, target_of,
};
use crate::codegen::variable::{
    enum_value, push_il_bind, push_il_element, push_il_len, push_il_load_indirect,
};
use crate::error::Result;
use crate::program::Program;
use crate::program::class::VARIANT_TAG;
use crate::program::object::Object;
use crate::program::types::{RRType, RefKind, Type};
use crate::syntax::ast::{Access, NodeKind};
use crate::syntax::pattern::{Constructor, ListShape, Pattern, PatternFields, PatternKind};
use std::cell::RefCell;
use std::rc::Rc;

/// パターンで調べる値の、元の場所。変数に値を移動すると、元の場所の値は使えなくなる
pub enum Source {
    /// 変数と、その中のパス
    Variable(Rc<RefCell<Object>>, Vec<String>),
    /// 後始末が必要な、一時的な値の中のパス
    Temporary(Temporary, Vec<String>),
    /// 値を移動できない場所か、後始末が必要ない値
    Fixed,
}

/// 値の一部
#[derive(Clone)]
enum Part {
    /// 構造体や`enum`の値のフィールド
    Field(Rc<RefCell<Object>>),
    /// 配列か`Vec`の要素
    Item(Index),
}

/// 配列か`Vec`の要素の番号
#[derive(Clone, Copy)]
enum Index {
    Front(usize),
    /// 末尾から数える。最後の要素は`1`になる
    Back(usize),
}

impl Part {
    /// この部分に入っている値の型。`owner`は、全体の型
    fn ty(&self, owner: &Type) -> Type {
        match self {
            Part::Field(field) => field.borrow().ty.get_type(),
            Part::Item(_) => owner.element().unwrap().get_type(),
        }
    }
}

/// パターンで調べる値がある場所
#[derive(Clone)]
pub struct Matched {
    /// `match`の後ろに書いた値を入れた変数
    pub variable: String,
    /// 変数の型。値の代わりに、参照を入れていることもある
    pub ty: Type,
    /// `&T`型の値の代わりに、参照先のアドレスを変数に入れたか。変数の`Object::is_address`と同じ
    is_address: bool,
    /// 値の一部を順番にたどったもの。それがある値の型との組
    parts: Vec<(Type, Part)>,
}

impl Matched {
    pub fn new(variable: String, ty: Type) -> Self {
        Matched {
            variable,
            ty,
            is_address: false,
            parts: vec![],
        }
    }

    /// `&T`型の値の代わりに、参照先のアドレスを入れた変数
    pub fn at_target(variable: String, ty: Type) -> Self {
        Matched {
            is_address: true,
            ..Matched::new(variable, ty)
        }
    }

    /// 値の型。値の代わりに参照が入っている場合は、参照の型になる
    fn place_ty(&self) -> Type {
        self.parts
            .last()
            .map_or_else(|| self.ty.clone(), |(owner, part)| part.ty(owner))
    }

    /// 参照の場合は、参照先の値の型
    fn target(&self) -> Type {
        self.place_ty().auto_deref()
    }

    /// 値の一部
    fn part(&self, part: Part) -> Self {
        let mut matched = self.clone();
        matched.parts.push((self.target(), part));
        matched
    }

    /// 参照先のアドレスを、変数に直接入れているか
    fn holds_target(&self) -> bool {
        self.parts.is_empty() && (self.is_address || self.ty.is_il_reference())
    }

    /// 値のアドレスを積む。参照の場合は、参照先の値のアドレスになる
    fn push_il_address(&self, p: &Program) {
        if self.holds_target() {
            p.push_il(Inst::Ldloc(self.variable.clone()));
            push_il_innermost(p, self.ty.clone());
        } else {
            self.push_il_place(p);
            push_il_place_target(p, self.place_ty());
        }
    }

    /// 値が入っている場所のアドレスを積む。`holds_target`の場合は使えない
    fn push_il_place(&self, p: &Program) {
        let Some(((owner, part), outer)) = self.split_last() else {
            return p.push_il(Inst::Ldloca(self.variable.clone()));
        };
        outer.push_il_address(p);
        match part {
            Part::Field(field) => push_il_ldfld(p, Access::Address, owner, &field.borrow()),
            Part::Item(index) => {
                push_il_load_indirect(p, owner);
                push_il_item(p, owner, *index, true);
            }
        }
    }

    /// 参照の場合は、参照先の値を積む
    fn push_il_value(&self, p: &Program) {
        if self.holds_target() {
            self.push_il_address(p);
            push_il_load_indirect(p, &self.target());
        } else {
            self.push_il_place_value(p);
            push_il_deref(p, &self.place_ty());
        }
    }

    /// 値を積む。参照の場合は、参照を積む
    fn push_il_place_value(&self, p: &Program) {
        let Some(((owner, part), outer)) = self.split_last() else {
            p.push_il(Inst::Ldloc(self.variable.clone()));
            if let Type::Ptr(kind, target) = &self.ty
                && self.is_address
            {
                push_il_share(p, &target_of(*kind, target));
            }
            return;
        };
        match part {
            Part::Field(field) => {
                outer.push_il_address(p);
                push_il_ldfld(p, Access::Value, owner, &field.borrow());
            }
            Part::Item(index) => {
                outer.push_il_value(p);
                push_il_item(p, owner, *index, false);
            }
        }
    }

    /// 最後にたどった部分と、それがある値
    fn split_last(&self) -> Option<(&(Type, Part), Self)> {
        let (last, outer) = self.parts.split_last()?;
        let outer = Matched {
            parts: outer.to_vec(),
            ..self.clone()
        };
        Some((last, outer))
    }

    /// 変数`obj`に入れる値を積む
    fn push_il_bound(&self, p: &Program, obj: &Object) {
        let ty = self.place_ty();
        // 変数の値が、この場所への参照なのか、この場所に入っている値なのか
        let refers = matches!(obj.ty.get_type(), Type::Ptr(_, target) if target.get_type() == ty);
        match (obj.holds_address(), &ty) {
            (true, _) if refers => self.push_il_place(p),
            (true, Type::Ptr(kind, target)) if !self.holds_target() => {
                self.push_il_place(p);
                push_il_target(p, *kind, target);
            }
            (true, _) => p.push_il(Inst::Ldloc(self.variable.clone())),
            (false, _) if refers && obj.ty.get_type().is_il_reference() => self.push_il_place(p),
            (false, _) => {
                self.push_il_place_value(p);
                if refers {
                    push_il_new_ref(p, &ty);
                }
            }
        }
    }
}

/// スタックにある`Vec`か配列を、`index`番目の要素の値かアドレスに置き換える
fn push_il_item(p: &Program, items: &Type, index: Index, is_address: bool) {
    match index {
        Index::Front(index) => p.push_il(Inst::LdcI4(index as i32)),
        Index::Back(back) => {
            p.push_il(Inst::Dup);
            push_il_len(p, items);
            p.push_il_insts(&[Inst::LdcI4(back as i32), Inst::Sub]);
        }
    }
    push_il_element(p, items, is_address);
}

/// パターン`shape`で調べる、それぞれの要素
fn list_parts(shape: ListShape) -> Vec<Part> {
    let front = (0..shape.front).map(Index::Front);
    let back = (1..=shape.back).rev().map(Index::Back);
    front.chain(back).map(Part::Item).collect()
}

/// フィールドのある`enum`の`ty`型の値が、何番目の値かを入れるフィールド
pub(super) fn variant_tag(ty: &Type) -> IlField {
    IlField {
        ty: "int32".to_string(),
        owner: ty.to_il_owner(),
        name: VARIANT_TAG.to_string(),
    }
}

/// スタックにあるアドレスの、フィールドのある`enum`の`ty`型の値が、何番目の値かを積む
pub fn push_il_variant_tag(p: &Program, ty: &Type) {
    p.push_il(Inst::Ldfld(variant_tag(ty)));
}

/// `matched`の値を調べて、当てはまらない場合は、`fail`に移動する。`binds`は、変数に値を入れるか
pub fn gen_il_pattern(
    p: &Program,
    pattern: &Pattern,
    matched: &Matched,
    fail: &str,
    binds: bool,
) -> Result<()> {
    match &pattern.kind {
        PatternKind::Wildcard | PatternKind::Unit => (),
        PatternKind::Variable(_) if !binds => (),
        PatternKind::Variable(obj) => {
            let obj = obj.borrow();
            push_il_bind(p, &obj, || matched.push_il_bound(p, &obj));
        }
        PatternKind::At(variable, content) => {
            gen_il_pattern(p, content, matched, fail, binds)?;
            gen_il_pattern(p, variable, matched, fail, binds)?;
        }
        PatternKind::Literal(node) => {
            matched.push_il_value(p);
            match matched.target() {
                Type::Bool => {
                    let is_true = matches!(node.kind, NodeKind::Integer { num: 1, .. });
                    p.push_il(if is_true {
                        Inst::Brfalse(fail.to_string())
                    } else {
                        Inst::Brtrue(fail.to_string())
                    });
                }
                Type::String => {
                    gen_il((**node).clone(), p, Access::Value)?;
                    p.push_il(Inst::Call(string_fn("bool", "op_Equality")));
                    p.push_il(Inst::Brfalse(fail.to_string()));
                }
                _ => {
                    gen_il((**node).clone(), p, Access::Value)?;
                    p.push_il(Inst::BneUn(fail.to_string()));
                }
            }
        }
        PatternKind::Range {
            begin,
            end,
            is_inclusive,
        } => {
            // 数値ではない値(`NaN`)は、どの範囲にも入らない。符号のない整数の比較にも、同じ`.un`を付ける
            let target = matched.target();
            let is_unordered = matches!(target, Type::Float(_)) || target.is_unsigned();
            let begin_inst = if is_unordered { Inst::BltUn } else { Inst::Blt };
            let end_inst = match (*is_inclusive, is_unordered) {
                (true, true) => Inst::BgtUn,
                (true, false) => Inst::Bgt,
                (false, true) => Inst::BgeUn,
                (false, false) => Inst::Bge,
            };
            let insts: [fn(String) -> Inst; 2] = [begin_inst, end_inst];
            for (node, inst) in [begin, end].into_iter().zip(insts) {
                let Some(node) = node else { continue };
                matched.push_il_value(p);
                gen_il((**node).clone(), p, Access::Value)?;
                p.push_il(inst(fail.to_string()));
            }
        }
        PatternKind::Constructor { fields, found, .. } => {
            let found = found.borrow();
            let constructor = found.as_ref().unwrap();
            let ty = matched.target();
            let to_parts = |fields: Vec<_>| fields.into_iter().map(Part::Field).collect();
            let parts: Vec<_> = match constructor {
                Constructor::Struct => to_parts(constructor.fields(p, &ty)),
                Constructor::Value(ed, field) => {
                    matched.push_il_value(p);
                    p.push_il(enum_value(p, ed, field));
                    p.push_il(Inst::BneUn(fail.to_string()));
                    vec![]
                }
                Constructor::Constant(constant) => {
                    matched.push_il_value(p);
                    push_il_constant(p, constant);
                    if ty == Type::String {
                        p.push_il(Inst::Call(string_fn("bool", "op_Equality")));
                        p.push_il(Inst::Brfalse(fail.to_string()));
                    } else {
                        p.push_il(Inst::BneUn(fail.to_string()));
                    }
                    vec![]
                }
                Constructor::Variant(index) => {
                    matched.push_il_address(p);
                    push_il_variant_tag(p, &ty);
                    p.push_il(Inst::LdcI4(*index as i32));
                    p.push_il(Inst::BneUn(fail.to_string()));
                    to_parts(p.variant_slots(&ty, *index))
                }
                Constructor::List(shape) if ty.slice_item().is_some() => {
                    let fields = fields.as_ref().unwrap();
                    gen_il_items(p, fields, *shape, matched, fail, binds)?;
                    gen_il_rest(p, fields, *shape, matched, binds);
                    return Ok(());
                }
                Constructor::List(shape) => {
                    // 配列の長さは、型検査で調べている
                    let is_known = matches!(ty, Type::Array(_, Some(_)));
                    if !is_known && !shape.accepts_any() {
                        matched.push_il_value(p);
                        push_il_len(p, &ty);
                        p.push_il(Inst::LdcI4(shape.count() as i32));
                        p.push_il(if shape.has_rest {
                            Inst::Blt(fail.to_string())
                        } else {
                            Inst::BneUn(fail.to_string())
                        });
                    }
                    list_parts(*shape)
                }
            };
            for (part, pattern) in fields.iter().flat_map(|fields| fields.zip(&parts)) {
                gen_il_pattern(p, pattern, &matched.part(part), fail, binds)?;
            }
            if let (Constructor::List(shape), Some(fields)) = (constructor, fields) {
                gen_il_rest(p, fields, *shape, matched, binds);
            }
        }
        PatternKind::Or(patterns) => {
            let seq = crate::seq!();
            let matched_label = format!("IL_matched{seq}");
            let (last, others) = patterns.split_last().unwrap();
            for (i, pattern) in others.iter().enumerate() {
                let next = format!("IL_or{seq}_{i}");
                gen_il_pattern(p, pattern, matched, &next, binds)?;
                p.push_il(Inst::Br(matched_label.clone()));
                p.push_il_label(&next);
            }
            gen_il_pattern(p, last, matched, fail, binds)?;
            p.push_il_label(&matched_label);
        }
    }
    Ok(())
}

/// `&[T]`の`matched`の値の、それぞれの要素を調べる。要素の場所は型によって違うので、`&T`を変数に入れて調べる
fn gen_il_items(
    p: &Program,
    fields: &PatternFields,
    shape: ListShape,
    matched: &Matched,
    fail: &str,
    binds: bool,
) -> Result<()> {
    let ty = matched.target();
    let item = ty.slice_item().unwrap();
    let push_il_call = |name: &str, args: &[usize]| {
        matched.push_il_value(p);
        args.iter()
            .for_each(|arg| p.push_il(Inst::LdcI4(*arg as i32)));
        push_il_static(p, Inst::Call, &p.runtime_callee(name, vec![item.clone()]));
    };
    if !shape.accepts_any() {
        push_il_call("slice::len_of", &[]);
        p.push_il(Inst::LdcI4(shape.count() as i32));
        p.push_il(if shape.has_rest {
            Inst::Blt(fail.to_string())
        } else {
            Inst::BneUn(fail.to_string())
        });
    }
    let item_ref = Type::Ptr(RefKind::Shared, item.clone());
    let names = fields.items.borrow();
    for ((part, pattern), name) in fields.zip(&list_parts(shape)).into_iter().zip(&*names) {
        if matches!(pattern.kind, PatternKind::Wildcard) {
            continue;
        }
        match part {
            Part::Item(Index::Front(index)) => push_il_call("slice::front", &[index]),
            Part::Item(Index::Back(back)) => push_il_call("slice::back", &[back]),
            Part::Field(_) => unreachable!(),
        }
        p.push_il(Inst::Stloc(name.clone()));
        let matched = Matched::new(name.clone(), item_ref.clone());
        gen_il_pattern(p, pattern, &matched, fail, binds)?;
    }
    Ok(())
}

/// `matched`の、`shape`で調べる要素以外を、`rest @ ..`の変数に入れる
fn gen_il_rest(
    p: &Program,
    fields: &PatternFields,
    shape: ListShape,
    matched: &Matched,
    binds: bool,
) {
    let Some(PatternKind::Variable(obj)) = fields.rest_variable.as_ref().map(|rest| &rest.kind)
    else {
        return;
    };
    if !binds {
        return;
    }
    let obj = obj.borrow();
    let slice_ty = obj.ty.get_type();
    let item = slice_ty.slice_item().unwrap().clone();
    push_il_bind(p, &obj, || {
        let ty = matched.target();
        matched.push_il_value(p);
        if ty.slice_item().is_none() {
            push_il_new_ref(p, &ty);
            push_il_reborrow(
                p,
                &slice_ty,
                &Type::Ptr(RefKind::Shared, RRType::new(ty.clone())),
            );
        }
        p.push_il(Inst::LdcI4(shape.front as i32));
        p.push_il(Inst::LdcI4(shape.back as i32));
        push_il_static(
            p,
            Inst::Call,
            &p.runtime_callee("slice::middle", vec![item]),
        );
    });
}

/// 後始末が必要な値を、パターンの変数に移動するか
pub fn moves_value(p: &Program, pattern: &Pattern) -> bool {
    let is_moved = |obj: &&Rc<RefCell<Object>>| drops::is_droppable(p, &obj.borrow().ty.get_type());
    pattern.variables().iter().any(is_moved)
}

/// パターンに当てはまった後で、変数に入れた値を、元の場所から移動した状態にする
pub fn own_pattern(
    p: &Program,
    pattern: &Pattern,
    matched: &Matched,
    source: &Source,
) -> Result<()> {
    if !moves_value(p, pattern) {
        return Ok(());
    }
    match source {
        Source::Variable(obj, path) => gen_il_move(p, pattern, matched, Some((obj, path))),
        Source::Temporary(temporary, path) => {
            drops::push_il_disown_part(p, temporary, path);
            own_unbound(p, pattern, matched, Some(temporary.0))?;
            gen_il_move(p, pattern, matched, None)
        }
        Source::Fixed => Ok(()),
    }
}

/// 構造体や`enum`の値などを表すパターンの、それぞれのフィールドか要素と、それに書いたパターン。
/// 配列か`Vec`の、`..`で省略した要素は含まない
fn pattern_parts<'a, 'b>(
    p: &Program,
    patterns: &'b PatternFields<'a>,
    constructor: &Constructor,
    ty: &Type,
) -> Vec<(Part, Option<&'b Pattern<'a>>)> {
    let fields = match constructor {
        Constructor::List(shape) => {
            let parts = patterns.zip(&list_parts(*shape)).into_iter();
            return parts.map(|(part, pattern)| (part, Some(pattern))).collect();
        }
        Constructor::Variant(index) => p.variant_slots(ty, *index),
        _ => constructor.fields(p, ty),
    };
    let patterns = patterns.zip(&fields);
    let find = |field: &Rc<RefCell<Object>>| {
        let mut patterns = patterns.iter();
        let found = patterns.find(|(matched, _)| Rc::ptr_eq(matched, field));
        found.map(|(_, pattern)| *pattern)
    };
    let find_all = |field: Rc<RefCell<Object>>| {
        let pattern = find(&field);
        (Part::Field(field), pattern)
    };
    fields.into_iter().map(find_all).collect()
}

/// `|`で並べたパターンのうち、当てはまったものについての命令を、`gen_il`で生成する。
/// 変数に入れなかった部分がパターンによって違うので、もう一度調べる
fn gen_il_matched(
    p: &Program,
    patterns: &[Pattern],
    matched: &Matched,
    gen_il: impl Fn(&Pattern) -> Result<()>,
) -> Result<()> {
    let seq = crate::seq!();
    let end_label = format!("IL_moved{seq}");
    let (last, others) = patterns.split_last().unwrap();
    for (i, pattern) in others.iter().enumerate() {
        let next = format!("IL_unmoved{seq}_{i}");
        gen_il_pattern(p, pattern, matched, &next, false)?;
        gen_il(pattern)?;
        p.push_il(Inst::Br(end_label.clone()));
        p.push_il_label(&next);
    }
    gen_il(last)?;
    p.push_il_label(&end_label);
    Ok(())
}

/// 元の場所`whole`から移動した`matched`の値のうち、`pattern`の変数に入れない部分を、元の値と同じ時に後始末する。
/// 後ろの場所から後始末するので、フィールドの順番になるように、逆に並べる
fn own_unbound(
    p: &Program,
    pattern: &Pattern,
    matched: &Matched,
    whole: Option<SlotId>,
) -> Result<()> {
    let own = |matched: &Matched| {
        drops::own_part(p, &matched.target(), whole, || matched.push_il_value(p));
    };
    if !moves_value(p, pattern) {
        own(matched);
        return Ok(());
    }
    match &pattern.kind {
        PatternKind::Constructor {
            fields: Some(patterns),
            found,
            ..
        } => {
            let found = found.borrow();
            let constructor = found.as_ref().unwrap();
            let ty = matched.target();
            let parts = pattern_parts(p, patterns, constructor, &ty);
            let own_parts = |parts: &[(Part, Option<&Pattern>)]| {
                parts.iter().rev().try_for_each(|(part, pattern)| {
                    let matched = matched.part(part.clone());
                    match pattern {
                        Some(pattern) => own_unbound(p, pattern, &matched, whole)?,
                        None => own(&matched),
                    }
                    Ok(())
                })
            };
            let Constructor::List(shape) = constructor else {
                return own_parts(&parts);
            };
            let (front, back) = parts.split_at(shape.front);
            own_parts(back)?;
            if shape.has_rest {
                let item_ty = ty.element().unwrap().get_type();
                drops::own_middle(p, &item_ty, whole, (shape.front, shape.back), || {
                    matched.push_il_value(p);
                });
            }
            own_parts(front)
        }
        PatternKind::Or(patterns) => gen_il_matched(p, patterns, matched, |pattern| {
            own_unbound(p, pattern, matched, whole)
        }),
        _ => Ok(()),
    }
}

/// `matched`の値を、`pattern`の変数に移動する。`place`は、値がある変数と、その中のパス。
/// `None`の場合は、元の場所からは既に移動している
fn gen_il_move(
    p: &Program,
    pattern: &Pattern,
    matched: &Matched,
    place: Option<(&Rc<RefCell<Object>>, &[String])>,
) -> Result<()> {
    if !moves_value(p, pattern) {
        return Ok(());
    }
    let slots = place.map_or(vec![], |(obj, path)| {
        drops::find_slots(p, &obj.borrow(), path)
    });
    let disown = || drops::push_il_disown(p, &slots);
    match &pattern.kind {
        PatternKind::Variable(obj) => {
            disown();
            drops::declare_owned(p, &obj.borrow());
        }
        PatternKind::At(variable, _) => gen_il_move(p, variable, matched, place)?,
        PatternKind::Constructor {
            fields: Some(patterns),
            found,
            ..
        } => {
            let found = found.borrow();
            let constructor = found.as_ref().unwrap();
            let ty = matched.target();
            if place.is_some() && *constructor != Constructor::Struct {
                // `enum`の値や、配列か`Vec`の一部を移動した場合は、全体を使えなくする
                disown();
                own_unbound(p, pattern, matched, slots.first().copied())?;
            }
            let place = place.filter(|_| *constructor == Constructor::Struct);
            for (part, pattern) in pattern_parts(p, patterns, constructor, &ty) {
                let Some(pattern) = pattern else { continue };
                let path = match (&part, place) {
                    (Part::Field(field), Some((_, path))) => {
                        Some([path, &[field.borrow().name.clone()]].concat())
                    }
                    _ => None,
                };
                let place = place.map(|(obj, _)| obj).zip(path.as_deref());
                gen_il_move(p, pattern, &matched.part(part), place)?;
            }
        }
        PatternKind::Or(patterns) => gen_il_matched(p, patterns, matched, |pattern| {
            gen_il_move(p, pattern, matched, place)
        })?,
        _ => (),
    }
    Ok(())
}
