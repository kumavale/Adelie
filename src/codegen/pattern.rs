//! パターンに当てはまるかを調べて、変数に値を入れる
//!
//! パターンは上から順番に調べて、値が当てはまる最初の分岐を実行する。
//! 参照の先にある値を調べる場合は、変数には、値の代わりに参照を入れる

use crate::codegen::constant::push_il_constant;
use crate::codegen::drops::{self, SlotId, Temporary};
use crate::codegen::field::push_il_ldfld;
use crate::codegen::gen_il;
use crate::codegen::inst::{IlField, Inst};
use crate::codegen::operator::string_fn;
use crate::codegen::variable::{enum_value, push_il_bind, push_il_load_indirect};
use crate::error::Result;
use crate::program::Program;
use crate::program::class::VARIANT_TAG;
use crate::program::object::Object;
use crate::program::types::Type;
use crate::syntax::ast::{Access, NodeKind};
use crate::syntax::pattern::{Constructor, Pattern, PatternFields, PatternKind};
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

/// パターンで調べる値がある場所
#[derive(Clone)]
pub struct Matched {
    /// `match`の後ろに書いた値を入れた変数
    variable: String,
    /// 変数の型。値の代わりに、参照を入れていることもある
    ty: Type,
    /// 値の中のフィールドを順番にたどったもの。フィールドがある型との組
    fields: Vec<(Type, Rc<RefCell<Object>>)>,
}

impl Matched {
    pub fn new(variable: String, ty: Type) -> Self {
        Matched {
            variable,
            ty,
            fields: vec![],
        }
    }

    fn is_ref(&self) -> bool {
        matches!(self.ty, Type::Ptr(..))
    }

    /// 参照の場合は、参照先の値の型
    fn target(&self) -> Type {
        self.fields.last().map_or_else(
            || self.ty.clone().auto_deref(),
            |(_, field)| field.borrow().ty.get_type(),
        )
    }

    /// 値の中のフィールド
    fn field(&self, field: Rc<RefCell<Object>>) -> Self {
        let mut matched = self.clone();
        matched.fields.push((self.target(), field));
        matched
    }

    /// 値のアドレスを積む
    fn push_il_address(&self, p: &Program) {
        if let Type::Ptr(_, target) = &self.ty {
            p.push_il(Inst::Ldloc(self.variable.clone()));
            let mut ty = target.get_type();
            while let Type::Ptr(_, target) = &ty {
                push_il_load_indirect(p, &ty);
                ty = target.get_type();
            }
        } else {
            p.push_il(Inst::Ldloca(self.variable.clone()));
        }
        self.fields
            .iter()
            .for_each(|(owner, field)| push_il_ldfld(p, Access::Address, owner, &field.borrow()));
    }

    /// 値を積む
    fn push_il_value(&self, p: &Program) {
        if let Some(((owner, field), outer)) = self.fields.split_last() {
            Matched {
                fields: outer.to_vec(),
                ..self.clone()
            }
            .push_il_address(p);
            push_il_ldfld(p, Access::Value, owner, &field.borrow());
        } else if self.is_ref() {
            self.push_il_address(p);
            push_il_load_indirect(p, &self.target());
        } else {
            p.push_il(Inst::Ldloc(self.variable.clone()));
        }
    }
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
        PatternKind::Variable(obj) => push_il_bind(p, &obj.borrow(), || {
            if matched.fields.is_empty() {
                p.push_il(Inst::Ldloc(matched.variable.clone()));
            } else if matched.is_ref() {
                matched.push_il_address(p);
            } else {
                matched.push_il_value(p);
            }
        }),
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
            let slots = match constructor {
                Constructor::Struct => constructor.fields(p, &ty),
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
                    p.variant_slots(&ty, *index)
                }
            };
            for (field, pattern) in fields.iter().flat_map(|fields| fields.zip(&slots)) {
                gen_il_pattern(p, pattern, &matched.field(field), fail, binds)?;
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

/// 構造体や`enum`の値を表すパターンの、それぞれのフィールドと、それに書いたパターン
fn pattern_fields<'a, 'b>(
    p: &Program,
    patterns: &'b PatternFields<'a>,
    constructor: &Constructor,
    ty: &Type,
) -> Vec<(Rc<RefCell<Object>>, Option<&'b Pattern<'a>>)> {
    let fields = match constructor {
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
        (field, pattern)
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
            let fields = pattern_fields(p, patterns, constructor, &matched.target());
            for (field, pattern) in fields.into_iter().rev() {
                let matched = matched.field(field);
                match pattern {
                    Some(pattern) => own_unbound(p, pattern, &matched, whole)?,
                    None => own(&matched),
                }
            }
            Ok(())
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
            if place.is_some() && matches!(constructor, Constructor::Variant(_)) {
                // `enum`の値の一部を移動した場合は、全体を使えなくする
                disown();
                own_unbound(p, pattern, matched, slots.first().copied())?;
            }
            let place = place.filter(|_| *constructor == Constructor::Struct);
            for (field, pattern) in pattern_fields(p, patterns, constructor, &ty) {
                let Some(pattern) = pattern else { continue };
                let path = place.map(|(_, path)| [path, &[field.borrow().name.clone()]].concat());
                let place = place.map(|(obj, _)| obj).zip(path.as_deref());
                gen_il_move(p, pattern, &matched.field(field), place)?;
            }
        }
        PatternKind::Or(patterns) => gen_il_matched(p, patterns, matched, |pattern| {
            gen_il_move(p, pattern, matched, place)
        })?,
        _ => (),
    }
    Ok(())
}
