//! パターンに当てはまるかを調べて、変数に値を入れる
//!
//! パターンは上から順番に調べて、値が当てはまる最初の分岐を実行する。
//! 参照の先にある値を調べる場合は、変数には、値の代わりに参照を入れる

use crate::codegen::field::push_il_ldfld;
use crate::codegen::gen_il;
use crate::codegen::variable::{push_il_bind, push_il_load_indirect};
use crate::error::Result;
use crate::program::Program;
use crate::program::class::VARIANT_TAG;
use crate::program::object::Object;
use crate::program::types::Type;
use crate::syntax::ast::{Access, NodeKind};
use crate::syntax::pattern::{Constructor, Pattern, PatternKind};
use std::cell::RefCell;
use std::rc::Rc;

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
        matches!(self.ty, Type::Ptr(_))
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
        if let Type::Ptr(target) = &self.ty {
            p.push_il_text(format!("ldloc {}", self.variable));
            let mut ty = target.get_type();
            while let Type::Ptr(target) = &ty {
                push_il_load_indirect(p, &ty);
                ty = target.get_type();
            }
        } else {
            p.push_il_text(format!("ldloca {}", self.variable));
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
            p.push_il_text(format!("ldloc {}", self.variable));
        }
    }
}

/// スタックにあるアドレスの、フィールドのある`enum`の`ty`型の値が、何番目の値かを積む
pub fn push_il_variant_tag(p: &Program, ty: &Type) {
    p.push_il_text(format!("ldfld int32 {}::'{VARIANT_TAG}'", ty.to_il_owner()));
}

/// `matched`の値を調べて、変数に値を入れる。当てはまらない場合は、`fail`に移動する
pub fn gen_il_pattern(p: &Program, pattern: &Pattern, matched: &Matched, fail: &str) -> Result<()> {
    match &pattern.kind {
        PatternKind::Wildcard | PatternKind::Unit => (),
        PatternKind::Variable(obj) => push_il_bind(p, &obj.borrow(), || {
            if matched.fields.is_empty() {
                p.push_il_text(format!("ldloc {}", matched.variable));
            } else if matched.is_ref() {
                matched.push_il_address(p);
            } else {
                matched.push_il_value(p);
            }
        }),
        PatternKind::Literal(node) => {
            matched.push_il_value(p);
            match matched.target() {
                Type::Bool => {
                    let is_true = matches!(node.kind, NodeKind::Integer { num: 1, .. });
                    p.push_il_text(format!(
                        "{} {fail}",
                        if is_true { "brfalse" } else { "brtrue" }
                    ));
                }
                Type::String => {
                    gen_il((**node).clone(), p, Access::Value)?;
                    p.push_il_text("call bool System.String::op_Equality(string, string)");
                    p.push_il_text(format!("brfalse {fail}"));
                }
                _ => {
                    gen_il((**node).clone(), p, Access::Value)?;
                    p.push_il_text(format!("bne.un {fail}"));
                }
            }
        }
        PatternKind::Range {
            begin,
            end,
            is_inclusive,
        } => {
            // 数値ではない値(`NaN`)は、どの範囲にも入らない
            let unordered = if matches!(matched.target(), Type::Float(_)) {
                ".un"
            } else {
                ""
            };
            let branches = [
                (begin, "blt"),
                (end, if *is_inclusive { "bgt" } else { "bge" }),
            ];
            for (node, inst) in branches {
                let Some(node) = node else { continue };
                matched.push_il_value(p);
                gen_il((**node).clone(), p, Access::Value)?;
                p.push_il_text(format!("{inst}{unordered} {fail}"));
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
                    p.push_il_text(format!(
                        "{} {}",
                        if ed.is_long { "ldc.i8" } else { "ldc.i4" },
                        field.value
                    ));
                    p.push_il_text(format!("bne.un {fail}"));
                    vec![]
                }
                Constructor::Variant(index) => {
                    matched.push_il_address(p);
                    push_il_variant_tag(p, &ty);
                    p.push_il_text(format!("ldc.i4 {index}"));
                    p.push_il_text(format!("bne.un {fail}"));
                    p.variant_slots(&ty, *index)
                }
            };
            for (field, pattern) in fields.iter().flat_map(|fields| fields.zip(&slots)) {
                gen_il_pattern(p, pattern, &matched.field(field), fail)?;
            }
        }
        PatternKind::Or(patterns) => {
            let seq = crate::seq!();
            let (last, others) = patterns.split_last().unwrap();
            for (i, pattern) in others.iter().enumerate() {
                let next = format!("IL_or{seq}_{i}");
                gen_il_pattern(p, pattern, matched, &next)?;
                p.push_il_text(format!("br IL_matched{seq}"));
                p.push_il_label(&next);
            }
            gen_il_pattern(p, last, matched, fail)?;
            p.push_il_label(&format!("IL_matched{seq}"));
        }
    }
    Ok(())
}
