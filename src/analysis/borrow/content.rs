//! 型の値が持つことができる、参照とクロージャ

use crate::analysis::borrow::Hold;
use crate::program::Program;
use crate::program::class::ClassKind;
use crate::program::drops::NeedsDrop;
use crate::program::types::{RefKind, Type};
use crate::standard::is_std;
use std::ops::RangeInclusive;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(super) struct Content {
    /// `&&mut T`の場合は、外側から順番に`&`と`&mut`。構造体などの中には、参照を入れられない
    pub(super) refs: Vec<RefKind>,
    /// `Vec`の値を1つずつ取り出すイテレータ。元の`Vec`を参照していることがある
    pub(super) has_iterator: bool,
    pub(super) has_closure: bool,
    /// イテレータを作ることができる、`Vec`か配列
    pub(super) has_items: bool,
}

impl Content {
    pub(super) fn new(p: &Program, ty: &Type) -> Self {
        let mut content = Content::default();
        let mut ty = ty.clone();
        while let Type::Ptr(kind, target) = ty {
            content.refs.push(kind);
            ty = target.get_type();
        }
        content.add(p, &ty, &mut vec![]);
        content
    }

    /// `outer`は、調べている途中の型の名前。型引数は別に調べるので、同じ定義を繰り返し調べなくてもよい
    fn add(&mut self, p: &Program, ty: &Type, outer: &mut Vec<(Vec<String>, String)>) {
        match ty {
            Type::Fn(..) | Type::Closure(..) | Type::Action(_) => {
                self.has_closure = true;
                return;
            }
            Type::Vec(_) | Type::Array(..) => self.has_items = true,
            // 定義の中の型引数は、実際の型を別に調べる
            Type::Param(_) if outer.is_empty() => self.has_items = true,
            _ => (),
        }
        let is_iterator = matches!(
            ty,
            Type::Class(_, None, path, name, ..)
                if is_std(path) && path[1..] == ["vec"] && name == "IntoIter"
        );
        // イテレータの中の`Vec`は、値を取り出すまで使えない
        let has_items = self.has_items;
        for ty in ty.contents() {
            self.add(p, &ty.get_type(), outer);
        }
        if is_iterator {
            self.has_iterator = true;
            self.has_items = has_items;
            return;
        }
        let Type::Class(kind, dll, path, name, ..) = ty else {
            return;
        };
        if dll.is_some() {
            // 既に読み込んだライブラリだけを調べて、ライブラリを使わないプログラムのコンパイルを遅くしない
            self.has_closure |= *kind != ClassKind::Struct
                && (*ty == Type::system_class("EventHandler")
                    || p.loaded_library()
                        .is_some_and(|library| library.delegate(ty).is_some()));
            return;
        }
        let definition = (path.clone(), name.clone());
        if outer.contains(&definition) {
            return;
        }
        outer.push(definition);
        if let Some(class) = p.find_class(ty) {
            let fields = class.borrow().fields();
            for field in fields {
                self.add(p, &field.borrow().ty.get_type(), outer);
            }
        }
    }

    /// 参照かクロージャを持つことができるか
    pub(super) fn holds(&self) -> bool {
        self.has_reference() || self.has_closure
    }

    /// 他の場所を指すことができるか
    pub(super) fn has_reference(&self) -> bool {
        !self.refs.is_empty() || self.has_iterator
    }

    /// `hold`の持ち方ができるか
    pub(super) fn can_hold(&self, hold: Hold) -> bool {
        match hold {
            Hold::Reference(target) => target < self.refs.len(),
            Hold::Iterator => self.has_iterator,
            Hold::Captured | Hold::Closure => self.has_closure,
        }
    }

    /// 参照の先にある値が持つもの
    pub(super) fn target(&self) -> Self {
        Content {
            refs: self.refs.iter().skip(1).copied().collect(),
            ..self.clone()
        }
    }

    /// `Hold::Reference(target)`の参照から作ることができる、`Hold::Reference`の値。
    /// `&mut T`を通して作った`T`の中への参照は、`&mut T`が入っていた変数も借用する。
    /// `&T`の先は、`&T`が入っていた変数を変えても変わらない
    pub(super) fn reachable(&self, target: usize) -> RangeInclusive<usize> {
        // `target`重の参照がある場所より、内側の参照
        let inner = &self.refs[self.refs.len().saturating_sub(target)..];
        let kinds = inner.iter().take_while(|kind| **kind == RefKind::Mut);
        target - kinds.count()..=target
    }
}

/// `ty`型の値が、参照かクロージャを持つ可能性があるか
pub(super) fn carries(p: &Program, ty: &Type) -> bool {
    Content::new(p, ty).holds()
}

/// 調べる型の数の上限。`struct A<T> { next: Option<Box<A<(T, T)>>> }`のような型には、終わりがない
const MAX_TYPES: usize = 200;

/// `ty`型の値の後始末をする時に、`Drop`が、値が持つ参照を使ったり、クロージャを呼び出したりするか
pub(super) fn runs_closure_on_drop(p: &Program, ty: &Type) -> bool {
    p.needs_drop(ty) == NeedsDrop::Yes && carries(p, ty) && drops_holder(p, ty, &mut vec![])
}

/// `visited`は、既に調べた型
fn drops_holder(p: &Program, ty: &Type, visited: &mut Vec<Type>) -> bool {
    if visited.contains(ty) {
        return false;
    }
    if visited.len() == MAX_TYPES || p.has_drop(ty) && carries(p, ty) {
        return true;
    }
    visited.push(ty.clone());
    let mut contents = ty.contents().into_iter();
    if contents.any(|ty| drops_holder(p, &ty.get_type(), visited)) {
        return true;
    }
    let is_struct = matches!(ty, Type::Class(ClassKind::Struct, None, ..));
    let fields = is_struct.then(|| p.struct_fields(ty)).flatten();
    let mut fields = fields.into_iter().flatten();
    fields.any(|field| drops_holder(p, &field.borrow().ty.get_type(), visited))
}
