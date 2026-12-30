//! 型の値が持つことができる、参照とクロージャ

use crate::analysis::borrow::Hold;
use crate::dotnet::assembly::strip_arity;
use crate::program::Program;
use crate::program::class::ClassKind;
use crate::program::drops::NeedsDrop;
use crate::program::traits::send::{is_iterator, runs_on_thread};
use crate::program::types::{RefKind, Type};
use crate::standard::is_std;
use std::ops::RangeInclusive;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(super) struct Content {
    /// `&&mut T`の場合は、外側から順番に`&`と`&mut`。`&[T]`は、値への`&`として数える
    pub(super) refs: Vec<RefKind>,
    /// `Vec<&T>`のように、値の中に参照が入っているか。イテレータが、元の`Vec`を参照していることも含む
    pub(super) has_inner: bool,
    pub(super) has_closure: bool,
    /// `dyn Trait`の値。型からは分からない参照を持つことがあるので、クロージャと同じように、関数が終わった後は使えない
    pub(super) has_dyn: bool,
    /// .NETのオブジェクト。作った時に渡したクロージャを、後で呼び出すことがある
    pub(super) has_object: bool,
    /// クロージャやイテレータを入れて、後で取り出すことができる、.NETのコレクション
    pub(super) is_store: bool,
}

impl Content {
    pub(super) fn new(p: &Program, ty: &Type) -> Self {
        let mut content = Content::default();
        let mut ty = ty.clone();
        while let Type::Ptr(kind, target) = ty {
            content.refs.push(kind);
            ty = target.get_type();
        }
        // `&Vec<T>`から変換した`&[T]`は、`&Vec<T>`と同じ参照を持つ
        content
            .refs
            .extend(ty.slice_item().map(|_| RefKind::Shared));
        content.add(p, &ty, &mut vec![], false);
        content
    }

    /// .NETの`Object`に入れた値が持つもの
    pub(super) fn object() -> Self {
        Content {
            has_inner: true,
            has_closure: true,
            has_object: true,
            ..Content::default()
        }
    }

    /// `outer`は、調べた型の名前。型引数は別に調べるので、同じ定義を繰り返し調べなくてもよい。
    /// `is_hidden`は、標準ライブラリの型の中だけで使う値かどうか
    fn add(
        &mut self,
        p: &Program,
        ty: &Type,
        outer: &mut Vec<(Vec<String>, String)>,
        is_hidden: bool,
    ) {
        if matches!(ty, Type::Fn(..) | Type::Closure(..) | Type::Action(..)) {
            self.has_closure = true;
            return;
        }
        let is_dyn = matches!(ty, Type::Dyn(_));
        self.has_closure |= is_dyn;
        // 別のスレッドで使える値は、参照を持たない
        if is_dyn && p.find_local(ty).is_none() {
            return;
        }
        let mut inner = Content::default();
        // `dyn Iterator<Item = &T>`のように、参照を持つことが分かる型もある
        for ty in ty.contents() {
            inner.add(p, &ty.get_type(), outer, is_hidden);
        }
        inner.has_dyn |= is_dyn;
        if let Type::Class(kind, Some(_), path, name, ..) = ty
            && !is_hidden
        {
            let is_view = is_view(path, name);
            inner.is_store |= inner.can_hold_any() && !is_view && *kind != ClassKind::Struct;
            inner.has_inner |= is_view;
            inner.has_object |= *kind != ClassKind::Struct;
            if *ty == Type::system_class("Object") {
                inner = Content::object();
            }
        }
        self.has_inner |= inner.has_inner || is_iterator(ty) || matches!(ty, Type::Ptr(..));
        self.has_closure |= inner.has_closure;
        self.has_dyn |= inner.has_dyn;
        self.has_object |= inner.has_object;
        self.is_store |= inner.is_store;
        if is_iterator(ty) {
            return;
        }
        let Type::Class(kind, dll, path, name, ..) = ty else {
            return;
        };
        if dll.is_some() {
            self.has_closure |= *kind != ClassKind::Struct && is_delegate(p, ty);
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
                self.add(p, &field.borrow().ty.get_type(), outer, is_std(path));
            }
        }
    }

    /// 参照かクロージャを持つ型か。.NETのクラスは、渡されたクロージャを持つことがあるが、多くは持たないので含まない
    pub(super) fn holds(&self) -> bool {
        self.has_reference() || self.has_closure
    }

    /// 参照かクロージャを持つことができるか。何を持っているのか分からない、.NETのオブジェクトも含む
    pub(super) fn can_hold_any(&self) -> bool {
        self.holds() || self.has_object
    }

    /// 他の場所を指すことが、型から分かるか
    pub(super) fn has_reference(&self) -> bool {
        !self.refs.is_empty() || self.has_inner
    }

    /// `hold`の持ち方ができるか
    pub(super) fn can_hold(&self, hold: Hold) -> bool {
        match hold {
            Hold::Reference(target) => target < self.refs.len(),
            Hold::Inner => self.has_inner || self.has_dyn,
            Hold::Captured | Hold::Closure => self.has_closure || self.has_object,
        }
    }

    /// 値の中にある参照`hold`を、取り出した値の持ち方。クロージャの場合は、クロージャのまま持つ
    pub(super) fn taken(&self, hold: Hold) -> impl Iterator<Item = Hold> {
        let is_inner = hold == Hold::Inner;
        // 何重の参照の先にあったのかは分からないので、使い終わるのが最も遅いものにする
        let reference = (is_inner && !self.refs.is_empty()).then_some(Hold::Reference(0));
        let same = (!matches!(hold, Hold::Reference(_)) && self.can_hold(hold)).then_some(hold);
        [reference, same].into_iter().flatten()
    }

    /// 参照`hold`を、この型の値に、分からない方法で入れた場合の持ち方
    pub(super) fn received(&self, hold: Hold) -> impl Iterator<Item = Hold> {
        let is_reference = matches!(hold, Hold::Reference(_) | Hold::Inner);
        let depth = if is_reference { self.refs.len() } else { 0 };
        let inner = (is_reference && self.has_inner).then_some(Hold::Inner);
        let captured = if is_reference { Hold::Captured } else { hold };
        let captured = Some(captured).filter(|hold| self.can_hold(*hold));
        (0..depth).map(Hold::Reference).chain(inner).chain(captured)
    }

    /// 参照を除いたもの
    pub(super) fn inner(&self) -> Self {
        Content {
            refs: vec![],
            ..self.clone()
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
    Content::new(p, ty).can_hold_any()
}

/// 参照を使うクロージャや、元のコレクションへの参照を持つことがある、.NETの型か。
/// 別のスレッドで呼び出すデリゲートには、参照を使うクロージャを入れられない
pub fn may_hold_reference(p: &Program, ty: &Type) -> bool {
    let Type::Class(_, Some(_), path, name, ..) = ty else {
        return false;
    };
    *ty == Type::system_class("Object")
        || is_view(path, name)
        || is_delegate(p, ty) && !runs_on_thread(ty)
}

/// .NETのデリゲートか。既に読み込んだライブラリだけを調べて、ライブラリを使わないプログラムのコンパイルを遅くしない
fn is_delegate(p: &Program, ty: &Type) -> bool {
    *ty == Type::system_class("EventHandler")
        || p.loaded_library()
            .is_some_and(|library| library.delegate(ty).is_some())
}

/// 繰り返したり、値を取り出したりする時に初めて、元のコレクションを読む、.NETの型か
fn is_view(path: &[String], name: &str) -> bool {
    // `List`1/Enumerator`のように、他の型の中にある型もある
    let name = strip_arity(name.rsplit('/').next().unwrap_or(name));
    match &path.join(".")[..] {
        "System.Linq" => true,
        "System.Collections" | "System.Collections.Generic" => {
            name == "Enumerator" || name.starts_with('I') && !name.ends_with("Comparer")
        }
        "System.Collections.ObjectModel" => name == "Collection" || name.starts_with("ReadOnly"),
        "System.ComponentModel" => name == "BindingList",
        "System" => matches!(name, "ArraySegment" | "Memory" | "ReadOnlyMemory"),
        _ => false,
    }
}

/// 調べる型の数の上限。`struct A<T> { next: Option<Box<A<(T, T)>>> }`のような型には、終わりがない
const MAX_TYPES: usize = 200;

/// `ty`型の値の後始末をする時に、`Drop`が、値が持つ参照を使ったり、クロージャを呼び出したりするか
pub(super) fn runs_closure_on_drop(p: &Program, ty: &Type) -> bool {
    p.needs_drop(ty) == NeedsDrop::Yes && holds(p, ty) && drops_holder(p, ty, &mut vec![])
}

fn holds(p: &Program, ty: &Type) -> bool {
    Content::new(p, ty).holds()
}

/// `visited`は、既に調べた型
fn drops_holder(p: &Program, ty: &Type, visited: &mut Vec<Type>) -> bool {
    if visited.contains(ty) {
        return false;
    }
    let is_dyn = matches!(ty, Type::Dyn(_));
    if visited.len() == MAX_TYPES || (is_dyn || p.has_drop(ty)) && holds(p, ty) {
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
