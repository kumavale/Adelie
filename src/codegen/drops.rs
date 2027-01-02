//! 使い終わった値の後始末
//!
//! 後始末が必要な値を入れた場所を、`Slot`で表す。値が入ると`Inst::Own`、他の場所に移動すると`Inst::Disown`、
//! スコープが終わると`Inst::Drop`を出力する。値が入っているかどうかは、分岐によって変わることもあるので、
//! 実行時に、`Slot`ごとに用意した変数で調べる。
//!
//! 関数の本体は、全体を1つの`.try`で囲み、例外によって抜ける場合は、`fault`で残っている値の後始末をする。
//! 例外を受け取れるのは、別の関数を呼び出す`std::exception::catch`だけなので、途中のスコープで分ける必要はない。
//! `finally`は、例外が発生しない場合も遅くなるので使わない。`return`で抜ける場合の後始末は、`.try`の終わりで行う。
//!
//! これらの命令は、プログラムの全体を生成した後で、`expand`で実際の命令に置き換える。後始末が必要な型を
//! 使わないプログラムでは、全て取り除く。型引数によって決まる場合は、後始末をする関数としない関数を出力して、
//! 実行時に選ぶ

use crate::analysis::node_type::type_of;
use crate::codegen::debug::{push_il_enter_scope, push_il_leave_scope};
use crate::codegen::field::{field_address, push_il_ldfld};
use crate::codegen::il::{IlClass, IlFunc, IlFuncKind};
use crate::codegen::inst::{Either, IlField, IlMethod, Inst};
use crate::codegen::operator::box_content;
use crate::codegen::variable::gen_il_variable;
use crate::program::Program;
use crate::program::drops::NeedsDrop;
use crate::program::il_types::il_type_args;
use crate::program::object::Object;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{Access, Node, NodeKind, UnaryOpKind};
use std::cell::RefCell;
use std::collections::{BTreeSet, HashMap};
use std::rc::Rc;

type Variable = Rc<RefCell<Object>>;

/// 後始末をする値を入れた場所の番号
pub type SlotId = usize;

/// 後始末をする値を入れた場所
#[derive(Clone, Debug)]
pub struct Slot {
    /// 値を積む命令
    load: Vec<Inst>,
    /// スタックにある値の後始末をする命令
    drop: Vec<Inst>,
    /// 値を入れるために、新しく宣言する変数の、ILでの型。他の変数に入っている場合は`None`
    local: Option<String>,
    /// 後始末が必要な場合がある、型引数のILでの型。必ず必要な場合は空になる
    params: Vec<String>,
    /// 値の一部を移動した後の、残りの部分を入れた場所。元の値と同じ時に後始末する
    rest: Vec<SlotId>,
}

/// `Slot`の値の後始末をする時
#[derive(Clone, Copy)]
enum Until {
    /// 最も内側のスコープが終わる時
    ScopeEnd,
    /// 最も内側の、変数のスコープが終わる時
    VariableScopeEnd,
    /// 別の`Slot`の値と同じ時
    End(SlotId),
}

impl Until {
    /// `is_extended`は、変数と同じ時まで残すか
    fn new(is_extended: bool) -> Self {
        if is_extended {
            Until::VariableScopeEnd
        } else {
            Until::ScopeEnd
        }
    }
}

/// 値を使い終わる場所が同じもの
#[derive(Debug)]
struct Scope {
    /// 変数のスコープか。そうではない場合は、一時的な値だけが入る
    has_variables: bool,
    slots: Vec<SlotId>,
}

/// 変数の中の、別々に移動することがある部分
#[derive(Debug)]
struct Part {
    path: Vec<String>,
    slot: SlotId,
}

/// 生成中の関数で、後始末をする値
#[derive(Debug, Default)]
pub struct Drops {
    slots: Vec<Slot>,
    scopes: Vec<Scope>,
    /// 変数の番号と、仮引数かどうか
    variables: HashMap<(usize, bool), Vec<Part>>,
    /// メソッドやフィールドの前にある、最後に生成した式の値を入れた場所
    receiver: Option<Temporary>,
    /// 次に生成する式の値を、変数のスコープが終わるまで残すか
    extends: bool,
}

/// 一時的な値を入れた場所と、その型
pub type Temporary = (SlotId, Type);

/// 値を移動する場所
pub enum Moved {
    Slots(Vec<SlotId>),
    /// `f().x`のような、一時的な値の一部
    Temporary(Vec<String>),
}

/// `ty`型の値の後始末が必要な場合がある、型引数の、ILでの型。必ず必要な場合は空になる
fn droppable_params(p: &Program, ty: &Type) -> Vec<String> {
    fn collect(p: &Program, ty: &Type, params: &mut Vec<String>) {
        match ty {
            Type::Param(_) => {
                let ty = p.localize_il(ty.to_ilstr());
                if !params.contains(&ty) {
                    params.push(ty);
                }
            }
            ty => ty
                .contents()
                .iter()
                .for_each(|ty| collect(p, &ty.get_type(), params)),
        }
    }
    let mut params = vec![];
    if needs_drop(p, ty) == NeedsDrop::Maybe {
        collect(p, ty, &mut params);
    }
    params
}

/// 標準ライブラリにある、`ty`型の値についての関数
fn runtime_fn(name: &str, ty: &Type, params: &[&str]) -> Inst {
    Inst::Call(IlMethod {
        type_args: il_type_args(&[RRType::new(ty.clone())]),
        ..IlMethod::new("void", "[adelie_std]'std'", name, params)
    })
}

/// 生成中の関数で、`ty`型の値の後始末が必要か
fn needs_drop(p: &Program, ty: &Type) -> NeedsDrop {
    if p.is_in_runtime() {
        return NeedsDrop::No;
    }
    p.needs_drop(ty)
}

pub fn is_droppable(p: &Program, ty: &Type) -> bool {
    needs_drop(p, ty) != NeedsDrop::No
}

/// `ty`型の値の後始末をしない場合は`plain`、する場合は`dropping`になる命令を出力する
fn push_il_either(p: &Program, ty: &Type, plain: Inst, dropping: Inst) {
    let localize = |mut inst: Inst| {
        inst.convert_types(|ty| *ty = p.localize_il(std::mem::take(ty)));
        inst
    };
    p.push_il(Inst::Either(Box::new(Either {
        plain: localize(plain),
        dropping: localize(dropping),
        params: droppable_params(p, ty),
    })));
}

/// スタックにある`ty`型の値の後始末をする
fn push_il_drop_value(p: &Program, ty: &Type) {
    match ty {
        Type::Vec(ty) | Type::Array(ty, _) => p.push_il_insts(&drop_items(&ty.get_type())),
        ty => p.push_il(runtime_fn("drop", ty, &["!!0"])),
    }
}

/// スタックにある`Vec`か配列の、`ty`型の全ての値の後始末をする命令
fn drop_items(ty: &Type) -> [Inst; 3] {
    let [back, drop] = drop_rest(ty, 0);
    [Inst::LdcI4(0), back, drop]
}

/// スタックにある`Vec`か配列の、スタックにある番号から後ろの、`ty`型の値の後始末をする命令。末尾の`back`個は残す
fn drop_rest(ty: &Type, back: usize) -> [Inst; 2] {
    let items = "class [System.Runtime]System.Collections.Generic.IList`1<!!0>";
    let drop = runtime_fn("drop_items", ty, &[items, "int32", "int32"]);
    [Inst::LdcI4(back as i32), drop]
}

/// `place`がアドレスを積む場所にある、`ty`型の値の後始末をする命令を、値を1つずつ`drops`に加える。
/// 長いリストでもスタックが足りるように、型が分かっている場合は、`<drop>`を直接呼び出す
pub fn drop_place(p: &Program, ty: &Type, place: Vec<Inst>, drops: &mut Vec<Vec<Inst>>) {
    if p.needs_drop(ty) == NeedsDrop::No {
        return;
    }
    let then = |insts: &[Inst]| [&place, insts].concat();
    match ty {
        Type::Class(..) | Type::Owned(_) => {
            let drop = IlMethod::instance("void", &ty.to_il_owner(), "<drop>", &[]);
            drops.push(then(&[Inst::Call(drop)]));
        }
        Type::Tuple(_) => {
            for field in p.struct_fields(ty).unwrap_or_default() {
                let field = field.borrow();
                let place = then(&field_address(ty, &field));
                drop_place(p, &field.ty.get_type(), place, drops);
            }
        }
        Type::Box(content) => {
            let place = then(&[Inst::Ldobj(ty.to_ilstr()), Inst::Ldflda(box_content(ty))]);
            drop_place(p, &content.get_type(), place, drops);
        }
        Type::Vec(item) | Type::Array(item, _) => {
            let items = then(&[Inst::Ldobj(ty.to_ilstr())]);
            drops.push([&items[..], &drop_items(&item.get_type())].concat());
        }
        ty => drops.push(then(&[runtime_fn("drop_at", ty, &["!!0&"])])),
    }
}

/// スタックにある`ty`型の値を捨てる
pub fn push_il_discard(p: &Program, ty: &Type) {
    if is_droppable(p, ty) {
        push_il_either(p, ty, Inst::Pop, runtime_fn("drop", ty, &["!!0"]));
    } else {
        p.push_il(Inst::Pop);
    }
}

/// スタックにある、置き換える`ty`型の値のアドレスと、新しい値を使って、値を置き換える
pub fn push_il_replace(p: &Program, ty: &Type, plain: Inst) {
    if is_droppable(p, ty) {
        push_il_either(p, ty, plain, runtime_fn("store", ty, &["!!0&", "!!0"]));
    } else {
        p.push_il(plain);
    }
}

/// スタックにある`Vec`か配列、番号、新しい値、ソースの中の場所を使って、`ty`型の要素を置き換える。
/// `items`は、`Vec`か配列の、ILでの型
pub fn push_il_replace_item(p: &Program, items: &str, ty: &Type) {
    let params = [items, "int32", "!!0", "string"];
    let plain = runtime_fn("set_item", ty, &params);
    if !is_droppable(p, ty) {
        return p.push_il(plain);
    }
    push_il_either(p, ty, plain, runtime_fn("store_item", ty, &params));
}

/// `until`に後始末をする場所を加える
fn push_slot(p: &Program, slot: Slot, until: Until) -> SlotId {
    let mut drops = p.drops.borrow_mut();
    let id = drops.slots.len();
    drops.slots.push(slot);
    let is_variable = match until {
        Until::End(other) => {
            drops.slots[other].rest.push(id);
            return id;
        }
        Until::ScopeEnd => false,
        Until::VariableScopeEnd => true,
    };
    let scope = drops
        .scopes
        .iter_mut()
        .rfind(|scope| !is_variable || scope.has_variables);
    scope.expect("no scope").slots.push(id);
    id
}

/// `load`が積む`ty`型の値の後始末をする場所。必要ない場合は`None`
fn new_slot(p: &Program, ty: &Type, until: Until, load: impl FnOnce()) -> Option<SlotId> {
    if !is_droppable(p, ty) {
        return None;
    }
    let slot = Slot {
        load: p.capture_il(load),
        drop: p.capture_il(|| push_il_drop_value(p, ty)),
        local: None,
        params: droppable_params(p, ty),
        rest: vec![],
    };
    Some(push_slot(p, slot, until))
}

/// 関数の生成を始める
pub fn begin_function(p: &Program) {
    p.drops.take();
    enter_block(p);
}

/// 関数の生成を終えて、後始末をする場所を返す
pub fn end_function(p: &Program) -> Vec<Slot> {
    leave_scope(p);
    p.drops.take().slots
}

/// 変数のスコープに入る
pub fn enter_block(p: &Program) {
    p.drops.borrow_mut().scopes.push(Scope {
        has_variables: true,
        slots: vec![],
    });
    push_il_enter_scope(p);
}

/// 文や条件のように、一時的な値を使い終わるまでのスコープに入る
pub fn enter_statement(p: &Program) {
    p.drops.borrow_mut().scopes.push(Scope {
        has_variables: false,
        slots: vec![],
    });
}

/// 最も内側のスコープから出る。残っている値の後始末をする
pub fn leave_scope(p: &Program) {
    let count = p.drops.borrow().scopes.len();
    push_il_drop_scopes(p, count - 1);
    let scope = p.drops.borrow_mut().scopes.pop();
    if scope.is_some_and(|scope| scope.has_variables) {
        push_il_leave_scope(p);
    }
}

/// 入っているスコープの数
pub fn scope_count(p: &Program) -> usize {
    p.drops.borrow().scopes.len()
}

/// 外側から`base`個のスコープを残して抜ける時に、残っている値の後始末をする
pub fn push_il_drop_scopes(p: &Program, base: usize) {
    for scope in p.drops.borrow().scopes[base..].iter().rev() {
        for slot in scope.slots.iter().rev() {
            p.push_il(Inst::Drop(*slot));
        }
    }
}

/// `let x = &f();`のように、変数に入れる`init`が一時的な値の参照の場合は、その値を、変数と同じ時まで残す
pub fn extend_temporary(p: &Program, init: &Node) {
    let is_ref = matches!(
        init.kind,
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Ref(_),
            ..
        }
    );
    p.drops.borrow_mut().extends = is_ref;
}

/// `node`の値を、`extend_temporary`によって残すか。`&f().x`のような式では、`f()`の値を残す
pub fn take_extends(p: &Program, node: &Node) -> bool {
    let is_part = matches!(
        node.kind,
        NodeKind::Field { .. }
            | NodeKind::ArrayRef { .. }
            | NodeKind::UnaryOp {
                kind: UnaryOpKind::Ref(_) | UnaryOpKind::Deref,
                ..
            }
    ) || node.is_slicing();
    !is_part && std::mem::take(&mut p.drops.borrow_mut().extends)
}

/// 残っている値の後始末をする
fn push_il_drop(p: &Program, slots: &[SlotId]) {
    slots.iter().for_each(|slot| p.push_il(Inst::Drop(*slot)));
}

pub fn push_il_own(p: &Program, slots: &[SlotId]) {
    slots.iter().for_each(|slot| p.push_il(Inst::Own(*slot)));
}

pub fn push_il_disown(p: &Program, slots: &[SlotId]) {
    slots.iter().for_each(|slot| p.push_il(Inst::Disown(*slot)));
}

/// スタックにある`ty`型の値を、`store`で`slots`に入れる。元の値の後始末は、新しい値を計算した後で行う
pub fn push_il_assign(p: &Program, ty: &Type, slots: &[SlotId], store: impl FnOnce()) {
    // 元の値の後始末で例外が発生した場合は、新しい値の後始末をする
    let new = (!slots.is_empty()).then(|| guard(p, ty, false)).flatten();
    push_il_drop(p, slots);
    store();
    push_il_own(p, slots);
    release(
        p,
        &new.map(|(slot, _)| slot).into_iter().collect::<Vec<_>>(),
    );
}

/// 値を入れた文の中で、必ず他の場所に移動した`slots`を、スコープから取り除く
fn release(p: &Program, slots: &[SlotId]) {
    push_il_disown(p, slots);
    for scope in &mut p.drops.borrow_mut().scopes {
        scope.slots.retain(|slot| !slots.contains(slot));
    }
}

/// `ty`型の値のうち、`moved`にある部分とは別に移動しない部分に分ける。`path`は、`ty`型の値がある場所
fn split(
    p: &Program,
    ty: &Type,
    path: &[String],
    moved: &BTreeSet<Vec<String>>,
    parts: &mut Vec<(Vec<String>, Type)>,
) {
    let has_moved_part = moved
        .iter()
        .any(|moved| moved.len() > path.len() && moved.starts_with(path));
    if !has_moved_part {
        parts.push((path.to_vec(), ty.clone()));
        return;
    }
    let then = |segment: &str| [path, &[segment.to_string()]].concat();
    if let Type::Box(ty) = ty {
        return split(p, &ty.get_type(), &then("*"), moved, parts);
    }
    for field in p.struct_fields(ty).unwrap_or_default() {
        let field = field.borrow();
        split(p, &field.ty.get_type(), &then(&field.name), moved, parts);
    }
}

/// スタックにある`ty`型の値を、`path`の部分の値に置き換える
fn push_il_part(p: &Program, ty: &Type, path: &[String]) {
    let mut ty = ty.clone();
    for segment in path {
        ty = match &ty {
            Type::Box(content) => {
                p.push_il(Inst::Ldfld(box_content(&ty)));
                content.get_type()
            }
            _ => {
                let (owner, field) = p.find_field(&ty, segment).unwrap();
                push_il_ldfld(p, Access::Value, &owner, &field.borrow());
                field.borrow().ty.get_type()
            }
        };
    }
}

/// コードを生成しているクロージャが、外側から参照している変数か
pub fn is_captured(p: &Program, obj: &Object) -> bool {
    let closure = p.current_closure.borrow();
    closure
        .as_ref()
        .is_some_and(|closure| closure.captures(obj))
}

/// 変数`obj`の後始末をするか。クロージャが参照する変数は、クロージャをいつまで使うのか分からないので、
/// 使い終わった後で使っても問題のない、.NETのクラスの値だけを、変数を宣言した関数で後始末する
fn is_tracked(p: &Program, obj: &Object) -> bool {
    match needs_drop(p, &obj.ty.get_type()) {
        NeedsDrop::No => false,
        NeedsDrop::Dispose => !is_captured(p, obj),
        _ => !obj.is_captured(),
    }
}

/// 変数を宣言する
pub fn declare(p: &Program, obj: &Object) {
    let key = (obj.offset, obj.is_param());
    let ty = obj.ty.get_type();
    // `A(x) | B(x)`のように、同じ変数を複数の場所に書くこともある
    if !is_tracked(p, obj) || p.drops.borrow().variables.contains_key(&key) {
        return;
    }
    let mut parts = vec![];
    split(p, &ty, &[], &obj.moved_parts, &mut parts);
    let new_part = |(path, part_ty): (Vec<String>, Type)| {
        let slot = new_slot(p, &part_ty, Until::VariableScopeEnd, || {
            gen_il_variable(p, Access::Value, obj);
            push_il_part(p, &ty, &path);
        })?;
        Some(Part { path, slot })
    };
    // スコープの終わりには、後ろの場所から後始末するので、フィールドの順番になるように、逆に並べる
    let parts = parts.into_iter().rev().filter_map(new_part).collect();
    p.drops.borrow_mut().variables.insert(key, parts);
}

/// 変数`obj`の、`path`の部分の値を入れた場所。フィールドの順番に並べる
pub fn find_slots(p: &Program, obj: &Object, path: &[String]) -> Vec<SlotId> {
    if !is_tracked(p, obj) {
        return vec![];
    }
    let drops = p.drops.borrow();
    let parts = drops.variables.get(&(obj.offset, obj.is_param()));
    let parts = parts.into_iter().flatten();
    let parts = parts.filter(|part| part.path.starts_with(path));
    parts.rev().map(|part| part.slot).collect()
}

/// 変数を宣言して、値が入っていることにする
pub fn declare_owned(p: &Program, obj: &Object) {
    declare(p, obj);
    push_il_own(p, &find_slots(p, obj, &[]));
}

/// 場所を表す式の値が入っている変数と、その中のパス。一時的な値の場合は、変数が`None`になる。
/// 参照や`Vec`の先にある場合は、全体が`None`になる
pub fn root_of(p: &Program, node: &Node) -> Option<(Option<Variable>, Vec<String>)> {
    let (expr, segment) = match &node.kind {
        NodeKind::Variable { obj } => return Some((Some(Rc::clone(obj)), vec![])),
        NodeKind::Field {
            expr,
            ident,
            derefs,
        } => (expr.dereferenced(derefs).into_owned(), ident.as_str()),
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Deref,
            expr,
        } => ((**expr).clone(), "*"),
        NodeKind::ArrayRef { .. } => return None,
        _ => return Some((None, vec![])),
    };
    if matches!(type_of(p, &expr), Some(Type::Ptr(..))) {
        return None;
    }
    let (root, mut path) = root_of(p, &expr)?;
    path.push(segment.to_string());
    Some((root, path))
}

/// 場所を表す式`node`の値を使う時に、移動する場所。移動しないか、後始末が必要ない場合は`None`
pub fn find_moved(p: &Program, node: &Node) -> Option<Moved> {
    if !node.denotes_place() || !type_of(p, node).is_some_and(|ty| is_droppable(p, &ty)) {
        return None;
    }
    match root_of(p, node)? {
        (Some(obj), path) => Some(Moved::Slots(find_slots(p, &obj.borrow(), &path))),
        (None, path) => Some(Moved::Temporary(path)),
    }
}

/// 代入の左辺`node`が表す、変数の一部。全体を別々に後始末する場合だけ、その場所を返す
pub fn find_assigned(p: &Program, node: &Node) -> Vec<SlotId> {
    match root_of(p, node) {
        Some((Some(obj), path)) => find_slots(p, &obj.borrow(), &path),
        _ => vec![],
    }
}

/// `find_moved`で調べた場所の値を積んだ後の処理
pub fn push_il_moved(p: &Program, moved: Moved) {
    match moved {
        Moved::Slots(slots) => push_il_disown(p, &slots),
        Moved::Temporary(path) => {
            if let Some(temporary) = take_receiver(p) {
                push_il_disown_part(p, &temporary, &path);
            }
        }
    }
}

/// 一時的な値の、`path`の部分を移動した後の処理。残りの部分は、元の値と同じ時に後始末する
pub fn push_il_disown_part(p: &Program, (slot, ty): &Temporary, path: &[String]) {
    push_il_disown(p, &[*slot]);
    let mut parts = vec![];
    split(p, ty, &[], &BTreeSet::from([path.to_vec()]), &mut parts);
    let load = p.drops.borrow().slots[*slot].load.clone();
    for (rest, rest_ty) in parts.into_iter().rev().filter(|(rest, _)| rest != path) {
        own_part(p, &rest_ty, Some(*slot), || {
            p.push_il_insts(&load);
            push_il_part(p, ty, &rest);
        });
    }
}

/// メソッドやフィールドの前にある、最後に生成した式の値を入れた場所
pub fn take_receiver(p: &Program) -> Option<Temporary> {
    p.drops.borrow_mut().receiver.take()
}

pub fn set_receiver(p: &Program, receiver: Option<Temporary>) {
    p.drops.borrow_mut().receiver = receiver;
}

/// 変数`name`に入れた一時的な値を、スコープが終わる時に後始末する。
/// `is_extended`の場合は、変数のスコープになる
pub fn own_temporary(p: &Program, name: &str, ty: &Type, is_extended: bool) -> Option<Temporary> {
    let slot = new_slot(p, ty, Until::new(is_extended), || {
        p.push_il(Inst::Ldloc(name.to_string()))
    })?;
    push_il_own(p, &[slot]);
    Some((slot, ty.clone()))
}

/// スタックにある`ty`型の値を残したまま、`own_temporary`と同じように後始末する
pub fn guard(p: &Program, ty: &Type, is_extended: bool) -> Option<Temporary> {
    let id = p.drops.borrow().slots.len();
    let slot = new_slot(p, ty, Until::new(is_extended), || {
        p.push_il(Inst::Ldloc(local_name(id)))
    })?;
    p.drops.borrow_mut().slots[slot].local = Some(p.localize_il(ty.to_ilstr()));
    p.push_il(Inst::Guard(slot));
    Some((slot, ty.clone()))
}

/// `load`が積む値の後始末をする命令`drop`を、最も内側のスコープが終わる時に実行する。型引数に関わらず、必ず必要になる
pub fn own_foreign(p: &Program, load: &[Inst], drop: &[Inst]) {
    let slot = Slot {
        load: load.to_vec(),
        drop: p.capture_il(|| p.push_il_insts(drop)),
        local: None,
        params: vec![],
        rest: vec![],
    };
    let slot = push_slot(p, slot, Until::ScopeEnd);
    push_il_own(p, &[slot]);
}

/// `Vec`か配列を入れた変数`items`の、`index`番目から後ろの値を、最も内側のスコープが終わる時に後始末する
pub fn own_rest(p: &Program, items: &str, index: &str, ty: &Type) {
    let slot = new_slot(p, ty, Until::ScopeEnd, || {
        p.push_il(Inst::Ldloc(items.to_string()));
        p.push_il(Inst::Ldloc(index.to_string()));
    });
    let Some(slot) = slot else { return };
    own_items(p, slot, ty, 0);
}

/// `load`が積む`Vec`か配列の`ty`型の要素のうち、先頭の`front`個と末尾の`back`個を除いたものを、`own_part`と同じように後始末する
pub fn own_middle(
    p: &Program,
    ty: &Type,
    whole: Option<SlotId>,
    (front, back): (usize, usize),
    load: impl FnOnce(),
) {
    let slot = new_slot(p, ty, whole.map_or(Until::ScopeEnd, Until::End), || {
        load();
        p.push_il(Inst::LdcI4(front as i32));
    });
    if let Some(slot) = slot {
        own_items(p, slot, ty, back);
    }
}

/// `slot`の、`Vec`か配列と番号を積む命令の後で、`drop_rest`によって後始末する
fn own_items(p: &Program, slot: SlotId, ty: &Type, back: usize) {
    let drop = p.capture_il(|| p.push_il_insts(&drop_rest(ty, back)));
    p.drops.borrow_mut().slots[slot].drop = drop;
    push_il_own(p, &[slot]);
}

/// `load`が積む`ty`型の値を、`whole`の値と同じ時に後始末する。`None`の場合は、最も内側のスコープが終わる時になる
pub fn own_part(p: &Program, ty: &Type, whole: Option<SlotId>, load: impl FnOnce()) {
    let slot = new_slot(p, ty, whole.map_or(Until::ScopeEnd, Until::End), load);
    push_il_own(p, slot.as_slice());
}

/// 関数を呼び出す前に、引数などをスタックに順番に積んでいる間の値。
/// 後ろの式で`return`や例外によって抜ける場合は、先に積んだ値の後始末をする
pub struct Operands {
    /// 途中で抜ける可能性がある、最後の式の番号
    last_fallible: Option<usize>,
    count: usize,
    slots: Vec<SlotId>,
}

impl Operands {
    /// `nodes`の前に、別の値を`before`個積む
    pub fn new(nodes: &[Node], before: usize) -> Self {
        /// 必ず値になる式か
        fn is_infallible(node: &Node) -> bool {
            match &node.kind {
                NodeKind::Integer { .. }
                | NodeKind::Float { .. }
                | NodeKind::String { .. }
                | NodeKind::Lambda { .. }
                | NodeKind::Variable { .. }
                | NodeKind::Path { .. } => true,
                NodeKind::Field { expr, .. }
                | NodeKind::UnaryOp {
                    kind: UnaryOpKind::Ref(_),
                    expr,
                } => is_infallible(expr),
                _ => false,
            }
        }
        Operands {
            last_fallible: nodes
                .iter()
                .rposition(|node| !is_infallible(node))
                .map(|i| i + before),
            count: 0,
            slots: vec![],
        }
    }

    /// `ty`型の値を積んだ後の処理
    pub fn push(&mut self, p: &Program, ty: &Type) {
        if self.last_fallible > Some(self.count) {
            self.slots.extend(guard(p, ty, false).map(|(slot, _)| slot));
        }
        self.count += 1;
    }

    /// 既に`slot`に入れた値を積んだ後の処理
    pub fn push_owned(&mut self, slot: SlotId) {
        self.slots.push(slot);
        self.count += 1;
    }

    /// 全ての値を積んだ後の処理。値は、呼び出した関数などに移動する
    pub fn finish(self, p: &Program) {
        release(p, &self.slots);
    }
}

/// 値が入っているかどうかを表す変数
fn flag_name(slot: SlotId) -> String {
    format!("owned${slot}")
}

/// `Slot::local`の変数
fn local_name(slot: SlotId) -> String {
    format!("guarded${slot}")
}

/// まだ残っている値の後始末をする命令
fn drop_insts(id: SlotId, slot: &Slot, label: String) -> Vec<Inst> {
    let mut insts = vec![
        Inst::Ldloc(flag_name(id)),
        Inst::Brfalse(label.clone()),
        // 後始末の途中で例外が発生しても、2回は行わない
        Inst::LdcI4(0),
        Inst::Stloc(flag_name(id)),
    ];
    insts.extend(slot.load.iter().cloned());
    insts.extend(slot.drop.iter().cloned());
    insts.push(Inst::Label(label));
    insts
}

/// 後始末をする命令`drops`の途中で例外が発生した場合は、`failed`の命令で例外を取り除いてから、
/// 最初から実行し直して、残りの後始末をする。既に行った後始末は、`drops`の中で飛ばす必要がある
pub fn drop_all(drops: Vec<Inst>, failed: &[Inst]) -> Vec<Inst> {
    const START_LABEL: &str = "IL_drops";
    const END_LABEL: &str = "IL_dropped";
    let mut insts = vec![Inst::Label(START_LABEL.to_string()), Inst::Try];
    insts.extend(drops);
    insts.extend([
        Inst::Leave(END_LABEL.to_string()),
        Inst::Catch("[System.Runtime]System.Exception".to_string()),
    ]);
    insts.extend(failed.iter().cloned());
    insts.extend([
        Inst::Leave(START_LABEL.to_string()),
        Inst::EndTry,
        Inst::Label(END_LABEL.to_string()),
    ]);
    insts
}

/// `func`の本体を、後始末をする命令に置き換える。`is_kept`が成り立たない場所の後始末はしない
fn expand_dropping(func: &mut IlFunc, is_kept: impl Fn(&Slot) -> bool, uses_drop: bool) {
    const RESULT: &str = "result$";
    const EXIT_LABEL: &str = "IL_exit";
    const RETURN_LABEL: &str = "IL_return";
    let returns_value = func.rettype != "void";
    let slots = std::mem::take(&mut func.slots);
    let find = |id: SlotId| Some(&slots[id]).filter(|slot| is_kept(slot));
    let mut seq = 0;
    let mut next_label = || {
        seq += 1;
        format!("IL_kept{seq}")
    };
    let store_result = returns_value.then(|| Inst::Stloc(RESULT.to_string()));
    // 残りの部分がある場合は、フィールドの順番になるように、後ろの場所から後始末する
    let mut drop_all_of = |id: SlotId| {
        let rest = slots[id].rest.iter().rev();
        let ids = std::iter::once(&id).chain(rest);
        let kept = ids.filter_map(|id| Some((*id, find(*id)?)));
        let insts = kept.flat_map(|(id, slot)| drop_insts(id, slot, next_label()));
        insts.collect::<Vec<_>>()
    };
    let mut has_exit = false;
    let mut insts = vec![Inst::Try];
    for inst in std::mem::take(&mut func.insts) {
        match inst {
            Inst::Own(id) if find(id).is_some() => {
                insts.extend([Inst::LdcI4(1), Inst::Stloc(flag_name(id))]);
            }
            Inst::Disown(id) if find(id).is_some() => {
                insts.extend([Inst::LdcI4(0), Inst::Stloc(flag_name(id))]);
            }
            Inst::Guard(id) if find(id).is_some() => insts.extend([
                Inst::Dup,
                Inst::Stloc(local_name(id)),
                Inst::LdcI4(1),
                Inst::Stloc(flag_name(id)),
            ]),
            Inst::Drop(id) => insts.extend(drop_all_of(id)),
            Inst::Own(_) | Inst::Disown(_) | Inst::Guard(_) => (),
            Inst::Either(either) => insts.push(if uses_drop {
                either.dropping
            } else {
                either.plain
            }),
            Inst::Ret => {
                has_exit = true;
                insts.extend(store_result.clone());
                insts.push(Inst::Br(EXIT_LABEL.to_string()));
            }
            inst => insts.push(inst),
        }
    }
    insts.extend(store_result);
    insts.push(Inst::Leave(RETURN_LABEL.to_string()));
    let kept = slots.iter().enumerate().filter(|(_, slot)| is_kept(slot));
    let is_rest = |id: &SlotId| slots.iter().any(|slot| slot.rest.contains(id));
    let wholes = (0..slots.len())
        .rev()
        .filter(|id| !is_rest(id))
        .collect::<Vec<_>>();
    let mut drop_kept = || {
        let drops = wholes.iter().flat_map(|id| drop_all_of(*id));
        drops.collect::<Vec<_>>()
    };
    if has_exit {
        insts.push(Inst::Label(EXIT_LABEL.to_string()));
        insts.extend(drop_kept());
        insts.push(Inst::Leave(RETURN_LABEL.to_string()));
    }
    insts.push(Inst::Fault);
    insts.extend(drop_all(drop_kept(), &[Inst::Pop]));
    insts.extend([
        Inst::Endfault,
        Inst::EndTry,
        Inst::Label(RETURN_LABEL.to_string()),
    ]);
    if returns_value {
        insts.push(Inst::Ldloc(RESULT.to_string()));
        func.locals.push(format!("{} '{RESULT}'", func.rettype));
    }
    for (id, slot) in kept {
        func.locals.push(format!("bool '{}'", flag_name(id)));
        if let Some(ty) = &slot.local {
            func.locals.push(format!("{ty} '{}'", local_name(id)));
        }
    }
    func.insts = insts;
}

/// `func`の本体を、後始末をしない命令に置き換える。
/// `is_kept`は、変数に入れない値の後始末をするか
fn expand_plain(func: &mut IlFunc, is_kept: impl Fn(&Either) -> bool) {
    func.slots.clear();
    let insts = std::mem::take(&mut func.insts).into_iter();
    func.insts = insts
        .filter_map(|inst| match inst {
            Inst::Own(_) | Inst::Disown(_) | Inst::Guard(_) | Inst::Drop(_) => None,
            Inst::Either(either) => Some(if is_kept(&either) {
                either.dropping
            } else {
                either.plain
            }),
            inst => Some(inst),
        })
        .collect();
}

/// 型引数の後始末が必要な場合だけ、`dropping`を呼び出す本体。必要ない場合は、`plain`の命令を実行する
fn choose(class: &IlClass, plain: &IlFunc, dropping: &IlFunc, params: &[&String]) -> Vec<Inst> {
    const DROPPING_LABEL: &str = "IL_dropping";
    let mut insts = vec![];
    for param in params {
        insts.push(Inst::Ldsfld(IlField {
            ty: "bool".to_string(),
            owner: format!("class [adelie_std]'drops`1'<{param}>"),
            name: "needed".to_string(),
        }));
        insts.push(Inst::Brtrue(DROPPING_LABEL.to_string()));
    }
    insts.extend(plain.insts.iter().cloned());
    insts.push(Inst::Ret);
    insts.push(Inst::Label(DROPPING_LABEL.to_string()));
    let is_instance = !dropping.is_static;
    let count = dropping.params.len() + usize::from(is_instance);
    insts.extend((0..count).map(Inst::Ldarg));
    let numbers = |prefix: &str, count: usize| match count {
        0 => String::new(),
        count => {
            let names = (0..count).map(|i| format!("{prefix}{i}"));
            format!("<{}>", names.collect::<Vec<_>>().join(", "))
        }
    };
    insts.push(Inst::Call(IlMethod {
        is_instance,
        rettype: dropping.rettype.clone(),
        owner: class.to_il_owner(&numbers("!", class.generics.len())),
        name: dropping.name.clone(),
        type_args: numbers("!!", dropping.generics.len()),
        // `型 '名前'`の、型だけにする
        params: dropping
            .params
            .iter()
            .map(|param| param.rsplit_once(" '").map_or("", |(ty, _)| ty).to_string())
            .collect(),
    }));
    insts
}

/// `class`の全ての関数の、後始末の命令を置き換える。`uses_drop`は、後始末が必要な型を、プログラムのどこかで使っているか
pub fn expand(class: &mut IlClass, uses_drop: bool) {
    let mut funcs = vec![];
    for mut func in std::mem::take(&mut class.funcs) {
        let is_definite = |slot: &Slot| slot.params.is_empty();
        if func.slots.iter().any(is_definite) {
            expand_dropping(&mut func, |slot| uses_drop || is_definite(slot), uses_drop);
        } else if func.slots.is_empty() || !uses_drop {
            expand_plain(&mut func, |_| uses_drop);
        } else {
            let params = func.slots.iter().flat_map(|slot| slot.params.clone());
            let params = params.collect::<BTreeSet<_>>();
            let mut dropping = IlFunc {
                name: format!("{}<drop>", func.name),
                kind: IlFuncKind::Normal,
                is_inline: false,
                ..func.clone()
            };
            expand_dropping(&mut dropping, |_| true, true);
            // この本体を実行する時に、後始末が必要ないと分かっているのは、`params`だけで決まる型だけ
            expand_plain(&mut func, |either| {
                either.params.is_empty()
                    || either.params.iter().any(|param| !params.contains(param))
            });
            func.insts = choose(class, &func, &dropping, &params.iter().collect::<Vec<_>>());
            funcs.push(dropping);
        }
        funcs.push(func);
    }
    if uses_drop && !class.glue.is_empty() {
        class.interfaces.push("[adelie_std]'droppable'".to_string());
        funcs.append(&mut class.glue);
    }
    class.funcs = funcs;
}
