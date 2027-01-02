//! 変数とフィールド

use crate::error::Place;
use crate::program::argument::DefaultValue;
use crate::program::namespace::Visibility;
use crate::program::types::{RRType, Type};
use std::cell::RefCell;
use std::collections::BTreeSet;
use std::rc::Rc;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ObjectKind {
    Field,
    Local,
    Param,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Object {
    pub name: String,
    pub kind: ObjectKind,
    pub offset: usize,
    pub ty: RRType,
    /// 宣言した時から値が入っているか
    pub assigned: bool,
    pub mutable: bool,
    /// プログラムの中で、値を使う場所の数。代入する場所は含まない
    pub reads: usize,
    /// クロージャが参照する変数の場合は、変数を区別する番号
    pub capture_id: Option<usize>,
    /// 変数の中の、他の場所に移動することがある部分。変数の全体は含まない。値の移動の検査で決まる
    pub moved_parts: BTreeSet<Vec<String>>,
    /// フィールドの公開範囲
    pub vis: Visibility,
    /// ジェネリックな型のフィールドの場合は、型引数を実際の型に置き換える前の型
    pub declared: Option<RRType>,
    /// .NETの`readonly`のフィールドか
    pub is_readonly: bool,
    /// `&T`型の値の代わりに、参照先のアドレスを入れて、参照先の値をコピーしないようにするか。
    /// 参照先が、変数を使い終わるまで同じ場所にある、`&self`や、パターンの変数などで使う。`holds_address`で調べる
    pub is_address: bool,
    /// 自分自身と同じ型の値が中に入るので、`Box`と同じように、値を別の場所に入れるフィールドか
    pub is_indirect: bool,
    /// 標準ライブラリの関数で、`#[caller_location]`を付けた仮引数か。関数を呼び出した場所を受け取る。
    /// 関数を値として使う場合に、デリゲートのインスタンスとして渡せるように、`self`以外の最初の仮引数にする
    pub is_caller_location: bool,
    /// 省略できる仮引数の場合は、省略した時に渡す値
    pub default: Option<Rc<DefaultValue>>,
    /// 宣言に書いた名前の場所。.NETのフィールドと、コンパイラが作った変数の場合は`None`
    pub declared_at: Option<Place>,
}

impl Object {
    pub fn new(name: String, offset: usize, kind: ObjectKind, ty: RRType, mutable: bool) -> Self {
        Object {
            name,
            kind,
            offset,
            ty,
            assigned: false,
            mutable,
            reads: 0,
            capture_id: None,
            moved_parts: BTreeSet::new(),
            vis: Visibility::PUBLIC,
            declared: None,
            is_readonly: false,
            is_address: false,
            is_indirect: false,
            is_caller_location: false,
            default: None,
            declared_at: None,
        }
    }

    /// 仮引数。最初から値が入っている
    pub fn new_param(name: String, offset: usize, ty: RRType, mutable: bool) -> Rc<RefCell<Self>> {
        let mut obj = Object::new(name, offset, ObjectKind::Param, ty, mutable);
        obj.assigned = true;
        Rc::new(RefCell::new(obj))
    }

    pub fn is_mutable(&self) -> bool {
        self.mutable
    }

    /// 値を使わない`_`か
    pub fn is_ignored(&self) -> bool {
        self.name.starts_with(IGNORED_PREFIX)
    }

    /// 式の途中の値を入れるために、コンパイラが作った変数か
    pub fn is_operand(&self) -> bool {
        self.name.starts_with(OPERAND_PREFIX) || self.is_created_object()
    }

    /// `Button { Text: "OK" }`のように作っている、.NETのオブジェクトを入れた変数か
    pub fn is_created_object(&self) -> bool {
        self.name.starts_with(OBJECT_PREFIX)
    }

    /// メソッドの`&self`か`&mut self`か
    pub fn is_self(&self) -> bool {
        self.name == "self"
    }

    pub fn is_param(&self) -> bool {
        self.kind == ObjectKind::Param
    }

    /// フィールドを指定する時に書く、ILでの型。型引数は、番号で表す
    pub fn to_il_field(&self) -> String {
        let ty = self.declared.as_ref().unwrap_or(&self.ty);
        self.stored_as(ty).to_ilstr()
    }

    /// フィールドに入れる値の型
    pub fn stored_ty(&self) -> RRType {
        self.stored_as(&self.ty)
    }

    /// `ty`型の値を、このフィールドに入れる時の型
    fn stored_as(&self, ty: &RRType) -> RRType {
        if self.is_indirect {
            RRType::new(Type::Box(ty.clone()))
        } else {
            ty.clone()
        }
    }

    /// 値の代わりに、参照先のアドレスが入っているか。クロージャには、アドレスは渡せない
    pub fn holds_address(&self) -> bool {
        self.is_address && !self.is_captured() && matches!(self.ty.get_type(), Type::Ptr(..))
    }

    /// クロージャが参照する変数か
    pub fn is_captured(&self) -> bool {
        self.capture_id.is_some()
    }

    /// 関数とクロージャの両方から変更できるように、`library/std.il`の`cell`に値を入れて共有するか。
    /// 変更できない変数は、クロージャを作る時に値が決まっているので、値をそのまま渡す
    pub fn is_in_cell(&self) -> bool {
        self.is_captured() && self.mutable
    }

    /// 変数を入れる場所の、ILでの型
    pub fn to_il_stored(&self) -> String {
        if self.is_in_cell() {
            self.ty.get_type().to_il_cell()
        } else if self.holds_address() {
            self.ty.get_type().to_il_address()
        } else {
            self.ty.to_ilstr()
        }
    }

    /// クロージャのクラスの中で、変数の値か`cell`を入れるフィールドの名前
    pub fn capture_name(&self) -> String {
        format!("{}:{}", self.name, self.capture_id.unwrap())
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EnumObject {
    pub name: String,
    pub value: i64,
    /// 宣言に書いた名前の場所。.NETのものは`None`
    pub declared_at: Option<Place>,
}

impl EnumObject {
    pub fn new(name: String, value: i64) -> Self {
        EnumObject {
            name,
            value,
            declared_at: None,
        }
    }
}

type Vars = Vec<Rc<RefCell<Object>>>;

/// 値を使わない`_`の、内部での名前の先頭
const IGNORED_PREFIX: &str = "<ignored>";

/// 式の途中の値を入れるために、コンパイラが作る変数の名前の先頭
pub const OPERAND_PREFIX: &str = "operand:";

/// 作っている途中の.NETのオブジェクトを入れるために、コンパイラが作る変数の名前の先頭
pub const OBJECT_PREFIX: &str = "object:";

/// `_`と書いた変数や仮引数の、他とぶつからない名前
pub fn ignored_name() -> String {
    format!("{IGNORED_PREFIX}{}", crate::seq!())
}

#[derive(Clone, Debug, PartialEq)]
pub struct SymbolTable {
    pub objs: Vars,
    pub scopes: Vec<Vars>,
}

impl SymbolTable {
    pub fn new() -> Self {
        SymbolTable {
            objs: vec![],
            scopes: vec![vec![]],
            //           ^^^^^^ 仮引数用
        }
    }

    pub fn enter_scope(&mut self) {
        self.scopes.push(vec![]);
    }

    pub fn leave_scope(&mut self) {
        self.scopes.pop();
    }

    pub fn push(&mut self, obj: Rc<RefCell<Object>>) {
        self.objs.push(Rc::clone(&obj));
        if let Some(current_scope) = self.scopes.last_mut() {
            current_scope.push(obj);
        }
    }

    /// `name`という名前の、最も内側の変数と、それがある`scopes`の番号
    pub fn find_with_scope(&self, name: &str) -> Option<(usize, &Rc<RefCell<Object>>)> {
        self.scopes.iter().enumerate().rev().find_map(|(i, scope)| {
            let obj = scope.iter().rev().find(|obj| obj.borrow().name == name)?;
            Some((i, obj))
        })
    }

    pub fn contains(&self, name: &str) -> bool {
        self.find(name).is_some()
    }

    pub fn offset(&self, kind: ObjectKind) -> usize {
        self.objs.iter().fold(0, |acc, x| {
            if x.borrow().kind == kind {
                acc + 1
            } else {
                acc
            }
        })
    }

    /// `objs`の`old`を、`new`に置き換える。
    /// `scopes`は変えないので、名前で検索すると`old`が見つかる
    pub fn replace(&mut self, old: &Rc<RefCell<Object>>, new: Rc<RefCell<Object>>) {
        let i = self
            .objs
            .iter()
            .position(|obj| Rc::ptr_eq(obj, old))
            .unwrap();
        self.objs[i] = new;
    }

    pub fn clear_local(&mut self) {
        self.objs.retain(|o| o.borrow().kind != ObjectKind::Local);
    }

    pub fn repair_offset(&mut self) {
        // とりあえずObjectKind::Localだけ修正
        self.objs
            .iter()
            .filter(|o| o.borrow().kind == ObjectKind::Local)
            .fold(0, |acc, o| {
                o.borrow_mut().offset = acc;
                acc + 1
            });
    }
}

pub trait FindSymbol {
    type Item;
    fn find(&self, name: &str) -> Option<&Self::Item>;
}

impl FindSymbol for SymbolTable {
    type Item = Rc<RefCell<Object>>;

    fn find(&self, name: &str) -> Option<&Self::Item> {
        self.find_with_scope(name).map(|(_, obj)| obj)
    }
}
