//! `()`型の値の、ILでの表し方
//!
//! `()`型の式は、スタックに何も積まない。戻り値を`()`だと宣言した関数も、ILでは`void`になる。
//! 変数や引数などに入れる時だけ、空の構造体`System.ValueTuple`の値を作る。
//!
//! `fn(i32)`型は、`fn(T) -> U`の`U`が`()`になった型と同じなので、`System.Func<int, ValueTuple>`になる。
//! `void`を返す関数や、.NETの`System.Action`を使う場合は、デリゲートを変換する

use crate::codegen::il::{IlFunc, IlFuncKind};
use crate::codegen::inst::{IlMethod, Inst};
use crate::program::Program;
use crate::program::callee::DELEGATE_METHOD;
use crate::program::il_types::il_type_args;
use crate::program::types::{RRType, RefKind, Type, TypeParam};

/// `()`型の値を積む命令
fn create_unit() -> Inst {
    Inst::Call(IlMethod::new(
        "valuetype [System.Runtime]System.ValueTuple",
        "[System.Runtime]System.ValueTuple",
        "Create",
        &[],
    ))
}

/// スタックにあるインスタンスと関数から、`ty`型のデリゲートを作る命令
pub(super) fn new_delegate(ty: &Type) -> Inst {
    Inst::Newobj(IlMethod::constructor(
        &ty.to_il_owner(),
        &["object", "native int"],
    ))
}

/// `()`型の値を、変数や引数などに入れるために積む
pub fn push_il_unit(p: &Program) {
    p.push_il(create_unit());
}

/// 変数などから取り出した`ty`型の値を、式の結果にする。`()`型の場合は、スタックに残さない
pub fn push_il_drop_unit(p: &Program, ty: &RRType) {
    if ty.is_type(&Type::Unit) {
        p.push_il(Inst::Pop);
    }
}

/// 別のデリゲートを呼び出すデリゲートを作るための関数。元のデリゲートを、1つ目の引数で受け取る
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct Adapter {
    /// `void`を返すデリゲートから、`()`型の値を返すデリゲートを作るか。`false`の場合は、その逆
    to_unit: bool,
    /// それぞれの仮引数が、参照か
    refs: Vec<bool>,
}

impl Adapter {
    fn new(to_unit: bool, params: &[RRType]) -> Self {
        Adapter {
            to_unit,
            refs: params
                .iter()
                .map(|ty| matches!(ty.get_type(), Type::Ptr(..)))
                .collect(),
        }
    }

    /// ILでの名前。仮引数が、参照(`r`)なのか値(`v`)なのかを含む
    fn name(&self) -> String {
        let shape = self
            .refs
            .iter()
            .map(|is_ref| if *is_ref { 'r' } else { 'v' })
            .collect::<String>();
        format!(
            "{}{shape}",
            if self.to_unit { "<unit>" } else { "<action>" }
        )
    }

    /// 元のデリゲートの仮引数の型。参照の場合は、参照先の型を型引数にする
    fn params(&self) -> Vec<RRType> {
        self.refs
            .iter()
            .enumerate()
            .map(|(index, is_ref)| {
                let param = RRType::new(Type::Param(TypeParam {
                    name: String::new(),
                    index,
                    is_method: true,
                }));
                if *is_ref {
                    RRType::new(Type::Ptr(RefKind::Shared, param))
                } else {
                    param
                }
            })
            .collect()
    }

    /// 元のデリゲートの型
    fn source(&self) -> Type {
        void_or_unit_fn(self.params(), !self.to_unit)
    }

    fn il_rettype(&self) -> String {
        if self.to_unit {
            Type::Unit.to_ilstr()
        } else {
            "void".to_string()
        }
    }

    /// ILでの仮引数の型
    fn il_params(&self) -> Vec<String> {
        [self.source().to_ilstr()]
            .into_iter()
            .chain(self.params().iter().map(RRType::to_ilstr))
            .collect()
    }

    pub fn gen_il(&self) -> IlFunc {
        let source = self.source();
        let (rettype, params) = source.fn_signature().unwrap();
        let mut insts = (0..=self.refs.len()).map(Inst::Ldarg).collect::<Vec<_>>();
        insts.push(Inst::Callvirt(IlMethod {
            params,
            ..IlMethod::instance(&rettype, &source.to_il_owner(), DELEGATE_METHOD, &[])
        }));
        insts.push(if self.to_unit {
            create_unit()
        } else {
            Inst::Pop
        });
        IlFunc {
            name: self.name(),
            kind: IlFuncKind::Normal,
            is_static: true,
            is_entrypoint: false,
            is_sta_thread: false,
            is_inline: false,
            generics: (0..self.refs.len()).map(|i| format!("'T{i}'")).collect(),
            rettype: self.il_rettype(),
            params: self
                .il_params()
                .iter()
                .enumerate()
                .map(|(i, ty)| format!("{ty} 'arg{i}'"))
                .collect(),
            locals: vec![],
            insts,
            slots: vec![],
        }
    }
}

/// `params`を受け取って、`()`型の値を返すか、`void`を返すデリゲートになる型
pub fn void_or_unit_fn(params: Vec<RRType>, returns_unit: bool) -> Type {
    // 戻らない`fn`型は、ILでは`void`を返すデリゲートになる
    Type::Fn(
        params,
        RRType::new(if returns_unit {
            Type::Unit
        } else {
            Type::Never
        }),
    )
}

/// スタックにあるデリゲートを、`params`を受け取る`target`型のデリゲートに変換する。
/// `to_unit`は、`void`を返すデリゲートから、`()`型の値を返すデリゲートにするか
pub fn push_il_adapt(p: &Program, to_unit: bool, params: &[RRType], target: &Type) {
    let adapter = Adapter::new(to_unit, params);
    let args = params
        .iter()
        .map(|ty| {
            if let Type::Ptr(_, ty) = ty.get_type() {
                ty
            } else {
                ty.clone()
            }
        })
        .collect::<Vec<_>>();
    p.push_il(Inst::Ldftn(IlMethod {
        is_instance: false,
        rettype: adapter.il_rettype(),
        owner: format!("'{}'", p.name),
        name: adapter.name(),
        type_args: il_type_args(&args),
        params: adapter.il_params(),
    }));
    p.push_il(new_delegate(target));
    p.adapters.borrow_mut().insert(adapter);
}
