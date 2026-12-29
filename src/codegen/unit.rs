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
use crate::program::il_types::{STATIC_CLASS, il_type_args};
use crate::program::types::{FnKind, RRType, RefKind, Type, TypeParam};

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

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum AdapterKind {
    /// `void`を返すデリゲートを呼び出して、`()`型の値を返す
    ToUnit,
    /// `()`型の値を返すデリゲートを呼び出して、何も返さない
    ToAction,
    /// どちらかのデリゲートの`object`型の値から、`()`型の値を返すデリゲートを作る
    Cast,
}

/// 別のデリゲートを呼び出すデリゲートを作るための関数。元のデリゲートを、1つ目の引数で受け取る
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct Adapter {
    kind: AdapterKind,
    /// それぞれの仮引数が、`&mut T`か
    refs: Vec<bool>,
}

impl Adapter {
    fn new(kind: AdapterKind, params: &[RRType]) -> Self {
        Adapter {
            kind,
            refs: params
                .iter()
                .map(|ty| ty.get_type().is_il_reference())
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
        let kind = match self.kind {
            AdapterKind::ToUnit => "<unit>",
            AdapterKind::ToAction => "<action>",
            AdapterKind::Cast => "<cast>",
        };
        format!("{kind}{shape}")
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
                    RRType::new(Type::Ptr(RefKind::Mut, param))
                } else {
                    param
                }
            })
            .collect()
    }

    /// 元のデリゲートの型
    fn source(&self) -> Type {
        void_or_unit_fn(self.params(), self.kind == AdapterKind::ToAction)
    }

    fn il_rettype(&self) -> String {
        match self.kind {
            AdapterKind::ToUnit => Type::Unit.to_ilstr(),
            AdapterKind::ToAction => "void".to_string(),
            AdapterKind::Cast => void_or_unit_fn(self.params(), true).to_ilstr(),
        }
    }

    /// ILでの仮引数の型
    fn il_params(&self) -> Vec<String> {
        if self.kind == AdapterKind::Cast {
            return vec!["object".to_string()];
        }
        [self.source().to_ilstr()]
            .into_iter()
            .chain(self.params().iter().map(RRType::to_ilstr))
            .collect()
    }

    /// `type_args`を型引数にする、この関数
    fn method(&self, type_args: &[RRType]) -> IlMethod {
        IlMethod {
            type_args: il_type_args(type_args),
            is_instance: false,
            rettype: self.il_rettype(),
            owner: format!("'{STATIC_CLASS}'"),
            name: self.name(),
            params: self.il_params(),
        }
    }

    /// 関数の本体
    fn gen_insts(&self) -> Vec<Inst> {
        let source = self.source();
        if self.kind == AdapterKind::Cast {
            let target = void_or_unit_fn(self.params(), true);
            let end = "IL_end".to_string();
            let type_args = self.params().iter().map(referent).collect::<Vec<_>>();
            let adapter = Adapter {
                kind: AdapterKind::ToUnit,
                refs: self.refs.clone(),
            };
            return vec![
                Inst::Ldarg(0),
                Inst::Isinst(target.to_ilstr()),
                Inst::Dup,
                Inst::Brtrue(end.clone()),
                // 同じ型ではない場合は、`System.Action`として変換する。`null`は、そのまま返す
                Inst::Pop,
                Inst::Ldarg(0),
                Inst::Brfalse("IL_null".to_string()),
                Inst::Ldarg(0),
                Inst::UnboxAny(source.to_ilstr()),
                Inst::Ldftn(adapter.method(&type_args)),
                new_delegate(&target),
                Inst::Br(end.clone()),
                Inst::Label("IL_null".to_string()),
                Inst::Ldnull,
                Inst::Label(end),
            ];
        }
        let (rettype, params) = source.fn_signature().unwrap();
        let mut insts = (0..=self.refs.len()).map(Inst::Ldarg).collect::<Vec<_>>();
        insts.push(Inst::Callvirt(IlMethod {
            params,
            ..IlMethod::instance(&rettype, &source.to_il_owner(), DELEGATE_METHOD, &[])
        }));
        insts.push(match self.kind {
            AdapterKind::ToUnit => create_unit(),
            _ => Inst::Pop,
        });
        insts
    }

    pub fn gen_il(&self) -> IlFunc {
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
            insts: self.gen_insts(),
            slots: vec![],
        }
    }
}

/// `params`を受け取って、`()`型の値を返すか、`void`を返すデリゲートになる型
pub fn void_or_unit_fn(params: Vec<RRType>, returns_unit: bool) -> Type {
    // 戻らない`fn`型は、ILでは`void`を返すデリゲートになる
    Type::Fn(
        FnKind::Local,
        params,
        RRType::new(if returns_unit {
            Type::Unit
        } else {
            Type::Never
        }),
    )
}

/// `&mut T`の場合は、参照先の型
fn referent(ty: &RRType) -> RRType {
    match ty.get_type() {
        Type::Ptr(RefKind::Mut, ty) => ty,
        _ => ty.clone(),
    }
}

/// スタックにあるデリゲートを、`params`を受け取る`target`型のデリゲートに変換する。
/// `to_unit`は、`void`を返すデリゲートから、`()`型の値を返すデリゲートにするか
pub fn push_il_adapt(p: &Program, to_unit: bool, params: &[RRType], target: &Type) {
    let kind = if to_unit {
        AdapterKind::ToUnit
    } else {
        AdapterKind::ToAction
    };
    let adapter = Adapter::new(kind, params);
    // 何も返さない関数の名前から作ったデリゲートは、変換せずに使う。同じ関数から作ったデリゲートが、.NETで等しくなる
    if !to_unit && remove_adapter(p, &Adapter::new(AdapterKind::ToUnit, params)) {
        return;
    }
    let args = params.iter().map(referent).collect::<Vec<_>>();
    p.push_il(Inst::Ldftn(adapter.method(&args)));
    p.push_il(new_delegate(target));
    p.adapters.borrow_mut().insert(adapter);
}

/// スタックにあるデリゲートを、直前の命令で`adapter`を使って変換していた場合は、変換する前のものに戻す
fn remove_adapter(p: &Program, adapter: &Adapter) -> bool {
    let method = adapter.method(&[]);
    p.remove_il(2, |insts| {
        matches!(insts, [Inst::Ldftn(IlMethod { owner, name, .. }), Inst::Newobj(_)]
            if *owner == method.owner && *name == method.name)
    })
}

/// スタックにあるオブジェクトを、`params`を受け取って何も返さない`fn`型に変換する。
/// `fn`型の値の他に、.NETが作った`System.Action`でもよい
pub fn push_il_cast_to_fn(p: &Program, params: &[RRType]) {
    let adapter = Adapter::new(AdapterKind::Cast, params);
    let args = params.iter().map(referent).collect::<Vec<_>>();
    p.push_il(Inst::Call(adapter.method(&args)));
    let mut adapters = p.adapters.borrow_mut();
    // 変換する関数の中で使う
    adapters.insert(Adapter::new(AdapterKind::ToUnit, params));
    adapters.insert(adapter);
}
