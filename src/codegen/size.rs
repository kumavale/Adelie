//! .NETの上限を超える大きさの値など、型引数を決めなければ、使えるかどうかが分からない型の検査
//!
//! .NETは、64KBを超える値の配列と、128MBを超えるフィールドのある型を、実行する時に読み込めない。`Vec`など、多くの型の中身は配列になる。
//! ジェネリックな関数の中の型は、型引数によって大きさが変わるので、呼び出す関数を型引数と一緒に記録しておいて、最後に調べる

use crate::error::{Location, e0000};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::class::ClassKind;
use crate::program::function::{Function, FunctionId};
use crate::program::object::FindSymbol;
use crate::program::traits::send::{into_sent, suggest_sent};
use crate::program::types::{RRType, RefKind, Type, TypeArgs};
use crate::standard::is_std;
use crate::syntax::token::Token;
use std::collections::{HashMap, HashSet};

/// 配列の要素の大きさの上限。.NETの中では16ビットで表される
const MAX_ITEM_SIZE: usize = 0xFFFF;
/// 値の大きさの上限。.NETでは、フィールドの位置の上限が、これより少しだけ小さい
const MAX_SIZE: usize = 0x7F0_0000;
/// `Dictionary<K, V>`の配列の要素のように、.NETのジェネリックな型が、値と一緒に持つことがある情報の大きさ
const FOREIGN_OVERHEAD: usize = 64;
/// `.dll`の構造体の中の構造体をたどる深さの上限。誤った`.dll`では、自分自身を含んでいることもある
const MAX_DEPTH: usize = 256;
/// 基本の型の値の大きさの上限。それより小さな値も、並べる時に隙間ができることがある
const WORD: usize = 8;
/// 調べる型引数に含まれる型の数の上限。`f<T>`の中で`f<Vec<T>>`を呼び出す場合など、終わりがないこともある。
/// 値が大きくならなければ実行できるので、エラーにはしない
const MAX_ARG_SIZE: usize = 200;
/// 型引数を決めて調べる関数の数の上限
const MAX_INSTANCES: usize = 10_000;

/// ジェネリックな関数を呼び出す場所
struct Call {
    function: FunctionId,
    /// 関数の名前
    name: String,
    /// トレイトの関数の場合は、そのトレイト
    of_trait: Option<Type>,
    of_type: Vec<RRType>,
    of_method: Vec<RRType>,
}

/// ジェネリックな関数の中で使っている、型引数によって大きさが変わる型と、呼び出している関数
#[derive(Default)]
struct Body {
    types: Vec<RRType>,
    calls: Vec<Call>,
}

/// 使えない型
enum Unusable {
    /// 要素が大きすぎる、`Vec`などの型
    Items(Type),
    /// 値が大きすぎる型
    Value(Type),
    /// `Mutex<&T>`のように、`&`を通して中の値を変えられる型と、それに入れた、参照を持つことができる型。
    /// 参照をいつまで使うのかが分からず、参照は別のスレッドで使えないので、入れられなくても困らない
    Shared(Type, Type),
}

#[derive(Default)]
pub struct Sizes {
    /// 生成中の関数
    current: Option<FunctionId>,
    /// 調べた型
    checked: HashSet<String>,
    /// 大きすぎることを報告した、配列の要素の型
    reported: HashSet<String>,
    /// 調べた構造体とタプルの値の大きさ
    sizes: HashMap<String, usize>,
    bodies: HashMap<FunctionId, Body>,
    /// 型引数が全て決まっている呼び出しと、その場所
    roots: Vec<(Vec<Token>, Call)>,
}

/// `func`の中で使う型を調べ始める。`None`の場合は、型引数のある型を調べない
pub(super) fn begin_sizes(p: &Program, func: Option<&Function>) {
    p.sizes.borrow_mut().current = func.map(FunctionId::new);
}

/// `ty`型の値を使うことを記録する。大きさが決まっている場合は、すぐに調べる
pub(super) fn use_type(at: Location, p: &Program, ty: &RRType) {
    /// 基本の型だけでできている、必ず小さい型か
    fn is_simple(ty: &Type) -> bool {
        !matches!(ty, Type::Tuple(_) | Type::Class(..))
            && ty.contents().iter().all(|ty| ty.with_type(is_simple))
    }
    if ty.with_type(is_simple) {
        return;
    }
    let ty = ty.get_type();
    let sizes = &mut *p.sizes.borrow_mut();
    if has_param(&ty) {
        let Some(current) = sizes.current else { return };
        let types = &mut sizes.bodies.entry(current).or_default().types;
        if !types.iter().any(|other| other.is_type(&ty)) {
            types.push(RRType::new(ty));
        }
    } else if let Some(found) = sizes.find_unusable(p, ty) {
        report(at, None, &found);
    }
}

/// `callee`を呼び出すことを記録する
pub(super) fn use_callee(at: Location, p: &Program, callee: &Callee) {
    for ty in callee.owner.iter().filter(|ty| !ty.type_args().is_empty()) {
        use_type(at, p, &RRType::new(ty.clone()));
    }
    let types = callee.params.iter().chain([&callee.rettype]);
    types
        .chain(&callee.type_args)
        .for_each(|ty| use_type(at, p, ty));
    let of_type = callee.owner.as_ref().map(Type::type_args);
    let of_type = of_type.unwrap_or_default();
    let Some(function) = callee.function else {
        return;
    };
    if callee.is_foreign() || of_type.is_empty() && callee.type_args.is_empty() {
        return;
    }
    let call = Call {
        function,
        name: callee.name.clone(),
        of_trait: callee.of_trait.clone(),
        of_type,
        of_method: callee.type_args.clone(),
    };
    let sizes = &mut *p.sizes.borrow_mut();
    let args = call.of_type.iter().chain(&call.of_method);
    if args.into_iter().any(|ty| ty.with_type(has_param)) {
        if let Some(current) = sizes.current {
            let calls = &mut sizes.bodies.entry(current).or_default().calls;
            if !calls.iter().any(|other| other.is_same(&call)) {
                calls.push(call);
            }
        }
    } else if !sizes.roots.iter().any(|(_, other)| other.is_same(&call)) {
        sizes.roots.push((at.token().to_vec(), call));
    }
}

impl Call {
    fn is_same(&self, other: &Call) -> bool {
        self.function == other.function
            && self.of_type == other.of_type
            && self.of_method == other.of_method
    }

    fn substitute(&self, args: TypeArgs) -> Call {
        let substitute = |types: &[RRType]| types.iter().map(|ty| ty.substitute(args)).collect();
        Call {
            name: self.name.clone(),
            of_trait: self.of_trait.clone(),
            of_type: substitute(&self.of_type),
            of_method: substitute(&self.of_method),
            ..*self
        }
    }

    /// トレイトの関数の場合は、実際に呼び出す`impl`の関数
    fn resolve(self, p: &Program) -> Option<Call> {
        let Some(of_trait) = &self.of_trait else {
            return Some(self);
        };
        let of_trait = of_trait.substitute(TypeArgs {
            of_type: &[],
            of_method: &self.of_method,
        });
        let witness = p.find_witness(&self.of_method.first()?.get_type(), &of_trait);
        let witness = witness.ok()?.witness;
        let im = p.find_impl_of(&witness)?;
        let Some(func) = im.functions.find(&self.name) else {
            // トレイトの宣言にある本体を使う
            return Some(self);
        };
        // `impl`の関数の型引数には、`Self`と関連型は含まれない
        let begin = self.of_method.len().checked_sub(func.generics.len())?;
        Some(Call {
            function: FunctionId::new(func),
            of_type: witness.type_args(),
            of_method: self.of_method[begin..].to_vec(),
            ..self
        })
    }
}

/// ジェネリックな関数の中の型を、呼び出す時の型引数で調べる
pub(super) fn check_sizes(p: &Program) {
    let mut sizes = p.sizes.take();
    let bodies = std::mem::take(&mut sizes.bodies);
    let roots = std::mem::take(&mut sizes.roots);
    let mut visited = HashSet::new();
    for (token, call) in roots {
        let name = call.name.rsplit('.').next().unwrap_or_default().to_string();
        let mut rest = vec![call];
        while let Some(call) = rest.pop() {
            let args = TypeArgs {
                of_type: &call.of_type,
                of_method: &call.of_method,
            };
            let types = || args.of_type.iter().chain(args.of_method);
            if visited.len() == MAX_INSTANCES
                || types().any(|ty| ty.with_type(Type::size) > MAX_ARG_SIZE)
            {
                continue;
            }
            let key = types().map(|ty| format!("{:#}, ", ty.get_type()));
            if !visited.insert((call.function, key.collect::<String>())) {
                continue;
            }
            let Some(call) = call.resolve(p) else {
                continue;
            };
            let Some(body) = bodies.get(&call.function) else {
                continue;
            };
            let args = TypeArgs {
                of_type: &call.of_type,
                of_method: &call.of_method,
            };
            let mut types = body.types.iter().map(|ty| ty.substitute(args).get_type());
            if let Some(found) = types.find_map(|ty| sizes.find_unusable(p, ty)) {
                report(p.at(&token), Some(&name), &found);
                break;
            }
            rest.extend(body.calls.iter().map(|call| call.substitute(args)));
        }
    }
}

/// `name`は、`found`を使っているジェネリックな関数
fn report(at: Location, name: Option<&str>, found: &Unusable) {
    let (ty, values, limit) = match found {
        Unusable::Items(ty) => (ty, "items", "64 KB"),
        Unusable::Value(ty) => (ty, "values", "128 MB"),
        Unusable::Shared(ty, found) => {
            let (value, help) = match suggest_sent(&into_sent(found.clone()), found) {
                Some(help) => ("a closure without `+ Send`", help),
                None => (
                    "a reference",
                    "it is for sharing values between threads, and references cannot be used by other threads. Store the value itself, such as `.clone()`"
                        .to_string(),
                ),
            };
            let message = match name {
                Some(name) => format!("`{name}` uses `{ty}`, which cannot contain {value}"),
                None => format!("`{ty}` cannot contain {value}"),
            };
            e0000(at, &message);
            return at.help(&help);
        }
    };
    let message = match name {
        Some(name) => format!("`{name}` uses `{ty}`, whose {values} are too large"),
        None => format!("the {values} of `{ty}` are too large"),
    };
    let reason = format!(".NET supports only {values} of up to {limit}");
    e0000(at, &format!("{message}, because {reason}"));
    at.help(&match found {
        Unusable::Items(Type::Vec(item)) => {
            format!(
                "put each item in a `Box`, as in `Vec<Box<{}>>`",
                item.get_type()
            )
        }
        _ => "put the large values in a `Box`".to_string(),
    });
}

/// 複数のスレッドで値を共有する、標準ライブラリの型か
fn is_shared(ty: &Type) -> bool {
    matches!(ty, Type::Class(_, None, path, name, ..)
        if is_std(path)
            && path.last().is_some_and(|name| name == "sync")
            && ["Mutex", "Sender", "Receiver"].contains(&name.as_str()))
}

fn has_param(ty: &Type) -> bool {
    match ty {
        Type::Param(_) => true,
        ty => ty.contents().iter().any(|ty| ty.with_type(has_param)),
    }
}

impl Sizes {
    /// `ty`とその中にある型のうち、使えないもの。1つの型は、1回だけ調べる
    fn find_unusable(&mut self, p: &Program, ty: Type) -> Option<Unusable> {
        // 調べる型と、それをフィールドに持つ標準ライブラリの型
        let mut rest = vec![(ty, None)];
        while let Some((ty, owner)) = rest.pop() {
            if ty.is_too_large() || !self.checked.insert(format!("{ty:#}")) {
                continue;
            }
            let mut size = |ty: &RRType| self.size_of(p, &ty.get_type(), 0);
            let item_size = match &ty {
                Type::Vec(item) | Type::Array(item, _) | Type::ForeignArray(item) => size(item),
                // .NETの型の中の配列の要素には、全ての型引数の値が入ることがある
                Type::Class(_, Some(_), _, name, _, args)
                    if !args.is_empty() && !name.starts_with("KeyValuePair`") =>
                {
                    args.iter().fold(FOREIGN_OVERHEAD, |sum, ty| sum + size(ty))
                }
                _ => 0,
            };
            if item_size > MAX_ITEM_SIZE {
                // `Vec<T>`と`[T; N]`のように、同じ値を入れる型は、1つだけ報告する
                let items = ty.contents().into_iter().map(RRType::get_type);
                let items = items.map(|ty| format!("{ty:#}, ")).collect();
                let is_new = self.reported.insert(items);
                return is_new.then(|| Unusable::Items(owner.unwrap_or(ty)));
            }
            if self.size_of(p, &ty, 0) > MAX_SIZE {
                return Some(Unusable::Value(owner.unwrap_or(ty)));
            }
            if is_shared(&ty)
                && let Some(found) =
                    (ty.type_args().iter()).find_map(|ty| p.find_referring(&ty.get_type(), true))
            {
                return Some(Unusable::Shared(owner.unwrap_or(ty), found));
            }
            // 型引数は、名前で指定した型なので、先に調べて報告する
            if let Type::Class(ClassKind::Struct, None, path, ..) = &ty {
                let owner = (owner.clone()).or_else(|| is_std(path).then(|| ty.clone()));
                rest.extend((fields(p, &ty).0.into_iter()).map(|ty| (ty, owner.clone())));
            }
            let contents = ty.contents().into_iter().map(RRType::get_type);
            rest.extend(contents.map(|ty| (ty, owner.clone())));
        }
        None
    }

    /// `ty`型の値の大きさ。フィールドを並べる方法は.NETが決めるので、どの方法よりも小さくならないように見積もる。
    /// `MAX_SIZE`を超えた場合は、そこで調べるのをやめる
    fn size_of(&mut self, p: &Program, ty: &Type, depth: usize) -> usize {
        let (types, size) = match ty {
            _ if depth == MAX_DEPTH || ty.is_too_large() => return MAX_SIZE + 1,
            Type::Tuple(types) => (types.iter().map(RRType::get_type).collect(), 0),
            Type::Ptr(RefKind::Shared, target) => (vec![target.get_type()], 0),
            Type::Class(ClassKind::Struct, ..) => fields(p, ty),
            _ => return WORD,
        };
        let key = format!("{ty:#}");
        if let Some(size) = self.sizes.get(&key) {
            return *size;
        }
        let depth = depth + matches!(ty, Type::Class(_, Some(_), ..)) as usize;
        let mut size = size;
        let mut types = types.iter();
        while size <= MAX_SIZE
            && let Some(ty) = types.next()
        {
            size += self.size_of(p, ty, depth);
        }
        let size = size.max(WORD);
        self.sizes.insert(key, size);
        size
    }
}

/// 構造体の値の中に並べる値の型と、それ以外に必要な大きさ
fn fields(p: &Program, ty: &Type) -> (Vec<Type>, usize) {
    if let Some(cl) = p.find_class(ty) {
        let cl = cl.borrow();
        let (types, tag) = if cl.variants.is_some() {
            (cl.slots().0, WORD)
        } else {
            let fields = cl.fields();
            let types = fields.iter().map(|field| field.borrow().stored_ty());
            (types.collect(), 0)
        };
        let args = ty.type_args();
        let types = types.iter().map(|ty| ty.get_type().instantiate(&args));
        return (types.collect(), tag);
    }
    let library = p.loaded_library();
    let types = library.and_then(|library| library.field_types(ty));
    let size = library.and_then(|library| library.declared_size(ty));
    // フィールドが分からない場合も、型引数の値が入ることがある
    let (types, overhead) = match types {
        Some(types) => (types, 0),
        None => (ty.type_args(), FOREIGN_OVERHEAD),
    };
    let types = types.iter().map(RRType::get_type).collect();
    (types, size.unwrap_or(0).max(overhead))
}
