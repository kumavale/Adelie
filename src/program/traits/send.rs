//! 別のスレッドで使える型
//!
//! `Send`を実装している型の値は、複数のスレッドで同時に読んだり、別のスレッドに渡したりできる。
//! 言語に組み込まれている型と、フィールドの全てが`Send`の構造体や`enum`は、自動的に`Send`になる

use crate::program::Program;
use crate::program::class::ClassKind;
use crate::program::dll::Dll;
use crate::program::function::Closure;
use crate::program::traits::{StdTrait, substitute};
use crate::program::types::{FnKind, RRType, Type};
use crate::standard::is_std;

/// 調べる型の数の上限。`struct A<T> { next: Option<Box<A<(T, T)>>> }`のような型には、終わりがない
const MAX_TYPES: usize = 200;

/// 複数のスレッドで同時に使えることを、.NETのドキュメントが保証しているクラスと構造体
const THREAD_SAFE: [(&str, &str); 9] = [
    ("System", "TimeZoneInfo"),
    ("System", "Type"),
    ("System", "Uri"),
    ("System", "Version"),
    ("System.Net", "IPAddress"),
    ("System.Net.Http", "HttpClient"),
    ("System.Net.Sockets", "Socket"),
    ("System.Numerics", "BigInteger"),
    ("System.Text.RegularExpressions", "Regex"),
];

/// 全ての型を、複数のスレッドで同時に使える名前空間
const THREAD_SAFE_NAMESPACES: [&str; 4] = [
    "System.Collections.Concurrent",
    "System.Collections.Frozen",
    "System.Collections.Immutable",
    THREADING,
];

const THREADING: &str = "System.Threading";

/// 受け取ったデリゲートや、`ThreadStart`などの中のデリゲートを、別のスレッドで呼び出す名前空間
const CALLBACK_NAMESPACES: [&str; 2] = [THREADING, "System.Timers"];

/// `name`が、`namespace`か、その中の名前空間か
fn is_within(name: &str, namespace: &str) -> bool {
    name.strip_prefix(namespace)
        .is_some_and(|rest| rest.is_empty() || rest.starts_with('.'))
}

/// .NETの標準ライブラリの型の、名前空間。それ以外の`.dll`の場合は、.NETと同じ名前でも、別の型なので`None`
fn system_namespace(dll: &Dll, path: &[String]) -> Option<String> {
    (!dll.is_linked()).then(|| path.join("."))
}

/// `namespace`の型が、中に入れたデリゲートを、別のスレッドで呼び出すことがあるか
fn is_callback(namespace: &str) -> bool {
    let mut callbacks = CALLBACK_NAMESPACES.iter();
    callbacks.any(|other| is_within(namespace, other))
}

/// `ty`型のデリゲートに入れたクロージャを、別のスレッドで呼び出すことがあるか
pub fn runs_on_thread(ty: &Type) -> bool {
    match ty {
        Type::Fn(kind, ..) | Type::Action(kind, _) => *kind == FnKind::Send,
        Type::Class(_, Some(dll), path, ..) => {
            system_namespace(dll, path).is_some_and(|namespace| is_callback(&namespace))
        }
        _ => false,
    }
}

/// `owner`型の.NETのメソッドが、引数のクロージャを別のスレッドで呼び出すことがあるか
pub fn calls_on_thread(owner: &Type) -> bool {
    let Type::Class(_, Some(dll), path, name, ..) = owner else {
        return false;
    };
    system_namespace(dll, path).is_some_and(|namespace| match name.as_str() {
        // 条件を満たすまで、同じスレッドで何度も呼び出す
        "SpinWait" => false,
        "ParallelEnumerable" => namespace == "System.Linq",
        _ => is_callback(&namespace),
    })
}

/// `calls_on_thread`のメソッドの仮引数の型を、別のスレッドで呼び出せるクロージャだけを受け取る型にする
pub fn into_sent(ty: Type) -> Type {
    match ty {
        Type::Fn(_, params, rettype) => Type::Fn(FnKind::Send, params, rettype),
        Type::Action(_, params) => Type::Action(FnKind::Send, params),
        Type::ForeignArray(ty) => Type::ForeignArray(RRType::new(into_sent(ty.get_type()))),
        ty => ty,
    }
}

/// `fn()`型の`actual`を、`fn() + Send`型の`expect`の場所に入れようとした場合の、エラーの説明
pub fn suggest_sent(expect: &Type, actual: &Type) -> Option<String> {
    let is_sent = matches!(
        expect,
        Type::Fn(FnKind::Send, ..) | Type::Action(FnKind::Send, _)
    );
    let is_local = matches!(actual, Type::Fn(FnKind::Local, ..));
    (is_sent && is_local).then(|| {
        format!(
            "`{actual}` may change the variables that it uses. Write the type of the closure as `{}`",
            into_sent(actual.clone())
        )
    })
}

/// `Vec`の値を1つずつ取り出すイテレータ。元の`Vec`を参照していることがある
pub fn is_iterator(ty: &Type) -> bool {
    matches!(
        ty,
        Type::Class(_, None, path, name, ..)
            if is_std(path) && path[1..] == ["vec"] && name == "IntoIter"
    )
}

impl Program<'_> {
    /// 別のスレッドで呼び出すことがあるので、外側の変数の使い方を調べるクロージャか。
    /// 標準ライブラリは、`std::thread`などを実装するために、安全な使い方だけをしている
    pub fn is_sent(&self, closure: &Closure) -> bool {
        runs_on_thread(&closure.ty.get_type()) && !is_std(&self.current_mod.borrow())
    }

    /// `ty`型の値を別のスレッドで使えない場合に、その原因になった、`ty`に含まれる型
    pub fn find_local(&self, ty: &Type) -> Option<Type> {
        self.find_local_within(ty, &mut vec![])
    }

    /// `visited`は、既に調べた型
    fn find_local_within(&self, ty: &Type, visited: &mut Vec<Type>) -> Option<Type> {
        let of_trait = StdTrait::Send.ty();
        if visited.contains(ty) || !self.find_bounds(ty, &of_trait, true).is_empty() {
            return None;
        }
        if visited.len() == MAX_TYPES || ty.is_too_large() {
            return Some(ty.clone());
        }
        visited.push(ty.clone());
        let actual = RRType::new(ty.clone());
        let found = self
            .impls_of(&of_trait)
            .filter(|im| !im.is_automatic())
            .find_map(|im| Some((im, im.matches(&actual, &of_trait, true)?)));
        if let Some((im, args)) = found {
            return im.bounds.iter().find_map(|bound| {
                let ty = substitute(&bound.ty, &args).get_type();
                if bound.of_trait.is_type(&of_trait) {
                    self.find_local_within(&ty, visited)
                } else {
                    let found = self.check_implemented(&ty, &bound.of_trait.get_type());
                    found.is_err().then_some(ty)
                }
            });
        }
        let mut find = |types: &[RRType]| {
            types
                .iter()
                .find_map(|ty| self.find_local_within(&ty.get_type(), visited))
        };
        match ty {
            Type::Vec(_)
            | Type::Box(_)
            | Type::Array(..)
            | Type::ForeignArray(_)
            | Type::Owned(_)
            | Type::Tuple(_) => {
                let contents = ty.contents().into_iter().cloned().collect::<Vec<_>>();
                find(&contents)
            }
            Type::Class(_, Some(dll), path, name, _, args) => {
                if self.is_thread_safe(ty, dll, path, name) {
                    return find(args);
                }
                if !matches!(ty, Type::Class(ClassKind::Struct, ..)) {
                    return Some(ty.clone());
                }
                // 参照や配列など、この言語の型で表せないフィールドは、他のスレッドと共有しているかもしれない
                let library = self.library().ok();
                let fields = library.and_then(|library| library.field_types(ty));
                fields
                    .is_none_or(|fields| find(&fields).is_some())
                    .then(|| ty.clone())
            }
            _ if is_iterator(ty) => Some(ty.clone()),
            Type::Class(..) => {
                let fields = self.struct_fields(ty).unwrap_or_default();
                let types = fields.iter().map(|field| field.borrow().ty.clone());
                find(&types.collect::<Vec<_>>())
            }
            Type::Fn(FnKind::Local, ..)
            | Type::Action(FnKind::Local, _)
            | Type::Ptr(..)
            | Type::Param(_)
            | Type::Trait(..) => Some(ty.clone()),
            // まだ決まっていない型は、型推論が終わってから調べる
            Type::Fn(FnKind::Send, ..)
            | Type::Action(FnKind::Send, _)
            | Type::Numeric(_)
            | Type::Float(_)
            | Type::Bool
            | Type::Char
            | Type::String
            | Type::Enum(..)
            | Type::Unit
            | Type::Never
            | Type::Closure(..)
            | Type::Unknown
            | Type::RRIdent(_) => None,
        }
    }

    /// 複数のスレッドで同時に使える、.NETの型か。型引数は調べない
    fn is_thread_safe(&self, ty: &Type, dll: &Dll, path: &[String], name: &str) -> bool {
        let Some(namespace) = system_namespace(dll, path) else {
            return false;
        };
        let is_nested = matches!(ty, Type::Class(ClassKind::NestedClass { .. }, ..));
        // `ImmutableList<T>.Builder`などは、1つのスレッドで使う
        let mut namespaces = THREAD_SAFE_NAMESPACES.iter();
        let is_base = |name| self.conversion(ty, &Type::system_class(name)).is_some();
        THREAD_SAFE.contains(&(&namespace, name))
            || !is_nested && namespaces.any(|other| is_within(&namespace, other))
            || namespace == "System.Text" && name.ends_with("Encoding")
            || is_base("Exception")
    }

    /// `ty`型の値を、別のスレッドで使えるようにする方法
    pub(super) fn suggest_send(&self, ty: &Type) -> Option<String> {
        let local = self.find_local(ty)?;
        Some(match &local {
            Type::Param(_) => format!("add a bound to the generic parameter: `{local}: Send`"),
            Type::Fn(..) => suggest_sent(&into_sent(local.clone()), &local)?,
            Type::Ptr(..) => "pass the value instead of the reference".to_string(),
            ty if is_iterator(ty) => {
                "the iterator may refer to a `Vec` of this thread. Use `.collect()` to pass the items"
                    .to_string()
            }
            Type::Class(_, Some(_), ..) => {
                let contained = if local == *ty {
                    format!("`{local}`")
                } else {
                    format!("it contains `{local}`, which")
                };
                format!("{contained} may not work on several threads at the same time. Create it in the closure instead")
            }
            _ => return None,
        })
    }
}
