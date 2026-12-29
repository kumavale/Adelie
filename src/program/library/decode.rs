//! メタデータに書かれた型を、Adelieの型にする

use crate::dotnet::assembly::{MAX_NESTING, TypeId, strip_arity};
use crate::dotnet::metadata::{Method, read_compressed};
use crate::program::class::ClassKind;
use crate::program::library::{Library, Result};
use crate::program::types::{FnKind, MAX_TUPLE_LEN, RRType, RefKind, Type, TypeArgs, TypeParam};
use std::collections::HashSet;

impl Library {
    pub(super) fn type_of(&self, id: TypeId) -> Result<Type> {
        if let Some(ty) = self.types.borrow().get(&id) {
            return ty.clone();
        }
        // 壊れたアセンブリで、継承が循環している場合は、継承元の型を使えないものとして扱う
        self.types
            .borrow_mut()
            .insert(id, Err("a class with circular inheritance".to_string()));
        let ty = self.make_type(id);
        self.types.borrow_mut().insert(id, ty.clone());
        ty
    }

    fn make_type(&self, id: TypeId) -> Result<Type> {
        let (path, name) = self.location(id);
        let is_linked = self.assemblies.is_linked(id);
        if let [namespace] = &path[..]
            && namespace == "System"
            && !is_linked
            && let Some(ty) = Type::from_dotnet_name(&name)
        {
            return Ok(ty);
        }
        let params = self.type_params(id).into_iter().enumerate();
        let args = params
            .map(|(index, param)| {
                RRType::new(Type::Param(TypeParam {
                    name: param.name.to_string(),
                    index,
                    is_method: false,
                }))
            })
            .collect::<Vec<_>>();
        // 言語に組み込まれている型。`List<T>.Enumerator`のように、中にある型は含まない
        let namespace = (!is_linked && !name.contains('/')).then(|| path.join("."));
        match (
            namespace.unwrap_or_default().as_str(),
            strip_arity(&name),
            &args[..],
        ) {
            ("System.Collections.Generic", "List", [item]) => return Ok(Type::Vec(item.clone())),
            ("System", "ValueTuple", [_, ..]) if args.len() <= MAX_TUPLE_LEN => {
                return Ok(Type::Tuple(args));
            }
            ("System", "Action", _) => {
                return Ok(Type::Fn(FnKind::Local, args, RRType::new(Type::Unit)));
            }
            ("System", "Func", [params @ .., rettype]) => {
                return Ok(Type::Fn(FnKind::Local, params.to_vec(), rettype.clone()));
            }
            _ => (),
        }
        let bases = self.assemblies.bases(id);
        if bases.len() == MAX_NESTING {
            return Err("a class with too many base classes".to_string());
        }
        let reference = Some(self.dll(id));
        let base = self.assemblies.base(id);
        let is_base = |name: &str| base.is_some() && self.assemblies.find(name) == base;
        if is_base("System.Enum") {
            // 外側の型の型引数も、型の一部になる
            if !args.is_empty() {
                return Err("an enum in a generic type".to_string());
            }
            if self.enum_repr_of(id).is_none() {
                return Err("an enum whose values are not integers".to_string());
            }
            return Ok(Type::Enum(reference, path, name));
        }
        // `System.Enum`自体は、`System.ValueType`を継承したクラスになっている
        if is_base("System.ValueType") && self.assemblies.find("System.Enum") != Some(id) {
            if self.assemblies.is_stack_only(id) {
                return Err(self.describe(id));
            }
            let kind = ClassKind::Struct;
            return Ok(Type::Class(kind, reference, path, name, None, args));
        }
        // ジェネリック型を継承している場合は、さらに継承元の型にする。ジェネリック型も含めた継承関係は、`distance`で調べる
        let base = (bases.into_iter())
            .filter(|id| self.type_params(*id).is_empty())
            .find_map(|id| self.type_of(id).ok());
        let is_disposable = self.is_disposable(id);
        let (kind, name) = match name.rsplit_once('/') {
            Some((parent, name)) => {
                let parent = parent.to_string();
                let kind = ClassKind::NestedClass {
                    parent,
                    is_disposable,
                };
                (kind, name.to_string())
            }
            None if is_disposable => (ClassKind::Disposable, name),
            None => (ClassKind::Class, name),
        };
        let base = base.map(RRType::new);
        Ok(Type::Class(kind, reference, path, name, base, args))
    }

    /// 使い終わった時に、`Dispose`を呼び出すクラスか
    fn is_disposable(&self, id: TypeId) -> bool {
        let Some(disposable) = self.assemblies.find("System.IDisposable") else {
            return false;
        };
        // 終わる前に`Dispose`を呼び出すと、例外になる
        let task = self.assemblies.find("System.Threading.Tasks.Task");
        let mut pending = [vec![id], self.assemblies.bases(id)].concat();
        if self.assemblies.def(id).is_interface()
            || task.is_some_and(|task| pending.contains(&task))
        {
            return false;
        }
        // 壊れたアセンブリでは、インターフェースが循環していることもある
        let mut visited = HashSet::new();
        while let Some(id) = pending.pop() {
            if id == disposable {
                return true;
            }
            if visited.insert(id) {
                let interfaces = self.assemblies.interfaces(id).iter();
                pending.extend(
                    interfaces.filter_map(|token| self.assemblies.resolve(id.assembly, *token)),
                );
            }
        }
        false
    }

    /// エラーに表示する、名前空間を含まない名前
    pub(super) fn describe(&self, id: TypeId) -> String {
        let name = self.assemblies.def(id).name;
        name.split_once('`')
            .map_or(name.to_string(), |(name, _)| format!("{name}<..>"))
    }

    /// シグネチャの先頭にある型。`signature`を、その型の後ろまで進める。
    /// `id`と`method_arity`は、シグネチャを使っている型と、関数の型引数の数
    pub(super) fn decode(
        &self,
        id: TypeId,
        method_arity: usize,
        signature: &mut &[u8],
    ) -> Result<Type> {
        self.decode_nested(id, method_arity, signature, MAX_NESTING)
    }

    /// `depth`は、型の中の型を読める残りの深さ
    fn decode_nested(
        &self,
        id: TypeId,
        method_arity: usize,
        signature: &mut &[u8],
        depth: usize,
    ) -> Result<Type> {
        let broken = || "an invalid signature".to_string();
        let depth = depth.checked_sub(1).ok_or_else(broken)?;
        let (kind, rest) = signature.split_first().ok_or_else(broken)?;
        *signature = rest;
        let read = |signature: &mut &[u8]| {
            let (value, rest) = read_compressed(signature).ok_or_else(broken)?;
            *signature = rest;
            Ok::<_, String>(value)
        };
        let system = |name: &str| {
            self.assemblies
                .find(&format!("System.{name}"))
                .ok_or_else(|| name.to_string())
                .and_then(|id| self.type_of(id))
        };
        match kind {
            0x01 => Ok(Type::Unit),
            0x02 => system("Boolean"),
            0x03 => system("Char"),
            0x04 => system("SByte"),
            0x05 => system("Byte"),
            0x06 => system("Int16"),
            0x07 => system("UInt16"),
            0x08 => system("Int32"),
            0x09 => system("UInt32"),
            0x0A => system("Int64"),
            0x0B => system("UInt64"),
            0x0C => system("Single"),
            0x0D => system("Double"),
            0x0E => system("String"),
            0x18 => system("IntPtr"),
            0x19 => system("UIntPtr"),
            0x1C => system("Object"),
            // 配列は、関数の引数と戻り値としてだけ使える
            0x10 => match self.decode_nested(id, method_arity, signature, depth)? {
                Type::ForeignArray(_) => Err("a reference to an array".to_string()),
                Type::Action(..) => Err("a reference to `System.Action`".to_string()),
                ty => Ok(Type::Ptr(RefKind::Mut, RRType::new(ty))),
            },
            0x1D => match self.decode_nested(id, method_arity, signature, depth)? {
                Type::ForeignArray(_) => Err("a nested array".to_string()),
                ty => Ok(Type::ForeignArray(RRType::new(ty))),
            },
            0x11 | 0x12 => {
                let token = read(signature)?;
                let id = self.decode_type_id(id, token).ok_or_else(broken)?;
                if self.type_param_count(id) != 0 {
                    return Err(broken());
                }
                self.type_of(id).map(Type::into_foreign)
            }
            0x15 => {
                *signature = signature.get(1..).ok_or_else(broken)?;
                let token = read(signature)?;
                let generic = self.decode_type_id(id, token).ok_or_else(broken)?;
                let ty = self.type_of(generic)?;
                let args = (0..read(signature)?)
                    .map(
                        |_| match self.decode_nested(id, method_arity, signature, depth)? {
                            Type::Ptr(..) => Err(self.describe(generic)),
                            // `Vec`の要素や、クロージャの仮引数にすると、配列の値を使えてしまう
                            Type::ForeignArray(_)
                                if matches!(ty, Type::Vec(_) | Type::Tuple(_) | Type::Fn(..)) =>
                            {
                                Err(self.describe(generic))
                            }
                            // 型引数にすると、`fn`型に変換できない
                            Type::Action(..) => Err(self.describe(generic)),
                            ty => Ok(RRType::new(ty)),
                        },
                    )
                    .collect::<Result<Vec<_>>>()?;
                if args.len() != self.type_param_count(generic) {
                    return Err(broken());
                }
                Ok(ty
                    .substitute(TypeArgs {
                        of_type: &args,
                        of_method: &[],
                    })
                    .into_foreign())
            }
            0x0F | 0x1B => Err("a pointer".to_string()),
            0x13 | 0x1E => {
                let index = read(signature)? as usize;
                let is_method = *kind == 0x1E;
                let count = if is_method {
                    method_arity
                } else {
                    self.type_param_count(id)
                };
                if index >= count {
                    return Err(broken());
                }
                Ok(Type::Param(TypeParam {
                    name: String::new(),
                    index,
                    is_method,
                }))
            }
            0x14 => Err("a multidimensional array".to_string()),
            // 呼び出す時にも同じものを書く必要があるので、無視できない
            0x1F | 0x20 => {
                let token = read(signature)?;
                let modifier = self.decode_type_id(id, token);
                Err(match modifier.map(|id| self.assemblies.def(id).name) {
                    Some("InAttribute") => "a read-only reference",
                    Some("IsExternalInit") => "an `init` accessor",
                    Some("IsVolatile") => "the `volatile` modifier",
                    _ => "a custom modifier",
                }
                .to_string())
            }
            _ => Err(broken()),
        }
    }

    /// `method`が、`init`のプロパティに書き込むメソッドの場合は、戻り値の型の前にある印を読み、印になる型を返す。
    /// 印は、それぞれのアセンブリで宣言していることもある
    pub(super) fn decode_init(
        &self,
        id: TypeId,
        method: &Method,
        signature: &mut &[u8],
    ) -> Option<Type> {
        let (0x1F, rest) = signature.split_first().map(|(kind, rest)| (*kind, rest))? else {
            return None;
        };
        let (token, rest) = read_compressed(rest)?;
        let modifier = self.decode_type_id(id, token)?;
        if self.assemblies.def(modifier).name != "IsExternalInit"
            || method.is_static()
            || !method.name.starts_with("set_")
        {
            return None;
        }
        let ty = self.type_of(modifier).ok()?;
        *signature = rest;
        Some(ty)
    }

    /// フィールドの型
    pub(super) fn decode_field(&self, id: TypeId, signature: &[u8]) -> Result<Type> {
        match self.decode(id, 0, &mut signature.get(1..).unwrap_or_default())? {
            ty @ (Type::ForeignArray(_) | Type::Action(..)) => Err(ty.to_string()),
            ty => Ok(ty),
        }
    }

    fn decode_type_id(&self, id: TypeId, token: u32) -> Option<TypeId> {
        self.assemblies.resolve(
            id.assembly,
            self.assemblies.meta(id).decode_type_token(token)?,
        )
    }
}
