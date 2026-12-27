//! メタデータに書かれた型を、Adelieの型にする

use crate::dotnet::assembly::{MAX_NESTING, TypeId, strip_arity};
use crate::dotnet::metadata::read_compressed;
use crate::program::class::ClassKind;
use crate::program::library::{Library, Result};
use crate::program::types::{MAX_TUPLE_LEN, RRType, RefKind, Type, TypeArgs, TypeParam};
use std::collections::HashSet;

impl Library {
    pub(super) fn type_of(&self, id: TypeId) -> Result<Type> {
        if let Some(ty) = self.types.borrow().get(&id) {
            return ty.clone();
        }
        // 壊れたアセンブリで、継承が循環している場合は、継承元の型を使えないものとして扱う
        self.types
            .borrow_mut()
            .insert(id, Err("circular inheritance".to_string()));
        let ty = self.make_type(id);
        self.types.borrow_mut().insert(id, ty.clone());
        ty
    }

    fn make_type(&self, id: TypeId) -> Result<Type> {
        let (path, name) = self.location(id);
        if let [namespace] = &path[..]
            && namespace == "System"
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
        match (path.join(".").as_str(), strip_arity(&name), &args[..]) {
            ("System.Collections.Generic", "List", [item]) => return Ok(Type::Vec(item.clone())),
            ("System", "ValueTuple", [_, ..]) if args.len() <= MAX_TUPLE_LEN => {
                return Ok(Type::Tuple(args));
            }
            ("System", "Action", _) => return Ok(Type::Fn(args, RRType::new(Type::Unit))),
            ("System", "Func", [params @ .., rettype]) => {
                return Ok(Type::Fn(params.to_vec(), rettype.clone()));
            }
            _ => (),
        }
        let reference = Some(self.assemblies.assembly_name(id).to_string());
        let base = self.assemblies.base(id);
        Ok(match base.map(|base| self.describe(base)).as_deref() {
            Some("Enum") => Type::Enum(reference, path, name),
            // `System.Enum`自体は、`System.ValueType`を継承したクラスになっている
            Some("ValueType") if name != "Enum" => {
                if self.assemblies.is_stack_only(id) {
                    return Err(self.describe(id));
                }
                Type::Class(ClassKind::Struct, reference, path, name, None, args)
            }
            _ => {
                // ジェネリック型を継承している場合は、さらに継承元の型にする。ジェネリック型も含めた継承関係は、`distance`で調べる
                let base = (self.assemblies.bases(id).into_iter())
                    .filter(|id| self.type_params(*id).is_empty())
                    .find_map(|id| self.type_of(id).ok());
                let (kind, name) = match name.rsplit_once('/') {
                    Some((parent, name)) => {
                        (ClassKind::NestedClass(parent.to_string()), name.to_string())
                    }
                    None if self.is_disposable(id) => (ClassKind::Disposable, name),
                    None => (ClassKind::Class, name),
                };
                Type::Class(kind, reference, path, name, base.map(RRType::new), args)
            }
        })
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

    /// シグネチャの先頭にある型。`signature`を、その型の後ろまで進める
    pub(super) fn decode(&self, id: TypeId, signature: &mut &[u8]) -> Result<Type> {
        self.decode_nested(id, signature, MAX_NESTING)
    }

    /// `depth`は、型の中の型を読める残りの深さ
    fn decode_nested(&self, id: TypeId, signature: &mut &[u8], depth: usize) -> Result<Type> {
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
            0x10 => match self.decode_nested(id, signature, depth)? {
                Type::ForeignArray(_) => Err("a reference to an array".to_string()),
                Type::Action(_) => Err("a reference to `System.Action`".to_string()),
                ty => Ok(Type::Ptr(RefKind::Mut, RRType::new(ty))),
            },
            0x1D => match self.decode_nested(id, signature, depth)? {
                Type::ForeignArray(_) => Err("a nested array".to_string()),
                ty => Ok(Type::ForeignArray(RRType::new(ty))),
            },
            0x11 | 0x12 => {
                let token = read(signature)?;
                self.type_of(self.decode_type_id(id, token).ok_or_else(broken)?)
                    .map(Type::into_foreign)
            }
            0x15 => {
                *signature = signature.get(1..).ok_or_else(broken)?;
                let token = read(signature)?;
                let generic = self.decode_type_id(id, token).ok_or_else(broken)?;
                let ty = self.type_of(generic)?;
                let args = (0..read(signature)?)
                    .map(|_| match self.decode_nested(id, signature, depth)? {
                        Type::Ptr(..) => Err(self.describe(generic)),
                        // `Vec`の要素や、クロージャの仮引数にすると、配列の値を使えてしまう
                        Type::ForeignArray(_)
                            if matches!(ty, Type::Vec(_) | Type::Tuple(_) | Type::Fn(..)) =>
                        {
                            Err(self.describe(generic))
                        }
                        // 型引数にすると、`fn`型に変換できない
                        Type::Action(_) => Err(self.describe(generic)),
                        ty => Ok(RRType::new(ty)),
                    })
                    .collect::<Result<Vec<_>>>()?;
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
                Ok(Type::Param(TypeParam {
                    name: String::new(),
                    index,
                    is_method,
                }))
            }
            0x14 => Err("a multidimensional array".to_string()),
            0x1F | 0x20 => Err("a read-only reference".to_string()),
            _ => Err(broken()),
        }
    }

    /// フィールドの型
    pub(super) fn decode_field(&self, id: TypeId, signature: &[u8]) -> Result<Type> {
        match self.decode(id, &mut signature.get(1..).unwrap_or_default())? {
            ty @ (Type::ForeignArray(_) | Type::Action(_)) => Err(ty.to_string()),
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
