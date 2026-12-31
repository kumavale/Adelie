//! .NETのライブラリの型や関数を、`extern`で宣言しなくても使えるようにする
//!
//! 読み込んだアセンブリの情報を、必要になったものだけ、この言語の型に変換する。
//! この言語では表せない型を使う関数は、使えないものとして扱う

mod decode;
pub mod member;

use crate::dotnet::assembly::{Assemblies, Framework, LinkedAssembly, MAX_NESTING, Named, TypeId};
use crate::dotnet::metadata;
use crate::dotnet::metadata::TypeToken;
use crate::error::{Code, Failure};
use crate::program::callee::{Callee, DELEGATE_METHOD, GenericParam};
use crate::program::class::{ClassKind, EnumDef};
use crate::program::dll::{Dll, DllOrigin};
use crate::program::library::member::Constant;
use crate::program::object::EnumObject;
use crate::program::types::{Numeric, RRType, Type, TypeArgs};
use std::cell::{Cell, RefCell};
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

/// 使えない理由
/// 使えない場合は、その理由を返す
type Result<T, E = String> = std::result::Result<T, E>;

/// `Vec`を変更する、`System.Collections.Generic.List<T>`のメソッド
const VEC_MUT_METHODS: [&str; 15] = [
    "Add",
    "AddRange",
    "Clear",
    "EnsureCapacity",
    "Insert",
    "InsertRange",
    "Remove",
    "RemoveAll",
    "RemoveAt",
    "RemoveRange",
    "Reverse",
    "Sort",
    "TrimExcess",
    "set_Capacity",
    "set_Item",
];

/// 1つの型について調べる、継承元の型とインターフェースの数の上限。
/// 型引数を変えながら互いに実装するインターフェースがあると、小さなアセンブリでも、数が際限なく増えてしまう
pub const MAX_ANCESTORS: usize = 500;

#[derive(Debug)]
pub struct Library {
    assemblies: Assemblies,
    /// ジェネリックな型の型引数は、`Type::Param`になっている
    types: RefCell<HashMap<TypeId, Result<Type>>>,
    enums: RefCell<HashMap<TypeId, Rc<EnumDef>>>,
    /// 標準ライブラリ以外で使ったか
    is_used: Cell<bool>,
}

/// 名前が指すもの
#[derive(Clone, Debug)]
pub enum LibraryItem {
    /// 名前空間を含む名前
    Namespace(String),
    /// 同じ名前で、型引数の数が違う型。1つ以上ある。型引数は、`Type::Param`になっている
    Types(Vec<Type>),
    Enum(Rc<EnumDef>),
}

/// 型引数を実際の型に置き換えた型
#[derive(Clone, Debug, PartialEq)]
struct Instance {
    id: TypeId,
    /// この言語では表せない型が含まれる場合は`None`になる。その場合も、型引数を使わない関数は使える
    args: Option<Vec<RRType>>,
}

impl Instance {
    /// 型引数を置き換えた`ty`。型引数が分からない場合は、`ty`が型引数を使わない場合だけ使える
    fn substitute(&self, ty: Type) -> Option<Type> {
        match &self.args {
            Some(args) => Some(ty.substitute(TypeArgs {
                of_type: args,
                of_method: &[],
            })),
            None => (!ty.uses_type_param()).then_some(ty),
        }
    }
}

impl Library {
    pub fn load(linked: &[LinkedAssembly]) -> Result<Self, Failure> {
        Ok(Library {
            assemblies: Assemblies::load(linked)?,
            types: RefCell::new(HashMap::new()),
            enums: RefCell::new(HashMap::new()),
            is_used: Cell::new(false),
        })
    }

    pub fn assemblies(&self) -> &Assemblies {
        &self.assemblies
    }

    /// プログラムで、.NETのライブラリを直接使ったことを記録する
    pub fn set_used(&self) {
        self.is_used.set(true);
    }

    /// `names`のアセンブリを使うプログラムに必要なフレームワーク。ライブラリを直接使っていない場合は`None`。
    /// 標準ライブラリは、対応している最も古い.NETにもある機能だけを使っている
    pub fn frameworks(&self, names: &HashSet<String>) -> Option<Vec<Framework>> {
        self.is_used
            .get()
            .then(|| self.assemblies.frameworks(names))
    }

    /// `ed`が、`extern`で宣言したものではなく、ライブラリから読み込んだものか
    pub fn has_enum(&self, ed: &Rc<EnumDef>) -> bool {
        self.enums
            .borrow()
            .values()
            .any(|other| Rc::ptr_eq(other, ed))
    }

    /// `namespace`の中の`name`。`namespace`が空の場合は、最も外側にあるもの
    pub fn find_item(&self, namespace: &str, name: &str) -> Result<Option<LibraryItem>, Failure> {
        let name = if namespace.is_empty() {
            name.to_string()
        } else {
            format!("{namespace}.{name}")
        };
        match self.assemblies.find_named(&name)? {
            Some(Named::Types(ids)) => self.item(&ids).map(Some),
            Some(Named::Namespace) => Ok(Some(LibraryItem::Namespace(name))),
            None => Ok(None),
        }
    }

    /// `outer`型の中にある型
    pub fn find_nested(&self, outer: &Type, name: &str) -> Result<Option<LibraryItem>, Failure> {
        let ids = self
            .instance(outer)
            .map(|outer| self.assemblies.find_all_nested(outer.id, name))
            .unwrap_or_default();
        if ids.is_empty() {
            Ok(None)
        } else {
            self.item(&ids).map(Some)
        }
    }

    /// `ids`は、同じ名前の型
    fn item(&self, ids: &[TypeId]) -> Result<LibraryItem, Failure> {
        let first = self.type_of(ids[0]);
        if let Ok(Type::Enum(..)) = first {
            return Ok(LibraryItem::Enum(self.enum_def(ids[0])));
        }
        let found = (ids.iter())
            .filter_map(|id| self.type_of(*id).ok())
            .collect::<Vec<_>>();
        match first {
            Err(reason) if found.is_empty() => {
                let name = self.describe(ids[0]);
                let message = if self.assemblies.is_stack_only(ids[0]) {
                    format!("`{name}` can only be stored on the stack, which is not supported yet")
                } else {
                    format!("`{name}` is not supported yet, because it is {reason}")
                };
                Err(Failure::new(Code::UnsupportedMember, message))
            }
            _ => Ok(LibraryItem::Types(found)),
        }
    }

    /// 名前空間を含まない名前から、`use`に書くパスを探す
    pub fn suggest(&self, name: &str) -> Vec<String> {
        let mut found = self
            .assemblies
            .find_by_simple_name(name)
            .into_iter()
            .collect::<Vec<_>>();
        // よく使われるものは、浅い名前空間にあることが多い
        found.sort_by_key(|full| {
            (
                !full.starts_with("System."),
                full.matches('.').count(),
                *full,
            )
        });
        found
            .into_iter()
            .map(|full| full.replace('.', "::"))
            .collect()
    }

    /// `ty`型の、.NETでの定義と型引数
    fn instance(&self, ty: &Type) -> Option<Instance> {
        let find = |dll: &Dll, path: &[String], name: &str| {
            let mut names = name.split('/');
            let outermost = path
                .iter()
                .map(|segment| segment.as_str())
                .chain(names.next())
                .collect::<Vec<_>>()
                .join(".");
            let outermost = self.assemblies.find_in(&dll.name, &outermost)?;
            names.try_fold(outermost, |outer, name| {
                self.assemblies.find_nested(outer, name)
            })
        };
        let id = match ty {
            Type::Class(kind, Some(dll), path, name, ..) => find(dll, path, &kind.full_name(name)),
            Type::Enum(Some(dll), path, name) => find(dll, path, name),
            Type::Vec(_) => self.assemblies.find("System.Collections.Generic.List`1"),
            Type::Array(..) => self.assemblies.find("System.Array"),
            Type::Tuple(types) => self
                .assemblies
                .find(&format!("System.ValueTuple`{}", types.len())),
            Type::Fn(..) => self.assemblies.find(&format!(
                "System.{}",
                ty.delegate_name()
                    .unwrap_or("MulticastDelegate".to_string())
            )),
            ty => self
                .assemblies
                .find(&format!("System.{}", ty.dotnet_name()?)),
        }?;
        Some(Instance {
            id,
            args: Some(ty.type_args()),
        })
    }

    /// `instance`が表す、この言語での型
    fn instance_type(&self, instance: &Instance) -> Result<Type> {
        let ty = self.type_of(instance.id)?;
        instance
            .substitute(ty)
            .ok_or_else(|| self.describe_args(instance.id))
    }

    /// 型引数がこの言語では表せない場合の、使えない理由
    fn describe_args(&self, id: TypeId) -> String {
        format!("an unsupported generic argument of `{}`", self.describe(id))
    }

    /// `from`の定義に書かれた、`token`が指す型
    fn resolve(&self, from: &Instance, token: TypeToken) -> Option<Instance> {
        let id = self.assemblies.resolve(from.id.assembly, token)?;
        let TypeToken::Spec(row) = token else {
            // 壊れたアセンブリでは、型引数が足りないことがある
            let args = (self.type_param_count(id) == 0).then_some(vec![]);
            return Some(Instance { id, args });
        };
        let ty = self.decode(
            from.id,
            0,
            &mut self.assemblies.meta(from.id).type_spec(row),
        );
        let instance = ty
            .ok()
            .and_then(|ty| from.substitute(ty))
            // 壊れたアセンブリでは、継承元をたどるたびに、型引数が大きくなることがある
            .filter(|ty| !ty.is_too_large())
            .and_then(|ty| self.instance(&ty));
        Some(instance.unwrap_or(Instance { id, args: None }))
    }

    /// 継承元の型
    fn base(&self, instance: &Instance) -> Option<Instance> {
        self.resolve(instance, self.assemblies.def(instance.id).extends?)
    }

    /// 直接実装しているインターフェース
    fn interfaces(&self, instance: &Instance) -> Vec<Instance> {
        self.assemblies
            .interfaces(instance.id)
            .iter()
            .filter_map(|token| self.resolve(instance, *token))
            .collect()
    }

    fn type_params(&self, id: TypeId) -> Vec<metadata::GenericParam<'_>> {
        self.assemblies.meta(id).type_params(id.row).collect()
    }

    fn type_param_count(&self, id: TypeId) -> usize {
        self.assemblies.meta(id).type_param_count(id.row)
    }

    /// 型引数の宣言。`id`は、宣言がある型。`method_arity`は、宣言がある関数の、型引数の数
    fn generic_param(
        &self,
        id: TypeId,
        method_arity: usize,
        param: &metadata::GenericParam,
    ) -> GenericParam {
        let base = |token: &TypeToken| match token {
            TypeToken::Spec(row) => self.decode(
                id,
                method_arity,
                &mut self.assemblies.meta(id).type_spec(*row),
            ),
            token => self.type_of(
                self.assemblies
                    .resolve(id.assembly, *token)
                    .ok_or("an invalid constraint")?,
            ),
        };
        GenericParam {
            name: param.name.to_string(),
            needs_reference: param.needs_reference(),
            needs_value: param.needs_value(),
            needs_ctor: param.needs_ctor(),
            bases: param
                .constraints
                .iter()
                .filter_map(|token| base(token).ok())
                .map(RRType::new)
                .collect(),
        }
    }

    /// `ty`型の、型引数の宣言
    pub fn generics(&self, ty: &Type) -> Vec<GenericParam> {
        let Some(Instance { id, .. }) = self.instance(ty) else {
            return vec![];
        };
        self.type_params(id)
            .iter()
            .map(|param| self.generic_param(id, 0, param))
            .collect()
    }

    fn dll(&self, id: TypeId) -> Dll {
        let origin = if self.assemblies.is_linked(id) {
            DllOrigin::Linked
        } else {
            DllOrigin::Framework
        };
        Dll::new(self.assemblies.assembly_name(id), origin)
    }

    /// 名前空間と、外側の型を含む名前
    fn location(&self, id: TypeId) -> (Vec<String>, String) {
        let mut defs = std::iter::successors(Some(id), |id| self.assemblies.outer(*id))
            .take(MAX_NESTING)
            .map(|id| self.assemblies.def(id))
            .collect::<Vec<_>>();
        defs.reverse();
        let path = defs[0]
            .namespace
            .split('.')
            .filter(|segment| !segment.is_empty())
            .map(|segment| segment.to_string())
            .collect();
        let names = defs.iter().map(|def| def.name).collect::<Vec<_>>();
        (path, names.join("/"))
    }

    fn enum_def(&self, id: TypeId) -> Rc<EnumDef> {
        if let Some(ed) = self.enums.borrow().get(&id) {
            return Rc::clone(ed);
        }
        let (path, name) = self.location(id);
        let mut ed = EnumDef::new(name, path, Some(self.dll(id)));
        let (meta, def) = (self.assemblies.meta(id), self.assemblies.def(id));
        for (row, kind, value) in meta
            .field_constants()
            .filter(|(row, ..)| def.fields.contains(row))
        {
            let value = match Constant::parse(kind, value) {
                Some(Constant::I32(value)) => value as i64,
                Some(Constant::I64(value)) => value,
                _ => continue,
            };
            ed.fields
                .push(EnumObject::new(meta.field(row).name.to_string(), value));
        }
        let ed = Rc::new(ed);
        self.enums.borrow_mut().insert(id, Rc::clone(&ed));
        ed
    }

    /// `System.Nullable<T>`か。値型だが、C#の`where T : struct`を満たさない
    pub fn is_nullable(&self, ty: &Type) -> bool {
        let nullable = self.assemblies.find("System.Nullable`1");
        nullable.is_some() && self.instance(ty).map(|instance| instance.id) == nullable
    }

    /// `ty`型の`enum`の値を表す整数の型
    pub fn enum_repr(&self, ty: &Type) -> Option<Numeric> {
        self.enum_repr_of(self.instance(ty)?.id)
    }

    /// `enum`の値を入れる、`value__`という名前のフィールドの型。整数ではない場合は`None`
    fn enum_repr_of(&self, id: TypeId) -> Option<Numeric> {
        let (meta, def) = (self.assemblies.meta(id), self.assemblies.def(id));
        let mut fields = def.fields.map(|row| meta.field(row));
        let [0x06, kind] = fields.find(|field| !field.is_static())?.signature else {
            return None;
        };
        Some(match kind {
            0x04 => Numeric::I8,
            0x02 | 0x05 => Numeric::U8,
            0x06 => Numeric::I16,
            0x03 | 0x07 => Numeric::U16,
            0x08 => Numeric::I32,
            0x09 => Numeric::U32,
            0x0A => Numeric::I64,
            0x0B => Numeric::U64,
            _ => return None,
        })
    }

    /// `instance`の型と、その継承元の型。インターフェースの場合は、継承元のインターフェースと`System.Object`
    fn hierarchy(&self, instance: Instance) -> Vec<Instance> {
        if !self.assemblies.def(instance.id).is_interface() {
            let mut found = vec![instance];
            while let Some(base) = self.base(&found[found.len() - 1])
                && found.iter().all(|other| other.id != base.id)
            {
                found.push(base);
            }
            return found;
        }
        let mut found = self
            .ancestors_of(instance)
            .into_iter()
            .map(|(instance, _)| instance)
            .collect::<Vec<_>>();
        found.extend(self.assemblies.find("System.Object").map(|id| Instance {
            id,
            args: Some(vec![]),
        }));
        found
    }

    /// `ty`型と、継承か実装をしている全ての型。継承関係がどれだけ離れているかも返す
    fn ancestors(&self, ty: &Type) -> Vec<(Instance, usize)> {
        let instance = |name: &str, args: Vec<RRType>| {
            self.assemblies.find(name).map(|id| Instance {
                id,
                args: Some(args),
            })
        };
        let base = |name: &str| instance(name, vec![]);
        let first = match ty {
            // プログラムで定義した型
            Type::Class(ClassKind::Struct, None, ..) => base("System.ValueType"),
            Type::Enum(None, ..) => base("System.Enum"),
            ty => self.instance(ty),
        };
        let mut found = first.map_or(vec![], |first| self.ancestors_of(first));
        if let Type::Array(item_ty, _) = ty {
            // 要素の型で決まるインターフェースは、`System.Array`の定義には書かれていない
            for name in ["IList", "IReadOnlyList"] {
                let name = format!("System.Collections.Generic.{name}`1");
                let interface = instance(&name, vec![item_ty.clone()]);
                for (interface, distance) in interface.map_or(vec![], |ty| self.ancestors_of(ty)) {
                    if !found.iter().any(|(other, _)| *other == interface) {
                        found.push((interface, distance + 1));
                    }
                }
            }
        }
        found
    }

    /// `first`と、その継承元の型と、実装しているインターフェースを、近い順に並べたもの。2つ目の値は、`first`からの距離。
    /// 上限を超えたものは、実装していないものとして扱う
    fn ancestors_of(&self, first: Instance) -> Vec<(Instance, usize)> {
        let mut found = vec![(first, 0)];
        // それぞれの型の継承先の型の、`found`での位置
        let mut children = vec![None];
        let mut i = 0;
        while found.len() < MAX_ANCESTORS
            && let Some((instance, distance)) = found.get(i).cloned()
        {
            let descendants = std::iter::successors(Some(i), |i| children[*i])
                .map(|i| found[i].0.id)
                .collect::<Vec<_>>();
            for instance in self
                .base(&instance)
                .into_iter()
                .chain(self.interfaces(&instance))
            {
                // 壊れたアセンブリで循環していると、型引数が違う同じ型が、終わりなく見つかることがある
                if !found.iter().any(|(other, _)| *other == instance)
                    && !descendants.contains(&instance.id)
                {
                    found.push((instance, distance + 1));
                    children.push(Some(i));
                }
            }
            i += 1;
        }
        found
    }

    /// `from`型の値を`to`型として扱える場合は、継承関係がどれだけ離れているかを返す
    pub fn distance(&self, from: &Type, to: &Type) -> Option<usize> {
        self.distance_within(from, to, &Cell::new(2 * MAX_ANCESTORS))
    }

    /// `rest`は、型引数も含めて、あと何個の型を調べるか。
    /// `class C : I<I<C>>`の`I`が反変だと、`C`を`I<C>`にできるかを調べるために、同じことを調べる必要がある
    fn distance_within(&self, from: &Type, to: &Type, rest: &Cell<usize>) -> Option<usize> {
        let to = self.instance(to)?;
        let to_args = to.args?;
        let params = self.type_params(to.id);
        let ancestors = self.ancestors(from);
        rest.set(rest.get().saturating_sub(ancestors.len()));
        if rest.get() == 0 {
            return None;
        }
        ancestors
            .into_iter()
            .filter(|(instance, _)| instance.id == to.id)
            .find_map(|(instance, distance)| {
                let args = instance.args?;
                let args = args.iter().zip(&to_args).zip(&params);
                let costs = args.map(|((from, to), param)| {
                    self.distance_of_arg(&from.get_type(), &to.get_type(), param, rest)
                });
                Some(distance + costs.sum::<Option<usize>>()?)
            })
    }

    /// 型引数が`from`の型の値を、型引数が`to`の型として扱える場合は、どれだけ離れているかを返す
    fn distance_of_arg(
        &self,
        from: &Type,
        to: &Type,
        param: &metadata::GenericParam,
        rest: &Cell<usize>,
    ) -> Option<usize> {
        if from.may_equal(to) {
            // 決まっていない部分は、渡すことが決まってから推論する
            let is_same = from.dotnet_name() == to.dotnet_name();
            return Some(if is_same {
                0
            } else {
                from.literal_distance(to).max(1)
            });
        }
        let is_reference = |ty: &Type| !ty.is_valuetype() && !matches!(ty, Type::Param(_));
        match (is_reference(from) && is_reference(to), param) {
            (true, param) if param.is_covariant() => self.distance_within(from, to, rest),
            (true, param) if param.is_contravariant() => self.distance_within(to, from, rest),
            _ => None,
        }
    }

    /// `from`型が、`to`と同じ定義の型を、継承か実装をしている場合は、その型引数
    pub fn args_as(&self, from: &Type, to: &Type) -> Option<Vec<RRType>> {
        let to = self.instance(to)?;
        self.ancestors(from)
            .into_iter()
            .find(|(instance, _)| instance.id == to.id)?
            .0
            .args
    }

    /// `ty`型の値が実装している、`System.Collections.Generic.IEnumerable<T>`。`T`が違うものを、2つ以上実装していることもある
    pub fn enumerables(&self, ty: &Type) -> Vec<Type> {
        let Some(id) = self
            .assemblies
            .find("System.Collections.Generic.IEnumerable`1")
        else {
            return vec![];
        };
        let implemented = self
            .ancestors(ty)
            .into_iter()
            .filter(|(instance, _)| instance.id == id);
        implemented
            .filter_map(|(instance, _)| self.instance_type(&instance).ok())
            .collect()
    }

    /// `ty`型の値が、型引数のない`System.Collections.IEnumerable`を実装しているか
    pub fn is_untyped_enumerable(&self, ty: &Type) -> bool {
        self.assemblies
            .find("System.Collections.IEnumerable")
            .is_some_and(|id| {
                self.ancestors(ty)
                    .iter()
                    .any(|(instance, _)| instance.id == id)
            })
    }

    /// `ty`がデリゲートの場合は、呼び出される関数
    pub fn delegate(&self, ty: &Type) -> Option<Result<Callee, Failure>> {
        let base = self.assemblies.base(self.instance(ty)?.id)?;
        if self.assemblies.find("System.MulticastDelegate") != Some(base) {
            return None;
        }
        Some(self.find_functions(ty, DELEGATE_METHOD).and_then(|funcs| {
            let func = funcs.into_iter().next();
            func.ok_or_else(|| {
                let message = format!("`{ty}` is an invalid delegate");
                Failure::new(Code::UnsupportedMember, message)
            })
        }))
    }
}
