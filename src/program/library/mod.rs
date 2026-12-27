//! .NETのライブラリの型や関数を、`extern`で宣言しなくても使えるようにする
//!
//! 読み込んだアセンブリの情報を、必要になったものだけ、この言語の型に変換する。
//! この言語では表せない型を使う関数は、使えないものとして扱う

mod decode;
pub mod member;

use crate::dotnet::assembly::{Assemblies, Framework, LinkedAssembly, MAX_NESTING, Named, TypeId};
use crate::dotnet::metadata;
use crate::dotnet::metadata::TypeToken;
use crate::program::callee::{Callee, DELEGATE_METHOD, GenericParam};
use crate::program::class::{ClassKind, EnumDef};
use crate::program::library::member::Constant;
use crate::program::object::EnumObject;
use crate::program::types::{RRType, Type, TypeArgs};
use std::cell::{Cell, RefCell};
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

/// 使えない理由
type Result<T> = std::result::Result<T, String>;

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
    args: Vec<RRType>,
}

impl Library {
    pub fn load(linked: &[LinkedAssembly]) -> Result<Self> {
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
    pub fn find_item(&self, namespace: &str, name: &str) -> Result<Option<LibraryItem>> {
        let name = if namespace.is_empty() {
            name.to_string()
        } else {
            format!("{namespace}.{name}")
        };
        match self.assemblies.find_named(&name) {
            Some(Named::Types(ids)) => self.item(&ids).map(Some),
            Some(Named::Namespace) => Ok(Some(LibraryItem::Namespace(name))),
            None => Ok(None),
        }
    }

    /// `outer`型の中にある型
    pub fn find_nested(&self, outer: &Type, name: &str) -> Result<Option<LibraryItem>> {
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
    fn item(&self, ids: &[TypeId]) -> Result<LibraryItem> {
        let types = ids.iter().map(|id| self.type_of(*id)).collect::<Vec<_>>();
        if let Ok(Type::Enum(..)) = types[0] {
            return Ok(LibraryItem::Enum(self.enum_def(ids[0])));
        }
        let found = types.into_iter().flatten().collect::<Vec<_>>();
        if found.is_empty() {
            return Err(format!(
                "`{}` can only be stored on the stack, which is not supported yet",
                self.describe(ids[0])
            ));
        }
        Ok(LibraryItem::Types(found))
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
        let find = |path: &[String], name: &str| {
            let mut names = name.split('/');
            let outermost = path
                .iter()
                .map(|segment| segment.as_str())
                .chain(names.next())
                .collect::<Vec<_>>()
                .join(".");
            names.try_fold(self.assemblies.find(&outermost)?, |outer, name| {
                self.assemblies.find_nested(outer, name)
            })
        };
        let id = match ty {
            Type::Class(kind, Some(_), path, name, ..) => find(path, &kind.full_name(name)),
            Type::Enum(Some(_), path, name) => find(path, name),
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
            args: ty.type_args(),
        })
    }

    /// `instance`が表す、この言語での型
    fn instance_type(&self, instance: &Instance) -> Result<Type> {
        let ty = self.type_of(instance.id)?;
        Ok(ty.substitute(TypeArgs {
            of_type: &instance.args,
            of_method: &[],
        }))
    }

    /// `from`の定義に書かれた、`token`が指す型
    fn resolve(&self, from: &Instance, token: TypeToken) -> Option<Instance> {
        let id = self.assemblies.resolve(from.id.assembly, token)?;
        let TypeToken::Spec(row) = token else {
            return Some(Instance { id, args: vec![] });
        };
        let ty = self.decode(from.id, &mut self.assemblies.meta(from.id).type_spec(row));
        let instance = ty.ok().and_then(|ty| {
            self.instance(&ty.substitute(TypeArgs {
                of_type: &from.args,
                of_method: &[],
            }))
        });
        // 型引数がこの言語では表せない型でも、型引数を使わない関数は使える
        instance.or_else(|| {
            let args = self
                .type_params(id)
                .iter()
                .map(|_| RRType::new(Type::Unknown))
                .collect();
            Some(Instance { id, args })
        })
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

    /// 型引数の宣言。`id`は、宣言がある型
    fn generic_param(&self, id: TypeId, param: &metadata::GenericParam) -> GenericParam {
        let base = |token: &TypeToken| match token {
            TypeToken::Spec(row) => self.decode(id, &mut self.assemblies.meta(id).type_spec(*row)),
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
            .map(|param| self.generic_param(id, param))
            .collect()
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
        let mut ed = EnumDef::new(
            name,
            path,
            Some(self.assemblies.assembly_name(id).to_string()),
        );
        let (meta, def) = (self.assemblies.meta(id), self.assemblies.def(id));
        for (row, kind, value) in meta
            .field_constants()
            .filter(|(row, ..)| def.fields.contains(row))
        {
            let value = match Constant::parse(kind, value) {
                Some(Constant::I32(value)) => value as i64,
                Some(Constant::I64(value)) => {
                    ed.is_long = true;
                    value
                }
                _ => continue,
            };
            ed.fields
                .push(EnumObject::new(meta.field(row).name.to_string(), value));
        }
        let ed = Rc::new(ed);
        self.enums.borrow_mut().insert(id, Rc::clone(&ed));
        ed
    }

    /// 値が`i64`になる`enum`か
    pub fn is_long_enum(&self, ty: &Type) -> bool {
        matches!(ty, Type::Enum(..))
            && self
                .instance(ty)
                .is_some_and(|instance| self.enum_def(instance.id).is_long)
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
        found.extend(
            self.assemblies
                .find("System.Object")
                .map(|id| Instance { id, args: vec![] }),
        );
        found
    }

    /// `ty`型と、継承か実装をしている全ての型。継承関係がどれだけ離れているかも返す
    fn ancestors(&self, ty: &Type) -> Vec<(Instance, usize)> {
        let instance = |name: &str, args: Vec<RRType>| {
            self.assemblies.find(name).map(|id| Instance { id, args })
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

    /// `first`と、その継承元の型と、実装しているインターフェースを、近い順に並べたもの。2つ目の値は、`first`からの距離
    fn ancestors_of(&self, first: Instance) -> Vec<(Instance, usize)> {
        let mut found = vec![(first, 0)];
        // それぞれの型の継承先の型の、`found`での位置
        let mut children = vec![None];
        let mut i = 0;
        while let Some((instance, distance)) = found.get(i).cloned() {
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
        let to = self.instance(to)?;
        let params = self.type_params(to.id);
        self.ancestors(from)
            .into_iter()
            .filter(|(instance, _)| instance.id == to.id)
            .find_map(|(instance, distance)| {
                let args = instance.args.iter().zip(&to.args).zip(&params);
                let costs = args.map(|((from, to), param)| {
                    self.distance_of_arg(&from.get_type(), &to.get_type(), param)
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
            (true, param) if param.is_covariant() => self.distance(from, to),
            (true, param) if param.is_contravariant() => self.distance(to, from),
            _ => None,
        }
    }

    /// `from`型が、`to`と同じ定義の型を、継承か実装をしている場合は、その型引数
    pub fn args_as(&self, from: &Type, to: &Type) -> Option<Vec<RRType>> {
        let to = self.instance(to)?;
        self.ancestors(from)
            .into_iter()
            .find(|(instance, _)| instance.id == to.id)
            .map(|(instance, _)| instance.args)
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
    pub fn delegate(&self, ty: &Type) -> Option<Result<Callee>> {
        let id = self.instance(ty)?.id;
        if self.describe(self.assemblies.base(id)?) != "MulticastDelegate" {
            return None;
        }
        Some(self.find_functions(ty, DELEGATE_METHOD).and_then(|funcs| {
            funcs
                .into_iter()
                .next()
                .ok_or("an invalid delegate".to_string())
        }))
    }
}
