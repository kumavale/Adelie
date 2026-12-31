//! .NETの型の、関数とフィールド

use crate::dotnet::metadata::{self, Method, read_compressed};
use crate::error::{Code, Failure};
use crate::program::argument::{DefaultValue, ParamDecl};
use crate::program::callee::{Callee, Signature, Variadic};
use crate::program::class::ClassKind;
use crate::program::library::{Instance, Library, Result, VEC_MUT_METHODS};
use crate::program::traits::send::{calls_on_thread, into_sent};
use crate::program::types::{Float, Numeric, RRType, RefKind, Type, TypeArgs};
use crate::syntax::ast::CONSTRUCTOR;
use std::collections::BTreeSet;
use std::rc::Rc;

/// インスタンスのフィールド
#[derive(Clone, Debug)]
pub struct Field {
    pub name: String,
    pub ty: RRType,
    /// 型引数を実際の型に置き換える前の型
    pub declared: RRType,
    pub is_readonly: bool,
}

/// インスタンスがなくても使えるフィールド
#[derive(Clone, Debug, PartialEq)]
pub struct StaticField {
    pub owner: Type,
    pub name: String,
    pub ty: RRType,
    /// 型引数を実際の型に置き換える前の型
    pub declared: RRType,
    /// `const`の値。実行時には、フィールドを読むことができない
    pub constant: Option<Constant>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Constant {
    I32(i32),
    I64(i64),
    F32(f32),
    F64(f64),
    String(String),
}

impl StaticField {
    /// フィールドがある型の型引数を、`args`に置き換える
    pub fn instantiate(self, args: &[RRType]) -> Self {
        let type_args = TypeArgs {
            of_type: args,
            of_method: &[],
        };
        StaticField {
            owner: self.owner.substitute(type_args),
            ty: self.ty.substitute(type_args),
            ..self
        }
    }
}

/// メタデータの`Constant::parse`の`kind`のうち、`null`を表すもの
const NULL: u8 = 0x12;

impl Constant {
    /// `kind`は、メタデータでの値の型
    pub(super) fn parse(kind: u8, value: &[u8]) -> Option<Self> {
        let bytes = |size: usize| {
            value.get(..size).map(|value| {
                value
                    .iter()
                    .rev()
                    .fold(0, |acc, byte| acc << 8 | *byte as u64)
            })
        };
        Some(match kind {
            0x02 | 0x05 => Constant::I32(bytes(1)? as i32),
            0x04 => Constant::I32(bytes(1)? as i8 as i32),
            0x03 | 0x07 => Constant::I32(bytes(2)? as i32),
            0x06 => Constant::I32(bytes(2)? as i16 as i32),
            0x08 | 0x09 => Constant::I32(bytes(4)? as i32),
            0x0A | 0x0B => Constant::I64(bytes(8)? as i64),
            0x0C => Constant::F32(f32::from_bits(bytes(4)? as u32)),
            0x0D => Constant::F64(f64::from_bits(bytes(8)?)),
            0x0E => Constant::String(String::from_utf16_lossy(
                &value
                    .as_chunks()
                    .0
                    .iter()
                    .map(|unit| u16::from_le_bytes(*unit))
                    .collect::<Vec<_>>(),
            )),
            _ => return None,
        })
    }
}

/// 型を使えない理由を、文にする。型の名前だけが書かれている場合は、``で囲む
fn uses(reason: String) -> String {
    let is_name = !["a ", "an ", "the "]
        .iter()
        .any(|article| reason.starts_with(article));
    if is_name {
        format!("it uses `{reason}`")
    } else {
        format!("it uses {reason}")
    }
}

impl Library {
    /// `ty`型の、`name`という名前の関数。継承元の型にあるものも含み、継承先のものから順に並べる。
    /// 関数があっても、使えるものがない場合は、その理由を返す
    pub fn find_functions(&self, ty: &Type, name: &str) -> Result<Vec<Callee>, Failure> {
        let mut found: Vec<Callee> = vec![];
        let mut unsupported = None;
        let Some(instance) = self.instance(ty) else {
            return Ok(found);
        };
        if name == CONSTRUCTOR && self.assemblies.def(instance.id).is_abstract() {
            return Err(Failure::new(
                Code::NoConstructor,
                format!(
                    "cannot create an instance of `{}`, because it is abstract or static",
                    ty.clone().into_owned()
                ),
            ));
        }
        let is_interface = self.assemblies.def(instance.id).is_interface();
        let hierarchy = if name == CONSTRUCTOR {
            vec![instance]
        } else {
            self.hierarchy(instance)
        };
        let mut owner = Err(String::new());
        for instance in hierarchy {
            let (meta, def) = (
                self.assemblies.meta(instance.id),
                self.assemblies.def(instance.id),
            );
            // 型引数がこの言語では表せない型の関数は、継承先の型の関数として指定する。
            // .NETは、クラスの場合だけ、継承元の型からも関数を探す
            let own_type = self.instance_type(&instance);
            if own_type.is_ok() || def.is_interface() {
                owner = own_type;
            }
            let derived_count = found.len();
            for method in def
                .methods
                .clone()
                .map(|row| meta.method(row))
                .filter(|method| method.is_public() && method.name == name)
            {
                match self.make_callee(&instance, &owner, &method) {
                    // 継承元の型の同じ関数は、上書きされている
                    Ok(func)
                        if found[..derived_count].iter().any(|other| {
                            other.has_same_signature(&func)
                                && (!is_interface || self.inherits(other, &func))
                        }) => {}
                    Ok(func) => found.push(func),
                    Err(reason) => _ = unsupported.get_or_insert(reason),
                }
            }
        }
        // 構造体は、引数のないコンストラクタがなくても、全てのフィールドが`0`などの値を作れる
        if name == CONSTRUCTOR
            && ty.is_valuetype()
            && (!found.is_empty() || unsupported.is_none())
            && !found.iter().any(|func| func.params.is_empty())
            && let Ok(owner) = owner
        {
            found.push(Callee {
                owner: Some(owner.clone()),
                ..Callee::constructor(owner)
            });
        }
        match unsupported {
            Some(reason) if found.is_empty() => {
                let ty = ty.clone().into_owned();
                let message = if name == CONSTRUCTOR {
                    format!("the constructor of `{ty}` is not supported yet, because {reason}")
                } else {
                    format!("`{name}` of `{ty}` is not supported yet, because {reason}")
                };
                Err(Failure::new(Code::UnsupportedMember, message))
            }
            _ => Ok(found),
        }
    }

    /// `ty`型の値の、公開されているプロパティ、イベント、フィールドの名前。使えないものも含む
    pub fn member_names(&self, ty: &Type) -> BTreeSet<String> {
        let mut names = BTreeSet::new();
        if let Some(instance) = self.instance(ty) {
            names.extend(
                self.assemblies
                    .nested_names(instance.id)
                    .map(str::to_string),
            );
        }
        let hierarchy = self.instance(ty).map(|instance| self.hierarchy(instance));
        for instance in hierarchy.unwrap_or_default() {
            let meta = self.assemblies.meta(instance.id);
            let methods = self.assemblies.def(instance.id).methods.clone();
            let methods = methods
                .map(|row| meta.method(row))
                .filter(|method| method.is_public());
            for method in methods {
                let prefixes = ["set_", "add_", "get_"].iter();
                let mut property = prefixes.filter_map(|prefix| method.name.strip_prefix(prefix));
                names.extend(property.next().map(str::to_string));
                names.insert(method.name.to_string());
            }
            for is_static in [false, true] {
                let fields = self.public_fields(&instance, is_static);
                names.extend(fields.map(|field| field.name.to_string()));
            }
        }
        names
    }

    /// `ty`型が、引数のないコンストラクタを宣言しているか
    pub fn declares_empty_constructor(&self, ty: &Type) -> bool {
        let Some(id) = self.instance(ty).map(|instance| instance.id) else {
            return false;
        };
        let meta = self.assemblies.meta(id);
        (self.assemblies.def(id).methods.clone())
            .map(|row| meta.method(row))
            .filter(|method| method.is_public() && method.name == CONSTRUCTOR)
            .any(|method| matches!(method.signature, [_, 0, ..]))
    }

    /// `func`がある型が、`base`がある型を継承しているか
    fn inherits(&self, func: &Callee, base: &Callee) -> bool {
        match (&func.owner, &base.owner) {
            (Some(owner), Some(base)) => self.distance(owner, base).is_some(),
            _ => false,
        }
    }

    /// `owner`は、ILで関数を指定する時に使う型
    fn make_callee(
        &self,
        instance: &Instance,
        owner: &Result<Type>,
        method: &Method,
    ) -> Result<Callee> {
        let id = instance.id;
        let owner = owner.clone().map_err(uses)?;
        // 実装する型が分からないと、呼び出せない
        if method.is_static() && method.is_abstract() {
            return Err("it is a static abstract method".to_string());
        }
        let broken = || uses("an invalid signature".to_string());
        let (convention, mut signature) = method.signature.split_first().ok_or_else(broken)?;
        if convention & 0x0F == 0x05 {
            return Err("it uses variable arguments".to_string());
        }
        let meta = self.assemblies.meta(id);
        let method_params = meta.method_params(method).collect::<Vec<_>>();
        let arity = method_params.len();
        let is_generic = convention & 0x10 != 0;
        if is_generic {
            (_, signature) = read_compressed(signature)
                .filter(|(count, _)| *count as usize == arity)
                .ok_or_else(broken)?;
        }
        let (count, rest) = read_compressed(signature).ok_or_else(broken)?;
        signature = rest;
        let init = self.decode_init(id, method, &mut signature);
        let rettype = self.decode(id, arity, &mut signature).map_err(uses)?;
        let params = (0..count)
            .map(|index| {
                let ty = match self.decode(id, arity, &mut signature).map_err(uses)? {
                    Type::Ptr(_, ty) if meta.is_input(method, index as usize) => {
                        Type::Ptr(RefKind::Shared, ty)
                    }
                    ty => ty,
                };
                Ok(RRType::new(ty))
            })
            .collect::<Result<Vec<_>>>()?;
        // `Interlocked::Exchange`などの、型引数の型の仮引数は変えない
        let params = if calls_on_thread(&owner) {
            let types = params.iter().map(|ty| into_sent(ty.get_type()));
            types.map(RRType::new).collect()
        } else {
            params
        };
        let is_variadic = params
            .last()
            .is_some_and(|ty| matches!(ty.get_type(), Type::ForeignArray(_)))
            && self.assemblies.is_variadic(id, method, params.len() - 1);
        // 要素は変換できないので、並べて渡す場合だけ使える
        let is_actions = |ty: &Type| matches!(ty, Type::ForeignArray(ty) if matches!(ty.get_type(), Type::Action(..)));
        let packed = params
            .iter()
            .take(params.len() - is_variadic as usize)
            .map(RRType::get_type)
            .chain([rettype.clone()]);
        if packed.into_iter().any(|ty| is_actions(&ty)) {
            return Err("it uses an array of `System.Action`".to_string());
        }
        let decls = params.iter().enumerate().map(|(index, ty)| ParamDecl {
            name: meta.param_name(method, index).map(str::to_string),
            default: self.default_value(meta.param_default(method, index), &ty.get_type()),
        });
        let decls = decls.collect();
        let is_ctor = method.name == CONSTRUCTOR;
        let generics = method_params
            .iter()
            .map(|param| self.generic_param(id, arity, param))
            .collect::<Vec<_>>();
        let bases = generics.iter().flat_map(|param| &param.bases);
        if instance.args.is_none()
            && (params.iter().chain(bases).map(RRType::get_type))
                .chain([rettype.clone()])
                .any(|ty| ty.uses_type_param())
        {
            return Err(uses(self.describe_args(id)));
        }
        let type_args = generics
            .iter()
            .map(|_| RRType::new(Type::Unknown))
            .collect();
        let callee = Callee {
            // 値型の関数が値を変更するかどうかは、メタデータからは分からないので、名前と戻り値から判断する
            takes_mut_self: match &owner {
                Type::Vec(_) => VEC_MUT_METHODS.contains(&method.name),
                owner => {
                    owner.is_valuetype()
                        && !method.is_static()
                        && (method.name.starts_with("set_") || rettype == Type::Unit)
                }
            },
            rettype: RRType::new(if is_ctor {
                owner.clone().into_owned()
            } else {
                rettype.clone()
            }),
            owner: Some(owner),
            name: method.name.to_string(),
            params: params.clone(),
            decls,
            arrangement: None,
            takes_location: false,
            declared: (is_generic || instance.args.as_ref().is_some_and(|args| !args.is_empty()))
                .then(|| {
                    Rc::new(Signature {
                        params,
                        rettype: RRType::new(rettype),
                        generics,
                        bounds: vec![],
                    })
                }),
            self_value: None,
            type_args: vec![],
            witnesses: vec![],
            of_trait: None,
            variadic: if is_variadic {
                Variadic::Packed
            } else {
                Variadic::No
            },
            is_static: method.is_static() || is_ctor,
            is_ctor,
            extends: None,
            impl_params: 0,
            function: None,
            is_external: false,
            lang: None,
            init,
        };
        Ok(callee.instantiate(type_args))
    }

    /// `ty`型の仮引数の、メタデータにある既定値。使えない値の場合は、引数を省略できない
    fn default_value(&self, constant: Option<(u8, &[u8])>, ty: &Type) -> Option<DefaultValue> {
        match constant? {
            // 構造体の`default`も、`null`になっている
            (NULL, _) => (!matches!(ty, Type::Ptr(..))).then_some(DefaultValue::Zero),
            (kind, value) => Constant::parse(kind, value)
                .filter(|constant| self.is_constant_of(constant, ty))
                .map(DefaultValue::Library),
        }
    }

    /// `ty`型の、公開されているフィールドと、それがある型。継承元の型にあるものも含む。
    /// フィールドはあるが使えない場合は、その理由を返す
    pub fn find_field(&self, ty: &Type, name: &str) -> Result<Option<(Type, Field)>, Failure> {
        let hierarchy = self.instance(ty).map(|instance| self.hierarchy(instance));
        for instance in hierarchy.unwrap_or_default() {
            let field = (self.public_fields(&instance, false)).find(|field| field.name == name);
            if let Some(field) = field {
                let unsupported = |reason| self.unsupported_field(&instance, name, reason);
                let owner = self
                    .instance_type(&instance)
                    .map_err(uses)
                    .map_err(unsupported)?;
                let field = self
                    .instance_field(&instance, &field)
                    .map_err(uses)
                    .map_err(unsupported)?;
                return Ok(Some((owner, field)));
            }
        }
        Ok(None)
    }

    fn unsupported_field(&self, instance: &Instance, name: &str, reason: String) -> Failure {
        let message = format!(
            "`{name}` of `{}` is not supported yet, because {reason}",
            self.describe(instance.id)
        );
        Failure::new(Code::UnsupportedMember, message)
    }

    /// 構造体のフィールド。構造体ではない場合は`None`
    pub fn struct_fields(&self, ty: &Type) -> Option<Vec<Field>> {
        matches!(ty, Type::Class(ClassKind::Struct, ..)).then(|| {
            self.instance(ty)
                .map(|instance| self.instance_fields(&instance))
        })?
    }

    fn instance_fields(&self, instance: &Instance) -> Vec<Field> {
        self.public_fields(instance, false)
            .filter_map(|field| self.instance_field(instance, &field).ok())
            .collect()
    }

    /// 公開されていないものも含む、`ty`型の値の全てのフィールドの型。この言語で表せない型がある場合は`None`
    pub fn field_types(&self, ty: &Type) -> Option<Vec<RRType>> {
        let instance = self.instance(ty)?;
        let meta = self.assemblies.meta(instance.id);
        (self.assemblies.def(instance.id).fields.clone())
            .map(|row| meta.field(row))
            .filter(|field| !field.is_static())
            .map(|field| Some(self.instance_field(&instance, &field).ok()?.ty))
            .collect()
    }

    /// 宣言で指定している、`ty`型の値の大きさ
    pub fn declared_size(&self, ty: &Type) -> Option<usize> {
        let id = self.instance(ty)?.id;
        self.assemblies.meta(id).declared_size(id.row)
    }

    fn public_fields(
        &self,
        instance: &Instance,
        is_static: bool,
    ) -> impl Iterator<Item = metadata::Field<'_>> {
        let meta = self.assemblies.meta(instance.id);
        (self.assemblies.def(instance.id).fields)
            .map(|row| meta.field(row))
            .filter(move |field| field.is_public() && field.is_static() == is_static)
    }

    fn instance_field(&self, instance: &Instance, field: &metadata::Field) -> Result<Field> {
        let ty = self.decode_field(instance.id, field.signature)?;
        Ok(Field {
            name: field.name.to_string(),
            declared: RRType::new(ty.clone()),
            ty: instance
                .substitute(ty)
                .map(RRType::new)
                .ok_or_else(|| self.describe_args(instance.id))?,
            is_readonly: field.is_readonly(),
        })
    }

    /// `ty`型の、`name`という名前の静的なフィールド
    pub fn find_static_field(&self, ty: &Type, name: &str) -> Result<Option<StaticField>, Failure> {
        let Some(instance) = self.instance(ty) else {
            return Ok(None);
        };
        for instance in self.hierarchy(instance) {
            let field = (self.public_fields(&instance, true)).find(|field| field.name == name);
            let Some(field) = field else {
                continue;
            };
            let unsupported = |reason| self.unsupported_field(&instance, name, reason);
            let Field { ty, declared, .. } = self
                .instance_field(&instance, &field)
                .map_err(uses)
                .map_err(unsupported)?;
            let constant = if field.is_literal() {
                let mut constants = self.assemblies.meta(instance.id).field_constants();
                let constant = constants.find(|(row, ..)| *row == field.row);
                let constant = match constant {
                    Some((_, NULL, _)) => Err("its value is `null`"),
                    Some((_, kind, value)) => Constant::parse(kind, value)
                        .filter(|constant| self.is_constant_of(constant, &ty.get_type()))
                        .ok_or("its value is invalid"),
                    None => Err("it has no value"),
                };
                Some(constant.map_err(|reason| unsupported(reason.to_string()))?)
            } else {
                None
            };
            return Ok(Some(StaticField {
                owner: self
                    .instance_type(&instance)
                    .map_err(uses)
                    .map_err(unsupported)?,
                name: name.to_string(),
                ty,
                declared,
                constant,
            }));
        }
        Ok(None)
    }

    /// `constant`を、`ty`型の値として使えるか。壊れたdllでは、フィールドの型と違うことがある
    fn is_constant_of(&self, constant: &Constant, ty: &Type) -> bool {
        let is_repr = |ty: Numeric| match constant {
            Constant::I32(_) => !ty.is_long(),
            Constant::I64(_) => ty.is_long(),
            _ => false,
        };
        match ty {
            Type::Numeric(ty) => is_repr(*ty),
            Type::Enum(..) => self.enum_repr(ty).is_some_and(is_repr),
            Type::Bool | Type::Char => matches!(constant, Constant::I32(_)),
            Type::Float(Float::F32) => matches!(constant, Constant::F32(_)),
            Type::Float(_) => matches!(constant, Constant::F64(_)),
            Type::String => matches!(constant, Constant::String(_)),
            ty => {
                let is_native = matches!(ty.il_keyword(), Some("native int" | "native uint"));
                is_native && matches!(constant, Constant::I32(_))
            }
        }
    }
}
