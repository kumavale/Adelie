//! .NETの型の、関数とフィールド

use crate::dotnet::metadata::{Method, read_compressed};
use crate::program::callee::{Callee, Signature, Variadic};
use crate::program::class::ClassKind;
use crate::program::library::{Instance, Library, Result, VEC_MUT_METHODS};
use crate::program::types::{RRType, RefKind, Type, TypeArgs};
use std::rc::Rc;

/// インスタンスのフィールド
#[derive(Clone, Debug)]
pub struct Field {
    pub name: String,
    pub ty: RRType,
    /// 型引数を実際の型に置き換える前の型
    pub declared: RRType,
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
            ty: self.declared.substitute(type_args),
            ..self
        }
    }
}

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

impl Library {
    /// `ty`型の、`name`という名前の関数。継承元の型にあるものも含み、継承先のものから順に並べる。
    /// 関数があっても、使えるものがない場合は、その理由を返す
    pub fn find_functions(&self, ty: &Type, name: &str) -> Result<Vec<Callee>> {
        let mut found: Vec<Callee> = vec![];
        let mut unsupported = None;
        let Some(instance) = self.instance(ty) else {
            return Ok(found);
        };
        if name == ".ctor" && self.assemblies.def(instance.id).is_abstract() {
            return Err(format!(
                "cannot create an instance of `{}`, because it is abstract or static",
                ty.clone().into_owned()
            ));
        }
        let hierarchy = if name == ".ctor" {
            vec![instance]
        } else {
            self.hierarchy(instance)
        };
        for instance in hierarchy {
            let (meta, def) = (
                self.assemblies.meta(instance.id),
                self.assemblies.def(instance.id),
            );
            let derived_count = found.len();
            for method in def
                .methods
                .clone()
                .map(|row| meta.method(row))
                .filter(|method| method.is_public() && method.name == name)
            {
                match self.make_callee(&instance, &method) {
                    // 継承元の型の同じ関数は、上書きされている
                    Ok(func)
                        if found[..derived_count]
                            .iter()
                            .any(|other| other.has_same_signature(&func)) => {}
                    Ok(func) => found.push(func),
                    Err(reason) => _ = unsupported.get_or_insert(reason),
                }
            }
        }
        match unsupported {
            Some(reason) if found.is_empty() => Err(format!(
                "`{name}` of `{}` is not supported yet, because it uses {reason}",
                ty.clone().into_owned()
            )),
            _ => Ok(found),
        }
    }

    fn make_callee(&self, instance: &Instance, method: &Method) -> Result<Callee> {
        let quote = |reason: String| {
            if reason.starts_with("a ") || reason.starts_with("an ") {
                reason
            } else {
                format!("`{reason}`")
            }
        };
        let id = instance.id;
        let owner = self.instance_type(instance).map_err(quote)?;
        let (convention, mut signature) = method
            .signature
            .split_first()
            .ok_or("an invalid signature")?;
        if convention & 0x0F == 0x05 {
            return Err("variable arguments".to_string());
        }
        let is_generic = convention & 0x10 != 0;
        if is_generic {
            (_, signature) = read_compressed(signature).ok_or("an invalid signature")?;
        }
        let (count, rest) = read_compressed(signature).ok_or("an invalid signature")?;
        signature = rest;
        let rettype = self.decode(id, &mut signature).map_err(quote)?;
        let meta = self.assemblies.meta(id);
        let params = (0..count)
            .map(|index| {
                let ty = match self.decode(id, &mut signature).map_err(quote)? {
                    Type::Ptr(_, ty) if meta.is_input(method, index as usize) => {
                        Type::Ptr(RefKind::Shared, ty)
                    }
                    ty => ty,
                };
                Ok(RRType::new(ty))
            })
            .collect::<Result<Vec<_>>>()?;
        let is_variadic = params
            .last()
            .is_some_and(|ty| matches!(ty.get_type(), Type::ForeignArray(_)))
            && self.assemblies.is_variadic(id, method, params.len() - 1);
        // 要素は変換できないので、並べて渡す場合だけ使える
        let is_actions = |ty: &Type| matches!(ty, Type::ForeignArray(ty) if matches!(ty.get_type(), Type::Action(_)));
        let packed = params
            .iter()
            .take(params.len() - is_variadic as usize)
            .map(RRType::get_type)
            .chain([rettype.clone()]);
        if packed.into_iter().any(|ty| is_actions(&ty)) {
            return Err("an array of `System.Action`".to_string());
        }
        let is_ctor = method.name == ".ctor";
        let generics = meta
            .method_params(method)
            .map(|param| self.generic_param(id, &param))
            .collect::<Vec<_>>();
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
            takes_location: false,
            declared: (is_generic || !instance.args.is_empty()).then(|| {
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
            borrows_self: false,
            is_extension: false,
            is_external: false,
            lang: None,
        };
        Ok(callee.instantiate(type_args))
    }

    /// `ty`型の、公開されているフィールド。継承元の型にあるものも含む
    pub fn find_field(&self, ty: &Type, name: &str) -> Option<(Type, Field)> {
        self.hierarchy(self.instance(ty)?)
            .into_iter()
            .find_map(|instance| {
                let field = self
                    .instance_fields(&instance)
                    .into_iter()
                    .find(|field| field.name == name)?;
                Some((self.instance_type(&instance).ok()?, field))
            })
    }

    /// 構造体のフィールド。構造体ではない場合は`None`
    pub fn struct_fields(&self, ty: &Type) -> Option<Vec<Field>> {
        matches!(ty, Type::Class(ClassKind::Struct, ..)).then(|| {
            self.instance(ty)
                .map(|instance| self.instance_fields(&instance))
        })?
    }

    fn instance_fields(&self, instance: &Instance) -> Vec<Field> {
        let meta = self.assemblies.meta(instance.id);
        self.assemblies
            .def(instance.id)
            .fields
            .map(|row| meta.field(row))
            .filter(|field| field.is_public() && !field.is_static())
            .filter_map(|field| {
                let declared = RRType::new(self.decode_field(instance.id, field.signature).ok()?);
                let ty = declared.substitute(TypeArgs {
                    of_type: &instance.args,
                    of_method: &[],
                });
                Some(Field {
                    name: field.name.to_string(),
                    ty,
                    declared,
                })
            })
            .collect()
    }

    /// `ty`型の、`name`という名前の静的なフィールド
    pub fn find_static_field(&self, ty: &Type, name: &str) -> Result<Option<StaticField>> {
        let Some(instance) = self.instance(ty) else {
            return Ok(None);
        };
        for instance in self.hierarchy(instance) {
            let id = instance.id;
            let meta = self.assemblies.meta(id);
            let is_target = |row: &u32| {
                let field = meta.field(*row);
                field.name == name && field.is_public() && field.is_static()
            };
            let Some(row) = self.assemblies.def(id).fields.clone().find(is_target) else {
                continue;
            };
            let field = meta.field(row);
            let unsupported = |ty: String| {
                format!(
                    "`{name}` of `{}` is not supported yet, because its type is `{ty}`",
                    self.describe(id)
                )
            };
            let ty = self
                .decode_field(id, field.signature)
                .map_err(unsupported)?;
            let constant = if field.is_literal() {
                let constant = meta.field_constants().find(|(field, ..)| *field == row);
                Some(
                    constant
                        .and_then(|(_, kind, value)| Constant::parse(kind, value))
                        .ok_or_else(|| unsupported(ty.to_string()))?,
                )
            } else {
                None
            };
            let declared = RRType::new(ty);
            let field = StaticField {
                owner: self.type_of(id)?,
                name: name.to_string(),
                ty: declared.clone(),
                declared,
                constant,
            };
            return Ok(Some(field.instantiate(&instance.args)));
        }
        Ok(None)
    }
}
