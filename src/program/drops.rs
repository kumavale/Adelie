//! 使い終わった時に、後始末が必要な型
//!
//! `Drop`を実装している型と、それを中に持つ型は、値を使い終わった時に`drop`を呼び出す必要がある。
//! 型引数は、どの型になるか分からないので、実行時に`library/std.il`の`drops`で調べる

use crate::program::Program;
use crate::program::class::ClassKind;
use crate::program::traits::StdTrait;
use crate::program::types::{RRType, Type};
use crate::standard::is_std;

/// 調べる型の数の上限。型の大きさにも、`Type::is_too_large`の上限がある。
/// 大きくなり続ける型は、宣言でエラーにしているが、別の型に渡す型が、急に大きくなることもある
const MAX_TYPES: usize = 200;

/// 値を使い終わった時に、後始末が必要か
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum NeedsDrop {
    No,
    /// 型引数が、後始末の必要な型の場合だけ必要
    Maybe,
    /// .NETの`Dispose`だけが必要。使い終わった後で使っても、.NETの例外になるだけなので、クロージャでも使える
    Dispose,
    Yes,
}

impl Program<'_> {
    /// `ty`型の値の後始末が必要か
    pub fn needs_drop(&self, ty: &Type) -> NeedsDrop {
        self.needs_drop_within(ty, &mut vec![])
    }

    /// `visited`は、既に調べた型
    fn needs_drop_within(&self, ty: &Type, visited: &mut Vec<Type>) -> NeedsDrop {
        let max = |types: &[RRType], visited: &mut Vec<Type>| {
            types
                .iter()
                .map(|ty| self.needs_drop_within(&ty.get_type(), visited))
                .max()
                .unwrap_or(NeedsDrop::No)
        };
        match ty {
            Type::Param(_) if self.is_copy(ty) => NeedsDrop::No,
            Type::Param(_) => NeedsDrop::Maybe,
            Type::Vec(ty) | Type::Box(ty) | Type::Array(ty, _) => {
                max(std::slice::from_ref(ty), visited)
            }
            Type::Owned(_) => NeedsDrop::Dispose,
            // 中の値は、実行する時に決まる
            Type::Dyn(_) => NeedsDrop::Yes,
            Type::Tuple(types) => max(types, visited),
            Type::Class(ClassKind::Struct, None, ..) => {
                if visited.contains(ty) {
                    return NeedsDrop::No;
                }
                if visited.len() == MAX_TYPES || ty.is_too_large() || self.has_drop(ty) {
                    return NeedsDrop::Yes;
                }
                visited.push(ty.clone());
                let fields = self.struct_fields(ty).unwrap_or_default();
                let types = fields
                    .iter()
                    .map(|field| field.borrow().ty.clone())
                    .collect::<Vec<_>>();
                max(&types, visited)
            }
            _ => NeedsDrop::No,
        }
    }

    /// `ty`に含まれる、後始末が必要な型になる可能性がある型引数
    pub fn find_droppable_param(&self, ty: &Type) -> Option<Type> {
        match ty {
            _ if self.needs_drop(ty) == NeedsDrop::No => None,
            Type::Param(_) => Some(ty.clone()),
            _ => ty
                .contents()
                .iter()
                .find_map(|ty| self.find_droppable_param(&ty.get_type())),
        }
    }

    /// `Drop`を実装している型か
    pub fn implements_drop(&self, ty: &Type) -> bool {
        let Type::Class(ClassKind::Struct, None, path, name, ..) = ty else {
            return false;
        };
        let definition = (path.clone(), name.clone());
        if let Some(found) = self.drop_types.borrow().get(&definition) {
            return *found;
        }
        let of_trait = StdTrait::Drop.ty();
        // どの型引数の場合でも、同じように実装していることは、`check_drop`で調べている
        let found = self.trait_impls.iter().any(|im| {
            im.of_trait.is_type(&of_trait) && im.self_ty.get_type().is_same_definition(ty)
        });
        self.drop_types.borrow_mut().insert(definition, found);
        found
    }

    /// 中に後始末の必要な値がなくても、`drop`を呼び出す必要がある型か。
    /// 標準ライブラリのジェネリックな型の`drop`は、中の値の後始末を正しく行うためだけにある
    pub fn has_drop(&self, ty: &Type) -> bool {
        self.implements_drop(ty)
            && !matches!(ty, Type::Class(_, _, path, _, _, args) if is_std(path) && !args.is_empty())
    }
}
