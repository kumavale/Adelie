//! 構造体と`enum`が、自分自身を含むかを調べる

use crate::program::Program;
use crate::program::class::ClassKind;
use crate::program::types::Type;

/// 型の宣言の、`index`番目の型引数
struct Param {
    ty: Type,
    index: usize,
}

impl Param {
    fn is_same(&self, other: &Param) -> bool {
        self.index == other.index && self.ty.is_same_definition(&other.ty)
    }
}

/// 型の宣言の中で、型引数を、別の型の型引数に渡している部分
struct Passed {
    /// 渡した型引数の番号
    from: usize,
    to: Param,
    /// `Vec<T>`のように、別の型の中に入れて渡しているか
    is_wrapped: bool,
}

/// `ty`に含まれる、型引数の番号
fn params_in(ty: &Type) -> Vec<usize> {
    match ty {
        Type::Param(param) => vec![param.index],
        ty => ty
            .contents()
            .iter()
            .flat_map(|ty| ty.with_type(params_in))
            .collect(),
    }
}

/// `ty`の中で、プログラムの型に渡している型引数を、`found`に加える
fn find_passed(ty: &Type, found: &mut Vec<Passed>) {
    if let Type::Class(_, None, .., args) = ty {
        for (index, arg) in args.iter().enumerate() {
            let is_wrapped = !arg.with_type(|arg| matches!(arg, Type::Param(_)));
            found.extend(arg.with_type(params_in).into_iter().map(|from| Passed {
                from,
                to: Param {
                    ty: ty.clone(),
                    index,
                },
                is_wrapped,
            }));
        }
    }
    ty.contents()
        .iter()
        .for_each(|ty| ty.with_type(|ty| find_passed(ty, found)));
}

impl Program<'_> {
    /// `ty`型の値の中に、同じ構造体の値が直接入るか。型引数は区別しない
    pub fn embeds_itself(&self, ty: &Type) -> bool {
        self.field_types(ty)
            .iter()
            .any(|field| self.embeds(field, ty, &mut vec![]))
    }

    /// プログラムで定義した構造体のフィールドの型。型引数は、宣言のまま
    fn field_types(&self, ty: &Type) -> Vec<Type> {
        let Some(cl) = self
            .find_class(ty)
            .filter(|_| matches!(ty, Type::Class(_, None, ..)))
        else {
            return vec![];
        };
        cl.borrow()
            .fields()
            .iter()
            .map(|field| field.borrow().ty.get_type())
            .collect()
    }

    /// `ty`型の値の中に、`target`の構造体の値が直接入るか。`visited`は、既にフィールドを調べた型
    fn embeds(&self, ty: &Type, target: &Type, visited: &mut Vec<Type>) -> bool {
        if ty.is_same_definition(target) {
            return true;
        }
        if !visited.iter().any(|other| other.is_same_definition(ty)) {
            visited.push(ty.clone());
            if self
                .field_types(ty)
                .iter()
                .any(|field| self.embeds(field, target, visited))
            {
                return true;
            }
        }
        // `Pair<T, U>`のように、型引数の値が中に入ることもある
        let is_tuple = matches!(ty, Type::Tuple(_));
        ty.type_args().iter().enumerate().any(|(i, arg)| {
            (is_tuple || self.embeds_param(ty, i, &mut vec![]))
                && self.embeds(&arg.get_type(), target, visited)
        })
    }

    /// `ty`の構造体の値の中に、`index`番目の型引数の値が直接入るか
    fn embeds_param(&self, ty: &Type, index: usize, visited: &mut Vec<(Type, usize)>) -> bool {
        if visited
            .iter()
            .any(|(other, i)| other.is_same_definition(ty) && *i == index)
        {
            return false;
        }
        visited.push((ty.clone(), index));
        self.field_types(ty)
            .iter()
            .any(|field| self.contains_param(field, index, visited))
    }

    /// `ty`型の値の中に、`index`番目の型引数の値が直接入るか
    fn contains_param(&self, ty: &Type, index: usize, visited: &mut Vec<(Type, usize)>) -> bool {
        match ty {
            Type::Param(param) => param.index == index,
            Type::Tuple(types) => types
                .iter()
                .any(|ty| self.contains_param(&ty.get_type(), index, visited)),
            Type::Class(ClassKind::Struct, None, .., args) => {
                args.iter().enumerate().any(|(i, arg)| {
                    self.contains_param(&arg.get_type(), index, visited)
                        && self.embeds_param(ty, i, visited)
                })
            }
            _ => false,
        }
    }

    /// `ty`型の中に、`struct A<T> { next: Option<Box<A<(T, T)>>> }`のように、型引数が大きくなり続ける、同じ型があるか。
    /// .NETは、このような型を読み込めない。
    /// `T`から、型引数を渡している先をたどって、別の型の中に入れた`T`が、同じ`T`に渡される場合に、大きくなり続ける
    pub fn expands_itself(&self, ty: &Type) -> bool {
        (0..ty.type_args().len()).any(|index| {
            let start = Param {
                ty: ty.clone(),
                index,
            };
            // 渡された型引数と、途中で別の型の中に入れたか
            let mut visited: Vec<(Param, bool)> = vec![];
            let mut rest = vec![(ty.clone(), index, false)];
            while let Some((ty, index, is_wrapped)) = rest.pop() {
                let mut found = vec![];
                self.field_types(&ty)
                    .iter()
                    .for_each(|field| find_passed(field, &mut found));
                for passed in found.into_iter().filter(|passed| passed.from == index) {
                    let is_wrapped = is_wrapped || passed.is_wrapped;
                    if is_wrapped && passed.to.is_same(&start) {
                        return true;
                    }
                    let is_visited = visited
                        .iter()
                        .any(|(param, other)| *other == is_wrapped && param.is_same(&passed.to));
                    if !is_visited {
                        rest.push((passed.to.ty.clone(), passed.to.index, is_wrapped));
                        visited.push((passed.to, is_wrapped));
                    }
                }
            }
            false
        })
    }
}
