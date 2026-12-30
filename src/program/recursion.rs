//! 自分自身を含む、構造体と`enum`
//!
//! `enum List { Node(i32, List), End }`のように、同じ型の値が中に直接入ると、値の大きさが決まらない。
//! そのようなフィールドには、`Box`と同じように、別の場所に入れた値への参照を入れる(`Object::is_indirect`)。
//! 型検査や所有権の検査では、他のフィールドと区別しない

use crate::program::Program;
use crate::program::class::{Class, ClassKind};
use crate::program::object::Object;
use crate::program::types::Type;
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

/// 構造体か`enum`の宣言を区別する、モジュールのパスと名前
type Definition = (Vec<String>, String);

fn definition(ty: &Type) -> Option<Definition> {
    match ty {
        Type::Class(ClassKind::Struct, None, path, name, ..) => Some((path.clone(), name.clone())),
        _ => None,
    }
}

/// 型と型引数の番号ごとの、`Program::always_contains_param`の結果
type AlwaysContained = HashMap<(Definition, usize), bool>;

/// 値を作れない理由
pub enum Endless {
    /// `name`フィールドの`ty`型の値を作れない
    Field { name: String, ty: Type },
    /// `enum`の全ての値に、作れない値のフィールドがある
    Variants,
}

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

/// `edges[i]`が、番号が`i`のものから進める先の番号の時に、互いに行き来できるものを、同じ番号の組にする。
/// 自分自身にしか行けないものは、別々の組になる
fn find_cycles(edges: &[Vec<usize>]) -> Vec<usize> {
    let mut reversed = vec![vec![]; edges.len()];
    for (from, targets) in edges.iter().enumerate() {
        targets.iter().for_each(|to| reversed[*to].push(from));
    }
    // 進める先を全て調べ終わった順番
    let mut finished = vec![];
    let mut visited = vec![false; edges.len()];
    for start in 0..edges.len() {
        let mut rest = vec![(start, false)];
        while let Some((i, is_finished)) = rest.pop() {
            if is_finished {
                finished.push(i);
            } else if !std::mem::replace(&mut visited[i], true) {
                rest.push((i, true));
                rest.extend(edges[i].iter().map(|to| (*to, false)));
            }
        }
    }
    let mut groups = vec![usize::MAX; edges.len()];
    for start in finished.into_iter().rev() {
        let mut rest = vec![start];
        while let Some(i) = rest.pop() {
            if groups[i] == usize::MAX {
                groups[i] = start;
                rest.extend(&reversed[i]);
            }
        }
    }
    groups
}

/// 構造体のフィールドか、`enum`の全ての値のフィールドに、`is_found`の型があるか
fn is_in_all_variants(cl: &Class, is_found: &mut dyn FnMut(&Type) -> bool) -> bool {
    let mut find = |fields: &[Rc<RefCell<Object>>]| {
        (fields.iter()).any(|field| is_found(&field.borrow().ty.get_type()))
    };
    match &cl.variants {
        Some(variants) => {
            !variants.is_empty() && variants.iter().all(|variant| find(&variant.fields))
        }
        None => find(&cl.field.objs),
    }
}

impl Program<'_> {
    /// `types`の中の型のフィールドのうち、同じ型の値が中に直接入るものを、別の場所に入れるようにする。
    /// そのようなフィールドのある型を返す
    pub fn separate_recursive_fields(&self, types: &[Type]) -> Vec<Type> {
        let indexes = (types.iter().enumerate())
            .filter_map(|(i, ty)| Some((definition(ty)?, i)))
            .collect::<HashMap<_, _>>();
        // 型ごとの、それぞれのフィールドの中に入る型の番号
        let embedded = types.iter().map(|ty| {
            let fields = self.field_types(ty).into_iter().map(|field| {
                let mut found = vec![];
                self.find_embedded(&field, &mut found);
                let found = found.iter().filter_map(|def| indexes.get(def).copied());
                found.collect::<Vec<_>>()
            });
            fields.collect::<Vec<_>>()
        });
        let embedded = embedded.collect::<Vec<_>>();
        let groups = find_cycles(
            &embedded
                .iter()
                .map(|fields| fields.concat())
                .collect::<Vec<_>>(),
        );
        let mut recursive = vec![];
        for (i, ty) in types.iter().enumerate() {
            let Some(cl) = self.find_class(ty) else {
                continue;
            };
            let mut is_recursive = false;
            for (field, embedded) in cl.borrow().fields().iter().zip(&embedded[i]) {
                if embedded.iter().any(|j| groups[*j] == groups[i]) {
                    field.borrow_mut().is_indirect = true;
                    is_recursive = true;
                }
            }
            if is_recursive {
                recursive.push(ty.clone());
            }
        }
        recursive
    }

    /// `ty`型の値の中に直接入る、構造体と`enum`の値の型。それぞれのフィールドの中は調べない
    fn find_embedded(&self, ty: &Type, found: &mut Vec<Definition>) {
        found.extend(definition(ty));
        for arg in self.embedded_args(ty) {
            self.find_embedded(&arg, found);
        }
    }

    /// `Pair<T, U>`やタプルのように、`ty`型の値の中に値が直接入る型引数。`&T`は、ILでは値のコピーになる
    fn embedded_args(&self, ty: &Type) -> Vec<Type> {
        if let Type::Ptr(_, target) = ty {
            return vec![target.get_type()];
        }
        let embeds = |index: usize| match ty {
            Type::Tuple(_) | Type::Class(ClassKind::Struct, Some(_), ..) => true,
            Type::Class(ClassKind::Struct, None, ..) => self.embeds_param(ty, index, &mut vec![]),
            _ => false,
        };
        let args = ty.type_args().into_iter().enumerate();
        let args = args.filter(|(index, _)| embeds(*index));
        args.map(|(_, arg)| arg.get_type()).collect()
    }

    /// 同じ型の値が必ず中に入るので、値を作れない型と、その理由。`types`は、`separate_recursive_fields`が返した型
    pub fn find_endless(&self, types: &[Type]) -> Vec<(Type, Endless)> {
        let mut endless = types.iter().filter_map(definition).collect::<HashSet<_>>();
        // 作れることが分かった型を、増えなくなるまで取り除く
        loop {
            let creatable = types.iter().filter(|ty| {
                definition(ty).is_some_and(|def| endless.contains(&def))
                    && self.explain_endless(ty, &endless).is_none()
            });
            let creatable = creatable.filter_map(definition).collect::<Vec<_>>();
            if creatable.is_empty() {
                break;
            }
            creatable.iter().for_each(|def| {
                endless.remove(def);
            });
        }
        let explain = |ty: &Type| {
            let is_endless = definition(ty).is_some_and(|def| endless.contains(&def));
            let reason = is_endless.then(|| self.explain_endless(ty, &endless));
            Some((ty.clone(), reason.flatten()?))
        };
        types.iter().filter_map(explain).collect()
    }

    /// `endless`の値を作れない場合に、`ty`型の値も作れなければ、その理由を返す
    fn explain_endless(&self, ty: &Type, endless: &HashSet<Definition>) -> Option<Endless> {
        let cl = self.find_class(ty)?;
        let cl = cl.borrow();
        let find = |ty: &Type| {
            self.always_contains(
                ty,
                &|ty| definition(ty).is_some_and(|def| endless.contains(&def)),
                &mut HashMap::new(),
            )
        };
        if cl.variants.is_some() {
            return is_in_all_variants(&cl, &mut |ty| find(ty)).then_some(Endless::Variants);
        }
        let mut fields = cl.field.objs.iter();
        fields.find_map(|field| {
            let ty = field.borrow().ty.get_type();
            let name = field.borrow().name.clone();
            find(&ty).then_some(Endless::Field { name, ty })
        })
    }

    /// `ty`型のどの値の中にも、`is_target`の型の値が入るか。`found`には、調べた結果を入れておく
    fn always_contains(
        &self,
        ty: &Type,
        is_target: &dyn Fn(&Type) -> bool,
        found: &mut AlwaysContained,
    ) -> bool {
        if is_target(ty) {
            return true;
        }
        let args = ty.type_args();
        let mut args = args.iter().enumerate();
        match ty {
            Type::Ptr(_, target) => self.always_contains(&target.get_type(), is_target, found),
            Type::Tuple(_) => {
                args.any(|(_, arg)| self.always_contains(&arg.get_type(), is_target, found))
            }
            Type::Class(ClassKind::Struct, None, ..) => args.any(|(index, arg)| {
                self.always_contains(&arg.get_type(), is_target, found)
                    && self.always_contains_param(ty, index, found)
            }),
            _ => false,
        }
    }

    /// `ty`型のどの値の中にも、`index`番目の型引数の値が入るか
    fn always_contains_param(&self, ty: &Type, index: usize, found: &mut AlwaysContained) -> bool {
        let Some(key) = definition(ty).map(|def| (def, index)) else {
            return false;
        };
        if let Some(result) = found.get(&key) {
            return *result;
        }
        // 調べている途中で、もう一度必要になった場合は、入らないものとして調べる
        found.insert(key.clone(), false);
        let is_param = |ty: &Type| matches!(ty, Type::Param(param) if param.index == index);
        let result = self.find_class(ty).is_some_and(|cl| {
            let mut is_found = |ty: &Type| self.always_contains(ty, &is_param, found);
            is_in_all_variants(&cl.borrow(), &mut is_found)
        });
        found.insert(key, result);
        result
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
            Type::Ptr(_, target) => self.contains_param(&target.get_type(), index, visited),
            Type::Tuple(types) => types
                .iter()
                .any(|ty| self.contains_param(&ty.get_type(), index, visited)),
            Type::Class(ClassKind::Struct, dll, .., args) => {
                args.iter().enumerate().any(|(i, arg)| {
                    self.contains_param(&arg.get_type(), index, visited)
                        // .NETの構造体のフィールドは、読み込まないと分からない
                        && (dll.is_some() || self.embeds_param(ty, i, visited))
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
