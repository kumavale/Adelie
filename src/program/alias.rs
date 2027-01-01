//! 型の別名。`type Name<T> = Type;`

use crate::error::{Code, Failure, Location, report_error};
use crate::program::Program;
use crate::program::namespace::Visibility;
use crate::program::resolve::named_type::NamedType;
use crate::program::resolve::{Def, NameKind, wrong_arity};
use crate::program::types::{RRType, Type, TypeArgs, TypeParam};
use crate::syntax::ast::Path as ItemPath;
use crate::syntax::token::Token;
use std::cell::Cell;
use std::rc::Rc;

/// 別名の別名を、何回までたどるか。制限しないと、再帰でスタックがあふれる
pub const MAX_ALIAS_DEPTH: usize = 100;

pub const TOO_DEEP_MESSAGE: &str = "the type aliases are nested too deeply";

#[derive(Clone, Copy, Debug, PartialEq)]
enum State {
    Unresolved,
    /// 型に含まれる名前を調べている
    Resolving,
    /// 自分自身に依存しているので、エラーを報告した
    Cyclic,
    Resolved,
}

#[derive(Clone, Debug)]
pub struct TypeAlias<'a> {
    pub name: String,
    pub vis: Visibility,
    pub generics: Vec<TypeParam>,
    /// 別名が表す型。`resolve_alias`で決まる
    pub ty: RRType,
    /// `ty`が、名前で指定した型の場合は、その名前と型引数
    target: Option<(ItemPath, Vec<RRType>)>,
    /// `ty`に含まれる、名前で指定した型
    named_types: Vec<NamedType<'a>>,
    state: Cell<State>,
    /// 名前のトークン
    pub token: &'a [Token],
}

impl<'a> TypeAlias<'a> {
    /// `named_types`は、`ty`に含まれる、名前で指定した型
    pub fn new(
        name: String,
        generics: Vec<TypeParam>,
        ty: RRType,
        named_types: Vec<NamedType<'a>>,
        token: &'a [Token],
    ) -> Self {
        let target = (named_types.iter())
            .find(|named_type| named_type.ty.is_same(&ty))
            .map(|named_type| (named_type.path.clone(), named_type.args.clone()));
        TypeAlias {
            name,
            vis: Visibility::PUBLIC,
            generics,
            ty,
            target,
            named_types,
            state: Cell::new(State::Unresolved),
            token,
        }
    }

    pub fn target(&self) -> Option<&(ItemPath, Vec<RRType>)> {
        self.target.as_ref()
    }

    /// 型引数を`args`にした型。`None`の場合は、型推論で決める
    pub fn instantiate(&self, args: Option<&Vec<RRType>>) -> Type {
        self.ty.get_type().instantiate(&self.args_or_unknown(args))
    }

    fn args_or_unknown(&self, args: Option<&Vec<RRType>>) -> Vec<RRType> {
        args.cloned().unwrap_or_else(|| {
            let unknown = || RRType::new(Type::Unknown);
            self.generics.iter().map(|_| unknown()).collect()
        })
    }

    /// 自分自身に依存している場合のエラー
    pub fn cyclic_message(&self) -> String {
        format!("the type alias `{}` refers to itself", self.name)
    }
}

impl<'a> Program<'a> {
    /// 使っていないものも含めて、全ての別名が正しいかを調べる
    pub fn check_aliases(&self) {
        self.aliases
            .iter()
            .for_each(|alias| self.resolve_alias(alias));
    }

    /// `alias`が表す型を決める。型の名前は、宣言の順番に関係なく使えるので、必要になった時に調べる
    pub fn resolve_alias(&self, alias: &TypeAlias<'a>) {
        let at = Location::new(&self.errors, alias.token);
        match alias.state.get() {
            State::Resolved | State::Cyclic => return,
            State::Resolving => {
                alias.state.set(State::Cyclic);
                report_error(at, Code::InfiniteType, &alias.cyclic_message());
                at.help("use a struct or an enum for a type that contains itself");
                return;
            }
            State::Unresolved => (),
        }
        let depth = self.alias_depth.get();
        if depth >= MAX_ALIAS_DEPTH {
            return report_error(at, Code::LimitExceeded, TOO_DEEP_MESSAGE);
        }
        self.alias_depth.set(depth + 1);
        alias.state.set(State::Resolving);
        alias
            .named_types
            .iter()
            .for_each(|named_type| self.resolve_type(named_type));
        alias.state.set(State::Resolved);
        self.alias_depth.set(depth);
        if alias.ty.get_type().is_too_large() {
            report_error(
                at,
                Code::LimitExceeded,
                &format!("the type `{}` is too large", alias.name),
            );
        }
    }

    /// `path`の、最後の名前より前が型の別名の場合は、その別名
    fn owner_alias(&self, path: &ItemPath) -> Option<Rc<TypeAlias<'a>>> {
        let [owner @ .., _] = &path.segments[..] else {
            return None;
        };
        if self.aliases.is_empty() || owner.is_empty() || path.base.is_some() {
            return None;
        }
        self.find_alias(&ItemPath {
            segments: owner.to_vec(),
            ..path.clone()
        })
    }

    fn find_alias(&self, path: &ItemPath) -> Option<Rc<TypeAlias<'a>>> {
        match self.find_def(path, NameKind::Type) {
            Ok(Def::Alias(alias)) => Some(alias),
            _ => None,
        }
    }

    /// `path`の、最後の名前より前にある型に書いた型引数。型の別名の場合は、別名が指す型の型引数になる。
    /// 書いていない場合は`None`になる
    pub fn written_owner_args(&self, path: &ItemPath) -> Option<Vec<RRType>> {
        self.follow_args(path.generics_from_end(1), self.owner_alias(path))
    }

    /// `struct Wrapper<T>(T);`の値を作る`path`に書いた、型引数。型の別名の場合は、別名が指す型の型引数になる。
    /// 書いていない場合は`None`、数が誤っている場合は、その説明を返す
    pub fn written_newtype_args(&self, path: &ItemPath) -> Result<Option<Vec<RRType>>, Failure> {
        let alias = self.find_alias(path);
        let args = path.generics_from_end(0);
        match (&alias, args) {
            (Some(alias), Some(args)) if args.len() != alias.generics.len() => Err(wrong_arity(
                path.name(),
                &[alias.generics.len()],
                args.len(),
            )),
            _ => Ok(self.follow_args(args, alias)),
        }
    }

    /// `args`を、`alias`が指す型の型引数にする
    fn follow_args(
        &self,
        args: Option<&Vec<RRType>>,
        alias: Option<Rc<TypeAlias<'a>>>,
    ) -> Option<Vec<RRType>> {
        let (mut args, mut alias) = (args.cloned(), alias);
        for _ in 0..MAX_ALIAS_DEPTH {
            let Some(found) = alias else {
                break;
            };
            let of_type = found.args_or_unknown(args.as_ref());
            let (target, target_args) = found.target()?;
            let instantiate = |ty: &RRType| {
                ty.substitute(TypeArgs {
                    of_type: &of_type,
                    of_method: &[],
                })
            };
            args = Some(target_args.iter().map(instantiate).collect());
            alias = self.find_alias(target);
        }
        args
    }

    /// `path`が、`owner`型に属するものを指す場合の、`owner`型の型引数。書いていない場合は、型推論で決める
    pub fn owner_args(&self, path: &ItemPath, owner: &Type) -> Vec<RRType> {
        self.written_owner_args(path).unwrap_or_else(|| {
            std::iter::repeat_with(|| RRType::new(Type::Unknown))
                .take(owner.arity())
                .collect()
        })
    }
}
