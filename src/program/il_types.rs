//! 型の、ILでの表し方

use crate::program::class::ClassKind;
use crate::program::types::{DynTrait, RRType, RefKind, Type, TypeParam, fn_types};
use std::cell::RefCell;

impl Type {
    /// 戻り値をこの型だと宣言した関数の、ILでの戻り値の型
    pub fn to_il_rettype(&self) -> String {
        if self.has_value() {
            self.to_ilstr()
        } else {
            "void".to_string()
        }
    }

    /// 言語に組み込まれている型のメソッドの、`self`のILでの型。参照型の場合は、アドレスではなく値を渡す
    pub fn to_il_self(&self) -> String {
        format!(
            "{}{}",
            self.to_ilstr(),
            if self.is_valuetype() { "&" } else { "" }
        )
    }

    /// `&T`か`&mut T`を、.NETの参照で渡す場合の、ILでの型
    pub fn to_il_address(&self) -> String {
        match self {
            Type::Ptr(_, ty) => format!("{}&", ty.to_ilstr()),
            ty => ty.to_ilstr(),
        }
    }

    /// .NETの参照になる型か。ジェネリックの型引数にはできない
    pub fn is_il_reference(&self) -> bool {
        matches!(self, Type::Ptr(RefKind::Mut, _))
    }

    /// `&T`の先にある型の、ILでの書き方。`&`の先の`&mut T`は、`&T`と同じ値になる
    fn to_il_shared(&self) -> String {
        match self {
            Type::Ptr(_, ty) => {
                format!(
                    "valuetype [adelie_std]'ref`1'<{}>",
                    ty.get_type().to_il_shared()
                )
            }
            ty => ty.to_ilstr(),
        }
    }

    /// 言語には組み込まれていないが、ILでは専用の書き方をしなければならない.NETの型の場合は、その書き方を返す
    pub fn il_keyword(&self) -> Option<&'static str> {
        let Type::Class(_, Some(dll), path, name, ..) = self else {
            return None;
        };
        if path != &["System"] || dll.is_linked() {
            return None;
        }
        Some(match name.as_str() {
            "Object" => "object",
            "IntPtr" => "native int",
            "UIntPtr" => "native uint",
            _ => return None,
        })
    }
}

/// 型に属さない関数を入れるクラスの、ILでの名前。予約語なので、プログラムで定義した型の名前とは重ならない
pub const STATIC_CLASS: &str = "crate";

/// 使い回すデリゲートを入れる、クラスとフィールドの、ILでの名前。プログラムに書いた名前とは重ならない
pub const SHARED_DELEGATE: &str = "<shared>";

/// `il_name`の長さの上限。ilasmでは、1023文字まで使える
const MAX_NAME_LEN: usize = 1000;

thread_local! {
    /// `MAX_NAME_LEN`よりも長い名前。短くした時に、何番目かを付けて区別する
    static LONG_NAMES: RefCell<Vec<String>> = const { RefCell::new(vec![]) };
}

/// ILに出力する名前。別のモジュールにある同じ名前のものと区別するために、モジュール名を含める
pub fn il_name(path: &[String], name: &str) -> String {
    let name = join_name(path, name);
    if name.len() <= MAX_NAME_LEN {
        return name;
    }
    let index = LONG_NAMES.with_borrow_mut(|names| {
        let found = names.iter().position(|other| *other == name);
        found.unwrap_or_else(|| {
            names.push(name.clone());
            names.len() - 1
        })
    });
    let begin = name.chars().take(MAX_NAME_LEN / 2).collect::<String>();
    format!("{begin}..#{index}")
}

/// .NETでの、名前空間の名前を含む名前
fn join_name(path: &[String], name: &str) -> String {
    path.iter()
        .map(|s| s.as_str())
        .chain([name])
        .collect::<Vec<_>>()
        .join(".")
}

/// ILに出力する、プログラムで定義した型の名前
pub fn il_type_name(path: &[String], name: &str) -> String {
    let name = il_name(path, name);
    // `System.Object`などは、どのアセンブリにあっても、.NETの組み込みの型として扱われる
    if path.first().is_some_and(|root| root == "System") {
        format!("{STATIC_CLASS}.{name}")
    } else {
        name
    }
}

/// ILに出力する、構造体の名前。ジェネリックな場合は、.NETの慣習に合わせて、型引数の数を付ける
pub fn il_class_name(path: &[String], name: &str, argc: usize) -> String {
    let arity = if argc == 0 {
        String::new()
    } else {
        format!("`{argc}")
    };
    il_type_name(path, &format!("{name}{arity}"))
}

impl DynTrait {
    /// `dyn Shape`を表すクラスの、ILでの名前。空白を含むので、プログラムで定義した型の名前とは重ならない
    pub fn il_name(&self) -> String {
        il_class_name(&self.path, &format!("dyn {}", self.name), self.args.len())
    }

    /// `dyn Shape`に入れた値を持つクラスの、ILでの名前。型引数は、値の型と、その`impl`の分だけ多い
    pub fn il_value_name(&self) -> String {
        let name = format!("dyn {} value", self.name);
        il_class_name(&self.path, &name, self.args.len() + 2)
    }
}

/// ILでの型引数。e.g. `<int32, string>`。ない場合は空になる
pub fn il_type_args(args: &[RRType]) -> String {
    if args.is_empty() {
        String::new()
    } else {
        format!("<{}>", il_types(args).join(", "))
    }
}

/// ILでの、型の並び
pub fn il_types(types: &[RRType]) -> Vec<String> {
    types.iter().map(|ty| ty.to_ilstr()).collect()
}

/// `&mut T`を受け取るか返す`fn`型を表すデリゲートの、ILでの名前の始まり
pub const REF_FN_PREFIX: &str = "<fn>";

/// ILの、`'`で囲む名前。ファイルや.NETの型の名前には、`'`などの、エスケープが必要な文字が入っていることがある
pub fn escape_il_name(name: &str) -> String {
    name.chars().fold(String::new(), |escaped, c| match c {
        '\'' | '\\' => escaped + "\\" + c.encode_utf8(&mut [0; 4]),
        _ if c.is_ascii_control() => escaped + &format!("\\{:03o}", c as u32),
        _ => escaped + c.encode_utf8(&mut [0; 4]),
    })
}

/// .NETの型の、ILでの名前。`name`は、別の型の中にある型の場合は、`外側の型/型`になる
fn foreign_il_name(dll: &str, path: &[String], name: &str) -> String {
    // 記号を含むアセンブリの名前は、`'`で囲む必要がある
    let is_simple = dll
        .chars()
        .all(|c| c.is_ascii_alphanumeric() || matches!(c, '.' | '_'));
    let quote = if is_simple { "" } else { "'" };
    let name = escape_il_name(&join_name(path, name)).replace('/', "'/'");
    format!("[{quote}{dll}{quote}]'{name}'")
}

impl Type {
    /// `fn`型の値にする.NETのデリゲートの、`System`名前空間での名前。
    /// .NETでは、型引数に.NETの参照を渡せないので、`&mut T`を受け取るか返す場合は`None`になる
    pub fn delegate_name(&self) -> Option<String> {
        let Type::Fn(_, params, rettype) = self else {
            return None;
        };
        let types = fn_types(params, rettype);
        if types.iter().any(|ty| ty.get_type().is_il_reference()) {
            return None;
        }
        let name = if types.len() == params.len() {
            "Action"
        } else {
            "Func"
        };
        Some(if types.is_empty() {
            name.to_string()
        } else {
            format!("{name}`{}", types.len())
        })
    }

    /// `fn`型の値を呼び出す関数の、ILでの戻り値と仮引数の型。型引数は、番号で表す
    pub fn fn_signature(&self) -> Option<(String, Vec<String>)> {
        let Type::Fn(_, params, rettype) = self else {
            return None;
        };
        let mut types = fn_types(params, rettype)
            .iter()
            .enumerate()
            .map(|(i, ty)| {
                format!(
                    "!{i}{}",
                    if ty.get_type().is_il_reference() {
                        "&"
                    } else {
                        ""
                    }
                )
            })
            .collect::<Vec<_>>();
        let rettype = types
            .split_off(params.len())
            .pop()
            .unwrap_or("void".to_string());
        Some((rettype, types))
    }

    /// `fn`型の値にするデリゲートの、ILでの名前
    fn to_il_fn(&self, params: &[RRType], rettype: &RRType) -> String {
        let types = fn_types(params, rettype);
        let name = match self.delegate_name() {
            Some(name) => format!("[System.Runtime]System.{name}"),
            None => {
                // 仮引数と戻り値が、`&mut T`(`r`)なのか、それ以外の値(`v`)なのかごとに、`il::IlDelegate`を出力する
                let kind = |ty: &RRType| {
                    if ty.get_type().is_il_reference() {
                        'r'
                    } else {
                        'v'
                    }
                };
                let (params, rettype) = types.split_at(params.len());
                let rettype = rettype
                    .iter()
                    .map(|ty| format!("_{}", kind(ty)))
                    .collect::<String>();
                format!(
                    "'{REF_FN_PREFIX}{}{rettype}'",
                    params.iter().map(kind).collect::<String>()
                )
            }
        };
        if types.is_empty() {
            return name;
        }
        let args = types.into_iter().map(|ty| {
            if let Type::Ptr(RefKind::Mut, ty) = ty.get_type() {
                ty
            } else {
                ty
            }
        });
        format!("class {name}{}", il_type_args(&args.collect::<Vec<_>>()))
    }

    /// ILで、この型の関数やフィールドを指定する時に、`::`の前に書く名前
    pub fn to_il_owner(&self) -> String {
        match self {
            Type::Fn(_, params, rettype) => self.to_il_fn(params, rettype),
            // 戻らない`fn`型と同じように、`void`を返すデリゲートになる
            Type::Action(kind, params) => {
                let rettype = RRType::new(Type::Never);
                Type::Fn(*kind, params.clone(), rettype.clone()).to_il_fn(params, &rettype)
            }
            Type::Class(kind, Some(dll), path, name, _, args) if args.is_empty() => {
                foreign_il_name(&dll.name, path, &kind.full_name(name))
            }
            Type::Enum(Some(dll), path, name) => foreign_il_name(&dll.name, path, name),
            ty => match ty.dotnet_name() {
                Some(name) => format!("[System.Runtime]'System.{name}'"),
                None => ty.to_ilstr(),
            },
        }
    }

    pub fn to_ilstr(&self) -> String {
        if let Some(keyword) = self.il_keyword() {
            return keyword.to_string();
        }
        match self {
            Type::Numeric(n) => n.to_ilstr().to_string(),
            Type::Float(f) => f.to_ilstr(),
            Type::Bool => "bool".to_string(),
            Type::Char => "char".to_string(),
            Type::String => "string".to_string(),
            Type::Enum(r, p, n) => {
                if r.is_some() {
                    format!("valuetype {}", self.to_il_owner())
                } else {
                    format!("valuetype '{}'", il_type_name(p, n))
                }
            }
            Type::Class(kind, dll, path, name, _, args) => {
                let keyword = if *kind == ClassKind::Struct {
                    "valuetype"
                } else {
                    "class"
                };
                let name = match (dll, kind) {
                    (Some(dll), _) => foreign_il_name(&dll.name, path, &kind.full_name(name)),
                    (None, ClassKind::NestedClass { parent, .. }) => format!("'{parent}'/'{name}'"),
                    (None, _) => format!("'{}'", il_class_name(path, name, args.len())),
                };
                format!("{keyword} {name}{}", il_type_args(args))
            }
            Type::Box(ty) => format!("class [adelie_std]'box`1'<{}>", ty.to_ilstr()),
            Type::Owned(ty) => format!("valuetype [adelie_std]'owned`1'<{}>", ty.to_ilstr()),
            Type::Vec(t) => format!(
                "class [System.Collections]System.Collections.Generic.List`1<{}>",
                t.get_type().to_ilstr()
            ),
            Type::Array(t, _) | Type::ForeignArray(t) => format!("{}[]", t.get_type().to_ilstr()),
            Type::Ptr(RefKind::Mut, t) => format!("{}&", t.get_type().to_ilstr()),
            Type::Ptr(RefKind::Shared, _) => self.to_il_shared(),
            Type::Fn(..) | Type::Action(..) => {
                let name = self.to_il_owner();
                if name.starts_with("class ") {
                    name
                } else {
                    format!("class {name}")
                }
            }
            Type::Unit => "valuetype [System.Runtime]System.ValueTuple".to_string(),
            Type::Tuple(types) => format!(
                "valuetype [System.Runtime]System.ValueTuple`{}{}",
                types.len(),
                il_type_args(types)
            ),
            Type::Never => "int32".to_string(), // 実行されない場所でしか使わないので、何でもよい
            // `impl`では、構造体の宣言とは違う名前を付けられる
            Type::Param(TypeParam {
                index,
                is_method: false,
                ..
            }) => format!("!{index}"),
            Type::Param(TypeParam { name, index, .. }) if name.is_empty() => format!("!!{index}"),
            // クロージャの中では、`Program::localize_il`で、クラスの型引数にする
            Type::Param(TypeParam { name, .. }) => format!("!!'{name}'"),
            Type::Trait(path, name, _) => format!("class '{}'", il_type_name(path, name)),
            Type::Dyn(of) => format!("class '{}'{}", of.il_name(), il_type_args(&of.args)),
            Type::Closure(..) | Type::Unknown | Type::RRIdent(..) => {
                panic!("cannot to ilstr: {}", self)
            }
        }
    }

    /// この型の`name`フィールドの、ILでの名前
    pub fn il_field_name(&self, name: &str) -> String {
        match (self, name.parse::<usize>()) {
            (Type::Tuple(_), Ok(index)) => format!("Item{}", index + 1),
            _ => name.to_string(),
        }
    }

    /// 変数の値を入れる`cell`の、ILでの型
    pub fn to_il_cell(&self) -> String {
        format!("class [adelie_std]'cell`1'<{}>", self.to_ilstr())
    }
}
