//! 他の言語での名前や使い方で呼び出したメソッドの、直し方

use crate::analysis::typing::try_op::Fallible;
use crate::program::Program;
use crate::program::member::all_vec_methods;
use crate::program::traits::StdTrait;
use crate::program::types::{Float, Numeric, RRType, Type};

/// 他の言語のメソッドやプロパティの名前と、同じ意味のメソッド
const OTHER_METHODS: &[(&[&str], &str)] = &[
    (&["length", "size", "count", "Length", "Count"], "len"),
    (&["len", "length", "size", "Count", "size_hint"], "count"),
    (&["add", "append", "push_back"], "push"),
    (&["add", "append", "push", "enqueue"], "push_back"),
    (&["add", "set", "put", "Add"], "insert"),
    (
        &["extend_from_slice", "concat", "AddRange", "addAll"],
        "extend",
    ),
    (
        &["delete", "erase", "remove_at", "removeAt", "swap_remove"],
        "remove",
    ),
    (&["substring", "substr", "nth", "ElementAt"], "get"),
    (&["front", "First", "FirstOrDefault"], "first"),
    (&["back", "Last", "LastOrDefault"], "last"),
    (&["index_of", "indexOf"], "find"),
    (&["index_of", "indexOf", "findIndex"], "position"),
    (&["includes", "has"], "contains"),
    (
        &["contains", "has", "has_key", "containsKey"],
        "contains_key",
    ),
    (&["entry", "setdefault", "getOrPut"], "get_or_insert"),
    (&["get_mut", "and_modify", "update"], "modify"),
    (&["items", "entries", "each"], "iter"),
    (&["to_upper", "upper"], "to_uppercase"),
    (&["to_lower", "lower"], "to_lowercase"),
    (&["strip"], "trim"),
    (&["as_bytes"], "to_bytes"),
    (&["sort_unstable", "sorted"], "sort"),
    (&["sort_unstable_by"], "sort_by"),
    (
        &["sort_unstable_by_key", "OrderBy", "sortedBy"],
        "sort_by_key",
    ),
    (&["Select"], "map"),
    (&["Where"], "filter"),
    (&["SelectMany", "flatMap"], "flat_map"),
    (&["filterMap", "mapNotNull"], "filter_map"),
    (&["reduce", "Aggregate"], "fold"),
    (&["max_by", "MaxBy"], "max_by_key"),
    (&["min_by", "MinBy"], "min_by_key"),
    (
        &[
            "to_vec", "to_list", "toList", "ToList", "toArray", "ToArray",
        ],
        "collect",
    ),
    (&["get_or_default", "getOrElse", "orElse"], "unwrap_or"),
    (&["is_present", "isPresent", "has_value"], "is_some"),
];

/// メソッドを呼び出した値の種類
#[derive(Clone, Copy, PartialEq)]
enum Receiver {
    Iterator,
    /// `Vec`、配列、スライス
    List,
    String,
    Integer,
    Float,
}

/// 同じ意味のメソッドはないが、別の書き方があるもの
const OTHER_WAYS: &[(Receiver, &[&str], &str)] = &[
    (
        Receiver::Iterator,
        &["for_each", "ForEach", "forEach"],
        "use `for` instead: `for x in items { .. }`",
    ),
    (
        Receiver::Iterator,
        &["nth", "ElementAt"],
        "write `.skip(n).next()` to get the `n`-th value",
    ),
    (
        Receiver::Iterator,
        &[
            "last",
            "Last",
            "sort",
            "sort_by",
            "sort_by_key",
            "join",
            "reverse",
        ],
        "put the values in a `Vec` with `.collect()` first",
    ),
    (
        Receiver::Iterator,
        &["product"],
        "write `.fold(1, |x, y| x * y)` to multiply all values",
    ),
    (
        Receiver::Iterator,
        &["flatten"],
        "write `.flat_map(|x| x.into_iter())`, or `.filter_map(|x| x)` if the values are `Option`",
    ),
    (
        Receiver::Iterator,
        &["cloned", "copied"],
        "`iter()` copies the elements if their type is `Copy`. For the other types, write `.map(|x| x.clone())`",
    ),
    (
        Receiver::Iterator,
        &["peekable"],
        "keep the next value in a variable: `let mut next = items.next();`",
    ),
    (
        Receiver::List,
        &["for_each", "ForEach", "forEach"],
        "use `for` instead: `for x in &v { .. }`",
    ),
    (
        Receiver::List,
        &["iter_mut"],
        "write `for x in &mut v { .. }` to change the elements",
    ),
    (
        Receiver::List,
        &["get_mut"],
        "write `&mut v[i]` to change the element",
    ),
    (
        Receiver::List,
        &["rev"],
        "write `.iter().rev()` or `.into_iter().rev()`",
    ),
    (
        Receiver::List,
        &["push_front", "unshift"],
        "write `.insert(0, x)`, or use `std::collections::VecDeque`",
    ),
    (
        Receiver::List,
        &["pop_front", "shift"],
        "write `.remove(0)`, or use `std::collections::VecDeque`",
    ),
    (
        Receiver::List,
        &["slice", "subList"],
        "write a range in `[ ]`, such as `&v[1..<3]`",
    ),
    (
        Receiver::List,
        &["to_string", "ToString", "toString"],
        "use `format!(\"{x:?}\")` or `.join(\", \")` to convert the elements to a string",
    ),
    (
        Receiver::String,
        &["to_owned", "as_str", "into", "as_ref"],
        "a `string` can be used as it is, so remove the call",
    ),
    (
        Receiver::String,
        &["char_at", "charAt", "nth"],
        "write `.chars().get(..)` to get a character",
    ),
    (
        Receiver::String,
        &["reverse", "rev"],
        "write `let mut chars = x.chars();`, `chars.reverse();` and `chars.join(\"\")`",
    ),
    (
        Receiver::String,
        &["format"],
        "write the values in the string: `format!(\"{x}\")`",
    ),
    (
        Receiver::String,
        &["push", "push_str", "append", "concat"],
        "a string cannot be changed, so use `+=` to add to it",
    ),
];

impl Receiver {
    fn of(p: &Program, ty: &Type) -> Option<Self> {
        Some(match ty {
            Type::Vec(_) | Type::Array(..) => Receiver::List,
            _ if ty.slice_item().is_some() => Receiver::List,
            Type::String => Receiver::String,
            Type::Numeric(_) => Receiver::Integer,
            Type::Float(_) => Receiver::Float,
            Type::Class(..) if Fallible::from_type(ty).is_some() => return None,
            Type::Class(..) if p.may_implement(ty, &StdTrait::Iterator.ty()) => Receiver::Iterator,
            _ => return None,
        })
    }
}

/// `to_i32`や`toInt`のように、数値に変換するメソッドの名前の、変換した後の型
fn target_type(name: &str) -> Option<&str> {
    let target = name.strip_prefix("to_").or_else(|| name.strip_prefix("to"));
    match target? {
        "int" | "Int" | "integer" | "Integer" => Some("i32"),
        "float" | "Float" | "double" | "Double" | "f64" => Some("f64"),
        "f32" => Some("f32"),
        ty => Numeric::from_name(ty).map(Numeric::name),
    }
}

impl Program<'_> {
    /// `ty`型のメソッド`name`を呼び出す式。引数の有無も表示する
    pub(super) fn shown_call(&self, ty: &Type, name: &str, scope: &[String]) -> Option<String> {
        let is_builtin = match ty {
            Type::Vec(_) => all_vec_methods().any(|method| method == name),
            Type::Array(..) => matches!(name, "len" | "iter" | "into_iter" | "get"),
            _ => false,
        };
        let has_args = if is_builtin {
            !matches!(name, "len" | "pop" | "clear" | "iter" | "into_iter")
        } else {
            let methods = self.find_methods(&RRType::new(ty.clone()), name, scope);
            let methods = methods.ok().filter(|methods| !methods.is_empty())?;
            if !self.is_method_visible(ty, name) {
                return None;
            }
            methods.iter().all(|func| !func.params.is_empty())
        };
        Some(format!("{name}({})", if has_args { ".." } else { "" }))
    }

    /// `ty`型のメソッドを、他の言語での名前`name`で呼び出した場合の直し方
    pub fn suggest_other_method(&self, ty: &Type, name: &str, scope: &[String]) -> Option<String> {
        let others = OTHER_METHODS.iter();
        let mut others = others.filter(|(names, _)| names.contains(&name));
        let call = others.find_map(|(_, method)| self.shown_call(ty, method, scope))?;
        Some(format!("use `{call}` instead"))
    }

    /// 似ている名前を探す時に使う、他の言語でのメソッドの名前
    pub(super) fn other_method_names() -> impl Iterator<Item = String> {
        let names = OTHER_METHODS.iter().flat_map(|(names, _)| *names);
        names.map(|name| name.to_string())
    }

    /// `ty`型にないメソッド`name`の代わりに、メソッドではない書き方ができる場合の直し方
    pub fn suggest_other_way(&self, ty: &Type, name: &str, scope: &[String]) -> Option<String> {
        let ty = ty.clone().auto_deref();
        let receiver = Receiver::of(self, &ty)?;
        let find = |receiver: Receiver| {
            let mut ways = OTHER_WAYS.iter();
            ways.find(|(owner, names, _)| *owner == receiver && names.contains(&name))
        };
        let is_list = receiver == Receiver::List;
        let of_iterator = || is_list.then(|| find(Receiver::Iterator)).flatten();
        if let Some((.., help)) = find(receiver).or_else(of_iterator) {
            return Some(help.to_string());
        }
        let float = Type::Float(Float::F64);
        match (receiver, target_type(name)) {
            (Receiver::String, Some(target)) => Some(format!(
                "write `x.parse::<{target}>()`, which returns a `Result`"
            )),
            (Receiver::Integer | Receiver::Float, Some(target)) => {
                Some(format!("write `x as {target}` to convert the value"))
            }
            (Receiver::Integer, None) => {
                let call = self.shown_call(&float, name, scope)?;
                Some(format!("convert the integer first: `(x as f64).{call}`"))
            }
            _ => None,
        }
    }
}
