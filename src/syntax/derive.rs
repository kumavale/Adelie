//! `#[derive(..)]`に書いたトレイトの`impl`を作る
//!
//! `impl`は、型と同じモジュールに書いたソースコードとして作る。
//! 全てのフィールドの型が、同じトレイトを実装していることは、`Program::check_traits`で調べる

use crate::error::Errors;
use crate::program::class::{Class, Variant};
use crate::program::traits::StdTrait;
use crate::source::{Source, SourceFile};
use crate::standard::STD_MODULE;
use crate::syntax::item::ItemKind;
use crate::syntax::keyword::Keyword;
use crate::syntax::lexer;
use crate::syntax::lexer::Lexer;
use crate::syntax::token::{Delimiter, Token, TokenKind};
use std::cell::RefCell;
use std::rc::Rc;

/// `item`に、`traits`のトレイトを実装するソース。`is_std`は、標準ライブラリの中にあるか。
/// エラーは、`#[derive(..)]`に書いたトレイトの名前の位置に報告する
pub fn implement(
    item: &ItemKind,
    traits: &[(StdTrait, &Token)],
    is_std: bool,
    errors: &Rc<RefCell<Errors>>,
) -> Source {
    let std = if is_std { "crate" } else { "crate::std" };
    let mut tokens = vec![];
    for (of_trait, at) in traits {
        let pieces = match item {
            ItemKind::Class(cl) if *of_trait == StdTrait::From => write_from(cl, std),
            ItemKind::Class(cl) if matches!(of_trait, StdTrait::Mul | StdTrait::Div) => {
                write_scaling(cl, *of_trait, std)
            }
            _ => vec![Piece::Code(write_impl(item, *of_trait, std))],
        };
        for piece in pieces {
            let added = match piece {
                Piece::Code(text) => tokenize(text, errors),
                Piece::Type(ty) => ty.iter().map(|token| token.kind.clone()).collect(),
            };
            tokens.extend(added.into_iter().map(|kind| Token {
                kind,
                ..(*at).clone()
            }));
        }
    }
    tokens.push(Token {
        kind: TokenKind::Eof,
        ..traits[traits.len() - 1].1.clone()
    });
    Source::new(Rc::clone(&traits[0].1.file), tokens)
}

/// `impl`の一部
enum Piece<'a> {
    Code(String),
    /// プログラムに書いてある型
    Type(&'a [Token]),
}

/// `Eof`を除く、`text`のトークン
fn tokenize(text: String, errors: &Rc<RefCell<Errors>>) -> Vec<TokenKind> {
    let path = String::new();
    let file = Rc::new(SourceFile::new(path, text));
    let tokens = lexer::tokenize(&mut Lexer::new(&file, Rc::clone(errors)));
    let kinds = tokens.into_iter().map(|token| token.kind);
    let mut kinds = kinds
        .filter(|kind| *kind != TokenKind::Eof)
        .collect::<Vec<_>>();
    for i in 2..kinds.len() {
        // プログラムに`std`という名前のモジュールがあっても、標準ライブラリを使う
        if kinds[i - 2] == TokenKind::Keyword(Keyword::Crate)
            && kinds[i] == TokenKind::Identifier("std".to_string())
        {
            kinds[i] = TokenKind::Identifier(STD_MODULE.to_string());
        }
    }
    kinds
}

/// `struct Meters(f64);`の、`Mul<f64>`か`Div<f64>`。`Meters * Meters`は面積になるので、中の値の型だけで計算できる
fn write_scaling<'a>(cl: &Class<'a>, of_trait: StdTrait, std: &str) -> Vec<Piece<'a>> {
    let Some(ty) = cl.newtype.as_ref().and_then(|newtype| newtype.inner) else {
        unreachable!("呼び出す前に調べている")
    };
    let (module, name) = of_trait.location();
    let path = format!("{std}::{module}::{name}");
    let (params, args) = write_generics(cl, Some(&path));
    let (self_ty, method, operator) = (&cl.name, name.to_lowercase(), of_trait.operator());
    vec![
        Piece::Code(format!("impl{params} {path}<")),
        Piece::Type(ty),
        Piece::Code(format!(
            "> for {self_ty}{args} {{ fn {method}(self, other: "
        )),
        Piece::Type(ty),
        Piece::Code(format!(") -> Self {{ Self(self.0 {operator} other) }} }}")),
    ]
}

/// `<T: Clone>`と`<T>`のような、`impl`と`cl`の後ろに書く型引数。ない場合は、どちらも空になる
fn write_generics(cl: &Class, bound: Option<&str>) -> (String, String) {
    if cl.generics.is_empty() {
        return (String::new(), String::new());
    }
    let names = cl.generics.iter().map(|param| param.name.clone());
    let args = names.collect::<Vec<_>>();
    let with_bound = |name: &String| match bound {
        Some(bound) => format!("{name}: {bound}"),
        None => name.clone(),
    };
    let params = args.iter().map(with_bound).collect::<Vec<_>>();
    (
        format!("<{}>", params.join(", ")),
        format!("<{}>", args.join(", ")),
    )
}

/// 名前のないフィールドが1つだけある値ごとに、そのフィールドの型の`From`を実装する
fn write_from<'a>(cl: &Class<'a>, std: &str) -> Vec<Piece<'a>> {
    let (_, generics) = write_generics(cl, None);
    let mut pieces = vec![];
    for variant in cl.variants.iter().flatten() {
        let Some(ty) = variant.inner else {
            continue;
        };
        let (self_ty, name) = (&cl.name, &variant.name);
        pieces.extend([
            Piece::Code(format!("impl{generics} {std}::convert::From<")),
            Piece::Type(ty),
            Piece::Code(format!("> for {self_ty}{generics} {{ fn from(value: ")),
            Piece::Type(ty),
            Piece::Code(format!(") -> Self {{ Self::{name}(value) }} }}")),
        ]);
    }
    pieces
}

/// `std`は、標準ライブラリを表すパス
fn write_impl(item: &ItemKind, of_trait: StdTrait, std: &str) -> String {
    let (module, name) = of_trait.location();
    let of_trait_path = format!("{std}::{module}::{name}");
    let cl = match item {
        ItemKind::Class(cl) => cl,
        ItemKind::Enum(ed) => {
            let names = ed.fields.iter().map(|field| field.name.clone());
            let names = names.collect::<Vec<_>>();
            let default = ed.default.as_deref();
            let body = write_enum_body(&names, default, of_trait, &of_trait_path, std);
            return format!("impl {of_trait_path} for {} {{ {body} }}", ed.name);
        }
        _ => unreachable!(),
    };
    let body = if let Some(variants) = &cl.variants {
        write_variants_body(variants, of_trait, &of_trait_path, std)
    } else if cl.newtype.is_some() {
        write_newtype_body(&cl.name, of_trait, &of_trait_path, std)
    } else {
        write_struct_body(&cl.name, &cl.field_names(), of_trait, &of_trait_path, std)
    };
    // `enum`の`Default`は、フィールドのない値を作るだけなので、型引数の条件は必要ない
    let needs_bound = cl.variants.is_none() || of_trait != StdTrait::Default;
    let (params, args) = write_generics(cl, needs_bound.then_some(&*of_trait_path));
    format!(
        "impl{params} {of_trait_path} for {}{args} {{ {body} }}",
        cl.name
    )
}

/// `struct Meters(f64);`の場合。計算とJSONでは、中の値を使う
fn write_newtype_body(name: &str, of_trait: StdTrait, path: &str, std: &str) -> String {
    let method = of_trait.location().1.to_lowercase();
    match of_trait {
        StdTrait::Clone => format!("fn clone(&self) -> Self {{ Self({path}::clone(&self.0)) }}"),
        StdTrait::Debug => write_fmt(&write_group("tuple", name, "f.item(&self.0); "), std),
        StdTrait::Default => format!("fn default() -> Self {{ Self({path}::default()) }}"),
        StdTrait::ToJson => {
            format!("fn to_json(&self) -> {std}::json::Value {{ {path}::to_json(&self.0) }}")
        }
        StdTrait::FromJson => write_from_json(
            &format!("{std}::result::Result::Ok(Self({path}::from_json(value)?))"),
            std,
        ),
        StdTrait::Neg | StdTrait::Not => {
            let operator = of_trait.operator();
            format!("fn {method}(self) -> Self {{ Self({operator}self.0) }}")
        }
        _ if of_trait.is_operator() => {
            let operator = of_trait.operator();
            format!("fn {method}(self, other: Self) -> Self {{ Self(self.0 {operator} other.0) }}")
        }
        _ => write_struct_body(name, &["0".to_string()], of_trait, path, std),
    }
}

/// `x: 0, y: 0`のような、`{ }`の中のフィールド
fn write_named_fields<'n>(
    names: impl Iterator<Item = &'n String>,
    write: &dyn Fn(usize, &String) -> String,
) -> String {
    names
        .enumerate()
        .map(|(i, name)| format!("{name}: {}", write(i, name)))
        .collect::<Vec<_>>()
        .join(", ")
}

/// 全てのフィールドに、宣言した順番に同じことをする。`name`は、構造体の名前
fn write_struct_body(
    name: &str,
    fields: &[String],
    of_trait: StdTrait,
    path: &str,
    std: &str,
) -> String {
    let join = |separator: &str, write: &dyn Fn(&String) -> String| {
        fields.iter().map(write).collect::<Vec<_>>().join(separator)
    };
    match of_trait {
        StdTrait::Copy => String::new(),
        StdTrait::Clone => format!(
            "fn clone(&self) -> Self {{ Self {{ {} }} }}",
            write_named_fields(fields.iter(), &|_, field| format!(
                "{path}::clone(&self.{field})"
            ))
        ),
        StdTrait::Debug => {
            let fields = join("", &|field| {
                format!("f.field(\"{field}\", &self.{field}); ")
            });
            write_fmt(&write_group("struct", name, &fields), std)
        }
        StdTrait::Default => format!(
            "fn default() -> Self {{ Self {{ {} }} }}",
            write_named_fields(fields.iter(), &|_, _| format!("{path}::default()"))
        ),
        StdTrait::Hash => {
            let fields = join(" ", &|field| {
                format!("{path}::hash(&self.{field}, hasher);")
            });
            write_hash(&fields, std)
        }
        // 最初に見つかった、等しくないフィールドで決まる
        StdTrait::Eq => {
            let body = join(" ", &|field| {
                format!("if !{path}::eq(&self.{field}, &other.{field}) {{ return false; }}")
            });
            format!("fn eq(&self, other: &Self) -> bool {{ {body} true }}")
        }
        StdTrait::Ord => {
            let body = join(" ", &|field| {
                format!(
                    "let order = {path}::cmp(&self.{field}, &other.{field}); if order as i32 != 1 {{ return order; }}"
                )
            });
            format!(
                "fn cmp(&self, other: &Self) -> {std}::cmp::Ordering {{ {body} {std}::cmp::Ordering::Equal }}"
            )
        }
        StdTrait::ToJson => {
            let object = write_object(fields, &|_, field| format!("&self.{field}"), std);
            format!("fn to_json(&self) -> {std}::json::Value {{ {object} }}")
        }
        StdTrait::FromJson => write_from_json(
            &format!(
                "let mut fields = value.into_object()?; {std}::result::Result::Ok(Self {{ {} }})",
                write_taken(fields)
            ),
            std,
        ),
        _ => unreachable!("cannot derive `{path}`"),
    }
}

/// フィールドのある`enum`の場合。値ごとに、全てのフィールドに同じことをする
fn write_variants_body(variants: &[Variant], of_trait: StdTrait, path: &str, std: &str) -> String {
    // `E::A(x0, x1)`のような、値かパターン
    let write_value = |variant: &Variant, write_field: &dyn Fn(usize) -> String| {
        let name = &variant.name;
        match variant.delimiter {
            None => format!("Self::{name}"),
            Some(Delimiter::Brace) => {
                let names = variant
                    .fields
                    .iter()
                    .map(|field| field.borrow().name.clone());
                let names = names.collect::<Vec<_>>();
                let fields = write_named_fields(names.iter(), &|i, _| write_field(i));
                format!("Self::{name} {{ {fields} }}")
            }
            Some(_) => {
                let fields = (0..variant.fields.len()).map(write_field);
                format!("Self::{name}({})", fields.collect::<Vec<_>>().join(", "))
            }
        }
    };
    let write_match = |value: &str, write_arm: &dyn Fn(usize, &Variant) -> String| {
        let arms = variants
            .iter()
            .enumerate()
            .map(|(i, variant)| write_arm(i, variant))
            .collect::<Vec<_>>()
            .join(", ");
        format!("match {value} {{ {arms} }}")
    };
    // 2つの値が同じ種類の場合だけ、`write_field`で、フィールドを順番に比べる
    let write_comparison = |write_field: &dyn Fn(usize) -> String, equal: &str, other: &str| {
        write_match("self", &|_, variant| {
            let fields = (0..variant.fields.len())
                .map(write_field)
                .collect::<String>();
            let rest = if variants.len() == 1 {
                String::new()
            } else {
                format!(", _ => {other}")
            };
            let [left, right] =
                ["_left", "_right"].map(|name| write_value(variant, &|i| format!("{name}{i}")));
            format!("{left} => match other {{ {right} => {{ {fields} {equal} }}{rest} }}")
        })
    };
    match of_trait {
        StdTrait::Copy => String::new(),
        StdTrait::Clone => {
            let body = write_match("self", &|_, variant| {
                format!(
                    "{} => {}",
                    write_value(variant, &|i| format!("_field{i}")),
                    write_value(variant, &|i| format!("{path}::clone(_field{i})"))
                )
            });
            format!("fn clone(&self) -> Self {{ {body} }}")
        }
        StdTrait::Debug => {
            let body = write_match("self", &|_, variant| {
                let name = &variant.name;
                let body = match variant.delimiter {
                    None => format!("f.write_str(\"{name}\");"),
                    Some(Delimiter::Brace) => {
                        let names = field_names(variant).into_iter().enumerate();
                        let fields =
                            names.map(|(i, field)| format!("f.field(\"{field}\", _field{i}); "));
                        write_group("struct", name, &fields.collect::<String>())
                    }
                    Some(_) => {
                        let items =
                            (0..variant.fields.len()).map(|i| format!("f.item(_field{i}); "));
                        write_group("tuple", name, &items.collect::<String>())
                    }
                };
                let pattern = write_value(variant, &|i| format!("_field{i}"));
                format!("{pattern} => {{ {body} }}")
            });
            write_fmt(&body, std)
        }
        StdTrait::Default => format!(
            "fn default() -> Self {{ Self::{} }}",
            variants
                .iter()
                .find(|variant| variant.is_default)
                .unwrap()
                .name
        ),
        StdTrait::Eq => {
            let body = write_comparison(
                &|i| format!("if !{path}::eq(_left{i}, _right{i}) {{ return false; }} "),
                "true",
                "false",
            );
            format!("fn eq(&self, other: &Self) -> bool {{ {body} }}")
        }
        StdTrait::Hash => {
            let body = write_match("self", &|index, variant| {
                let fields = (0..variant.fields.len())
                    .map(|i| format!("{path}::hash(_field{i}, hasher); "))
                    .collect::<String>();
                let pattern = write_value(variant, &|i| format!("_field{i}"));
                format!("{pattern} => {{ hasher.write_i32({index}); {fields}}}")
            });
            write_hash(&body, std)
        }
        StdTrait::Ord => {
            // 種類が違う場合は、宣言した順番で決まる
            let write_index = |value: &str| {
                write_match(value, &|index, variant| {
                    format!("{} => {index}", write_value(variant, &|_| "_".to_string()))
                })
            };
            let equal = format!("{std}::cmp::Ordering::Equal");
            let fields = write_comparison(
                &|i| {
                    format!(
                        "let order = {path}::cmp(_left{i}, _right{i}); if order as i32 != 1 {{ return order; }} "
                    )
                },
                &equal,
                &equal,
            );
            let body = format!(
                "let left: i32 = {}; let right: i32 = {}; if left != right {{ return {path}::cmp(&left, &right); }} {fields}",
                write_index("self"),
                write_index("other")
            );
            format!("fn cmp(&self, other: &Self) -> {std}::cmp::Ordering {{ {body} }}")
        }
        StdTrait::ToJson => {
            let body = write_match("self", &|_, variant| {
                let count = variant.fields.len();
                let payload = match variant.delimiter {
                    None => None,
                    Some(Delimiter::Brace) => {
                        let write = |i: usize, _: &str| format!("_field{i}");
                        Some(write_object(&field_names(variant), &write, std))
                    }
                    Some(_) if count == 1 => Some(format!("{path}::to_json(_field0)")),
                    Some(_) => {
                        let items = (0..count).map(|i| format!("{path}::to_json(_field{i})"));
                        let items = items.collect::<Vec<_>>().join(", ");
                        Some(format!("{std}::json::derive::array([{items}])"))
                    }
                };
                format!(
                    "{} => {}",
                    write_value(variant, &|i| format!("_field{i}")),
                    write_variant(&variant.name, payload.as_deref(), std)
                )
            });
            format!("fn to_json(&self) -> {std}::json::Value {{ {body} }}")
        }
        StdTrait::FromJson => write_variants_from_json(
            variants.iter().map(|variant| {
                let name = &variant.name;
                let count = variant.fields.len();
                let body = match variant.delimiter {
                    None => format!("variant.end()?; Self::{name}"),
                    Some(Delimiter::Brace) => format!(
                        "let mut fields = variant.fields()?; Self::{name} {{ {} }}",
                        write_taken(&field_names(variant))
                    ),
                    Some(_) if count == 1 => format!("Self::{name}(variant.value()?)"),
                    Some(_) => format!(
                        "let mut items = variant.elements({count})?; Self::{name}({})",
                        vec!["items.next()?"; count].join(", ")
                    ),
                };
                (name, body)
            }),
            std,
        ),
        _ => unreachable!("cannot derive `{path}`"),
    }
}

/// `names`は全ての値の名前で、`default`は、`#[default]`を付けた値の名前
fn write_enum_body(
    names: &[String],
    default: Option<&str>,
    of_trait: StdTrait,
    path: &str,
    std: &str,
) -> String {
    match of_trait {
        StdTrait::Copy => String::new(),
        StdTrait::Clone => "fn clone(&self) -> Self { *self }".to_string(),
        StdTrait::Debug => {
            let arms = names
                .iter()
                .map(|name| format!("Self::{name} => f.write_str(\"{name}\")"));
            let arms = arms.collect::<Vec<_>>().join(", ");
            write_fmt(&format!("match *self {{ {arms} }}"), std)
        }
        StdTrait::Default => format!("fn default() -> Self {{ Self::{} }}", default.unwrap()),
        StdTrait::Eq => {
            "fn eq(&self, other: &Self) -> bool { *self as i32 == *other as i32 }".to_string()
        }
        StdTrait::Hash => write_hash("hasher.write_i32(*self as i32);", std),
        StdTrait::Ord => format!(
            "fn cmp(&self, other: &Self) -> {std}::cmp::Ordering {{ {path}::cmp(&(*self as i32), &(*other as i32)) }}"
        ),
        StdTrait::ToJson => {
            let arms = names
                .iter()
                .map(|name| format!("Self::{name} => {}", write_variant(name, None, std)));
            let arms = arms.collect::<Vec<_>>().join(", ");
            format!("fn to_json(&self) -> {std}::json::Value {{ match *self {{ {arms} }} }}")
        }
        StdTrait::FromJson => write_variants_from_json(
            names
                .iter()
                .map(|name| (name, format!("variant.end()?; Self::{name}"))),
            std,
        ),
        _ => unreachable!("cannot derive `{path}`"),
    }
}

/// `{ }`の中に書いたフィールドの名前
fn field_names(variant: &Variant) -> Vec<String> {
    let names = variant
        .fields
        .iter()
        .map(|field| field.borrow().name.clone());
    names.collect()
}

/// `Debug`の`fmt`
fn write_fmt(body: &str, std: &str) -> String {
    format!("fn fmt(&self, f: &mut {std}::fmt::Formatter) {{ {body} }}")
}

/// `Hash`の`hash`
fn write_hash(body: &str, std: &str) -> String {
    format!("fn hash(&self, hasher: &mut {std}::hash::Hasher) {{ {body} }}")
}

/// 構造体か、フィールドのある`enum`の値を書く文。`kind`は、`struct`か`tuple`
fn write_group(kind: &str, name: &str, fields: &str) -> String {
    format!("f.begin_{kind}(\"{name}\"); {fields}f.end();")
}

/// JSONのオブジェクトを作る式。フィールドの参照は、`write`で書く
fn write_object(names: &[String], write: &dyn Fn(usize, &str) -> String, std: &str) -> String {
    let inserts = names.iter().enumerate().map(|(i, name)| {
        let value = write(i, name);
        format!("object.insert(\"{name}\", {std}::json::ToJson::to_json({value})); ")
    });
    format!(
        "{{ let mut object = {std}::json::Object::new(); {}{std}::json::Value::Object(object) }}",
        inserts.collect::<String>()
    )
}

/// `write_named_fields`の、JSONのオブジェクト`fields`から取り出した値
fn write_taken(names: &[String]) -> String {
    write_named_fields(names.iter(), &|_, name| format!("fields.take(\"{name}\")?"))
}

/// `enum`の値を表すJSON。フィールドがある場合は、`{"名前": payload}`にする
fn write_variant(name: &str, payload: Option<&str>, std: &str) -> String {
    match payload {
        None => format!("{std}::json::Value::String(\"{name}\")"),
        Some(payload) => format!("{std}::json::derive::variant(\"{name}\", {payload})"),
    }
}

/// `enum`の`from_json`。`variants`は、名前と、残りの値`variant`から変換するコード
fn write_variants_from_json<'n>(
    variants: impl Iterator<Item = (&'n String, String)> + Clone,
    std: &str,
) -> String {
    let arms = variants
        .clone()
        .map(|(name, body)| format!("\"{name}\" => {{ {body} }} "));
    let names = variants.map(|(name, _)| format!("`{name}`"));
    let body = format!(
        "let variant = {std}::json::derive::Variant::new(value)?; {std}::result::Result::Ok(match variant.name() {{ {} _ => return {std}::result::Result::Err(variant.unknown(\"{}\")) }})",
        arms.collect::<String>(),
        names.collect::<Vec<_>>().join(", ")
    );
    write_from_json(&body, std)
}

fn write_from_json(body: &str, std: &str) -> String {
    format!(
        "fn from_json(value: {std}::json::Value) -> {std}::result::Result<Self, {std}::json::Error> {{ {body} }}"
    )
}
