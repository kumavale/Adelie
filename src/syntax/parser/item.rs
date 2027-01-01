//! モジュール、`use`、`extern`、型の宣言

use crate::dotnet::assembly::{assembly_name, is_std_name, is_valid_assembly_name};
use crate::error::{
    Code, Location, Place, duplicate_name, expected_comma_or, expected_token, report_error,
};
use crate::network::is_network_path;
use crate::program::class::{Class, ClassKind, EnumDef, Variant};
use crate::program::dll::{Dll, DllOrigin};
use crate::program::function::Function;
use crate::program::namespace::{FOREIGN_MODULE, Import, Visibility};
use crate::program::object::{EnumObject, Object, ObjectKind};
use crate::program::resolve::suggest::NameUse;
use crate::program::types::{MUT_REF_USAGE, RRType};
use crate::source::Source;
use crate::syntax::item::{Attribute, Item, ItemKind, Module};
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::attribute::parse_public_key_token;
use crate::syntax::parser::pattern::Variable;
use crate::syntax::parser::{DerivedClass, Link, Parser};
use crate::syntax::repair::is_item_start;
use crate::syntax::token::{Delimiter, LiteralKind, TokenKind};
use std::cell::RefCell;
use std::rc::Rc;

/// `struct Meters(f64);`の値を作る関数の、ILでの名前。`impl`の関数と同じ名前にならない
const NEWTYPE_CONSTRUCTOR: &str = "<new>";

impl<'a> Parser<'a> {
    pub(super) fn parse_item_mod(&mut self) -> ItemKind<'a> {
        let name_idx = self.idx;
        let name = self.expect_ident();
        if !self.is_cursor(name_idx) {
            self.note_type_name(&name, name_idx);
        }
        let mut declared_at = Place::of(&self.tokens[name_idx..=name_idx]);
        self.current_mod.push(name.to_string());
        let items = if !self.eat(TokenKind::Semi) {
            self.parse_braced_items()
        } else if let Some(source) = self.source.modules.get(&name_idx) {
            declared_at = Some(source.start());
            self.parse_source(source)
        } else {
            vec![]
        };
        self.current_mod.pop();
        ItemKind::Mod(Module {
            name,
            items,
            declared_at,
        })
    }

    pub(super) fn parse_source(&mut self, source: &'a Source) -> Vec<Item<'a>> {
        let outer_source = std::mem::replace(&mut self.source, source);
        let outer_tokens = std::mem::replace(&mut self.tokens, &source.tokens);
        let outer_idx = std::mem::replace(&mut self.idx, 0);
        let items = self.parse_items();
        self.source = outer_source;
        self.tokens = outer_tokens;
        self.idx = outer_idx;
        items
    }

    pub(super) fn parse_items(&mut self) -> Vec<Item<'a>> {
        let mut items = vec![];
        loop {
            match self.parse_item_with_attrs() {
                Some(item) => items.push(item),
                // 誤りがある場合は、その後ろの項目も読む
                None if self.is_tolerant && self.skip_to(is_item_start) => (),
                None => return items,
            }
        }
    }

    /// 同じ`{ }`の中にある、次の`is_start`が成り立つトークンまで読み飛ばす。ない場合は`false`
    pub(super) fn skip_to(&mut self, is_start: impl Fn(&TokenKind) -> bool) -> bool {
        let close = TokenKind::CloseDelim(Delimiter::Brace);
        while !self.is_eof() && !self.check(close.clone()) {
            let kind = self.token_kind();
            self.bump();
            if let TokenKind::OpenDelim(delimiter) = kind {
                self.close_delimiter(*delimiter);
            }
            if is_start(self.token_kind()) {
                return true;
            }
        }
        false
    }

    /// `{` Item * `}`
    fn parse_braced_items(&mut self) -> Vec<Item<'a>> {
        self.expect(TokenKind::OpenDelim(Delimiter::Brace));
        let items = self.nested(Self::parse_items);
        self.expect(TokenKind::CloseDelim(Delimiter::Brace));
        items
    }

    pub(super) fn parse_item_use(&mut self, vis: &Visibility) {
        let err_count = self.errors.borrow().err_count();
        self.parse_use_tree(vis, vec![], vec![]);
        if self.errors.borrow().err_count() == err_count {
            self.expect(TokenKind::Semi);
            return;
        }
        // 同じ原因のエラーが続くので、`;`まで読み飛ばす
        while !self.is_eof() && !self.eat(TokenKind::Semi) {
            self.bump();
        }
    }

    /// `segments`は、外側の`{`より前にあるパスで、`written`は、その最後の部分のトークンの位置
    fn parse_use_tree(
        &mut self,
        vis: &Visibility,
        mut segments: Vec<String>,
        mut written: Vec<usize>,
    ) {
        let begin = self.idx;
        // `use a::{self};`は、`a`を取り込む
        let is_self = !segments.is_empty() && self.eat_keyword(Keyword::SelfLower);
        loop {
            if is_self {
                break;
            }
            if self.eat(TokenKind::OpenDelim(Delimiter::Brace)) {
                while !self.eat_close(Delimiter::Brace) {
                    self.nested(|this| {
                        this.parse_use_tree(vis, segments.clone(), written.clone());
                    });
                    if !self.eat(TokenKind::Comma)
                        && !self.check(TokenKind::CloseDelim(Delimiter::Brace))
                    {
                        expected_comma_or(self.here(), TokenKind::CloseDelim(Delimiter::Brace));
                        self.close_delimiter(Delimiter::Brace);
                        break;
                    }
                }
                return;
            }
            if !segments.is_empty() && self.eat(TokenKind::Star) {
                self.note_path(&self.path(segments.clone()), &written, NameUse::Type);
                self.push_import(vis, segments, None, false, begin);
                return;
            }
            let segment = self.expect_segment(&segments);
            if segment.is_empty() {
                return;
            }
            segments.push(segment);
            written.push(self.idx - 1);
            if !self.eat(TokenKind::PathSep) {
                break;
            }
        }
        let path = self.path(segments.clone());
        self.note_path(&path, &written, NameUse::Import);
        if is_self {
            self.note_path(&path, &[self.idx - 1], NameUse::Type);
        }
        let name = if self.eat_keyword(Keyword::As) {
            // トレイトのメソッドだけを使う場合は、名前を付けずに取り込める
            if self.eat(TokenKind::Underscore) {
                "_".to_string()
            } else {
                if !self.is_cursor(self.idx) {
                    self.note_path(&path, &[self.idx], NameUse::Import);
                }
                self.expect_ident()
            }
        } else {
            segments.last().unwrap().clone()
        };
        if matches!(name.as_str(), "crate" | "self" | "super") {
            let path = segments.join("::");
            report_error(
                self.at(begin..self.idx),
                Code::UnresolvedPath,
                &format!("`{path}` must be imported with a name: `use {path} as name;`"),
            );
            return;
        }
        self.push_import(vis, segments, Some(name), is_self, begin);
    }

    pub(super) fn push_import(
        &mut self,
        vis: &Visibility,
        segments: Vec<String>,
        name: Option<String>,
        is_self: bool,
        begin: usize,
    ) {
        let path = self.path(segments);
        self.imports.push(Import {
            path,
            name,
            is_self,
            vis: vis.clone(),
            token: &self.tokens[begin..self.idx],
        });
    }

    pub(super) fn parse_item_foreign_mod(&mut self, attrs: &[Attribute]) -> Vec<Item<'a>> {
        let begin = self.idx - 1;
        let at = self.at(begin..=begin + 1);
        let attr = attrs.iter().find(|attr| attr.find_item("link").is_some());
        let mut reference = attr
            .and_then(|attr| attr.find_value("name"))
            .filter(|name| name.ends_with(".dll"));
        match reference {
            None => report_error(at, Code::InvalidAssembly, "specify the `.dll` file"),
            Some(name) if is_network_path(name) => {
                report_error(
                    at,
                    Code::InvalidAssembly,
                    &format!("`{name}` is a file on the network"),
                );
                at.help("copy it next to the source file, and specify the relative path");
                reference = None;
            }
            Some(name) if !is_valid_assembly_name(assembly_name(name)) => {
                report_error(
                    at,
                    Code::InvalidAssembly,
                    &format!("invalid file name: `{name}`"),
                );
                reference = None;
            }
            Some(name) if is_std_name(assembly_name(name)) => {
                report_error(
                    at,
                    Code::InvalidAssembly,
                    &format!("the name of `{name}` is used by the compiler"),
                );
                reference = None;
            }
            Some(_) => (),
        }
        let token = attr.and_then(|attr| attr.find_value("publickeytoken"));
        let public_key_token = token.and_then(parse_public_key_token);
        if let Some(token) = token.filter(|_| public_key_token.is_none()) {
            report_error(
                at,
                Code::InvalidAttribute,
                &format!("invalid `publickeytoken`: `{token}`"),
            );
            at.help("write 16 hexadecimal digits, such as `B0 3F 5F 7F 11 D5 0A 3A`");
        }
        let link = reference.map(|name| name.to_string());
        // 指定が正しくない場合も、中で宣言した型は、.NETの型として扱う
        let assembly = reference.map_or("", |name| assembly_name(name));
        let reference = Dll::new(assembly, DllOrigin::Declared);

        let outer_reference = self.foreign_reference.replace(reference);
        let outer_is_foreign = std::mem::replace(&mut self.is_foreign, true);
        self.current_mod.push(FOREIGN_MODULE.to_string());
        let mut items = self.parse_braced_items();
        self.current_mod.pop();
        self.foreign_reference = outer_reference;
        self.is_foreign = outer_is_foreign;
        if let Some(name) = link {
            self.links.push(Link {
                name,
                layout: self.layout,
                public_key_token,
                is_empty: items.is_empty(),
                token: &self.tokens[begin..=begin + 1],
            });
        }

        items.retain(|item| {
            let is_supported = !matches!(item.kind, ItemKind::ForeignMod(_) | ItemKind::Trait(_));
            if !is_supported {
                report_error(
                    Location::new(&self.errors, &item.token[..1]),
                    Code::InvalidExtern,
                    "not supported in `extern` blocks",
                );
            }
            is_supported
        });
        items
    }

    /// 解析中のモジュールにある型の、ILでの場所。`extern`の中の場合は、.NETの名前空間になる
    pub(super) fn type_path(&self) -> Vec<String> {
        let begin = self
            .current_mod
            .iter()
            .rposition(|segment| segment == FOREIGN_MODULE)
            .map_or(0, |i| i + 1);
        self.current_mod[begin..].to_vec()
    }

    /// `name`という名前のフィールドの型
    fn parse_field_type(&mut self, name: &str) -> Option<RRType> {
        let begin = self.idx;
        let ty = self.any_type()?;
        if ty.get_type().is_mut_ref() {
            // .NETでは、`&mut T`を変数や引数以外に入れることができない
            let at = self.at(begin..self.idx);
            let message = format!("cannot store a `&mut` reference in the field `{name}`");
            report_error(at, Code::InvalidMutReference, &message);
            at.help(MUT_REF_USAGE);
        }
        Some(ty)
    }

    /// `enum`の値の、フィールドの宣言。開き括弧は、既に読んでいる
    fn parse_variant_fields(&mut self, delimiter: Delimiter) -> Vec<Variable> {
        let mut fields: Vec<Variable> = vec![];
        let open = self.idx - 1;
        while !self.eat_close(delimiter) {
            let name_idx = self.idx;
            let name = if delimiter == Delimiter::Brace {
                let name = self.expect_ident();
                if name.is_empty() {
                    self.close_delimiter(delimiter);
                    break;
                }
                if fields.iter().any(|field| field.borrow().name == name) {
                    duplicate_name(self.prev(), &name);
                }
                self.expect(TokenKind::Colon);
                name
            } else {
                fields.len().to_string()
            };
            let Some(ty) = self.parse_field_type(&name) else {
                self.close_delimiter(delimiter);
                break;
            };
            let mut field = Object::new(name, fields.len(), ObjectKind::Field, ty, false);
            if delimiter == Delimiter::Brace {
                field.declared_at = Place::of(&self.tokens[name_idx..=name_idx]);
            }
            fields.push(Rc::new(RefCell::new(field)));
            if !self.eat(TokenKind::Comma) && !self.check(TokenKind::CloseDelim(delimiter)) {
                expected_token(self.here(), TokenKind::CloseDelim(delimiter));
                self.close_delimiter(delimiter);
                break;
            }
        }
        self.check_param_count(open, fields.len(), "a variant", "fields");
        fields
    }

    pub(super) fn parse_item_enum(&mut self) -> ItemKind<'a> {
        let name_idx = self.idx;
        let name = self.expect_ident();
        let mut ed = EnumDef::new(
            name.clone(),
            self.type_path(),
            self.foreign_reference.clone(),
        );
        ed.declared_at = Place::of(&self.tokens[name_idx..=name_idx]);
        let mut cl = Class::new(
            ClassKind::Struct,
            name.clone(),
            self.type_path(),
            self.foreign_reference.clone(),
        );
        cl.declared_at = ed.declared_at.clone();
        cl.generics = self.parse_type_generics(&name, "an enum");
        self.expect(TokenKind::OpenDelim(Delimiter::Brace));
        let mut variants: Vec<Variant> = vec![];
        let mut value: i64 = 0;
        // `= 1`のように、値を指定した場所
        let mut explicit = None;
        let mut has_semi = false;
        while !self.eat_close(Delimiter::Brace) {
            let attr_idx = self.idx;
            let is_default = self.eat(TokenKind::Pound) && self.parse_default_attr();
            let name_idx = self.idx;
            let ident = self.expect_ident();
            if ident.is_empty() {
                self.close_delimiter(Delimiter::Brace);
                break;
            }
            if is_default && let Some(default) = ed.default.replace(ident.clone()) {
                report_error(
                    self.at(attr_idx..self.idx),
                    Code::InvalidAttribute,
                    &format!("`{default}` is already the default value of `{}`", ed.name),
                );
            }
            if ed.fields.iter().any(|field| field.name == ident) {
                duplicate_name(self.prev(), &ident);
            }

            let delimiter = [Delimiter::Parenthesis, Delimiter::Brace]
                .into_iter()
                .find(|delimiter| self.eat(TokenKind::OpenDelim(*delimiter)));
            let begin = self.idx;
            let fields = delimiter
                .map(|delimiter| self.parse_variant_fields(delimiter))
                .unwrap_or_default();
            let inner = if delimiter == Some(Delimiter::Parenthesis) && fields.len() == 1 {
                // `)`と、その前の`,`を除く
                let tokens = &self.tokens[begin..self.idx.saturating_sub(1).max(begin)];
                Some(match tokens {
                    [ty @ .., last] if last.kind == TokenKind::Comma => ty,
                    ty => ty,
                })
            } else {
                None
            };
            if is_default && delimiter.is_some() {
                report_error(
                    self.at(attr_idx..self.idx),
                    Code::InvalidAttribute,
                    "`#[default]` can be used only for a value without fields",
                );
                self.at(attr_idx..self.idx).help(&format!(
                    "implement the trait: `impl Default for {name} {{ .. }}`"
                ));
            }
            let mut constructor = Function::new(&ident, self.type_path(), false);
            constructor.rettype = RRType::new(cl.ty());
            constructor.token = &self.tokens[name_idx..=name_idx];
            for (i, field) in fields.iter().enumerate() {
                let field = field.borrow();
                constructor
                    .symbol_table
                    .borrow_mut()
                    .push(Object::new_param(
                        field.name.clone(),
                        i,
                        field.ty.clone(),
                        false,
                    ));
            }
            variants.push(Variant {
                name: ident.clone(),
                delimiter,
                fields,
                inner,
                constructor: Rc::new(constructor),
                is_default,
            });

            if self.check(TokenKind::Assign) {
                explicit = Some(self.idx);
            }
            if self.eat(TokenKind::Assign) {
                let begin = self.idx;
                let is_negative = self.eat(TokenKind::Minus);
                if let TokenKind::Literal(LiteralKind::Integer(number)) = self.token_kind() {
                    self.bump();
                    // enumの値は`int32`になる
                    let number = i64::try_from(*number).ok();
                    let number = number.map(|n| if is_negative { -n } else { n });
                    if let Some(number) = number.filter(|n| i32::try_from(*n).is_ok()) {
                        value = number;
                    } else {
                        report_error(
                            self.at(begin..self.idx),
                            Code::OutOfRange,
                            "literal out of range for `i32`",
                        );
                    }
                } else {
                    let message = format!("expected an integer, found `{}`", self.token_kind());
                    report_error(self.here(), Code::UnexpectedToken, &message);
                    self.close_delimiter(Delimiter::Brace);
                    break;
                }
            }

            if value > i32::MAX as i64 {
                let message = format!(
                    "enum discriminant overflowed: the value of `{ident}` does not fit in `i32`"
                );
                report_error(self.prev(), Code::OutOfRange, &message);
            } else if let Some(other) = ed.fields.iter().find(|field| field.value == value)
                && !self.is_foreign
            {
                let message = format!(
                    "the number of `{ident}` is `{value}`, which is already used by `{}`",
                    other.name
                );
                report_error(self.prev(), Code::DuplicateName, &message);
            }
            ed.fields.push(EnumObject {
                declared_at: Place::of(&self.tokens[name_idx..=name_idx]),
                ..EnumObject::new(ident, value)
            });
            value += 1;

            self.expect_field_separator(&mut has_semi);
        }
        self.type_params.clear();
        self.reject_assoc_types("an enum");
        if cl.generics.is_empty() && variants.iter().all(|variant| variant.delimiter.is_none()) {
            return ItemKind::Enum(ed);
        }
        if self.is_foreign {
            report_error(
                self.at(name_idx..=name_idx),
                Code::InvalidFieldDeclaration,
                "the values of a .NET enum cannot have fields",
            );
        } else if let Some(idx) = explicit {
            report_error(
                self.at(idx..=idx + 1),
                Code::InvalidFieldDeclaration,
                "a number cannot be specified for the values of an enum with fields",
            );
        }
        self.structs
            .push((cl.ty(), &self.tokens[name_idx..=name_idx]));
        cl.variants = Some(variants);
        ItemKind::Class(cl)
    }

    pub(super) fn parse_item_class(&mut self, kind: ClassKind) -> Class<'a> {
        if !self.is_foreign && matches!(kind, ClassKind::Class | ClassKind::NestedClass { .. }) {
            report_error(
                self.at(self.idx - 1..=self.idx),
                Code::InvalidExtern,
                "`class` must be inside an extern block",
            );
            self.at(self.idx - 1..=self.idx)
                .help("write `struct` to define your own type");
        }
        let name_idx = self.idx;
        let name = self.expect_ident();
        self.current_class.push(name.to_string());
        let mut cl = Class::new(
            kind.clone(),
            name,
            self.type_path(),
            self.foreign_reference.clone(),
        );
        cl.declared_at = Place::of(&self.tokens[name_idx..=name_idx]);
        cl.generics = self.parse_type_generics(&cl.name, "a struct");
        if !self.is_foreign {
            self.structs
                .push((cl.ty(), &self.tokens[name_idx..=name_idx]));
        }

        if self.eat(TokenKind::Colon) {
            let begin = self.idx - 1;
            let base = self.type_no_bounds();
            if self.is_foreign && kind != ClassKind::Struct {
                // クラスの継承
                self.derived_classes
                    .extend(base.clone().map(|base| DerivedClass {
                        ty: cl.ty(),
                        base,
                        name: &self.tokens[name_idx..=name_idx],
                    }));
                cl.base = base;
            } else {
                let at = self.at(begin..self.idx);
                report_error(
                    at,
                    Code::OtherLanguageSyntax,
                    "a struct cannot inherit from another type",
                );
                at.help("add a field of the type, or use a trait");
            }
        }

        let has_names = !self.eat(TokenKind::OpenDelim(Delimiter::Parenthesis));
        if self.check(TokenKind::Semi) {
            let at = self.here();
            expected_token(at, TokenKind::OpenDelim(Delimiter::Brace));
            at.help(&format!(
                "write `{{ }}` even if there are no fields: `struct {} {{}}`",
                cl.name
            ));
            self.bump();
            self.current_class.pop();
            return cl;
        }
        if has_names {
            self.expect(TokenKind::OpenDelim(Delimiter::Brace));
        } else {
            self.parse_newtype(&mut cl);
        }
        let (first_impl, first_type) = (self.impls.len(), self.named_types.len());
        let mut has_semi = false;
        while has_names && !self.eat_close(Delimiter::Brace) {
            if self.eat_keyword(Keyword::Class) {
                // nested class
                let name_idx = self.idx;
                let kind = ClassKind::NestedClass {
                    parent: cl.full_name(),
                    is_disposable: false,
                };
                let class = self.nested(|this| this.parse_item_class(kind));
                if !class.name.is_empty()
                    && cl.nested_class.iter().any(|other| other.name == class.name)
                {
                    duplicate_name(self.at(name_idx..=name_idx), &class.name);
                }
                cl.nested_class.push(class);
                self.eat(TokenKind::Comma);
            } else if (self.is_foreign || !cl.nested_class.is_empty())
                && self.eat_keyword(Keyword::Impl)
            {
                // impl of nested class
                self.parse_item_impl();
                self.eat(TokenKind::Comma);
            } else {
                // field
                if self.eat_other_field(&cl.name) {
                    continue;
                }
                let vis = self.parse_visibility();
                let name_idx = self.idx;
                let ident = self.expect_ident();
                if ident.is_empty() {
                    self.close_delimiter(Delimiter::Brace);
                    break;
                }

                self.expect(TokenKind::Colon);
                let ty = self.parse_field_type(&ident);

                if cl.field.contains(&ident) {
                    duplicate_name(self.prev(), &ident);
                }
                if let Some(ty) = ty {
                    let mut obj = Object::new(
                        ident,
                        cl.field.offset(ObjectKind::Field),
                        ObjectKind::Field,
                        ty,
                        false,
                    );
                    obj.vis = vis;
                    obj.declared_at = Place::of(&self.tokens[name_idx..=name_idx]);
                    cl.field.push(Rc::new(RefCell::new(obj)));
                }
                self.reject_field_value();
                self.expect_field_separator(&mut has_semi);
            }
        }
        self.qualify_nested(&cl, first_impl, first_type);
        self.current_class.pop();
        self.type_params.clear();
        self.reject_assoc_types("a struct");
        cl
    }

    /// `struct Meters(f64);`の、`(`より後ろ。フィールドの名前は、タプルと同じように`0`になる
    fn parse_newtype(&mut self, cl: &mut Class<'a>) {
        let delimiter = Delimiter::Parenthesis;
        let open = self.idx - 1;
        let name = 0.to_string();
        let mut fields = vec![];
        while !self.eat_close(delimiter) {
            if matches!(self.token_kind(), TokenKind::Identifier(_))
                && self.tokens[self.idx + 1].kind == TokenKind::Colon
            {
                let at = self.at(self.idx..self.idx + 2);
                report_error(
                    at,
                    Code::InvalidFieldDeclaration,
                    "a field in `( )` cannot have a name",
                );
                at.help(&format!(
                    "write the fields in `{{ }}` instead: `struct {} {{ {}: .. }}`",
                    cl.name,
                    self.token_kind()
                ));
                self.close_delimiter(delimiter);
                self.eat(TokenKind::Semi);
                return;
            }
            let vis = self.parse_newtype_visibility();
            let begin = self.idx;
            let Some(ty) = self.parse_field_type(&name) else {
                self.close_delimiter(delimiter);
                self.eat(TokenKind::Semi);
                return;
            };
            fields.push((vis, ty, &self.tokens[begin..self.idx]));
            if !self.eat(TokenKind::Comma) && !self.check(TokenKind::CloseDelim(delimiter)) {
                expected_token(self.here(), TokenKind::CloseDelim(delimiter));
                self.close_delimiter(delimiter);
                break;
            }
        }
        let end = self.idx;
        if !self.eat(TokenKind::Semi) {
            // 次の要素の始まりを読み飛ばさない
            expected_token(self.here(), TokenKind::Semi);
        }
        let at = self.at(open..end);
        if self.is_foreign {
            report_error(
                at,
                Code::InvalidFieldDeclaration,
                "the fields of a .NET struct must have names",
            );
            return;
        }
        if fields.len() != 1 {
            report_error(
                at,
                Code::InvalidFieldDeclaration,
                "the names of the fields can be omitted only if the struct has exactly one field",
            );
            at.help(&if fields.is_empty() {
                format!("write `{{ }}` instead: `struct {} {{}}`", cl.name)
            } else {
                "write the names of the fields: `struct Point { x: i32, y: i32 }`".to_string()
            });
            return;
        }
        let (vis, ty, inner) = fields.remove(0);
        let mut constructor = Function::new(NEWTYPE_CONSTRUCTOR, self.type_path(), false);
        constructor.rettype = RRType::new(cl.ty());
        constructor
            .symbol_table
            .borrow_mut()
            .push(Object::new_param(name.clone(), 0, ty.clone(), false));
        let mut field = Object::new(name, 0, ObjectKind::Field, ty, false);
        field.vis = vis;
        let field = Rc::new(RefCell::new(field));
        cl.field.push(Rc::clone(&field));
        cl.newtype = Some(Variant {
            name: cl.name.clone(),
            delimiter: Some(delimiter),
            fields: vec![field],
            inner: Some(inner),
            constructor: Rc::new(constructor),
            is_default: false,
        });
    }

    /// `struct Meters(pub f64);`の`pub`。`pub (i32, i32)`は、公開したタプルになる
    fn parse_newtype_visibility(&mut self) -> Visibility {
        let kind = |offset: usize| self.tokens.get(self.idx + offset).map(|token| &token.kind);
        let is_tuple = kind(1) == Some(&TokenKind::OpenDelim(Delimiter::Parenthesis))
            && match kind(2) {
                Some(TokenKind::Keyword(Keyword::In)) => false,
                Some(TokenKind::Keyword(Keyword::Crate | Keyword::SelfLower | Keyword::Super)) => {
                    kind(3) != Some(&TokenKind::CloseDelim(Delimiter::Parenthesis))
                }
                _ => true,
            };
        if is_tuple && self.eat_keyword(Keyword::Pub) {
            return Visibility::PUBLIC;
        }
        self.parse_visibility()
    }

    /// クラスの中では、入れ子のクラスを、外側のクラスの名前を付けずに書ける。
    /// `cl`の中にある、`first_impl`番目からの`impl`と`first_type`番目からの型のパスに、外側のクラスの名前を付ける
    fn qualify_nested(&mut self, cl: &Class<'a>, first_impl: usize, first_type: usize) {
        let impls = self.impls[first_impl..].iter_mut();
        let types = self.named_types[first_type..].iter_mut();
        impls
            .map(|(impl_item, _)| &mut impl_item.path)
            .chain(types.map(|named_type| &mut named_type.path))
            .filter(|path| {
                let is_nested = |class: &Class| class.name == path.segments[0];
                path.base.is_none() && cl.nested_class.iter().any(is_nested)
            })
            .for_each(|path| path.push_front(&cl.name));
    }
}
