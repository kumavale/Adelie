//! 名前が指すものの、説明と、宣言した場所

use crate::error::Place;
use crate::lsp::declaration::{Description, Files};
use crate::program::Program;
use crate::program::callee::{Callee, Variadic};
use crate::program::class::{Class, LangType};
use crate::program::function::{Function, FunctionId};
use crate::program::names::Symbol;
use crate::program::object::{Object, ObjectKind};
use crate::program::resolve::{Def, NameKind};
use crate::program::traits::suggest::with_literal_types;
use crate::program::types::{Type, TypeArgs};
use crate::source::Source;
use crate::standard;
use crate::syntax::ast::{BUILTINS, Path as ItemPath};
use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

/// 表示する、同じ名前の.NETの関数の数の上限
const MAX_OVERLOADS: usize = 10;

/// 見つけた定義。場所は、まだ変換していない
pub struct Found {
    pub place: Option<Place>,
    pub description: Description,
    pub is_field: bool,
    pub is_variable: bool,
}

impl Found {
    fn new(place: Option<Place>, description: Description) -> Self {
        Found {
            place,
            description,
            is_field: false,
            is_variable: false,
        }
    }
}

pub struct Describer<'p, 's> {
    pub program: &'p Program<'s>,
    pub files: Files<'s>,
    /// `enum`の値を作る関数も含む、全ての関数
    pub functions: HashMap<FunctionId, Rc<Function<'s>>>,
    pub classes: Vec<Rc<RefCell<Class<'s>>>>,
}

impl<'p, 's> Describer<'p, 's> {
    /// `sources`は、プログラムと、それが使うライブラリの最初のファイルと、その最も外側のモジュールのパス
    pub fn new(
        program: &'p Program<'s>,
        sources: impl IntoIterator<Item = (&'s Source, Vec<String>)>,
    ) -> Self {
        let mut functions = HashMap::new();
        for func in program.functions() {
            functions.insert(FunctionId::new(&func), func);
        }
        let classes = program.classes();
        for cl in &classes {
            for variant in cl.borrow().variants.iter().flatten() {
                let func = Rc::clone(&variant.constructor);
                functions.insert(FunctionId::new(&func), func);
            }
        }
        Describer {
            program,
            files: Files::new(sources),
            functions,
            classes,
        }
    }

    /// 同じ場所に記録したものが指すもの。最後の1つと、それが変数とフィールドの場合は、もう一方も返す
    pub fn resolve(&self, symbols: &[&Symbol]) -> Vec<Found> {
        // マクロや`#[derive(..)]`から作った式と混ざらないようにする
        let is_fixed = |symbol: &&&Symbol| matches!(symbol, Symbol::Macro(_) | Symbol::Derive(_));
        if let Some(symbol) = symbols.iter().find(is_fixed) {
            return self.find(symbol).into_iter().collect();
        }
        let mut found: Vec<Found> = vec![];
        for symbol in symbols {
            if let Some(new) = self.find(symbol) {
                found.retain(|old| {
                    old.is_variable && new.is_field || old.is_field && new.is_variable
                });
                found.push(new);
            }
        }
        found
    }

    /// `impl`に書かずに、`Self::Item`として使った関連型の場合は、継承元のトレイトの宣言の場所。
    /// 他の場合は`place`
    fn origin_of_implied(&self, place: &Place) -> Option<Place> {
        for im in self.program.trait_impls.iter() {
            for item in im.assoc.iter().filter(|item| item.is_implied) {
                let used = item.name_place()?;
                if used.bytes == place.bytes && used.file.path == place.file.path {
                    let tr = self.program.find_trait(&im.of_trait.get_type())?;
                    let origin = tr.assoc.iter().find(|other| other.name == item.name)?;
                    return origin.name_place();
                }
            }
        }
        Some(place.clone())
    }

    pub fn find(&self, symbol: &Symbol) -> Option<Found> {
        match symbol {
            Symbol::Object(obj) => self.of_object(&obj.borrow()),
            Symbol::TypeParam(place) => {
                let description = self.files.get(&place.file.path)?.type_param(&place.bytes)?;
                Some(Found::new(Some(place.clone()), description))
            }
            Symbol::Path { path, len, kind } => {
                let is_whole = *len == path.segments.len();
                let path = ItemPath {
                    segments: path.segments.get(..*len)?.to_vec(),
                    generics: (path.generics.iter().filter(|(i, _)| i < len).cloned()).collect(),
                    ..ItemPath::clone(path)
                };
                let kinds = match kind {
                    Some(kind) => &[*kind][..],
                    None if is_whole => &[NameKind::Value, NameKind::Type],
                    None => &[NameKind::Type],
                };
                let mut defs =
                    (kinds.iter()).filter_map(|kind| self.program.find_def(&path, *kind).ok());
                match defs.next()? {
                    Def::LangFn(lang) => self.of_lang(lang, path.name()),
                    def => self.of_def(&def),
                }
            }
            Symbol::Call(callee) => self.of_callee(callee.borrow().as_ref()?),
            Symbol::Method {
                receiver,
                name,
                callee,
            } => {
                let file = match receiver.get_type().auto_deref() {
                    Type::Vec(_) => Some(standard::VEC_FILE),
                    Type::Array(..) => Some(standard::ARRAY_FILE),
                    _ => None,
                };
                if let Some(found) = file.and_then(|file| self.of_builtin(file, name)) {
                    return Some(found);
                }
                let callee = callee.borrow();
                let callee = callee.as_ref()?;
                if callee.function.is_some() || callee.name == *name {
                    return self.of_callee(callee);
                }
                let value = callee.params.last().unwrap_or(&callee.rettype);
                described(owner_of(callee), format!("{name}: {}", value.get_type()))
            }
            Symbol::AssocItem(place) => self.of_item(&self.origin_of_implied(place)?),
            Symbol::AssocType(of_trait, name) => {
                let tr = self.program.find_trait(of_trait)?;
                let item = tr.assoc.iter().find(|item| item.name == *name)?;
                self.of_item(&item.name_place()?)
            }
            Symbol::Param(id, name) => {
                let params = self.functions.get(id)?.params();
                let param = params.iter().find(|param| param.borrow().name == *name)?;
                self.of_object(&param.borrow())
            }
            Symbol::Macro(builtin) => {
                let (name, _) = BUILTINS.iter().find(|(_, other)| other == builtin)?;
                self.of_builtin(standard::BUILTIN_FILE, name)
            }
            Symbol::Derive(of_trait) => {
                let tr = self.program.find_trait(&of_trait.ty())?;
                self.of_item(tr.declared_at.as_ref()?)
            }
        }
    }

    /// 型や関数などの宣言がある場所`place`
    pub fn of_item(&self, place: &Place) -> Option<Found> {
        let description = self.files.get(&place.file.path)?.item(&place.bytes)?;
        Some(Found::new(Some(place.clone()), description))
    }

    pub fn of_variant(&self, place: &Place) -> Option<Found> {
        let description = self.files.get(&place.file.path)?.variant(&place.bytes)?;
        Some(Found::new(Some(place.clone()), description))
    }

    /// `#[builtin]`で宣言した関数
    pub fn of_builtin(&self, file: &str, name: &str) -> Option<Found> {
        self.of_item(&self.files.find_builtin(file, name)?)
    }

    pub fn of_lang(&self, lang: LangType, name: &str) -> Option<Found> {
        let file = match lang {
            LangType::Box => standard::BOX_FILE,
            LangType::Shared => standard::SHARED_FILE,
            LangType::Vec => standard::VEC_FILE,
        };
        self.of_builtin(file, name)
    }

    pub fn of_object(&self, obj: &Object) -> Option<Found> {
        let declared_at = obj.declared_at.as_ref();
        let file = declared_at.and_then(|place| self.files.get(&place.file.path));
        let ty = with_literal_types(&obj.ty.get_type().to_string());
        let name = &obj.name;
        let (code, is_field) = match obj.kind {
            ObjectKind::Field => (format!("{name}: {ty}"), true),
            ObjectKind::Param => (format!("{name}: {ty}"), false),
            ObjectKind::Local if obj.mutable => (format!("let mut {name}: {ty}"), false),
            ObjectKind::Local => (format!("let {name}: {ty}"), false),
        };
        let description = if is_field
            && let Some(file) = file
            && let Some(place) = declared_at
        {
            file.field(&place.bytes, &code)?
        } else {
            Description::new(String::new(), code)
        };
        Some(Found {
            is_field,
            is_variable: !is_field,
            ..Found::new(declared_at.cloned(), description)
        })
    }

    pub fn of_def(&self, def: &Def<'s>) -> Option<Found> {
        match def {
            Def::Module(module) => {
                let module = module.borrow();
                let place = module.declared_at.as_ref()?;
                let description = self.files.get(&place.file.path)?.module(&place.bytes)?;
                Some(Found::new(Some(place.clone()), description))
            }
            Def::Class(cl) => self.of_item(cl.borrow().declared_at.as_ref()?),
            Def::Enum(ed) => match &ed.declared_at {
                Some(place) => self.of_item(place),
                None => described(String::new(), format!("enum {}", full_name(&ed.ty()))),
            },
            Def::Fn(func) | Def::AssociatedFn(_, func) | Def::TraitFn(_, func, _) => {
                self.of_function(func)
            }
            Def::Variant(ed, value) => match &value.declared_at {
                Some(place) => self.of_variant(place),
                None => described(
                    format!("enum {}", full_name(&ed.ty())),
                    format!("{} = {}", value.name, value.value),
                ),
            },
            Def::Constructor(cl, index) => {
                let cl = cl.borrow();
                match cl.newtype {
                    Some(_) => self.of_item(cl.declared_at.as_ref()?),
                    None => self.of_variant(&Place::of(cl.variant(*index).constructor.token)?),
                }
            }
            Def::Namespace(name) => described(
                String::new(),
                format!("namespace {}", name.replace('.', "::")),
            ),
            Def::LibraryType(types) => described(
                String::new(),
                format!("{} {}", def.kind_name(), full_name(&types[0])),
            ),
            Def::LangFn(_) => None,
            Def::LibraryFn(owner, name) => {
                let library = self.program.library().ok()?;
                let functions = library.find_functions(owner, name).ok()?;
                let functions = functions
                    .iter()
                    .take(MAX_OVERLOADS)
                    .map(describe_library_fn);
                let functions = functions.collect::<Vec<_>>().join("\n");
                described(full_name(owner), functions)
            }
            Def::StaticField(field) => {
                let (owner, ty) = (full_name(&field.owner), field.ty.get_type());
                described(owner, format!("{}: {ty}", field.name))
            }
            Def::Trait(tr) => self.of_item(tr.declared_at.as_ref()?),
            Def::Alias(alias) => self.of_item(&Place::of(alias.token)?),
        }
    }

    pub fn of_function(&self, func: &Function<'s>) -> Option<Found> {
        let place = Place::of(func.token)?;
        let mut found = match self.files.get(&place.file.path)?.item(&place.bytes) {
            Some(description) => Found::new(Some(place), description),
            None => self.of_variant(&place)?,
        };
        // 値をコピーする関数は、標準ライブラリの中だけで使う名前なので、元の関数として表示する
        if let Some(copied) = self.program.find_copied_method(func) {
            let own = found.description.declaration;
            let (_, params) = own.split_once(&func.name)?;
            found = self.of_function(&copied)?;
            found.description.declaration = format!("pub fn {}{params}", copied.name);
        }
        // `impl`の関数に説明がない場合は、トレイトの関数の説明を使う
        if found.description.docs.is_empty()
            && let Some((_, of_trait)) = self.program.find_implemented(func)
            && let Some(of_trait) = self.of_function(&of_trait)
        {
            found.description.docs = of_trait.description.docs;
        }
        Some(found)
    }

    pub fn of_callee(&self, callee: &Callee) -> Option<Found> {
        if let Some(lang) = callee.lang {
            return self.of_lang(lang, &callee.name);
        }
        if let Some(id) = callee.function {
            let func = self.functions.get(&id)?;
            let of_impl = self.find_implementation(callee, func);
            return of_impl.or_else(|| self.of_function(func));
        }
        described(owner_of(callee), describe_library_fn(callee))
    }

    /// トレイトの関数`func`を呼び出す場合に、実際に使う`impl`の関数。型引数の型の場合など、決まらない場合は`None`
    fn find_implementation(&self, callee: &Callee, func: &Function) -> Option<Found> {
        let of_trait = callee.of_trait.as_ref()?;
        let self_ty = callee.type_args.first()?.get_type();
        let args = TypeArgs {
            of_type: &[],
            of_method: &callee.type_args,
        };
        let of_trait = of_trait.substitute(args);
        let found = self.program.find_witness(&self_ty, &of_trait).ok()?;
        let im = self.program.find_impl_of(&found.witness)?;
        let func = im.functions.iter().find(|other| other.name == func.name)?;
        (!im.is_derived).then(|| self.of_function(func))?
    }
}

/// 場所のない定義
pub fn described(owner: String, declaration: String) -> Option<Found> {
    let [owner, declaration] = [owner, declaration].map(|text| with_literal_types(&text));
    Some(Found::new(None, Description::new(owner, declaration)))
}

/// .NETの型の、名前空間を含む名前
fn full_name(ty: &Type) -> String {
    // 値を所有しない型は、`Shared<..>`と表示される
    let inner = ty.clone().into_shared();
    let ty = ty.clone().into_owned();
    match &inner {
        Type::Class(_, _, path, ..) | Type::Enum(_, path, _) if !path.is_empty() => {
            format!("{}::{ty}", path.join("::"))
        }
        _ => ty.to_string(),
    }
}

pub fn owner_of(callee: &Callee) -> String {
    callee.owner.as_ref().map(full_name).unwrap_or_default()
}

/// .NETの関数の宣言
fn describe_library_fn(callee: &Callee) -> String {
    let count = callee.params.len();
    let params = callee.params.iter().enumerate().map(|(i, ty)| {
        let decl = callee.decls.get(i);
        let name = decl.and_then(|decl| decl.name.as_deref());
        let name = name.map_or(String::new(), |name| format!("{name}: "));
        let ty = match ty.get_type() {
            Type::ForeignArray(ty) if callee.variadic != Variadic::No && i + 1 == count => {
                format!("...{}", ty.get_type())
            }
            ty => ty.to_string(),
        };
        let is_optional = decl.is_some_and(|decl| decl.default.is_some());
        format!("{name}{ty}{}", if is_optional { " = .." } else { "" })
    });
    let receiver = (!callee.is_static && !callee.is_ctor).then(|| "&self".to_string());
    let params = receiver
        .into_iter()
        .chain(params)
        .collect::<Vec<_>>()
        .join(", ");
    let rettype = match callee.result_type().get_type() {
        Type::Unit => String::new(),
        ty => format!(" -> {ty}"),
    };
    let owner = owner_of(callee);
    let name = match owner.rsplit("::").next() {
        Some(name) if callee.is_ctor => name.split('<').next().unwrap_or(name),
        _ => &callee.name,
    };
    format!("fn {name}({params}){rettype}")
}
