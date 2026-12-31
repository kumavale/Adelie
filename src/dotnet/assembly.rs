//! .NETのアセンブリ(`.dll`)を探して読み込み、中にある型を名前から探せるようにする
//!
//! .NETのライブラリは、.NET SDKに含まれる参照用のアセンブリ(`packs/*.Ref`)から読む

use crate::dotnet::metadata::{AttributeCtors, Metadata, Method, Scope, TypeDef, TypeToken};
use crate::dotnet::{STD_NAME, io_error, nuget_packages};
use crate::error::{Code, Failure};
use crate::network::check_links;
use std::cell::OnceCell;
use std::collections::{BTreeSet, HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::{env, fs};

/// 対応している最も古い.NETのメジャーバージョン。サポートが終わった.NETには対応しない
pub const OLDEST_DOTNET: u32 = 10;
const INSTALL_SDK: &str =
    "install the .NET SDK 10.0 or later (https://dotnet.microsoft.com/download)";
const NETCORE: &str = "Microsoft.NETCore.App";
pub const WINDOWS_DESKTOP: &str = "Microsoft.WindowsDesktop.App";

/// 実行に必要なフレームワーク
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Framework {
    pub name: &'static str,
    pub version: String,
}

/// `packs`の中のディレクトリ名。安定版を優先するために、`is_stable`を最初に比べる
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct Version {
    is_stable: bool,
    major: u32,
    minor: u32,
    patch: u32,
    text: String,
}

impl Version {
    /// e.g. `10.0.16`, `11.0.0-preview.1.26104.1`
    fn parse(text: &str) -> Option<Self> {
        let mut numbers = text
            .split('-')
            .next()?
            .split('.')
            .map(|number| number.parse().ok());
        Some(Version {
            is_stable: !text.contains('-'),
            major: numbers.next()??,
            minor: numbers.next()??,
            patch: numbers.next()??,
            text: text.to_string(),
        })
    }

    /// 実行に必要な、最も古いバージョン
    fn required(&self) -> String {
        if self.is_stable {
            format!("{}.{}.0", self.major, self.minor)
        } else {
            self.text.clone()
        }
    }
}

#[derive(Debug)]
struct Assembly {
    name: String,
    /// 含まれるフレームワーク。自作のアセンブリの場合は`None`
    framework: Option<Framework>,
    path: PathBuf,
    /// 必要になった時に、`path`から読み込む。.NETのアセンブリではない場合は`None`
    meta: OnceCell<Option<Metadata>>,
    /// `(外側の型, 中にある型)`
    nested: OnceCell<Vec<(u32, u32)>>,
    interfaces: OnceCell<HashMap<u32, Vec<TypeToken>>>,
    /// C#の`params`が付いている仮引数
    variadic_params: OnceCell<HashSet<u32>>,
    /// C#の`ref struct`に付いている属性
    stack_only: OnceCell<AttributeCtors>,
}

impl Assembly {
    fn new(name: &str, path: &Path, framework: Option<Framework>) -> Self {
        Assembly {
            name: name.to_string(),
            framework,
            path: path.to_path_buf(),
            meta: OnceCell::new(),
            nested: OnceCell::new(),
            interfaces: OnceCell::new(),
            variadic_params: OnceCell::new(),
            stack_only: OnceCell::new(),
        }
    }

    fn is_linked(&self) -> bool {
        self.framework.is_none()
    }

    fn linked(linked: &LinkedAssembly) -> Self {
        let assembly = Assembly::new(linked.meta.assembly_name(), &linked.path, None);
        assembly.meta.set(Some(linked.meta.clone())).unwrap();
        assembly
    }

    fn meta(&self) -> Option<&Metadata> {
        self.meta
            .get_or_init(|| Metadata::parse(fs::read(&self.path).ok()?))
            .as_ref()
    }

    fn nested(&self) -> &[(u32, u32)] {
        self.nested.get_or_init(|| {
            self.meta()
                .into_iter()
                .flat_map(|meta| meta.nested_classes())
                .map(|(nested, outer)| (outer, nested))
                .collect()
        })
    }
}

/// 読み込んだアセンブリの中の型
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct TypeId {
    pub assembly: usize,
    pub row: u32,
}

/// よく使う型が入っているアセンブリ。全てのアセンブリを読むと時間がかかるので、これだけを先に読む。
/// 標準ライブラリの、`println!`や`panic!`など、ほとんどのプログラムが使う部分に必要なものを、全て含める
const CORE_ASSEMBLIES: [&str; 7] = [
    "Microsoft.Win32.Primitives",
    "System.Collections",
    "System.ComponentModel.Primitives",
    "System.Console",
    "System.Diagnostics.Process",
    "System.Runtime",
    "System.Text.Encoding.Extensions",
];

/// 使える全てのアセンブリ
#[derive(Debug)]
pub struct Assemblies {
    list: Vec<Assembly>,
    /// 自作のアセンブリの型
    linked: Index,
    /// `CORE_ASSEMBLIES`の型
    core: Index,
    /// .NETの全ての型。`core`にない型を探す時に作る
    all: OnceCell<Index>,
    has_windows_desktop: bool,
}

/// 名前から、型や名前空間を探すための表
#[derive(Debug, Default)]
struct Index {
    /// 名前空間を含む名前から、型を探す表。他の型の中にある型は含まない
    types: HashMap<String, Vec<TypeId>>,
    /// 型がある名前空間。その外側の名前空間は含まない
    namespaces: BTreeSet<String>,
}

impl Index {
    fn new(list: &[Assembly], is_target: impl Fn(&Assembly) -> bool) -> Self {
        let mut index = Index::default();
        for (i, assembly) in list
            .iter()
            .enumerate()
            .filter(|(_, assembly)| is_target(assembly))
        {
            let Some(meta) = assembly.meta() else {
                continue;
            };
            for row in meta.type_rows() {
                let def = meta.type_def(row);
                if !def.is_public() {
                    continue;
                }
                if !def.namespace.is_empty() && !index.namespaces.contains(def.namespace) {
                    index.namespaces.insert(def.namespace.to_string());
                }
                index
                    .types
                    .entry(full_name(def.namespace, def.name))
                    .or_default()
                    .push(TypeId { assembly: i, row });
            }
        }
        index
    }

    fn has_namespace(&self, name: &str) -> bool {
        let inner = format!("{name}.");
        self.namespaces.contains(name)
            || (self.namespaces.range(inner.clone()..).next())
                .is_some_and(|found| found.starts_with(&inner))
    }
}

/// 名前空間を含む名前が指すもの
#[derive(Clone, Debug)]
pub enum Named {
    /// 型引数の数が違えば、同じ名前の型があってもよい。型引数の数が少ない順に並べる
    Types(Vec<TypeId>),
    Namespace,
}

/// 型の中に型を入れられる深さの上限。壊れたアセンブリで循環している場合に、止まらなくなるのを防ぐ
pub const MAX_NESTING: usize = 100;

/// 型引数の数の上限。`System.Func`が最も多い
const MAX_ARITY: usize = 17;

/// メタデータでの型の名前から、型引数の数を除いたもの。e.g. `` List`1 ``
pub fn strip_arity(name: &str) -> &str {
    name.split_once('`').map_or(name, |(name, _)| name)
}

/// メタデータでの型の名前
fn with_arity(name: &str, arity: usize) -> String {
    if arity == 0 {
        name.to_string()
    } else {
        format!("{name}`{arity}")
    }
}

impl Assemblies {
    /// 自作のアセンブリの`linked`と、インストールされている.NETのアセンブリを読み込む
    pub fn load(linked: &[LinkedAssembly]) -> Result<Self, Failure> {
        let (netcore, netcore_dir) = find_framework(NETCORE, None).ok_or_else(|| {
            Failure::new(
                Code::MissingTool,
                format!("the reference assemblies of .NET are not found: {INSTALL_SDK}"),
            )
        })?;
        let windows_desktop = find_framework(WINDOWS_DESKTOP, Some(netcore.major));
        let mut assemblies = Assemblies {
            list: vec![],
            linked: Index::default(),
            core: Index::default(),
            all: OnceCell::new(),
            has_windows_desktop: windows_desktop.is_some(),
        };
        // 両方に同じ名前のアセンブリがある場合に、.NETの方には型が入っていないので、Windows用のものを先に読む
        if let Some((version, dir)) = windows_desktop {
            assemblies.push_framework(WINDOWS_DESKTOP, &version, &dir)?;
        }
        assemblies.push_framework(NETCORE, &netcore, &netcore_dir)?;
        // 自作のアセンブリの隣に、.NETのアセンブリの写しが置かれていることもある。その場合は、.NETの方を使う
        let linked = linked
            .iter()
            .filter(|linked| !assemblies.has_assembly(linked.meta.assembly_name()))
            .map(Assembly::linked)
            .collect::<Vec<_>>();
        assemblies.list.extend(linked);
        // `adelie_std.dll`は、コンパイラが作ったものに置き換えるので、中の型を名前で使えないようにする
        assemblies.linked = Index::new(&assemblies.list, |assembly| {
            assembly.is_linked() && !is_std_name(&assembly.name)
        });
        assemblies.core = Index::new(&assemblies.list, |assembly| {
            CORE_ASSEMBLIES.contains(&assembly.name.as_str())
        });
        Ok(assemblies)
    }

    fn push_framework(
        &mut self,
        name: &'static str,
        version: &Version,
        dir: &Path,
    ) -> Result<(), Failure> {
        let framework = Framework {
            name,
            version: version.required(),
        };
        let error = |e| Failure::file(dir.display(), &e);
        let mut paths = fs::read_dir(dir)
            .map_err(error)?
            .filter_map(|entry| Some(entry.ok()?.path()))
            .filter(|path| path.extension().is_some_and(|extension| extension == "dll"))
            .collect::<Vec<_>>();
        paths.sort();
        for path in paths {
            let name = path.file_stem().unwrap_or_default().to_string_lossy();
            self.list
                .push(Assembly::new(&name, &path, Some(framework.clone())));
        }
        Ok(())
    }

    fn all(&self) -> &Index {
        self.all
            .get_or_init(|| Index::new(&self.list, |assembly| !assembly.is_linked()))
    }

    /// 時間のかかる`all`を作ったか
    #[cfg(test)]
    pub fn is_all_read(&self) -> bool {
        self.all.get().is_some()
    }

    /// プログラムに書かれた名前が指すもの。自作のアセンブリにある型を優先する。
    /// `name`は、名前空間を含み、型引数の数を含まない名前
    pub fn find_named(&self, name: &str) -> Result<Option<Named>, Failure> {
        let find = |index: &Index| {
            let types = (0..=MAX_ARITY)
                .filter_map(|arity| index.types.get(&with_arity(name, arity)))
                .map(|types| self.single(name, types))
                .collect::<Result<Vec<_>, _>>()?;
            Ok(if types.is_empty() {
                index.has_namespace(name).then_some(Named::Namespace)
            } else {
                Some(Named::Types(types))
            })
        };
        for index in [&self.linked, &self.core] {
            if let Some(named) = find(index)? {
                return Ok(Some(named));
            }
        }
        // `f`のような、変数や関数の名前。.NETのライブラリの名前は、全て大文字で始まる
        if !name.starts_with(|c: char| c.is_ascii_uppercase()) {
            return Ok(None);
        }
        find(self.all())
    }

    /// 同じ名前の`types`のうち、名前だけで指せるもの。複数の自作のアセンブリにある場合は、どれなのかが決まらない
    fn single(&self, name: &str, types: &[TypeId]) -> Result<TypeId, Failure> {
        let first = types[0];
        let is_other = |id: &&TypeId| id.assembly != first.assembly;
        match types.iter().find(is_other) {
            Some(other) if self.is_linked(first) => {
                let mut names = [first, *other].map(|id| self.assembly_name(id));
                names.sort();
                Err(Failure::new(
                    Code::AmbiguousName,
                    format!(
                        "`{}` is ambiguous, because it is in both `{}.dll` and `{}.dll`",
                        name.replace('.', "::"),
                        names[0],
                        names[1]
                    ),
                ))
            }
            _ => Ok(first),
        }
    }

    pub fn has_windows_desktop(&self) -> bool {
        self.has_windows_desktop
    }

    pub fn has_assembly(&self, name: &str) -> bool {
        self.list.iter().any(|assembly| assembly.name == name)
    }

    /// .NETのライブラリの型。`name`は、名前空間を含む名前
    pub fn find(&self, name: &str) -> Option<TypeId> {
        let find = |index: &Index| index.types.get(name)?.first().copied();
        find(&self.core).or_else(|| find(self.all()))
    }

    /// `dll`という名前のアセンブリの型。`name`は、名前空間を含む名前。
    /// 型が別のアセンブリに移されている場合もあるので、見つからなければ、名前だけで探す
    pub fn find_in(&self, dll: &str, name: &str) -> Option<TypeId> {
        self.find_exact(dll, name)
            .or_else(|| self.find(name))
            .or_else(|| match self.linked.types.get(name)?[..] {
                [id] => Some(id),
                _ => None,
            })
    }

    fn find_exact(&self, dll: &str, name: &str) -> Option<TypeId> {
        let find = |index: &Index| {
            let mut types = index.types.get(name)?.iter();
            types.find(|id| self.assembly_name(**id) == dll).copied()
        };
        find(&self.linked)
            .or_else(|| find(&self.core))
            .or_else(|| find(self.all()))
    }

    /// 名前空間を含まない名前が`name`の型の、名前空間を含む名前
    pub fn find_by_simple_name(&self, name: &str) -> HashSet<&str> {
        (self.linked.types.keys())
            .chain(self.all().types.keys())
            .map(|full| strip_arity(full))
            .filter(|full| {
                full.strip_suffix(name)
                    .is_some_and(|namespace| namespace.is_empty() || namespace.ends_with('.'))
            })
            .collect()
    }

    /// 名前空間`namespace`の中にある、型と名前空間の名前。`namespace`が空の場合は、最も外側にあるもの
    pub fn names_in(&self, namespace: &str) -> HashSet<String> {
        let prefix = match namespace {
            "" => String::new(),
            namespace => format!("{namespace}."),
        };
        let mut names = HashSet::new();
        // 名前空間の外にある型は、自作のアセンブリにしかない
        let framework = if namespace.is_empty() {
            &self.core
        } else {
            self.all()
        };
        for index in [&self.linked, framework] {
            let types = index.types.keys().map(|full| strip_arity(full));
            let types = types.filter_map(|full| full.strip_prefix(&prefix));
            names.extend(types.filter(|name| !name.contains('.')));
            let inner = index.namespaces.iter();
            let inner = inner.filter_map(|full| full.strip_prefix(&prefix)?.split('.').next());
            names.extend(inner);
        }
        names.into_iter().map(str::to_string).collect()
    }

    /// `outer`の中にある型
    pub fn find_nested(&self, outer: TypeId, name: &str) -> Option<TypeId> {
        let assembly = &self.list[outer.assembly];
        assembly
            .nested()
            .iter()
            .filter(|(row, _)| *row == outer.row)
            .map(|(_, nested)| TypeId {
                assembly: outer.assembly,
                row: *nested,
            })
            .find(|id| self.def(*id).name == name && self.def(*id).is_nested_public())
    }

    /// `outer`の中にある型の、型引数の数を除いた名前
    pub fn nested_names(&self, outer: TypeId) -> impl Iterator<Item = &str> {
        let assembly = &self.list[outer.assembly];
        let nested = assembly.nested().iter();
        nested
            .filter(move |(row, _)| *row == outer.row)
            .map(move |(_, row)| TypeId { row: *row, ..outer })
            .filter(|id| self.def(*id).is_nested_public())
            .map(|id| strip_arity(self.def(id).name))
    }

    /// `outer`の中にある、型引数の数を除いた名前が`name`の型
    pub fn find_all_nested(&self, outer: TypeId, name: &str) -> Vec<TypeId> {
        (0..=MAX_ARITY)
            .filter_map(|arity| self.find_nested(outer, &with_arity(name, arity)))
            .collect()
    }

    /// `id`の型の、外側の型
    pub fn outer(&self, id: TypeId) -> Option<TypeId> {
        let (outer, _) = self.list[id.assembly]
            .nested()
            .iter()
            .find(|(_, nested)| *nested == id.row)?;
        Some(TypeId {
            assembly: id.assembly,
            row: *outer,
        })
    }

    pub fn meta(&self, id: TypeId) -> &Metadata {
        self.list[id.assembly].meta().unwrap()
    }

    pub fn def(&self, id: TypeId) -> TypeDef<'_> {
        self.meta(id).type_def(id.row)
    }

    pub fn assembly_name(&self, id: TypeId) -> &str {
        &self.list[id.assembly].name
    }

    /// 自作のアセンブリの型か
    pub fn is_linked(&self, id: TypeId) -> bool {
        self.list[id.assembly].is_linked()
    }

    /// `assembly`番目のアセンブリの中で、`token`が指す型。ジェネリック型の実体の場合は、その定義
    pub fn resolve(&self, assembly: usize, token: TypeToken) -> Option<TypeId> {
        self.resolve_nested(assembly, token, MAX_NESTING)
    }

    /// `depth`は、別の`TypeToken`をたどれる残りの回数
    fn resolve_nested(&self, assembly: usize, token: TypeToken, depth: usize) -> Option<TypeId> {
        let depth = depth.checked_sub(1)?;
        let meta = self.list[assembly].meta()?;
        match token {
            TypeToken::Def(row) => Some(TypeId { assembly, row }),
            TypeToken::Ref(row) => {
                let (namespace, name, scope) = meta.type_ref(row);
                let full_name = full_name(namespace, name);
                match scope {
                    Scope::Nested(outer) => {
                        let outer = TypeToken::Ref(outer);
                        self.find_nested(self.resolve_nested(assembly, outer, depth)?, name)
                    }
                    Scope::Assembly(scope) if self.has_assembly(scope) => {
                        self.find_in(scope, &full_name)
                    }
                    // 参照しているアセンブリがない場合に、別の自作のアセンブリにある同じ名前の型を使ってはならない
                    Scope::Assembly(_) => self.find(&full_name),
                    Scope::ThisAssembly => self.find_exact(&self.list[assembly].name, &full_name),
                }
            }
            TypeToken::Spec(row) => {
                // GENERICINST (CLASS | VALUETYPE) TypeDefOrRef ...
                let signature = meta.type_spec(row).strip_prefix(&[0x15])?;
                let (token, _) = crate::dotnet::metadata::read_compressed(signature.get(1..)?)?;
                self.resolve_nested(assembly, meta.decode_type_token(token)?, depth)
            }
        }
    }

    /// 継承元の型
    pub fn base(&self, id: TypeId) -> Option<TypeId> {
        self.resolve(id.assembly, self.def(id).extends?)
    }

    /// 継承元の型を、近い順に並べたもの。壊れたアセンブリで循環している場合と、`MAX_NESTING`個を超える場合は、途中までになる
    pub fn bases(&self, id: TypeId) -> Vec<TypeId> {
        let mut bases = vec![];
        while let Some(base) = self.base(*bases.last().unwrap_or(&id))
            && !bases.contains(&base)
            && bases.len() < MAX_NESTING
        {
            bases.push(base);
        }
        bases
    }

    /// 直接実装しているインターフェース
    pub fn interfaces(&self, id: TypeId) -> &[TypeToken] {
        let assembly = &self.list[id.assembly];
        let interfaces = assembly.interfaces.get_or_init(|| {
            let mut interfaces: HashMap<u32, Vec<TypeToken>> = HashMap::new();
            for (row, interface) in self.meta(id).interface_impls() {
                interfaces.entry(row).or_default().push(interface);
            }
            interfaces
        });
        interfaces.get(&id.row).map_or(&[], |interfaces| interfaces)
    }

    /// `id`の型の`method`の、`index`番目の仮引数が、可変長引数か
    pub fn is_variadic(&self, id: TypeId, method: &Method, index: usize) -> bool {
        let meta = self.meta(id);
        let params = self.list[id.assembly].variadic_params.get_or_init(|| {
            meta.params_with_attribute(&meta.attribute_ctors("System", "ParamArrayAttribute"))
        });
        meta.param_row(method, index)
            .is_some_and(|row| params.contains(&row))
    }

    /// `System.Span<T>`のように、変数や引数にしか入れられない型か
    pub fn is_stack_only(&self, id: TypeId) -> bool {
        let meta = self.meta(id);
        let ctors = self.list[id.assembly].stack_only.get_or_init(|| {
            meta.attribute_ctors("System.Runtime.CompilerServices", "IsByRefLikeAttribute")
        });
        meta.has_type_attribute(id.row, ctors)
    }

    /// `names`のアセンブリを使うプログラムに必要なフレームワーク
    pub fn frameworks(&self, names: &HashSet<String>) -> Vec<Framework> {
        let mut frameworks = vec![];
        // Windows用のフレームワークを使う場合も、.NETは必要になる
        for name in [NETCORE, WINDOWS_DESKTOP] {
            let framework = self
                .list
                .iter()
                .filter(|assembly| name == NETCORE || names.contains(&assembly.name))
                .filter_map(|assembly| assembly.framework.as_ref())
                .find(|framework| framework.name == name);
            frameworks.extend(framework.cloned());
        }
        frameworks
    }
}

/// 名前空間を含む型の名前
pub fn full_name(namespace: &str, name: &str) -> String {
    if namespace.is_empty() {
        name.to_string()
    } else {
        format!("{namespace}.{name}")
    }
}

/// `name`の参照用のアセンブリの、最も新しいバージョンと場所。対応していない古いものは使わない
fn find_framework(name: &str, major: Option<u32>) -> Option<(Version, PathBuf)> {
    let packs = dotnet_roots()
        .into_iter()
        .map(|root| root.join("packs").join(format!("{name}.Ref")));
    let packages =
        nuget_packages().map(|packages| packages.join(format!("{name}.Ref").to_lowercase()));
    packs.chain(packages).find_map(|dir| {
        find_newest(&dir, |dir, version| {
            let dir = dir
                .join("ref")
                .join(format!("net{}.{}", version.major, version.minor));
            let is_supported = version.major >= OLDEST_DOTNET;
            (is_supported && dir.is_dir() && major.is_none_or(|major| major == version.major))
                .then_some(dir)
        })
    })
}

/// `frameworks`に、`name`のアセンブリが含まれるか。.NETは、アセンブリの名前の大文字と小文字を区別しない
pub fn is_framework_assembly(name: &str, frameworks: &[Framework]) -> bool {
    // 参照用のアセンブリにはない、内部のアセンブリ
    let is_private = name.to_ascii_lowercase().starts_with("system.private.");
    let has_file = |dir: &Path| {
        fs::read_dir(dir).is_ok_and(|mut entries| {
            entries.any(|entry| {
                entry.is_ok_and(|entry| {
                    entry
                        .file_name()
                        .eq_ignore_ascii_case(format!("{name}.dll"))
                })
            })
        })
    };
    is_private
        || frameworks
            .iter()
            .filter_map(|framework| find_framework(framework.name, None))
            .any(|(_, dir)| has_file(&dir))
}

/// `dir`の中にある、名前がバージョンになっているディレクトリのうち、`find`で見つかる最も新しいもの
pub fn find_newest(
    dir: &Path,
    find: impl Fn(&Path, &Version) -> Option<PathBuf>,
) -> Option<(Version, PathBuf)> {
    fs::read_dir(dir)
        .ok()?
        .filter_map(|entry| {
            let entry = entry.ok()?;
            let version = Version::parse(entry.file_name().to_str()?)?;
            find(&entry.path(), &version).map(|path| (version, path))
        })
        .max()
}

/// 実行ファイルのテンプレート。.NET SDKに含まれている。使えない場合は、その理由を返す
pub fn find_apphost() -> Result<PathBuf, String> {
    // 書き換えた後に署名しないと起動できない
    if cfg!(target_os = "macos") {
        return Err("macOS is not supported yet".to_string());
    }
    let name = format!("apphost{}", env::consts::EXE_SUFFIX);
    let find = |dir: &Path, version: &Version| {
        Some(dir.join("AppHostTemplate").join(&name))
            .filter(|path| version.major >= OLDEST_DOTNET && path.is_file())
    };
    dotnet_roots()
        .iter()
        .find_map(|root| find_newest(&root.join("sdk"), find))
        .map(|(_, path)| path)
        .ok_or_else(|| format!("its template is not found: {INSTALL_SDK}"))
}

/// .NETがインストールされている可能性がある場所。プログラムの実行に使われる、`PATH`にあるものを優先する。
/// 環境変数には、空の項目や相対パスが入っていることがある。コンパイルするプログラムと一緒に置かれた偽物を使わないように、無視する
pub fn dotnet_roots() -> Vec<PathBuf> {
    let path = env::var_os("PATH").unwrap_or_default();
    let mut roots = env::split_paths(&path)
        .filter(|dir| dir.is_absolute())
        .filter_map(|dir| {
            dir.join(format!("dotnet{}", env::consts::EXE_SUFFIX))
                .canonicalize()
                .ok()?
                .parent()
                .map(Path::to_path_buf)
        })
        .collect::<Vec<_>>();
    roots.extend(env::var_os("DOTNET_ROOT").map(PathBuf::from));
    roots.extend(env::var_os("ProgramFiles").map(|dir| Path::new(&dir).join("dotnet")));
    roots.extend(
        [
            "/usr/share/dotnet",
            "/usr/lib/dotnet",
            "/usr/local/share/dotnet",
        ]
        .map(PathBuf::from),
    );
    roots.extend(env::home_dir().map(|home| home.join(".dotnet")));
    roots.retain(|root| root.is_absolute());
    roots
}

/// `.dll`のパスから、ディレクトリと拡張子を除いた名前
pub fn assembly_name(path: &str) -> &str {
    let name = path.rsplit(['/', '\\']).next().unwrap_or_default();
    name.strip_suffix(".dll").unwrap_or(name)
}

/// `#[link(name="...")]`で指定された、自作のアセンブリ
#[derive(Clone, Debug)]
pub struct LinkedAssembly {
    pub path: PathBuf,
    pub meta: Metadata,
}

/// アセンブリの名前として使えるか。パスになるものと、ILに書けないものは使えない
pub fn is_valid_assembly_name(name: &str) -> bool {
    let is_invalid =
        |c: char| c.is_control() || matches!(c, '/' | '\\' | ':' | '\'' | '"' | '[' | ']');
    !name.is_empty() && !name.contains(is_invalid)
}

/// コンパイラが作る`adelie_std.dll`の名前か。.NETは、アセンブリの名前の大文字と小文字を区別しない
pub fn is_std_name(name: &str) -> bool {
    name.eq_ignore_ascii_case(STD_NAME)
}

/// `paths`のうち、ファイルがあるものを読み込む。それらが使うアセンブリも、同じ場所にあれば読み込む。
/// ファイルがないものは、.NETのアセンブリとして扱う
pub fn load_linked(mut paths: Vec<PathBuf>) -> Result<Vec<LinkedAssembly>, Failure> {
    let mut linked: Vec<LinkedAssembly> = vec![];
    while let Some(path) = paths.pop() {
        check_links(&path).map_err(|e| io_error(&path, e))?;
        if !path.is_file() || linked.iter().any(|linked| linked.path == path) {
            continue;
        }
        let data = fs::read(&path)
            .map_err(|e| Failure::new(Code::InvalidAssembly, format!("{}: {e}", path.display())))?;
        let name = path.file_stem().unwrap_or_default();
        let has_same_name = |linked: &&LinkedAssembly| {
            (linked.path.file_stem()).is_some_and(|other| other.eq_ignore_ascii_case(name))
        };
        if let Some(LinkedAssembly { path: other, .. }) = linked.iter().find(has_same_name) {
            // `adelie_std.dll`は、このコンパイラが作ったものを使う
            if is_std_name(&name.to_string_lossy())
                || fs::read(other).is_ok_and(|other| other == data)
            {
                continue;
            }
            return Err(Failure::new(
                Code::InvalidAssembly,
                format!(
                    "`{}` and `{}` are different files, but .NET can use only one assembly with the same name",
                    other.display(),
                    path.display()
                ),
            ));
        }
        let meta = Metadata::parse(data).ok_or_else(|| {
            Failure::new(
                Code::InvalidAssembly,
                format!("{}: not a .NET assembly", path.display()),
            )
        })?;
        let assembly_name = meta.assembly_name();
        if !is_valid_assembly_name(assembly_name) {
            return Err(Failure::new(
                Code::InvalidAssembly,
                format!(
                    "{}: invalid assembly name `{assembly_name}`",
                    path.display(),
                ),
            ));
        }
        // .NETは、`アセンブリの名前.dll`というファイルだけを探す
        if !name.eq_ignore_ascii_case(assembly_name) {
            return Err(Failure::new(
                Code::InvalidAssembly,
                format!(
                    "`{}` contains the assembly `{assembly_name}`: rename the file to `{assembly_name}.dll`",
                    path.display(),
                ),
            ));
        }
        // Adelieで作った`.dll`と一緒に出力されたものは、`std`という型を含む
        if is_std_name(assembly_name)
            && !meta.type_rows().any(|row| meta.type_def(row).name == "std")
        {
            return Err(Failure::new(
                Code::InvalidAssembly,
                format!(
                    "the name of `{}` is used by the compiler, but it is a different library",
                    path.display(),
                ),
            ));
        }
        paths.extend(
            meta.references()
                .filter(|name| is_valid_assembly_name(name))
                .map(|name| path.with_file_name(format!("{name}.dll"))),
        );
        linked.push(LinkedAssembly { path, meta });
    }
    Ok(linked)
}

#[cfg(test)]
mod tests {
    use super::{Assemblies, Version};

    /// `find_named`は、大文字で始まらない名前を、.NETのライブラリの中から探さない
    #[test]
    fn names_are_capitalized() {
        let assemblies = Assemblies::load(&[]).unwrap();
        let all = assemblies.all();
        let names = all.types.keys().chain(&all.namespaces);
        let others = names
            .filter(|name| !name.starts_with(|c: char| c.is_ascii_uppercase()))
            .collect::<Vec<_>>();
        assert!(others.is_empty(), "{others:?}");
    }

    #[test]
    fn versions() {
        let max = |versions: &[&str]| {
            versions
                .iter()
                .filter_map(|text| Version::parse(text))
                .max()
                .map(|version| version.required())
        };
        assert_eq!(
            max(&["8.0.24", "10.0.3", "9.0.13"]).as_deref(),
            Some("10.0.0")
        );
        assert_eq!(
            max(&["9.0.2", "10.0.0-rc.1.25451.107"]).as_deref(),
            Some("9.0.0")
        );
        assert_eq!(
            max(&["10.0.0-rc.1.25451.107"]).as_deref(),
            Some("10.0.0-rc.1.25451.107")
        );
        assert_eq!(max(&["latest", "9.0", ""]), None);
    }
}
