//! ILの組み立て

use crate::codegen::drops::Slot;
use crate::codegen::inst::{IlMethod, Inst};
use crate::codegen::stack::max_stack;
use crate::program::il_types::REF_FN_PREFIX;
use std::collections::{BTreeSet, HashMap, HashSet};
use std::io::{Result, Write};
use std::rc::Rc;

/// 埋め込むリソースの名前。`library/std/rt.ad`の`embed`で使う
const RESOURCE_NAME: &str = "adelie.embedded";
/// 標準ライブラリの型と関数の、ILでの名前の先頭。`il_name`で付けている
const STD_PREFIX: &str = "<std>.";
/// `dyn Shape`に入れた値を持つフィールドの名前
pub const DYN_CONTENT: &str = "value";
/// リソースの内容を、ilasmに渡すファイルの拡張子
pub const RESOURCE_EXTENSION: &str = "embedded";

/// 出力するILの全体
#[derive(Clone, Debug)]
pub struct Il {
    pub manifest: IlManifest,
    pub enums: Vec<IlEnum>,
    pub classes: Vec<IlClass>,
    /// 埋め込むリソース。ない場合は空になる
    pub resource: Rc<Vec<u8>>,
}

impl Il {
    /// `.il`ファイルの内容
    pub fn to_bytes(&self) -> Vec<u8> {
        let mut il = vec![];
        self.write(&mut il).unwrap();
        il
    }

    fn write(&self, writer: &mut impl Write) -> Result<()> {
        self.manifest.write(writer, !self.resource.is_empty())?;
        self.write_types(writer, |_| true)?;
        for shape in ref_fn_shapes(&self.names()) {
            write_ref_fn(writer, shape)?;
        }
        Ok(())
    }

    /// それぞれのクラスの関数。キーはクラスの名前で、同じ名前のクラスは1つにまとめる。`IlFunc`ではないものは`None`になる
    pub fn class_funcs(&self) -> HashMap<String, Vec<Option<&IlFunc>>> {
        let mut classes = HashMap::<_, Vec<_>>::new();
        for class in &self.classes {
            let funcs = classes.entry(class.name.clone()).or_default();
            if class.base().is_some() {
                // `IlClass::write`が書く、コンストラクタ
                funcs.push(None);
            }
            funcs.extend(class.funcs.iter().map(Some));
        }
        classes
    }

    /// `is_written`は、関数の命令を書き込むか
    fn write_types(&self, writer: &mut impl Write, is_written: fn(&Inst) -> bool) -> Result<()> {
        for ilenum in &self.enums {
            ilenum.write(writer)?;
        }
        for class in &self.classes {
            class.write(writer, is_written)?;
        }
        Ok(())
    }

    /// 使っていない、標準ライブラリの型を取り除く。モジュールの中で1つの型を使うと、そのモジュールに書いた型の名前が指すものが、
    /// 全て出力されている
    pub fn remove_unused_std(&mut self) {
        let parts = (self.enums.iter())
            .map(|ilenum| Il {
                enums: vec![ilenum.clone()],
                ..self.empty()
            })
            .chain(self.classes.iter().map(|class| Il {
                classes: vec![class.clone()],
                ..self.empty()
            }));
        let names = (self.enums.iter().map(|ilenum| &ilenum.name))
            .chain(self.classes.iter().map(|class| &class.name));
        let mut uses = HashMap::<String, Vec<String>>::new();
        let mut rest = vec![];
        for (name, il) in names.zip(parts) {
            let used = std_names(&il.names());
            if name.starts_with(STD_PREFIX) {
                uses.entry(name.clone()).or_default().extend(used);
            } else {
                rest.extend(used);
            }
        }
        let mut used = HashSet::new();
        while let Some(name) = rest.pop() {
            if let Some(names) = uses.get(&name)
                && used.insert(name)
            {
                rest.extend(names.iter().cloned());
            }
        }
        let is_used = |name: &String| !name.starts_with(STD_PREFIX) || used.contains(name);
        self.enums.retain(|ilenum| is_used(&ilenum.name));
        self.classes.retain(|class| is_used(&class.name));
    }

    fn empty(&self) -> Il {
        Il {
            manifest: IlManifest::new(""),
            enums: vec![],
            classes: vec![],
            resource: Rc::clone(&self.resource),
        }
    }

    /// 使っている型を調べるためのIL。文字列リテラルの中身は、型の名前と間違えないように除く
    fn names(&self) -> String {
        let mut il = vec![];
        self.write_types(&mut il, |inst| !matches!(inst, Inst::Ldstr(_)))
            .unwrap();
        String::from_utf8_lossy(&il).into_owned()
    }

    /// 型の名前の前に`[...]`か`['...']`で書かれている、アセンブリの名前
    pub fn used_assemblies(&self) -> HashSet<String> {
        // `escape_il_name`でエスケープした文字
        let il = self.names().replace(r"\\", "").replace(r"\'", "");
        // 偶数番目は`'`の外側、奇数番目は内側になる。内側には、ファイルの名前のように、`[`を含むものもある
        let parts = il.split('\'').collect::<Vec<_>>();
        let quoted = parts.windows(3).step_by(2).filter_map(|parts| {
            (parts[0].ends_with('[') && parts[2].starts_with(']')).then_some(parts[1])
        });
        let unquoted = parts
            .iter()
            .step_by(2)
            .flat_map(|part| part.split('[').skip(1))
            .filter_map(|rest| rest.split_once(']'))
            .map(|(name, _)| name);
        quoted.chain(unquoted).map(str::to_string).collect()
    }
}

/// `il`に書かれている、標準ライブラリの型の名前。標準ライブラリの関数の名前も含む
fn std_names(il: &str) -> HashSet<String> {
    (il.match_indices(&format!("'{STD_PREFIX}")))
        .filter_map(|(begin, _)| il[begin + 1..].split('\'').next())
        .map(str::to_string)
        .collect()
}

/// `il`で使っている、参照を受け取るか返す`fn`型の種類。`Type::to_il_owner`で、名前に使っている。
/// 仮引数と戻り値が、参照(`r`)なのか値(`v`)なのかを表す。`rv_v`は、参照と値を受け取って、値を返す
fn ref_fn_shapes(il: &str) -> BTreeSet<&str> {
    let is_shape = |shape: &&str| {
        let (params, rettype) = shape.split_once('_').unwrap_or((shape, "v"));
        shape.contains('r')
            && rettype.len() == 1
            && params
                .chars()
                .chain(rettype.chars())
                .all(|c| matches!(c, 'r' | 'v'))
    };
    il.split(&format!("'{REF_FN_PREFIX}"))
        .skip(1)
        .filter_map(|rest| rest.split('\'').next())
        .filter(is_shape)
        .collect()
}

/// `&mut T`を受け取るか返す`fn`型を表すデリゲート。
/// `System.Func`などの型引数には.NETの参照を渡せないので、参照先の型を型引数にする
fn write_ref_fn(writer: &mut impl Write, shape: &str) -> Result<()> {
    let mut types = shape
        .chars()
        .filter(|kind| *kind != '_')
        .enumerate()
        .map(|(i, kind)| format!("!{i}{}", if kind == 'r' { "&" } else { "" }))
        .collect::<Vec<_>>();
    let generics = (0..types.len())
        .map(|i| format!("T{i}"))
        .collect::<Vec<_>>()
        .join(", ");
    let rettype = if shape.contains('_') {
        types.pop().unwrap()
    } else {
        "void".to_string()
    };
    writeln!(
        writer,
        ".class private auto ansi sealed '{REF_FN_PREFIX}{shape}'<{generics}> extends [System.Runtime]System.MulticastDelegate {{"
    )?;
    writeln!(
        writer,
        "\t.method public hidebysig specialname rtspecialname instance void .ctor(object, native int) runtime managed {{}}"
    )?;
    writeln!(
        writer,
        "\t.method public hidebysig newslot virtual instance {rettype} 'Invoke'({}) runtime managed {{}}",
        types.join(", ")
    )?;
    writeln!(writer, "}}")
}

#[derive(Clone, Debug)]
pub struct IlManifest {
    name: String,
    asms: Vec<IlAsm>,
}

#[derive(Clone, Debug)]
struct IlAsm {
    name: String,
    public_key_token: Option<[u8; 8]>,
}

impl IlManifest {
    pub fn new(name: &str) -> Self {
        IlManifest {
            name: name.to_string(),
            asms: vec![],
        }
    }

    pub fn push_asm(&mut self, name: &str, public_key_token: Option<[u8; 8]>) {
        if self.asms.iter().any(|asm| asm.name == name) {
            return;
        }
        self.asms.push(IlAsm {
            name: name.to_string(),
            public_key_token,
        });
    }

    fn write(&self, writer: &mut impl Write, has_resource: bool) -> Result<()> {
        writeln!(writer, ".assembly '{}' {{}}", self.name)?;
        // 省略すると、出力する場所のパスが書き込まれることがある
        writeln!(writer, ".module '{}.dll'", self.name)?;
        if has_resource {
            // ilasmは、`.il`と同じディレクトリから、後ろに書いた名前のファイルを読み込む
            writeln!(
                writer,
                ".mresource private '{RESOURCE_NAME}' as '{}.{RESOURCE_EXTENSION}' {{}}",
                self.name
            )?;
        }
        for asm in &self.asms {
            writeln!(writer, ".assembly extern '{}' {{", asm.name)?;
            if let Some(token) = &asm.public_key_token {
                let token = token.map(|byte| format!("{byte:02X}")).join(" ");
                writeln!(writer, "    .publickeytoken = ({token})")?;
            }
            writeln!(writer, "}}")?;
        }
        Ok(())
    }
}

#[derive(Clone, Debug)]
pub struct IlEnum {
    pub name: String,
    pub fields: Vec<String>, // TODO: Vec<IlField>
}

impl IlEnum {
    fn write(&self, writer: &mut impl Write) -> Result<()> {
        writeln!(
            writer,
            ".class private auto ansi sealed '{}' extends [System.Runtime]System.Enum {{",
            self.name
        )?;
        for field in &self.fields {
            writeln!(writer, "\t{}", field)?;
        }
        writeln!(writer, "}}")
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum IlClassKind {
    /// 型に属さない関数を入れるクラス
    Static,
    Struct,
    /// クロージャの本体と、参照する変数を入れるクラス
    Closure,
    /// トレイト
    Interface,
    /// `dyn Shape`を表すクラス
    Dyn,
    /// `dyn Shape`に入れた値を持つクラス。継承元のクラスと、値の型
    DynValue {
        base: String,
        content: String,
    },
}

/// 型や関数の宣言で、名前の後ろに書く型引数。ない場合は空になる
fn il_generics(generics: &[String]) -> String {
    if generics.is_empty() {
        String::new()
    } else {
        format!("<{}>", generics.join(", "))
    }
}

#[derive(Clone, Debug)]
pub struct IlClass {
    pub name: String,
    pub generics: Vec<String>,
    pub kind: IlClassKind,
    /// 実装するインターフェイス
    pub interfaces: Vec<String>,
    pub fields: Vec<String>,
    pub funcs: Vec<IlFunc>,
    /// 後始末が必要な型の場合に、`library/std.il`の`droppable`を実装する関数
    pub glue: Vec<IlFunc>,
}

impl IlClass {
    /// 関数を指定する時に使う、この型の名前。`args`は、名前の後ろに書く型引数
    pub fn to_il_owner(&self, args: &str) -> String {
        let keyword = match self.kind {
            IlClassKind::Static => "",
            IlClassKind::Struct => "valuetype ",
            _ => "class ",
        };
        format!("{keyword}'{}'{args}", self.name)
    }

    /// インスタンスを作るクラスの、親のクラス
    fn base(&self) -> Option<&str> {
        match &self.kind {
            IlClassKind::Closure | IlClassKind::Dyn => Some("[System.Runtime]System.Object"),
            IlClassKind::DynValue { base, .. } => Some(base),
            _ => None,
        }
    }

    fn write(&self, writer: &mut impl Write, is_written: fn(&Inst) -> bool) -> Result<()> {
        let (attrs, base) = match &self.kind {
            IlClassKind::Static => (
                "private auto ansi abstract sealed beforefieldinit",
                " extends [System.Runtime]System.Object",
            ),
            IlClassKind::Struct => (
                "private sequential auto sealed beforefieldinit",
                " extends [System.Runtime]System.ValueType",
            ),
            IlClassKind::Closure => (
                "private auto ansi sealed beforefieldinit",
                " extends [System.Runtime]System.Object",
            ),
            IlClassKind::Interface => ("interface private auto ansi abstract", ""),
            IlClassKind::Dyn => (
                "private auto ansi abstract beforefieldinit",
                " extends [System.Runtime]System.Object",
            ),
            IlClassKind::DynValue { base, .. } => (
                "private auto ansi sealed beforefieldinit",
                &*format!(" extends {base}"),
            ),
        };
        let interfaces = if self.interfaces.is_empty() {
            String::new()
        } else {
            format!(" implements {}", self.interfaces.join(", "))
        };
        writeln!(
            writer,
            ".class {attrs} '{}'{}{base}{interfaces} {{",
            self.name,
            il_generics(&self.generics)
        )?;

        if let Some(base) = self.base() {
            // 値を持つクラスは、その値を受け取る
            let content = match &self.kind {
                IlClassKind::DynValue { content, .. } => Some(content),
                _ => None,
            };
            writeln!(
                writer,
                "\t.method public hidebysig specialname rtspecialname instance void .ctor({}) cil managed {{",
                content.map_or("", |content| content)
            )?;
            writeln!(writer, "\t\tldarg.0")?;
            writeln!(writer, "\t\tcall instance void {base}::.ctor()")?;
            if let Some(content) = content {
                let args = (0..self.generics.len()).map(|i| format!("!{i}"));
                let args = args.collect::<Vec<_>>().join(", ");
                let owner = self.to_il_owner(&format!("<{args}>"));
                writeln!(writer, "\t\tldarg.0")?;
                writeln!(writer, "\t\tldarg.1")?;
                writeln!(writer, "\t\tstfld {content} {owner}::'{DYN_CONTENT}'")?;
            }
            writeln!(writer, "\t\tret")?;
            writeln!(writer, "\t}}")?;
        }

        for field in &self.fields {
            writeln!(writer, "\t{}", field)?;
        }
        for func in &self.funcs {
            func.write(writer, is_written)?;
        }
        writeln!(writer, "}}")
    }
}

/// 関数と、トレイトの関係
#[derive(Clone, Debug)]
pub enum IlFuncKind {
    /// トレイトとは関係のない関数
    Normal,
    /// トレイトの関数の宣言
    Abstract,
    /// 指定したトレイトの関数の実装
    Override(IlMethod),
    /// `library/std.il`のインターフェイスの実装
    Virtual,
    /// `dyn Shape`の値に入れた値の関数を呼び出す、メソッドの宣言
    Slot,
    /// `Slot`の実装
    SlotOverride,
    /// `System.Object`の、指定した名前のメソッドの実装
    Object(&'static str),
    /// 静的なフィールドに、最初の値を入れる関数
    Initializer,
}

#[derive(Clone, Debug)]
pub struct IlFunc {
    pub name: String,
    pub kind: IlFuncKind,
    pub is_static: bool,
    pub is_entrypoint: bool,
    /// C#の`[STAThread]`が付いているか。Windows Formsのダイアログなどを使うために必要になる
    pub is_sta_thread: bool,
    /// 呼び出す場所に展開するか。小さな関数を何度も呼び出す場合に、速くなる
    pub is_inline: bool,
    pub generics: Vec<String>,
    pub rettype: String,
    pub params: Vec<String>,
    pub locals: Vec<String>,
    pub insts: Vec<Inst>,
    /// 後始末をする値を入れた場所
    pub slots: Vec<Slot>,
}

impl IlFunc {
    fn write(&self, writer: &mut impl Write, is_written: fn(&Inst) -> bool) -> Result<()> {
        let attrs = match (&self.kind, self.is_static) {
            (IlFuncKind::Normal, true) => "assembly static",
            (IlFuncKind::Normal, false) => "assembly instance",
            (IlFuncKind::Abstract, _) => "public hidebysig static abstract virtual",
            (IlFuncKind::Override(_), _) => "public hidebysig static",
            (IlFuncKind::Virtual | IlFuncKind::Object(_), _) => {
                "public hidebysig newslot virtual final instance"
            }
            (IlFuncKind::Slot, _) => "public hidebysig newslot abstract virtual instance",
            (IlFuncKind::SlotOverride, _) => "public hidebysig virtual final instance",
            (IlFuncKind::Initializer, _) => "private hidebysig specialname rtspecialname static",
        };
        let inline = if self.is_inline {
            " aggressiveinlining"
        } else {
            ""
        };
        write!(
            writer,
            ".method {attrs} {} '{}'{}({}) cil managed{inline} {{",
            self.rettype,
            self.name,
            il_generics(&self.generics),
            self.params.join(", ")
        )?;
        if matches!(self.kind, IlFuncKind::Abstract | IlFuncKind::Slot) {
            return writeln!(writer, "}}");
        }
        writeln!(writer)?;
        if let IlFuncKind::Override(method) = &self.kind {
            writeln!(writer, "\t.override method {method}")?;
        }
        if let IlFuncKind::Object(name) = &self.kind {
            writeln!(writer, "\t.override [System.Runtime]System.Object::{name}")?;
        }
        if self.is_entrypoint {
            writeln!(writer, "\t.entrypoint")?;
        }
        if self.is_sta_thread {
            writeln!(
                writer,
                "\t.custom instance void [System.Runtime]System.STAThreadAttribute::.ctor() = (01 00 00 00)"
            )?;
        }
        writeln!(writer, "\t.maxstack {}", max_stack(&self.insts))?;
        if !self.locals.is_empty() {
            writeln!(writer, "\t.locals init (")?;
            writeln!(writer, "\t\t{}", self.locals.join(",\n\t\t"))?;
            writeln!(writer, "\t)")?;
        }
        for inst in self.insts.iter().filter(|inst| is_written(inst)) {
            match inst {
                Inst::Mark(_) => (),
                Inst::Label(_) => writeln!(writer, "{inst}")?,
                _ => writeln!(writer, "\t{inst}")?,
            }
        }
        writeln!(writer, "\tret")?;
        writeln!(writer, "}}")
    }
}
