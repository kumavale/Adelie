//! .NETのアセンブリ(`.dll`)に含まれる、型や関数の情報(メタデータ)を読む
//!
//! 形式は、ECMA-335のPartition IIで決められている

use std::collections::HashSet;
use std::ops::Range;

/// 行の中の、1つの列の種類
#[derive(Clone, Copy)]
enum Column {
    U16,
    U32,
    /// `#Strings`での位置
    Str,
    Guid,
    /// `#Blob`での位置
    Blob,
    /// 別の表の行番号
    Row(u8),
    /// 複数の表のいずれかの行番号。下位の`bits`ビットが、表の種類を表す
    Coded(u32, &'static [u8]),
}

const TYPE_REF: u8 = 0x01;
const TYPE_DEF: u8 = 0x02;
const FIELD: u8 = 0x04;
const METHOD_DEF: u8 = 0x06;
const PARAM: u8 = 0x08;
const INTERFACE_IMPL: u8 = 0x09;
const MEMBER_REF: u8 = 0x0A;
const CONSTANT: u8 = 0x0B;
const CUSTOM_ATTRIBUTE: u8 = 0x0C;
const CLASS_LAYOUT: u8 = 0x0F;
const TYPE_SPEC: u8 = 0x1B;
const ASSEMBLY: u8 = 0x20;
const ASSEMBLY_REF: u8 = 0x23;
const EXPORTED_TYPE: u8 = 0x27;
const NESTED_CLASS: u8 = 0x29;
const GENERIC_PARAM: u8 = 0x2A;
const GENERIC_PARAM_CONSTRAINT: u8 = 0x2C;
/// 使われていない番号
const NONE: u8 = 0xFF;

/// 名前のバイト数の上限
const MAX_NAME_LENGTH: usize = 1023;

const TYPE_DEF_OR_REF: Column = Column::Coded(2, &[TYPE_DEF, TYPE_REF, TYPE_SPEC]);
const HAS_CONSTANT: Column = Column::Coded(2, &[FIELD, PARAM, 0x17]);
const HAS_CUSTOM_ATTRIBUTE: Column = Column::Coded(
    5,
    &[
        METHOD_DEF,
        FIELD,
        TYPE_REF,
        TYPE_DEF,
        PARAM,
        INTERFACE_IMPL,
        MEMBER_REF,
        0x00,
        0x0E,
        0x17,
        0x14,
        0x11,
        0x1A,
        TYPE_SPEC,
        ASSEMBLY,
        ASSEMBLY_REF,
        0x26,
        EXPORTED_TYPE,
        0x28,
        0x2A,
        0x2C,
        0x2B,
    ],
);
const CUSTOM_ATTRIBUTE_TYPE: Column = Column::Coded(3, &[NONE, NONE, METHOD_DEF, MEMBER_REF, NONE]);
const HAS_FIELD_MARSHAL: Column = Column::Coded(1, &[FIELD, PARAM]);
const HAS_DECL_SECURITY: Column = Column::Coded(2, &[TYPE_DEF, METHOD_DEF, ASSEMBLY]);
const MEMBER_REF_PARENT: Column =
    Column::Coded(3, &[TYPE_DEF, TYPE_REF, 0x1A, METHOD_DEF, TYPE_SPEC]);
const HAS_SEMANTICS: Column = Column::Coded(1, &[0x14, 0x17]);
const METHOD_DEF_OR_REF: Column = Column::Coded(1, &[METHOD_DEF, MEMBER_REF]);
const MEMBER_FORWARDED: Column = Column::Coded(1, &[FIELD, METHOD_DEF]);
const IMPLEMENTATION: Column = Column::Coded(2, &[0x26, ASSEMBLY_REF, EXPORTED_TYPE]);
const RESOLUTION_SCOPE: Column = Column::Coded(2, &[0x00, 0x1A, ASSEMBLY_REF, TYPE_REF]);
const TYPE_OR_METHOD_DEF: Column = Column::Coded(1, &[TYPE_DEF, METHOD_DEF]);

/// それぞれの表の列。添字は表の番号
const SCHEMA: [&[Column]; 0x2D] = {
    use Column::*;
    [
        /* 00 Module                 */ &[U16, Str, Guid, Guid, Guid],
        /* 01 TypeRef                */ &[RESOLUTION_SCOPE, Str, Str],
        /* 02 TypeDef                */
        &[U32, Str, Str, TYPE_DEF_OR_REF, Row(FIELD), Row(METHOD_DEF)],
        /* 03 FieldPtr               */ &[Row(FIELD)],
        /* 04 Field                  */ &[U16, Str, Blob],
        /* 05 MethodPtr              */ &[Row(METHOD_DEF)],
        /* 06 MethodDef              */ &[U32, U16, U16, Str, Blob, Row(PARAM)],
        /* 07 ParamPtr               */ &[Row(PARAM)],
        /* 08 Param                  */ &[U16, U16, Str],
        /* 09 InterfaceImpl          */ &[Row(TYPE_DEF), TYPE_DEF_OR_REF],
        /* 0A MemberRef              */ &[MEMBER_REF_PARENT, Str, Blob],
        /* 0B Constant               */ &[U16, HAS_CONSTANT, Blob],
        /* 0C CustomAttribute        */ &[HAS_CUSTOM_ATTRIBUTE, CUSTOM_ATTRIBUTE_TYPE, Blob],
        /* 0D FieldMarshal           */ &[HAS_FIELD_MARSHAL, Blob],
        /* 0E DeclSecurity           */ &[U16, HAS_DECL_SECURITY, Blob],
        /* 0F ClassLayout            */ &[U16, U32, Row(TYPE_DEF)],
        /* 10 FieldLayout            */ &[U32, Row(FIELD)],
        /* 11 StandAloneSig          */ &[Blob],
        /* 12 EventMap               */ &[Row(TYPE_DEF), Row(0x14)],
        /* 13 EventPtr               */ &[Row(0x14)],
        /* 14 Event                  */ &[U16, Str, TYPE_DEF_OR_REF],
        /* 15 PropertyMap            */ &[Row(TYPE_DEF), Row(0x17)],
        /* 16 PropertyPtr            */ &[Row(0x17)],
        /* 17 Property               */ &[U16, Str, Blob],
        /* 18 MethodSemantics        */ &[U16, Row(METHOD_DEF), HAS_SEMANTICS],
        /* 19 MethodImpl             */
        &[Row(TYPE_DEF), METHOD_DEF_OR_REF, METHOD_DEF_OR_REF],
        /* 1A ModuleRef              */ &[Str],
        /* 1B TypeSpec               */ &[Blob],
        /* 1C ImplMap                */ &[U16, MEMBER_FORWARDED, Str, Row(0x1A)],
        /* 1D FieldRVA               */ &[U32, Row(FIELD)],
        /* 1E EncLog                 */ &[U32, U32],
        /* 1F EncMap                 */ &[U32],
        /* 20 Assembly               */ &[U32, U16, U16, U16, U16, U32, Blob, Str, Str],
        /* 21 AssemblyProcessor      */ &[U32],
        /* 22 AssemblyOS             */ &[U32, U32, U32],
        /* 23 AssemblyRef            */ &[U16, U16, U16, U16, U32, Blob, Str, Str, Blob],
        /* 24 AssemblyRefProcessor   */ &[U32, Row(ASSEMBLY_REF)],
        /* 25 AssemblyRefOS          */ &[U32, U32, U32, Row(ASSEMBLY_REF)],
        /* 26 File                   */ &[U32, Str, Blob],
        /* 27 ExportedType           */ &[U32, U32, Str, Str, IMPLEMENTATION],
        /* 28 ManifestResource       */ &[U32, U32, Str, IMPLEMENTATION],
        /* 29 NestedClass            */ &[Row(TYPE_DEF), Row(TYPE_DEF)],
        /* 2A GenericParam           */ &[U16, U16, TYPE_OR_METHOD_DEF, Str],
        /* 2B MethodSpec             */ &[METHOD_DEF_OR_REF, Blob],
        /* 2C GenericParamConstraint */ &[Row(GENERIC_PARAM), TYPE_DEF_OR_REF],
    ]
};

#[derive(Clone, Debug, Default)]
struct Table {
    offset: usize,
    row_count: u32,
    row_size: usize,
    /// 列の位置と大きさ
    columns: Vec<(usize, usize)>,
}

/// 1つのアセンブリのメタデータ。行番号は1から始まる
#[derive(Clone, Debug)]
pub struct Metadata {
    data: Vec<u8>,
    strings: Range<usize>,
    blobs: Range<usize>,
    tables: Vec<Table>,
}

/// 型を指す場所
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TypeToken {
    /// 同じアセンブリの型
    Def(u32),
    /// 別のアセンブリの型
    Ref(u32),
    /// ジェネリック型の実体など
    Spec(u32),
}

/// 型がある場所
#[derive(Clone, Copy, Debug)]
pub enum Scope<'m> {
    ThisAssembly,
    Assembly(&'m str),
    /// 別の型の中にある型。外側の型の`TypeRef`の行番号
    Nested(u32),
}

#[derive(Clone, Debug)]
pub struct TypeDef<'m> {
    pub flags: u32,
    pub namespace: &'m str,
    pub name: &'m str,
    pub extends: Option<TypeToken>,
    pub fields: Range<u32>,
    pub methods: Range<u32>,
}

impl TypeDef<'_> {
    pub fn is_public(&self) -> bool {
        self.flags & 0x7 == 1
    }

    pub fn is_nested_public(&self) -> bool {
        self.flags & 0x7 == 2
    }

    pub fn is_interface(&self) -> bool {
        self.flags & 0x20 != 0
    }

    pub fn is_abstract(&self) -> bool {
        self.flags & 0x80 != 0
    }
}

#[derive(Clone, Debug)]
pub struct Field<'m> {
    pub row: u32,
    pub flags: u32,
    pub name: &'m str,
    pub signature: &'m [u8],
}

impl Field<'_> {
    pub fn is_public(&self) -> bool {
        self.flags & 0x7 == 6
    }

    pub fn is_static(&self) -> bool {
        self.flags & 0x10 != 0
    }

    /// コンストラクタの中だけで変更できるか
    pub fn is_readonly(&self) -> bool {
        self.flags & 0x20 != 0
    }

    /// `const`か。値はメタデータにだけある
    pub fn is_literal(&self) -> bool {
        self.flags & 0x40 != 0
    }
}

#[derive(Clone, Debug)]
pub struct Method<'m> {
    pub row: u32,
    pub flags: u32,
    pub name: &'m str,
    pub signature: &'m [u8],
    params: Range<u32>,
}

impl Method<'_> {
    pub fn is_public(&self) -> bool {
        self.flags & 0x7 == 6
    }

    pub fn is_static(&self) -> bool {
        self.flags & 0x10 != 0
    }

    pub fn is_abstract(&self) -> bool {
        self.flags & 0x400 != 0
    }
}

/// ジェネリックな型や関数の、型引数の宣言
#[derive(Clone, Debug)]
pub struct GenericParam<'m> {
    flags: u32,
    pub name: &'m str,
    /// 型引数にする型が、継承か実装をしていなければならない型
    pub constraints: Vec<TypeToken>,
}

impl GenericParam<'_> {
    /// C#の`out`
    pub fn is_covariant(&self) -> bool {
        self.flags & 0x3 == 1
    }

    /// C#の`in`
    pub fn is_contravariant(&self) -> bool {
        self.flags & 0x3 == 2
    }

    /// C#の`where T : class`
    pub fn needs_reference(&self) -> bool {
        self.flags & 0x4 != 0
    }

    /// C#の`where T : struct`
    pub fn needs_value(&self) -> bool {
        self.flags & 0x8 != 0
    }

    /// C#の`where T : new()`
    pub fn needs_ctor(&self) -> bool {
        self.flags & 0x10 != 0
    }
}

/// 属性のコンストラクタ
#[derive(Clone, Debug)]
pub struct AttributeCtors {
    /// 同じアセンブリで定義している場合
    methods: Range<u32>,
    /// 別のアセンブリで定義している場合
    refs: HashSet<u32>,
}

/// `data`の`offset`にある、`size`バイトの整数
fn read(data: &[u8], offset: usize, size: usize) -> Option<usize> {
    let bytes = data.get(offset..offset.checked_add(size)?)?;
    Some(
        bytes
            .iter()
            .rev()
            .fold(0, |acc, byte| acc << 8 | *byte as usize),
    )
}

/// 圧縮された整数。値と、後ろに続くデータを返す
pub fn read_compressed(data: &[u8]) -> Option<(u32, &[u8])> {
    let first = *data.first()? as u32;
    let (size, mask) = match first {
        0x00..=0x7F => (1, 0x7F),
        0x80..=0xBF => (2, 0x3F),
        0xC0..=0xDF => (4, 0x1F),
        _ => return None,
    };
    let bytes = data.get(..size)?;
    let value = bytes[1..]
        .iter()
        .fold(first & mask, |acc, byte| acc << 8 | *byte as u32);
    Some((value, &data[size..]))
}

impl Metadata {
    /// .NETのアセンブリではない場合や、壊れている場合は`None`
    pub fn parse(data: Vec<u8>) -> Option<Self> {
        let root = find_root(&data)?;
        let version_len = read(&data, root + 12, 4)?;
        let mut offset = root.checked_add(16)?.checked_add(version_len)?;
        let stream_count = read(&data, offset + 2, 2)?;
        offset += 4;

        let (mut tables, mut strings, mut blobs) = (None, 0..0, 0..0);
        for _ in 0..stream_count {
            let begin = root + read(&data, offset, 4)?;
            let range = begin..begin + read(&data, offset + 4, 4)?;
            data.get(range.clone())?;
            let name = data
                .get(offset + 8..)?
                .iter()
                .take(32)
                .take_while(|c| **c != 0)
                .copied()
                .collect::<Vec<_>>();
            match &name[..] {
                b"#~" => tables = Some(range),
                b"#Strings" => strings = range,
                b"#Blob" => blobs = range,
                _ => (),
            }
            // 名前の長さは、終端の`\0`を含めて4の倍数になる
            offset += 8 + (name.len() / 4 + 1) * 4;
        }
        let tables = parse_tables(&data, tables?)?;
        Some(Metadata {
            data,
            strings,
            blobs,
            tables,
        })
    }

    fn row_count(&self, table: u8) -> u32 {
        self.tables[table as usize].row_count
    }

    fn cell(&self, table: u8, row: u32, column: usize) -> usize {
        let Table {
            offset,
            row_size,
            row_count,
            columns,
        } = &self.tables[table as usize];
        if row == 0 || row > *row_count {
            return 0;
        }
        let (column_offset, size) = columns[column];
        read(
            &self.data,
            offset + (row as usize - 1) * row_size + column_offset,
            size,
        )
        .unwrap_or(0)
    }

    /// 長すぎる名前は、.NETでも使えないので、空にする。
    /// 同じ文字列を何度も指す小さなファイルから、大きな表が作られるのを防ぐ
    fn string(&self, table: u8, row: u32, column: usize) -> &str {
        let heap = &self.data[self.strings.clone()];
        let bytes = heap
            .get(self.cell(table, row, column)..)
            .unwrap_or_default();
        let bytes = &bytes[..bytes.len().min(MAX_NAME_LENGTH + 1)];
        let len = bytes.iter().position(|c| *c == 0).unwrap_or(0);
        std::str::from_utf8(&bytes[..len]).unwrap_or_default()
    }

    fn blob(&self, table: u8, row: u32, column: usize) -> &[u8] {
        let heap = &self.data[self.blobs.clone()];
        heap.get(self.cell(table, row, column)..)
            .and_then(read_compressed)
            .and_then(|(len, data)| data.get(..len as usize))
            .unwrap_or_default()
    }

    /// 複数の表のいずれかを指す列。表の番号と行番号
    fn coded(&self, table: u8, row: u32, column: usize) -> (u8, u32) {
        let Column::Coded(bits, targets) = SCHEMA[table as usize][column] else {
            unreachable!()
        };
        let value = self.cell(table, row, column);
        let target = targets
            .get(value & ((1 << bits) - 1))
            .copied()
            .unwrap_or(NONE);
        (target, (value >> bits) as u32)
    }

    /// `row`行が持つ、別の表の行の範囲。次の行が持つ範囲の直前まで続く
    fn list(&self, table: u8, row: u32, column: usize, target: u8) -> Range<u32> {
        let end = self.row_count(target) + 1;
        let begin = self.cell(table, row, column) as u32;
        let next = if row < self.row_count(table) {
            self.cell(table, row + 1, column) as u32
        } else {
            end
        };
        begin.max(1)..next.min(end)
    }

    /// `column`番目の列の値の順に並んでいる表から、その列が`(target, target_row)`を指す行を探す
    fn rows_of(&self, table: u8, column: usize, (target, target_row): (u8, u32)) -> Range<u32> {
        let value = match SCHEMA[table as usize][column] {
            Column::Coded(bits, targets) => {
                (target_row as usize) << bits
                    | targets.iter().position(|table| *table == target).unwrap()
            }
            _ => target_row as usize,
        };
        let count_before = |is_before: &dyn Fn(usize) -> bool| {
            let (mut begin, mut end) = (1, self.row_count(table) + 1);
            while begin < end {
                let middle = begin + (end - begin) / 2;
                if is_before(self.cell(table, middle, column)) {
                    begin = middle + 1;
                } else {
                    end = middle;
                }
            }
            begin
        };
        count_before(&|cell| cell < value)..count_before(&|cell| cell <= value)
    }

    fn generic_params(&self, owner: (u8, u32)) -> impl Iterator<Item = GenericParam<'_>> {
        self.rows_of(GENERIC_PARAM, 2, owner)
            .map(|row| GenericParam {
                flags: self.cell(GENERIC_PARAM, row, 1) as u32,
                name: self.string(GENERIC_PARAM, row, 3),
                constraints: self
                    .rows_of(GENERIC_PARAM_CONSTRAINT, 0, (GENERIC_PARAM, row))
                    .filter_map(|row| self.type_token(self.coded(GENERIC_PARAM_CONSTRAINT, row, 1)))
                    .collect(),
            })
    }

    /// `row`の型の型引数。別の型の中にある型の場合は、外側の型の型引数も含む
    pub fn type_params(&self, row: u32) -> impl Iterator<Item = GenericParam<'_>> {
        self.generic_params((TYPE_DEF, row))
    }

    /// `type_params`の数
    pub fn type_param_count(&self, row: u32) -> usize {
        self.rows_of(GENERIC_PARAM, 2, (TYPE_DEF, row)).len()
    }

    pub fn method_params(&self, method: &Method) -> impl Iterator<Item = GenericParam<'_>> {
        self.generic_params((METHOD_DEF, method.row))
    }

    pub fn assembly_name(&self) -> &str {
        self.string(ASSEMBLY, 1, 7)
    }

    /// e.g. `13.0.0.0`
    pub fn assembly_version(&self) -> String {
        [1, 2, 3, 4]
            .map(|column| self.cell(ASSEMBLY, 1, column).to_string())
            .join(".")
    }

    /// 参照しているアセンブリの名前
    pub fn references(&self) -> impl Iterator<Item = &str> {
        (1..=self.row_count(ASSEMBLY_REF)).map(|row| self.string(ASSEMBLY_REF, row, 6))
    }

    /// 1行目は、型に属さないものを入れる特別な型なので、含まない
    pub fn type_rows(&self) -> Range<u32> {
        2..self.row_count(TYPE_DEF) + 1
    }

    pub fn type_def(&self, row: u32) -> TypeDef<'_> {
        TypeDef {
            flags: self.cell(TYPE_DEF, row, 0) as u32,
            name: self.string(TYPE_DEF, row, 1),
            namespace: self.string(TYPE_DEF, row, 2),
            extends: self.type_token(self.coded(TYPE_DEF, row, 3)),
            fields: self.list(TYPE_DEF, row, 4, FIELD),
            methods: self.list(TYPE_DEF, row, 5, METHOD_DEF),
        }
    }

    /// 名前空間、名前、型がある場所
    pub fn type_ref(&self, row: u32) -> (&str, &str, Scope<'_>) {
        let scope = match self.coded(TYPE_REF, row, 0) {
            (ASSEMBLY_REF, row) => Scope::Assembly(self.string(ASSEMBLY_REF, row, 6)),
            (TYPE_REF, row) => Scope::Nested(row),
            _ => Scope::ThisAssembly,
        };
        (
            self.string(TYPE_REF, row, 2),
            self.string(TYPE_REF, row, 1),
            scope,
        )
    }

    pub fn type_spec(&self, row: u32) -> &[u8] {
        self.blob(TYPE_SPEC, row, 0)
    }

    fn type_token(&self, (table, row): (u8, u32)) -> Option<TypeToken> {
        match (table, row) {
            (_, 0) => None,
            (TYPE_DEF, row) => Some(TypeToken::Def(row)),
            (TYPE_REF, row) => Some(TypeToken::Ref(row)),
            (TYPE_SPEC, row) => Some(TypeToken::Spec(row)),
            _ => None,
        }
    }

    /// シグネチャの中にある、型を指す値
    pub fn decode_type_token(&self, value: u32) -> Option<TypeToken> {
        let Column::Coded(bits, targets) = TYPE_DEF_OR_REF else {
            unreachable!()
        };
        self.type_token((
            *targets.get((value & ((1 << bits) - 1)) as usize)?,
            value >> bits,
        ))
    }

    pub fn field(&self, row: u32) -> Field<'_> {
        Field {
            row,
            flags: self.cell(FIELD, row, 0) as u32,
            name: self.string(FIELD, row, 1),
            signature: self.blob(FIELD, row, 2),
        }
    }

    pub fn method(&self, row: u32) -> Method<'_> {
        Method {
            row,
            flags: self.cell(METHOD_DEF, row, 2) as u32,
            name: self.string(METHOD_DEF, row, 3),
            signature: self.blob(METHOD_DEF, row, 4),
            params: self.list(METHOD_DEF, row, 5, PARAM),
        }
    }

    /// `index`番目の仮引数の行。`index`は0から始まる
    pub fn param_row(&self, method: &Method, index: usize) -> Option<u32> {
        method
            .params
            .clone()
            .find(|row| self.cell(PARAM, *row, 1) == index + 1)
    }

    /// `index`番目の仮引数が、C#の`in`のように、呼び出した関数が読むだけの参照か
    pub fn is_input(&self, method: &Method, index: usize) -> bool {
        const IN: usize = 0x1;
        const OUT: usize = 0x2;
        self.param_row(method, index)
            .is_some_and(|row| self.cell(PARAM, row, 0) & (IN | OUT) == IN)
    }

    /// `index`番目の仮引数の名前。書かれていない場合もある
    pub fn param_name(&self, method: &Method, index: usize) -> Option<&str> {
        let row = self.param_row(method, index)?;
        Some(self.string(PARAM, row, 2)).filter(|name| !name.is_empty())
    }

    /// `index`番目の仮引数の既定値。`(値の型, 値)`の組
    pub fn param_default(&self, method: &Method, index: usize) -> Option<(u8, &[u8])> {
        const OPTIONAL: usize = 0x10;
        let row = self.param_row(method, index)?;
        if self.cell(PARAM, row, 0) & OPTIONAL == 0 {
            return None;
        }
        let constant = self.rows_of(CONSTANT, 1, (PARAM, row)).next()?;
        Some((
            self.cell(CONSTANT, constant, 0) as u8,
            self.blob(CONSTANT, constant, 2),
        ))
    }

    /// `namespace`の`name`属性のコンストラクタ
    pub fn attribute_ctors(&self, namespace: &str, name: &str) -> AttributeCtors {
        let methods = self
            .type_rows()
            .map(|row| self.type_def(row))
            .find(|def| def.name == name && def.namespace == namespace)
            .map_or(0..0, |def| def.methods);
        let refs = (1..=self.row_count(MEMBER_REF))
            .filter(|row| match self.coded(MEMBER_REF, *row, 0) {
                (TYPE_REF, row) => {
                    matches!(self.type_ref(row), (ns, n, _) if n == name && ns == namespace)
                }
                _ => false,
            })
            .collect();
        AttributeCtors { methods, refs }
    }

    /// `row`の属性が、`ctors`の属性か
    fn is_attribute(&self, row: u32, ctors: &AttributeCtors) -> bool {
        match self.coded(CUSTOM_ATTRIBUTE, row, 1) {
            (METHOD_DEF, ctor) => ctors.methods.contains(&ctor),
            (MEMBER_REF, ctor) => ctors.refs.contains(&ctor),
            _ => false,
        }
    }

    /// `row`の型に、`ctors`の属性が付いているか
    pub fn has_type_attribute(&self, row: u32, ctors: &AttributeCtors) -> bool {
        self.rows_of(CUSTOM_ATTRIBUTE, 0, (TYPE_DEF, row))
            .any(|row| self.is_attribute(row, ctors))
    }

    /// `ctors`の属性が付いている仮引数の行
    pub fn params_with_attribute(&self, ctors: &AttributeCtors) -> HashSet<u32> {
        (1..=self.row_count(CUSTOM_ATTRIBUTE))
            .filter(|row| self.is_attribute(*row, ctors))
            .filter_map(|row| match self.coded(CUSTOM_ATTRIBUTE, row, 0) {
                (PARAM, param) => Some(param),
                _ => None,
            })
            .collect()
    }

    /// `[StructLayout(Size = ..)]`で指定した、`row`の構造体の大きさ
    pub fn declared_size(&self, row: u32) -> Option<usize> {
        let mut rows = self.rows_of(CLASS_LAYOUT, 2, (TYPE_DEF, row));
        rows.next().map(|row| self.cell(CLASS_LAYOUT, row, 1))
    }

    /// `(中にある型, 外側の型)`の並び
    pub fn nested_classes(&self) -> impl Iterator<Item = (u32, u32)> {
        (1..=self.row_count(NESTED_CLASS)).map(|row| {
            (
                self.cell(NESTED_CLASS, row, 0) as u32,
                self.cell(NESTED_CLASS, row, 1) as u32,
            )
        })
    }

    /// `(型, 実装しているインターフェース)`の並び
    pub fn interface_impls(&self) -> impl Iterator<Item = (u32, TypeToken)> {
        (1..=self.row_count(INTERFACE_IMPL)).filter_map(|row| {
            Some((
                self.cell(INTERFACE_IMPL, row, 0) as u32,
                self.type_token(self.coded(INTERFACE_IMPL, row, 1))?,
            ))
        })
    }

    /// フィールドの`const`の値。`(フィールド, 値の型, 値)`の並び
    pub fn field_constants(&self) -> impl Iterator<Item = (u32, u8, &[u8])> {
        (1..=self.row_count(CONSTANT)).filter_map(|row| match self.coded(CONSTANT, row, 1) {
            (FIELD, field) => Some((
                field,
                self.cell(CONSTANT, row, 0) as u8,
                self.blob(CONSTANT, row, 2),
            )),
            _ => None,
        })
    }
}

/// メタデータの先頭の位置
fn find_root(data: &[u8]) -> Option<usize> {
    if data.get(..2)? != b"MZ" {
        return None;
    }
    let pe = read(data, 0x3C, 4)?;
    if data.get(pe..pe.checked_add(4)?)? != b"PE\0\0" {
        return None;
    }
    let section_count = read(data, pe + 6, 2)?;
    let optional_size = read(data, pe + 20, 2)?;
    let optional = pe + 24;
    let directories = optional
        + match read(data, optional, 2)? {
            0x10B => 96,  // PE32
            0x20B => 112, // PE32+
            _ => return None,
        };
    // RVAを、ファイルの中での位置に変換する
    let sections = optional + optional_size;
    let to_offset = |rva: usize| {
        (0..section_count).find_map(|i| {
            let section = sections + i * 40;
            let size = read(data, section + 16, 4)?;
            let address = read(data, section + 12, 4)?;
            let offset = read(data, section + 20, 4)?;
            (address..address + size)
                .contains(&rva)
                .then(|| offset + (rva - address))
        })
    };
    let cli_header = to_offset(read(data, directories + 14 * 8, 4)?)?;
    let root = to_offset(read(data, cli_header + 8, 4)?)?;
    (data.get(root..root.checked_add(4)?)? == b"BSJB").then_some(root)
}

fn parse_tables(data: &[u8], range: Range<usize>) -> Option<Vec<Table>> {
    let heap_sizes = read(data, range.start + 6, 1)?;
    let heap_index_size = |bit: usize| if heap_sizes & bit != 0 { 4 } else { 2 };
    let valid = read(data, range.start + 8, 8)?;
    let mut offset = range.start + 24;

    let mut tables = vec![Table::default(); SCHEMA.len()];
    for i in (0..64).filter(|i| valid >> i & 1 != 0) {
        tables.get_mut(i)?.row_count = read(data, offset, 4)? as u32;
        offset += 4;
    }
    if heap_sizes & 0x40 != 0 {
        offset += 4;
    }

    let row_counts = tables
        .iter()
        .map(|table| table.row_count)
        .collect::<Vec<_>>();
    let row_count = |table: u8| row_counts.get(table as usize).copied().unwrap_or(0);
    for (table, schema) in tables.iter_mut().zip(SCHEMA) {
        table.offset = offset;
        for column in schema {
            let size = match *column {
                Column::U16 => 2,
                Column::U32 => 4,
                Column::Str => heap_index_size(0x01),
                Column::Guid => heap_index_size(0x02),
                Column::Blob => heap_index_size(0x04),
                Column::Row(target) => {
                    if row_count(target) < 1 << 16 {
                        2
                    } else {
                        4
                    }
                }
                Column::Coded(bits, targets) => {
                    let max = targets
                        .iter()
                        .map(|target| row_count(*target))
                        .max()
                        .unwrap_or(0);
                    if max < 1 << (16 - bits) { 2 } else { 4 }
                }
            };
            table.columns.push((table.row_size, size));
            table.row_size += size;
        }
        offset = offset.checked_add(table.row_size.checked_mul(table.row_count as usize)?)?;
    }
    (offset <= data.len()).then_some(tables)
}
