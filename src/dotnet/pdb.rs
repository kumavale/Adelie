//! デバッグ情報(PDB)
//!
//! 例外の表示にソースの行番号が出るように、デバッガでも使われる、Portable PDBの形式で`.dll`に埋め込む。
//! 別のファイルにすると、1つの実行ファイルの中の`.dll`では使えない。
//! https://github.com/dotnet/runtime/blob/main/docs/design/specs/PortablePdb-Metadata.md

use crate::codegen::debug::{FuncDebug, Span};
use crate::codegen::il::{Il, IlFunc};
use crate::dotnet::assembly::full_name;
use crate::dotnet::metadata::Metadata;
use crate::dotnet::pe::{DEBUG_DIRECTORY, Headers, read};
use crate::source::SourceFile;
use std::collections::HashMap;
use std::rc::Rc;

const METHOD_DEF: usize = 0x06;
const DOCUMENT: usize = 0x30;
const METHOD_DEBUG_INFORMATION: usize = 0x31;
const LOCAL_SCOPE: usize = 0x32;
const LOCAL_VARIABLE: usize = 0x33;
const IMPORT_SCOPE: usize = 0x35;

/// ILを表すGUID。Adelieの式を計算できるデバッガはないので、ilasmと同じものを使う
const LANGUAGE: [u8; 16] = [
    0xd3, 0x6c, 0x04, 0xaf, 0xe1, 0xd0, 0xd2, 0x11, 0x97, 0x7c, 0x00, 0xa0, 0xc9, 0xb4, 0xd5, 0x0c,
];
/// 位置を隠すために使われる、特別な行番号。ここから後ろの行の位置は出力しない
const HIDDEN_LINE: usize = 0xFE_EFEE;
/// 表せる、一番大きな列の番号
const MAX_COLUMN: usize = 0xFFFF;
/// 圧縮しない場合に、1つの区切りに入れられる大きさ
const MAX_STORED: usize = u16::MAX as usize;

/// `dll`に、`il`のデバッグ情報を埋め込む。`name`は、拡張子を除いた`.dll`の名前。
/// `.dll`の中の関数が、`il`と違う場合は`None`
pub fn embed(dll: &[u8], il: &Il, name: &str) -> Option<Vec<u8>> {
    let headers = Headers::parse(dll)?;
    let (pdb, id) = create(dll, headers, il)?;

    // デバッガは、ここに書かれている番号が、PDBの番号と同じかどうかを調べる
    let mut code_view = b"RSDS".to_vec();
    code_view.extend(&id[..16]);
    code_view.extend(1_u32.to_le_bytes());
    code_view.extend(format!("{name}.pdb\0").bytes());

    let mut embedded = b"MPDB".to_vec();
    embedded.extend(u32::try_from(pdb.len()).ok()?.to_le_bytes());
    embedded.extend(store(&pdb));

    let entries = [
        (&id[16..], [0x0100, 0x504D], 2_u32, code_view),
        (&[0; 4], [0x0100, 0x0100], 17, embedded),
    ];
    let directory_size = entries.len() * 28;
    let create = |address: u32, offset: u32| {
        let mut content = vec![];
        let mut begin = u32::try_from(directory_size).ok()?;
        for (stamp, versions, kind, data) in &entries {
            content.extend([0; 4]);
            content.extend(*stamp);
            content.extend(
                versions
                    .iter()
                    .flat_map(|version: &u16| version.to_le_bytes()),
            );
            let size = u32::try_from(data.len()).ok()?;
            let numbers = [
                *kind,
                size,
                address.checked_add(begin)?,
                offset.checked_add(begin)?,
            ];
            content.extend(numbers.iter().flat_map(|number| number.to_le_bytes()));
            begin = begin.checked_add(size)?;
        }
        content.extend(entries.iter().flat_map(|(.., data)| data));
        Some(content)
    };
    headers.add_section(
        dll.to_vec(),
        *b".debug\0\0",
        (DEBUG_DIRECTORY, directory_size),
        create,
    )
}

/// 圧縮しないDeflateの形式
fn store(data: &[u8]) -> Vec<u8> {
    let count = data.len().div_ceil(MAX_STORED);
    let chunks = data.chunks(MAX_STORED).enumerate();
    chunks
        .flat_map(|(i, chunk)| {
            let len = chunk.len() as u16;
            let mut block = vec![u8::from(i + 1 == count)];
            block.extend(len.to_le_bytes());
            block.extend((!len).to_le_bytes());
            block.extend(chunk);
            block
        })
        .collect()
}

/// `.dll`にある関数の本体
struct Body {
    size: usize,
    /// ローカル変数の型の一覧の、行番号
    locals: u32,
}

impl Body {
    fn parse(dll: &[u8], offset: usize) -> Option<Self> {
        let header = read(dll, offset, 1)?;
        if header & 0b11 == 0b10 {
            return Some(Body {
                size: header >> 2,
                locals: 0,
            });
        }
        Some(Body {
            size: read(dll, offset + 4, 4)?,
            locals: read(dll, offset + 8, 3)? as u32,
        })
    }
}

/// 中身を連結したもの。同じものは、1つにまとめる
#[derive(Default)]
struct Heap {
    data: Vec<u8>,
    offsets: HashMap<Vec<u8>, u32>,
}

impl Heap {
    /// 0番目は、空の値になる
    fn new() -> Self {
        Heap {
            data: vec![0],
            offsets: HashMap::from([(vec![], 0)]),
        }
    }

    fn push(&mut self, item: Vec<u8>) -> Option<u32> {
        if let Some(offset) = self.offsets.get(&item) {
            return Some(*offset);
        }
        let offset = u32::try_from(self.data.len()).ok()?;
        self.data.extend(&item);
        self.offsets.insert(item, offset);
        Some(offset)
    }

    fn push_string(&mut self, text: &str) -> Option<u32> {
        match text {
            "" => Some(0),
            _ => self.push([text.as_bytes(), &[0]].concat()),
        }
    }

    fn push_blob(&mut self, data: &[u8]) -> Option<u32> {
        if data.is_empty() {
            return Some(0);
        }
        let mut item = vec![];
        push_unsigned(&mut item, u32::try_from(data.len()).ok()?);
        item.extend(data);
        self.push(item)
    }

    /// `.dll`と同じように、大きさを4の倍数にする
    fn finish(mut self) -> Vec<u8> {
        self.data.resize(self.data.len().next_multiple_of(4), 0);
        self.data
    }
}

/// 表の値
#[derive(Clone, Copy)]
enum Cell {
    U16(u16),
    U32(u32),
    /// `Heap`の中での位置
    Blob(u32),
    Str(u32),
    /// 別の表の行番号
    Row(usize, u32),
    /// GUIDの番号。2つ以上は使わない
    Guid(u16),
}

/// PDBを区別する番号
type Id = [u8; 20];

/// PDBの内容と番号
fn create(dll: &[u8], headers: Headers, il: &Il) -> Option<(Vec<u8>, Id)> {
    let metadata = Metadata::parse(dll.to_vec())?;
    let entry_point = read(dll, headers.cli_header(dll)? + 20, 4)? as u32;
    let (mut strings, mut blobs) = (Heap::new(), Heap::new());
    let mut files: Vec<Rc<SourceFile>> = vec![];
    let mut tables: [Vec<Vec<Cell>>; 64] = std::array::from_fn(|_| vec![]);
    // 取り込んでいる名前空間はない
    tables[IMPORT_SCOPE].push(vec![Cell::Row(IMPORT_SCOPE, 0), Cell::Blob(0)]);

    for (row, func) in (1..).zip(find_funcs(&metadata, il)?) {
        let debug = func.map(FuncDebug::new);
        let debug = debug.filter(|debug| !debug.points.is_empty() || !debug.scopes.is_empty());
        let Some(debug) = debug else {
            tables[METHOD_DEBUG_INFORMATION].push(vec![Cell::Row(DOCUMENT, 0), Cell::Blob(0)]);
            continue;
        };
        let offset = headers.to_offset(dll, metadata.method_address(row))?;
        let body = Body::parse(dll, offset)?;
        // 命令の大きさを正しく計算できたことを、本体の大きさで確かめる
        if body.size != debug.size {
            return None;
        }
        // 関数の中の文は、全て同じファイルにある
        let file = debug.points.first().map(|(_, span)| &span.file);
        let document = file.map_or(0, |file| {
            let known = files.iter().position(|known| Rc::ptr_eq(known, file));
            known.unwrap_or_else(|| {
                files.push(Rc::clone(file));
                files.len() - 1
            }) as u32
                + 1
        });
        let points = encode_points(&body, &debug.points);
        tables[METHOD_DEBUG_INFORMATION].push(vec![
            Cell::Row(DOCUMENT, document),
            Cell::Blob(blobs.push_blob(&points)?),
        ]);
        if debug.scopes.is_empty() {
            continue;
        }
        let whole = (0, debug.size, &vec![]);
        let scopes = debug.scopes.iter();
        let scopes = scopes.map(|scope| (scope.begin, scope.end, &scope.variables));
        for (begin, end, variables) in std::iter::once(whole).chain(scopes) {
            let first = tables[LOCAL_VARIABLE].len() + 1;
            for (name, index) in variables {
                tables[LOCAL_VARIABLE].push(vec![
                    Cell::U16(0),
                    Cell::U16(u16::try_from(*index).ok()?),
                    Cell::Str(strings.push_string(name)?),
                ]);
            }
            tables[LOCAL_SCOPE].push(vec![
                Cell::Row(METHOD_DEF, row),
                Cell::Row(IMPORT_SCOPE, 1),
                Cell::Row(LOCAL_VARIABLE, u32::try_from(first).ok()?),
                // 定数はない
                Cell::U16(1),
                Cell::U32(u32::try_from(begin).ok()?),
                Cell::U32(u32::try_from(end - begin).ok()?),
            ]);
        }
    }
    for file in &files {
        let path = blobs.push_blob(file.recorded_path.as_bytes())?;
        // 区切りの文字で分けずに、1つの名前として書く
        let mut name = vec![0];
        push_unsigned(&mut name, path);
        tables[DOCUMENT].push(vec![
            Cell::Blob(blobs.push_blob(&name)?),
            Cell::Guid(0),
            Cell::Blob(0),
            Cell::Guid(1),
        ]);
    }

    let (strings, blobs) = (strings.finish(), blobs.finish());
    // 番号は、内容が決まった後で書く
    let mut pdb = Id::default().to_vec();
    pdb.extend(entry_point.to_le_bytes());
    pdb.extend(metadata.table_bits().to_le_bytes());
    pdb.extend((metadata.row_counts().iter()).flat_map(|count| count.to_le_bytes()));
    let tables = write_tables(&tables, &metadata, strings.len(), blobs.len());
    let streams: [(&[u8], &[u8]); 5] = [
        (b"#Pdb\0\0\0\0", &pdb),
        (b"#~\0\0", &tables),
        (b"#Strings\0\0\0\0", &strings),
        (b"#GUID\0\0\0", &LANGUAGE),
        (b"#Blob\0\0\0", &blobs),
    ];
    let mut data = b"BSJB".to_vec();
    data.extend(
        [1_u16, 1, 0, 0]
            .iter()
            .flat_map(|value| value.to_le_bytes()),
    );
    let version = b"PDB v1.0\0\0\0\0";
    data.extend((version.len() as u32).to_le_bytes());
    data.extend(version);
    data.extend([0, 0, streams.len() as u8, 0]);
    let header_sizes = streams.iter().map(|(name, _)| 8 + name.len());
    let id_offset = data.len() + header_sizes.sum::<usize>();
    let mut offset = id_offset;
    for (name, content) in streams {
        data.extend(u32::try_from(offset).ok()?.to_le_bytes());
        data.extend(u32::try_from(content.len()).ok()?.to_le_bytes());
        data.extend(name);
        offset += content.len();
    }
    data.extend(streams.iter().flat_map(|(_, content)| *content));
    // 同じプログラムからは、いつも同じ番号になるようにする
    let hashes = [hash(&[dll, &data]), hash(&[&data, dll])].map(u128::to_le_bytes);
    let mut id = Id::default();
    id.iter_mut()
        .zip(hashes.iter().flatten())
        .for_each(|(to, from)| *to = *from);
    data[id_offset..id_offset + id.len()].copy_from_slice(&id);
    Some((data, id))
}

/// `.dll`の全ての関数。最初から順に並べる。`IlFunc`ではないものは`None`になる
fn find_funcs<'a>(metadata: &Metadata, il: &'a Il) -> Option<Vec<Option<&'a IlFunc>>> {
    let mut classes = il.class_funcs();
    let mut found = vec![None; metadata.method_count() as usize];
    // ilasmは、クラスを、最初に使われた順番に並べる
    for row in metadata.type_rows() {
        let def = metadata.type_def(row);
        let Some(funcs) = classes.remove(&full_name(def.namespace, def.name)) else {
            continue;
        };
        if funcs.len() != def.methods.len() {
            return None;
        }
        for (row, func) in def.methods.zip(funcs) {
            *found.get_mut(row as usize - 1)? = func;
        }
    }
    classes.is_empty().then_some(found)
}

/// `#~`の内容
fn write_tables(
    tables: &[Vec<Vec<Cell>>; 64],
    metadata: &Metadata,
    strings_size: usize,
    blobs_size: usize,
) -> Vec<u8> {
    let is_large = |size: usize| size > usize::from(u16::MAX);
    let row_count = |table: usize| match table {
        METHOD_DEF => metadata.method_count() as usize,
        _ => tables[table].len(),
    };
    let used = tables.iter().enumerate();
    let used = used.filter(|(_, rows)| !rows.is_empty());
    let mut data = vec![0, 0, 0, 0, 2, 0];
    data.push(u8::from(is_large(strings_size)) | u8::from(is_large(blobs_size)) << 2);
    data.push(1);
    let bits = used.clone().fold(0_u64, |bits, (i, _)| bits | 1 << i);
    data.extend(bits.to_le_bytes());
    // 並べ替えてある表
    data.extend((1_u64 << LOCAL_SCOPE).to_le_bytes());
    data.extend((used.clone()).flat_map(|(_, rows)| (rows.len() as u32).to_le_bytes()));
    for cell in used.flat_map(|(_, rows)| rows).flatten() {
        let (value, is_large) = match *cell {
            Cell::U16(value) | Cell::Guid(value) => (value.into(), false),
            Cell::U32(value) => (value, true),
            Cell::Blob(offset) => (offset, is_large(blobs_size)),
            Cell::Str(offset) => (offset, is_large(strings_size)),
            Cell::Row(table, row) => (row, is_large(row_count(table))),
        };
        let size = if is_large { 4 } else { 2 };
        data.extend(&value.to_le_bytes()[..size]);
    }
    data.resize(data.len().next_multiple_of(4), 0);
    data
}

/// 命令の位置と、ソースの範囲の対応
fn encode_points(body: &Body, points: &[(usize, Rc<Span>)]) -> Vec<u8> {
    let mut data = vec![];
    push_unsigned(&mut data, body.locals);
    let mut previous: Option<(usize, (usize, usize))> = None;
    for (offset, span) in points {
        let clamp = |(line, column): (usize, usize)| (line, column.min(MAX_COLUMN));
        let (begin, end) = (clamp(span.begin), clamp(span.end));
        if begin >= end || end.0 >= HIDDEN_LINE {
            continue;
        }
        let previous_offset = previous.map_or(0, |(offset, _)| offset);
        push_unsigned(&mut data, (offset - previous_offset) as u32);
        push_unsigned(&mut data, (end.0 - begin.0) as u32);
        let distance = |from: usize, to: usize| to as i32 - from as i32;
        if begin.0 == end.0 {
            push_unsigned(&mut data, (end.1 - begin.1) as u32);
        } else {
            push_signed(&mut data, distance(begin.1, end.1));
        }
        if let Some((_, last)) = previous {
            push_signed(&mut data, distance(last.0, begin.0));
            push_signed(&mut data, distance(last.1, begin.1));
        } else {
            push_unsigned(&mut data, begin.0 as u32);
            push_unsigned(&mut data, begin.1 as u32);
        }
        previous = Some((*offset, begin));
    }
    data
}

/// 圧縮した整数。`metadata::read_compressed`で読める形式
fn push_unsigned(data: &mut Vec<u8>, value: u32) {
    match value {
        0..=0x7F => data.push(value as u8),
        0x80..=0x3FFF => data.extend((value as u16 | 0x8000).to_be_bytes()),
        _ => data.extend((value | 0xC000_0000).to_be_bytes()),
    }
}

/// 符号を最下位のビットに入れて、`push_unsigned`と同じように圧縮する
fn push_signed(data: &mut Vec<u8>, value: i32) {
    let sign = u32::from(value < 0);
    let rotate = |bits: u32| (value as u32 & ((1 << bits) - 1)) << 1 | sign;
    match value {
        -0x40..0x40 => data.push(rotate(6) as u8),
        -0x2000..0x2000 => data.extend((rotate(13) as u16 | 0x8000).to_be_bytes()),
        _ => data.extend((rotate(28) | 0xC000_0000).to_be_bytes()),
    }
}

/// FNV-1a。安全性は必要ないので、簡単なものを使う
fn hash(parts: &[&[u8]]) -> u128 {
    const OFFSET: u128 = 0x6c62_272e_07bb_0142_62b8_2175_6295_c58d;
    const PRIME: u128 = 0x0000_0000_0100_0000_0000_0000_0000_013b;
    let bytes = parts.iter().copied().flatten();
    bytes.fold(OFFSET, |hash, byte| {
        (hash ^ u128::from(*byte)).wrapping_mul(PRIME)
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::dotnet::metadata::read_compressed;

    #[test]
    fn compressed_integers() {
        for value in [0, 0x7F, 0x80, 0x3FFF, 0x4000, 0x1FFF_FFFF] {
            let mut data = vec![];
            push_unsigned(&mut data, value);
            assert_eq!(read_compressed(&data), Some((value, &[][..])));
        }
        // ECMA-335のII.23.2にある例
        for (value, expect) in [
            (3, &[0x06][..]),
            (-3, &[0x7B]),
            (64, &[0x80, 0x80]),
            (-64, &[0x01]),
            (8192, &[0xC0, 0x00, 0x40, 0x00]),
            (-8192, &[0x80, 0x01]),
            (0x0FFF_FFFF, &[0xDF, 0xFF, 0xFF, 0xFE]),
            (-0x1000_0000, &[0xC0, 0x00, 0x00, 0x01]),
        ] {
            let mut data = vec![];
            push_signed(&mut data, value);
            assert_eq!(data, expect, "{value}");
        }
    }

    #[test]
    fn stored_blocks() {
        assert_eq!(store(b"abc"), [1, 3, 0, 0xFC, 0xFF, b'a', b'b', b'c']);
        let data = vec![7; MAX_STORED + 1];
        let stored = store(&data);
        assert_eq!(stored[..5], [0, 0xFF, 0xFF, 0, 0]);
        assert_eq!(stored[5 + MAX_STORED..], [1, 1, 0, 0xFE, 0xFF, 7]);
    }

    #[test]
    fn heaps() {
        let mut heap = Heap::new();
        assert_eq!(heap.push_string("ab"), Some(1));
        assert_eq!(heap.push_string("c"), Some(4));
        assert_eq!(heap.push_string("ab"), Some(1));
        assert_eq!(heap.push_string(""), Some(0));
        assert_eq!(heap.finish(), b"\0ab\0c\0\0\0");
        let mut heap = Heap::new();
        assert_eq!(heap.push_blob(b"xy"), Some(1));
        assert_eq!(heap.push_blob(b""), Some(0));
        assert_eq!(heap.finish(), b"\0\x02xy");
    }
}
