//! 定義の場所から、ソースに書いた宣言と説明を読む

use crate::doc::extract::is_hidden;
use crate::doc::reader::Reader;
use crate::error::Place;
use crate::lsp::position::{Lines, Position};
use crate::source::{Source, canonicalize};
use crate::standard;
use crate::syntax::keyword::Keyword;
use crate::syntax::token::{Delimiter, TokenKind};
use std::cell::OnceCell;
use std::collections::HashMap;
use std::ops::Range;
use std::path::{Path, PathBuf};

/// 表示する宣言の行数の上限。フィールドなどが多すぎる場合は、残りを省略する
const MAX_LINES: usize = 20;

/// 名前の説明
#[derive(Clone, Debug, Default, PartialEq, Eq, Hash)]
pub struct Description {
    /// 宣言したモジュールと、型やトレイト。1行に1つずつ書く
    pub owner: String,
    pub declaration: String,
    /// `///`に書いた説明
    pub docs: String,
}

impl Description {
    pub fn new(owner: String, declaration: String) -> Self {
        Description {
            owner,
            declaration,
            docs: String::new(),
        }
    }

    /// 宣言と、その前の行に、宣言した場所を書いたもの
    pub fn code(&self) -> String {
        let lines = [&*self.owner, &*self.declaration].into_iter();
        let lines = lines.filter(|line| !line.is_empty());
        lines.collect::<Vec<_>>().join("\n")
    }
}

/// 定義があるファイル
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum FileName {
    /// `canonicalize`したパス
    Disk(PathBuf),
    /// コンパイラに埋め込まれている標準ライブラリの、`std/vec.ad`のようなパス
    Std(&'static str),
}

/// プログラムと、それが使うライブラリの、全てのファイル。キーはパス
pub struct Files<'s>(HashMap<&'s str, File<'s>>);

pub struct File<'s> {
    source: &'s Source,
    /// ファイルを読み込んだモジュール
    module: Vec<String>,
    reader: OnceCell<Reader<'s>>,
    lines: OnceCell<Lines<'s>>,
    name: OnceCell<Option<FileName>>,
    /// `extern { .. }`の範囲
    foreign: OnceCell<Vec<Range<usize>>>,
}

impl<'s> Files<'s> {
    /// それぞれの最初のファイルと、その最も外側のモジュールのパス
    pub fn new(roots: impl IntoIterator<Item = (&'s Source, Vec<String>)>) -> Self {
        let mut files = Files(HashMap::new());
        for (source, module) in roots {
            files.add(source, module);
        }
        files
    }

    fn add(&mut self, source: &'s Source, module: Vec<String>) {
        let file = File {
            source,
            module,
            reader: OnceCell::new(),
            lines: OnceCell::new(),
            name: OnceCell::new(),
            foreign: OnceCell::new(),
        };
        for (idx, child) in &source.modules {
            self.add(child, file.module_at(*idx, Some(*idx)));
        }
        self.0.insert(&source.file.path, file);
    }

    pub fn get(&self, path: &str) -> Option<&File<'s>> {
        self.0.get(path)
    }

    /// `#[builtin]`で宣言した関数`name`の、名前の場所。`path`は、標準ライブラリのファイル
    pub fn find_builtin(&self, path: &str, name: &str) -> Option<Place> {
        let source = self.get(path)?.source;
        let kind = |idx: usize| source.tokens.get(idx).map(|token| &token.kind);
        let is_name =
            |idx: usize| matches!(kind(idx), Some(TokenKind::Identifier(other)) if other == name);
        // `builtin.ad`は、全体が`#[builtin]`のモジュールになっている
        let mut begin = 0;
        if path != standard::BUILTIN_FILE {
            let mut tokens = source.tokens.iter();
            begin = tokens.position(
                |token| matches!(&token.kind, TokenKind::Identifier(name) if name == "builtin"),
            )?;
        }
        let idx = (begin + 1..source.tokens.len())
            .find(|idx| is_name(*idx) && kind(idx - 1) == Some(&TokenKind::Keyword(Keyword::Fn)))?;
        Place::of(&source.tokens[idx..=idx])
    }
}

impl<'s> File<'s> {
    /// ディスクにあるファイルでも、標準ライブラリのファイルでもない場合は`None`
    pub fn name(&self) -> Option<&FileName> {
        let path = &self.source.file.path;
        let find = || {
            if Path::new(path).is_absolute() {
                return Some(FileName::Disk(canonicalize(path)));
            }
            let mut files = standard::FILES.iter();
            let (name, _) = files.find(|(name, _)| name == path)?;
            Some(FileName::Std(name))
        };
        self.name.get_or_init(find).as_ref()
    }

    pub fn is_std(&self) -> bool {
        matches!(self.name(), Some(FileName::Std(_)))
    }

    pub fn range(&self, bytes: &Range<usize>) -> [Position; 2] {
        let text = &self.source.file.text;
        let lines = self.lines.get_or_init(|| Lines::new(text));
        [bytes.start, bytes.end].map(|offset| lines.position(offset))
    }

    /// `extern { .. }`の中か
    pub fn is_foreign(&self, bytes: &Range<usize>) -> bool {
        let find = || {
            let (reader, tokens) = (self.reader(), &self.source.tokens);
            let blocks = tokens.iter().enumerate().filter_map(|(i, token)| {
                let is_block = token.kind == TokenKind::Keyword(Keyword::Extern)
                    && matches!(reader.kind_at(i + 1), TokenKind::OpenDelim(_));
                is_block.then(|| token.bytes.end..tokens[reader.skip_group(i + 1) - 1].bytes.end)
            });
            blocks.collect()
        };
        let mut foreign = self.foreign.get_or_init(find).iter();
        foreign.any(|block| block.contains(&bytes.start))
    }

    fn reader(&self) -> &Reader<'s> {
        self.reader.get_or_init(|| Reader::new(self.source))
    }

    /// `bytes`にあるトークンの位置
    fn find_token(&self, bytes: &Range<usize>) -> Option<usize> {
        let tokens = &self.source.tokens;
        let begin = tokens.partition_point(|token| token.bytes.start < bytes.start);
        let found = tokens[begin..].iter().position(|token| {
            // 空のトークンは、閉じていない括弧などを補ったもの
            token.bytes.start != bytes.start || !token.bytes.is_empty()
        });
        let idx = begin + found?;
        (tokens[idx].bytes == *bytes).then_some(idx)
    }

    /// 標準ライブラリにある、公開しているが、利用者が直接使うものではない項目か。`bytes`は、その名前の場所
    pub fn is_hidden(&self, bytes: &Range<usize>) -> bool {
        let keyword = || self.find_token(bytes)?.checked_sub(1);
        self.is_std()
            && keyword().is_some_and(|keyword| {
                let mut reader = self.reader().clone();
                reader.idx = begin_of_attributes(&reader, begin_of_item(&reader, keyword));
                is_hidden(&reader.attributes())
            })
    }

    /// 関数や型などの宣言。`bytes`は、その名前の場所
    pub fn item(&self, bytes: &Range<usize>) -> Option<Description> {
        let name = self.find_token(bytes)?;
        let keyword = name.checked_sub(1)?;
        let mut reader = self.reader().clone();
        let vis = begin_of_item(&reader, keyword);
        reader.idx = begin_of_attributes(&reader, vis);
        let docs = reader.docs_before(reader.idx);
        let attrs = reader.attributes();
        reader.idx = keyword;
        let is_builtin = |name: &str| attrs.iter().any(|(attr, _)| attr == name);
        let text = match reader.kind() {
            TokenKind::Keyword(Keyword::Fn) => reader.function(vis, String::new()).declaration,
            TokenKind::Keyword(Keyword::Struct | Keyword::Class) => {
                let is_lang = self.is_std() && is_builtin("lang");
                reader.of_struct(vis, is_lang, self.is_std()).0
            }
            TokenKind::Keyword(Keyword::Enum) => reader.of_enum(vis).0,
            TokenKind::Keyword(Keyword::Trait) => {
                let item = reader.of_trait(vis, String::new(), String::new());
                item.declaration
            }
            TokenKind::Identifier(keyword) if keyword == "const" => {
                reader.constant(vis, String::new()).declaration
            }
            TokenKind::Identifier(keyword) if keyword == "type" => {
                reader.alias(vis, String::new()).declaration
            }
            _ => return None,
        };
        Some(self.describe(name, &text, docs))
    }

    /// `enum`の値
    pub fn variant(&self, bytes: &Range<usize>) -> Option<Description> {
        let name = self.find_token(bytes)?;
        let reader = self.reader();
        let end = reader.find_from(name, |kind| *kind == TokenKind::Comma);
        Some(self.describe(name, &reader.text(name..end), self.docs_of(name)))
    }

    /// フィールド。`text`は、表示する宣言
    pub fn field(&self, bytes: &Range<usize>, text: &str) -> Option<Description> {
        let name = self.find_token(bytes)?;
        let begin = begin_of_item(self.reader(), name);
        let text = match begin == name {
            true => text.to_string(),
            false => format!("{} {text}", self.reader().text(begin..name)),
        };
        Some(self.describe(name, &text, self.docs_of(name)))
    }

    /// 型引数の宣言と条件
    pub fn type_param(&self, bytes: &Range<usize>) -> Option<Description> {
        let name = self.find_token(bytes)?;
        let reader = self.reader();
        let mut end = name;
        loop {
            end = match reader.kind_at(end) {
                TokenKind::Lt => reader.skip_generics(end).max(end + 1),
                TokenKind::Comma | TokenKind::Gt | TokenKind::Shr | TokenKind::Eof => break,
                _ => reader.skip_group(end),
            };
        }
        Some(Description::new(String::new(), reader.text(name..end)))
    }

    /// モジュール。`bytes`は、`mod foo { .. }`の`foo`の場所か、ファイルの始まり
    pub fn module(&self, bytes: &Range<usize>) -> Option<Description> {
        let (module, before, line) = if bytes.is_empty() {
            (self.module.clone(), String::new(), 0)
        } else {
            let name = self.find_token(bytes)?;
            let token = self.source.tokens.get(name + 1)?;
            (
                self.module_at(name, Some(name)),
                self.docs_of(name - 1),
                token.line,
            )
        };
        let docs = [before, self.reader().docs_inside(line)];
        let docs = docs.into_iter().filter(|docs| !docs.is_empty());
        Some(Description {
            docs: docs.collect::<Vec<_>>().join("\n\n"),
            ..Description::new(String::new(), format!("mod {}", module.join("::")))
        })
    }

    /// `name`にある名前の宣言の前に書いた説明
    fn docs_of(&self, name: usize) -> String {
        let reader = self.reader();
        reader.docs_before(begin_of_attributes(reader, begin_of_item(reader, name)))
    }

    /// 宣言`text`と、それがある場所。`idx`は、宣言に含まれるトークンの位置
    fn describe(&self, idx: usize, text: &str, docs: String) -> Description {
        let module = self.module_at(idx, None).join("::");
        let owner = self.owner(idx).unwrap_or_default();
        let lines = [&*module, &*owner].into_iter();
        let lines = lines.filter(|line| !line.is_empty());
        Description {
            docs,
            ..Description::new(lines.collect::<Vec<_>>().join("\n"), shorten(text))
        }
    }

    /// `idx`のトークンがあるモジュール。`name`は、さらにその中のモジュールの名前のトークンの位置
    fn module_at(&self, idx: usize, name: Option<usize>) -> Vec<String> {
        let tokens = &self.source.tokens;
        let inner = self.enclosing(idx).into_iter().filter_map(|open| {
            let is_mod = tokens.get(open.checked_sub(2)?)?.kind == TokenKind::Keyword(Keyword::Mod);
            is_mod.then_some(open - 1)
        });
        let names = inner.chain(name).filter_map(|idx| match &tokens[idx].kind {
            TokenKind::Identifier(name) => Some(name.clone()),
            _ => None,
        });
        self.module.iter().cloned().chain(names).collect()
    }

    /// `idx`のトークンを囲む`{`の位置。外側から順番に並べる
    fn enclosing(&self, idx: usize) -> Vec<usize> {
        let mut opened = vec![];
        for (i, token) in self.source.tokens[..idx].iter().enumerate() {
            match token.kind {
                TokenKind::OpenDelim(delimiter) => opened.push((i, delimiter)),
                TokenKind::CloseDelim(_) => drop(opened.pop()),
                _ => (),
            }
        }
        opened.retain(|(_, delimiter)| *delimiter == Delimiter::Brace);
        opened.into_iter().map(|(i, _)| i).collect()
    }

    /// `idx`のトークンがある、`impl<T> Vec<T>`や`struct Point`など
    fn owner(&self, idx: usize) -> Option<String> {
        let reader = self.reader();
        for open in self.enclosing(idx).into_iter().rev() {
            let begin = begin_of_header(reader, open);
            let mut header = reader.clone();
            header.idx = begin;
            header.visibility();
            match header.kind() {
                TokenKind::Keyword(
                    Keyword::Impl
                    | Keyword::Trait
                    | Keyword::Enum
                    | Keyword::Struct
                    | Keyword::Class,
                ) => return Some(reader.text(begin..open)),
                TokenKind::Keyword(Keyword::Fn | Keyword::Mod) => return None,
                // `enum`の値のフィールドの場合など
                _ => (),
            }
        }
        None
    }
}

/// `keyword`から始まる宣言の、`pub`があればその位置。なければ`keyword`になる
pub fn begin_of_item(reader: &Reader, keyword: usize) -> usize {
    let is_pub = |idx: usize| *reader.kind_at(idx) == TokenKind::Keyword(Keyword::Pub);
    match previous_group(reader, keyword, Delimiter::Parenthesis).unwrap_or(keyword) {
        0 => keyword,
        begin if is_pub(begin - 1) => begin - 1,
        _ => keyword,
    }
}

/// `begin`から始まる宣言の、`#[derive(..)]`などがあればその位置
pub fn begin_of_attributes(reader: &Reader, begin: usize) -> usize {
    let mut begin = begin;
    while let Some(open) = previous_group(reader, begin, Delimiter::Bracket)
        && open > 0
        && *reader.kind_at(open - 1) == TokenKind::Pound
    {
        begin = open - 1;
    }
    begin
}

/// `impl<T> Vec<T> { .. }`などの、始まりの位置。`open`は、`{`の位置
fn begin_of_header(reader: &Reader, open: usize) -> usize {
    let mut begin = open;
    while let Some(last) = begin.checked_sub(1) {
        begin = match reader.kind_at(last) {
            TokenKind::Semi | TokenKind::OpenDelim(_) | TokenKind::CloseDelim(Delimiter::Brace) => {
                break;
            }
            TokenKind::CloseDelim(delimiter) => match previous_group(reader, begin, *delimiter) {
                Some(0) | None => break,
                Some(open) if *reader.kind_at(open - 1) == TokenKind::Pound => break,
                Some(open) => open,
            },
            _ => last,
        };
    }
    begin
}

/// `end`の直前に閉じ括弧`delimiter`がある場合は、対応する開き括弧の位置
pub fn previous_group(reader: &Reader, end: usize, delimiter: Delimiter) -> Option<usize> {
    let last = end.checked_sub(1)?;
    if *reader.kind_at(last) != TokenKind::CloseDelim(delimiter) {
        return None;
    }
    let mut depth = 0usize;
    (0..end).rev().find(|idx| {
        match reader.kind_at(*idx) {
            TokenKind::CloseDelim(_) => depth += 1,
            TokenKind::OpenDelim(_) => depth = depth.saturating_sub(1),
            _ => (),
        }
        depth == 0
    })
}

/// 長すぎる宣言の、途中の行を省略する
fn shorten(text: &str) -> String {
    let lines = text.lines().collect::<Vec<_>>();
    if lines.len() <= MAX_LINES {
        return text.to_string();
    }
    let mut shown = lines[..MAX_LINES - 2].to_vec();
    shown.extend(["    ..", lines[lines.len() - 1]]);
    shown.join("\n")
}
