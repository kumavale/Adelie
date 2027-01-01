//! 名前の変更
//!
//! 変更した後のプログラムをもう一度調べて、新しい誤りがなく、全ての名前が前と同じものを指すことを確かめる。
//! 別の変数と同じ名前になる場合など、プログラムの意味が変わる変更はしない

use crate::check::Sources;
use crate::error::Errors;
use crate::lsp::declaration::FileName;
use crate::lsp::edit::{Edits, TextEdit, apply};
use crate::lsp::index::{Definition, Index, Location, Subject};
use crate::lsp::position::{Lines, Position};
use crate::lsp::project::Target;
use crate::lsp::worker::{Checked, Severity, check};
use crate::source::{self, EditedFiles, Source};
use crate::syntax::keyword::Keyword;
use crate::syntax::lexer::is_variable_name;
use crate::syntax::token::{Token, TokenKind};
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::sync::Arc;

/// `Point { x }`を、`Point { x: new }`か`Point { new: x }`に変える時の区切り
const SEPARATOR: &str = ": ";

/// 名前を変更する要求
pub struct Rename {
    /// 前回調べたプログラム。`edited`の内容を調べたもの
    pub programs: Vec<Arc<Checked>>,
    pub edited: EditedFiles,
    /// 名前があるファイルの、`canonicalize`したパス
    pub file: PathBuf,
    pub position: Position,
    pub new_name: String,
}

/// `position`にある名前の範囲。変更できないことが分かっている場合は、その理由。
/// 変更できるかどうかは、`rename`でさらに調べる
pub fn prepare(
    programs: &[Arc<Checked>],
    text: &str,
    file: &Path,
    position: Position,
) -> Result<[Position; 2], String> {
    let indexes = indexes(programs);
    let (range, definition) = find(&indexes, file, position)?;
    let name = text_at(text, range);
    if !is_writable(name) {
        return Err(format!("`{name}` is a keyword, so it cannot be renamed"));
    }
    let subject = Subject::of(definition, &indexes, true);
    match find_fixed(definition, &subject, name) {
        Some(reason) if !imports_as(&tokenize(text), name) => Err(reason),
        _ => Ok(range),
    }
}

/// 名前を変更する編集。変更できない場合は、その理由
pub fn rename(request: &Rename, std_source: &Source) -> Result<Edits, String> {
    let Rename {
        programs,
        edited,
        file,
        position,
        new_name,
    } = request;
    let indexes = indexes(programs);
    let (range, definition) = find(&indexes, file, *position)?;
    let text = edited.0.get(file).map_or("", |text| text);
    let name = text_at(text, range);
    if !is_writable(name) {
        return Err(format!("`{name}` is a keyword, so it cannot be renamed"));
    }
    if name == new_name {
        return Ok(Edits::default());
    }
    if !new_name
        .chars()
        .all(|c| c.is_ascii_alphanumeric() || c == '_')
        || !new_name.starts_with(|c: char| !c.is_ascii_digit())
    {
        return Err(format!(
            "`{new_name}` is not a valid name. Use only ASCII letters, digits and `_`"
        ));
    }
    if !is_writable(new_name) {
        return Err(format!(
            "`{new_name}` is a keyword, so it cannot be used as a name"
        ));
    }
    let sources = programs.iter().map(|program| match &program.target {
        Target::Program { main, .. } => Sources::load_broken(main, edited).ok(),
        Target::Single { .. } => None,
    });
    let sources = sources.collect::<Vec<_>>();
    let files = sources.iter().map(|sources| {
        let mut files = HashMap::new();
        for (source, _) in sources.iter().flat_map(Sources::roots) {
            add_files(source, &mut files);
        }
        files
    });
    let files = files.collect::<Vec<_>>();

    let subject = Subject::of(definition, &indexes, true);
    let mut edits = Edits::default();
    let mut is_imported_as = false;
    for (index, files) in indexes.iter().zip(&files) {
        let mut renamed = HashSet::new();
        for (path, other) in index.references(&subject) {
            let changed = || {
                let path = path.file_name().unwrap_or_default().display();
                format!("`{path}` was changed. Save the files, and try again")
            };
            let source = files.get(path).ok_or_else(changed)?;
            let text = text_at(&source.file.text, other.range);
            // `use a::b as c;`の`c`と、`Self`も、`b`を指す
            if text != name {
                continue;
            }
            let (definition, field) = index.definitions(other);
            let text = match field {
                Some(_) if subject.contains(definition) => format!("{name}{SEPARATOR}{new_name}"),
                Some(_) => format!("{new_name}{SEPARATOR}{name}"),
                None => new_name.clone(),
            };
            let edit = TextEdit {
                range: other.range,
                text,
            };
            if !edits.add(path, edit) {
                return Err(changed());
            }
            renamed.insert(path);
        }
        is_imported_as |= renamed
            .iter()
            .any(|path| imports_as(&files[*path].tokens, name));
    }
    if let Some(reason) = find_fixed(definition, &subject, name)
        && !is_imported_as
    {
        return Err(reason);
    }
    for (program, files) in programs.iter().zip(&files) {
        if program.is_broken()
            && let Some(place) = find_unknown(&program.index, files, name)
        {
            return Err(format!(
                "`{name}` at {place} may also have to be renamed, but it is unknown what it refers to, because the program has errors. Fix them first"
            ));
        }
    }
    let mut renamed = edited.clone();
    for (path, edits) in edits.iter() {
        let mut sources = files.iter().filter_map(|files| files.get(path));
        let text = sources.next().map_or("", |source| &source.file.text);
        renamed.0.insert(path.clone(), apply(text, edits).into());
    }
    for (program, files) in programs.iter().zip(&files) {
        if edits.iter().any(|(path, _)| files.contains_key(path)) {
            let checked = check(&program.target, &renamed, std_source);
            verify(program, &checked, &edits, new_name)?;
        }
    }
    Ok(edits)
}

fn indexes(programs: &[Arc<Checked>]) -> Vec<&Index> {
    programs.iter().map(|program| &program.index).collect()
}

fn find<'i>(
    indexes: &[&'i Index],
    file: &Path,
    position: Position,
) -> Result<([Position; 2], &'i Definition), String> {
    let mut found = indexes
        .iter()
        .filter_map(|index| index.find(file, position));
    let (name, definition) = found
        .next()
        .ok_or("there is no name that can be renamed here")?;
    Ok((name.range, definition))
}

fn text_at(text: &str, range: [Position; 2]) -> &str {
    let lines = Lines::new(text);
    let [start, end] = range.map(|position| lines.offset(position));
    text.get(start..end).unwrap_or_default()
}

/// 変数や型などの名前として書けるか
fn is_writable(name: &str) -> bool {
    is_variable_name(name) && name != "self" && name != "_"
}

fn tokenize(text: &str) -> Vec<Token> {
    let errors = Rc::new(RefCell::new(Errors::new()));
    source::tokenize(String::new(), text.to_string(), &errors).tokens
}

/// キーは、`canonicalize`したパス
fn add_files<'s>(source: &'s Source, files: &mut HashMap<PathBuf, &'s Source>) {
    files.insert(source::canonicalize(&source.file.path), source);
    for module in source.modules.values() {
        add_files(module, files);
    }
}

/// `subject`の宣言が、プログラムの中にないか、ファイルの名前になる場合は、`name`を変更できない理由
fn find_fixed(definition: &Definition, subject: &Subject, name: &str) -> Option<String> {
    if definition.is_foreign {
        return Some(format!(
            "`{name}` is declared in `extern` with the name in the .NET library, so it cannot be renamed"
        ));
    }
    let Subject::Declared(places) = subject else {
        return Some(format!(
            "`{name}` is declared in a .NET library, so it cannot be renamed"
        ));
    };
    places.iter().find_map(|(file, range)| match file {
        FileName::Std(_) => Some(format!(
            "`{name}` is declared in the standard library, so it cannot be renamed"
        )),
        FileName::Disk(path) if range[0] == range[1] => Some(format!(
            "the name of the module `{name}` comes from `{}`, so it cannot be renamed here",
            path.file_name().unwrap_or_default().display()
        )),
        FileName::Disk(_) => None,
    })
}

/// `use a::b as name;`があるか
fn imports_as(tokens: &[Token], name: &str) -> bool {
    let mut is_import = false;
    tokens.iter().enumerate().any(|(i, token)| {
        match &token.kind {
            TokenKind::Keyword(Keyword::Use) => is_import = true,
            TokenKind::Semi => is_import = false,
            TokenKind::Identifier(other) => {
                let before = i.checked_sub(1).map(|i| &tokens[i].kind);
                let is_after_as = before == Some(&TokenKind::Keyword(Keyword::As));
                return is_import && is_after_as && other == name;
            }
            _ => (),
        }
        false
    })
}

/// 何を指すかが分からない`name`の場所
fn find_unknown(index: &Index, files: &HashMap<PathBuf, &Source>, name: &str) -> Option<String> {
    let mut known = HashSet::new();
    for (path, name) in index.names() {
        known.insert((path, name.range[0]));
    }
    files.iter().find_map(|(path, source)| {
        let lines = Lines::new(&source.file.text);
        let mut tokens = source.tokens.iter();
        let unknown = tokens.find(|token| {
            matches!(&token.kind, TokenKind::Identifier(other) if other == name)
                && !known.contains(&(path, lines.position(token.bytes.start)))
        })?;
        Some(show_place(path, lines.position(unknown.bytes.start)))
    })
}

fn show_place(path: &Path, position: Position) -> String {
    let name = path.file_name().unwrap_or_default().display();
    format!("{name}:{}", position.line + 1)
}

/// `old`に`edits`を適用した`new`に、新しい誤りがなく、全ての名前が前と同じものを指すことを確かめる
fn verify(old: &Checked, new: &Checked, edits: &Edits, new_name: &str) -> Result<(), String> {
    let shift = Shift(edits);
    let old_errors = old.diagnostics.iter().map(|(path, error)| {
        let position = shift.position(path, error.range[0]);
        (path, position, error.code)
    });
    let old_errors = old_errors.collect::<Vec<_>>();
    let mut errors = new.diagnostics.iter().filter(|(path, error)| {
        error.severity == Severity::Error
            && !old_errors.contains(&(path, error.range[0], error.code))
    });
    if let Some((path, error)) = errors.next() {
        let message = error.message.lines().next().unwrap_or_default();
        let place = show_place(path, error.range[0]);
        return Err(format!(
            "renaming it to `{new_name}` causes an error at {place}: {message}"
        ));
    }
    let shifted = shift.references(&old.index);
    let mut found = HashMap::new();
    for (file, name) in new.index.names() {
        let (definition, field) = new.index.definitions(name);
        let places = (start_of(definition), field.and_then(start_of));
        found.insert((file.clone(), name.range[0]), places);
    }
    let different = shifted
        .iter()
        .filter(|(place, expect)| found.get(place) != Some(expect));
    let different = different.map(|(place, _)| place);
    let added = found.keys().filter(|place| !shifted.contains_key(place));
    let Some((path, position)) = different.chain(added).min() else {
        return Ok(());
    };
    Err(format!(
        "renaming it to `{new_name}` changes what the name at {} refers to",
        show_place(path, *position)
    ))
}

/// 名前が指すものを宣言した、ファイルと位置
type Start = Option<(FileName, Position)>;

fn start_of(definition: &Definition) -> Start {
    let (file, range): &Location = definition.place.as_ref()?;
    Some((file.clone(), range[0]))
}

/// 編集した後の位置に変える
struct Shift<'e>(&'e Edits);

impl Shift<'_> {
    fn position(&self, file: &Path, position: Position) -> Position {
        let edits = self.0.of(file).iter();
        let edits = edits.filter(|edit| {
            edit.range[1].line == position.line && edit.range[1].character <= position.character
        });
        let (mut added, mut removed) = (0, 0);
        for TextEdit { range, text } in edits {
            added += text.encode_utf16().count();
            removed += range[1].character - range[0].character;
        }
        Position {
            character: position.character + added - removed,
            ..position
        }
    }

    /// `Point { x }`を`Point { x: y }`に変える場合の、`y`の、`x`からの距離
    fn split(&self, file: &Path, position: Position) -> Option<usize> {
        let mut edits = self.0.of(file).iter();
        let edit = edits.find(|edit| edit.range[0] == position)?;
        Some(edit.text.find(SEPARATOR)? + SEPARATOR.len())
    }

    /// 宣言の位置。変数の宣言を兼ねる`Point { x }`の場合は、分けた後の、変数の位置
    fn start(&self, definition: &Definition) -> Start {
        let (file, start) = start_of(definition)?;
        let FileName::Disk(path) = &file else {
            return Some((file, start));
        };
        let mut shifted = self.position(path, start);
        shifted.character += self.split(path, start).unwrap_or(0);
        Some((file, shifted))
    }

    /// 編集した後に、名前がある場所と、それが指すはずのもの
    fn references(&self, index: &Index) -> HashMap<(PathBuf, Position), (Start, Start)> {
        let mut references = HashMap::new();
        for (file, name) in index.names() {
            let (definition, field) = index.definitions(name);
            let mut position = self.position(file, name.range[0]);
            let mut field = field.and_then(|field| self.start(field));
            if let Some(distance) = self.split(file, name.range[0]) {
                references.insert((file.clone(), position), (field.take(), None));
                position.character += distance;
            }
            references.insert((file.clone(), position), (self.start(definition), field));
        }
        references
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::STACK_SIZE;
    use crate::syntax::parser::MainFunction;
    use std::num::NonZero;
    use std::sync::Mutex;
    use std::{fs, slice, thread};

    /// いくつおきの名前を変更するか。全ての名前で調べる場合は、1にする
    const STEP: usize = 997;

    /// 変更できない理由の中で、正しいもの
    const REASONS: &[&str] = &[
        "is declared in a .NET library",
        "is declared in the standard library",
        "is declared in `extern`",
        "comes from",
    ];

    /// 名前の書き方を変えないように、`name`に付け加える
    fn new_name(name: &str) -> String {
        let has_lower = name.contains(|c: char| c.is_ascii_lowercase());
        match name.starts_with(|c: char| c.is_ascii_uppercase()) {
            true if has_lower || name.len() == 1 => format!("{name}Renamed"),
            true => format!("{name}_RENAMED"),
            false => format!("{name}_renamed"),
        }
    }

    /// `tests`と`examples`に書いた名前を変更しても、プログラムの意味が変わらない
    #[test]
    fn written_names() {
        let root = env!("CARGO_MANIFEST_DIR").replace('\\', "/");
        let list = |dir: &str| {
            let entries = fs::read_dir(format!("{root}/{dir}")).unwrap();
            entries.map(|entry| entry.unwrap().file_name().into_string().unwrap())
        };
        let tests = list("tests").filter(|name| name.ends_with(".ad"));
        let tests = tests.map(|name| format!("{root}/tests/{name}"));
        let examples = list("examples").map(|name| format!("{root}/examples/{name}/src/main.ad"));
        let examples = examples.filter(|path| Path::new(path).exists());
        let mut paths = tests.chain(examples).collect::<Vec<_>>();
        paths.sort();
        let paths = Mutex::new(paths.into_iter().enumerate().collect::<Vec<_>>());
        let failures = Mutex::new(vec![]);
        let run = || {
            let errors = Rc::new(RefCell::new(Errors::new()));
            let std_source = source::load_std(&errors);
            loop {
                let Some((i, main)) = paths.lock().unwrap().pop() else {
                    return;
                };
                let file = source::canonicalize(&main);
                let text = fs::read_to_string(&main).unwrap();
                let edited = EditedFiles([(file.clone(), text.as_str().into())].into());
                let target = Target::Program {
                    main: main.clone(),
                    main_function: MainFunction::Optional,
                };
                let program = Arc::new(check(&target, &edited, &std_source));
                // Windowsだけで使えるもの
                if program.is_broken() && !cfg!(windows) {
                    continue;
                }
                assert!(!program.is_broken(), "{main}");
                let names = program.index.names().filter(|(path, _)| **path == file);
                let ranges = names.map(|(_, name)| name.range).collect::<Vec<_>>();
                for range in ranges.iter().skip(i * 29 % STEP).step_by(STEP) {
                    let name = text_at(&text, *range);
                    let prepared = prepare(slice::from_ref(&program), &text, &file, range[0]).err();
                    let request = Rename {
                        programs: vec![Arc::clone(&program)],
                        edited: edited.clone(),
                        file: file.clone(),
                        position: range[0],
                        new_name: new_name(name),
                    };
                    let reason = match rename(&request, &std_source) {
                        Ok(edits) => {
                            assert!(edits.iter().count() > 0);
                            assert_eq!(prepared, None);
                            continue;
                        }
                        Err(reason) => reason,
                    };
                    let is_expected = !is_writable(name)
                        || prepared.as_ref() == Some(&reason)
                            && REASONS.iter().any(|other| reason.contains(other));
                    if !is_expected {
                        let place = show_place(&file, range[0]);
                        failures
                            .lock()
                            .unwrap()
                            .push(format!("{place}: `{name}`: {reason}"));
                    }
                }
            }
        };
        thread::scope(|scope| {
            for _ in 0..thread::available_parallelism().map_or(1, NonZero::get) {
                let builder = thread::Builder::new().stack_size(STACK_SIZE);
                builder.spawn_scoped(scope, run).unwrap();
            }
        });
        assert_eq!(failures.into_inner().unwrap(), [""; 0]);
    }
}
