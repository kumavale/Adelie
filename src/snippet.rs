//! エラーの場所の周りの、ソースの表示

use crate::error::printable;
use crate::syntax::token::{Token, TokenKind};

/// 範囲の行がこれより多い場合は、途中を省略する
const MAX_LINES: usize = 8;
/// 省略する場合に表示する、最初の行と最後の行の数
const FIRST_LINES: usize = 5;
const LAST_LINES: usize = 2;
/// 行の文字数がこれより多い場合は、エラーの場所の周りだけを表示する
const MAX_LENGTH: usize = 200;

struct Snippet {
    text: String,
    /// 行番号の桁数
    digits: usize,
}

impl Snippet {
    /// 1行を追加する。`line`は、ソースの行の場合の行番号
    fn push(&mut self, line: Option<usize>, content: &str) {
        let line = line.map_or(String::new(), |line| line.to_string());
        let digits = self.digits;
        self.text += &format!("\n\x1b[34m{line:>digits$} |\x1b[0m {content}");
    }
}

/// 出力するプログラムが、実行中のエラーなどに表示する、`token`の先頭の位置。e.g. `src/main.ad:2:5`
pub fn position(token: &[Token]) -> String {
    let first = &token[0];
    format!(
        "{}:{}:{}",
        first.file.recorded_path,
        first.line,
        first.cur.start + 1
    )
}

/// `name!(..)`の、`(`と`)`の間の引数
pub fn macro_args(token: &[Token]) -> &[Token] {
    match token {
        [_, _, _, args @ .., last, _] if last.kind == TokenKind::Comma => args,
        [_, _, _, args @ .., _] => args,
        _ => &[],
    }
}

/// ソースに書いてあるとおりの式。改行は1つの空白にする
pub fn source_text(token: &[Token]) -> String {
    let Some(first) = token.first() else {
        return String::new();
    };
    let lines = token.chunk_by(|left, right| left.line == right.line);
    let mut rest = first.file.text.lines().skip(first.line - 1);
    let mut next_line = first.line;
    lines
        .map(|line| {
            let (begin, end) = (&line[0], &line[line.len() - 1]);
            let content = rest.nth(begin.line - next_line).unwrap_or_default();
            next_line = begin.line + 1;
            let range = begin.cur.start..end.cur.end;
            content
                .chars()
                .skip(range.start)
                .take(range.len())
                .collect()
        })
        .collect::<Vec<String>>()
        .join(" ")
}

/// エラーの場所と、その範囲を示したソース。`token`が空の場合は、空の文字列を返す。
///
/// ```text
///  --> main.ad:2:5
/// 2 | /     if x {
/// 3 | |         1
/// 4 | |     }
///   | |_____^
/// ```
pub fn snippet(token: &[Token]) -> String {
    let (Some(begin), Some(end)) = (token.first(), token.last()) else {
        return String::new();
    };
    let digits = end.line.to_string().len();
    let path = printable(&begin.file.path);
    let (line, col) = (begin.line, begin.cur.start + 1);
    let mut snippet = Snippet {
        text: format!("\x1b[34m{:>digits$}-->\x1b[0m {path}:{line}:{col}", ""),
        digits,
    };

    let count = (end.line + 1).saturating_sub(line).max(1);
    // ファイルの終わりにある空の行は、`lines`に含まれない
    let mut lines = begin.file.text.lines().skip(line - 1);
    let (first, start) = shorten(lines.next().unwrap_or_default(), begin.cur.start);
    let indent = chars_before(&first, start);
    if count == 1 {
        let length = end.cur.end.saturating_sub(begin.cur.start);
        let target_width = width(chars_before(&first, start + length)) - width(indent);
        let marker = red(&"^".repeat(target_width.max(1)));
        snippet.push(Some(line), &shown(&first));
        snippet.push(None, &format!("{}{marker}", " ".repeat(width(indent))));
        return snippet.text;
    }

    if indent.trim().is_empty() {
        snippet.push(Some(line), &format!("{} {}", red("/"), shown(&first)));
    } else {
        let marker = "_".repeat(width(indent) + 1) + "^";
        snippet.push(Some(line), &format!("  {}", shown(&first)));
        snippet.push(None, &format!(" {}", red(&marker)));
    }
    let (mut last, mut last_end) = (String::new(), 0);
    for i in 1..count {
        let text = lines.next().unwrap_or_default();
        if count <= MAX_LINES || i < FIRST_LINES || i >= count - LAST_LINES {
            let is_last = i == count - 1;
            (last, last_end) = shorten(text, if is_last { end.cur.end - 1 } else { 0 });
            snippet.push(Some(line + i), &format!("{} {}", red("|"), shown(&last)));
        } else if i == FIRST_LINES {
            snippet.text += &format!("\n\x1b[34m{:<1$}\x1b[0m{2}", "...", digits + 3, red("|"));
        }
    }
    let target = chars_before(&last, last_end);
    let marker = format!("|{}^", "_".repeat(width(target) + 1));
    snippet.push(None, &red(&marker));
    snippet.text
}

fn red(text: &str) -> String {
    format!("\x1b[31m{text}\x1b[0m")
}

/// 長い行の場合は、`position`文字目の周りだけを残して、他の部分を省略する。その行と、その中での位置を返す。
/// 1行に多くのエラーがある場合に、表示する量が行の長さの2乗に比例して増えるのを防ぐ
fn shorten(line: &str, position: usize) -> (String, usize) {
    let is_long = line.chars().nth(MAX_LENGTH).is_some();
    let start = if is_long {
        position.saturating_sub(MAX_LENGTH / 2)
    } else {
        0
    };
    let rest = &line[chars_before(line, start).len()..];
    let text = chars_before(rest, MAX_LENGTH);
    let omitted = |is_omitted| if is_omitted { "..." } else { "" };
    let (before, after) = (omitted(start > 0), omitted(text.len() < rest.len()));
    (
        format!("{before}{text}{after}"),
        position - start + before.len(),
    )
}

/// `line`の、`count`文字目より前の部分
fn chars_before(line: &str, count: usize) -> &str {
    let end = line.char_indices().nth(count);
    end.map_or(line, |(i, _)| &line[..i])
}

/// 端末に表示する文字。タブの幅は端末や位置によって変わるので、空白に置き換える
fn shown(line: &str) -> String {
    printable(line).replace('\t', "    ")
}

/// 端末に表示した時の幅
pub fn width(line: &str) -> usize {
    shown(line).chars().map(char_width).sum()
}

/// 半角文字の幅を1とした、文字の幅。
/// よく使われる文字だけを区別する。端末によって幅が違う文字は、1とみなす
fn char_width(c: char) -> usize {
    match c {
        // 前の文字に重ねる文字、幅のない文字
        '\u{300}'..='\u{36f}'
        | '\u{200b}'..='\u{200d}'
        | '\u{20d0}'..='\u{20ff}'
        | '\u{3099}'..='\u{309a}'
        | '\u{fe00}'..='\u{fe0f}'
        | '\u{feff}' => 0,
        // ハングル、漢字、かな、全角の記号、絵文字
        '\u{1100}'..='\u{115f}'
        | '\u{2e80}'..='\u{303e}'
        | '\u{3041}'..='\u{a4cf}'
        | '\u{a960}'..='\u{a97f}'
        | '\u{ac00}'..='\u{d7a3}'
        | '\u{f900}'..='\u{faff}'
        | '\u{fe30}'..='\u{fe6f}'
        | '\u{ff00}'..='\u{ff60}'
        | '\u{ffe0}'..='\u{ffe6}'
        | '\u{1f300}'..='\u{1f64f}'
        | '\u{1f680}'..='\u{1f6ff}'
        | '\u{1f900}'..='\u{1f9ff}'
        | '\u{20000}'..='\u{3fffd}' => 2,
        _ => 1,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn width_of_text() {
        assert_eq!(0, width(""));
        assert_eq!(5, width("a = 1"));
        assert_eq!(9, width("\tx = 1"));
        assert_eq!(8, width("日本語、"));
        assert_eq!(2, width("か\u{3099}"));
        assert_eq!(3, width("ｱa\u{1b}"));
        assert_eq!(2, width("🐧"));
    }

    #[test]
    fn long_lines() {
        let line = "a".repeat(100) + "日本" + &"b".repeat(150);
        let check = |line: &str, position, expect: (&str, usize)| {
            assert_eq!((expect.0.to_string(), expect.1), shorten(line, position));
        };
        check(&line[..100], 99, (&line[..100], 99));
        check(&line, 0, (&format!("{}...", chars_before(&line, 200)), 0));
        check(
            &line,
            100,
            (&format!("{}...", chars_before(&line, 200)), 100),
        );
        let end = format!("...{}日本{}", "a".repeat(50), "b".repeat(148));
        check(&line, 150, (&(end.clone() + "..."), 103));
        check(
            &line,
            152,
            (
                &format!("...{}日本{}", "a".repeat(48), "b".repeat(150)),
                103,
            ),
        );
        check(&line, 252, (&format!("...{}", "b".repeat(100)), 103));
    }

    #[test]
    fn text_before() {
        assert_eq!("", chars_before("日本語", 0));
        assert_eq!("日本", chars_before("日本語", 2));
        assert_eq!("日本語", chars_before("日本語", 5));
    }
}
