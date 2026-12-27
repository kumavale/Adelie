//! エラーの場所の周りの、ソースの表示

use crate::error::printable;
use crate::syntax::token::Token;

/// 範囲の行がこれより多い場合は、途中を省略する
const MAX_LINES: usize = 8;
/// 省略する場合に表示する、最初の行と最後の行の数
const FIRST_LINES: usize = 5;
const LAST_LINES: usize = 2;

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
    let first = lines.next().unwrap_or_default();
    let indent = chars_before(first, begin.cur.start);
    if count == 1 {
        let target_width = width(chars_before(first, end.cur.end)) - width(indent);
        let marker = red(&"^".repeat(target_width.max(1)));
        snippet.push(Some(line), &shown(first));
        snippet.push(None, &format!("{}{marker}", " ".repeat(width(indent))));
        return snippet.text;
    }

    if indent.trim().is_empty() {
        snippet.push(Some(line), &format!("{} {}", red("/"), shown(first)));
    } else {
        let marker = "_".repeat(width(indent) + 1) + "^";
        snippet.push(Some(line), &format!("  {}", shown(first)));
        snippet.push(None, &format!(" {}", red(&marker)));
    }
    let mut last = "";
    for i in 1..count {
        last = lines.next().unwrap_or_default();
        if count <= MAX_LINES || i < FIRST_LINES || i >= count - LAST_LINES {
            snippet.push(Some(line + i), &format!("{} {}", red("|"), shown(last)));
        } else if i == FIRST_LINES {
            snippet.text += &format!("\n\x1b[34m{:<1$}\x1b[0m{2}", "...", digits + 3, red("|"));
        }
    }
    let target = chars_before(last, end.cur.end - 1);
    let marker = format!("|{}^", "_".repeat(width(target) + 1));
    snippet.push(None, &red(&marker));
    snippet.text
}

fn red(text: &str) -> String {
    format!("\x1b[31m{text}\x1b[0m")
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
fn width(line: &str) -> usize {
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
    fn text_before() {
        assert_eq!("", chars_before("日本語", 0));
        assert_eq!("日本", chars_before("日本語", 2));
        assert_eq!("日本語", chars_before("日本語", 5));
    }
}
