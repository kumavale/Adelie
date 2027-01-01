//! 説明に書いたリンク

/// `[name](url)`
struct Link<'t> {
    before: &'t str,
    name: &'t str,
    url: &'t str,
    after: &'t str,
}

impl<'t> Link<'t> {
    /// `text`の最初のリンク
    fn find(text: &'t str) -> Option<Self> {
        let middle = text.find("](")?;
        let begin = text[..middle].rfind('[')?;
        let end = middle + text[middle..].find(')')?;
        Some(Link {
            before: &text[..begin],
            name: &text[begin + 1..middle],
            url: &text[middle + 2..end],
            after: &text[end + 1..],
        })
    }
}

/// `is_removed`が`true`になるURLのリンクを、名前だけにする
pub fn remove_links(text: &str, is_removed: impl Fn(&str) -> bool) -> String {
    let mut result = String::new();
    let mut rest = text;
    while let Some(link) = Link::find(rest) {
        if is_removed(link.url) {
            result += link.before;
            result += link.name;
        } else {
            result += &rest[..rest.len() - link.after.len()];
        }
        rest = link.after;
    }
    result + rest
}

/// `adelie doc`が作る他のページなどへのリンクを、名前だけにする。エディタでは開けない
pub fn remove_page_links(docs: &str) -> String {
    let remove = |text: &str| remove_links(text, |url| !url.contains("://"));
    let mut result = String::new();
    let mut text = String::new();
    let mut is_code = false;
    for line in docs.split_inclusive('\n') {
        let is_fence = line.trim_start().starts_with("```");
        if is_fence || is_code {
            result += &remove(&std::mem::take(&mut text));
            result += line;
        } else {
            text += line;
        }
        is_code ^= is_fence;
    }
    result + &remove(&text)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn page_links() {
        for (docs, expect) in [
            ("", ""),
            ("a\n\nb\n", "a\n\nb\n"),
            (
                "See [`Hash`](hash.md#hash) and [`Eq`](#eq).",
                "See `Hash` and `Eq`.",
            ),
            ("[two\nlines](../a.html)", "two\nlines"),
            (
                "[a](https://example.com) [b](b.md)",
                "[a](https://example.com) b",
            ),
            (
                "[a](a.md)\n```rust\nv[0](1);\n```\n[b](b.md)",
                "a\n```rust\nv[0](1);\n```\nb",
            ),
            ("[a](a.md", "[a](a.md"),
            ("a](b) [](c)", "a](b) [](c)"),
        ] {
            assert_eq!(remove_page_links(docs), expect, "{docs}");
        }
    }
}
