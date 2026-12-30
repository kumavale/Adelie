//! `.nuspec`の解析。パッケージのライセンスなどが書かれているXMLのファイル

use std::path::Path;
use std::{fs, io};

/// パッケージの説明のうち、ライセンスに関係するもの
#[derive(Debug, Default, PartialEq)]
pub struct Nuspec {
    pub license: Option<License>,
    pub authors: Option<String>,
    pub copyright: Option<String>,
    pub project_url: Option<String>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum License {
    /// SPDXの書き方。e.g. `MIT OR Apache-2.0`
    Expression(String),
    /// パッケージの中のファイル
    File(String),
    /// 古い書き方
    Url(String),
}

impl License {
    /// e.g. `MIT`, `LICENSE.txt in the package`
    pub fn to_text(&self) -> String {
        match self {
            License::Expression(text) | License::Url(text) => text.clone(),
            License::File(name) => format!("{name} in the package"),
        }
    }
}

impl Nuspec {
    pub fn load(path: &Path) -> io::Result<Self> {
        let text = fs::read(path)?;
        Ok(Self::parse(&String::from_utf8_lossy(&text)))
    }

    /// 壊れている場合は、読めるところまで読む。ライセンスが分からない場合は、利用者に警告する
    fn parse(text: &str) -> Self {
        let mut nuspec = Nuspec::default();
        let mut url = None;
        for Element { name, kind, text } in metadata(text) {
            let text = text.split_whitespace().collect::<Vec<_>>().join(" ");
            if text.is_empty() {
                continue;
            }
            match name.as_str() {
                "license" if kind == "file" => nuspec.license = Some(License::File(text)),
                "license" => nuspec.license = Some(License::Expression(text)),
                "licenseUrl" => url = Some(License::Url(text)),
                "authors" => nuspec.authors = Some(text),
                "copyright" => nuspec.copyright = Some(text),
                "projectUrl" => nuspec.project_url = Some(text),
                _ => (),
            }
        }
        nuspec.license = nuspec.license.or(url);
        nuspec
    }
}

/// `<metadata>`の直下の要素
struct Element {
    name: String,
    /// `type`属性
    kind: String,
    text: String,
}

fn metadata(text: &str) -> Vec<Element> {
    let mut elements: Vec<Element> = vec![];
    // 開いている要素
    let mut path: Vec<&str> = vec![];
    let is_inside = |path: &[&str]| matches!(path, ["package", "metadata", _]);
    let mut rest = text;
    while let Some(start) = rest.find('<') {
        let (content, tag) = rest.split_at(start);
        let mut push = |content: &str| {
            if is_inside(&path)
                && let Some(element) = elements.last_mut()
            {
                element.text += content;
            }
        };
        push(&unescape(content));
        let skip = |end: &str| tag.split_once(end).map_or("", |(_, rest)| rest);
        if tag.starts_with("<!--") {
            rest = skip("-->");
        } else if let Some(data) = tag.strip_prefix("<![CDATA[") {
            let (data, after) = data.split_once("]]>").unwrap_or((data, ""));
            push(data);
            rest = after;
        } else if tag.starts_with("<?") {
            rest = skip("?>");
        } else if tag.starts_with("<!") {
            rest = skip(">");
        } else if tag.starts_with("</") {
            path.pop();
            rest = skip(">");
        } else {
            let (name, attributes, after) = read_tag(&tag[1..]);
            rest = after;
            path.push(name);
            if is_inside(&path) {
                let kind = attributes.iter().find(|(name, _)| *name == "type");
                elements.push(Element {
                    name: name.to_string(),
                    kind: kind.map_or(String::new(), |(_, value)| unescape(value)),
                    text: String::new(),
                });
            }
            if tag[..tag.len() - after.len()].ends_with("/>") {
                path.pop();
            }
        }
    }
    elements
}

/// `<`の後ろの、名前と属性と、`>`より後ろ。属性の値には、`>`を書ける
fn read_tag(text: &str) -> (&str, Vec<(&str, &str)>, &str) {
    let is_end = |c: char| c.is_whitespace() || matches!(c, '/' | '>');
    let (name, mut rest) = text.split_at(text.find(is_end).unwrap_or(text.len()));
    let mut attributes = vec![];
    loop {
        rest = rest.trim_start_matches(|c: char| c.is_whitespace() || c == '/');
        if rest.is_empty() {
            return (name, attributes, "");
        }
        if let Some(after) = rest.strip_prefix('>') {
            return (name, attributes, after);
        }
        let Some((key, value)) = rest.split_once('=') else {
            return (name, attributes, "");
        };
        let value = value.trim_start();
        let Some(quote) = value.chars().next().filter(|c| matches!(c, '"' | '\'')) else {
            return (name, attributes, "");
        };
        let Some((value, after)) = value[1..].split_once(quote) else {
            return (name, attributes, "");
        };
        attributes.push((key.trim(), value));
        rest = after;
    }
}

/// `&amp;`などを、元の文字に戻す
fn unescape(text: &str) -> String {
    let mut parts = text.split('&');
    let mut result = parts.next().unwrap_or_default().to_string();
    for part in parts {
        let decoded = part.split_once(';').and_then(|(name, rest)| {
            let c = match name {
                "amp" => '&',
                "lt" => '<',
                "gt" => '>',
                "quot" => '"',
                "apos" => '\'',
                _ => {
                    let code = name.strip_prefix('#')?;
                    let code = match code.strip_prefix('x') {
                        Some(code) => u32::from_str_radix(code, 16),
                        None => code.parse(),
                    };
                    char::from_u32(code.ok()?)?
                }
            };
            Some((c, rest))
        });
        match decoded {
            Some((c, rest)) => {
                result.push(c);
                result += rest;
            }
            None => {
                result.push('&');
                result += part;
            }
        }
    }
    result
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(metadata: &str) -> Nuspec {
        Nuspec::parse(&format!(
            "\u{feff}<?xml version=\"1.0\"?>\r\n<!DOCTYPE a>\n<package xmlns=\"a>b\">\n<!-- <metadata> -->\n<metadata minClientVersion='2.5'>{metadata}</metadata>\n</package>"
        ))
    }

    #[test]
    fn licenses() {
        let license = |metadata: &str| parse(metadata).license;
        let url = "<licenseUrl>https://aka.ms/deprecateLicenseUrl</licenseUrl>";
        assert_eq!(
            license(&format!(
                "{url}<license type=\"expression\" version='1'>MIT</license>"
            )),
            Some(License::Expression("MIT".to_string()))
        );
        assert_eq!(
            license(&format!(
                "<license type = 'file' >\n a &amp; b.txt </license>{url}"
            )),
            Some(License::File("a & b.txt".to_string()))
        );
        assert_eq!(
            license(url),
            Some(License::Url(
                "https://aka.ms/deprecateLicenseUrl".to_string()
            ))
        );
        for empty in [
            "",
            "<license type=\"file\" />",
            "<license> </license>",
            "<a><license>MIT</license></a>",
            "<!-- <license>MIT</license> -->",
            "</metadata><license>MIT</license>",
        ] {
            assert_eq!(license(empty), None, "{empty}");
        }
    }

    #[test]
    fn texts() {
        let nuspec = parse(
            "<authors>&#65;&#x42; &lt;&unknown;&</authors><a b='c'/><copyright>x<![CDATA[<y>&amp;]]>z<!-- ! --></copyright><projectUrl>u",
        );
        assert_eq!(nuspec.authors.as_deref(), Some("AB <&unknown;&"));
        assert_eq!(nuspec.copyright.as_deref(), Some("x<y>&amp;z"));
        assert_eq!(nuspec.project_url.as_deref(), Some("u"));
    }

    /// 途中で終わっていても、止まらなくなったり、異常終了したりしない
    #[test]
    fn broken() {
        let text =
            "<package><metadata><license type=\"file\">a&#x41;</license><![CDATA[あ]]><!--い-->";
        for end in (0..=text.len()).filter(|end| text.is_char_boundary(*end)) {
            Nuspec::parse(&text[..end]);
        }
    }
}
