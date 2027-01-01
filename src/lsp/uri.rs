//! ファイルのパスと、`file:///C:/main.ad`のようなURIの変換

use std::path::Path;

/// `uri`が指すファイルの、絶対パス。区切りは`/`になる。ファイルではない場合は`None`
pub fn to_path(uri: &str) -> Option<String> {
    let (scheme, rest) = uri.split_at_checked("file://".len())?;
    if !scheme.eq_ignore_ascii_case("file://") {
        return None;
    }
    let (host, path) = rest.split_at(rest.find('/')?);
    let path = decode(path)?;
    if path.contains('\0') {
        return None;
    }
    let is_local = host.is_empty() || host.eq_ignore_ascii_case("localhost");
    let path = if cfg!(windows) {
        if !is_local {
            format!("//{}{path}", decode(host)?)
        } else {
            // e.g. `/C:/main.ad`
            let is_drive = path.as_bytes().get(2) == Some(&b':');
            path[usize::from(is_drive)..].to_string()
        }
    } else if is_local {
        path
    } else {
        return None;
    };
    Path::new(&path).is_absolute().then_some(path)
}

/// `path`は、絶対パス
pub fn from_path(path: &Path) -> String {
    let mut text = path.to_string_lossy().into_owned();
    let mut host = "";
    if cfg!(windows) {
        text = text.replace('\\', "/");
        // `fs::canonicalize`は、`\\?\C:\main.ad`か`\\?\UNC\server\share\main.ad`を返す
        text = match text.strip_prefix("//?/UNC/") {
            Some(rest) => format!("//{rest}"),
            None => text.strip_prefix("//?/").unwrap_or(&text).to_string(),
        };
        if let Some(rest) = text.strip_prefix("//") {
            text = rest.to_string();
        } else {
            host = "/";
        }
    }
    let is_plain =
        |b: u8| b.is_ascii_alphanumeric() || matches!(b, b'/' | b':' | b'-' | b'_' | b'.' | b'~');
    let encode = |b: u8| match is_plain(b) {
        true => char::from(b).to_string(),
        false => format!("%{b:02X}"),
    };
    format!(
        "file://{host}{}",
        text.bytes().map(encode).collect::<String>()
    )
}

/// `%E3%81%82`などを、元の文字に戻す
fn decode(text: &str) -> Option<String> {
    let mut parts = text.split('%');
    let mut bytes = parts.next()?.as_bytes().to_vec();
    for part in parts {
        let (digits, rest) = part.split_at_checked(2)?;
        if !digits.bytes().all(|b| b.is_ascii_hexdigit()) {
            return None;
        }
        bytes.push(u8::from_str_radix(digits, 16).ok()?);
        bytes.extend(rest.as_bytes());
    }
    String::from_utf8(bytes).ok()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[track_caller]
    fn check(uri: &str, expect: Option<&str>) {
        assert_eq!(to_path(uri).as_deref(), expect, "{uri}");
    }

    #[test]
    fn invalid() {
        for uri in [
            "",
            "file:",
            "file://",
            "file://a",
            "untitled:Untitled-1",
            "https://example.com/main.ad",
            "file:///a%2",
            "file:///a%+1",
            "file:///a%あ",
            "file:///%ff",
            "file:///a%00",
        ] {
            check(uri, None);
        }
    }

    #[test]
    #[cfg(windows)]
    fn windows() {
        check("file:///C:/a%20b/main.ad", Some("C:/a b/main.ad"));
        check("FILE:///c%3A/%E3%81%82.ad", Some("c:/あ.ad"));
        check("file://localhost/C:/main.ad", Some("C:/main.ad"));
        check(
            "file://server/share/main.ad",
            Some("//server/share/main.ad"),
        );
        check("file:///main.ad", None);
        for (path, uri) in [
            (r"C:\a b\あ#.ad", "file:///C:/a%20b/%E3%81%82%23.ad"),
            (r"\\?\C:\main.ad", "file:///C:/main.ad"),
            (
                r"\\?\UNC\server\share\main.ad",
                "file://server/share/main.ad",
            ),
            (r"\\server\share\main.ad", "file://server/share/main.ad"),
        ] {
            assert_eq!(from_path(Path::new(path)), uri);
        }
    }

    #[test]
    #[cfg(not(windows))]
    fn unix() {
        check("file:///a%20b/%E3%81%82.ad", Some("/a b/あ.ad"));
        check("file://localhost/main.ad", Some("/main.ad"));
        check("file://server/main.ad", None);
        assert_eq!(
            from_path(Path::new("/a b/%あ.ad")),
            "file:///a%20b/%25%E3%81%82.ad"
        );
    }
}
