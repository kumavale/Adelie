//! エディタとの通信。ヘッダーとJSONを、標準入出力でやり取りする

use crate::json::Json;
use std::io::{self, BufRead, ErrorKind, Read, Write};

/// ヘッダーの1行の長さと、行の数の上限
const MAX_HEADER: u64 = 1024;
const MAX_HEADERS: usize = 32;
/// 1つのメッセージの大きさの上限。メッセージには、ファイルの内容が全て入る
const MAX_SIZE: u64 = 256 * 1024 * 1024;

/// JSON-RPCのエラーの番号
pub const PARSE_ERROR: i32 = -32700;
pub const INVALID_REQUEST: i32 = -32600;
pub const METHOD_NOT_FOUND: i32 = -32601;
pub const INVALID_PARAMS: i32 = -32602;
pub const INTERNAL_ERROR: i32 = -32603;
pub const SERVER_NOT_INITIALIZED: i32 = -32002;
pub const REQUEST_CANCELLED: i32 = -32800;
/// 要求は正しいが、答えられない場合
pub const REQUEST_FAILED: i32 = -32803;

/// 次のメッセージを読む。JSONの誤りは、`Some(None)`になる。入力が終わった場合は、`None`を返す。
/// ヘッダーに誤りがあると、次のメッセージの始まりが分からないので、`Err`を返す
pub fn read(input: &mut impl BufRead) -> io::Result<Option<Option<Json>>> {
    let invalid = |message: &str| io::Error::new(ErrorKind::InvalidData, message);
    let mut length = None;
    for i in 0..MAX_HEADERS {
        let mut line = vec![];
        input
            .by_ref()
            .take(MAX_HEADER)
            .read_until(b'\n', &mut line)?;
        if line.is_empty() && i == 0 {
            return Ok(None);
        }
        let line = str::from_utf8(&line)
            .ok()
            .and_then(|line| line.strip_suffix('\n'));
        let line = line.ok_or_else(|| invalid("invalid header"))?.trim_end();
        if line.is_empty() {
            let length = length.ok_or_else(|| invalid("`Content-Length` is not found"))?;
            if length > MAX_SIZE {
                return Err(invalid("the message is too large"));
            }
            let mut content = vec![];
            input.by_ref().take(length).read_to_end(&mut content)?;
            if content.len() as u64 != length {
                return Err(ErrorKind::UnexpectedEof.into());
            }
            return Ok(Some(str::from_utf8(&content).ok().and_then(Json::parse)));
        }
        let (name, value) = line
            .split_once(':')
            .ok_or_else(|| invalid("invalid header"))?;
        if name.eq_ignore_ascii_case("Content-Length") {
            let value = value.trim().parse::<u64>();
            length = Some(value.map_err(|_| invalid("invalid `Content-Length`"))?);
        }
    }
    Err(invalid("too many headers"))
}

/// `message`に、プロトコルの版を加えて送る
pub fn write(output: &mut impl Write, mut message: Json) -> io::Result<()> {
    if let Json::Object(entries) = &mut message {
        entries.insert(0, ("jsonrpc".to_string(), "2.0".into()));
    }
    let content = message.to_string();
    write!(output, "Content-Length: {}\r\n\r\n{content}", content.len())?;
    output.flush()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn messages() {
        let mut output = vec![];
        write(&mut output, Json::object([("id", 1usize.into())])).unwrap();
        write(&mut output, Json::object([("method", "あ".into())])).unwrap();
        output.extend(b"content-type: x\r\ncontent-length:3\r\n\r\n{a}");
        output.extend(b"Content-Length: 1\n\n\xff");
        let mut input = &output[..];
        let mut next = || read(&mut input).unwrap();
        let first = next().unwrap().unwrap();
        assert_eq!(first.to_string(), "{\"jsonrpc\":\"2.0\",\"id\":1}");
        let second = next().unwrap().unwrap();
        assert_eq!(second.get("method").unwrap().as_str(), Some("あ"));
        assert_eq!(next(), Some(None));
        assert_eq!(next(), Some(None));
        assert_eq!(next(), None);
    }

    #[test]
    fn invalid_headers() {
        let long = format!("{}: 1\r\n\r\n", "a".repeat(MAX_HEADER as usize));
        let many = "a: 1\r\n".repeat(MAX_HEADERS + 1);
        for text in [
            "\r\n",
            "a\r\n\r\n",
            "a: 1\r\n\r\n",
            "Content-Length: 2\r\n\r\n{",
            "Content-Length: 2\r\n",
            "Content-Length: 2",
            "Content-Length: -1\r\n\r\n",
            "Content-Length: 99999999999999999999\r\n\r\n",
            "Content-Length: 9999999999999\r\n\r\n{}",
            &long,
            &many,
        ] {
            assert!(read(&mut text.as_bytes()).is_err(), "{:?}", text.get(..20));
        }
    }
}
