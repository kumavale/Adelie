//! `std::http`を使うプログラム。このテストが動かすサーバーと通信する

use super::{compile_file, copy_dir, output_dir, run, tests_dir};
use std::io::{BufRead, BufReader, Read, Write};
use std::net::{TcpListener, TcpStream};
use std::thread;
use std::time::Duration;

#[test]
fn http() {
    let dir = output_dir("http");
    copy_dir(&tests_dir().join("http"), &dir);
    // 番号の違うサーバーは、別のサーバーとして扱われる
    let other = serve(0);
    let port = serve(other);
    run(compile_file(&dir, "main").args([port.to_string(), other.to_string()]));
}

/// 1つの要求に答えると接続を切るサーバーを、テストが終わるまで動かす。`other`は、`/other`の転送先の番号
fn serve(other: u16) -> u16 {
    let listener = TcpListener::bind("127.0.0.1:0").unwrap();
    let port = listener.local_addr().unwrap().port();
    thread::spawn(move || {
        for stream in listener.incoming() {
            // 相手が途中で接続を切った場合の失敗は、無視する
            thread::spawn(move || stream.and_then(|stream| respond(stream, other)));
        }
    });
    port
}

fn respond(mut stream: TcpStream, other: u16) -> std::io::Result<()> {
    let mut reader = BufReader::new(stream.try_clone()?);
    let mut head = String::new();
    while !head.ends_with("\r\n\r\n") {
        if reader.read_line(&mut head)? == 0 {
            return Ok(());
        }
    }
    let len = head
        .lines()
        .find_map(|line| line.strip_prefix("Content-Length: "))
        .map_or(0, |len| len.parse().unwrap());
    let mut body = vec![0; len];
    reader.read_exact(&mut body)?;

    let (first_line, headers) = head.split_once("\r\n").unwrap();
    let path = first_line.split(' ').nth(1).unwrap();
    let mut send = |status: &str, headers: &str, body: &[u8]| {
        let len = body.len();
        write!(
            stream,
            "HTTP/1.1 {status}\r\nConnection: close\r\nContent-Length: {len}\r\n{headers}\r\n"
        )?;
        stream.write_all(body)
    };
    match path.split('?').next().unwrap() {
        // 受け取った要求を、そのまま返す
        "/echo" => {
            let mut headers = headers.lines().collect::<Vec<_>>();
            headers.retain(|line| !line.is_empty() && !line.starts_with("Host: "));
            headers.sort();
            let mut echo = format!("{first_line}\n{}\n\n", headers.join("\n")).into_bytes();
            echo.extend(body);
            send("200 OK", "", &echo)
        }
        "/headers" => send(
            "200 OK",
            "X-Test: a, b\r\nSet-Cookie: a=1\r\nset-cookie: b=2\r\n",
            b"",
        ),
        "/json" => send(
            "201 Created",
            "Content-Type: application/json\r\n",
            "\u{feff}{\"id\": 1, \"name\": \"あ\"}".as_bytes(),
        ),
        "/shift_jis" => send(
            "200 OK",
            "Content-Type: text/plain; Charset=\"Shift_JIS\"\r\n",
            b"\x82\xa0",
        ),
        "/unknown-charset" => send(
            "200 OK",
            "Content-Type: text/plain; charset=unknown\r\n",
            "あ\u{0}".as_bytes(),
        ),
        "/invalid-utf8" => send("200 OK", "", b"a\xff"),
        // 0が20万個
        "/gzip" => send("200 OK", "Content-Encoding: gzip\r\n", &gzip_of_zeros()),
        "/not-gzip" => send("200 OK", "Content-Encoding: gzip\r\n", b"abc"),
        "/not-found" => send("404 Not Found", "", b"no such item"),
        "/no-location" => send("302 Found", "", b"nowhere"),
        "/301" | "/302" | "/303" | "/307" | "/308" => send(
            &format!("{} Moved", &path[1..]),
            "Location: echo?moved\r\n",
            b"moved",
        ),
        "/other" => send(
            "307 Moved",
            &format!("Location: http://127.0.0.1:{other}/echo\r\n"),
            b"",
        ),
        "/loop" => send("302 Found", "Location: /loop\r\n", b""),
        "/file" => send("302 Found", "Location: file:///etc/hosts\r\n", b""),
        "/invalid-location" => send("302 Found", "Location: http://[\r\n", b""),
        "/password" => send("302 Found", "Location: http://a:b@127.0.0.1/\r\n", b""),
        "/cut" => stream.write_all(b"HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\nabc"),
        "/garbage" => stream.write_all(b"garbage\r\n\r\n"),
        // 本体が終わらない
        "/endless" => {
            stream.write_all(b"HTTP/1.1 200 OK\r\n\r\n")?;
            loop {
                stream.write_all(&[b'a'; 1000])?;
            }
        }
        // 少しずつ送り続ける
        "/slow" => {
            stream.write_all(b"HTTP/1.1 200 OK\r\n\r\n")?;
            loop {
                stream.write_all(b"a")?;
                thread::sleep(Duration::from_millis(20));
            }
        }
        // 相手が切るまで、何も返さない
        "/silent" => reader.read(&mut [0]).map(|_| ()),
        _ => panic!("unexpected request: {first_line}"),
    }
}

/// 20万個の0をgzipで圧縮したもの
fn gzip_of_zeros() -> Vec<u8> {
    let start = b"\x1f\x8b\x08\x00\x00\x00\x00\x00\x02\x0a\xed\xc1\x31\x01\x00\x00\x00\xc2\xa0\xf5\x4f\x6d\x06\x7f\xa0";
    let end = b"\x80\xd7\x00\x7b\x58\xe0\x5c\x40\x0d\x03\x00";
    [&start[..], &[0; 193], end].concat()
}
