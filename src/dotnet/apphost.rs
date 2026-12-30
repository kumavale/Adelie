//! `dotnet`コマンドを使わずに起動できる、1つの実行ファイル
//!
//! .NET SDKに含まれるテンプレート(apphost)の後ろに、実行に必要なファイルを並べて、最後にその一覧を書き込んで作る。
//! `dotnet publish`で`PublishSingleFile`を指定した場合と同じ形式になる。
//! 起動すると、インストールされている.NETのランタイムが、並べたファイルを直接読み込む。
//! https://github.com/dotnet/designs/blob/main/accepted/2020/single-file/bundler.md

/// テンプレートの中で、起動する`.dll`の名前を書き込む場所を表す文字列
const PLACEHOLDER: &[u8] = b"c3ab8ff13720e8ad9047dd39466b3c8974e592c2fa383d4a3960714caef0c4f2";
/// 名前を書き込む場所の大きさ。名前の後ろには`\0`が必要になる
const NAME_CAPACITY: usize = 1024;

/// `.net core bundle`のSHA-256。テンプレートの中で、この直前の8バイトに、一覧の位置を書き込む
const SIGNATURE: [u8; 32] = [
    0x8b, 0x12, 0x02, 0xb9, 0x6a, 0x61, 0x20, 0x38, 0x72, 0x7b, 0x93, 0x02, 0x14, 0xd7, 0xa0, 0x32,
    0x13, 0xf5, 0xb9, 0xe6, 0xef, 0xae, 0x33, 0x18, 0xee, 0x3b, 0x2d, 0xce, 0x24, 0xb3, 0x6a, 0xae,
];
/// 一覧の形式のバージョン。.NET 6以降で使われている
const VERSION: (u32, u32) = (6, 0);
/// アセンブリは、メモリに直接割り当てられるように、ページの境界に揃える
const ALIGNMENT: usize = 4096;

/// テンプレートのライセンスの文章。配布する人が別に用意しなくても済むように、実行ファイルの中に書き込む
const LICENSE: &str = include_str!("apphost_license.txt");

/// 埋め込むファイルの種類
#[derive(Clone, Copy)]
enum Kind {
    Assembly = 1,
    DepsJson = 3,
    RuntimeConfigJson = 4,
}

/// 埋め込まずに、実行ファイルと同じディレクトリから読み込むファイル
#[derive(Debug, Default)]
pub struct Linked {
    /// アセンブリの名前とバージョン
    pub assemblies: Vec<(String, String)>,
    /// .NET以外のライブラリの名前
    pub natives: Vec<String>,
}

/// 埋め込んだファイル
struct Entry {
    name: String,
    kind: Kind,
    offset: u64,
    size: u64,
}

/// `assemblies`を埋め込んだ実行ファイルの内容。`assemblies`は、名前と内容の並びで、最初のものを起動する。
/// `config`は、`runtimeconfig.json`の内容。
/// `is_gui`の場合は、Windowsで起動した時に、コンソールを開かない
pub fn create(
    template: Vec<u8>,
    assemblies: &[(String, Vec<u8>)],
    linked: &Linked,
    config: &str,
    is_gui: bool,
) -> Option<Vec<u8>> {
    let mut host = template;
    let (dll_name, _) = assemblies.first()?;
    write_dll_name(&mut host, dll_name)?;
    if is_gui && host.starts_with(b"MZ") {
        // PEヘッダの`Subsystem`
        const WINDOWS_GUI: u16 = 2;
        let header = u32::from_le_bytes(host.get(0x3c..0x40)?.try_into().unwrap()) as usize;
        host.get_mut(header + 0x5c..header + 0x5e)?
            .copy_from_slice(&WINDOWS_GUI.to_le_bytes());
    }
    let position = find(&host, &SIGNATURE)?.checked_sub(size_of::<u64>())?;

    // 一覧に加えると、起動した時に別のファイルとして取り出されるので、内容だけを書き込む
    host.extend(LICENSE.as_bytes());

    let mut entries = vec![];
    for (name, data) in assemblies {
        host.resize(host.len().next_multiple_of(ALIGNMENT), 0);
        entries.push(embed(&mut host, name, Kind::Assembly, data));
    }
    let name = dll_name.strip_suffix(".dll")?;
    let deps = deps_json(assemblies, linked);
    let deps = embed(
        &mut host,
        &format!("{name}.deps.json"),
        Kind::DepsJson,
        deps.as_bytes(),
    );
    let config = embed(
        &mut host,
        &format!("{name}.runtimeconfig.json"),
        Kind::RuntimeConfigJson,
        config.as_bytes(),
    );

    let start = host.len() as u64;
    write_header(&mut host, &entries, &deps, &config);
    host[position..position + size_of::<u64>()].copy_from_slice(&start.to_le_bytes());
    Some(host)
}

fn find(bytes: &[u8], pattern: &[u8]) -> Option<usize> {
    bytes
        .windows(pattern.len())
        .position(|window| window == pattern)
}

fn write_dll_name(host: &mut [u8], dll_name: &str) -> Option<()> {
    let start = find(host, PLACEHOLDER)?;
    let name = host.get_mut(start..start + NAME_CAPACITY)?;
    name[..PLACEHOLDER.len()].fill(0);
    name[..NAME_CAPACITY - 1]
        .get_mut(..dll_name.len())?
        .copy_from_slice(dll_name.as_bytes());
    Some(())
}

fn embed(host: &mut Vec<u8>, name: &str, kind: Kind, data: &[u8]) -> Entry {
    let offset = host.len() as u64;
    host.extend(data);
    Entry {
        name: name.to_string(),
        kind,
        offset,
        size: data.len() as u64,
    }
}

/// 埋め込んだファイルの一覧
fn write_header(host: &mut Vec<u8>, assemblies: &[Entry], deps: &Entry, config: &Entry) {
    host.extend(VERSION.0.to_le_bytes());
    host.extend(VERSION.1.to_le_bytes());
    host.extend((assemblies.len() as u32 + 2).to_le_bytes());
    // 埋め込んだファイルを取り出す時の、ディレクトリの名前。取り出すファイルはないので、使われない
    write_string(host, "adelie");
    for entry in [deps, config] {
        host.extend(entry.offset.to_le_bytes());
        host.extend(entry.size.to_le_bytes());
    }
    let flags = 0u64;
    host.extend(flags.to_le_bytes());

    for entry in assemblies.iter().chain([deps, config]) {
        // 圧縮していない場合は`0`
        let compressed_size = 0u64;
        for value in [entry.offset, entry.size, compressed_size] {
            host.extend(value.to_le_bytes());
        }
        host.push(entry.kind as u8);
        write_string(host, &entry.name);
    }
}

/// 長さを、下位から7ビットずつ書く。続きがある場合は、最上位ビットが`1`になる
fn write_string(host: &mut Vec<u8>, text: &str) {
    let mut length = text.len();
    while length >= 0x80 {
        host.push(length as u8 | 0x80);
        length >>= 7;
    }
    host.push(length as u8);
    host.extend(text.as_bytes());
}

/// 実行に使うファイルの一覧。`assemblies`と`linked`は、`create`と同じ。
/// これがないと、同じディレクトリにある、関係のないファイルも読み込もうとする
pub fn deps_json(assemblies: &[(String, Vec<u8>)], linked: &Linked) -> String {
    let escape = |c| match c {
        '"' | '\\' => format!("\\{c}"),
        _ if c.is_ascii_control() => format!("\\u{:04x}", c as u32),
        _ => c.to_string(),
    };
    let object = |(name, properties): (&String, String)| {
        let name = name.chars().map(escape).collect::<String>();
        format!(r#""{name}": {{{properties}}}"#)
    };
    // .NETにも同じ名前のアセンブリがある場合は、バージョンが新しい方が使われる
    let linked_assemblies = linked
        .assemblies
        .iter()
        .map(|(name, version)| (name, format!(r#" "assemblyVersion": "{version}" "#)));
    let assemblies = assemblies
        .iter()
        .map(|(name, _)| (name, String::new()))
        .chain(linked_assemblies)
        .map(object)
        .collect::<Vec<_>>()
        .join(", ");
    let natives = linked
        .natives
        .iter()
        .map(|name| object((name, String::new())))
        .collect::<Vec<_>>()
        .join(", ");
    format!(
        r#"{{
  "runtimeTarget": {{ "name": ".NETCoreApp" }},
  "targets": {{
    ".NETCoreApp": {{
      "program/1.0.0": {{ "runtime": {{ {assemblies} }}, "native": {{ {natives} }} }}
    }}
  }},
  "libraries": {{
    "program/1.0.0": {{ "type": "project", "serviceable": false, "sha512": "" }}
  }}
}}
"#
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    /// 一覧の位置を書き込む場所
    const POSITION: usize = 1 + NAME_CAPACITY;
    const SIZE: usize = POSITION + 8 + SIGNATURE.len();

    /// 名前を書き込む場所の前に、1バイトあるテンプレート
    fn template() -> Vec<u8> {
        let mut template = vec![0; SIZE];
        template[0] = 1;
        template[1..=PLACEHOLDER.len()].copy_from_slice(PLACEHOLDER);
        template[POSITION + 8..].copy_from_slice(&SIGNATURE);
        template
    }

    fn create(template: Vec<u8>, dll_name: &str, is_gui: bool) -> Option<Vec<u8>> {
        let assemblies = [
            (dll_name.to_string(), b"main".to_vec()),
            ("b.dll".to_string(), b"sub".to_vec()),
        ];
        let linked = Linked {
            assemblies: vec![("c.dll".to_string(), "1.2.3.4".to_string())],
            natives: vec!["libd.so.1".to_string()],
        };
        super::create(template, &assemblies, &linked, "{}", is_gui)
    }

    #[test]
    fn name() {
        for name in [
            "a.dll",
            &format!("{}.dll", "あ".repeat(80)),
            &format!("{}.dll", "a".repeat(NAME_CAPACITY - 5)),
        ] {
            let host = create(template(), name, false).unwrap();
            assert_eq!(&host[1..=name.len()], name.as_bytes());
            assert!(
                host[name.len() + 1..=NAME_CAPACITY]
                    .iter()
                    .all(|byte| *byte == 0)
            );
            assert_eq!((host[0], &host[POSITION + 8..SIZE]), (1, &SIGNATURE[..]));
        }
        assert_eq!(
            create(
                template(),
                &format!("{}.dll", "a".repeat(NAME_CAPACITY - 4)),
                false
            ),
            None
        );
    }

    #[test]
    fn embedded_files() {
        let host = create(template(), "a.dll", false).unwrap();
        assert!(host[SIZE..].starts_with(LICENSE.as_bytes()));
        let mut position =
            u64::from_le_bytes(host[POSITION..POSITION + 8].try_into().unwrap()) as usize;
        let mut read = |size: usize| {
            position += size;
            &host[position - size..position]
        };
        assert_eq!(read(12), [6, 0, 0, 0, 0, 0, 0, 0, 4, 0, 0, 0]);
        assert_eq!(read(7), b"\x06adelie");
        let locations = read(32);
        assert_eq!(read(8), [0; 8]);

        let mut files = vec![];
        for _ in 0..4 {
            let location = read(16);
            assert_eq!(read(8), [0; 8]);
            let kind = read(1)[0];
            let length = read(1)[0] as usize;
            let name = str::from_utf8(read(length)).unwrap();
            let [offset, size] =
                [0, 8].map(|i| u64::from_le_bytes(location[i..i + 8].try_into().unwrap()) as usize);
            files.push((name, kind, location, offset, &host[offset..offset + size]));
        }
        assert_eq!(position, host.len());

        let names = files
            .iter()
            .map(|(name, kind, ..)| (*name, *kind))
            .collect::<Vec<_>>();
        assert_eq!(
            names,
            [
                ("a.dll", 1),
                ("b.dll", 1),
                ("a.deps.json", 3),
                ("a.runtimeconfig.json", 4)
            ]
        );
        assert_eq!((files[0].3 % ALIGNMENT, files[0].4), (0, &b"main"[..]));
        assert_eq!((files[1].3 % ALIGNMENT, files[1].4), (0, &b"sub"[..]));
        assert!(str::from_utf8(files[2].4).unwrap().contains(
            r#""runtime": { "a.dll": {}, "b.dll": {}, "c.dll": { "assemblyVersion": "1.2.3.4" } }, "native": { "libd.so.1": {} }"#
        ));
        assert_eq!(files[3].4, b"{}");
        assert_eq!(locations, [files[2].2, files[3].2].concat());
    }

    #[test]
    fn long_string() {
        let mut bytes = vec![];
        write_string(&mut bytes, &"a".repeat(300));
        assert_eq!((bytes.len(), &bytes[..3]), (302, &[0xac, 0x02, b'a'][..]));
    }

    #[test]
    fn broken_template() {
        assert_eq!(create(vec![], "a.dll", false), None);
        assert_eq!(create(PLACEHOLDER.to_vec(), "a.dll", false), None);
        assert_eq!(
            create(template()[..SIZE - 1].to_vec(), "a.dll", false),
            None
        );
        assert_eq!(
            create([PLACEHOLDER, &[0; NAME_CAPACITY]].concat(), "a.dll", false),
            None
        );
        let mut template = template();
        template.splice(..0, *b"MZ");
        assert!(create(template, "a.dll", true).is_some());
    }
}
