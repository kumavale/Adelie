//! NuGetのパッケージ(`.nupkg`)。中身は、`.nuspec`を含むzipファイルになっている

/// `id`のパッケージの内容。`metadata`は、`.nuspec`の`<metadata>`に加える要素
pub fn pack(id: &str, version: &str, metadata: &str, files: &[(&str, &[u8])]) -> Vec<u8> {
    let nuspec = format!(
        "<?xml version=\"1.0\"?>
<package xmlns=\"http://schemas.microsoft.com/packaging/2013/05/nuspec.xsd\">
  <metadata>
    <id>{id}</id>
    <version>{version}</version>
    <authors>Pingu &amp; Pinga</authors>
    <description>{id}</description>
    {metadata}
  </metadata>
</package>"
    );
    let name = format!("{id}.nuspec");
    let mut all = vec![(name.as_str(), nuspec.as_bytes())];
    all.extend(files);
    zip(&all)
}

/// `files`を、圧縮せずに入れたzipファイル
fn zip(files: &[(&str, &[u8])]) -> Vec<u8> {
    let (mut body, mut directory) = (vec![], vec![]);
    for (name, data) in files {
        let offset = body.len() as u32;
        let size = (data.len() as u32).to_le_bytes();
        // バージョン2.0、圧縮なし、1980年1月1日
        let mut common = [20u16, 0, 0, 0, 0x21].map(u16::to_le_bytes).concat();
        common.extend(crc32(data).to_le_bytes());
        common.extend([size, size].concat());
        common.extend((name.len() as u16).to_le_bytes());
        common.extend([0; 2]);

        body.extend(b"PK\x03\x04");
        body.extend(&common);
        body.extend(name.as_bytes());
        body.extend(*data);

        directory.extend(b"PK\x01\x02\x14\x00");
        directory.extend(&common);
        directory.extend([0; 10]);
        directory.extend(offset.to_le_bytes());
        directory.extend(name.as_bytes());
    }
    let count = (files.len() as u16).to_le_bytes();
    let (offset, size) = (body.len() as u32, directory.len() as u32);
    body.extend(directory);
    body.extend(b"PK\x05\x06\0\0\0\0");
    body.extend([count, count].concat());
    body.extend([size.to_le_bytes(), offset.to_le_bytes()].concat());
    body.extend([0; 2]);
    body
}

fn crc32(data: &[u8]) -> u32 {
    !data.iter().fold(u32::MAX, |crc, byte| {
        (0..8).fold(crc ^ u32::from(*byte), |crc, _| {
            (crc >> 1) ^ (0xedb8_8320 & (crc & 1).wrapping_neg())
        })
    })
}
