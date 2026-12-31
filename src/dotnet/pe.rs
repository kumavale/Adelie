//! `.dll`の形式(PE)
//!
//! 最初にある見出し(ヘッダー)に、セクションの一覧がある。中のデータは、読み込まれた時のアドレス(RVA)で指す

/// ファイルの中での配置を決める単位
const FILE_ALIGNMENT: usize = 36;
const SECTION_ALIGNMENT: usize = 32;
const IMAGE_SIZE: usize = 56;
const HEADERS_SIZE: usize = 60;
/// セクションの一覧の、1つ分の大きさ
const SECTION_SIZE: usize = 40;
/// 読み取り専用で、読み込んだ後は捨ててもよいデータ
const SECTION_FLAGS: u32 = 0x4200_0040;

/// デバッグ情報の一覧の場所を書く、ディレクトリの番号
pub const DEBUG_DIRECTORY: usize = 6;
/// .NETの情報の場所を書く、ディレクトリの番号
const CLI_DIRECTORY: usize = 14;

/// `data`の`offset`にある、`size`バイトの整数
pub fn read(data: &[u8], offset: usize, size: usize) -> Option<usize> {
    let bytes = data.get(offset..offset.checked_add(size)?)?;
    Some(
        bytes
            .iter()
            .rev()
            .fold(0, |acc, byte| acc << 8 | *byte as usize),
    )
}

fn write(data: &mut [u8], offset: usize, value: u32) -> Option<()> {
    let bytes = data.get_mut(offset..offset.checked_add(4)?)?;
    bytes.copy_from_slice(&value.to_le_bytes());
    Some(())
}

/// 見出しの、それぞれの部分の位置
#[derive(Clone, Copy, Debug)]
pub struct Headers {
    pe: usize,
    optional: usize,
    directories: usize,
    sections: usize,
    section_count: usize,
}

impl Headers {
    /// PEではない場合は`None`
    pub fn parse(data: &[u8]) -> Option<Self> {
        if data.get(..2)? != b"MZ" {
            return None;
        }
        let pe = read(data, 0x3C, 4)?;
        if data.get(pe..pe.checked_add(4)?)? != b"PE\0\0" {
            return None;
        }
        let section_count = read(data, pe + 6, 2)?;
        let optional_size = read(data, pe + 20, 2)?;
        let optional = pe + 24;
        let directories = optional
            + match read(data, optional, 2)? {
                0x10B => 96,  // PE32
                0x20B => 112, // PE32+
                _ => return None,
            };
        Some(Headers {
            pe,
            optional,
            directories,
            sections: optional + optional_size,
            section_count,
        })
    }

    /// RVAを、ファイルの中での位置に変換する
    pub fn to_offset(self, data: &[u8], rva: usize) -> Option<usize> {
        (0..self.section_count).find_map(|i| {
            let section = self.sections + i * SECTION_SIZE;
            let size = read(data, section + 16, 4)?;
            let address = read(data, section + 12, 4)?;
            let offset = read(data, section + 20, 4)?;
            (address..address + size)
                .contains(&rva)
                .then(|| offset + (rva - address))
        })
    }

    /// .NETの情報の位置
    pub fn cli_header(self, data: &[u8]) -> Option<usize> {
        self.to_offset(data, read(data, self.directories + CLI_DIRECTORY * 8, 4)?)
    }

    /// メタデータの位置
    pub fn metadata(self, data: &[u8]) -> Option<usize> {
        let root = self.to_offset(data, read(data, self.cli_header(data)? + 8, 4)?)?;
        (data.get(root..root.checked_add(4)?)? == b"BSJB").then_some(root)
    }

    /// 最後に、`name`という名前のセクションを追加する。`content`は、セクションのRVAと、ファイルの中での位置から、内容を作る関数。
    /// `directory`番目のディレクトリは、内容の先頭の`directory_size`バイトを指すようにする。一覧に空きがない場合は`None`
    pub fn add_section(
        self,
        mut data: Vec<u8>,
        name: [u8; 8],
        (directory, directory_size): (usize, usize),
        content: impl FnOnce(u32, u32) -> Option<Vec<u8>>,
    ) -> Option<Vec<u8>> {
        let optional = |offset: usize| read(&data, self.optional + offset, 4);
        let (section_alignment, file_alignment) =
            (optional(SECTION_ALIGNMENT)?, optional(FILE_ALIGNMENT)?);
        let align = |size: usize, alignment: usize| size.checked_next_multiple_of(alignment);
        let header = self.sections + self.section_count * SECTION_SIZE;
        let is_free = |header: &[u8]| header.iter().all(|byte| *byte == 0);
        if header + SECTION_SIZE > optional(HEADERS_SIZE)?
            || !data.get(header..header + SECTION_SIZE).is_some_and(is_free)
        {
            return None;
        }
        // 他のセクションは、アドレスの順番に並んでいる
        let address = u32::try_from(align(optional(IMAGE_SIZE)?, section_alignment)?).ok()?;
        let offset = u32::try_from(align(data.len(), file_alignment)?).ok()?;
        let content = content(address, offset)?;
        let size = u32::try_from(content.len()).ok()?;
        data.resize(offset as usize, 0);
        data.extend(content);
        data.resize(align(data.len(), file_alignment)?, 0);
        let file_size = u32::try_from(data.len()).ok()? - offset;

        let section_count = u16::try_from(self.section_count + 1).ok()?;
        data[self.pe + 6..self.pe + 8].copy_from_slice(&section_count.to_le_bytes());
        data[header..header + name.len()].copy_from_slice(&name);
        let image_size = align(address as usize + size as usize, section_alignment)?;
        let directory = self.directories + directory * 8;
        for (position, value) in [
            (header + 8, size),
            (header + 12, address),
            (header + 16, file_size),
            (header + 20, offset),
            (header + 36, SECTION_FLAGS),
            (self.optional + IMAGE_SIZE, u32::try_from(image_size).ok()?),
            (directory, address),
            (directory + 4, u32::try_from(directory_size).ok()?),
        ] {
            write(&mut data, position, value)?;
        }
        Some(data)
    }
}
