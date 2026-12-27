//! .NETの型がある`.dll`

/// .NETの型がある`.dll`。同じ名前の型が、別の`.dll`にもあることがある
#[derive(Clone, Debug, Eq)]
pub struct Dll {
    /// 拡張子を除いた名前
    pub name: String,
    pub origin: DllOrigin,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DllOrigin {
    /// `extern`で宣言した型。宣言が正しいかどうかは、確認していない
    Declared,
    Framework,
    /// `#[link(name="...")]`で指定した、自作の`.dll`
    Linked,
}

impl Dll {
    pub fn new(name: &str, origin: DllOrigin) -> Self {
        Dll {
            name: name.to_string(),
            origin,
        }
    }

    pub fn is_linked(&self) -> bool {
        self.origin == DllOrigin::Linked
    }
}

// .NETのライブラリの型は、同じ型を別の名前の`.dll`からも参照できるので、`.dll`の名前は比べない。
// 自作の`.dll`にある同じ名前の型は、別の型になる
impl PartialEq for Dll {
    fn eq(&self, other: &Self) -> bool {
        match (self.origin, other.origin) {
            (DllOrigin::Linked, DllOrigin::Framework)
            | (DllOrigin::Framework, DllOrigin::Linked) => false,
            (DllOrigin::Linked, _) | (_, DllOrigin::Linked) => self.name == other.name,
            _ => true,
        }
    }
}
