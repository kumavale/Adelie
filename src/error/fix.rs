//! 誤りの直し方。`help`として表示する。そのまま適用できるものは、`adelie lsp`がファイルの編集に変える

use crate::error::Place;

/// 直し方の案内
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Help {
    pub message: String,
    pub fixes: Vec<Fix>,
}

impl Help {
    pub fn new(message: impl Into<String>, fix: Fix) -> Self {
        Help {
            message: message.into(),
            fixes: vec![fix],
        }
    }

    /// 案内する文だけを変える
    pub fn map(self, change: impl FnOnce(String) -> String) -> Self {
        Help {
            message: change(self.message),
            ..self
        }
    }
}

/// 利用者が考える必要があるので、そのまま適用できるものがない案内
impl<T: AsRef<str> + ?Sized> From<&T> for Help {
    fn from(message: &T) -> Self {
        message.as_ref().to_string().into()
    }
}

impl From<String> for Help {
    fn from(message: String) -> Self {
        Help {
            message,
            fixes: vec![],
        }
    }
}

/// ソースの書き換え方。`Place`がないものは、誤りを報告した場所を書き換える
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Fix {
    /// 名前を、別の名前に変える
    Name { from: String, to: String },
    /// 式`x`を、`x as i32`などに変える
    Expr(String),
    /// 全体を、別のものに変える。空の場合は取り除く
    Replace(String),
    /// 直後に書き加える
    Append(String),
    /// 名前を、`use`で取り込む
    Import(String),
    /// 変数か仮引数の宣言に、`mut`を付ける。名前の場所
    Mutable(Place),
    /// 型の宣言に、`#[derive(..)]`を付ける。型の名前の場所と、トレイトの名前
    Derive(Place, String),
    /// 型引数`param`の宣言に、条件`of_trait`を加える
    Bound { param: String, of_trait: String },
    /// `match`の分岐を加える。それぞれのパターン
    Arms(Vec<String>),
}

impl Fix {
    pub fn rename(from: &str, to: impl Into<String>) -> Self {
        Fix::Name {
            from: from.to_string(),
            to: to.into(),
        }
    }
}
