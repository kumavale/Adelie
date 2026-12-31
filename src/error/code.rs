//! エラーと警告の番号。番号ごとに、原因と直し方を`explain/E0101.md`のようなファイルに書いて、`adelie explain`で表示する
//!
//! - 原因と直し方が同じものは、1つの番号にする
//! - コンパイラの処理の順番ではなく、利用者から見た種類で分ける。1つの種類が100を超えたら、空いている`E10xx`以降を続きに使う
//! - 番号は変えない。使わなくなった番号も、別のエラーに使わない

use std::fmt;

/// 番号と名前の一覧から、`Code`と、番号ごとの説明を作る
macro_rules! codes {
    ($($number:ident = $name:ident,)*) => {
        #[derive(Clone, Copy, Debug, PartialEq, Eq)]
        pub enum Code {
            $($name,)*
        }

        impl fmt::Display for Code {
            fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
                f.write_str(match self {
                    $(Code::$name => stringify!($number),)*
                })
            }
        }

        /// 番号と、その説明。番号の順に並ぶ
        const EXPLANATIONS: &[(&str, &str)] = &[
            $((
                stringify!($number),
                include_str!(concat!("explain/", stringify!($number), ".md")),
            ),)*
        ];
    };
}

codes! {
    // E01xx: 構文
    E0101 = UnexpectedToken,
    E0102 = UnclosedDelimiter,
    E0103 = InvalidLiteral,
    E0104 = AmbiguousRange,
    E0105 = OtherLanguageSyntax,
    E0106 = InvalidAttribute,
    E0107 = InvalidMacroArgs,
    E0108 = InvalidLetCondition,
    E0109 = InvalidJump,
    E0110 = InvalidParam,
    E0111 = InvalidMain,
    E0112 = InvalidExtern,
    E0113 = LimitExceeded,
    E0114 = NotSupportedYet,
    E0115 = MisplacedItem,
    E0116 = InvalidFieldDeclaration,
    // E02xx: 名前、モジュール
    E0201 = NameNotFound,
    E0202 = MemberNotFound,
    E0203 = UnresolvedPath,
    E0204 = DuplicateName,
    E0205 = PrivateItem,
    E0206 = AmbiguousName,
    E0207 = WrongKindOfName,
    E0208 = FileNotLoaded,
    E0209 = InvalidConstantName,
    E0210 = UnusedVariable,
    // E03xx: 型
    E0301 = MismatchedTypes,
    E0302 = UnknownType,
    E0303 = WrongArgCount,
    E0304 = WrongGenericArgCount,
    E0305 = WrongNamedArgs,
    E0306 = WrongFields,
    E0307 = InvalidOperand,
    E0308 = InvalidCast,
    E0309 = NotIterable,
    E0310 = NotIndexable,
    E0311 = InvalidQuestionMark,
    E0312 = UnusedResult,
    E0313 = OutOfRange,
    E0314 = NotConstant,
    E0315 = InfiniteType,
    E0316 = UnusedTypeParam,
    E0317 = InvalidAssignment,
    E0318 = InvalidSlice,
    E0319 = NotCallable,
    E0320 = InvalidGenericArg,
    // E04xx: トレイト
    E0401 = TraitNotImplemented,
    E0402 = MissingTraitItems,
    E0403 = WrongTraitItem,
    E0404 = ConflictingImpls,
    E0405 = CannotImplement,
    E0406 = CannotDerive,
    E0407 = InvalidDyn,
    E0408 = UnsuitableField,
    E0409 = CyclicSupertraits,
    E0410 = InvalidBound,
    // E05xx: パターン
    E0501 = NonExhaustivePatterns,
    E0502 = UnreachablePattern,
    E0503 = InvalidPattern,
    E0504 = InconsistentPatterns,
    E0505 = ElseContinues,
    E0506 = WrongPatternFields,
    // E06xx: 所有権、借用、スレッド
    E0601 = UseAfterMove,
    E0602 = CannotMove,
    E0603 = NotMutable,
    E0604 = Uninitialized,
    E0605 = BorrowConflict,
    E0606 = DanglingReference,
    E0607 = InvalidMutReference,
    E0608 = ThreadUnsafe,
    E0609 = ExplicitDrop,
    E0610 = DropInClosure,
    // E07xx: .NETのライブラリ
    E0701 = NoOverload,
    E0702 = AmbiguousOverload,
    E0703 = CannotPassToDotnet,
    E0704 = CannotDowncast,
    E0705 = ReadOnlyMember,
    E0706 = InvalidAssembly,
    E0707 = NoConstructor,
    E0708 = InvalidShared,
    E0709 = UnsupportedMember,
    E0710 = OwnedByDotnet,
    // E08xx: `adelie.toml`、パッケージ
    E0801 = InvalidManifest,
    E0802 = PackageNotFound,
    E0803 = InvalidLibrary,
    E0804 = OutdatedLock,
    E0805 = ChangedPackage,
    E0806 = UnsupportedPackage,
    E0807 = NuGetProblem,
    E0808 = NothingToFetch,
    E0809 = UnknownLicense,
    // E09xx: コマンド、環境
    E0901 = InvalidCommand,
    E0902 = FileAccess,
    E0903 = MissingTool,
    E0904 = InvalidOutput,
    E0905 = CompilerBug,
    E0906 = NoTests,
    E0907 = NotFormatted,
}

/// 番号の上2桁ごとの、種類の名前
const CATEGORIES: [&str; 9] = [
    "Syntax",
    "Names and modules",
    "Types",
    "Traits",
    "Patterns",
    "Ownership, references and threads",
    ".NET libraries",
    "Libraries and packages",
    "Commands and environment",
];

/// `code`の説明。`E0101`の他に、`e0101`と`101`でもよい
pub fn explain(code: &str) -> Option<String> {
    let digits = code.strip_prefix(['E', 'e']).unwrap_or(code);
    if !digits.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    let code = format!("E{digits:0>4}");
    let mut explanations = EXPLANATIONS.iter();
    let (_, text) = explanations.find(|(other, _)| *other == code)?;
    Some(to_plain_text(text))
}

/// 全ての番号と、短い説明の一覧
pub fn explain_all() -> String {
    let mut text = String::new();
    for (i, category) in CATEGORIES.iter().enumerate() {
        text += &format!("{category}\n");
        let prefix = format!("E{:02}", i + 1);
        for (code, explanation) in EXPLANATIONS {
            if code.starts_with(&prefix) {
                let title = explanation.lines().next().unwrap_or_default();
                text += &format!("  {}\n", title.trim_start_matches("# "));
            }
        }
        text += "\n";
    }
    text + "for the causes of an error and how to fix it, try `adelie explain E0101`\n"
}

/// 端末で読みやすいように、Markdownの見出しとコードの記号を取り除いて、コードを字下げする
fn to_plain_text(markdown: &str) -> String {
    let mut text = String::new();
    let mut is_code = false;
    for line in markdown.lines() {
        if line.starts_with("```") {
            is_code = !is_code;
        } else if is_code && !line.is_empty() {
            text += &format!("    {line}\n");
        } else {
            text += &format!("{}\n", line.trim_start_matches("# "));
        }
    }
    text
}
