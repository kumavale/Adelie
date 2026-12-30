//! パッケージのバージョン

use std::cmp::Ordering;

/// NuGetのバージョンを、パッケージのディレクトリの名前と同じ形にする。`1.*`や`[1.0,2.0)`のような範囲は、使えない。
/// e.g. `1.0` -> `1.0.0`、`1.2.3.0-Beta+abc` -> `1.2.3-beta`
pub fn normalize_version(version: &str) -> Option<String> {
    let is_word = |part: &str| {
        !part.is_empty() && part.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'-')
    };
    let are_words = |text: &str| text.split('.').all(is_word);
    let (version, build) = version.split_once('+').unwrap_or((version, "0"));
    let (numbers, label) = match version.split_once('-') {
        Some((numbers, label)) => (numbers, Some(label)),
        None => (version, None),
    };
    if !are_words(build) || !label.is_none_or(are_words) {
        return None;
    }
    let mut numbers = numbers
        .split('.')
        .map(|part| {
            let is_number = part.bytes().all(|b| b.is_ascii_digit());
            part.parse::<i32>().ok().filter(|_| is_number)
        })
        .collect::<Option<Vec<_>>>()?;
    if numbers.len() > 4 {
        return None;
    }
    if numbers.len() == 4 && numbers[3] == 0 {
        numbers.pop();
    }
    numbers.resize(numbers.len().max(3), 0);
    let numbers = numbers.iter().map(i32::to_string).collect::<Vec<_>>();
    let label = label.map_or(String::new(), |label| format!("-{label}"));
    Some((numbers.join(".") + &label).to_ascii_lowercase())
}

/// `-beta`などが付いた、正式に公開する前のバージョンか
pub fn is_prerelease(version: &str) -> bool {
    version.contains('-')
}

/// `normalize_version`で変換したバージョンの、新しさを比べる。`1.0.0`は、`1.0.0-beta`より新しい
pub fn compare(a: &str, b: &str) -> Ordering {
    let split = |version: &str| {
        let (numbers, label) = version.split_once('-').unwrap_or((version, ""));
        let numbers = numbers
            .split('.')
            .map(|part| part.parse::<i32>().unwrap_or(0));
        let mut numbers = numbers.collect::<Vec<_>>();
        numbers.resize(4, 0);
        (numbers, label.to_string())
    };
    let ((numbers, label), (other_numbers, other_label)) = (split(a), split(b));
    let compare_labels = || match (label.is_empty(), other_label.is_empty()) {
        (false, false) => {
            let parts = label.split('.').map(Part::new);
            parts.cmp(other_label.split('.').map(Part::new))
        }
        (is_release, other_is_release) => is_release.cmp(&other_is_release),
    };
    numbers.cmp(&other_numbers).then_with(compare_labels)
}

/// `-beta.10`などの、`.`で区切った部分。数字だけのものは、数の大きさで比べて、他のものより古い
#[derive(PartialEq, Eq, PartialOrd, Ord)]
enum Part<'a> {
    /// 日時などの大きな数もあるので、桁数と、数字の並びで比べる
    Number(usize, &'a str),
    Text(&'a str),
}

impl<'a> Part<'a> {
    fn new(text: &'a str) -> Self {
        if text.bytes().all(|b| b.is_ascii_digit()) {
            let digits = text.trim_start_matches('0');
            Part::Number(digits.len(), digits)
        } else {
            Part::Text(text)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// 古い順に並べたもの
    #[test]
    fn order() {
        let versions = [
            "0.9.0",
            "1.0.0-1",
            "1.0.0-2",
            "1.0.0-10",
            "1.0.0-20261231235959999999999",
            "1.0.0-alpha",
            "1.0.0-alpha.1",
            "1.0.0-alpha.2",
            "1.0.0-alpha.10",
            "1.0.0-alpha.beta",
            "1.0.0-beta",
            "1.0.0-beta-1",
            "1.0.0",
            "1.0.0.1",
            "1.2.0",
            "1.10.0",
            "2.0.0-rc.1",
        ];
        for (i, a) in versions.iter().enumerate() {
            assert_eq!(is_prerelease(a), a.contains('-'));
            for (j, b) in versions.iter().enumerate() {
                assert_eq!(compare(a, b), i.cmp(&j), "{a} {b}");
            }
        }
    }

    #[test]
    fn normalized() {
        for (version, expect) in [
            ("1", "1.0.0"),
            ("1.0", "1.0.0"),
            ("13.0.3", "13.0.3"),
            ("1.02.3.0", "1.2.3"),
            ("1.2.3.4", "1.2.3.4"),
            ("1.0.0-Beta.1-x+Abc.1", "1.0.0-beta.1-x"),
        ] {
            assert_eq!(normalize_version(version).as_deref(), Some(expect));
        }
        for version in [
            "",
            "1.",
            "1.*",
            "*",
            "[1.0]",
            "(1.0,2.0)",
            "1.0-",
            "1.0-*",
            "1.0+",
            "1.0-a..b",
            "+1",
            "-1",
            "1.2.3.4.5",
            "99999999999",
            "1.0.0/..",
            "v1.0",
        ] {
            assert_eq!(normalize_version(version), None, "{version}");
        }
    }
}
