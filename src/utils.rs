use std::cmp::Reverse;

/// `names`のうち、`written`を打ち間違えたと思われるもの。似ている順番に並べる。
/// 同じくらい似ている場合は、最初の文字が大文字か小文字かが同じものを優先する。
/// 余分な文字を書くよりも、書き忘れることの方が多いので、次に長い名前を優先する
pub fn similar<'n>(written: &str, names: impl IntoIterator<Item = &'n String>) -> Vec<&'n String> {
    let is_upper = |name: &str| name.starts_with(char::is_uppercase);
    let rank = |name: &'n String| {
        let has_other_case = is_upper(name) != is_upper(written);
        let distance = distance(written, name)?;
        Some((distance, has_other_case, Reverse(name.len()), name))
    };
    let mut found = (names.into_iter())
        .filter(|name| *name != written)
        .filter_map(rank)
        .collect::<Vec<_>>();
    found.sort();
    found.into_iter().map(|(.., name)| name).collect()
}

/// `written`を`name`に直すために、変える文字の数。隣の文字と入れ替えることも、1文字と数える。
/// 大文字と小文字は区別しない。似ていない場合は`None`
fn distance(written: &str, name: &str) -> Option<usize> {
    let to_chars = |name: &str| name.to_lowercase().chars().collect::<Vec<_>>();
    let (written, name) = (to_chars(written), to_chars(name));
    // 短い名前は、1文字違うだけで、別の意味になる
    let limit = match written.len() {
        0..3 => 0,
        len => len / 3,
    };
    if written.len().abs_diff(name.len()) > limit {
        return None;
    }
    // `costs[i]`は、`written`の調べた部分を、`name`の最初の`i`文字に直す場合の数
    let mut costs = (0..=name.len()).collect::<Vec<_>>();
    let mut previous = costs.clone();
    for (i, l) in written.iter().enumerate() {
        let mut next = vec![i + 1];
        for (j, r) in name.iter().enumerate() {
            let replaced = costs[j] + usize::from(l != r);
            let mut cost = replaced.min(costs[j + 1] + 1).min(next[j] + 1);
            if i > 0 && j > 0 && written[i - 1] == *r && name[j - 1] == *l {
                cost = cost.min(previous[j - 1] + 1);
            }
            next.push(cost);
        }
        previous = std::mem::replace(&mut costs, next);
    }
    Some(costs[name.len()]).filter(|cost| *cost <= limit)
}

pub fn remove_seq(name: &str) -> String {
    name.split(':').next().unwrap().to_string()
}

/// 1から始まる連番。書いた場所ごとに別の番号になる
#[macro_export]
macro_rules! seq {
    () => {{
        static ID: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(1);
        ID.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
    }};
}

#[cfg(test)]
mod tests {
    use super::similar;

    #[test]
    fn similar_names() {
        let check = |written: &str, names: &[&str], expect: &[&str]| {
            let names = names.iter().map(|name| name.to_string());
            assert_eq!(similar(written, &names.collect::<Vec<_>>()), expect);
        };
        // 入れ替え、書き忘れ、余分な文字、間違い、大文字と小文字
        check("cuont", &["count"], &["count"]);
        check("printn", &["print", "println"], &["println", "print"]);
        check("lenn", &["len"], &["len"]);
        check("Buttom", &["Button"], &["Button"]);
        check("OK", &["ok"], &["ok"]);
        check("nane", &["None", "name"], &["name", "None"]);
        // 短い名前と、違う部分が多い名前
        check("ab", &["ac", "b"], &[]);
        check("red", &["blue", "rod", "road"], &["rod"]);
        check("value", &["value"], &[]);
        check("", &["a", ""], &[]);
        check("日本後", &["日本語", "英語"], &["日本語"]);
    }
}
