/// `written`を`name`に直すために、変える文字の数。大文字と小文字は区別しない。似ていない場合は`None`
pub fn distance(written: &str, name: &str) -> Option<usize> {
    let to_chars = |name: &str| name.to_lowercase().chars().collect::<Vec<_>>();
    let (written, name) = (to_chars(written), to_chars(name));
    let limit = (written.len() / 3).max(1);
    if written.len().abs_diff(name.len()) > limit {
        return None;
    }
    // `costs[i]`は、`written`の調べた部分を、`name`の最初の`i`文字に直す場合の数
    let mut costs = (0..=name.len()).collect::<Vec<_>>();
    for (i, l) in written.iter().enumerate() {
        let mut diagonal = i;
        costs[0] = i + 1;
        for (j, r) in name.iter().enumerate() {
            let replaced = diagonal + usize::from(l != r);
            diagonal = costs[j + 1];
            costs[j + 1] = replaced.min(diagonal + 1).min(costs[j] + 1);
        }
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
