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
