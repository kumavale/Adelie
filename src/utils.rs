pub trait Digits {
    fn digits(s: usize) -> usize {
        match s {
            0..=9 => 1,
            10..=99 => 2,
            100..=999 => 3,
            1000..=9999 => 4,
            10000..=99999 => 5,
            100000..=999999 => 6,
            1000000..=9999999 => 7,
            10000000..=99999999 => 8,
            100000000..=999999999 => 9,
            _ => 10,
        }
    }
}

impl Digits for usize {}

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
