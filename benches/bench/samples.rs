//! 測った時間の比べ方

/// 1つのものを測る回数の最小値。これよりも少ないと、たまたま遅かった1回だけで、差があるか分からなくなる
/// (`ignored`が0になる)
pub const MIN_ROUNDS: usize = 12;

/// これよりも小さい差は、同じソースを別々にビルドした時の、コードの配置の違いなどでも起こる。
/// そのため、速くなったとも遅くなったとも言わない
const MIN_CHANGE: f64 = 0.02;

/// 測った順番に並べた、秒数
pub struct Samples(pub Vec<f64>);

/// 速さの違い。割合で表し、遅くなった場合は正の数になる
pub struct Change {
    pub median: f64,
    /// 99%以上の確率で、本当の値がこの間にある
    pub range: (f64, f64),
}

impl Samples {
    pub fn median(&self) -> f64 {
        median(&sorted(self.0.clone()))
    }

    pub fn fastest(&self) -> f64 {
        sorted(self.0.clone())[0]
    }

    /// `base`と同時に測った場合の違い。他のプログラムなどの影響は、同時に測った相手にも出るので、
    /// 1回ごとの比を使う
    pub fn change_from(&self, base: &Samples) -> Change {
        let ratios = self.0.iter().zip(&base.0).map(|(a, b)| a / b - 1.0);
        let ratios = sorted(ratios.collect());
        let ignored = ignored(ratios.len());
        Change {
            median: median(&ratios),
            range: (ratios[ignored], ratios[ratios.len() - 1 - ignored]),
        }
    }
}

impl Change {
    /// 偶然ではない違いがある場合に、表示するもの
    pub fn verdict(&self) -> &'static str {
        if self.median.abs() < MIN_CHANGE {
            ""
        } else if self.range.0 > 0.0 {
            "slower"
        } else if self.range.1 < 0.0 {
            "faster"
        } else {
            ""
        }
    }
}

fn sorted(mut values: Vec<f64>) -> Vec<f64> {
    values.sort_by(f64::total_cmp);
    values
}

fn median(sorted: &[f64]) -> f64 {
    let middle = sorted.len() / 2;
    match sorted.len() % 2 {
        0 => (sorted[middle - 1] + sorted[middle]) / 2.0,
        _ => sorted[middle],
    }
}

/// 並べた`count`個の値のうち、両端からこの数ずつを除いても、残りの範囲に本当の中央値が99%以上の確率で
/// 含まれる、最大の数。それぞれの値は、半分の確率で中央値よりも小さいので、二項分布から計算できる
fn ignored(count: usize) -> usize {
    // `count`個のうち、中央値よりも小さいものが、ちょうど`ignored`個の確率
    let mut exactly = 0.5f64.powi(count as i32);
    let mut at_most = exactly;
    let mut ignored = 0;
    loop {
        exactly *= (count - ignored) as f64 / (ignored + 1) as f64;
        at_most += exactly;
        if at_most * 2.0 > 0.01 {
            return ignored;
        }
        ignored += 1;
    }
}

pub fn show_time(seconds: f64) -> String {
    match seconds {
        1.0.. => format!("{seconds:.2} s"),
        _ => format!("{:.1} ms", seconds * 1000.0),
    }
}
