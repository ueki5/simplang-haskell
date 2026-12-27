static NAMES: [&str; 3] = ["a", "bc", "def"];

fn total(names: &[&str]) -> i64 {
    let n = 0;
    for i in 0..names.len() {
        n = n + names[i].len() as i64;
    }
    n
}

fn main() -> i64 {
    let s = 0;
    for i in 1..=10 {
        if i == 3 { continue; }
        if i > 5 { break; }
        s = s + i;
    }
    let t = 0;
    for i in 0..3 { for j in i..3 { t = t + 1; } }
    total(&NAMES) * 1000 + s * 10 + t
}
