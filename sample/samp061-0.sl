fn sum(s: &[i64]) -> i64 {
    let n = 0;
    for i in 0..s.len() { n = n + s[i]; }
    n
}

fn sum_rec(s: &[i64]) -> i64 {
    if s.len() == 0 { 0 } else { s[0] + sum_rec(&s[1..]) }
}

fn main() -> i64 {
    let a = [10, 20, 30, 40, 50];
    let t = &a[1..4];
    t[0] = 21;
    sum(t) * 1000
        + sum(&a[..=1]) * 10
        + sum_rec(&t[1..])
        + a[5..].len() as i64
}
