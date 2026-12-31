fn count_until_zero(a: &[i64]) -> usize {
    let i: usize = 0;
    while i < a.len() && a[i] != 0 { i = i + 1; }
    i
}

fn is_word(c: u8) -> bool {
    c >= b'a' && c <= b'z' || c >= b'A' && c <= b'Z' || c == b'_'
}

fn main() -> i64 {
    let a = [3, 1, 0, 4];
    let b = [5, 6, 7];
    let s = [b'x', b'1', b'_', b'Q'];
    let n = 0;
    for c in &s { if is_word(*c) { n = n + 1; } }
    (count_until_zero(&a) * 10 + count_until_zero(&b)) as i64 * 10 + n
}
