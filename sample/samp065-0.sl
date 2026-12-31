fn fnv1a(s: &[u8]) -> u32 {
    let h = 2166136261u32;
    for b in s { h = (h ^ *b as u32) * 16777619; }
    h
}

fn popcount(x: u32) -> i64 {
    let n = 0;
    while x != 0 { n = n + (x & 1) as i64; x = x >> 1; }
    n
}

fn main() -> i64 {
    let s = [b'a', b'b', b'c'];
    let h = fnv1a(&s);
    (h >> 16) as i64 * 100 + popcount(h)
}
