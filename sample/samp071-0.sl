fn count_chars(s: &str) -> i64 {
    let n = 0;
    for b in s.as_bytes() { if *b & 0xc0 != 0x80 { n = n + 1; } }
    n
}

fn truncate(s: &str, max: usize) -> &str {
    if max >= s.len() { return s; }
    let i = max;
    while !s.is_char_boundary(i) { i = i - 1; }
    &s[..i]
}

fn main() -> &str {
    let s = "こんにちは、abc";
    if count_chars(s) == 9 && s.as_bytes()[18] == b'a' { truncate(s, 10) } else { "?" }
}
