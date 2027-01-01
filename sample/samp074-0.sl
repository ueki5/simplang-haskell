fn width(s: &str) -> i64 {
    let n = 0;
    for c in s.chars() { n = n + if c < '\u{80}' { 1 } else { 2 }; }
    n
}

fn contains(s: &str, target: char) -> bool {
    for c in s.chars() { if c == target { return true; } }
    false
}

fn main() -> i64 {
    let s = "abc、こんにちは";
    if contains(s, 'に') && !contains(s, 'x') { width(s) } else { 0 }
}
