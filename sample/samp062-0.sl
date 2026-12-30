fn skip(s: &str, n: usize) -> &str { &s[n..] }

fn main() -> &str {
    let s = "こんにちは、世界";
    let hello = &s[..15];
    let rest = skip(s, hello.len());
    &rest[3..]
}
