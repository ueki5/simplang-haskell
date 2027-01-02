fn host(url: &str) -> Option<&str> {
    let start = match url.find("://") { Some(i) => i + 3, None => { return None; } };
    let rest = &url[start..];
    let end = rest.find("/").unwrap_or(rest.len());
    rest.get(..end)
}

fn main() -> i64 {
    let s = String::from("https://example.com/あ");
    let h = host(&s).unwrap();
    let c = s.pop().unwrap();
    let n = if s.get(0..100).is_none() && c == 'あ' { 11 } else { 0 };
    h.len() as i64 + s.len() as i64 + n
}
