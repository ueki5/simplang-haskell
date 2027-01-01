fn join(parts: &[&str], sep: &str) -> String {
    let out = String::new();
    for p in parts {
        if out.len() > 0 { out.push_str(sep); }
        out.push_str(*p);
    }
    out
}

fn quote(s: &str) -> String { "「" + s + "」" }

fn main() -> String {
    let words = ["りんご", "みかん"];
    let s = quote(join(&words, "・").as_str());
    s.push('！');
    s
}
