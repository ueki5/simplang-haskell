struct Dir { name: String, size: i64, subs: Vec<Dir> }

fn split(s: &str, sep: &str) -> Vec<String> {
    let out: Vec<String> = Vec::new();
    let rest = s;
    while rest.find(sep).is_some() {
        let i = rest.find(sep).unwrap();
        out.push(rest[..i].to_string());
        rest = &rest[i + sep.len()..];
    }
    out.push(rest.to_string());
    out
}

fn total(d: &Dir) -> i64 {
    let sum = d.size;
    for sub in &d.subs { sum = sum + total(sub); }
    sum
}

fn main() -> i64 {
    let words = split("usr,home,tmp", ",");
    let root = Dir { name: "/".to_string(), size: 2, subs: Vec::new() };
    for w in &words { root.subs.push(Dir { name: *w, size: w.len() as i64, subs: Vec::new() }); }
    root.subs[1].subs.push(Dir { name: words.pop().unwrap(), size: 30, subs: Vec::new() });
    let copy = root;
    copy.subs.pop();
    total(&root)
}
