fn shout(name: &str) -> String {
    let s = name.to_string();
    let bang = String::from("！");
    s.push_str(&bang);
    s
}

fn main() -> usize {
    let n = 0usize;
    for i in 0..1000 {
        let t = shout("りんご") + "。";
        n = n + t.len();
    }
    n
}
