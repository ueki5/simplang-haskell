struct Token { text: &str, kind: i64 }

fn total(names: &[&str]) -> i64 {
    let n = 0;
    let i: usize = 0;
    while i < names.len() {
        n = n + names[i].len() as i64;
        i = i + 1;
    }
    n
}

fn main() -> i64 {
    let names = ["a", "bc", "def"];
    names[0] = "wxyz";
    let t = Token { text: names[1], kind: 7 };
    let a = [1, 2, 3];
    let b = [10, 20];
    let rows: [&[i64]; 2] = [&a, &b];
    let s: &[i64] = &a;
    let p = &s;
    *p = rows[1];
    total(&names) * 1000 + t.text.len() as i64 * 100 + t.kind * 10 + s[1] + rows[0].len() as i64
}
