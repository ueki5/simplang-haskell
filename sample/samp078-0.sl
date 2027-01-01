fn label(n: i64) -> String {
    if n < 0 { "負".to_string() } else { String::from("0以上") }
}

fn width(s: &str) -> i64 {
    let n = 0;
    for c in s.chars() { n = n + 1; }
    n
}

fn main() -> String {
    let a = label(-5);
    let b = a;
    a = label(5);
    if b == "負" && a != b && width(&a) == 3 { a } else { String::new() }
}
