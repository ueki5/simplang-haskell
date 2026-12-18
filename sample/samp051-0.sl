fn rev(a: [i64; 3]) -> [i64; 3] {
    [a[2], a[1], a[0]]
}

fn pick(c: bool) -> [i64; 3] {
    if c { return rev([1, 2, 3]); }
    [0; 3]
}

fn main() -> i64 {
    let a = rev([4, 5, 6]);
    a = pick(true);
    let s = rev(rev(a));
    pick(false);
    if rev(s) == [1, 2, 3] { a[0] * 10 + s[2] } else { 0 }
}
