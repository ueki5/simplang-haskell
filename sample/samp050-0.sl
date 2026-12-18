static T: [i64; 3] = [1, 2, 3];

fn sum(a: [i64; 3]) -> i64 {
    a[0] = a[0] * 100;
    a[0] + a[1] + a[2]
}

fn main() -> i64 {
    let x = [4, 5, 6];
    let s = sum(x);
    let t = sum(if s > 0 { T } else { [0; 3] });
    s + t + x[0]
}
