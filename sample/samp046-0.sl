static T: [i64; 3] = [1, 2, 3];

fn fill(p: &[i64; 3], q: &[i64; 3]) {
    *p = *q;
}

fn main() -> i64 {
    let a = T;
    let b: [i64; 3] = a;
    a[0] = 10;
    b = [b[2], b[1], b[0]];
    let c = [0; 3];
    fill(&c, &b);
    T = c;
    a[0] + b[0] + c[2] + T[1]
}
