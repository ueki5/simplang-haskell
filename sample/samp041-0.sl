const N: usize = 4;
const M: usize = N * 2;

static BUF: [i64; N + 1] = [10; N + 1];

fn sum(p: &[i64; N]) -> i64 {
    let t = 0;
    let i = 0usize;
    while i < N {
        t = t + p[i];
        i = i + 1;
    }
    t
}

fn main() -> i64 {
    let a: [i64; N] = [1, 2, 3, 4];
    let b: [i32; M] = [1; M];
    let c = [true; 2 * N - 1];
    sum(&a) + BUF[N] + b.len() as i64 + c.len() as i64
}
