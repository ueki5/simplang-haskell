static LOG: i64 = 0;
static A: [i64; 3] = [0, 0, 0];

fn idx() -> usize {
    LOG = LOG * 10 + 1;
    1
}

fn val() -> i64 {
    LOG = LOG * 10 + 2;
    7
}

fn main() -> i64 {
    A[idx()] = val();
    let i: usize = 0;
    let a = [1, 2, 3];
    a[i] = { i = 2; 9 };
    LOG * 100 + A[1] * 10 + a[2]
}
