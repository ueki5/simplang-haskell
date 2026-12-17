static T: [i64; 3] = [1, 2, 3];

fn same(p: &[i64; 3], q: &[i64; 3]) -> bool {
    *p == *q
}

fn main() -> i64 {
    let a = [1, 2, 3];
    let b: [i32; 2] = [5, 6];
    let r = 0;
    if a == T {
        r = r + 1;
    }
    if same(&a, &T) {
        r = r + 10;
    }
    if b != [5, 7] {
        r = r + 100;
    }
    if a == [0; 3] {
        r = r + 1000;
    }
    r
}
