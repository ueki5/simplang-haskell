fn puts(x: i64) -> i64 { x * 2 }

fn exit(x: i64) -> i64 { x + 1 }

static printf: i64 = 3;

fn main() -> i64 {
    let a = [10, 20, 30];
    let i = puts(1) + exit(0) + printf;
    a[i as usize]
}
