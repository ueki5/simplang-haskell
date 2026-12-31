static N: i64 = 0;

fn next() -> i64 { N = N + 1; N }

fn main() -> i64 {
    let c = true;
    if c { next() } else { 20 };
    { next(); [1, 2, 3] };
    while N < 5 { next(); };
    { 1 };
    N
}
