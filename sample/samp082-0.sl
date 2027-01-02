fn first_even(s: &[i64]) -> i64 {
    for x in s {
        let half = if *x % 2 == 0 { *x / 2 } else { continue; };
        return half * 2;
    }
    return -1;
}

fn sign(x: i64) -> i64 {
    if x < 0 { return -1; } else { return 1; }
}

fn main() -> i64 {
    let a = [3, 5, 8, 10];
    first_even(&a) * sign(-2)
}
