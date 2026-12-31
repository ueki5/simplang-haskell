fn gcd(a: i64, b: i64) -> i64 { if b == 0 { a } else { gcd(b, a % b) } }

fn digit_sum(n: u32) -> u32 {
    let s = 0u32;
    while n != 0 { s = s + n % 10; n = n / 10; }
    s
}

fn main() -> i64 {
    let evens = 0;
    for i in 0..10 { if i % 2 == 0 { evens = evens + 1; } }
    gcd(1071, 462) * 1000 + digit_sum(4_294_967_295) as i64 * 10 + evens
}
