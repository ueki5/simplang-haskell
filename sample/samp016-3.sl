fn main() -> i64 {
    let a = 5000000000i64 as i32;
    let b = &a;
    let c:i64 = *b as i64;
    c
}
