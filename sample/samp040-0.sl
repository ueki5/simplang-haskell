extern "C" {
    fn putchar(c: i32) -> i32;
    pub fn labs(x: i64) -> i64;
}

fn main() -> i64 {
    putchar(72);
    putchar(105);
    putchar(10);
    labs(-5)
}
