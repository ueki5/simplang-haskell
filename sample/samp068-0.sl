const FNV_OFFSET: u32 = 0x811c_9dc5;
const FLAGS: u8 = 0b1000_0101;

fn byte(x: u32, i: u32) -> u32 { x >> i * 8 & 0xff }

fn main() -> i64 {
    let sum = byte(FNV_OFFSET, 0) + byte(FNV_OFFSET, 3);
    let n = if FLAGS & 0b100 != 0 { 1_000 } else { 0 };
    n + sum as i64 + 0o17
}
