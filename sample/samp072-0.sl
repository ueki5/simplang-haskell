static MAGIC: &[u8] = b"\x89PNG\r\n\x1a\n";

fn starts_with(data: &[u8], prefix: &[u8]) -> bool {
    if data.len() < prefix.len() { return false; }
    for i in 0..prefix.len() { if data[i] != prefix[i] { return false; } }
    true
}

fn main() -> &str {
    let sjis = b"\x82\xa0";
    let file = b"\x89PNG\r\n\x1a\n\0\0\0\rIHDR";
    if sjis.len() == 2 && starts_with(file, MAGIC) { "png" } else { "unknown" }
}
