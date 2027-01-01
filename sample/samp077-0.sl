fn find(names: &[&str], key: &str) -> i64 {
    for i in 0..names.len() {
        if names[i] == key { return i as i64; }
    }
    -1
}

fn is_png(data: &[u8]) -> bool {
    data.len() >= 4 && &data[..4] == b"\x89PNG"
}

fn main() -> i64 {
    let names = ["apple", "banana", "みかん"];
    if "apple" < "banana" && is_png(b"\x89PNG\r\n") { find(&names, "みかん") } else { -1 }
}
