extern "C" {
    fn puts(s: &u8) -> i32;
}

fn pick(n: i64) -> &str {
    if n == 0 {
        "zero"
    } else if n == 1 {
        "one"
    } else {
        "many"
    }
}

fn say(s: &str) {
    puts(s.as_ptr());
}

fn main() -> &str {
    let i = 0;
    while i < 3 {
        say(pick(i));
        i = i + 1;
    }
    say("こんにちは\t\u{1F600}");
    let s = "日本語";
    if s.len() == 9 { "len() は UTF-8 のバイト数" } else { "?" }
}
