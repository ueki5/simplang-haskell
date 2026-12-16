extern "C" {
    fn putchar(c: i32) -> i32;
}

static MSG: [u8; 6] = [b'H', b'e', b'l', b'l', b'o', b'\n'];

fn shift(c: u8, k: u8) -> u8 {
    if c >= b'a' {
        if c <= b'z' {
            let n = c - b'a' + k;
            while n >= 26 {
                n = n - 26;
            }
            return n + b'a';
        }
    }
    c
}

fn print(p: &[u8; 6]) {
    let i = 0usize;
    while i < 6 {
        putchar(p[i] as i32);
        i = i + 1;
    }
}

fn main() -> u8 {
    print(&MSG);
    let i = 0usize;
    while i < 6 {
        MSG[i] = shift(MSG[i], 3);
        i = i + 1;
    }
    print(&MSG);
    MSG[1] + 200
}
