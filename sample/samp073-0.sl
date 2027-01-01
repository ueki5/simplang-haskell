static VOWELS: [char; 5] = ['a', 'e', 'i', 'o', 'u'];

fn is_vowel(c: char) -> bool {
    for v in &VOWELS { if *v == c { return true; } }
    false
}

fn to_upper(c: char) -> char {
    if 'a' <= c && c <= 'z' { (c as u8 - 32) as char } else { c }
}

fn main() -> char {
    if is_vowel('e') && 'あ' as u32 == 0x3042 { to_upper('e') } else { '?' }
}
