struct Token { text: &str, kind: i64 }

static GREETING: &str = "hello";
static NAMES: [&str; 2] = ["a", "bc"];
static TABLE: [[i64; 2]; 2] = [[1, 2], [3, 4]];
static ROWS: [&[i64]; 2] = [&TABLE[0], &WIDE];
static WIDE: [i64; 3] = [5, 6, 7];
static KEYWORDS: [Token; 3] = [
    Token { text: "if", kind: 1 },
    Token { text: "while", kind: 2 },
    Token { text: "fn", kind: 3 }
];

fn find(n: usize) -> i64 {
    let i: usize = 0;
    while i < KEYWORDS.len() {
        if KEYWORDS[i].text.len() == n { return KEYWORDS[i].kind; }
        i = i + 1;
    }
    0
}

fn main() -> i64 {
    NAMES[0] = GREETING;
    find(5) * 1000 + NAMES[0].len() as i64 * 100 + ROWS[0][1] * 10 + ROWS[1].len() as i64
}
