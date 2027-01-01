static T: [u8; 4000000] = [7; 4000000];

fn main() -> i64 {
    let a = [0u8; 1048576];
    let b = a;
    let same = a == b;
    b[1048575] = T[3999999];
    if same && a != b { a.len() as i64 + b[1048575] as i64 } else { 0 }
}
