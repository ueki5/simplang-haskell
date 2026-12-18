static T: [i64; 3] = [1, 2, 3];

fn main() -> i64 {
    let c = true;
    let a = if c { T } else { [0; 3] };
    let b: [i32; 2] = {
        let x: i32 = 5;
        [x, x + 1]
    };
    a = if a[0] == 1 { [a[2], a[1], a[0]] } else { a };
    let same = a == { [3, 2, 1] };
    if same { a[0] * 10 + (b[1] as i64) } else { 0 }
}
