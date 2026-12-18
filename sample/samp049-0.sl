fn main() -> i64 {
    let c = true;
    let b: [i32; 2] = [5, 6];
    let x = if c { [1i32, 2] } else { [3, 4] };
    let y = if c { [7, 8] } else { b };
    let z = if c { [1, 2] } else { [3, 4] };
    if b == { [5, 6] } {
        (x[1] + y[0]) as i64 + z[0]
    } else { 0 }
}
