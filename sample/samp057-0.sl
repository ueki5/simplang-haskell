struct Point { x: i64, y: i64 }
struct Rect { min: Point, max: Point, ws: [i64; 3] }

fn rect(d: i64) -> Rect {
    Rect { min: Point { x: d, y: 2 }, max: Point { x: 10, y: 20 }, ws: [7, 8, 9] }
}

fn rev(a: [i64; 3]) -> [i64; 3] { [a[2], a[1], a[0]] }

fn main() -> i64 {
    let i: usize = 1;
    let a = rect(1).max.x;
    let b = rect(1).ws[i];
    let c = rev([1, 2, 3])[0];
    let d = [100, 200][i];
    let p = rect(5).min;
    a + b + c + d + p.x + rev(rect(1).ws).len() as i64
}
