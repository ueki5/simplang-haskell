struct Point { x: i64, y: i64 }

struct Rect {
    min: Point,
    max: Point,
    tag: u8,
}

fn add(a: Point, b: Point) -> Point {
    a.x = a.x + b.x;
    a.y = a.y + b.y;
    a
}

fn corners(r: Rect) -> [Point; 2] { [r.min, r.max] }

fn main() -> i64 {
    let p = Point { x: 1, y: 2 };
    let q = add(p, Point { x: 10, y: 20 });
    p = add(add(p, q), q);
    let cs = corners(Rect { min: p, max: q, tag: b'R' });
    p.x * 100 + p.y + q.x + cs[1].y
}
