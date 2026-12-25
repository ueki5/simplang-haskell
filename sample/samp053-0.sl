struct Point { x: i64, y: i64 }

struct Rect {
    min: Point,
    max: Point,
    tag: u8,
}

fn area(r: &Rect) -> i64 { (r.max.x - r.min.x) * (r.max.y - r.min.y) }
fn shift(p: &Point, d: i64) { p.x = p.x + d; }

fn main() -> i64 {
    let a = Point { x: 1, y: 2 };
    let r = Rect { min: a, max: Point { x: 4, y: 6 }, tag: b'R' };
    r.max.x = 5;
    shift(&r.min, 1);
    let rs = [r, r];
    rs[1].min = rs[0].max;
    area(&rs[0]) * 10 + area(&rs[1]) + a.x
}
