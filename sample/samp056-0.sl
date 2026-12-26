import "lib/samp056lib.sl";

struct Rect { min: Point, max: Point }
static ORIGIN: Point = Point { x: 1, y: 2 };

fn main() -> i64 {
    let r = Rect { min: ORIGIN, max: add(ORIGIN, Point { x: 10, y: 20 }) };
    let c = counter(5);
    next(&c);
    c.step = 7;
    r.max.x * 100 + r.max.y + next(&c)
}
