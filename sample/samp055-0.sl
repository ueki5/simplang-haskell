struct Point { x: i64, y: i64 }
struct Item { id: u8, pos: Point, next: &Item }

static ORIGIN: Point = Point { x: 1, y: 2 };
static PX: &i64 = &ORIGIN.x;
static ITEMS: [Item; 2] = [
    Item { id: 1, pos: Point { x: 3, y: 4 }, next: &ITEMS[1] },
    Item { id: 2, pos: Point { x: 5, y: 6 }, next: &ITEMS[1] }
];

fn sum(p: &Item) -> i64 {
    let s = p.pos.x;
    while p != p.next { p = p.next; s = s + p.pos.x; }
    s
}

fn main() -> i64 {
    *PX = 10;
    ORIGIN.y = ITEMS[0].pos.y;
    let o = ORIGIN;
    sum(&ITEMS[0]) * 100 + o.x + o.y
}
