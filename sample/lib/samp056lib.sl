pub struct Point { pub x: i64, pub y: i64 }
pub struct Counter { n: i64, pub step: i64 }

pub fn add(a: Point, b: Point) -> Point { Point { x: a.x + b.x, y: a.y + b.y } }
pub fn counter(step: i64) -> Counter { Counter { n: 0, step } }
pub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }
