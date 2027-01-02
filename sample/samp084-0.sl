enum Shape { Circle(i64), Rect(i64, i64), Label(String), Empty }

fn area(s: &Shape) -> i64 {
    match s {
        Shape::Circle(r) => 3 * *r * *r,
        Shape::Rect(w, h) => *w * *h,
        Shape::Label(t) => t.len() as i64,
        Shape::Empty => 0,
    }
}

fn main() -> i64 {
    let shapes = [Shape::Circle(2), Shape::Rect(3, 4), Shape::Label("ab".to_string()), Shape::Empty];
    let total = 0;
    for s in &shapes {
        match s {
            Shape::Circle(r) => { *r = *r + 1; }
            Shape::Label(t) => { t.push('!'); }
            _ => { }
        }
        total = total + area(s);
    }
    total
}
