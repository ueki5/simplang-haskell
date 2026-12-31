struct Item { price: i64, count: i64 }

fn total(items: &[Item]) -> i64 {
    let sum = 0;
    for it in items {
        if it.count == 0 { continue; }
        sum = sum + it.price * it.count;
    }
    sum
}

fn main() -> i64 {
    let a = [1, 2, 3];
    for x in &a { *x = *x * 10; }
    let n = 0;
    for x in &a[1..] { n = n + *x; }
    let items = [Item { price: 5, count: 2 }, Item { price: 9, count: 0 }];
    total(&items) * 100 + n
}
