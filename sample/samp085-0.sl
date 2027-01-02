struct Node { value: i64, next: Option<&Node> }

fn find(head: &Node, v: i64) -> Option<&Node> {
    let cur = head;
    while true {
        if cur.value == v { return Some(cur); }
        cur = match cur.next { Some(n) => n, None => { return None; } };
    }
    None
}

fn main() -> i64 {
    let c = Node { value: 3, next: None };
    let b = Node { value: 20, next: Some(&c) };
    let a = Node { value: 1, next: Some(&b) };
    let x = match find(&a, 20) { Some(n) => n.value * 2, None => 0 };
    let y = match find(&a, 99) { Some(_) => 100, None => 2 };
    x + y
}
