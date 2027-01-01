struct Person { name: String, tags: [String; 2], age: i64 }

fn renamed(p: Person, name: &str) -> Person {
    p.name = name.to_string();
    p
}

fn total(ps: &[Person]) -> usize {
    let n = 0usize;
    for p in ps {
        n = n + p.name.len();
        for t in &p.tags { n = n + t.len(); }
    }
    n
}

fn main() -> usize {
    let a = Person { name: "りんご".to_string(), tags: [String::from("赤"); 2], age: 1 };
    let ps = [a, renamed(a, "みかん")];
    ps[0].tags[1].push_str("い");
    total(&ps)
}