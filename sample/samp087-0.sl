fn primes(n: usize) -> Vec<usize> {
    let v: Vec<usize> = Vec::new();
    for i in 2..n {
        let ok = true;
        for p in &v { if i % *p == 0 { ok = false; break; } }
        if ok { v.push(i); }
    }
    v
}

fn sum(a: &[usize]) -> usize {
    let s = 0usize;
    for x in a { s = s + *x; }
    s
}

fn main() -> usize {
    let v = primes(20);
    let last = v.pop().unwrap();
    v[0] = 1;
    let x = if v.get(100).is_none() { *v.get(3).unwrap() } else { 0 };
    last + sum(&v[..3]) + v.len() + x
}
