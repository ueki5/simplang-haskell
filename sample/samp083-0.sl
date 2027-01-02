enum Light { Red, Yellow, Green }

fn next(l: Light) -> Light {
    match l {
        Light::Red => Light::Green,
        Light::Green => Light::Yellow,
        Light::Yellow => Light::Red,
    }
}

fn wait(l: &Light) -> i64 {
    match l {
        Light::Red => 60,
        Light::Yellow | Light::Green => {
            let base = 5;
            base * (*l as i64)
        }
    }
}

fn main() -> i64 {
    let lights = [Light::Red, Light::Green];
    let total = 0;
    for l in &lights {
        *l = next(*l);
        total = total + wait(l);
    }
    total
}
