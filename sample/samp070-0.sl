static USAGE: &str = "usage: calc FILE
  -h  show help
";

fn main() -> &str {
    if USAGE.len() == 33 {
        "one \
         two"
    } else {
        USAGE
    }
}
