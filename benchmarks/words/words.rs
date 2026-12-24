use std::collections::HashMap;

fn main() {
    let mut counts: HashMap<String, i32> = HashMap::new();
    let mut seed = 1;
    for _ in 0..1000000 {
        seed = (seed * 137 + 187) % 30011;
        *counts.entry(format!("w{seed}")).or_insert(0) += 1;
    }
    println!("{}", counts.len());
    println!("{}", counts["w1000"]);
}
