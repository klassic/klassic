use std::collections::HashMap;

// The stock of a shop after each change, to look at any of them later. The
// maps of the standard library share nothing, so each version is a copy.
fn main() {
    let mut stock: HashMap<i32, i32> = (0..2000).map(|item| (item, 100)).collect();

    let mut history = vec![stock.clone()];
    let mut seed = 1;
    while history.len() <= 5000 {
        seed = (seed * 137 + 187) % 30011;
        let item = seed % 2000;
        *stock.get_mut(&item).unwrap() += seed % 7 - 3;
        history.push(stock.clone());
    }

    let mut total = 0;
    for day in 0..=5000 {
        for item in 0..20 {
            total += history[day][&(item * 97)];
        }
    }
    println!("{total}");
    println!("{}", history[0][&1000]);
    println!("{}", history[5000][&1000]);
}
