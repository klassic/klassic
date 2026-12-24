fn count_primes(limit: i32) -> i32 {
    let mut composite = vec![false; limit as usize + 1];
    let mut count = 0;
    let mut i = 2;
    while i <= limit {
        if !composite[i as usize] {
            count += 1;
            let mut j = i as i64 * i as i64;
            while j <= limit as i64 {
                composite[j as usize] = true;
                j += i as i64;
            }
        }
        i += 1;
    }
    count
}

fn main() {
    let mut total = 0;
    for round in 0..10 {
        total += count_primes(5000000 + round);
    }
    println!("{total}");
}
