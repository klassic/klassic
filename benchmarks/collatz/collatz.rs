fn steps(start: i64) -> i32 {
    let mut n = start;
    let mut count = 0;
    while n != 1 {
        n = if n % 2 == 0 { n / 2 } else { 3 * n + 1 };
        count += 1;
    }
    count
}

fn main() {
    let mut best = 0;
    for i in 1..2000000 {
        let s = steps(i as i64);
        if s > best {
            best = s;
        }
    }
    println!("{best}");
}
