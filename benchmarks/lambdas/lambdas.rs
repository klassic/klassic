fn twice(f: impl Fn(i32) -> i32, x: i32) -> i32 {
    f(f(x))
}

fn main() {
    let xs: Vec<i32> = (0..1000).collect();
    let mut total = 0i64;
    for round in 0..5000 {
        let ys: Vec<i32> = xs.iter().map(|x| twice(|y| y + round, *x)).collect();
        let zs: Vec<i32> = ys.into_iter().filter(|x| x % 3 == 0).collect();
        total += zs.iter().fold(0, |a, x| a + x) as i64;
    }
    println!("{total}");
}
