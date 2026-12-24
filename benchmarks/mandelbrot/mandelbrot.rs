fn inside(size: i32) -> i32 {
    let mut count = 0;
    for y in 0..size {
        for x in 0..size {
            let cr = 2.0 * x as f64 / size as f64 - 1.5;
            let ci = 2.0 * y as f64 / size as f64 - 1.0;
            let (mut zr, mut zi) = (0.0, 0.0);
            let mut n = 0;
            while n < 50 && zr * zr + zi * zi <= 4.0 {
                (zr, zi) = (zr * zr - zi * zi + cr, 2.0 * zr * zi + ci);
                n += 1;
            }
            if n == 50 {
                count += 1;
            }
        }
    }
    count
}

fn main() {
    println!("{}", inside(std::hint::black_box(2000)));
}
