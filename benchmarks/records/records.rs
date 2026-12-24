#[derive(Clone, Copy)]
struct Point {
    x: f64,
    y: f64,
}

fn step(p: Point, angle: f64) -> Point {
    Point { x: p.x * angle - p.y * 0.5, y: p.x * 0.5 + p.y * angle }
}

fn norm(p: Point) -> f64 {
    p.x * p.x + p.y * p.y
}

fn main() {
    let mut p = Point { x: 1.0, y: 0.0 };
    let mut total = 0.0;
    for _ in 0..20000000 {
        p = step(p, 0.8660254037844386);
        total += norm(p);
    }
    println!("{}", (total / 1000.0 + 0.5) as i32);
}
