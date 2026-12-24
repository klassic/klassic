fn multiply(a: &[f64], b: &[f64], n: i32) -> Vec<f64> {
    let mut c = vec![0.0; (n * n) as usize];
    for i in 0..n {
        for j in 0..n {
            let mut sum = 0.0;
            for k in 0..n {
                sum += a[(i * n + k) as usize] * b[(k * n + j) as usize];
            }
            c[(i * n + j) as usize] = sum;
        }
    }
    c
}

fn main() {
    let n = 400;
    let mut a = vec![0.0; (n * n) as usize];
    let mut b = vec![0.0; (n * n) as usize];
    for i in 0..n * n {
        a[i as usize] = (i % 7) as f64;
        b[i as usize] = (i % 5) as f64;
    }
    let c = multiply(&multiply(&a, &b, n), &b, n);
    println!("{}", c[n as usize + 3] == c[n as usize + 8]);
    println!("{}", (c[(n * n - 1) as usize] / 1000.0) as i32);
}
