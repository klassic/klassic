fn sort(a: &mut [i32], from: i32, to: i32) {
    if from < to {
        let pivot = a[((from + to) / 2) as usize];
        let (mut i, mut j) = (from, to);
        while i <= j {
            while a[i as usize] < pivot {
                i += 1;
            }
            while a[j as usize] > pivot {
                j -= 1;
            }
            if i <= j {
                a.swap(i as usize, j as usize);
                i += 1;
                j -= 1;
            }
        }
        sort(a, from, j);
        sort(a, i, to);
    }
}

fn main() {
    let n = 5000000;
    let mut a = vec![0; n as usize];
    let mut seed = 42i64;
    for x in a.iter_mut() {
        seed = (seed * 1103515245 + 12345) % 2147483648;
        *x = seed as i32;
    }
    sort(&mut a, 0, n - 1);
    println!("{}", a[0]);
    println!("{}", a[(n / 2) as usize]);
}
