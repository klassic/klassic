fn free(rows: &[i32], column: i32, row: i32) -> bool {
    for i in 0..column {
        let other = rows[i as usize];
        if other == row || other - row == column - i || row - other == column - i {
            return false;
        }
    }
    true
}

fn place(rows: &mut [i32], column: i32, n: i32) -> i32 {
    if column == n {
        return 1;
    }
    let mut found = 0;
    for row in 0..n {
        if free(rows, column, row) {
            rows[column as usize] = row;
            found += place(rows, column + 1, n);
        }
    }
    found
}

fn main() {
    println!("{}", place(&mut vec![0; 11], 0, std::hint::black_box(11)));
}
