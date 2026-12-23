//! Division by a constant without a division instruction.

/// How to divide a signed 64-bit integer by a divisor of at least 3 that is no
/// power of two: the high half of the product with `factor`, taken as an
/// unsigned number, shifted right by `shift`, plus one for a negative dividend.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Reciprocal {
    pub(crate) factor: u64,
    pub(crate) shift: u32,
}

impl Reciprocal {
    /// The smallest shift whose rounded-up reciprocal is exact enough: with
    /// `factor * divisor` between `2^(64 + shift)` and `2^(shift + 1)` more,
    /// the error never reaches the next integer (Granlund and Montgomery).
    pub(crate) fn of(divisor: u64) -> Self {
        assert!(divisor > 2 && !divisor.is_power_of_two() && divisor < 1 << 63);
        for shift in 0..63 {
            let power = 1u128 << (64 + shift);
            let factor = power / u128::from(divisor) + 1;
            let excess = factor * u128::from(divisor) - power;
            if excess <= 1u128 << (shift + 1)
                && let Ok(factor) = u64::try_from(factor)
            {
                return Self { factor, shift };
            }
        }
        unreachable!("every divisor below 2^63 has a reciprocal")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn divide(value: i64, by: Reciprocal) -> i64 {
        // What the generated code does: the product with the factor as a
        // signed number, put right when that made it negative.
        let factor = by.factor as i64;
        let mut high = ((i128::from(value) * i128::from(factor)) >> 64) as i64;
        if factor < 0 {
            high = high.wrapping_add(value);
        }
        (high >> by.shift) + i64::from(value < 0)
    }

    #[test]
    fn reciprocals_divide_like_the_instruction() {
        let mut state = 0x9e37_79b9_7f4a_7c15u64;
        let mut random = move || {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state
        };
        let mut divisors: Vec<u64> = (3..2000).collect();
        for bits in 3..63 {
            divisors.extend([(1 << bits) - 1, (1 << bits) + 1]);
        }
        divisors.push(i64::MAX as u64);
        divisors.extend((0..2000).map(|_| (random() >> 1) >> (random() % 60)));
        for divisor in divisors {
            if divisor < 3 || divisor.is_power_of_two() {
                continue;
            }
            let by = Reciprocal::of(divisor);
            let signed = divisor as i64;
            let near = i64::MAX / signed * signed;
            let mut values = vec![0, 1, -1, i64::MAX, i64::MIN, i64::MIN + 1];
            for value in [signed, near] {
                values.extend([value - 1, value, -value, 1 - value]);
                values.extend(value.checked_add(1));
            }
            values.extend((0..50).map(|_| (random() as i64) >> (random() % 60)));
            for value in values {
                assert_eq!(divide(value, by), value / signed, "{value} / {signed}");
            }
        }
    }
}
