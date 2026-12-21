//! Compile-time numeric arithmetic, shared by the native backends.
//!
//! By the time a backend runs, every integer type is a 64-bit word and both
//! floating point types are a `Double` (`klassic_types::numeric::lower`); the
//! operator says which range the result has to stay in. A fold that would
//! leave the range answers `None`, so the operation is emitted instead and
//! reports the overflow when the program runs.

use klassic_syntax::{ArithOp, BinaryOp, NarrowKind};

pub(crate) fn fits_int(value: i64) -> Option<i64> {
    i32::try_from(value).is_ok().then_some(value)
}

/// Integer arithmetic and bitwise operators; `None` for other operators, a
/// division by zero, or a result outside the operator's range.
pub(crate) fn int_binary(op: BinaryOp, lhs: i64, rhs: i64) -> Option<i64> {
    match op {
        BinaryOp::Add => fits_int(lhs.checked_add(rhs)?),
        BinaryOp::Subtract => fits_int(lhs.checked_sub(rhs)?),
        BinaryOp::Multiply => fits_int(lhs.checked_mul(rhs)?),
        BinaryOp::Divide => fits_int(lhs.checked_div(rhs)?),
        BinaryOp::Long(op) => match op {
            ArithOp::Add => lhs.checked_add(rhs),
            ArithOp::Subtract => lhs.checked_sub(rhs),
            ArithOp::Multiply => lhs.checked_mul(rhs),
            ArithOp::Divide => lhs.checked_div(rhs),
        },
        BinaryOp::ULong(op) => {
            let (lhs, rhs) = (lhs as u64, rhs as u64);
            match op {
                ArithOp::Add => lhs.checked_add(rhs),
                ArithOp::Subtract => lhs.checked_sub(rhs),
                ArithOp::Multiply => lhs.checked_mul(rhs),
                ArithOp::Divide => lhs.checked_div(rhs),
            }
            .map(|value| value as i64)
        }
        BinaryOp::BitAnd => Some(lhs & rhs),
        BinaryOp::BitOr => Some(lhs | rhs),
        BinaryOp::BitXor => Some(lhs ^ rhs),
        _ => None,
    }
}

/// `UnaryOp::Narrow` of an integer.
pub(crate) fn narrow_int(kind: NarrowKind, value: i64) -> Option<i64> {
    match kind {
        NarrowKind::Range { min, max } => (min..=max).contains(&value).then_some(value),
        NarrowKind::Float32 => None,
    }
}

/// `UnaryOp::Narrow` of a floating point value.
pub(crate) fn narrow_double(kind: NarrowKind, value: f64) -> Option<f64> {
    match kind {
        NarrowKind::Float32 => Some(f64::from(value as f32)),
        NarrowKind::Range { .. } => None,
    }
}

/// `int`, `floor`, `ceil`, `round` (to `Int`) and `__float64ToInt64`. The
/// language's `floor` drops the fraction, as `int` does.
pub(crate) fn double_to_int(name: &str, value: f64) -> Option<i64> {
    let (rounded, limit) = match name {
        "int" | "floor" => (value.trunc(), -f64::from(i32::MIN)),
        "ceil" => (value.ceil(), -f64::from(i32::MIN)),
        "round" => (value.round(), -f64::from(i32::MIN)),
        "__float64ToInt64" => (value.trunc(), 9_223_372_036_854_775_808.0),
        _ => return None,
    };
    (rounded >= -limit && rounded < limit).then_some(rounded as i64)
}

/// A `Float32`, held as the `Double` of the same value, as text: the
/// shortest digits that read back as the same `Float32`.
pub(crate) fn float32_text(value: f64) -> String {
    let value = value as f32;
    if value.fract() == 0.0 {
        format!("{value:.1}")
    } else {
        value.to_string()
    }
}

/// `String#parseInt` / `String#isInt`, and their `Long` forms, on text known
/// while compiling.
pub(crate) fn parse_int(name: &str, text: &str) -> Option<i64> {
    match name {
        "__parseInt64" | "__isInt64" => text.parse::<i64>().ok(),
        _ => text.parse::<i32>().ok().map(i64::from),
    }
}
