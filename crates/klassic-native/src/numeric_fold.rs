//! Compile-time numeric arithmetic, shared by the native backends.
//!
//! By the time a backend runs, every integer type is a 64-bit word and both
//! floating point types are a `Double` (`klassic_types::numeric::lower`); the
//! operator says which range the result has to stay in. A fold that would
//! leave the range answers `None`, so the operation is emitted instead and
//! reports the overflow when the program runs.

use klassic_syntax::NarrowKind;

/// The whitespace accepted by the emitted integer and double parsers.
/// This includes vertical tab and excludes non-ASCII spaces.
pub(crate) fn trim_number(text: &str) -> &str {
    text.trim_matches(|c| matches!(c, ' ' | '\t'..='\r'))
}

/// `UnaryOp::Narrow` of a floating point value.
pub(crate) fn narrow_double(kind: NarrowKind, value: f64) -> Option<f64> {
    match kind {
        NarrowKind::Float32 => Some(f64::from(value as f32)),
        NarrowKind::Range { .. } => None,
    }
}

/// `String#parseInt` / `String#isInt`, and their `Long` forms, on text known
/// while compiling.
pub(crate) fn parse_int(name: &str, text: &str) -> Option<i64> {
    let text = trim_number(text);
    match name {
        "__parseInt64" | "__isInt64" => text.parse::<i64>().ok(),
        _ => text.parse::<i32>().ok().map(i64::from),
    }
}
