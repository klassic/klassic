//! Persist spans relative to their module, independent of import order.
use super::Span;
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use std::cell::Cell;

thread_local! { static BASE: Cell<usize> = const {Cell::new(0)}; }

/// A parser worker can read multiple modules, each with its own origin.
pub fn with_span_base<T>(base: usize, run: impl FnOnce() -> T) -> T {
    struct Reset(usize);
    impl Drop for Reset {
        fn drop(&mut self) {
            BASE.set(self.0);
        }
    }
    let _guard = Reset(BASE.replace(base));
    run()
}

impl Serialize for Span {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let offset = |x: usize| {
            x.checked_sub(BASE.get())
                .ok_or_else(|| serde::ser::Error::custom("span outside module"))
        };
        (offset(self.start)?, offset(self.end)?).serialize(serializer)
    }
}
impl<'de> Deserialize<'de> for Span {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let (start, end) = <(usize, usize)>::deserialize(d)?;
        if start > end {
            return Err(serde::de::Error::custom("reversed span"));
        }
        let offset = |x: usize| {
            x.checked_add(BASE.get())
                .ok_or_else(|| serde::de::Error::custom("invalid source offset"))
        };
        Ok(Span::new(offset(start)?, offset(end)?))
    }
}
