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

thread_local! { static OMIT_LOCATIONS: Cell<bool> = const {Cell::new(false)}; }

/// Derive a key for code with all locations supplied separately by its
/// linker. Never use this for stored trees or debug records.
pub fn without_span_locations<T>(run: impl FnOnce() -> T) -> T {
    struct Reset(bool);
    impl Drop for Reset {
        fn drop(&mut self) {
            OMIT_LOCATIONS.set(self.0);
        }
    }
    let _guard = Reset(OMIT_LOCATIONS.replace(true));
    run()
}

thread_local! {
    static RECORD: Cell<bool> = const { Cell::new(false) };
    static SECTIONS: std::cell::RefCell<Vec<Span>> = const {std::cell::RefCell::new(Vec::new())};
}

/// A fragment can have debug locations in several inlined functions.
/// Address their ranges by the stable import order, independently of
/// intervening declarations or the absolute source coordinates.
pub fn with_span_sections<T>(sections: &[Span], run: impl FnOnce() -> T) -> T {
    struct Reset(Vec<Span>);
    impl Drop for Reset {
        fn drop(&mut self) {
            SECTIONS.set(std::mem::take(&mut self.0));
        }
    }
    let _guard = Reset(SECTIONS.replace(sections.to_vec()));
    with_span_base(usize::MAX, run)
}

/// Capture the ranges actually used by a generated object. Locations
/// outside the initial ABI survey get new section numbers in encounter
/// order. The caller must persist a symbolic origin for every such range.
pub fn record_span_sections<T>(sections: &[Span], run: impl FnOnce() -> T) -> (T, Vec<Span>) {
    with_span_sections(sections, || {
        struct Reset(bool);
        impl Drop for Reset {
            fn drop(&mut self) {
                RECORD.set(self.0);
            }
        }
        let _guard = Reset(RECORD.replace(true));
        let result = run();
        (
            result,
            SECTIONS.with_borrow_mut(|ranges| ranges.split_off(sections.len())),
        )
    })
}

impl Serialize for Span {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        if OMIT_LOCATIONS.get() {
            return (0usize, 0usize).serialize(serializer);
        }
        if BASE.get() == usize::MAX {
            let (index, start) = SECTIONS
                .with_borrow_mut(|ranges| {
                    if let Some((index, range)) = ranges
                        .iter()
                        .enumerate()
                        .find(|(_, r)| r.start <= self.start && self.end <= r.end)
                    {
                        Some((index, range.start))
                    } else if RECORD.get() && self.start <= self.end {
                        ranges.push(*self);
                        Some((ranges.len() - 1, self.start))
                    } else {
                        None
                    }
                })
                .ok_or_else(|| serde::ser::Error::custom("unknown inline location"))?;
            return (index, self.start - start, self.end - start).serialize(serializer);
        }
        let offset = |x: usize| {
            x.checked_sub(BASE.get())
                .ok_or_else(|| serde::ser::Error::custom("span outside module"))
        };
        (offset(self.start)?, offset(self.end)?).serialize(serializer)
    }
}
impl<'de> Deserialize<'de> for Span {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        if BASE.get() == usize::MAX {
            let (index, start, end) = <(usize, usize, usize)>::deserialize(d)?;
            return SECTIONS.with_borrow(|ranges| {
                let range = ranges
                    .get(index)
                    .filter(|range| start <= end && end <= range.end.saturating_sub(range.start))
                    .ok_or_else(|| serde::de::Error::custom("invalid inline location"))?;
                Ok(Span::new(range.start + start, range.start + end))
            });
        }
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
