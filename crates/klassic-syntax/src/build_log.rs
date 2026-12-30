//! Buffer the trace of a single compiler worker for ordered publication.
//! The normal command writes diagnostics directly to stderr.

use std::cell::RefCell;
use std::fmt::{Arguments, Write};

thread_local! {
    static OUTPUT: RefCell<Option<String>> = const { RefCell::new(None) };
}

pub fn capture<T>(work: impl FnOnce() -> T) -> (T, String) {
    struct Restore(Option<String>);
    impl Drop for Restore {
        fn drop(&mut self) {
            OUTPUT.set(self.0.take());
        }
    }
    let _previous = Restore(OUTPUT.replace(Some(String::new())));
    let result = work();
    (result, OUTPUT.take().expect("active compilation trace"))
}

pub fn line(message: Arguments<'_>) {
    OUTPUT.with_borrow_mut(|buffer| {
        if let Some(buffer) = buffer {
            writeln!(buffer, "{message}").expect("writing to a string");
        } else {
            eprintln!("{message}");
        }
    });
}

#[macro_export]
macro_rules! build_log {
    ($($arg:tt)*) => {
        $crate::build_log::line(format_args!($($arg)*))
    };
}
