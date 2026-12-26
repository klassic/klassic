//! Planned home for runtime values, builtins, modules, filesystem helpers,
//! concurrency helpers, and other runtime behavior.
//!
//! Today the crate only exposes the shared error type and the host
//! interface traits used by future shared builtins. Both the evaluator
//! and the portable native runtime call path will converge on these.
//! Native direct-syscall backends keep their existing inline syscall
//! emission and do not link to this crate.

pub mod builtins;
pub mod error;
pub mod fs;
pub mod stdlib_bundle;
pub mod system;

pub use error::{RuntimeError, RuntimeErrorKind};
pub use fs::FileSystemInterface;
pub use stdlib_bundle::{
    EmbeddedModule, STD_DNS_UNIX_SOURCE, STD_DNS_WINDOWS_SOURCE, STD_FILE_LINUX_SOURCE,
    STD_FILE_MACOS_SOURCE, STD_FILE_WINDOWS_SOURCE, STD_GUI_APPKIT_SOURCE, STD_GUI_GTK_SOURCE,
    STD_GUI_WIN32_SOURCE, STD_NET_LINUX_SOURCE, STD_NET_MACOS_SOURCE, STD_NET_WINDOWS_SOURCE,
    STD_PARALLEL_LINUX_SOURCE, STD_PARALLEL_MACOS_SOURCE, STD_PARALLEL_WINDOWS_SOURCE,
    STD_TERMINAL_LINUX_SOURCE, STD_TERMINAL_MACOS_SOURCE, STD_TERMINAL_WINDOWS_SOURCE,
    STD_TLS_UNIX_SOURCE, STD_TLS_WINDOWS_SOURCE, STDLIB_MODULES,
};
pub use system::SystemInterface;
