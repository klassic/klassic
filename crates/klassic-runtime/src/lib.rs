//! The sources of the standard library, embedded in the compiler.

pub mod stdlib_bundle;

pub use stdlib_bundle::{
    EmbeddedModule, STD_GUI_APPKIT_SOURCE, STD_GUI_GTK_SOURCE, STD_GUI_WIN32_SOURCE,
    STD_NET_LINUX_SOURCE, STD_NET_MACOS_SOURCE, STD_NET_WINDOWS_SOURCE, STD_TLS_UNIX_SOURCE,
    STD_TLS_WINDOWS_SOURCE, STDLIB_MODULES,
};
