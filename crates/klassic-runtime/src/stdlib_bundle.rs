//! Embedded sources for the stdlib module namespace.
//!
//! `klassic-native` puts the modules a program imports into the program
//! before it is checked.

/// One embedded stdlib module.
pub struct EmbeddedModule {
    /// Logical module path, e.g. `std.list`. The source's
    /// `module ...` header MUST match this string.
    pub path: &'static str,
    /// File name used in diagnostics. Conventionally `<stdlib path>`
    /// so user-facing line numbers stay 1-based relative to the
    /// module source.
    pub diagnostic_name: &'static str,
    /// Raw Klassic source for the module.
    pub source: &'static str,
}

const STD_LIST_SOURCE: &str = include_str!("../../../stdlib/std/list.kl");
const STD_STRING_SOURCE: &str = include_str!("../../../stdlib/std/string.kl");
const STD_MATH_SOURCE: &str = include_str!("../../../stdlib/std/math.kl");
const STD_PATH_SOURCE: &str = include_str!("../../../stdlib/std/path.kl");
const STD_OPTION_SOURCE: &str = include_str!("../../../stdlib/std/option.kl");
const STD_RESULT_SOURCE: &str = include_str!("../../../stdlib/std/result.kl");
const STD_JSON_SOURCE: &str = include_str!("../../../stdlib/std/json.kl");
const STD_TOML_SOURCE: &str = include_str!("../../../stdlib/std/toml.kl");
const STD_YAML_SOURCE: &str = include_str!("../../../stdlib/std/yaml.kl");
const STD_XML_SOURCE: &str = include_str!("../../../stdlib/std/xml.kl");
const STD_WEBSOCKET_SOURCE: &str = include_str!("../../../stdlib/std/websocket.kl");
const STD_PROPERTY_SOURCE: &str = include_str!("../../../stdlib/std/property.kl");
const STD_BENCHMARK_SOURCE: &str = include_str!("../../../stdlib/std/benchmark.kl");
const STD_ZONE_DATA_SOURCE: &str = include_str!("../../../stdlib/std/zone_data.kl");
const STD_STATISTICS_SOURCE: &str = include_str!("../../../stdlib/std/statistics.kl");
const STD_DIFF_SOURCE: &str = include_str!("../../../stdlib/std/diff.kl");
const STD_TEMPLATE_SOURCE: &str = include_str!("../../../stdlib/std/template.kl");
const STD_UNICODE_SOURCE: &str = include_str!("../../../stdlib/std/unicode.kl");
const STD_UNICODE_DATA_SOURCE: &str = include_str!("../../../stdlib/std/unicode_data.kl");
const STD_MYSQL_SOURCE: &str = include_str!("../../../stdlib/std/mysql.kl");
const STD_METRICS_SOURCE: &str = include_str!("../../../stdlib/std/metrics.kl");
const STD_TRACE_SOURCE: &str = include_str!("../../../stdlib/std/trace.kl");
const STD_ZSTD_SOURCE: &str = include_str!("../../../stdlib/std/zstd.kl");
const STD_REDIS_SOURCE: &str = include_str!("../../../stdlib/std/redis.kl");
const STD_MAIL_SOURCE: &str = include_str!("../../../stdlib/std/mail.kl");
const STD_WORKERS_SOURCE: &str = include_str!("../../../stdlib/std/workers.kl");
const STD_UUID_SOURCE: &str = include_str!("../../../stdlib/std/uuid.kl");
const STD_PASSWORD_SOURCE: &str = include_str!("../../../stdlib/std/password.kl");
const STD_JWT_SOURCE: &str = include_str!("../../../stdlib/std/jwt.kl");
const STD_ARCHIVE_SOURCE: &str = include_str!("../../../stdlib/std/archive.kl");
const STD_BIGINT_SOURCE: &str = include_str!("../../../stdlib/std/bigint.kl");
const STD_DATE_SOURCE: &str = include_str!("../../../stdlib/std/date.kl");
const STD_TIME_SOURCE: &str = include_str!("../../../stdlib/std/time.kl");
const STD_TEST_SOURCE: &str = include_str!("../../../stdlib/std/test.kl");
const STD_CLI_SOURCE: &str = include_str!("../../../stdlib/std/cli.kl");
const STD_ENV_SOURCE: &str = include_str!("../../../stdlib/std/env.kl");
const STD_SORTED_SOURCE: &str = include_str!("../../../stdlib/std/sorted.kl");
const STD_QUEUE_SOURCE: &str = include_str!("../../../stdlib/std/queue.kl");
const STD_CACHE_SOURCE: &str = include_str!("../../../stdlib/std/cache.kl");
const STD_GRPC_SOURCE: &str = include_str!("../../../stdlib/std/grpc.kl");
const STD_MSGPACK_SOURCE: &str = include_str!("../../../stdlib/std/msgpack.kl");
const STD_PROTOBUF_SOURCE: &str = include_str!("../../../stdlib/std/protobuf.kl");
const STD_URL_SOURCE: &str = include_str!("../../../stdlib/std/url.kl");
const STD_WEB_SOURCE: &str = include_str!("../../../stdlib/std/web.kl");
const STD_SQLITE_SOURCE: &str = include_str!("../../../stdlib/std/sqlite.kl");
const STD_SIGNAL_SOURCE: &str = include_str!("../../../stdlib/std/signal.kl");
const STD_PROCESS_SOURCE: &str = include_str!("../../../stdlib/std/process.kl");
/// `std.gui` is written over the widgets of one system: the shared half and
/// the half for that system, in one module.
macro_rules! gui_source {
    ($backend:literal) => {
        concat!(
            "module std.gui\n",
            include_str!("../../../stdlib/std/gui/core.kl"),
            include_str!("../../../stdlib/std/gui/layout.kl"),
            include_str!("../../../stdlib/std/gui/looks.kl"),
            include_str!("../../../stdlib/std/gui/windows.kl"),
            include_str!("../../../stdlib/std/gui/fields.kl"),
            include_str!("../../../stdlib/std/gui/rich.kl"),
            include_str!("../../../stdlib/std/gui/paragraphs.kl"),
            include_str!("../../../stdlib/std/gui/widgets.kl"),
            include_str!("../../../stdlib/std/gui/data.kl"),
            include_str!("../../../stdlib/std/gui/rows.kl"),
            include_str!("../../../stdlib/std/gui/columns.kl"),
            include_str!("../../../stdlib/std/gui/views.kl"),
            include_str!("../../../stdlib/std/gui/moving.kl"),
            include_str!("../../../stdlib/std/gui/drawing.kl"),
            include_str!("../../../stdlib/std/gui/composition.kl"),
            include_str!("../../../stdlib/std/gui/native_canvas.kl"),
            include_str!("../../../stdlib/std/gui/charts.kl"),
            include_str!("../../../stdlib/std/gui/figures.kl"),
            include_str!("../../../stdlib/std/gui/dialogs.kl"),
            include_str!("../../../stdlib/std/gui/calendar.kl"),
            include_str!("../../../stdlib/std/gui/schedule.kl"),
            include_str!("../../../stdlib/std/gui/board.kl"),
            include_str!("../../../stdlib/std/gui/documents.kl"),
            include_str!("../../../stdlib/std/gui/colors.kl"),
            include_str!("../../../stdlib/std/gui/tray.kl"),
            include_str!("../../../stdlib/std/gui/parts.kl"),
            include_str!("../../../stdlib/std/gui/printing.kl"),
            include_str!(concat!("../../../stdlib/std/gui/", $backend))
        )
    };
}
pub const STD_GUI_GTK_SOURCE: &str = gui_source!("gtk.kl");
pub const STD_GUI_WIN32_SOURCE: &str = gui_source!("win32.kl");
pub const STD_GUI_APPKIT_SOURCE: &str = gui_source!("appkit.kl");
/// The one for the machine the compiler runs on, for tools that do not build
/// for a particular target.
const STD_GUI_SOURCE: &str = if cfg!(target_os = "windows") {
    STD_GUI_WIN32_SOURCE
} else if cfg!(target_os = "macos") {
    STD_GUI_APPKIT_SOURCE
} else {
    STD_GUI_GTK_SOURCE
};

/// `std.net` is one module as well: how the structures and constants of one
/// system look, and what all of them share.
macro_rules! net_source {
    ($($part:literal),*) => {
        concat!(
            "module std.net\n",
            include_str!("../../../stdlib/std/net/base.kl"),
            $(include_str!(concat!("../../../stdlib/std/net/", $part)),)*
            include_str!("../../../stdlib/std/net/common.kl")
        )
    };
}
pub const STD_NET_LINUX_SOURCE: &str = net_source!("linux.kl");
pub const STD_NET_WINDOWS_SOURCE: &str = net_source!("windows.kl", "lookup.kl");
pub const STD_NET_MACOS_SOURCE: &str = net_source!("macos.kl", "lookup.kl");
const STD_NET_SOURCE: &str = if cfg!(target_os = "windows") {
    STD_NET_WINDOWS_SOURCE
} else if cfg!(target_os = "macos") {
    STD_NET_MACOS_SOURCE
} else {
    STD_NET_LINUX_SOURCE
};
/// `std.file`, with what one system has its own way for.
macro_rules! file_source {
    ($($part:literal),*) => {
        concat!(
            "module std.file\n",
            include_str!("../../../stdlib/std/file/common.kl"),
            $(include_str!(concat!("../../../stdlib/std/file/", $part)),)*
        )
    };
}
pub const STD_FILE_LINUX_SOURCE: &str = file_source!("unix.kl", "linux.kl");
pub const STD_FILE_MACOS_SOURCE: &str = file_source!("unix.kl", "macos.kl");
pub const STD_FILE_WINDOWS_SOURCE: &str = file_source!("windows.kl");
const STD_FILE_SOURCE: &str = if cfg!(target_os = "windows") {
    STD_FILE_WINDOWS_SOURCE
} else if cfg!(target_os = "macos") {
    STD_FILE_MACOS_SOURCE
} else {
    STD_FILE_LINUX_SOURCE
};
/// Text shaping needs the native font system but no GUI or event loop.
macro_rules! font_source {
    ($part:literal) => {
        concat!(
            "module std.font\n",
            include_str!("../../../stdlib/std/font/common.kl"),
            include_str!(concat!("../../../stdlib/std/font/", $part))
        )
    };
}
pub const STD_FONT_WIN32_SOURCE: &str = font_source!("win32.kl");
pub const STD_FONT_MACOS_SOURCE: &str = font_source!("macos.kl");
pub const STD_FONT_LINUX_SOURCE: &str = font_source!("linux.kl");
const STD_FONT_SOURCE: &str = if cfg!(target_os = "windows") {
    STD_FONT_WIN32_SOURCE
} else if cfg!(target_os = "macos") {
    STD_FONT_MACOS_SOURCE
} else {
    STD_FONT_LINUX_SOURCE
};

/// Keep the Windows shell API available for cross-compilation. On other
/// targets it returns Err without importing any Windows libraries.
macro_rules! windows_source {
    ($part:literal) => {
        concat!(
            "module std.windows\n",
            include_str!("../../../stdlib/std/windows/common.kl"),
            include_str!(concat!("../../../stdlib/std/windows/", $part))
        )
    };
}
pub const STD_WINDOWS_WIN32_SOURCE: &str = windows_source!("win32.kl");
pub const STD_WINDOWS_UNIX_SOURCE: &str = windows_source!("unix.kl");
const STD_WINDOWS_SOURCE: &str = if cfg!(target_os = "windows") {
    STD_WINDOWS_WIN32_SOURCE
} else {
    STD_WINDOWS_UNIX_SOURCE
};

/// `std.tls` ends in how one system says whom it trusts.
macro_rules! tls_source {
    ($system:literal) => {
        concat!(
            "module std.tls\n",
            include_str!("../../../stdlib/std/tls/common.kl"),
            include_str!("../../../stdlib/std/tls/server.kl"),
            include_str!(concat!("../../../stdlib/std/tls/", $system))
        )
    };
}
pub const STD_TLS_UNIX_SOURCE: &str = tls_source!("unix.kl");
pub const STD_TLS_WINDOWS_SOURCE: &str = tls_source!("windows.kl");
const STD_TLS_SOURCE: &str = if cfg!(target_os = "windows") {
    STD_TLS_WINDOWS_SOURCE
} else {
    STD_TLS_UNIX_SOURCE
};
/// `std.terminal`, whose systems differ in how they are asked about one.
macro_rules! terminal_source {
    ($($part:literal),*) => {
        concat!(
            "module std.terminal\n",
            include_str!("../../../stdlib/std/terminal/base.kl"),
            $(include_str!(concat!("../../../stdlib/std/terminal/", $part)),)*
            include_str!("../../../stdlib/std/terminal/common.kl")
        )
    };
}
pub const STD_TERMINAL_LINUX_SOURCE: &str = terminal_source!("linux.kl", "unix.kl");
pub const STD_TERMINAL_MACOS_SOURCE: &str = terminal_source!("macos.kl", "unix.kl");
pub const STD_TERMINAL_WINDOWS_SOURCE: &str = terminal_source!("windows.kl");
const STD_TERMINAL_SOURCE: &str = if cfg!(target_os = "windows") {
    STD_TERMINAL_WINDOWS_SOURCE
} else if cfg!(target_os = "macos") {
    STD_TERMINAL_MACOS_SOURCE
} else {
    STD_TERMINAL_LINUX_SOURCE
};
/// `std.dns`, whose systems keep the addresses of name servers in different places.
macro_rules! dns_source {
    ($part:literal) => {
        concat!(
            "module std.dns\n",
            include_str!("../../../stdlib/std/dns/base.kl"),
            include_str!(concat!("../../../stdlib/std/dns/", $part)),
            include_str!("../../../stdlib/std/dns/common.kl")
        )
    };
}
pub const STD_DNS_UNIX_SOURCE: &str = dns_source!("unix.kl");
pub const STD_DNS_WINDOWS_SOURCE: &str = dns_source!("windows.kl");
const STD_DNS_SOURCE: &str = if cfg!(target_os = "windows") {
    STD_DNS_WINDOWS_SOURCE
} else {
    STD_DNS_UNIX_SOURCE
};
const STD_HTTP2_SOURCE: &str = include_str!("../../../stdlib/std/http2.kl");
const STD_IMAGE_SOURCE: &str = concat!(
    include_str!("../../../stdlib/std/image.kl"),
    "\n",
    include_str!("../../../stdlib/std/image/gif_tiff.kl"),
    "\n",
    include_str!("../../../stdlib/std/image/webp.kl"),
    "\n",
    include_str!("../../../stdlib/std/image/vp8.kl"),
);
/// `std.parallel`, whose systems count their processors in different ways.
macro_rules! parallel_source {
    ($part:literal) => {
        concat!(
            include_str!("../../../stdlib/std/parallel/base.kl"),
            include_str!(concat!("../../../stdlib/std/parallel/", $part)),
            include_str!("../../../stdlib/std/parallel/common.kl")
        )
    };
}
pub const STD_PARALLEL_LINUX_SOURCE: &str = parallel_source!("linux.kl");
pub const STD_PARALLEL_MACOS_SOURCE: &str = parallel_source!("macos.kl");
pub const STD_PARALLEL_WINDOWS_SOURCE: &str = parallel_source!("windows.kl");
const STD_PARALLEL_SOURCE: &str = if cfg!(target_os = "windows") {
    STD_PARALLEL_WINDOWS_SOURCE
} else if cfg!(target_os = "macos") {
    STD_PARALLEL_MACOS_SOURCE
} else {
    STD_PARALLEL_LINUX_SOURCE
};
const STD_CRYPTO_SOURCE: &str = include_str!("../../../stdlib/std/crypto.kl");
const STD_X509_SOURCE: &str = include_str!("../../../stdlib/std/x509.kl");
const STD_HTTP_SOURCE: &str = include_str!("../../../stdlib/std/http.kl");

const STD_DIR_SOURCE: &str = include_str!("../../../stdlib/std/dir.kl");
const STD_MAP_SOURCE: &str = include_str!("../../../stdlib/std/map.kl");
const STD_ARRAY_SOURCE: &str = include_str!("../../../stdlib/std/array.kl");
const STD_SORTING_SOURCE: &str = include_str!("../../../stdlib/std/sorting.kl");
const STD_BYTES_SOURCE: &str = include_str!("../../../stdlib/std/bytes.kl");
const STD_CP932_DATA_SOURCE: &str = include_str!("../../../stdlib/std/cp932_data.kl");
const STD_ENCODING_SOURCE: &str = include_str!("../../../stdlib/std/encoding.kl");
const STD_HASH_SOURCE: &str = include_str!("../../../stdlib/std/hash.kl");
const STD_REGEX_SOURCE: &str = include_str!("../../../stdlib/std/regex.kl");
const STD_CONCURRENT_SOURCE: &str = include_str!("../../../stdlib/std/concurrent.kl");
const STD_FORMAT_SOURCE: &str = include_str!("../../../stdlib/std/format.kl");
const STD_ZONE_SOURCE: &str = include_str!("../../../stdlib/std/zone.kl");
const STD_SET_SOURCE: &str = include_str!("../../../stdlib/std/set.kl");
const STD_CSV_SOURCE: &str = include_str!("../../../stdlib/std/csv.kl");
const STD_DECIMAL_SOURCE: &str = include_str!("../../../stdlib/std/decimal.kl");
const STD_LOG_SOURCE: &str = include_str!("../../../stdlib/std/log.kl");
const STD_COMPRESS_SOURCE: &str = include_str!("../../../stdlib/std/compress.kl");
const STD_POSTGRES_SOURCE: &str = include_str!("../../../stdlib/std/postgres.kl");
const STD_RANDOM_SOURCE: &str = include_str!("../../../stdlib/std/random.kl");

/// Every embedded module the compiler ships with. The driver loads
/// these in order before user code so the user's source sees their
/// exports already registered.
pub const STDLIB_MODULES: &[EmbeddedModule] = &[
    EmbeddedModule {
        path: "std.list",
        diagnostic_name: "<stdlib std.list>",
        source: STD_LIST_SOURCE,
    },
    EmbeddedModule {
        path: "std.string",
        diagnostic_name: "<stdlib std.string>",
        source: STD_STRING_SOURCE,
    },
    EmbeddedModule {
        path: "std.math",
        diagnostic_name: "<stdlib std.math>",
        source: STD_MATH_SOURCE,
    },
    EmbeddedModule {
        path: "std.path",
        diagnostic_name: "<stdlib std.path>",
        source: STD_PATH_SOURCE,
    },
    EmbeddedModule {
        path: "std.option",
        diagnostic_name: "<stdlib std.option>",
        source: STD_OPTION_SOURCE,
    },
    EmbeddedModule {
        path: "std.result",
        diagnostic_name: "<stdlib std.result>",
        source: STD_RESULT_SOURCE,
    },
    EmbeddedModule {
        path: "std.json",
        diagnostic_name: "<stdlib std.json>",
        source: STD_JSON_SOURCE,
    },
    EmbeddedModule {
        path: "std.toml",
        diagnostic_name: "<stdlib std.toml>",
        source: STD_TOML_SOURCE,
    },
    EmbeddedModule {
        path: "std.yaml",
        diagnostic_name: "<stdlib std.yaml>",
        source: STD_YAML_SOURCE,
    },
    EmbeddedModule {
        path: "std.xml",
        diagnostic_name: "<stdlib std.xml>",
        source: STD_XML_SOURCE,
    },
    EmbeddedModule {
        path: "std.property",
        diagnostic_name: "<stdlib std.property>",
        source: STD_PROPERTY_SOURCE,
    },
    EmbeddedModule {
        path: "std.benchmark",
        diagnostic_name: "<stdlib std.benchmark>",
        source: STD_BENCHMARK_SOURCE,
    },
    EmbeddedModule {
        path: "std.zone_data",
        diagnostic_name: "<stdlib std.zone_data>",
        source: STD_ZONE_DATA_SOURCE,
    },
    EmbeddedModule {
        path: "std.statistics",
        diagnostic_name: "<stdlib std.statistics>",
        source: STD_STATISTICS_SOURCE,
    },
    EmbeddedModule {
        path: "std.diff",
        diagnostic_name: "<stdlib std.diff>",
        source: STD_DIFF_SOURCE,
    },
    EmbeddedModule {
        path: "std.template",
        diagnostic_name: "<stdlib std.template>",
        source: STD_TEMPLATE_SOURCE,
    },
    EmbeddedModule {
        path: "std.unicode",
        diagnostic_name: "<stdlib std.unicode>",
        source: STD_UNICODE_SOURCE,
    },
    EmbeddedModule {
        path: "std.unicode_data",
        diagnostic_name: "<stdlib std.unicode_data>",
        source: STD_UNICODE_DATA_SOURCE,
    },
    EmbeddedModule {
        path: "std.terminal",
        diagnostic_name: "<stdlib std.terminal>",
        source: STD_TERMINAL_SOURCE,
    },
    EmbeddedModule {
        path: "std.dns",
        diagnostic_name: "<stdlib std.dns>",
        source: STD_DNS_SOURCE,
    },
    EmbeddedModule {
        path: "std.parallel",
        diagnostic_name: "<stdlib std.parallel>",
        source: STD_PARALLEL_SOURCE,
    },
    EmbeddedModule {
        path: "std.http2",
        diagnostic_name: "<stdlib std.http2>",
        source: STD_HTTP2_SOURCE,
    },
    EmbeddedModule {
        path: "std.image",
        diagnostic_name: "<stdlib std.image>",
        source: STD_IMAGE_SOURCE,
    },
    EmbeddedModule {
        path: "std.mysql",
        diagnostic_name: "<stdlib std.mysql>",
        source: STD_MYSQL_SOURCE,
    },
    EmbeddedModule {
        path: "std.redis",
        diagnostic_name: "<stdlib std.redis>",
        source: STD_REDIS_SOURCE,
    },
    EmbeddedModule {
        path: "std.metrics",
        diagnostic_name: "<stdlib std.metrics>",
        source: STD_METRICS_SOURCE,
    },
    EmbeddedModule {
        path: "std.trace",
        diagnostic_name: "<stdlib std.trace>",
        source: STD_TRACE_SOURCE,
    },
    EmbeddedModule {
        path: "std.zstd",
        diagnostic_name: "<stdlib std.zstd>",
        source: STD_ZSTD_SOURCE,
    },
    EmbeddedModule {
        path: "std.mail",
        diagnostic_name: "<stdlib std.mail>",
        source: STD_MAIL_SOURCE,
    },
    EmbeddedModule {
        path: "std.workers",
        diagnostic_name: "<stdlib std.workers>",
        source: STD_WORKERS_SOURCE,
    },
    EmbeddedModule {
        path: "std.websocket",
        diagnostic_name: "<stdlib std.websocket>",
        source: STD_WEBSOCKET_SOURCE,
    },
    EmbeddedModule {
        path: "std.uuid",
        diagnostic_name: "<stdlib std.uuid>",
        source: STD_UUID_SOURCE,
    },
    EmbeddedModule {
        path: "std.password",
        diagnostic_name: "<stdlib std.password>",
        source: STD_PASSWORD_SOURCE,
    },
    EmbeddedModule {
        path: "std.jwt",
        diagnostic_name: "<stdlib std.jwt>",
        source: STD_JWT_SOURCE,
    },
    EmbeddedModule {
        path: "std.archive",
        diagnostic_name: "<stdlib std.archive>",
        source: STD_ARCHIVE_SOURCE,
    },
    EmbeddedModule {
        path: "std.bigint",
        diagnostic_name: "<stdlib std.bigint>",
        source: STD_BIGINT_SOURCE,
    },
    EmbeddedModule {
        path: "std.date",
        diagnostic_name: "<stdlib std.date>",
        source: STD_DATE_SOURCE,
    },
    EmbeddedModule {
        path: "std.time",
        diagnostic_name: "<stdlib std.time>",
        source: STD_TIME_SOURCE,
    },
    EmbeddedModule {
        path: "std.test",
        diagnostic_name: "<stdlib std.test>",
        source: STD_TEST_SOURCE,
    },
    EmbeddedModule {
        path: "std.cli",
        diagnostic_name: "<stdlib std.cli>",
        source: STD_CLI_SOURCE,
    },
    EmbeddedModule {
        path: "std.env",
        diagnostic_name: "<stdlib std.env>",
        source: STD_ENV_SOURCE,
    },
    EmbeddedModule {
        path: "std.file",
        diagnostic_name: "<stdlib std.file>",
        source: STD_FILE_SOURCE,
    },
    EmbeddedModule {
        path: "std.font",
        diagnostic_name: "<stdlib std.font>",
        source: STD_FONT_SOURCE,
    },
    EmbeddedModule {
        path: "std.windows",
        diagnostic_name: "<stdlib std.windows>",
        source: STD_WINDOWS_SOURCE,
    },
    EmbeddedModule {
        path: "std.sorted",
        diagnostic_name: "<stdlib std.sorted>",
        source: STD_SORTED_SOURCE,
    },
    EmbeddedModule {
        path: "std.queue",
        diagnostic_name: "<stdlib std.queue>",
        source: STD_QUEUE_SOURCE,
    },
    EmbeddedModule {
        path: "std.cache",
        diagnostic_name: "<stdlib std.cache>",
        source: STD_CACHE_SOURCE,
    },
    EmbeddedModule {
        path: "std.msgpack",
        diagnostic_name: "<stdlib std.msgpack>",
        source: STD_MSGPACK_SOURCE,
    },
    EmbeddedModule {
        path: "std.protobuf",
        diagnostic_name: "<stdlib std.protobuf>",
        source: STD_PROTOBUF_SOURCE,
    },
    EmbeddedModule {
        path: "std.grpc",
        diagnostic_name: "<stdlib std.grpc>",
        source: STD_GRPC_SOURCE,
    },
    EmbeddedModule {
        path: "std.url",
        diagnostic_name: "<stdlib std.url>",
        source: STD_URL_SOURCE,
    },
    EmbeddedModule {
        path: "std.web",
        diagnostic_name: "<stdlib std.web>",
        source: STD_WEB_SOURCE,
    },
    EmbeddedModule {
        path: "std.sqlite",
        diagnostic_name: "<stdlib std.sqlite>",
        source: STD_SQLITE_SOURCE,
    },
    EmbeddedModule {
        path: "std.signal",
        diagnostic_name: "<stdlib std.signal>",
        source: STD_SIGNAL_SOURCE,
    },
    EmbeddedModule {
        path: "std.process",
        diagnostic_name: "<stdlib std.process>",
        source: STD_PROCESS_SOURCE,
    },
    EmbeddedModule {
        path: "std.net",
        diagnostic_name: "<stdlib std.net>",
        source: STD_NET_SOURCE,
    },
    EmbeddedModule {
        path: "std.crypto",
        diagnostic_name: "<stdlib std.crypto>",
        source: STD_CRYPTO_SOURCE,
    },
    EmbeddedModule {
        path: "std.x509",
        diagnostic_name: "<stdlib std.x509>",
        source: STD_X509_SOURCE,
    },
    EmbeddedModule {
        path: "std.tls",
        diagnostic_name: "<stdlib std.tls>",
        source: STD_TLS_SOURCE,
    },
    EmbeddedModule {
        path: "std.browser",
        diagnostic_name: "<stdlib std.browser>",
        source: include_str!("../../../stdlib/std/browser.kl"),
    },
    EmbeddedModule {
        path: "std.http",
        diagnostic_name: "<stdlib std.http>",
        source: STD_HTTP_SOURCE,
    },
    EmbeddedModule {
        path: "std.gui",
        diagnostic_name: "<stdlib std.gui>",
        source: STD_GUI_SOURCE,
    },
    EmbeddedModule {
        path: "std.dir",
        diagnostic_name: "<stdlib std.dir>",
        source: STD_DIR_SOURCE,
    },
    EmbeddedModule {
        path: "std.map",
        diagnostic_name: "<stdlib std.map>",
        source: STD_MAP_SOURCE,
    },
    EmbeddedModule {
        path: "std.array",
        diagnostic_name: "<stdlib std.array>",
        source: STD_ARRAY_SOURCE,
    },
    EmbeddedModule {
        path: "std.sorting",
        diagnostic_name: "<stdlib std.sorting>",
        source: STD_SORTING_SOURCE,
    },
    EmbeddedModule {
        path: "std.bytes",
        diagnostic_name: "<stdlib std.bytes>",
        source: STD_BYTES_SOURCE,
    },
    EmbeddedModule {
        path: "std.cp932_data",
        diagnostic_name: "<stdlib std.cp932_data>",
        source: STD_CP932_DATA_SOURCE,
    },
    EmbeddedModule {
        path: "std.encoding",
        diagnostic_name: "<stdlib std.encoding>",
        source: STD_ENCODING_SOURCE,
    },
    EmbeddedModule {
        path: "std.hash",
        diagnostic_name: "<stdlib std.hash>",
        source: STD_HASH_SOURCE,
    },
    EmbeddedModule {
        path: "std.set",
        diagnostic_name: "<stdlib std.set>",
        source: STD_SET_SOURCE,
    },
    EmbeddedModule {
        path: "std.csv",
        diagnostic_name: "<stdlib std.csv>",
        source: STD_CSV_SOURCE,
    },
    EmbeddedModule {
        path: "std.random",
        diagnostic_name: "<stdlib std.random>",
        source: STD_RANDOM_SOURCE,
    },
    EmbeddedModule {
        path: "std.regex",
        diagnostic_name: "<stdlib std.regex>",
        source: STD_REGEX_SOURCE,
    },
    EmbeddedModule {
        path: "std.format",
        diagnostic_name: "<stdlib std.format>",
        source: STD_FORMAT_SOURCE,
    },
    EmbeddedModule {
        path: "std.zone",
        diagnostic_name: "<stdlib std.zone>",
        source: STD_ZONE_SOURCE,
    },
    EmbeddedModule {
        path: "std.concurrent",
        diagnostic_name: "<stdlib std.concurrent>",
        source: STD_CONCURRENT_SOURCE,
    },
    EmbeddedModule {
        path: "std.decimal",
        diagnostic_name: "<stdlib std.decimal>",
        source: STD_DECIMAL_SOURCE,
    },
    EmbeddedModule {
        path: "std.log",
        diagnostic_name: "<stdlib std.log>",
        source: STD_LOG_SOURCE,
    },
    EmbeddedModule {
        path: "std.compress",
        diagnostic_name: "<stdlib std.compress>",
        source: STD_COMPRESS_SOURCE,
    },
    EmbeddedModule {
        path: "std.postgres",
        diagnostic_name: "<stdlib std.postgres>",
        source: STD_POSTGRES_SOURCE,
    },
];

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_module_has_matching_header() {
        for module in STDLIB_MODULES {
            let expected_header = format!("module {}", module.path);
            assert!(
                module.source.trim_start().starts_with(&expected_header),
                "embedded module `{}` source must start with `module {}`",
                module.path,
                module.path,
            );
        }
    }

    #[test]
    fn module_paths_are_unique() {
        let mut seen = std::collections::HashSet::new();
        for module in STDLIB_MODULES {
            assert!(
                seen.insert(module.path),
                "duplicate stdlib module path `{}`",
                module.path,
            );
        }
    }
}
