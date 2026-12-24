//! The collector's compile-time flags, resolved once from the compiler
//! configuration and read the same way by every backend and both collectors.

use crate::gc_codegen::production::HeapGeometry;
use crate::{GcLargePages, NativeCompilerConfig};

#[derive(Clone, Copy, Default)]
pub(crate) struct GcOptions {
    /// Print statistics to stderr at exit (`--gc-log`, and implied by
    /// `--gc-log-format=json` and `--gc-pause-samples`).
    pub log: bool,
    /// `--gc-log-format=json`.
    pub log_json: bool,
    /// `--gc-verify`: check references while running and at exit.
    pub verify: bool,
    /// `--gc-pause-samples`: print every pause at exit.
    pub pause_samples: bool,
    /// `--gc-stress`: collect before every allocation.
    pub stress: bool,
    /// `--gc-pre-touch`: touch the heap before managed code runs.
    pub pre_touch: bool,
    /// `--gc-epoch-stress`: start the epochs near their wrap points.
    pub epoch_stress: bool,
    /// `--gc-poison`: treat every reference as bad, so each load takes the
    /// slow path and an unbarriered one faults.
    pub poison: bool,
    /// `--gc-uncommit-delay-ms=0`: give retired pages back at once (Linux).
    pub discard_retired: bool,
    /// `--gc-large-pages` (Linux).
    pub large_pages: GcLargePages,
    /// `klassic profile`: one more thread that says when time has passed.
    pub clock: bool,
    /// The generational heap's layout (`--gc-hard-max`, `--gc-soft-max`).
    pub geometry: HeapGeometry,
}

impl GcOptions {
    pub(crate) fn from_config(config: &NativeCompilerConfig) -> Result<Self, String> {
        Ok(Self {
            log: config.gc_log || config.gc_log_json || config.gc_pause_samples,
            log_json: config.gc_log_json,
            verify: config.gc_verify,
            pause_samples: config.gc_pause_samples,
            stress: config.gc_stress,
            pre_touch: config.gc_pre_touch,
            epoch_stress: config.gc_epoch_stress,
            poison: config.gc_poison,
            discard_retired: config.gc_discard_retired,
            large_pages: config.gc_large_pages,
            clock: false,
            geometry: HeapGeometry::for_config(config)?,
        })
    }
}
