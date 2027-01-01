//! Soft max, min heap and delayed uncommit (completion plan step 3.2).
//!
//! These bounds refine the geometry `--gc-hard-max` fixed (`geometry.rs`):
//! - `--gc-soft-max` scales the mark triggers down by soft max / hard max:
//!   the first Young trigger, the cap its adaptive tuning may reach, and
//!   the Old trigger and its per-start headroom. Concurrent marking then
//!   starts at a smaller footprint, so the heap tends to stay below the
//!   soft max while the hard max still bounds it. Young relocation and
//!   Old pressure also use the remaining share of that soft footprint.
//! - `--gc-uncommit-delay-ms` lets the reclamation worker release idle
//!   free pages that stayed idle that long (`uncommit.rs`).
//! - `--gc-min-heap` is the committed size uncommit never goes below.
//!
//! Without these flags the geometry is unchanged, so a build that does not
//! use them is the build Step 3.1 produced.
use super::HeapGeometry;

/// The heap bounds a build was given; zero (or None) means unset.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct HeapBounds {
    pub(crate) soft_max: u64,
    pub(crate) min_heap: u64,
    pub(crate) uncommit_delay_ns: Option<u64>,
}

/// When idle free pages go back to the operating system.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct UncommitPolicy {
    /// A page must have been idle at least this long.
    pub(crate) delay_ns: u64,
    /// Committed heap bytes never drop below this.
    pub(crate) min_heap: u64,
}

impl HeapGeometry {
    pub(crate) fn has_assumptions(&self) -> bool {
        self.live_limit != 0 || self.young_rate_limit != 0 || self.allocation_rate_limit != 0
    }

    /// The geometry and bounds a direct build's configuration asks for.
    pub(crate) fn for_config(config: &crate::NativeCompilerConfig) -> Result<Self, String> {
        // Windows commits the whole heap at the start if idle pages are to be
        // released (`on_demand.rs`).
        let committed_at_once = config.target == crate::NativeTarget::WindowsX86_64
            && config.gc_uncommit_delay_ns.is_some();
        let hard_max = if config.gc_hard_max == 0
            && !committed_at_once
            && !config.gc_pre_touch
            && config.gc_large_pages == crate::GcLargePages::Off
        {
            super::geometry::DEFAULT_LAZY_HARD_MAX
        } else {
            config.gc_hard_max
        };
        let mut geometry = Self::new(hard_max)?.with_bounds(HeapBounds {
            soft_max: config.gc_soft_max,
            min_heap: config.gc_min_heap,
            uncommit_delay_ns: config.gc_uncommit_delay_ns,
        })?;
        if let Some(limit) = config.gc_workers {
            if !(1..=4).contains(&limit) {
                return Err(format!("--gc-workers={limit} must be between 1 and 4"));
            }
            geometry.worker_limit = limit;
        }
        geometry.live_limit = config.gc_live_limit;
        geometry.young_rate_limit = config.gc_young_rate_limit;
        geometry.allocation_rate_limit = config.gc_allocation_rate_limit;
        if config.gc_pause_samples || config.gc_verify {
            geometry = geometry.with_diagnostics(config.gc_pause_samples, config.gc_verify)?;
        }
        Ok(geometry)
    }

    /// Apply `bounds`, or explain which combination is invalid: the soft
    /// max must not exceed the hard max, nor the min heap the soft max (or
    /// the hard max when no soft max is given).
    pub(crate) fn with_bounds(mut self, bounds: HeapBounds) -> Result<Self, String> {
        let HeapBounds {
            soft_max,
            min_heap,
            uncommit_delay_ns,
        } = bounds;
        let hard_max = self.hard_max;
        if soft_max != 0 && soft_max < hard_max || uncommit_delay_ns.is_some() {
            self = self.with_fixed_young()?;
        }
        if soft_max > hard_max {
            return Err(format!(
                "--gc-soft-max={soft_max} exceeds the hard max ({hard_max} bytes)"
            ));
        }
        let ceiling = if soft_max == 0 { hard_max } else { soft_max };
        if min_heap > ceiling {
            let bound = if soft_max == 0 {
                "the hard max"
            } else {
                "the soft max"
            };
            return Err(format!(
                "--gc-min-heap={min_heap} exceeds {bound} ({ceiling} bytes)"
            ));
        }
        if soft_max != 0 && soft_max < hard_max {
            self.soft_max = soft_max;
            let scale = |value: u64| {
                (u128::from(value) * u128::from(soft_max) / u128::from(hard_max)) as u64
            };
            self.mark_trigger_pages = scale(self.mark_trigger_pages).max(1);
            self.mark_trigger_cap = scale(self.mark_trigger_cap).max(self.mark_trigger_pages);
            self.old_trigger = scale(self.old_trigger).max(1);
            self.old_trigger_step = scale(self.old_trigger_step).max(1);
        }
        self.uncommit = uncommit_delay_ns.map(|delay_ns| UncommitPolicy { delay_ns, min_heap });
        Ok(self)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const MIB: u64 = 1 << 20;

    #[test]
    fn unset_bounds_keep_the_geometry() {
        let g = HeapGeometry::default();
        assert_eq!(g.with_bounds(HeapBounds::default()), Ok(g));
        // A soft max equal to the hard max changes nothing either.
        let bounds = HeapBounds {
            soft_max: 192 * MIB,
            ..HeapBounds::default()
        };
        assert_eq!(g.with_bounds(bounds), Ok(g));
    }

    #[test]
    fn soft_max_scales_the_triggers() {
        let g = HeapGeometry::default();
        let soft = g
            .with_bounds(HeapBounds {
                soft_max: 48 * MIB,
                ..HeapBounds::default()
            })
            .unwrap();
        assert_eq!(soft.mark_trigger_pages, g.mark_trigger_pages / 4);
        assert_eq!(soft.mark_trigger_cap, g.mark_trigger_cap / 4);
        assert_eq!(soft.old_trigger, g.old_trigger / 4);
        assert_eq!(soft.old_trigger_step, g.old_trigger_step / 4);
        assert_eq!(soft.layout, g.layout);
        assert_eq!(soft.uncommit, None);
    }

    #[test]
    fn uncommit_policy_carries_the_min_heap() {
        let g = HeapGeometry::default()
            .with_bounds(HeapBounds {
                soft_max: 0,
                min_heap: 32 * MIB,
                uncommit_delay_ns: Some(5_000_000),
            })
            .unwrap();
        assert_eq!(
            g.uncommit,
            Some(UncommitPolicy {
                delay_ns: 5_000_000,
                min_heap: 32 * MIB
            })
        );
    }

    #[test]
    fn invalid_combinations_are_rejected() {
        let g = HeapGeometry::new(64 * MIB).unwrap();
        let error = g
            .with_bounds(HeapBounds {
                soft_max: 65 * MIB,
                ..HeapBounds::default()
            })
            .unwrap_err();
        assert!(
            error.contains("--gc-soft-max") && error.contains("hard max"),
            "{error}"
        );
        let error = g
            .with_bounds(HeapBounds {
                soft_max: 32 * MIB,
                min_heap: 33 * MIB,
                uncommit_delay_ns: None,
            })
            .unwrap_err();
        assert!(
            error.contains("--gc-min-heap") && error.contains("soft max"),
            "{error}"
        );
        let error = g
            .with_bounds(HeapBounds {
                min_heap: 65 * MIB,
                ..HeapBounds::default()
            })
            .unwrap_err();
        assert!(
            error.contains("--gc-min-heap") && error.contains("hard max"),
            "{error}"
        );
    }
}
