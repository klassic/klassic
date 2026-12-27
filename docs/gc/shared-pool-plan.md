# Plan: a shared page pool for Young and Old (G10, G12)

Status: step 1 started. The direct collector initializes a heap-wide
page-generation table from its fixed geometry. Weak-reference admission,
SATB routing, marking, relocation scans, and barrier verification use
the table to classify objects. Bitmap lookup and half reuse select the
same epoch domain from page metadata. Relocation membership, pins,
remembered-set movement epochs, Old inbound rows and holder epochs, and
Old mark summaries and free-extent metadata are indexed by heap page
across both generations. At Old allocation
pressure, an Old trace can prepare reusable extents and a sparse set
can be evacuated before a Full flip.
Adjacent retired pages form larger free extents outside the pause,
including pages retired in different sparse relocation phases.
The Young promotion bound can reserve those runs when the Old bump
frontier is short on space, including with physical payload discard.
If closed Young pages alone exceed the remaining promotion capacity,
the collector can finish an Old trace to reclaim space or evacuate a
prepared Old set before flipping Young.
Remembered-set stamp wrap uses the ordinary set rotation in both phases.
Sparse relocation can also move a page whose inbound row is saturated
by walking existing Old holders in bounded scan quanta.
An exhausted Young allocation can retry by tenuring its survivors
without moving Old when the promotion reservation fits.
Retirement clears mark words on evacuated Young and sparse Old pages.
Epoch wrap finds affected pages from their recorded mark domain.
Old relocation snapshots index live starts by heap offset, independently
of the candidate table. A phase can select up to 32 sparse pages.
Young forwarding, weak processing, and remembered-slot repair identify
source pages by their allocation epoch. The inline root filter builds
its Young coverage from bound pages and selects it by epoch at the flip.
Young allocation and scan cursors resolve through a table of physical
page descriptors. Reclamation and scan frontiers use physical page
metadata, including when slots are arranged out of address order.
Physical descriptors cover the entire heap. Young start and forwarding
storage is attached from the allocation slot when a page binds.
Binding also assigns the slot's Young mark domain. The native harness
exercises assignments across the two physical Young halves.
Allocation still uses fixed Young semispaces and Old halves.

## Why

On a 4-core host `latency-stall-burst` stalls for about 0.7 s per run at the
default 192 MiB heap and for about 0.17 s at 384 MiB
([pause-latency-2026-12-06.md](pause-latency-2026-12-06.md), last section).
The difference is the Young semispace: 32 MiB against 64 MiB. A live burst
larger than half a semispace exhausts the half the mutator allocates in before
the Cheney scan finishes.

The fixed geometry (`production/geometry.rs`) makes the semispace size a
build-time function of the hard max, under three rules:

1. A Young semispace is a power of two (the semispace index is a shift).
2. An Old half holds two Young semispaces (a Young flip can always promote
   every survivor).
3. Old is two halves, because a full collection copies every live Old object
   into the other half.

Together the rules give Young at most a sixth of the heap. At 192 MiB that
is 32 MiB, and the other 64 MiB half of Old is idle except during a full
collection. ZGC has none of these rules. Young and Old pages come from one
pool, and Young grows when allocation pressure needs it. Old is compacted
page by page (selected sparse pages), never by copying it whole.

## Target

- One page pool of `hard_max` bytes. Each heap page is free, Young,
  Old, or relocation reserve.
- Young is a set of pages, not two fixed semispaces. A Young flip evacuates
  the current Young pages into pages taken from the pool. The pages it
  evacuated return to the pool once reclaimed.
- Old is compacted only by sparse-page moves (already implemented:
  `reloc_set.rs`, `sparse_old.rs`, G04). A full collection becomes an Old
  mark followed by a larger relocation set, never a half flip.
- Young size is adaptive (G12). The Young target is the pool minus Old's
  occupancy and headroom. A flip that stalled raises the target for the next
  cycle, within the pool.
- Promotion safety is reserved rather than guaranteed by geometry. A Young
  flip reserves free pool pages for the promotion of every survivor, and
  falls back to promoting in place (retaining the from-page as Old) when the
  pool cannot. Pages that are retained in place need the per-page Old
  metadata (remembered bits, inbound rows) to be valid for any page.

## What has to change

The geometry constants are emitted as immediates in many places. Each of
these assumes a fixed address range:

- `young_end`, `half`, and the Young semispace index (`collect.rs`,
  `copy.rs`, `scan.rs`, `page_help.rs`, `alloc.rs`). Generation tests become
  a per-page generation byte in the page table instead of an address
  compare.
- `RT_OLD_BASE`/`RT_OLD_FROM`/`old_half` (full collection, `reclaim.rs`
  stages 3-6, `mark_bits::reuse_old_half`, `remset`). These are removed with
  the half flip.
- The mark arena (`collect::arena`) and the per-page forward cells, which
  are sized per Young semispace. They become per page.
- `young_scan_top`, `young_dirty`, `remset_page_moved`, and inbound rows
  already cover the heap.

## Steps (each one is a separate change with its own tests)

1. Add a per-page generation byte to the page table and switch every
   address-range generation test to it. The geometry stays the same, so the
   build at the default heap stays behaviorally identical. Validate with the
   full gc_generational, gc_differential and cli_smoke suites.
2. Replace the full collection's half flip with an Old mark and a relocation
   set that may hold every Old page. Remove rule 3 and give the freed half
   to Old capacity. Validate with the reserve and exhaustion tests (G11) and
   the relocation tests (G01).
3. Make Young a page set drawn from the pool. Remove rules 1 and 2, and keep
   the promotion reservation as a pool reservation.
4. Adaptive Young target from stall and promotion feedback (G12), reported
   in `--gc-log` (`young_target_bytes`).
5. Re-run `docs/gc/repro/pause-bench.sh` and `latency-stall-burst`. The
   expected result at 192 MiB is about the 384 MiB figure of today (under
   0.2 s of stall), with no change in pause figures.

Steps 1 and 2 are each larger than any single change made to the collector
so far. The x86-64, AArch64 and PE emitters all go through `portable_asm.rs`,
so each step is written once but has to be validated on the three targets'
CI jobs.
