//! The allocator of the compiler.
//!
//! A compiler makes and drops millions of small objects: names, types, parts of
//! the syntax tree. General allocators spend a third of its time on joining
//! and splitting them. Here each thread keeps lists of free objects by their
//! size, and one that is dropped is the next of its size to be handed out.
//! Memory for small objects is never given back to the system, only used again;
//! when a thread ends, its lists go to one that starts later. Large objects
//! are left to the system's allocator.

use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::{Cell, UnsafeCell};
use std::ptr::null_mut;
use std::sync::Mutex;

/// Sizes are rounded up to a multiple of this, which is also the alignment.
const UNIT: usize = 16;
/// The largest object kept in lists.
const LARGEST: usize = 1024;
const CLASSES: usize = LARGEST / UNIT;
/// How much is taken from the system at once.
const BLOCK: usize = 256 * 1024;

pub struct CompilerAllocator;

/// The free objects of a thread.
struct Lists {
    /// By size, the smallest first. Each object begins with the address of the
    /// next one.
    first: [*mut u8; CLASSES],
    /// What is left of the last block.
    rest: *mut u8,
    rest_bytes: usize,
}

// The objects in the lists belong to whoever holds the lists.
unsafe impl Send for Lists {}

impl Lists {
    const NONE: Self = Self {
        first: [null_mut(); CLASSES],
        rest: null_mut(),
        rest_bytes: 0,
    };

    fn take(&mut self, class: usize) -> *mut u8 {
        let first = self.first[class];
        if !first.is_null() {
            // SAFETY: an object in a list is free and holds the next address.
            self.first[class] = unsafe { first.cast::<*mut u8>().read() };
            return first;
        }
        let bytes = (class + 1) * UNIT;
        if self.rest_bytes < bytes {
            // SAFETY: the layout has a size, and `UNIT` is a power of two.
            let block = unsafe { System.alloc(Layout::from_size_align_unchecked(BLOCK, UNIT)) };
            if block.is_null() {
                return block;
            }
            // The rest of the old block, less than `LARGEST`, is one object.
            if self.rest_bytes > 0 {
                self.give(self.rest, self.rest_bytes / UNIT - 1);
            }
            self.rest = block;
            self.rest_bytes = BLOCK;
        }
        let object = self.rest;
        // SAFETY: `bytes` of the block are left behind `rest`.
        self.rest = unsafe { object.add(bytes) };
        self.rest_bytes -= bytes;
        object
    }

    fn give(&mut self, object: *mut u8, class: usize) {
        // SAFETY: nobody uses the object any more, and it has room for an
        // address, being at least `UNIT` long and aligned to it.
        unsafe { object.cast::<*mut u8>().write(self.first[class]) };
        self.first[class] = object;
    }
}

/// Lists of threads that have ended, in a chain of their own: the allocator
/// cannot use a `Vec`.
static LEFT: Mutex<Left> = Mutex::new(Left {
    lists: [const { Lists::NONE }; MOST_LEFT],
    count: 0,
});
const MOST_LEFT: usize = 64;

struct Left {
    lists: [Lists; MOST_LEFT],
    count: usize,
}

struct OfThread {
    lists: UnsafeCell<Lists>,
    started: Cell<bool>,
}

thread_local! {
    static OF_THREAD: OfThread = const {
        OfThread {
            lists: UnsafeCell::new(Lists::NONE),
            started: Cell::new(false),
        }
    };
}

impl Drop for OfThread {
    fn drop(&mut self) {
        if let Ok(mut left) = LEFT.lock()
            && left.count < MOST_LEFT
        {
            let count = left.count;
            left.lists[count] = std::mem::replace(self.lists.get_mut(), Lists::NONE);
            left.count += 1;
        }
    }
}

/// Call `work` with the lists of this thread, unless it is about to end.
fn with_lists<R>(work: impl FnOnce(&mut Lists) -> R) -> Option<R> {
    OF_THREAD
        .try_with(|own| {
            // SAFETY: the lists belong to this thread, and nothing `work` calls
            // allocates through this allocator.
            let lists = unsafe { &mut *own.lists.get() };
            if !own.started.replace(true)
                && let Ok(mut left) = LEFT.lock()
                && left.count > 0
            {
                left.count -= 1;
                let count = left.count;
                *lists = std::mem::replace(&mut left.lists[count], Lists::NONE);
            }
            work(lists)
        })
        .ok()
}

/// Which list an object of this layout belongs to.
fn class_of(layout: Layout) -> Option<usize> {
    (layout.size() <= LARGEST && layout.align() <= UNIT && layout.size() > 0)
        .then(|| layout.size().div_ceil(UNIT) - 1)
}

// SAFETY: an object comes from a list of its class, or from a block, and is in
// no list until it is freed. Whether the lists or the system have it depends on
// the layout only, which is the same in `alloc` and `dealloc`.
unsafe impl GlobalAlloc for CompilerAllocator {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        let Some(class) = class_of(layout) else {
            // SAFETY: as the caller promised.
            return unsafe { System.alloc(layout) };
        };
        with_lists(|lists| lists.take(class)).unwrap_or_else(|| {
            // An object of the full size of its class, since another thread
            // may put it into a list.
            let bytes = (class + 1) * UNIT;
            // SAFETY: the layout has a size, and `UNIT` is a power of two.
            unsafe { System.alloc(Layout::from_size_align_unchecked(bytes, UNIT)) }
        })
    }

    unsafe fn dealloc(&self, object: *mut u8, layout: Layout) {
        match class_of(layout) {
            // One freed while its thread ends is lost.
            Some(class) => drop(with_lists(|lists| lists.give(object, class))),
            // SAFETY: `alloc` got it from the system with this layout.
            None => unsafe { System.dealloc(object, layout) },
        }
    }

    unsafe fn realloc(&self, object: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        // SAFETY: the caller promised that `new_size` makes a valid layout.
        let new = unsafe { Layout::from_size_align_unchecked(new_size, layout.align()) };
        match (class_of(layout), class_of(new)) {
            (Some(old), Some(new)) if old == new => object,
            // SAFETY: both sizes are the system's.
            (None, None) => unsafe { System.realloc(object, layout, new_size) },
            // SAFETY: a new object of its own, with room for what is copied.
            _ => unsafe {
                let to = self.alloc(new);
                if !to.is_null() {
                    to.copy_from_nonoverlapping(object, layout.size().min(new_size));
                    self.dealloc(object, layout);
                }
                to
            },
        }
    }
}
