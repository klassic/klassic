//! Work on many things at once, with the results in their order.

use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Condvar, Mutex, PoisonError, mpsc};

use crate::COMPILER_STACK_BYTES;

/// As many threads as there are processors.
pub fn all_processors() -> usize {
    std::thread::available_parallelism().map_or(1, usize::from)
}

/// Call `work` on each of `items`, on up to `threads` threads, and give what it
/// answers to `take` in the order of `items`. `take` runs on the calling
/// thread; when it fails, no more work begins.
pub fn in_order<T: Sync, R: Send>(
    threads: usize,
    items: &[T],
    work: impl Fn(&T) -> R + Sync,
    mut take: impl FnMut(&T, R) -> Result<(), u8>,
) -> Result<(), u8> {
    let helpers = threads.min(items.len());
    if helpers < 2 {
        return items.iter().try_for_each(|item| take(item, work(item)));
    }
    let (senders, receivers): (Vec<_>, Vec<_>) =
        items.iter().map(|_| mpsc::sync_channel::<R>(1)).unzip();
    let senders: Vec<_> = senders
        .into_iter()
        .map(|sender| Mutex::new(Some(sender)))
        .collect();
    let next = AtomicUsize::new(0);
    // How many results may exist, since each can be a large executable.
    let allowed = Mutex::new(2 * helpers);
    let more_allowed = Condvar::new();
    let allow = |count: usize| {
        *allowed.lock().unwrap_or_else(PoisonError::into_inner) = count;
        more_allowed.notify_all();
    };
    let help = || {
        loop {
            let index = next.fetch_add(1, Ordering::Relaxed);
            let limit = allowed.lock().unwrap_or_else(PoisonError::into_inner);
            let limit = more_allowed
                .wait_while(limit, |limit| *limit <= index)
                .unwrap_or_else(PoisonError::into_inner);
            drop(limit);
            let Some(item) = items.get(index) else {
                return;
            };
            // Dropped if `work` panics, which ends the wait for it below.
            let sender = senders[index]
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .take();
            if let Some(sender) = sender {
                let _ = sender.send(work(item));
            }
        }
    };
    std::thread::scope(|scope| {
        for _ in 0..helpers {
            let started = std::thread::Builder::new()
                .stack_size(COMPILER_STACK_BYTES)
                .spawn_scoped(scope, help);
            if let Err(error) = started {
                eprintln!("klassic: failed to start a compiler thread: {error}");
                next.store(items.len(), Ordering::Relaxed);
                allow(usize::MAX);
                return Err(1);
            }
        }
        let mut result = Ok(());
        for (index, (item, receiver)) in items.iter().zip(receivers).enumerate() {
            allow(index + 2 * helpers);
            // Without a result, a thread has panicked, and so does the scope.
            let Ok(answer) = receiver.recv() else {
                break;
            };
            result = take(item, answer);
            if result.is_err() {
                break;
            }
        }
        next.store(items.len(), Ordering::Relaxed);
        allow(usize::MAX);
        result
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn results_come_in_order() {
        let items: Vec<u64> = (0..200).collect();
        let mut seen = Vec::new();
        let result = in_order(
            4,
            &items,
            |item| {
                std::thread::sleep(std::time::Duration::from_micros(item * 7 % 13 * 100));
                item * 2
            },
            |item, answer| {
                assert_eq!(answer, item * 2);
                seen.push(*item);
                Ok(())
            },
        );
        assert_eq!(result, Ok(()));
        assert_eq!(seen, items);
    }

    #[test]
    fn a_failure_ends_the_work() {
        let items: Vec<usize> = (0..10_000).collect();
        let begun = AtomicUsize::new(0);
        let result = in_order(
            4,
            &items,
            |_| begun.fetch_add(1, Ordering::Relaxed),
            |item, _| if *item == 3 { Err(7) } else { Ok(()) },
        );
        assert_eq!(result, Err(7));
        assert!(begun.load(Ordering::Relaxed) < items.len());
    }

    #[test]
    #[should_panic(expected = "a scoped thread panicked")]
    fn a_panic_goes_on() {
        let items: Vec<usize> = (0..100).collect();
        let _ = in_order(4, &items, |item| assert_ne!(*item, 50), |_, ()| Ok(()));
    }
}
