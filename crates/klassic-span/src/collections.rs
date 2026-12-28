//! `HashMap` and `HashSet` as the compiler uses them.
//!
//! Those of the standard library hash with a key that differs from run to run,
//! and so does the order they are walked in. Here it depends only on what was
//! put in, so that one source always gives the same executable. The hash is
//! also cheaper, and a compiler looks up many short names.

use std::hash::{BuildHasherDefault, Hasher};

pub type HashMap<K, V> = std::collections::HashMap<K, V, BuildHasherDefault<NameHasher>>;
pub type HashSet<T> = std::collections::HashSet<T, BuildHasherDefault<NameHasher>>;

/// Multiplies and rotates, a word at a time. Not for keys that somebody could
/// choose to collide in a program that has to answer in time.
#[derive(Clone, Copy, Default)]
pub struct NameHasher(u64);

/// An odd number without a pattern in its bits: 2^64 divided by the golden
/// ratio.
const FACTOR: u64 = 0x9e37_79b9_7f4a_7c15;

impl NameHasher {
    fn add(&mut self, word: u64) {
        self.0 = (self.0.rotate_left(5) ^ word).wrapping_mul(FACTOR);
    }
}

/// One to seven bytes as the low ones of a word. Most names end in some, so they
/// are read in two pieces that may overlap, not copied one by one.
fn up_to_seven(bytes: &[u8]) -> u64 {
    let length = bytes.len();
    if let (Some(first), Some(last)) = (bytes.first_chunk::<4>(), bytes.last_chunk::<4>()) {
        let last = u64::from(u32::from_le_bytes(*last));
        return u64::from(u32::from_le_bytes(*first)) | last << (8 * (length - 4));
    }
    let byte = |at: usize| u64::from(bytes[at]) << (8 * at);
    byte(0) | byte(length / 2) | byte(length - 1)
}

impl Hasher for NameHasher {
    fn write(&mut self, bytes: &[u8]) {
        let (words, rest) = bytes.as_chunks::<8>();
        for word in words {
            self.add(u64::from_le_bytes(*word));
        }
        if !rest.is_empty() {
            // The length keeps "a" apart from "a\0".
            self.add(up_to_seven(rest) ^ ((rest.len() as u64) << 56));
        }
    }

    fn write_u8(&mut self, value: u8) {
        self.add(u64::from(value));
    }

    fn write_u32(&mut self, value: u32) {
        self.add(u64::from(value));
    }

    fn write_u64(&mut self, value: u64) {
        self.add(value);
    }

    fn write_usize(&mut self, value: usize) {
        self.add(value as u64);
    }

    /// A table takes the place from the low bits, and those of a product
    /// depend only on the low bits of its factors.
    fn finish(&self) -> u64 {
        self.0 ^ (self.0 >> 32)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_order_depends_only_on_what_was_put_in() {
        let names = || (0..1000).map(|number| format!("name{number}"));
        let first: HashSet<String> = names().collect();
        let second: HashSet<String> = names().collect();
        assert!(first.iter().eq(second.iter()));
    }

    #[test]
    fn the_end_of_a_name_is_read_whole() {
        for length in 1..8 {
            let mut word = [0; 8];
            for (at, byte) in word[..length].iter_mut().enumerate() {
                *byte = 0x91 + at as u8;
            }
            assert_eq!(up_to_seven(&word[..length]), u64::from_le_bytes(word));
        }
    }

    #[test]
    fn similar_names_and_addresses_spread() {
        let hash = |value: &dyn Fn(&mut NameHasher)| {
            let mut hasher = NameHasher::default();
            value(&mut hasher);
            hasher.finish()
        };
        let names: HashSet<u64> = (0..4096)
            .map(|number| hash(&|to| to.write(format!("f{number}").as_bytes())) & 0xfff)
            .collect();
        let addresses: HashSet<u64> = (0..4096)
            .map(|number| hash(&|to| to.write_usize(0x7f00_0000_0000 + 112 * number)) & 0xfff)
            .collect();
        // Chance fills about 63 in 100 places.
        assert!(names.len() > 2300, "{}", names.len());
        assert!(addresses.len() > 2300, "{}", addresses.len());
    }
}
