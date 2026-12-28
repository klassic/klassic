//! A list whose items are also found by a key: the functions, records and
//! enums of a program by their names. The generator asks for them at every
//! name it meets, and walking the whole list each time made building a program
//! take time in the square of its length.

use klassic_span::collections::HashMap;
use std::borrow::Borrow;
use std::hash::Hash;
use std::iter::Copied;
use std::ops::{Deref, DerefMut};
use std::slice::Iter;

/// An item of an `Indexed`. The key has to stay the same while it is in there.
pub(crate) trait Keyed {
    type Key: Hash + Eq;
    fn key(&self) -> Self::Key;
}

impl<T> Keyed for (String, T) {
    type Key = String;
    fn key(&self) -> String {
        self.0.clone()
    }
}

pub(crate) struct Indexed<T: Keyed> {
    items: Vec<T>,
    places: HashMap<T::Key, Vec<usize>>,
}

impl<T: Keyed> Default for Indexed<T> {
    fn default() -> Self {
        Self {
            items: Vec::new(),
            places: HashMap::default(),
        }
    }
}

/// What `Indexed::with` answers. A type with a name, so that the compiler sees
/// that dropping it does nothing.
pub(crate) struct With<'a, T> {
    items: &'a [T],
    places: Copied<Iter<'a, usize>>,
}

impl<'a, T> Iterator for With<'a, T> {
    type Item = &'a T;
    fn next(&mut self) -> Option<&'a T> {
        self.places.next().map(|place| &self.items[place])
    }
}

impl<T> DoubleEndedIterator for With<'_, T> {
    fn next_back(&mut self) -> Option<Self::Item> {
        self.places.next_back().map(|place| &self.items[place])
    }
}

impl<T: Keyed> Indexed<T> {
    pub(crate) fn push(&mut self, item: T) {
        let places = self.places.entry(item.key()).or_default();
        places.push(self.items.len());
        self.items.push(item);
    }

    /// Where the items with this key are, in the order they were added.
    pub(crate) fn places<Q>(&self, key: &Q) -> Copied<Iter<'_, usize>>
    where
        T::Key: Borrow<Q>,
        Q: Hash + Eq + ?Sized,
    {
        let places = self.places.get(key);
        places.map_or(&[][..], Vec::as_slice).iter().copied()
    }

    /// The items with this key, in the order they were added.
    pub(crate) fn with<Q>(&self, key: &Q) -> With<'_, T>
    where
        T::Key: Borrow<Q>,
        Q: Hash + Eq + ?Sized,
    {
        With {
            items: &self.items,
            places: self.places(key),
        }
    }

    pub(crate) fn has<Q>(&self, key: &Q) -> bool
    where
        T::Key: Borrow<Q>,
        Q: Hash + Eq + ?Sized,
    {
        self.places.contains_key(key)
    }
}

impl<T: Keyed> Extend<T> for Indexed<T> {
    fn extend<I: IntoIterator<Item = T>>(&mut self, items: I) {
        items.into_iter().for_each(|item| self.push(item));
    }
}

impl<T: Keyed> Deref for Indexed<T> {
    type Target = [T];
    fn deref(&self) -> &[T] {
        &self.items
    }
}

impl<T: Keyed> DerefMut for Indexed<T> {
    fn deref_mut(&mut self) -> &mut [T] {
        &mut self.items
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn items_are_found_by_their_key_in_the_order_they_were_added() {
        let mut items = Indexed::default();
        items.extend([("a".to_owned(), 1), ("b".to_owned(), 2)]);
        items.push(("a".to_owned(), 3));
        assert_eq!(items.places("a").collect::<Vec<_>>(), [0, 2]);
        assert_eq!(items.with("a").next_back(), Some(&("a".to_owned(), 3)));
        assert_eq!(items.with("a").map(|item| item.1).sum::<i32>(), 4);
        assert!(items.has("b") && !items.has("c"));
        assert_eq!(items.places("c").next(), None);
        items[1].1 = 5;
        assert_eq!(items.with("b").next().map(|item| item.1), Some(5));
    }
}
