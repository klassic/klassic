//! Reverse edges for the last successful build. This is a negative filter:
//! no graph result can authorize loading an object without its exact key.
use std::collections::{BTreeMap, BTreeSet};

type Users = BTreeSet<String>;
// An open template can have several calling conventions in one build.
// Group readers by the contract they actually observed. Traversal order
// must not select one reader's contract on behalf of every other reader.
type Edges = BTreeMap<String, BTreeMap<u128, Users>>;

#[derive(Default)]
pub struct DependencyGraph {
    previous: Edges,
    current: Edges,
}

impl DependencyGraph {
    pub fn load(bytes: &[u8]) -> Self {
        Self {
            previous: postcard::from_bytes(bytes).unwrap_or_default(),
            ..Self::default()
        }
    }

    pub fn save(self) -> Option<Vec<u8>> {
        // A renamed, deleted, or no-longer-referenced provider loses its
        // edges automatically. A failed build never publishes this snapshot.
        if self.current.is_empty() {
            return None;
        }
        postcard::to_allocvec(&self.current).ok()
    }

    pub fn provide(&mut self, kind: &str, provider: &str, stamp: &[u8]) -> usize {
        let key = format!("{kind}\0{provider}");
        let Some(by_contract) = self.previous.get(&key) else {
            return 0;
        };
        let fingerprint = xxhash_rust::xxh3::xxh3_128(stamp);
        let unaffected = by_contract.get(&fingerprint);
        by_contract
            .iter()
            .filter(|(stamp, _)| **stamp != fingerprint)
            .flat_map(|(_, users)| users)
            .filter(|user| unaffected.is_none_or(|same| !same.contains(*user)))
            .collect::<BTreeSet<_>>()
            .len()
    }

    pub fn depends(&mut self, kind: &str, provider: &str, consumer: &str, stamp: &[u8]) -> bool {
        let key = format!("{kind}\0{provider}");
        let fingerprint = xxhash_rust::xxh3::xxh3_128(stamp);
        let changed = self.previous.get(&key).is_some_and(|by_contract| {
            !by_contract
                .get(&fingerprint)
                .is_some_and(|users| users.contains(consumer))
                && by_contract.values().any(|users| users.contains(consumer))
        });
        self.current
            .entry(key)
            .or_default()
            .entry(fingerprint)
            .or_default()
            .insert(consumer.to_owned());
        changed
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn invalidation_uses_each_callers_actual_specializations() {
        let mut first = DependencyGraph::default();
        for (caller, ty) in [("a", "Int"), ("b", "String"), ("c", "Int"), ("c", "String")] {
            assert!(!first.depends("abi", "map", caller, ty.as_bytes()));
        }
        let mut next = DependencyGraph::load(&first.save().unwrap());
        // Reverse the order, including two uses in one caller.
        assert!(!next.depends("abi", "map", "b", b"String"));
        assert!(!next.depends("abi", "map", "c", b"String"));
        assert!(!next.depends("abi", "map", "c", b"Int"));
        assert!(!next.depends("abi", "map", "a", b"Int"));
        let mut changed = DependencyGraph::load(&next.save().unwrap());
        assert!(changed.depends("abi", "map", "a", b"String"));
        assert!(!changed.depends("abi", "map", "b", b"String"));
        assert!(!changed.depends("abi", "map", "c", b"Int"));
    }

    #[test]
    fn changes_stop_at_stable_signatures_and_remove_stale_edges() {
        let mut graph = DependencyGraph::default();
        for user in ["b", "c", "gone"] {
            assert!(!graph.depends("signature", "a", user, b"int"));
        }
        assert!(!graph.depends("signature", "b", "d", b"int"));
        assert!(!graph.depends("inline", "a", "b", b"inc"));
        let mut next = DependencyGraph::load(&graph.save().unwrap());
        assert_eq!(next.provide("signature", "a", b"long"), 3);
        assert_eq!(next.provide("signature", "b", b"int"), 0);
        assert!(next.depends("signature", "a", "b", b"long"));
        assert!(!next.depends("signature", "b", "d", b"int"));
        assert!(!next.depends("inline", "a", "b", b"inc"));
        assert!(next.depends("signature", "a", "c", b"long"));
        let mut last = DependencyGraph::load(&next.save().unwrap());
        assert!(!last.depends("signature", "a", "gone", b"int"));
        assert!(last.depends("signature", "a", "c", b"int"));
        assert!(last.depends("inline", "a", "b", b"dec"));
    }
}
