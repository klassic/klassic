//! The stop-kind table in `docs/gc/pause-bound-argument.md` (section 1)
//! lists every call of `threads::stop` in the generational collector; the
//! work table (section 2) bounds each by O(threads) plus a constant. A new
//! stop must be added to both tables before this test passes (completion
//! plan step 9).
use std::collections::BTreeMap;
use std::path::Path;

const STOP_CALL: &str = "super::threads::stop(a, l);";

/// `file -> sorted line numbers` of every stop call in the sources.
fn stops_in_source(production: &Path) -> BTreeMap<String, Vec<usize>> {
    let mut found = BTreeMap::new();
    for entry in std::fs::read_dir(production).unwrap() {
        let path = entry.unwrap().path();
        let name = path.file_name().unwrap().to_string_lossy().into_owned();
        if !name.ends_with(".rs") {
            continue;
        }
        let text = std::fs::read_to_string(&path).unwrap();
        let lines: Vec<usize> = text
            .lines()
            .enumerate()
            .filter(|(_, line)| line.trim() == STOP_CALL)
            .map(|(index, _)| index + 1)
            .collect();
        if !lines.is_empty() {
            found.insert(name, lines);
        }
    }
    found
}

/// `file -> sorted line numbers` of the section 1 table's Entry column.
fn stops_in_table(doc: &str) -> BTreeMap<String, Vec<usize>> {
    let section = doc
        .split("## 1. What a stop is")
        .nth(1)
        .and_then(|rest| rest.split("## 2.").next())
        .expect("section 1 of the pause-bound argument");
    let mut found: BTreeMap<String, Vec<usize>> = BTreeMap::new();
    for line in section.lines() {
        let cells: Vec<&str> = line.split('|').map(str::trim).collect();
        // | # | Stop kind | Entry |
        if cells.len() != 5 || cells[1].parse::<u32>().is_err() {
            continue;
        }
        let entry = cells[3].trim_matches('`');
        let (file, at) = entry.split_once(':').expect("file:line entry");
        found
            .entry(file.to_owned())
            .or_default()
            .push(at.parse().expect("line number"));
    }
    for lines in found.values_mut() {
        lines.sort_unstable();
    }
    found
}

#[test]
fn every_stop_is_in_the_stop_kind_table() {
    let manifest = Path::new(env!("CARGO_MANIFEST_DIR"));
    let source = stops_in_source(&manifest.join("src/gc_codegen/production"));
    let doc = std::fs::read_to_string(manifest.join("../../docs/gc/pause-bound-argument.md"))
        .unwrap()
        .replace("\r\n", "\n");
    let table = stops_in_table(&doc);
    assert_eq!(table.values().map(Vec::len).sum::<usize>(), 7);
    // Counted per file: the table's line numbers are a guide, and drift.
    let count = |m: &BTreeMap<String, Vec<usize>>| -> BTreeMap<String, usize> {
        m.iter()
            .map(|(file, lines)| (file.clone(), lines.len()))
            .collect()
    };
    assert_eq!(
        count(&source),
        count(&table),
        "stop calls per file (source) vs. the stop-kind table"
    );
    // Section 2 bounds every row of section 1.
    let work = doc
        .split("## 2. Work inside each stop")
        .nth(1)
        .and_then(|rest| rest.split("## 3.").next())
        .unwrap();
    for (kind, label) in [
        (1, "| 1 Young/Full flip |"),
        (2, "| 2 Old-only open |"),
        (3, "| 3, 4 Phase finish |"),
        (5, "| 5 Old mark finish |"),
        (6, "| 6 Old mark start |"),
        (7, "| 7 Young mark start |"),
    ] {
        let row = work
            .lines()
            .find(|line| line.starts_with(label))
            .unwrap_or_else(|| panic!("stop {kind} has no work row"));
        assert!(row.ends_with("|"), "stop {kind}");
        // The bound column names only threads and constants.
        let bound = row.trim_end_matches('|').rsplit('|').next().unwrap().trim();
        assert!(bound.starts_with("a * threads + b"), "stop {kind}: {bound}");
    }
}
