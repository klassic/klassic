//! `klassic doc --search`: finding what the library has for a purpose. People
//! and assistants ask in the words of other languages ("unique elements", "env
//! var"), so words count without their endings, words that mean the same find
//! each other, and not every word has to be there.

use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::path::PathBuf;

use klassic_span::collections::HashSet;

use crate::doc::{Page, Section, first_sentence, library_outline, library_page, pages_of};
use crate::in_order::{all_processors, in_order};
use crate::reference::{BUILTINS, builtins, is_method_too, library, line, receiver_name};

/// How many results are shown at most.
const MOST_RESULTS: usize = 12;

/// How many characters of a declaration and its comment are shown.
const LONGEST_LINE: usize = 400;

/// A result is shown if it is at least this good, next to the best one.
const GOOD_ENOUGH: f64 = 0.45;

/// Words of a question that say nothing about what is wanted.
const EMPTY_WORDS: &[&str] = &[
    "a", "all", "an", "and", "are", "as", "at", "by", "can", "do", "for", "from", "get", "how",
    "i", "in", "into", "is", "it", "its", "klassic", "make", "my", "of", "on", "or", "std", "that",
    "the", "this", "to", "use", "what", "whether", "with",
];

/// Words that stand for each other, one group on each line.
const SAME: &str = "\
add append push insert plus
arg argument option flag
ascending order sort
average mean
begin start
beautify pretty indent
bold color style
bigint bignum arbitrary precision
channel pipe
character char letter
command process program shell subprocess exec
concat join concatenate combine merge
convert parse cast conversion
create make new mkdir
csv spreadsheet
current now today
date calendar day
datetime time timestamp clock
decimal money currency
decode parse deserialize unmarshal
encode serialize stringify marshal
default else fallback
delete remove rm erase unlink drop
descending reverse desc
difference subtract minus diff
directory folder dir
distinct unique dedupe dedup duplicate
email mail smtp
encrypt cipher aes
end finish exit quit
environment env getenv
equal same compare
error exception fail failure throw panic
every each all
exist present
fetch download request http
fill pad
filter where select
find search locate lookup
fold reduce accumulate
format printf sprintf template
hash digest checksum sha
heap priority
int integer number whole
lazy iterator stream
length size count len
level log logger logging
list directory ls
loop repeat times
lower lowercase small downcase
map dictionary dict hashmap object
max maximum largest biggest greatest
min minimum smallest least
mutex lock synchronize
move rename mv
null none nil absent missing
open read load
parallel concurrent thread async spawn goroutine
part slice substring sub
password secret bcrypt
path filename
pool worker
power exponent pow
print output println echo write
queue deque fifo
random rand shuffle dice
range sequence
read load slurp input
regex regexp pattern regular
replace substitute
digit decimal
run execute launch call system start
save write store
serve server listen host
set collection
sleep wait delay pause
split separate tokenize
sql database db query
stack lifo
sum total
swap exchange
test assert check expect
text string str
timeout deadline limit
trim strip
tuple pair
upper uppercase capital
url uri link
uuid guid
zip compress gzip archive deflate";

/// The words that stand for each other, without endings.
struct Synonyms {
    groups: Vec<Vec<String>>,
}

impl Synonyms {
    fn new() -> Self {
        let groups = SAME
            .lines()
            .map(|line| line.split(' ').map(stem).collect())
            .collect();
        Self { groups }
    }

    fn of(&self, word: &str) -> Vec<String> {
        let groups = self.groups.iter();
        groups
            .filter(|group| group.iter().any(|known| known == word))
            .flatten()
            .filter(|known| *known != word)
            .cloned()
            .collect()
    }
}

/// `word` without the ending that a plural or a verb has, so that `writes`,
/// `writing` and `write` are the same.
fn stem(word: &str) -> String {
    let mut stem = word;
    if let Some(start) = word.strip_suffix("ies").filter(|it| it.len() > 1) {
        return format!("{start}y");
    }
    for ending in ["ing", "ed", "es", "s"] {
        if let Some(start) = word.strip_suffix(ending)
            && start.len() > 2
            && !(ending == "s" && start.ends_with(['s', 'u', 'i']))
        {
            stem = start;
            break;
        }
    }
    // `splitting` has one more letter than `split`.
    let bytes = stem.as_bytes();
    if stem.len() + 2 <= word.len()
        && let [.., a, b] = bytes
        && a == b
        && !matches!(b, b's' | b'l')
    {
        stem = &stem[..stem.len() - 1];
    }
    let stem = stem
        .strip_suffix('e')
        .filter(|it| it.len() > 2)
        .unwrap_or(stem);
    stem.to_owned()
}

/// The words of a text or of a name such as `parseIntOr`, without endings.
fn words(text: &str) -> Vec<String> {
    let mut words = Vec::new();
    let mut word = String::new();
    let mut before = ' ';
    for c in text.chars().chain([' ']) {
        let is_new = !c.is_alphanumeric() || (c.is_uppercase() && before.is_lowercase());
        if is_new && !word.is_empty() {
            words.push(stem(&std::mem::take(&mut word)));
        }
        if c.is_alphanumeric() {
            word.extend(c.to_lowercase());
        }
        before = c;
    }
    words
}

/// What a search can find: a declaration, or a module as a whole.
struct Candidate {
    page: usize,
    /// None is the module.
    entry: Option<usize>,
    /// The name in small letters.
    name: String,
    /// Less than 1 for types: who asks wants to do something. Those without a
    /// comment are seldom for others.
    share: f64,
    /// The words of its parts, each with how much it counts to find one there.
    parts: Vec<(f64, Vec<String>)>,
}

impl Candidate {
    fn of_module(page: usize, module: &Page) -> Option<Self> {
        let about = first_sentence(&module.introduction);
        if about.is_empty() || module.module == BUILTINS {
            return None;
        }
        let name = module.module.trim_start_matches("std.").to_lowercase();
        Some(Self {
            page,
            entry: None,
            share: 1.0,
            parts: vec![
                (10.0, words(&name)),
                (6.0, words(&about)),
                (1.5, words(&module.introduction)),
            ],
            name,
        })
    }

    fn of_entry(page: usize, module: &Page, at: usize) -> Option<Self> {
        let entry = &module.entries[at];
        if entry.deprecated.is_some() || entry.code.starts_with("extern") {
            return None;
        }
        let name = entry.name.rsplit('#').next().unwrap_or(&entry.name);
        let mut around = words(module.module.trim_start_matches("std."));
        around.extend(words(entry.name.strip_suffix(name).unwrap_or_default()));
        if let Section::Methods(receiver) = &entry.section {
            around.extend(words(receiver_name(receiver)));
        }
        let about = first_sentence(&entry.comment);
        Some(Self {
            page,
            entry: Some(at),
            name: name.to_lowercase(),
            share: match entry.section {
                Section::Types if about.is_empty() => 0.5,
                Section::Types => 0.7,
                _ => 1.0,
            },
            parts: vec![
                (10.0, words(name)),
                (6.0, around),
                (5.0, words(&about)),
                (1.5, words(&entry.comment)),
                (1.5, words(&entry.code)),
            ],
        })
    }

    /// How much it counts that this has one of `words`: the best place of it.
    fn weight(&self, words: &[(String, f64)]) -> f64 {
        let mut best = 0.0_f64;
        for (word, meaning) in words {
            for (weight, part) in &self.parts {
                if part.contains(word) {
                    best = best.max(weight * meaning);
                }
            }
        }
        best
    }
}

/// The indices of `candidates` that fit `wanted`, the best first, and whether
/// one of them has all of the words.
fn ranked(wanted: &str, candidates: &[Candidate]) -> (Vec<usize>, bool) {
    let mut asked = words(wanted);
    let is_empty = |word: &String| {
        EMPTY_WORDS.contains(&word.as_str()) || word.bytes().all(|it| it.is_ascii_digit())
    };
    if !asked.iter().all(is_empty) {
        asked.retain(|word| !is_empty(word));
    }
    asked.sort();
    asked.dedup();
    let synonyms = Synonyms::new();
    let asked: Vec<Vec<(String, f64)>> = asked
        .into_iter()
        .map(|word| {
            let others = synonyms.of(&word).into_iter().map(|other| (other, 0.7));
            others.chain([(word.clone(), 1.0)]).collect()
        })
        .collect();
    // The name itself, whatever the words in it: `sort by` is `sortBy`.
    let whole: String = wanted.to_lowercase().split_whitespace().collect();
    let whole = whole.rsplit(['#', '.']).next().unwrap_or_default();

    let weights: Vec<Vec<f64>> = candidates
        .iter()
        .map(|candidate| asked.iter().map(|words| candidate.weight(words)).collect())
        .collect();
    // A word that little has says more about what is wanted.
    let rarity: Vec<f64> = (0..asked.len())
        .map(|word| {
            let having = weights.iter().filter(|it| it[word] > 0.0).count();
            (1.0 + candidates.len() as f64 / (1.0 + having as f64)).ln()
        })
        .collect();
    let all: f64 = rarity.iter().sum();
    let mut scores: Vec<(usize, f64, bool)> = Vec::new();
    for (at, (candidate, weights)) in candidates.iter().zip(&weights).enumerate() {
        let has = |word: &usize| weights[*word] > 0.0;
        let found: f64 = (0..asked.len()).filter(has).map(|it| rarity[it]).sum();
        // `http server` asks for more than the type `HttpServer`.
        let is_named = candidate.name == whole && (candidate.share == 1.0 || asked.len() < 2);
        if found == 0.0 && !is_named {
            continue;
        }
        let sum: f64 = weights.iter().zip(&rarity).map(|(a, b)| a * b).sum();
        let mut score = sum / all.max(f64::MIN_POSITIVE) * (found / all.max(f64::MIN_POSITIVE));
        // Of two names with the word, the one with less besides it is meant.
        score *= 1.0 - 0.03 * candidate.parts[0].1.len().min(5) as f64;
        score *= candidate.share;
        if is_named {
            score += 10.0;
        }
        scores.push((at, score, (0..asked.len()).all(|word| has(&word))));
    }
    // What fits equally well stays in the order of the modules.
    scores.sort_by(|a, b| b.1.total_cmp(&a.1));
    let best = scores.first().map_or(0.0, |(_, score, _)| *score);
    scores.retain(|(_, score, _)| *score >= best * GOOD_ENOUGH);
    let has_all = scores.iter().any(|(_, _, has_all)| *has_all);
    let mut found: Vec<usize> = scores.into_iter().map(|(at, _, _)| at).collect();
    if !has_all {
        // Something for each word: `write json file` takes two modules.
        found.truncate(MOST_RESULTS / 2);
        for (word, _) in asked.iter().enumerate() {
            let best = (0..candidates.len()).max_by(|a, b| {
                // Of two that fit equally well, the first.
                weights[*a][word]
                    .total_cmp(&weights[*b][word])
                    .then(b.cmp(a))
            });
            if let Some(best) = best
                && weights[best][word] > 0.0
                && !found
                    .iter()
                    .any(|at| weights[*at][word] >= weights[best][word])
            {
                found.push(best);
            }
        }
    }
    (found, has_all)
}

/// The declarations and modules of the standard library, and of `paths`, that
/// fit `wanted` best.
pub fn search(wanted: &str, paths: &[PathBuf]) -> Result<String, u8> {
    let mut pages = vec![builtins()];
    let names: Vec<&str> = library().collect();
    in_order(
        all_processors(),
        &names,
        |name| library_outline(name),
        |_, page| {
            pages.extend(page);
            Ok(())
        },
    )?;
    let of_library = pages.len();
    pages.extend(pages_of(paths)?.0);
    let mut candidates = Vec::new();
    for (at, page) in pages.iter().enumerate() {
        candidates.extend(Candidate::of_module(at, page));
        for (index, entry) in page.entries.iter().enumerate() {
            if page.module != BUILTINS || !is_method_too(entry, page) {
                candidates.extend(Candidate::of_entry(at, page, index));
            }
        }
    }
    let (mut found, has_all) = ranked(wanted, &candidates);
    // `groupBy(xs, key)` and `xs.groupBy(key)` say the same: the better one.
    let mut seen = HashSet::default();
    found.retain(|at| {
        let Candidate { page, entry, .. } = candidates[*at];
        let entry = entry.map(|entry| &pages[page].entries[entry]);
        entry.is_none_or(|entry| seen.insert((page, entry.name.as_str())))
    });
    let mut text = String::new();
    if found.is_empty() {
        let _ = writeln!(text, "nothing found; `klassic doc` lists the modules");
        return Ok(text);
    }
    if !has_all {
        let _ = writeln!(text, "nothing has all of the words; nearest:");
    }
    // The types that the compiler finds out, only for what is shown.
    let mut shown: BTreeMap<usize, Option<Page>> = BTreeMap::new();
    for at in found.iter().take(MOST_RESULTS) {
        let page = candidates[*at].page;
        if candidates[*at].entry.is_some() && page > 0 && page < of_library {
            shown.insert(page, None);
        }
    }
    let needed: Vec<usize> = shown.keys().copied().collect();
    in_order(
        all_processors(),
        &needed,
        |page| library_page(&pages[*page].module),
        |page, typed| {
            shown.insert(*page, typed);
            Ok(())
        },
    )?;
    for at in found.iter().take(MOST_RESULTS) {
        let candidate = &candidates[*at];
        let page = &pages[candidate.page];
        let page = shown
            .get(&candidate.page)
            .and_then(Option::as_ref)
            .unwrap_or(page);
        let Some(entry) = candidate.entry.map(|entry| &page.entries[entry]) else {
            let about = first_sentence(&page.introduction);
            let _ = writeln!(text, "module {}: {about}", page.module);
            continue;
        };
        let receiver = match &entry.section {
            Section::Methods(receiver) => format!(", method of {receiver}"),
            _ => String::new(),
        };
        let mut line = line(entry);
        if let Some((end, _)) = line.char_indices().nth(LONGEST_LINE) {
            line.truncate(end);
            line.push_str("...");
        }
        let _ = writeln!(text, "{}{receiver}: {line}", page.module);
    }
    if found.len() > MOST_RESULTS {
        let _ = writeln!(text, "and {} more", found.len() - MOST_RESULTS);
    }
    Ok(text)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn endings_do_not_count() {
        for (written, stem_of_it) in [
            ("writes", "writ"),
            ("writing", "writ"),
            ("write", "writ"),
            ("splitting", "split"),
            ("queries", "query"),
            ("class", "class"),
            ("string", "str"),
            ("unique", "uniqu"),
        ] {
            assert_eq!(stem(written), stem_of_it, "{written}");
        }
    }

    #[test]
    fn names_fall_into_words() {
        assert_eq!(words("parseIntOr"), ["pars", "int", "or"]);
        assert_eq!(words("std.http"), ["std", "http"]);
    }

    /// Questions in the words of people who come from elsewhere, and what
    /// has to be among the first four answers.
    #[test]
    fn questions_find_what_is_meant() {
        let cases = [
            ("current date", "std.date: def today("),
            ("unique elements", "std.list: def distinct<A>("),
            ("read lines of a file", "std.file: def readLines("),
            ("parse int", "method of String: def parseInt("),
            ("sort by", "std.list: def sortBy<A, Key>("),
            ("random number", "std.random"),
            ("http server", "std.http: def serve("),
            ("mutex", "std.concurrent: def lock("),
            ("round to 2 decimals", "std.format: def toFixed("),
            ("set difference", "method of Set<a>: def subtract("),
            ("regex replace", "std.regex"),
        ];
        for (question, answer) in cases {
            let found = search(question, &[]).expect("there are no files to read");
            let first: Vec<&str> = found.lines().take(4).collect();
            assert!(
                first.iter().any(|line| line.contains(answer)),
                "{question}: {found}"
            );
        }
        let found = search("frobnicate", &[]).expect("there are no files to read");
        assert!(found.starts_with("nothing found"), "{found}");
    }
}
