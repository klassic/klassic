//! Versions of packages, `1.2.3`, and what a `klassic.toml` asks of them.

use std::fmt;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct Version([u64; 3]);

impl Version {
    /// Three numbers. Tags like `1.2.0-beta` are not versions here: whoever wants
    /// one names it as a `rev`.
    pub fn parse(text: &str) -> Option<Self> {
        let (version, count) = Self::read(text)?;
        (count == 3).then_some(version)
    }

    /// One to three numbers; those left out are 0.
    pub fn parse_short(text: &str) -> Option<Self> {
        Some(Self::read(text)?.0)
    }

    /// The version, and how many numbers were there.
    fn read(text: &str) -> Option<(Self, usize)> {
        let mut numbers = [0; 3];
        let mut count = 0;
        for part in text.split('.') {
            let ordinary = part.bytes().all(|byte| byte.is_ascii_digit())
                && (part == "0" || !part.starts_with('0'));
            if !ordinary {
                return None;
            }
            *numbers.get_mut(count)? = part.parse().ok()?;
            count += 1;
        }
        Some((Self(numbers), count))
    }

    /// The first version that is not compatible with this one: the number that
    /// goes up is the first that is not 0, or the last one that is written.
    fn next_incompatible(self, written: usize) -> Self {
        let place = self.0[..written]
            .iter()
            .position(|number| *number != 0)
            .unwrap_or(written - 1);
        self.next_at(place)
    }

    fn next_at(self, place: usize) -> Self {
        let mut numbers = [0; 3];
        numbers[..=place].copy_from_slice(&self.0[..=place]);
        numbers[place] = numbers[place].saturating_add(1);
        Self(numbers)
    }
}

impl fmt::Display for Version {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let Self([major, minor, patch]) = self;
        write!(f, "{major}.{minor}.{patch}")
    }
}

/// `1.2` for everything compatible with it, or bounds like `>=1.2, <3`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Requirement {
    /// As it is written.
    text: String,
    from: Version,
    /// The first version that is too new.
    below: Option<Version>,
}

impl Requirement {
    pub fn parse(text: &str) -> Result<Self, String> {
        let mut from = Version([0; 3]);
        let mut below: Option<Version> = None;
        for part in text.split(',') {
            let part = part.trim();
            let start = part
                .find(|c: char| !"<>=".contains(c))
                .unwrap_or(part.len());
            let (sign, number) = part.split_at(start);
            let (version, written) = Version::read(number.trim())
                .filter(|_| ["", "=", ">=", ">", "<", "<="].contains(&sign))
                .ok_or_else(|| {
                    format!("`{text}` is no version like `1.2`, `=1.2.3` or `>=1.2, <3`")
                })?;
            // `=1.2`, `<=1.2` and `>1.2` are about all of 1.2.
            let after = version.next_at(written - 1);
            let (lower, upper) = match sign {
                "" => (Some(version), Some(version.next_incompatible(written))),
                "=" => (Some(version), Some(after)),
                ">=" => (Some(version), None),
                ">" => (Some(after), None),
                "<" => (None, Some(version)),
                _ => (None, Some(after)),
            };
            from = from.max(lower.unwrap_or(from));
            below = match (below, upper) {
                (Some(a), Some(b)) => Some(a.min(b)),
                (a, b) => a.or(b),
            };
        }
        if below.is_some_and(|below| below <= from) {
            return Err(format!("no version is `{text}`"));
        }
        Ok(Self {
            text: text.to_owned(),
            from,
            below,
        })
    }

    pub fn allows(&self, version: Version) -> bool {
        self.from <= version && self.below.is_none_or(|below| version < below)
    }
}

impl fmt::Display for Requirement {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.write_str(&self.text)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_versions() {
        assert_eq!(Version::parse("1.20.3"), Some(Version([1, 20, 3])));
        assert_eq!(Version::parse_short("1.2"), Some(Version([1, 2, 0])));
        for text in [
            "",
            "1",
            "1.2",
            "1.2.3.4",
            "1.2.x",
            "1.02.3",
            "+1.2.3",
            "1.2.3-beta",
            "1..3",
        ] {
            assert_eq!(Version::parse(text), None, "{text}");
        }
        assert!(Version::parse("0.9.0") < Version::parse("0.10.0"));
    }

    #[test]
    fn knows_what_fits() {
        for (requirement, inside, outside) in [
            ("1.2.3", "1.2.3 1.2.4 1.9.0", "1.2.2 2.0.0"),
            ("1", "1.0.0 1.9.9", "0.9.0 2.0.0"),
            ("0.3", "0.3.0 0.3.9", "0.2.9 0.4.0"),
            ("0.3.1", "0.3.1 0.3.9", "0.3.0 0.4.0"),
            ("0.0.3", "0.0.3", "0.0.4 0.0.2"),
            ("0.0", "0.0.0 0.0.9", "0.1.0"),
            ("0", "0.0.1 0.9.0", "1.0.0"),
            ("=1.2.3", "1.2.3", "1.2.4"),
            ("=1.2", "1.2.0 1.2.9", "1.3.0"),
            (">=1.2, <3", "1.2.0 2.9.9", "1.1.9 3.0.0"),
            (">1.2,<=2", "1.3.0 2.9.0", "1.2.5 3.0.0"),
        ] {
            let parsed = Requirement::parse(requirement).expect("requirement should parse");
            let allows = |text| parsed.allows(Version::parse(text).expect("version"));
            assert!(inside.split(' ').all(allows), "{requirement}");
            assert!(!outside.split(' ').any(allows), "{requirement}");
        }
        for text in ["", "x", "^1.2", "1.2,", "=>1", "1.2 3", ">=2, <1", "=1, =2"] {
            assert!(Requirement::parse(text).is_err(), "{text}");
        }
    }
}
