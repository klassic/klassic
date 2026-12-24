//! JSON for the messages between an editor and `klassic lsp` or `klassic dap`.

use std::fmt;

#[derive(Clone, Debug, PartialEq)]
pub enum Json {
    Null,
    Bool(bool),
    Number(f64),
    String(String),
    Array(Vec<Json>),
    Object(Vec<(String, Json)>),
}

impl Json {
    pub fn object<const N: usize>(members: [(&str, Json); N]) -> Self {
        Self::Object(
            members
                .into_iter()
                .map(|(name, value)| (name.to_string(), value))
                .collect(),
        )
    }

    /// The value at the end of a path of member names, or `Null`.
    pub fn at(&self, path: &[&str]) -> &Json {
        path.iter().fold(self, |value, name| match value {
            Self::Object(members) => members
                .iter()
                .find(|(known, _)| known == name)
                .map_or(&Self::Null, |(_, value)| value),
            _ => &Self::Null,
        })
    }

    pub fn member_mut(&mut self, name: &str) -> Option<&mut Json> {
        match self {
            Self::Object(members) => members
                .iter_mut()
                .find(|(known, _)| known == name)
                .map(|(_, value)| value),
            _ => None,
        }
    }

    /// Give the member `name` of an object this value.
    pub fn set(&mut self, name: &str, value: Json) {
        if let Some(member) = self.member_mut(name) {
            *member = value;
        } else if let Self::Object(members) = self {
            members.push((name.to_string(), value));
        }
    }

    pub fn as_str(&self) -> Option<&str> {
        match self {
            Self::String(text) => Some(text),
            _ => None,
        }
    }

    pub fn as_index(&self) -> Option<usize> {
        match self {
            Self::Number(number) if *number >= 0.0 => Some(*number as usize),
            _ => None,
        }
    }

    pub fn parse(text: &str) -> Option<Self> {
        let mut parser = Parser { text, position: 0 };
        let value = parser.value()?;
        parser.skip_space();
        (parser.position == text.len()).then_some(value)
    }
}

impl From<&str> for Json {
    fn from(text: &str) -> Self {
        Self::String(text.to_string())
    }
}

impl From<String> for Json {
    fn from(text: String) -> Self {
        Self::String(text)
    }
}

impl From<usize> for Json {
    fn from(number: usize) -> Self {
        Self::Number(number as f64)
    }
}

impl From<bool> for Json {
    fn from(value: bool) -> Self {
        Self::Bool(value)
    }
}

impl From<Vec<Json>> for Json {
    fn from(items: Vec<Json>) -> Self {
        Self::Array(items)
    }
}

impl fmt::Display for Json {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Null => f.write_str("null"),
            Self::Bool(value) => write!(f, "{value}"),
            Self::Number(number) => write!(f, "{number}"),
            Self::String(text) => write_string(f, text),
            Self::Array(items) => {
                f.write_str("[")?;
                for (index, item) in items.iter().enumerate() {
                    if index > 0 {
                        f.write_str(",")?;
                    }
                    write!(f, "{item}")?;
                }
                f.write_str("]")
            }
            Self::Object(members) => {
                f.write_str("{")?;
                for (index, (name, value)) in members.iter().enumerate() {
                    if index > 0 {
                        f.write_str(",")?;
                    }
                    write_string(f, name)?;
                    write!(f, ":{value}")?;
                }
                f.write_str("}")
            }
        }
    }
}

fn write_string(f: &mut fmt::Formatter<'_>, text: &str) -> fmt::Result {
    f.write_str("\"")?;
    for ch in text.chars() {
        match ch {
            '"' => f.write_str("\\\"")?,
            '\\' => f.write_str("\\\\")?,
            '\n' => f.write_str("\\n")?,
            ch if ch < ' ' => write!(f, "\\u{:04x}", u32::from(ch))?,
            ch => write!(f, "{ch}")?,
        }
    }
    f.write_str("\"")
}

struct Parser<'a> {
    text: &'a str,
    position: usize,
}

impl Parser<'_> {
    fn rest(&self) -> &str {
        &self.text[self.position..]
    }

    fn skip_space(&mut self) {
        let rest = self.rest();
        self.position += rest.len() - rest.trim_start_matches([' ', '\t', '\r', '\n']).len();
    }

    /// Skip white space, then `expected` if it is next.
    fn take(&mut self, expected: &str) -> bool {
        self.skip_space();
        let found = self.rest().starts_with(expected);
        if found {
            self.position += expected.len();
        }
        found
    }

    fn value(&mut self) -> Option<Json> {
        self.skip_space();
        match self.rest().chars().next()? {
            '"' => self.string().map(Json::String),
            '[' => {
                self.position += 1;
                let mut items = Vec::new();
                if self.take("]") {
                    return Some(Json::Array(items));
                }
                loop {
                    items.push(self.value()?);
                    if self.take("]") {
                        return Some(Json::Array(items));
                    }
                    self.take(",").then_some(())?;
                }
            }
            '{' => {
                self.position += 1;
                let mut members = Vec::new();
                if self.take("}") {
                    return Some(Json::Object(members));
                }
                loop {
                    self.skip_space();
                    let name = self.string()?;
                    self.take(":").then_some(())?;
                    members.push((name, self.value()?));
                    if self.take("}") {
                        return Some(Json::Object(members));
                    }
                    self.take(",").then_some(())?;
                }
            }
            _ => {
                for (word, value) in [
                    ("null", Json::Null),
                    ("true", Json::Bool(true)),
                    ("false", Json::Bool(false)),
                ] {
                    if self.take(word) {
                        return Some(value);
                    }
                }
                let rest = self.rest();
                let end = rest
                    .find(|ch: char| !matches!(ch, '0'..='9' | '+' | '-' | '.' | 'e' | 'E'))
                    .unwrap_or(rest.len());
                let number = rest[..end].parse().ok()?;
                self.position += end;
                Some(Json::Number(number))
            }
        }
    }

    fn string(&mut self) -> Option<String> {
        let mut text = String::new();
        let mut chars = self.rest().char_indices();
        chars.next().filter(|(_, ch)| *ch == '"')?;
        // The code units of `\u` escapes; two may make up one character.
        let mut units: Vec<u16> = Vec::new();
        loop {
            let (at, ch) = chars.next()?;
            if ch == '\\' {
                let (_, escape) = chars.next()?;
                if escape == 'u' {
                    let mut unit = 0;
                    for _ in 0..4 {
                        unit = unit * 16 + chars.next()?.1.to_digit(16)? as u16;
                    }
                    units.push(unit);
                    continue;
                }
                text.push_str(&String::from_utf16_lossy(&std::mem::take(&mut units)));
                text.push(match escape {
                    'n' => '\n',
                    't' => '\t',
                    'r' => '\r',
                    'b' => '\u{8}',
                    'f' => '\u{c}',
                    '"' | '\\' | '/' => escape,
                    _ => return None,
                });
                continue;
            }
            text.push_str(&String::from_utf16_lossy(&std::mem::take(&mut units)));
            if ch == '"' {
                self.position += at + 1;
                return Some(text);
            }
            text.push(ch);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::Json;

    #[test]
    fn what_is_written_reads_back() {
        let text = r#"{"a":[1,-2.5,true,null],"b":{"c":"x\"\\\n\u0001あ"},"d":[],"e":{}}"#;
        let value = Json::parse(text).expect("JSON");
        assert_eq!(value.to_string(), text);
        assert_eq!(value.at(&["b", "c"]).as_str(), Some("x\"\\\n\u{1}あ"));
        assert_eq!(value.at(&["b", "x", "y"]), &Json::Null);
    }

    #[test]
    fn escapes_and_mistakes() {
        assert_eq!(
            Json::parse(r#" "\ud83d\ude00\/\t" "#),
            Some(Json::String("😀/\t".to_string()))
        );
        for text in ["", "[1", "{\"a\"}", "\"a", "[1 2]", "1 2", "nul"] {
            assert_eq!(Json::parse(text), None, "{text}");
        }
    }
}
