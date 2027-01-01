//! Build an RT_VERSION resource directly, including for cross builds.
use std::collections::BTreeMap;

/// Validated and serialized VS_VERSIONINFO.
pub struct WindowsVersion(pub(super) Vec<u8>);

impl WindowsVersion {
    /// Numeric versions and their display strings are independent.
    pub fn new(mut fields: BTreeMap<String, String>) -> Result<Self, String> {
        let mut fixed = vec![0xfeef04bdu32, 0x00010000]; // signature and structure version
        for (name, display) in [
            ("FileVersionNumber", "FileVersion"),
            ("ProductVersionNumber", "ProductVersion"),
        ] {
            let version = fields.remove(name).unwrap_or_else(|| "0.0.0.0".into());
            let parts: Vec<_> = version.split('.').collect();
            let invalid = || format!("{name} needs four decimal components in 0..65535");
            if parts.len() != 4 {
                return Err(invalid());
            }
            for pair in parts.as_chunks::<2>().0 {
                let mut word = 0;
                for part in pair {
                    if !part.bytes().all(|c| c.is_ascii_digit()) {
                        return Err(invalid());
                    }
                    word = (word << 16) | u32::from(part.parse::<u16>().map_err(|_| invalid())?);
                }
                fixed.push(word);
            }
            fields.entry(display.into()).or_insert(version);
        }
        // FileFlagsMask, FileFlags, VOS_NT_WINDOWS32, VFT_APP, subtype, date.
        fixed.extend([0x3f, 0, 0x40004, 1, 0, 0, 0]);
        let mut out = Block::default();
        let root = out.start("VS_VERSION_INFO", 52, false);
        out.0.extend(fixed.into_iter().flat_map(u32::to_le_bytes));
        let strings = out.start("StringFileInfo", 0, true);
        // The same language as the PE resource directory, and Unicode (1200).
        let table = out.start("040904B0", 0, true);
        for (name, value) in fields {
            if !matches!(
                name.as_str(),
                "Comments"
                    | "CompanyName"
                    | "FileDescription"
                    | "FileVersion"
                    | "InternalName"
                    | "LegalCopyright"
                    | "LegalTrademarks"
                    | "OriginalFilename"
                    | "ProductName"
                    | "ProductVersion"
            ) {
                return Err(format!("unknown version field {name}"));
            }
            if value.contains('\0') {
                return Err(format!("{name} cannot contain NUL"));
            }
            let length = u16::try_from(value.encode_utf16().count() + 1)
                .map_err(|_| format!("{name} is too long"))?;
            let entry = out.start(&name, length, true);
            out.wide(&value);
            out.end(entry)?;
        }
        out.end(table)?;
        out.end(strings)?;
        let vars = out.start("VarFileInfo", 0, true);
        let translation = out.start("Translation", 4, false);
        out.0.extend(0x04b00409u32.to_le_bytes());
        out.end(translation)?;
        out.end(vars)?;
        out.end(root)?;
        Ok(Self(out.0))
    }
}

/// Each child starts on a DWORD boundary. Block lengths include internal
/// padding but exclude padding before the next sibling.
#[derive(Default)]
struct Block(Vec<u8>);

impl Block {
    fn wide(&mut self, value: &str) {
        self.0
            .extend(value.encode_utf16().chain([0]).flat_map(u16::to_le_bytes));
    }

    fn align(&mut self) {
        self.0.resize(self.0.len().next_multiple_of(4), 0);
    }

    fn start(&mut self, key: &str, length: u16, text: bool) -> usize {
        self.align();
        let at = self.0.len();
        self.0.extend(
            [0, length, u16::from(text)]
                .into_iter()
                .flat_map(u16::to_le_bytes),
        );
        self.wide(key);
        self.align();
        at
    }

    fn end(&mut self, at: usize) -> Result<(), String> {
        let size =
            u16::try_from(self.0.len() - at).map_err(|_| "version resource exceeds 65535 bytes")?;
        self.0[at..at + 2].copy_from_slice(&size.to_le_bytes());
        Ok(())
    }
}
