//! What makes an executable an application of the desktop: an icon and no
//! console on Windows, a bundle on macOS. It is done to the finished image, so
//! that a build that was kept can be used for it.

use std::path::PathBuf;

use crate::icon::Icon;
use crate::pe;

/// A Linux program with `icon`. ELF has no place for one, so it stands behind the
/// program, where `std.gui` finds it: a PNG, its size in 8 bytes and `KLASSICO`.
pub fn linux_application(mut image: Vec<u8>, icon: Option<&Icon>) -> Vec<u8> {
    if let Some(icon) = icon {
        let picture = icon.scaled(icon.size().min(256)).png();
        image.extend(&picture);
        image.extend((picture.len() as u64).to_le_bytes());
        image.extend(b"KLASSICO");
    }
    image
}

/// A Windows program without a console window, with `icon` if there is one.
pub fn windows_application(image: Vec<u8>, icon: Option<&Icon>) -> Vec<u8> {
    windows_executable(image, true, icon, None)
}

mod version;
pub use version::WindowsVersion;

/// Assemble the complete set of Windows resources in one pass.
pub fn windows_executable(
    image: Vec<u8>,
    windowed: bool,
    icon: Option<&Icon>,
    version: Option<WindowsVersion>,
) -> Vec<u8> {
    let mut resources = icon.map_or_else(Vec::new, |icon| {
        // 16 dots at 100 to 250 % and 32 and 48 at some of these; Explorer
        // wants 256 for its large pictures, which may be a PNG.
        let pictures: Vec<(usize, Vec<u8>)> = [16, 20, 24, 32, 40, 48, 64, 256]
            .into_iter()
            .filter(|size| *size <= icon.size())
            .map(|size| {
                let picture = icon.scaled(size);
                let bytes = if size == 256 {
                    picture.png()
                } else {
                    picture.bitmap()
                };
                (size, bytes)
            })
            .collect();
        // The group says which of the pictures are the same icon.
        let mut group = Vec::new();
        for field in [0, 1, pictures.len() as u16] {
            group.extend(field.to_le_bytes());
        }
        for (at, (size, bytes)) in pictures.iter().enumerate() {
            let side = if *size == 256 { 0 } else { *size as u8 };
            group.extend([side, side, 0, 0, 1, 0, 32, 0]);
            group.extend((bytes.len() as u32).to_le_bytes());
            group.extend((at as u16 + 1).to_le_bytes());
        }
        let mut resources: Vec<pe::Resource> = pictures
            .into_iter()
            .enumerate()
            .map(|(at, (_, bytes))| pe::Resource {
                kind: pe::RT_ICON,
                id: at as u32 + 1,
                bytes,
            })
            .collect();
        resources.push(pe::Resource {
            kind: pe::RT_GROUP_ICON,
            id: 1,
            bytes: group,
        });
        resources
    });
    if let Some(version) = version {
        resources.push(pe::Resource {
            kind: pe::RT_VERSION,
            id: 1,
            bytes: version.0,
        });
    }
    pe::decorate(image, windowed, resources)
}

/// The files of a macOS bundle for the application `name`, and which of them
/// is the executable (the first).
pub fn macos_application(
    name: &str,
    image: Vec<u8>,
    icon: Option<&Icon>,
) -> Vec<(PathBuf, Vec<u8>)> {
    let shown = escaped(name);
    // An identifier takes letters, digits, `-` and `.` only.
    let identifier: String = name
        .chars()
        .map(|c| if c.is_ascii_alphanumeric() { c } else { '-' })
        .collect();
    let mut entries = vec![
        ("CFBundleExecutable", shown.clone()),
        ("CFBundleIdentifier", format!("org.klassic.{identifier}")),
        ("CFBundleInfoDictionaryVersion", "6.0".to_owned()),
        ("CFBundleName", shown.clone()),
        ("CFBundleDisplayName", shown),
        ("CFBundlePackageType", "APPL".to_owned()),
        ("CFBundleShortVersionString", "1.0".to_owned()),
        ("CFBundleVersion", "1".to_owned()),
        ("LSMinimumSystemVersion", "11.0".to_owned()),
    ];
    if icon.is_some() {
        entries.push(("CFBundleIconFile", "icon".to_owned()));
    }
    let mut info = String::from(concat!(
        "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
        "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" ",
        "\"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n",
        "<plist version=\"1.0\">\n<dict>\n",
    ));
    for (key, value) in entries {
        info.push_str(&format!("  <key>{key}</key>\n  <string>{value}</string>\n"));
    }
    info.push_str("  <key>NSHighResolutionCapable</key>\n  <true/>\n</dict>\n</plist>\n");
    let contents = PathBuf::from("Contents");
    let mut files = vec![
        (contents.join("MacOS").join(name), image),
        (contents.join("Info.plist"), info.into_bytes()),
    ];
    if let Some(icon) = icon {
        files.push((contents.join("Resources").join("icon.icns"), icns(icon)));
    }
    files
}

fn escaped(text: &str) -> String {
    text.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
}

/// The container of macOS for the sizes of an icon. Some sizes are there twice:
/// as they are, and for half as many points on a dense screen.
fn icns(icon: &Icon) -> Vec<u8> {
    const KINDS: [(&[u8; 4], usize); 10] = [
        (b"icp4", 16),
        (b"icp5", 32),
        (b"ic11", 32),
        (b"ic12", 64),
        (b"ic07", 128),
        (b"ic13", 256),
        (b"ic08", 256),
        (b"ic14", 512),
        (b"ic09", 512),
        (b"ic10", 1024),
    ];
    let mut content = Vec::new();
    let mut last = (0, Vec::new());
    for (kind, size) in KINDS {
        if size > icon.size() {
            break;
        }
        if last.0 != size {
            last = (size, icon.scaled(size).png());
        }
        content.extend(kind);
        content.extend((last.1.len() as u32 + 8).to_be_bytes());
        content.extend(&last.1);
    }
    let mut out = b"icns".to_vec();
    out.extend((content.len() as u32 + 8).to_be_bytes());
    out.extend(content);
    out
}
