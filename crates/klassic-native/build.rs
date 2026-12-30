//! Identical compiler sources can exchange modules across build directories.
//! Include the runtime, the bundled library and locked dependencies in the ABI.
use std::fs;
use std::path::Path;
use xxhash_rust::xxh3::Xxh3;

fn fingerprint(path: &Path, hash: &mut Xxh3) {
    if path.is_dir() {
        let mut paths: Vec<_> = fs::read_dir(path)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .collect();
        paths.sort();
        for file in paths {
            fingerprint(&file, hash);
        }
    } else {
        let name = path.to_str().unwrap().replace('\\', "/");
        let contents = fs::read(path).unwrap();
        let data = match std::str::from_utf8(&contents) {
            Ok(text) if text.contains("\r\n") => text.replace("\r\n", "\n").into_bytes(),
            _ => contents,
        };
        hash.update(name.as_bytes());
        hash.update(&[0]);
        hash.update(&(data.len() as u64).to_le_bytes());
        hash.update(&data);
    }
}

fn main() {
    let mut hash = Xxh3::new();
    for path in [
        "../../Cargo.toml",
        "../../Cargo.lock",
        "../../stdlib",
        "../../src",
        "build.rs",
    ] {
        println!("cargo:rerun-if-changed={path}");
        fingerprint(Path::new(path), &mut hash);
    }
    for krate in [
        "macro-peg",
        "native",
        "rewrite",
        "runtime",
        "span",
        "syntax",
        "types",
        "wasm",
    ] {
        for part in ["src", "Cargo.toml"] {
            let path = format!("../klassic-{krate}/{part}");
            println!("cargo:rerun-if-changed={path}");
            fingerprint(Path::new(&path), &mut hash);
        }
    }
    println!("cargo:rustc-env=KLASSIC_ABI={:032x}", hash.digest128());
}
