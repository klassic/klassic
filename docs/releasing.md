# Releasing

Releases are fully automated by `.github/workflows/release.yml`.

## Cutting a release

1. Bump `version` in the root `Cargo.toml` so `klassic --version`
   matches the tag (run `cargo build` once so `Cargo.lock` follows),
   and sweep the handful of prose spots that carry the version:
   `README.md`, `docs/book/src/getting-started/install.md`, and
   `docs/book/src/introduction.md` (the 0.3.0 bump missed the book
   files because nothing syncs them automatically).
   It also stands in `editors/vscode/package.json` and its lock file, in
   `docs/book/src/native/building.md`, in the texts of the installers, and in the
   three `plugin.json` below `plugins/klassic` (`tests/ai_assistants.rs` fails
   without them; assistants keep an old plugin until its version changes).
2. Rename `docs/release-notes/next.md`, which collects the changes since the
   last release, to `docs/release-notes/<tag>.md`, and read it through. Its
   incompatible changes decide which number goes up
   ([Compatibility](book/src/reference/compatibility.md)). It becomes the text
   of the GitHub Release.
3. Tag and push:

   ```bash
   git tag v0.11.0
   git push origin v0.11.0
   ```

   The workflow stops at once if the tag is not the version in `Cargo.toml`, or
   if the release notes are missing.
4. When the release is there, bring Homebrew and Scoop up to date, in a pull
   request:

   ```bash
   curl -fsSLO https://github.com/klassic/klassic/releases/download/v0.11.0/SHA256SUMS
   python3 tools/package_managers.py v0.11.0 SHA256SUMS
   ```

   It writes `Formula/klassic.rb` and `bucket/klassic.json`. The workflow
   `install.yml` then installs from them on each system.

The workflow runs the full test suite on Linux, macOS, and Windows,
builds statically-linked `x86_64-unknown-linux-musl` and
`aarch64-unknown-linux-musl` binaries (they run on any Linux of that
architecture with no shared-library dependencies), macOS binaries
for `aarch64-apple-darwin` and `x86_64-apple-darwin`, and a Windows
`x86_64-pc-windows-msvc` executable. Only when all of them have passed does one
job write `SHA256SUMS`, install from the files with `install.sh`, attest where they
come from, and publish everything at once: `klassic-<tag>-<target>.tar.gz`
(`.zip` on Windows), the extension for Visual Studio Code and the checksums.

The ways to install a release are described in the
[Book](book/src/getting-started/install.md): `install.sh` and `install.ps1`, served
raw from `main`, Homebrew and Scoop, for both of which this repository is the
source, and `action.yml` for GitHub Actions.

## Dry run

To verify the build and packaging without publishing anything, run the
workflow manually. It does everything but attest and publish:

```bash
gh workflow run release.yml
```

The musl build needs `musl-gcc` (the runner installs `musl-tools`);
`psm` — `stacker`'s dependency — fails the build without it, so local
verification requires the same package.
