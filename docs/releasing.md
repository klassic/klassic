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
3. When that is merged, start the workflow with the version, here or under
   [Actions](https://github.com/klassic/klassic/actions/workflows/release.yml),
   "Run workflow":

   ```bash
   gh workflow run release.yml -f publish=v0.12.0
   ```

   It tags the commit itself when everything has passed. It stops at once if the
   version is not the one in `Cargo.toml`, if the release notes are missing or if
   the tag is there already. A job that never got a runner, as happens with
   macOS, can be run again; the release waits for it. With `-f without_macos=true` a new run leaves macOS
   packaging out and says so in the notes. Publishing still requires a full
   check including macOS (a previously verified tree is fine). Until the next
   macOS release, set `KLASSIC_VERSION` when running `install.sh` on macOS. Pushing the tag by hand
   works as well.
4. When the release is there, bring Homebrew and Scoop up to date, in a pull
   request:

   ```bash
   curl -fsSLO https://github.com/klassic/klassic/releases/download/v0.12.0/SHA256SUMS
   python3 tools/package_managers.py v0.12.0 SHA256SUMS
   ```

   It writes `Formula/klassic.rb` and `bucket/klassic.json`. The workflow
   `install.yml` then installs from them on each system.

A release that only repairs defects of the last one, when `main` already has more,
is made on a branch from its tag: `release-0.11` from `v0.11.0`, with the repairs,
the version and the release notes. Start the workflow on that branch with
`--ref release-0.11`, and bring the notes and the version to `main` in the pull request of
step 4.

Pull requests and pushes to main run **quick** CI. For a release candidate,
run **full** without publishing anything:

```sh
gh workflow run ci.yml --ref main -f mode=full
```

Release always requests full verification. You can start it while the candidate
is being checked. Matching runs queue by Git tree and scope. For seven days a
successful run from this repository can satisfy another request for exactly
that tree and scope. The verification summary links to the original run.
Manual CI starts fresh. A quick, older-format, interrupted, failed, fork or
partial run cannot provide a full result. A lookup failure runs the tests.

Quick runs every native program normally and with GC verification. It adds
stress for two small fixtures and exercises real widgets, input, clipboard
and disposal on each OS. Linux x64 covers the Book, examples and representative
GUI cross builds. All platforms retain GC regressions and parallelism checks.
Native tests use optimization level 1 with debug assertions and overflow
checks enabled. Native, WASI and browser modules are linked without sources,
and edits to signatures, layouts and bodies are compared with clean builds.

GC, code generator and runtime changes expand the stress matrix. GUI, library,
linker and Wasm changes expand their respective test sets. Unknown changes
expand all sets. Full runs the complete program and widget matrices, all
module targets, the Book and examples everywhere, Windows incremental
measurements, five-trial benchmarks and the macOS pause report. The longer
GC performance investigations remain separate manual runs.

Packaging runs in parallel with verification. Every release builds and checks
its own packages before publishing. It builds statically-linked `x86_64-unknown-linux-musl` and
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

## The extension in the Marketplace and in Open VSX

After publishing, the release starts `.github/workflows/publish-extension.yml`,
which puts `klassic-vscode.vsix` of the release into the
[Marketplace](https://marketplace.visualstudio.com/) of Visual Studio Code and
into [Open VSX](https://open-vsx.org/), where VSCodium, Cursor and others look.

The Ubuntu packaging job uses the installed JDK to fit oversized icons
inside the Marketplace limit before checksumming the VSIX. For v0.17.0
only, publication applies the same step to a verified local copy. The
original GitHub release and its checksums remain unchanged.

- Marketplace: set up. The publisher
  [`klassic`](https://marketplace.visualstudio.com/manage/publishers/klassic) has a
  policy in its tab Trusted Publishing for the repository `klassic/klassic` and
  the workflow `publish-extension.yml`, without an environment, so no password is
  kept. The variable `PUBLISH_TO_MARKETPLACE` of the repository switches it on.
- Open VSX: left out until an owner of the repository has set it up once: sign in at <https://open-vsx.org/> with GitHub, connect an
  Eclipse account, sign the Publisher Agreement, and make an access token. Keep it
  as the secret `OVSX_PAT` of the repository. The workflow makes the namespace
  `klassic`.

For a release that is already there, run the workflow by hand:
`gh workflow run publish-extension.yml -f tag=v0.12.1`. v0.11.1 has no icon and is
not meant for it.

## Dry run

To verify the build and packaging without publishing anything, run the
workflow without a version. It does everything but attest and publish:

```bash
gh workflow run release.yml
```

The musl build needs `musl-gcc` (the runner installs `musl-tools`);
`psm` — `stacker`'s dependency — fails the build without it, so local
verification requires the same package.
