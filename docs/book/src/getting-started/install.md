# Installing Klassic

## One command (recommended)

On Linux (x86_64 or arm64) or macOS (Apple Silicon / Intel):

```bash
curl -fsSL https://raw.githubusercontent.com/klassic/klassic/main/install.sh | sh
```

The installer detects your platform, downloads the latest
[release](https://github.com/klassic/klassic/releases) into
`~/.klassic/bin`. It compares the download with the checksum of the release (from
v0.11.0 on) and compiles and runs a Klassic program with it. Only then does it
replace the version that was there.

It also adds a line to the file in which your shell sets its `PATH`: `.zshrc`,
`.bashrc` and `.profile` or `.bash_profile`, `conf.d/klassic.fish`, or `.profile`
for other shells. Open a new terminal, and you are done:

```bash
klassic -e '"Hello, " + "world"'
```

For Visual Studio Code and editors made from it, one more command installs the
[extension](editors.md):

```bash
klassic vscode
```

In Visual Studio Code it is also in the
[Marketplace](https://marketplace.visualstudio.com/items?itemName=klassic.klassic).

Environment variables tune the installer:

| Variable | Effect |
| --- | --- |
| `KLASSIC_VERSION=v0.11.0` | Pin a specific release instead of the latest |
| `KLASSIC_HOME=/opt/klassic` | Change the install root (binaries go to `$KLASSIC_HOME/bin`) |
| `KLASSIC_DOWNLOAD_URL=https://mirror.example.com/klassic` | Download from a mirror with files like `v0.11.0/SHA256SUMS`; needs `KLASSIC_VERSION` |
| `KLASSIC_NO_MODIFY_PATH=1` | Leave `PATH` to you |

The Linux build is statically linked (musl) and runs on any Linux
of the same architecture. The macOS builds run on macOS 11+.

## Upgrading

```bash
klassic upgrade
```

It replaces itself by the latest release, checked in the same way, or by the
one that is named, as in `klassic upgrade 0.11.0`. A Klassic from Homebrew, Scoop or
`cargo` is upgraded by them; `klassic upgrade` then says how. v0.11.1 and older
do not have this command: run the installer again.

## Homebrew

```bash
brew tap klassic/klassic https://github.com/klassic/klassic
brew install klassic/klassic/klassic
```

## Windows

One line, in PowerShell:

```powershell
irm https://raw.githubusercontent.com/klassic/klassic/main/install.ps1 | iex
```

The installer downloads the latest release into `%USERPROFILE%\.klassic\bin`,
verifies it by running a Klassic program, and adds the directory to your user
`PATH`. `klassic` works in the same terminal at once. The installer takes the
same settings as the one for Unix, such as `$env:KLASSIC_VERSION = "v0.11.0"`.

With [Scoop](https://scoop.sh):

```powershell
scoop bucket add klassic https://github.com/klassic/klassic
scoop install klassic/klassic
```

Prefer doing it by hand? Download the
`klassic-vX.Y.Z-x86_64-pc-windows-msvc.zip` asset from the latest
[release](https://github.com/klassic/klassic/releases), extract it, and
put the folder containing `klassic.exe` on your `PATH`. Then confirm it
works from PowerShell or `cmd.exe`:

```bat
klassic --version
klassic -e "1 + 2"
```

Windows x86_64 is a tier-0 target with its own direct PE64 backend —
no Visual Studio, MSVC toolchain, or WSL required to run programs, the
REPL, or `klassic build`. The Windows release zip ships `klassic.exe`
alone.

## Uninstalling

Delete `~/.klassic`, or what `KLASSIC_HOME` was, the lines below `# Klassic` in the
file of your shell or the entry in the `PATH` of Windows, and the directory in which
Klassic keeps what it has built: `~/.cache/klassic` on Linux,
`~/Library/Caches/klassic` on macOS and `%LOCALAPPDATA%\klassic` on Windows.

## Checking a download by hand

From v0.11.0 on, a release has a file `SHA256SUMS`, and GitHub keeps a signed
statement of which commit and workflow each file was built from:

```bash
sha256sum --check --ignore-missing SHA256SUMS
gh attestation verify klassic-*.tar.gz --repo klassic/klassic
```

## What works where

`klassic file.kl`, `klassic -e`, and the REPL compile for the host and
run the result, so they work wherever a host backend exists.

| | Run / `-e` / REPL | `klassic build` |
| --- | --- | --- |
| Linux x86_64 | ✅ | ✅ direct ELF64 |
| Linux arm64 | ✅ | ✅ direct ELF64 |
| macOS arm64 (Apple Silicon) | ✅ | ✅ direct signed Mach-O |
| macOS x86_64 | — | cross-build only (`--target`; no Intel Mach-O backend) |
| Windows x86_64 | ✅ | ✅ direct PE64 (core language plus full OS-builtin coverage) |

## Build from source

If you prefer the bleeding edge, Klassic builds with the standard Rust
toolchain (a recent stable; CI tracks current lints):

```bash
git clone https://github.com/klassic/klassic.git
cd klassic
cargo build --release
export PATH="$PWD/target/release:$PATH"
```

## Sanity check

```bash
klassic -e "1 + 2"
# 3
```

If that prints `3`, you have a working install.

## Run the test suite (optional)

```bash
cargo test
cargo fmt --check
cargo clippy --all-targets --all-features -- -D warnings
```

The CI configuration in `.github/workflows/ci.yml` runs the same three
gates on Linux and macOS for every push.
