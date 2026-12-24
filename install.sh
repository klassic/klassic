#!/bin/sh
# Klassic installer:
#
#   curl -fsSL https://raw.githubusercontent.com/klassic/klassic/main/install.sh | sh
#
# Downloads the latest release binary into ~/.klassic/bin, after comparing it
# with the checksum of the release. Settings, all optional:
#
#   KLASSIC_VERSION       a release instead of the latest, like v0.11.0
#   KLASSIC_HOME          where to install instead of ~/.klassic
#   KLASSIC_DOWNLOAD_URL  a mirror of the releases, laid out like
#                         https://github.com/klassic/klassic/releases/download;
#                         needs KLASSIC_VERSION
set -eu

REPO="klassic/klassic"
INSTALL_DIR="${KLASSIC_HOME:-$HOME/.klassic}/bin"
DOWNLOADS="${KLASSIC_DOWNLOAD_URL:-https://github.com/$REPO/releases/download}"

fail() {
    echo "error: $1" >&2
    exit 1
}

OS="$(uname -s)"
ARCH="$(uname -m)"
case "$OS/$ARCH" in
    Linux/x86_64) TARGET="x86_64-unknown-linux-musl" ;;
    Linux/aarch64 | Linux/arm64) TARGET="aarch64-unknown-linux-musl" ;;
    Darwin/arm64) TARGET="aarch64-apple-darwin" ;;
    Darwin/x86_64) TARGET="x86_64-apple-darwin" ;;
    *) fail "no prebuilt binary for $OS/$ARCH (try: cargo install --git https://github.com/$REPO)" ;;
esac

TAG="${KLASSIC_VERSION:-}"
if [ -z "$TAG" ]; then
    [ -z "${KLASSIC_DOWNLOAD_URL:-}" ] || fail "KLASSIC_DOWNLOAD_URL needs KLASSIC_VERSION"
    # The page of the latest release redirects to its tag. The API would say it
    # too, but answers only so many questions an hour.
    TAG="$(curl -fsSL -o /dev/null -w '%{url_effective}' "https://github.com/$REPO/releases/latest")"
    TAG="${TAG##*/}"
fi
case "$TAG" in
    v[0-9]*) ;;
    *) fail "'$TAG' is not a release like v0.11.0" ;;
esac

mkdir -p "$INSTALL_DIR"
# Next to its place, so that the last step only renames it: an installation
# that fails leaves the one before as it was.
WORK="$(mktemp -d "$INSTALL_DIR/.installing.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
trap 'exit 1' HUP INT TERM

ARCHIVE="klassic-$TAG-$TARGET.tar.gz"
echo "downloading klassic $TAG ($TARGET)..."
curl -fsSL -o "$WORK/$ARCHIVE" "$DOWNLOADS/$TAG/$ARCHIVE" \
    || fail "cannot download $DOWNLOADS/$TAG/$ARCHIVE"

case "$TAG" in
    v0.[0-9].* | v0.10.*)
        echo "note: releases before v0.11.0 have no checksums to compare with"
        ;;
    *)
        curl -fsSL -o "$WORK/SHA256SUMS" "$DOWNLOADS/$TAG/SHA256SUMS" \
            || fail "cannot download the checksums of $TAG"
        EXPECTED="$(awk -v name="$ARCHIVE" '$2 == name { print $1 }' "$WORK/SHA256SUMS")"
        [ -n "$EXPECTED" ] || fail "the checksums of $TAG do not name $ARCHIVE"
        if command -v sha256sum >/dev/null 2>&1; then
            ACTUAL="$(sha256sum <"$WORK/$ARCHIVE")"
        else
            ACTUAL="$(shasum -a 256 <"$WORK/$ARCHIVE")"
        fi
        [ "${ACTUAL%% *}" = "$EXPECTED" ] || fail "$ARCHIVE does not have the checksum of the release"
        ;;
esac

# Files of root are not to belong to whoever has the number of the builder.
tar xzof "$WORK/$ARCHIVE" -C "$WORK"
chmod +x "$WORK/klassic"
VERSION="$("$WORK/klassic" --version)"
# The new compiler proves itself by building and running a program. There are
# no programs for Macs with an Intel processor, where it only cross-builds.
if [ "$TARGET" != "x86_64-apple-darwin" ]; then
    ALIVE="$("$WORK/klassic" -e 'println("klassic " + "is " + "alive")')" \
        || fail "the downloaded klassic failed its self-check"
    case "$ALIVE" in
        "klassic is alive"*) ;;
        *) fail "the downloaded klassic failed its self-check (got: $ALIVE)" ;;
    esac
fi
mv -f "$WORK/klassic" "$INSTALL_DIR/klassic"

echo "installed: $VERSION -> $INSTALL_DIR"
case ":$PATH:" in
    *":$INSTALL_DIR:"*) ;;
    *)
        echo
        echo "add it to your PATH, e.g.:"
        echo "  export PATH=\"$INSTALL_DIR:\$PATH\""
        ;;
esac
