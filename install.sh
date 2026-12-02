#!/bin/sh
# Install Virdant from a GitHub release.
#
# Usage: install.sh [version]
#
#   install.sh              install the latest release
#   install.sh v0.5.0       install a specific release (tag name)
#   install.sh 0.5.0        a leading "v" is optional
#
# Installs the `vir` dispatcher and every `vir-*` companion binary, plus
# the bundled `lib/` (builtin, ice40, virt, xilinx), into:
#
#   ${VIRDANT_INSTALL_DIR:-$HOME/.virdant}
#
# This mirrors the layout of `make install` and of the release tarball
# (see RELEASES.md). The tarball does not ship `assets/`, so neither
# does this script.
#
# See also RELEASES.md, section "Release artifacts".

set -eu

REPO="virdant-lang/virdant"
VERSION="${1:-}"
PREFIX="${VIRDANT_INSTALL_DIR:-$HOME/.virdant}"

if [ "$(uname -s)" != "Linux" ]; then
    echo "error: only Linux releases are currently produced." >&2
    echo "       See RELEASES.md, 'Known issues'." >&2
    exit 1
fi

case "$(uname -m)" in
    x86_64) HOST="x86_64-unknown-linux-gnu" ;;
    *)
        echo "error: no release for architecture '$(uname -m)'." >&2
        echo "       Only x86_64 releases are currently produced." >&2
        exit 1
        ;;
esac

if [ -z "$VERSION" ]; then
    echo "==> fetching the latest release tag"
    VERSION="$(curl -fsSL "https://api.github.com/repos/$REPO/releases/latest" \
        | sed -n 's/.*"tag_name": *"\([^"]*\)".*/\1/p' | head -n1)"
    if [ -z "$VERSION" ]; then
        echo "error: could not determine the latest release." >&2
        exit 1
    fi
fi
case "$VERSION" in
    v*) ;;
    *) VERSION="v$VERSION" ;;
esac

BASE="https://github.com/$REPO/releases/download/$VERSION"
TARBALL="virdant-$VERSION-$HOST.tar.gz"

TMPDIR="$(mktemp -d)"
trap 'rm -rf "$TMPDIR"' EXIT

fetch() {
    if command -v curl >/dev/null 2>&1; then
        curl -fSL "$1" -o "$2"
    elif command -v wget >/dev/null 2>&1; then
        wget -O "$2" "$1"
    else
        echo "error: need curl or wget to download." >&2
        exit 1
    fi
}

echo "==> downloading $TARBALL"
fetch "$BASE/$TARBALL" "$TMPDIR/$TARBALL"

echo "==> verifying checksum"
fetch "$BASE/$TARBALL.sha256" "$TMPDIR/$TARBALL.sha256"
(cd "$TMPDIR" && sha256sum -c "$TARBALL.sha256")

echo "==> extracting"
tar -C "$TMPDIR" -xzf "$TMPDIR/$TARBALL"

echo "==> installing into $PREFIX"
mkdir -p "$PREFIX/bin" "$PREFIX/lib"
cp "$TMPDIR/virdant-$VERSION-$HOST/bin/"* "$PREFIX/bin/"
cp -r "$TMPDIR/virdant-$VERSION-$HOST/lib/"* "$PREFIX/lib/"

echo "==> smoke test"
"$PREFIX/bin/vir" --version

case ":$PATH:" in
    *":$PREFIX/bin:"*) ;;
    *)
        echo
        echo "NOTE: $PREFIX/bin is not on your PATH."
        echo "      Add this to your shell profile:"
        echo
        echo "          export PATH=\"$PREFIX/bin:\$PATH\""
        ;;
esac

echo
echo "Virdant $VERSION installed."
