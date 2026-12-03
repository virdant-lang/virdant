#!/bin/sh
# Build the release artifacts for one platform family.
#
# Usage: build-release.sh <version> <linux>
#
# Produces, under release-assets/:
#   virdant-<ver>-<host>.tar.gz         the toolchain
#   virdant-<ver>-<host>.tar.gz.sha256
#
# See RELEASES.md for the archive layouts and rationale.

set -eu

VER="$1"
FAMILY="$2"
HERE="$(cd "$(dirname "$0")" && pwd)"
REPO_ROOT="$(cd "$HERE/../.." && pwd)"
cd "$REPO_ROOT"

case "$FAMILY" in
  linux)
    targets="x86_64-unknown-linux-gnu"
    ;;
  *)
    echo "error: unknown family '$FAMILY' (expected linux)" >&2
    exit 1
    ;;
esac

# Pick a sha256 command that works on Linux (sha256sum).
sha256_sum() { sha256sum "$1"; }

mkdir -p release-assets

build_one() {
  host="$1"
  echo "==> building for $host"

  CARGO="cargo"

  # --- toolchain ---
  # One build produces the `vir` dispatcher and all the standalone binaries,
  # mirroring `make install`. Note this must be `--workspace`, not `-p vir`:
  # some `vir-*` binaries live in their own crates (e.g. vir-poke and
  # vir-value in crates/), and the `vir` dispatcher discovers `vir-*`
  # executables on $PATH, so a missing binary breaks that subcommand.
  $CARGO build --release --target "$host" --workspace
  tc_stage="$(mktemp -d)"
  tc_dir="virdant-$VER-$host"
  mkdir -p "$tc_stage/$tc_dir/bin" "$tc_stage/$tc_dir/lib"
  # `-executable` skips Cargo's dep-info sidecars (e.g. vir-run.d),
  # matching what `make install` copies.
  cp "target/$host/release/vir"                         "$tc_stage/$tc_dir/bin/"
  find "target/$host/release" -maxdepth 1 -type f -executable -name 'vir-*' \
    -exec cp {} "$tc_stage/$tc_dir/bin/" \;
  cp -r lib/*                           "$tc_stage/$tc_dir/lib/" 2>/dev/null || true
  tar -C "$tc_stage" -czf "release-assets/$tc_dir.tar.gz" "$tc_dir"
  rm -rf "$tc_stage"
}

for host in $targets; do
  build_one "$host"
done

# Generate .sha256 sidecars for everything this family produced.
cd release-assets
for f in *.tar.gz; do
  sha256_sum "$f" > "$f.sha256"
done
