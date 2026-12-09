# Vendored lalrpop

Snapshot of the virdant-lang fork of lalrpop, vendored because this
project depends on fork-specific features (grammar dump / stripped
grammar positions and errors) not available on crates.io.

- Upstream: https://github.com/virdant-lang/lalrpop
- Revision: 3b3ca1f001cbcc852549646065cbfbae2f2121ce
- Date: 2026-12-09

To update: re-vendor from the fork at the desired revision, then
update the path dependencies in virdant/Cargo.toml if the layout
changed. The fork's own Cargo.lock is not vendored.

The vendored tree is trimmed: CI config (.github, .config, tools/),
docs and examples (doc/), lalrpop-test/, and contributor files are
removed; the vendored workspace members are reduced to `lalrpop` and
`lalrpop-util`. LICENSE-APACHE and LICENSE-MIT are kept.
