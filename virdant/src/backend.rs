//! The code-generation backend abstraction.
//!
//! A `Backend` lowers the fully-checked [`Db`] directly into its
//! target's artifacts, writing them under a build directory.  There is
//! no intermediate IR shared between backends: each backend performs
//! its own lowering (common logic may be factored out later, as a
//! refactor, not as a layer).
//!
//! Backends are named and resolved by name ([`by_name`]); the
//! `--backend` flag and the `[build] backend` manifest key select
//! one.  `verilog` is the default.

use std::path::Path;

use crate::db::Db;

pub mod rtlil;
pub mod verilog;

/// A code-generation backend: emits all of its output files under
/// `builddir` (streaming, per file/module).  Assumes `db` is fully
/// checked.  Failures are plain string errors, not diagnostics:
/// the checked `Db` has no remaining user-facing problems to report.
pub trait Backend {
    /// The backend's name, as accepted by `by_name` and the
    /// `--backend` flag.
    fn name(&self) -> &'static str;

    /// Emit all output files under `builddir`.  Assumes `db` is
    /// fully checked.  The build directory is created by the caller.
    fn emit(&self, db: &Db, builddir: &Path) -> Result<(), String>;
}

/// The names [`by_name`] accepts.
pub const KNOWN_BACKENDS: &[&str] = &["verilog", "rtlil"];

/// Resolve a backend by name.  `None` when the name is not a known
/// backend; callers should produce a clean error (listing
/// [`KNOWN_BACKENDS`]) rather than panic.
pub fn by_name(name: &str) -> Option<Box<dyn Backend>> {
    match name {
        "verilog" => Some(Box::new(verilog::VerilogBackend)),
        "rtlil" => Some(Box::new(rtlil::RtlilBackend)),
        _ => None,
    }
}
