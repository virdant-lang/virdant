//! Shared helpers for the `vir` command-line binaries: resolving the
//! project location (`-C`/`-F`), building the analysis `Db`, printing
//! diagnostics, and maintaining the `build/` directory.
//!
//! Each binary links this crate as the `vir_common` library.  The
//! compiler-linked tier (`load`, `Db` construction, diagnostics) is
//! gated behind the `compiler` feature; binaries that only need
//! manifest resolution or `help_json` (e.g. `vir-filecheck`,
//! `vir-virtue`) link the crate with `default-features = false`, so
//! they do not compile the compiler.
//!
//! All code here is compatible with `wasm32-wasip1`/`wasip2` targets:
//! WASI provides `std::fs` and process exit, so the file- and
//! manifest-handling helpers run unchanged under wasmtime.  The one
//! host-only detail — where the standard library lives — is owned by
//! the compiler core's [`virdant::stdlib`] module: the host resolves
//! `lib/` beside the executable, `wasm32` embeds the files.
//! (`help_json.rs` depends only on clap and serde_json and is always
//! available.)

use std::path::{Path, PathBuf};

use clap::{Arg, ArgMatches, Command as ClapCommand, value_parser};
#[cfg(feature = "compiler")]
use colored::Colorize;

pub mod help_json;

#[cfg(feature = "compiler")]
pub mod build;

#[cfg(feature = "compiler")]
pub mod load;
#[cfg(feature = "compiler")]
pub use load::{
    db_from_files, db_from_lib_dir, db_from_source_dir_scan, scan_source_dir,
};

#[cfg(feature = "compiler")]
use virdant::common::source::Region;
#[cfg(feature = "compiler")]
use virdant::db::Db;
#[cfg(feature = "compiler")]
use virdant::diagnostics::DiagnosticLevel;
#[cfg(feature = "compiler")]
use virdant::util::check_db;

// ---------------------------------------------------------------------------
// Project manifest (`virdant.toml`)
// ---------------------------------------------------------------------------

/// The project manifest filename.  `virdant.toml` is still accepted, but
/// deprecated; [`project_manifest`] emits a warning when it is used.
pub const PROJECT_MANIFEST: &str = "virdant.toml";

/// Whether the `Virdant.toml` deprecation warning has been printed in
/// this process; the warning is emitted at most once.
static MANIFEST_DEPRECATION_WARNED: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Resolve the project manifest in `dir`: `virdant.toml` if present,
/// else the deprecated `Virdant.toml` (with a deprecation warning to
/// stderr, printed at most once per process).  Returns `None` when
/// neither exists.
pub fn project_manifest(dir: &Path) -> Option<PathBuf> {
    use std::sync::atomic::Ordering;

    let path = dir.join(PROJECT_MANIFEST);
    if path.exists() {
        return Some(path);
    }
    let legacy = dir.join("Virdant.toml");
    if legacy.exists() {
        if !MANIFEST_DEPRECATION_WARNED.swap(true, Ordering::Relaxed) {
            eprintln!(
                "Warning: 'Virdant.toml' is deprecated; rename it to 'virdant.toml'."
            );
        }
        return Some(legacy);
    }
    None
}

/// Resolve the project manifest in `dir`, exiting with an error when
/// neither `virdant.toml` nor the deprecated `Virdant.toml` exists.
pub fn project_manifest_or_exit(dir: &Path) -> PathBuf {
    match project_manifest(dir) {
        Some(path) => path,
        None => {
            eprintln!("No virdant.toml found");
            std::process::exit(1);
        }
    }
}

/// The nearest ancestor of `dir` (including `dir` itself) holding a
/// project manifest, so tools work from project subdirectories (eg,
/// from `src/`).  `None` when no ancestor holds one.
pub fn discover_project_dir(dir: &Path) -> Option<PathBuf> {
    let mut current = Some(dir.to_path_buf());
    while let Some(dir) = current {
        if project_manifest(&dir).is_some() {
            return Some(dir);
        }
        current = dir.parent().map(Path::to_path_buf);
    }
    None
}

// ---------------------------------------------------------------------------
// Project location (`-C` / `-F`)
// ---------------------------------------------------------------------------

/// Add the project-location args (`-C/--cwd`, `-F/--virfile`) shared by
/// the `vir` binaries to a command under construction.
///
/// If `hide_virfile` is true, the `-F/--virfile` arg is hidden from help
/// listings (it remains fully functional).
pub fn add_project_args(cmd: &mut ClapCommand, hide_virfile: bool) {
    *cmd = std::mem::take(cmd)
        .arg(
            Arg::new("cwd")
                .short('C')
                .value_name("CWD")
                .value_parser(value_parser!(PathBuf))
                .conflicts_with("virfile"),
        )
        .arg(
            Arg::new("virfile")
                .short('F')
                .value_name("VIRFILE")
                .value_parser(value_parser!(String))
                .conflicts_with("cwd")
                .hide(hide_virfile)
                .help("Load .vir file(s) as a self-contained project (comma-separated, no spaces; exclusive with -C)"),
        );
}

/// The project location parsed from the command line: an explicit
/// working directory (`-C`), a list of standalone `.vir` files (`-F`),
/// or neither.
#[derive(Debug, Clone, Default)]
pub struct ProjectLocation {
    pub cwd: Option<PathBuf>,
    pub virfile: Option<String>,
}

impl ProjectLocation {
    /// Extract `-C`/`-F` from parsed [`ArgMatches`].
    pub fn from_matches(matches: &ArgMatches) -> Self {
        ProjectLocation {
            cwd: matches.get_one::<PathBuf>("cwd").cloned(),
            virfile: matches.get_one::<String>("virfile").cloned(),
        }
    }

    /// Canonicalize `cwd` if present, else the current directory.
    pub fn resolve_cwd(&self) -> PathBuf {
        if let Some(cwd) = &self.cwd {
            match std::fs::canonicalize(cwd) {
                Ok(path) => path,
                Err(e) => {
                    eprintln!("ERROR: cannot resolve directory {}: {e}", cwd.display());
                    std::process::exit(1);
                }
            }
        } else {
            match std::env::current_dir() {
                Ok(path) => path,
                Err(e) => {
                    eprintln!("ERROR: cannot determine current directory: {e}");
                    std::process::exit(1);
                }
            }
        }
    }

}

#[cfg(feature = "compiler")]
impl ProjectLocation {
    /// Resolve the project directory for commands that need a
    /// `virdant.toml`: the nearest ancestor of the resolved working
    /// directory (including itself) holding a manifest.  Walking up
    /// lets tools run from project subdirectories (eg, from `src/`).
    pub fn resolve_project_dir(&self) -> PathBuf {
        let cwd = self.resolve_cwd();
        match discover_project_dir(&cwd) {
            Some(projectdir) => projectdir,
            None => {
                eprintln!(
                    "No virdant.toml found in {} or any parent directory",
                    cwd.display(),
                );
                std::process::exit(1);
            }
        }
    }

    /// Build the analysis `Db` for the project: `-F` file(s), else
    /// `src/` under the resolved project directory.
    pub fn project_db(&self) -> Db {
        if let Some(virfile) = &self.virfile {
            let paths: Vec<std::path::PathBuf> = virfile
                .split(',')
                .map(|s| std::path::PathBuf::from(s.trim()))
                .collect();
            for path in &paths {
                if !path.is_file() {
                    eprintln!("ERROR: file not found: {}", path.display());
                    std::process::exit(1);
                }
            }
            let cwd = self.resolve_cwd();
            let mut db = db_from_files(paths);
            // The explicit-file flow has no manifest; the working
            // directory is the best project root available.
            db.set_project_root(cwd);
            return db;
        }

        let cwd = self.resolve_project_dir();

        let src_dir = cwd.join("src");
        if !src_dir.is_dir() {
            eprintln!("ERROR: source directory not found: {}", src_dir.display());
            std::process::exit(1);
        }

        match db_from_dir(src_dir) {
            Ok(db) => db,
            Err(e) => {
                eprintln!("ERROR: {e}");
                std::process::exit(1);
            }
        }
    }

    /// Like [`project_db`], but when neither `-F` nor `-C` was given:
    /// discover the nearest ancestor of the working directory holding a
    /// project manifest and run the manifest-project flow against it
    /// (so tools work from subdirectories like `src/`); when no
    /// ancestor holds a manifest, fall back to a `Db` holding just the
    /// standard library (builtin.vir, ice40.vir, ...) instead of
    /// exiting.  For tools that still make sense outside a project
    /// (eg, `vir value`).
    pub fn project_db_or_builtin(&self) -> Db {
        if self.virfile.is_none() && self.cwd.is_none() {
            let cwd = self.resolve_cwd();
            if let Some(projectdir) = discover_project_dir(&cwd) {
                return ProjectLocation {
                    cwd: Some(projectdir),
                    virfile: None,
                }
                .project_db();
            }
            let mut db = db_from_lib_dir();
            db.set_project_root(cwd);
            return db;
        }
        self.project_db()
    }
}

/// Build the analysis `Db` for a source directory: the standard library
/// plus every `.vir` file in the directory whose stem is a valid
/// package name.  `Err` — with a fully formatted message — when the
/// directory cannot be read, or when any file's stem is not a valid
/// package identifier (such a package could never be `import`ed).
/// Reporting the error is the caller's job.
#[cfg(feature = "compiler")]
pub fn db_from_dir<P: Into<std::path::PathBuf>>(source_dir: P) -> Result<Db, String> {
    let source_dir = source_dir.into();
    let scan = scan_source_dir(&source_dir).map_err(|e| e.to_string())?;
    if !scan.invalid_names.is_empty() {
        let messages: Vec<String> = scan
            .invalid_names
            .iter()
            .map(|path| format!("{}: {}", path.display(), INVALID_PACKAGE_NAME_REASON))
            .collect();
        return Err(messages.join("\n"));
    }
    let mut db = db_from_source_dir_scan(scan);
    // The scanned directory sits inside the project root (the
    // `virdant.toml` directory): `vir check`/`build`/`run`/`compile`
    // all pass `<root>/src` (or, for `compile`, the `src`-style dir
    // itself).  Memory image paths resolve against it.
    if let Some(root) = source_dir.parent() {
        db.set_project_root(root.to_path_buf());
    }
    Ok(db)
}

/// Reason phrase for a `.vir` file whose name is not a valid package
/// identifier; tools print it after the file path.  (The predicate
/// itself lives in the core: `virdant::util::is_valid_package_name`.)
pub const INVALID_PACKAGE_NAME_REASON: &str = "file name is not a valid package identifier (expected [_a-zA-Z][_a-zA-Z0-9]*); rename the file (eg, replacing '-' with '_') so it can be imported";

/// Read `[prog].<key>` from `virdant.toml` in `cwd`, tolerating a
/// missing file or missing keys.
pub fn read_prog_key(cwd: &Path, key: &str) -> Option<String> {
    read_prog_key_from(&project_manifest(cwd)?, key)
}

/// Like [`read_prog_key`], but reads from an already-resolved manifest
/// path (so the deprecation warning is not re-emitted).
pub fn read_prog_key_from(manifest: &Path, key: &str) -> Option<String> {
    let text = std::fs::read_to_string(manifest).ok()?;
    let toml: toml::Value = toml::from_str(&text).ok()?;
    toml.get("prog")
        .and_then(|prog| prog.get(key))
        .and_then(|value| value.as_str())
        .map(|s| s.to_owned())
}

/// Read `[virt].baud` from `virdant.toml` in `cwd`, tolerating a
/// missing file, a missing `[virt]` table, or a missing `baud` key.
/// A non-integer `baud` is a hard error (exit 1), not silently
/// ignored.
pub fn read_virt_baud(cwd: &Path) -> Option<u64> {
    let manifest = project_manifest(cwd)?;
    let text = std::fs::read_to_string(&manifest).ok()?;
    let toml: toml::Value = toml::from_str(&text).ok()?;
    let value = toml.get("virt")
        .and_then(|virt| virt.get("baud"))?;
    match value.as_integer().and_then(|baud| u64::try_from(baud).ok()) {
        Some(baud) => Some(baud),
        None => {
            eprintln!(
                "error: [virt].baud in {} must be an unsigned integer",
                manifest.display()
            );
            std::process::exit(1);
        }
    }
}

/// Read the optional `[build]` section from `virdant.toml` in `cwd`.
/// Currently only `backend`, the code-generation backend name.
/// A missing file or missing section yields the default
/// (`backend: "verilog"`); a malformed value is a hard error.
pub fn read_build_config(cwd: &Path) -> build::BuildOptions {
    let Some(manifest) = project_manifest(cwd) else {
        return build::BuildOptions::default();
    };
    read_build_config_from(&manifest)
}

/// Like [`read_build_config`], but reads from an already-resolved
/// manifest path.
pub fn read_build_config_from(manifest: &Path) -> build::BuildOptions {
    let text = match std::fs::read_to_string(manifest) {
        Ok(text) => text,
        Err(_) => return build::BuildOptions::default(),
    };
    let Ok(toml) = toml::from_str::<toml::Value>(&text) else {
        return build::BuildOptions::default();
    };
    let Some(build_table) = toml.get("build") else {
        return build::BuildOptions::default();
    };
    build::BuildOptions {
        backend: match build_table.get("backend") {
            None => "verilog".to_string(),
            Some(value) => value.as_str().unwrap_or_else(|| {
                eprintln!(
                    "error: invalid [build] section in {}: build.backend must be a string",
                    manifest.display(),
                );
                std::process::exit(1);
            }).to_string(),
        },
    }
}

/// Read the optional toolchain-customization tables (`[synth.yosys]`
/// and `[pnr.nextpnr]`) from `virdant.toml` in `cwd`.  A missing file
/// or missing sections yields the default (no customization);
/// malformed sections are hard errors (exit 1).
pub fn read_toolchain_config(cwd: &Path) -> build::ToolchainConfig {
    let Some(manifest) = project_manifest(cwd) else {
        return build::ToolchainConfig::default();
    };
    read_toolchain_config_from(&manifest)
}

/// Like [`read_toolchain_config`], but reads from an already-resolved
/// manifest path.
pub fn read_toolchain_config_from(manifest: &Path) -> build::ToolchainConfig {
    let text = match std::fs::read_to_string(manifest) {
        Ok(text) => text,
        Err(_) => return build::ToolchainConfig::default(),
    };
    let Ok(toml) = toml::from_str::<toml::Value>(&text) else {
        return build::ToolchainConfig::default();
    };
    let mut config = build::ToolchainConfig::default();

    if let Some(yosys) = toml.get("synth").and_then(|synth| synth.get("yosys")) {
        let flags = string_array(yosys, "synth.yosys.flags", manifest);
        let pre = string_array(yosys, "synth.yosys.pre", manifest);
        let post = string_array(yosys, "synth.yosys.post", manifest);
        let script = match yosys.get("script") {
            None => None,
            Some(value) => {
                let script = value.as_str().unwrap_or_else(|| {
                    toolchain_config_error(manifest, "synth.yosys.script must be a string")
                });
                Some(
                    manifest
                        .parent()
                        .unwrap_or(Path::new("."))
                        .join(script),
                )
            }
        };
        if script.is_some() && !(flags.is_empty() && pre.is_empty() && post.is_empty()) {
            toolchain_config_error(
                manifest,
                "synth.yosys.script replaces the generated script; it cannot be \
                 combined with synth.yosys flags/pre/post",
            );
        }
        config.yosys = build::YosysOptions { flags, pre, post, script };
    }

    if let Some(nextpnr) = toml.get("pnr").and_then(|pnr| pnr.get("nextpnr")) {
        let args = string_array(nextpnr, "pnr.nextpnr.args", manifest);
        let ice40 = nextpnr
            .get("ice40")
            .map(|table| string_array(table, "pnr.nextpnr.ice40.args", manifest));
        let xilinx = nextpnr
            .get("xilinx")
            .map(|table| string_array(table, "pnr.nextpnr.xilinx.args", manifest));
        config.nextpnr = build::NextpnrOptions { args, ice40, xilinx };
    }

    config
}

/// Hard error for a malformed toolchain-customization section.
fn toolchain_config_error(manifest: &Path, detail: &str) -> ! {
    eprintln!(
        "error: invalid toolchain customization in {}: {detail}",
        manifest.display(),
    );
    std::process::exit(1);
}

/// Reads an optional array-of-strings key at TOML path `path` from
/// `table`, hard-erroring (via [`toolchain_config_error`]) on a
/// value of the wrong type.
fn string_array(table: &toml::Value, path: &str, manifest: &Path) -> Vec<String> {
    let Some(value) = table.get(path.rsplit('.').next().unwrap_or(path)) else {
        return vec![];
    };
    let wrong_type = || {
        toolchain_config_error(manifest, &format!("{path} must be an array of strings"))
    };
    match value.as_array() {
        Some(items) => items
            .iter()
            .map(|item| item.as_str().map(str::to_owned))
            .collect::<Option<Vec<_>>>()
            .unwrap_or_else(wrong_type),
        None => wrong_type(),
    }
}

/// Read `[project].name` from `virdant.toml` in `cwd`.
pub fn read_project_name(cwd: &Path) -> Option<String> {
    read_project_name_from(&project_manifest(cwd)?)
}

/// Like [`read_project_name`], but reads from an already-resolved
/// manifest path (so the deprecation warning is not re-emitted).
pub fn read_project_name_from(manifest: &Path) -> Option<String> {
    let text = std::fs::read_to_string(manifest).ok()?;
    let toml: toml::Value = toml::from_str(&text).ok()?;
    toml.get("project")
        .or_else(|| toml.get("package"))
        .and_then(|project| project.get("name"))
        .and_then(|value| value.as_str())
        .map(|s| s.to_owned())
}

// ---------------------------------------------------------------------------
// Diagnostics
// ---------------------------------------------------------------------------

/// Print one diagnostic in the same style as [`dump_diagnostics`].
#[cfg(feature = "compiler")]
pub fn dump_diagnostic(db: &Db, diagnostic: &virdant::diagnostics::Diagnostic) {
    println!(
        "{}   {}   {}",
        level_label(diagnostic.level()),
        region_string(db, diagnostic.region()),
        diagnostic.message(),
    );
}

#[cfg(feature = "compiler")]
fn level_label(level: DiagnosticLevel) -> colored::ColoredString {
    use colored::Colorize as _;
    match level {
        DiagnosticLevel::Error => "ERROR  ".red(),
        DiagnosticLevel::Warning => "WARNING".yellow(),
        DiagnosticLevel::Info => "INFO   ".green(),
    }
}

#[cfg(feature = "compiler")]
pub fn region_string(db: &Db, region: Region) -> String {
    use bstr::ByteSlice as _;

    let package = db.get_packages().name(region.package()).to_str_lossy().into_owned();
    let span = region.span().to_string();

    format!("{package}.vir {span}")
}

#[cfg(feature = "compiler")]
pub fn dump_diagnostics(db: &Db) {
    let diagnostics = match check_db(db) {
        Ok(diags) => diags,
        Err(diags) => diags,
    };
    let longest_region = diagnostics
        .iter()
        .map(|diag| region_string(db, diag.region()).len())
        .max()
        .unwrap_or_default();

    let mut warning_count = 0;
    let mut error_count = 0;

    for diagnostic in diagnostics.iter() {
        let unpadded_region = region_string(db, diagnostic.region());
        let padded_region = format!("{}{}", unpadded_region, " ".repeat(longest_region - unpadded_region.len()));
        println!(
            "{}   {}   {}",
            level_label(diagnostic.level()),
            padded_region,
            diagnostic.message(),
        );
        match diagnostic.level() {
            DiagnosticLevel::Error => error_count += 1,
            DiagnosticLevel::Warning => warning_count += 1,
            DiagnosticLevel::Info => {}
        }
    }

    let failed = error_count > 0;

    if error_count > 0 || warning_count > 0 {
        println!();
        if failed {
            println!("{} with:", "FAILED".red());
        } else {
            println!("{} with:", "PASSED".green());
        }
        if error_count > 0 {
            println!("{error_count:>4} {}", "ERROR".red());
        }

        if warning_count > 0 {
            println!("{warning_count:>4} {}", "WARNING".yellow());
        }
    }
}

/// Render the project's diagnostics as a JSON array.
#[cfg(feature = "compiler")]
pub fn diagnostics_json(db: &Db) -> json::JsonValue {
    let diagnostics = match check_db(db) {
        Ok(diags) => diags,
        Err(diags) => diags,
    };
    let mut array = json::JsonValue::new_array();
    for diagnostic in diagnostics.iter() {
        let mut entry = json::object::Object::new();
        let level = match diagnostic.level() {
            DiagnosticLevel::Error => "error",
            DiagnosticLevel::Warning => "warning",
            DiagnosticLevel::Info => "info",
        };
        entry.insert("level", level.into());
        entry.insert("region", region_string(db, diagnostic.region()).into());
        entry.insert("message", diagnostic.message().to_string().into());
        array.push(json::JsonValue::Object(entry)).unwrap();
    }
    array
}

// ---------------------------------------------------------------------------
// Git workspace setup
// ---------------------------------------------------------------------------

/// Whether `git` can be executed via the process `$PATH`.
pub fn git_is_executable() -> bool {
    std::process::Command::new("git")
        .arg("--version")
        .output()
        .is_ok()
}

/// Whether any ancestor of `start` already contains a `.git` directory.
/// This deliberately does not inspect `start` itself: callers pass the
/// parent directory of the project directory they are about to create.
pub fn has_git_ancestor(start: &Path) -> bool {
    let mut dir = Some(start.to_path_buf());
    while let Some(ancestor) = dir {
        if ancestor.join(".git").exists() {
            return true;
        }
        dir = ancestor.parent().map(|parent| parent.to_path_buf());
    }
    false
}

// ---------------------------------------------------------------------------
// Build directory
// ---------------------------------------------------------------------------

/// Mirror the project's `ext/` directory (if any) into `build/ext/`.
///
/// `ext mod` bodies live outside Virdant as plain Verilog under `ext/`,
/// so a build directory holding only emitted Verilog cannot synthesize
/// or simulate a design that instantiates one.  Mirroring `ext/` into
/// the build directory puts the external sources next to the emitted
/// Verilog, where the `.sv` globbers used by yosys and iverilog pick
/// them up, and keeps data files (e.g. `$readmemh` images) reachable
/// at their original `ext/...` relative paths once cwd moves into
/// `build/`.
pub fn copy_ext_dir(builddir: &Path) {
    let Some(projectdir) = builddir.parent() else { return };
    let extdir = projectdir.join("ext");
    if !extdir.is_dir() {
        return;
    }
    // Start from a clean slate so ext files removed since the last
    // build do not linger in the mirror.
    let target = builddir.join("ext");
    if target.exists() {
        std::fs::remove_dir_all(&target).unwrap();
    }
    if let Err(err) = copy_tree(&extdir, &target) {
        eprintln!("Could not copy {} to {}: {err}", extdir.display(), target.display());
        std::process::exit(1);
    }
    println!("Copied {} to {}", extdir.display(), target.display());
}

pub fn copy_tree(source: &Path, target: &Path) -> std::io::Result<()> {
    std::fs::create_dir_all(target)?;
    for entry in std::fs::read_dir(source)? {
        let entry = entry?;
        let path = entry.path();
        let dest = target.join(entry.file_name());
        if path.is_dir() {
            copy_tree(&path, &dest)?;
        } else {
            std::fs::copy(&path, &dest)?;
        }
    }
    Ok(())
}

/// Collect all `.sv` files under `dir`, recursively, sorted.
pub fn glob_sv_files(dir: &Path) -> Vec<PathBuf> {
    let mut sources = vec![];
    collect_sv_files(dir, &mut sources);
    sources.sort();
    sources
}

fn collect_sv_files(dir: &Path, sources: &mut Vec<PathBuf>) {
    for entry in std::fs::read_dir(dir).unwrap() {
        let path = std::fs::canonicalize(entry.unwrap().path()).unwrap();
        if path.is_dir() {
            collect_sv_files(&path, sources);
        } else if path.extension().is_some_and(|ext| ext == "sv") {
            sources.push(path);
        }
    }
}

// ---------------------------------------------------------------------------
// Shared match-arm helpers (clap value extraction)
// ---------------------------------------------------------------------------

pub fn matches_string(matches: &ArgMatches, id: &str) -> String {
    matches.get_one::<String>(id).cloned().unwrap()
}

pub fn matches_path(matches: &ArgMatches, id: &str) -> PathBuf {
    matches.get_one::<PathBuf>(id).cloned().unwrap()
}

pub fn matches_opt_string(matches: &ArgMatches, id: &str) -> Option<String> {
    matches.get_one::<String>(id).cloned()
}

pub fn matches_opt_path(matches: &ArgMatches, id: &str) -> Option<PathBuf> {
    matches.get_one::<PathBuf>(id).cloned()
}

pub fn matches_flag(matches: &ArgMatches, id: &str) -> bool {
    matches.get_flag(id)
}

// ---------------------------------------------------------------------------
