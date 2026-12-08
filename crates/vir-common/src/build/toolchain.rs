//! FPGA toolchain dispatch and runners.  `toolchain_for` is keyed on
//! the platform's `@fpga` family string and is the *only* family check
//! in the codebase: platforms are unvalidated data, so an unknown
//! family simply fails here when a build is attempted.

use std::path::{Path, PathBuf};
use std::process::Stdio;

use bstr::{BStr, BString, ByteSlice};

#[derive(Debug, Clone, Copy)]
pub enum Toolchain {
    Ice40,
    Xilinx,
}

impl Toolchain {
    /// Whether the toolchain supports memory initialization: BRAM
    /// contents loaded from an `initial` block, encoded into the
    /// bitstream.  iCE40 block RAMs load their contents during
    /// configuration; so do Xilinx BRAMs.  A family that cannot
    /// (an FPGA whose memories are not initialized at configuration
    /// time) rejects image memories with write sites here — a
    /// late-binding check, since the family is only known when a
    /// build is attempted.
    pub fn supports_memory_init(self) -> bool {
        match self {
            Toolchain::Ice40 => true,
            Toolchain::Xilinx => true,
        }
    }
}

pub fn toolchain_for(fpga: &str) -> Option<Toolchain> {
    match fpga {
        "ice40" => Some(Toolchain::Ice40),
        "xilinx" => Some(Toolchain::Xilinx),
        _ => None,
    }
}

/// Options governing the place-and-route step.
///
/// The simulated-annealing placer is stochastic: the same netlist can
/// close timing on one seed and miss on another.
/// With `tries > 1`, nextpnr runs up to `tries` times, varying `--seed`
/// from `seed` upward (`seed`, `seed + 1`, ...), and the first attempt
/// that closes wins.  `allow_timing_failure` passes `--timing-allow-fail`
/// so a timing miss no longer fails the run — which makes the first
/// attempt succeed, so `tries` then only matters for hard placement
/// failures (overutilization and the like).
/// `extra_args` are the optional `[pnr.nextpnr]` args from
/// `virdant.toml`; they are placed *before* every flag Virdant controls
/// (including `--seed`), so Virdant's own args win any conflict.
#[derive(Debug, Clone)]
pub struct PnrOptions {
    pub tries: u32,
    pub seed: u32,
    pub allow_timing_failure: bool,
    pub extra_args: Vec<String>,
}

impl Default for PnrOptions {
    fn default() -> Self {
        PnrOptions { tries: 1, seed: 1, allow_timing_failure: false, extra_args: vec![] }
    }
}

/// Extra yosys customization from `[synth.yosys]` in `virdant.toml`.
///
/// By default synthesis runs the generated script `read_verilog ...;`
/// `synth_<family> ...` (written to `build/script.ys`).  `pre`/`post`
/// insert extra yosys commands around the built-in synth command and
/// `flags` appends extra flags to it.  `script` replaces the generated
/// script entirely, with `{include_dir}`/`{sv_files}`/`{top}`/`{json}`
/// (and ice40's `{device}`) substituted from the build inputs.
#[derive(Debug, Clone, Default)]
pub struct YosysOptions {
    pub flags: Vec<String>,
    pub pre: Vec<String>,
    pub post: Vec<String>,
    pub script: Option<PathBuf>,
}

impl YosysOptions {
    /// Whether anything is configured at all: when false, the
    /// generated script is exactly what it was before `[synth.yosys]`
    /// existed.
    pub fn is_empty(&self) -> bool {
        self.flags.is_empty() && self.pre.is_empty() && self.post.is_empty() && self.script.is_none()
    }
}

/// Extra nextpnr args from `[pnr.nextpnr]` in `virdant.toml`.
/// `args` applies to every family; the per-family tables
/// (`[pnr.nextpnr.ice40]` / `[pnr.nextpnr.xilinx]`) override it
/// wholesale when present.
#[derive(Debug, Clone, Default)]
pub struct NextpnrOptions {
    pub args: Vec<String>,
    pub ice40: Option<Vec<String>>,
    pub xilinx: Option<Vec<String>>,
}

impl NextpnrOptions {
    pub fn is_empty(&self) -> bool {
        self.args.is_empty() && self.ice40.is_none() && self.xilinx.is_none()
    }

    /// The extra args for `toolchain`: the family-specific list when
    /// present, else the generic list.
    pub fn args_for(&self, toolchain: Toolchain) -> &Vec<String> {
        match toolchain {
            Toolchain::Ice40 => self.ice40.as_ref().unwrap_or(&self.args),
            Toolchain::Xilinx => self.xilinx.as_ref().unwrap_or(&self.args),
        }
    }
}

/// Both optional toolchain-customization tables, as read from
/// `virdant.toml` by `vir_common::read_toolchain_config`.
#[derive(Debug, Clone, Default)]
pub struct ToolchainConfig {
    pub yosys: YosysOptions,
    pub nextpnr: NextpnrOptions,
}

/// Runs synthesis, place-and-route, and bitstream packing for the
/// given toolchain.  `part` is the platform's `@part` value, if any.
/// `opts` governs the place-and-route step (seed retries and
/// `--timing-allow-fail`; see `PnrOptions`).
pub fn run_toolchain(
    builddir: &Path,
    project: &str,
    top: &str,
    part: Option<&BString>,
    freq_mhz: Option<f64>,
    toolchain: Toolchain,
    backend: &str,
    yosys: &YosysOptions,
    opts: PnrOptions,
) -> Result<(), String> {
    match toolchain {
        Toolchain::Ice40 => {
            synth_ice40(builddir, project, top, part, backend, yosys)?;
            pnr_ice40(builddir, project, top, part, freq_mhz, opts)?;
            pack_ice40(builddir, project)
        }
        // `--freq` for nextpnr-xilinx is a separate follow-up; the
        // Xilinx runner is left untouched until then.
        Toolchain::Xilinx => {
            synth_xilinx(builddir, project, top, backend, yosys)?;
            pnr_xilinx(builddir, project, part, opts)?;
            pack_xilinx(builddir, project, part)
        }
    }
}

/// Runs only place-and-route and bitstream packing, reusing the
/// netlist a previous synthesis left at `<builddir>/<project>.json`.
/// This is the entry point for `vir pnr`, which re-runs PnR over an
/// existing synthesis (e.g. to try more placer seeds after a timing
/// failure) without paying for yosys again.
pub fn run_pnr(
    builddir: &Path,
    project: &str,
    top: &str,
    part: Option<&BString>,
    freq_mhz: Option<f64>,
    toolchain: Toolchain,
    opts: PnrOptions,
) -> Result<(), String> {
    let project_json = builddir.join(format!("{project}.json"));
    if !project_json.exists() {
        return Err(format!(
            "no synthesized design at {} (run `vir bitstream` first)",
            project_json.to_string_lossy(),
        ));
    }
    match toolchain {
        Toolchain::Ice40 => {
            pnr_ice40(builddir, project, top, part, freq_mhz, opts)?;
            pack_ice40(builddir, project)
        }
        Toolchain::Xilinx => {
            pnr_xilinx(builddir, project, part, opts)?;
            pack_xilinx(builddir, project, part)
        }
    }
}

/// Runs only synthesis (yosys), writing the netlist to
/// `<builddir>/<project>.json`.  This is the entry point for
/// `vir synth`, the counterpart of `run_pnr` for `vir pnr`: together
/// the two decompose `run_toolchain` into independently-runnable
/// steps, so a netlist synthesized once can be placed-and-routed
/// repeatedly (e.g. over several placer seeds) without re-running
/// yosys.
pub fn run_synth(
    builddir: &Path,
    project: &str,
    top: &str,
    part: Option<&BString>,
    toolchain: Toolchain,
    backend: &str,
    yosys: &YosysOptions,
) -> Result<(), String> {
    match toolchain {
        Toolchain::Ice40 => synth_ice40(builddir, project, top, part, backend, yosys),
        Toolchain::Xilinx => synth_xilinx(builddir, project, top, backend, yosys),
    }
}

/// The directory per-seed attempt outputs live in:
/// `<builddir>/nextpnr/`.
fn attempts_dir(builddir: &Path) -> Result<PathBuf, String> {
    let dir = builddir.join("nextpnr");
    std::fs::create_dir_all(&dir)
        .map_err(|err| format!("could not create {}: {err}", dir.to_string_lossy()))?;
    Ok(dir)
}

/// Copies a winning attempt's output to the canonical location the
/// pack step (and any other consumer) expects.
fn copy_attempt(source: &Path, target: &Path) -> Result<(), String> {
    std::fs::copy(source, target).map_err(|err| {
        format!(
            "could not copy {} to {}: {err}",
            source.to_string_lossy(),
            target.to_string_lossy(),
        )
    })?;
    Ok(())
}

/// Flashes the built bitstream with the given programmer, e.g. `iceprog`
/// (iCEstick) or `icesprog` (iceSUGAR).  The caller selects the
/// programmer from the resolved platform.
pub fn flash_bitstream(
    cwd: &Path,
    project: &str,
    tool: &str,
    tool_args: &[&str],
) -> Result<(), String> {
    let builddir = cwd.join("build");
    let project_bin = builddir.join(format!("{project}.bin"));

    let output = std::process::Command::new(tool)
        .args(tool_args)
        .arg(&project_bin)
        .output();
    let output = match output {
        Ok(output) => output,
        Err(err) => return Err(format!("could not run '{tool}': {err}")),
    };
    if !output.status.success() {
        // dfu-util reports failure when the device reboots into the freshly
        // downloaded bitstream before its final status poll: reaching that
        // poll means every byte was sent, and a Fomu drops off USB the moment
        // the new bitstream boots.  That is evidence of success, not failure,
        // so treat it as done.  Every other error path still fails below.
        let diagnostics = BStr::new(&output.stderr).to_str_lossy().into_owned();
        if diagnostics.contains("unable to read DFU status after completion") {
            eprintln!("{diagnostics}");
            println!("Uploaded {}", project_bin.to_string_lossy());
            return Ok(());
        }
        eprintln!("{tool} failed");
        eprintln!("{}", BStr::new(&output.stderr));
        return Err(format!("{tool} failed"));
    }
    println!("Uploaded {}", project_bin.to_string_lossy());
    Ok(())
}

/// Assembles the yosys script run by `synth_ice40`/`synth_xilinx`.
///
/// Without a `[synth.yosys] script` override, the script is one line
/// per command:
///
/// ```text
/// read_rtlil <include_dir>/design.il     (rtlil backend only)
/// read_verilog -I <include_dir> <sv_files>
/// <pre commands>
/// <synth_command>   (includes any extra flags)
/// <post commands>
/// ```
///
/// The read line depends on the code-generation backend that produced
/// the build directory: the `verilog` backend reads the emitted
/// `*.sv` files, while the `rtlil` backend reads its single
/// `design.il` first and then any ext-module Verilog under `ext/`
/// (which the `{sv_files}` glob still finds, since the rtlil backend
/// writes no `*.sv` of its own).
///
/// With an override, the named script file is read and used verbatim
/// after substituting the placeholders `{include_dir}`, `{sv_files}`,
/// `{top}`, `{json}`, and (ice40 only) `{device}`.  `{sv_files}` lists
/// the Verilog files the built-in flow would read — under the rtlil
/// backend that is just the ext-module Verilog, and the override's
/// script is responsible for reading `design.il` itself.
fn build_yosys_script(
    include_dir: &Path,
    sv_files: &[PathBuf],
    top: &str,
    project_json: &Path,
    synth_command: &str,
    backend: &str,
    yosys: &YosysOptions,
    device: Option<&str>,
) -> Result<String, String> {
    if let Some(script) = &yosys.script {
        let content = std::fs::read_to_string(script).map_err(|err| {
            format!(
                "could not read [synth.yosys] script {}: {err}",
                script.to_string_lossy(),
            )
        })?;
        let sv_list: Vec<String> = sv_files
            .iter()
            .map(|p| p.to_string_lossy().into_owned())
            .collect();
        let substituted = content
            .replace("{include_dir}", &include_dir.to_string_lossy())
            .replace("{sv_files}", &sv_list.join(" "))
            .replace("{top}", top)
            .replace("{json}", &project_json.to_string_lossy());
        return match device {
            Some(device) => Ok(substituted.replace("{device}", device)),
            None if substituted.contains("{device}") => Err(
                "the {device} placeholder in a [synth.yosys] script is only defined for ice40"
                    .to_string(),
            ),
            None => Ok(substituted),
        };
    }
    let sv_list: Vec<String> = sv_files
        .iter()
        .map(|p| p.to_string_lossy().into_owned())
        .collect();
    let mut lines = vec![];
    if backend == "rtlil" {
        // The rtlil backend's output, read before any ext-module
        // Verilog (yosys resolves instance targets later, in
        // `hierarchy`, so the order is not load-bearing — but the
        // design comes first, matching how it is built).
        lines.push(format!(
            "read_rtlil {}",
            include_dir.join("design.il").to_string_lossy(),
        ));
    }
    if !sv_list.is_empty() {
        lines.push(format!(
            "read_verilog -I {} {}",
            include_dir.to_string_lossy(),
            sv_list.join(" "),
        ));
    }
    lines.extend(yosys.pre.iter().cloned());
    lines.push(synth_command.to_string());
    lines.extend(yosys.post.iter().cloned());
    Ok(lines.join("\n"))
}

/// Runs yosys on the given script contents, which are written to
/// `<builddir>/script.ys` (left behind for inspection, next to the
/// `yosys.log` it produces).
fn run_yosys(builddir: &Path, script_content: &str) -> Result<(), String> {
    let script_path = builddir.join("script.ys");
    std::fs::write(&script_path, script_content).unwrap();

    let yosys_log = builddir.join("yosys.log");
    let output = std::process::Command::new("yosys")
        .arg("-l").arg(&yosys_log)
        .arg(&script_path)
        .output()
        .unwrap();
    if !output.status.success() {
        eprintln!("{}", BStr::new(&output.stderr));
        return Err("yosys failed".to_string());
    }
    println!("{}", BStr::new(&output.stdout));
    println!("yosys OK");
    Ok(())
}

/// Synthesis for ice40: yosys `synth_ice40`, writing
/// `<builddir>/<project>.json`.  The abc9 `-device` family (`hx`/`lp`/
/// `u`) is derived from the platform's `@part` chip so the abc9 timing
/// model matches the part being targeted.
fn synth_ice40(
    builddir: &Path,
    project: &str,
    top: &str,
    part: Option<&BString>,
    backend: &str,
    yosys: &YosysOptions,
) -> Result<(), String> {
    let builddir = builddir.to_path_buf();
    let device = abc9_device(part)?;

    let sv_files = glob_sv_files(&builddir);
    let project_json = builddir.join(format!("{project}.json"));
    let mut synth_command = format!(
        "synth_ice40 -device {device} -top {top} -json {}",
        project_json.to_string_lossy(),
    );
    if !yosys.flags.is_empty() {
        synth_command.push(' ');
        synth_command.push_str(&yosys.flags.join(" "));
    }
    let script_content = build_yosys_script(
        &builddir,
        &sv_files,
        top,
        &project_json,
        &synth_command,
        backend,
        yosys,
        Some(device),
    )?;
    run_yosys(&builddir, &script_content)
}

/// Warns when `[pnr.nextpnr]` extra args try to set `--seed`: the
/// controlled `--seed` flag is always appended after the extra args
/// (nextpnr takes the last occurrence), so the extra value is dead —
/// point the user at the CLI flag that does work.
fn warn_seed_override(extra_args: &[String]) {
    if extra_args
        .iter()
        .any(|arg| arg == "--seed" || arg.starts_with("--seed="))
    {
        eprintln!(
            "Warning: ignoring --seed in [pnr.nextpnr] extra args; \
             Virdant's own --seed (CLI) always wins.  Use `vir pnr --seed` instead",
        );
    }
}

/// Place-and-route for ice40: nextpnr-ice40, run `opts.tries` times
/// with `--seed` values `opts.seed .. opts.seed + opts.tries - 1`.
/// Each attempt's placement is kept as
/// `<builddir>/nextpnr/<project>.<seed>.asc` (failed attempts included,
/// for inspection); the first successful attempt's .asc is copied to
/// `<builddir>/<project>.asc`, where the pack step expects it.
fn pnr_ice40(
    builddir: &Path,
    project: &str,
    top: &str,
    part: Option<&BString>,
    freq_mhz: Option<f64>,
    opts: PnrOptions,
) -> Result<(), String> {
    let builddir = builddir.to_path_buf();
    let chip = chip_flag(part)?;
    let pcf = builddir.join(format!("{project}.pcf"));
    let project_json = builddir.join(format!("{project}.json"));
    let project_asc = builddir.join(format!("{project}.asc"));
    let attempts = attempts_dir(&builddir)?;
    warn_seed_override(&opts.extra_args);

    for attempt in 0..opts.tries {
        let seed = opts.seed + attempt;
        let asc = attempts.join(format!("{project}.{seed}.asc"));
        println!("nextpnr-ice40: attempt {}/{}, seed {seed}", attempt + 1, opts.tries);

        let mut command = std::process::Command::new("nextpnr-ice40");
        command
            // Extra args first: every flag below is controlled by
            // Virdant (including --seed) and must win any conflict.
            .args(&opts.extra_args)
            .arg(format!("--{chip}"))
            .arg("--top").arg(top)
            .arg("--json").arg(&project_json)
            .arg("--pcf").arg(&pcf)
            .arg("--asc").arg(&asc)
            .arg("--package").arg(package_str(part))
            // nextpnr's default seed is 1, so an explicit `--seed 1`
            // reproduces the pre-retry behavior exactly.
            .arg("--seed").arg(format!("{seed}"));
        if let Some(mhz) = freq_mhz {
            command.arg("--freq").arg(format!("{mhz}"));
        }
        if opts.allow_timing_failure {
            command.arg("--timing-allow-fail");
        }
        // nextpnr writes its progress (including the Fmax summary) to
        // stderr, so capturing it would hide everything during a successful
        // build.  Inherit the terminal's stdio instead, so the output
        // streams live the way yosys's does; the exit status is all the
        // success/failure signal we need.
        let status = command
            .stdout(Stdio::inherit())
            .stderr(Stdio::inherit())
            .status()
            .unwrap();
        if status.success() {
            copy_attempt(&asc, &project_asc)?;
            println!("nextpnr-ice40 OK (seed {seed})");
            return Ok(());
        }
        eprintln!(
            "nextpnr-ice40: attempt {}/{} (seed {seed}) failed",
            attempt + 1,
            opts.tries,
        );
    }

    let last_seed = opts.seed + opts.tries - 1;
    Err(format!(
        "nextpnr-ice40 failed: {}/{} attempt(s) did not close (seeds {}..{}); attempt outputs are in {}",
        opts.tries,
        opts.tries,
        opts.seed,
        last_seed,
        attempts.to_string_lossy(),
    ))
}

/// Bitstream packing for ice40: `icepack`.
fn pack_ice40(builddir: &Path, project: &str) -> Result<(), String> {
    let project_asc = builddir.join(format!("{project}.asc"));
    let project_bin = builddir.join(format!("{project}.bin"));
    let output = std::process::Command::new("icepack")
        .arg("-s")
        .arg(&project_asc)
        .arg(&project_bin)
        .output()
        .unwrap();
    if !output.status.success() {
        eprintln!("{}", BStr::new(&output.stderr));
        return Err("icepack failed".to_string());
    }
    println!("{}", BStr::new(&output.stdout));
    println!("Bitstream written to {}", project_bin.to_string_lossy());

    Ok(())
}

/// Synthesis for Xilinx 7-series: yosys `synth_xilinx`, writing
/// `<builddir>/<project>.json`.
fn synth_xilinx(
    builddir: &Path,
    project: &str,
    top: &str,
    backend: &str,
    yosys: &YosysOptions,
) -> Result<(), String> {
    let builddir = builddir.to_path_buf();

    let sv_files = glob_sv_files(&builddir);
    let project_json = builddir.join(format!("{project}.json"));
    let mut synth_command = format!("synth_xilinx -flatten -abc9 -arch xc7 -top {top}");
    if !yosys.flags.is_empty() {
        synth_command.push(' ');
        synth_command.push_str(&yosys.flags.join(" "));
    }
    let script_content = build_yosys_script(
        &builddir,
        &sv_files,
        top,
        &project_json,
        // The Xilinx flow writes the netlist with an explicit
        // write_json at the end, after any [synth.yosys] post commands.
        &format!("{synth_command}; write_json {}", project_json.to_string_lossy()),
        backend,
        yosys,
        None,
    )?;
    run_yosys(&builddir, &script_content)
}

/// Place-and-route for Xilinx 7-series: nextpnr-xilinx, run
/// `opts.tries` times with `--seed` values
/// `opts.seed .. opts.seed + opts.tries - 1`.  Each attempt's FASM is
/// kept as `<builddir>/nextpnr/<project>.<seed>.fasm` (failed attempts
/// included, for inspection); the first successful attempt's FASM is
/// copied to `<builddir>/<project>.fasm`, where the pack step expects
/// it.
fn pnr_xilinx(
    builddir: &Path,
    project: &str,
    part: Option<&BString>,
    opts: PnrOptions,
) -> Result<(), String> {
    let builddir = builddir.to_path_buf();
    let part = xilinx_part(part)?;

    // Fail fast on the chipdb before running anything.
    let chipdb = chipdb_path(&part)?;

    let xdc = builddir.join(format!("{project}.xdc"));
    let project_json = builddir.join(format!("{project}.json"));
    let project_fasm = builddir.join(format!("{project}.fasm"));
    let attempts = attempts_dir(&builddir)?;
    warn_seed_override(&opts.extra_args);

    for attempt in 0..opts.tries {
        let seed = opts.seed + attempt;
        let fasm = attempts.join(format!("{project}.{seed}.fasm"));
        println!("nextpnr-xilinx: attempt {}/{}, seed {seed}", attempt + 1, opts.tries);

        let output = match std::process::Command::new("nextpnr-xilinx")
            // Extra args first: every flag below is controlled by
            // Virdant (including --seed) and must win any conflict.
            .args(&opts.extra_args)
            .arg("--chipdb").arg(&chipdb)
            .arg("--xdc").arg(&xdc)
            .arg("--json").arg(&project_json)
            .arg("--fasm").arg(&fasm)
            .arg("--seed").arg(format!("{seed}"))
            .args(opts.allow_timing_failure.then_some("--timing-allow-fail"))
            .output()
        {
            Ok(output) => output,
            Err(err) => return Err(format!("could not run 'nextpnr-xilinx': {err}")),
        };
        if output.status.success() {
            println!("{}", BStr::new(&output.stdout));
            copy_attempt(&fasm, &project_fasm)?;
            println!("nextpnr-xilinx OK (seed {seed})");
            return Ok(());
        }
        eprintln!("{}", BStr::new(&output.stderr));
        eprintln!(
            "nextpnr-xilinx: attempt {}/{} (seed {seed}) failed",
            attempt + 1,
            opts.tries,
        );
    }

    let last_seed = opts.seed + opts.tries - 1;
    Err(format!(
        "nextpnr-xilinx failed: {}/{} attempt(s) did not close (seeds {}..{}); attempt outputs are in {}",
        opts.tries,
        opts.tries,
        opts.seed,
        last_seed,
        attempts.to_string_lossy(),
    ))
}

/// Bitstream assembly for Xilinx 7-series: Project X-Ray's frame tools
/// (`fasm2frames`, `xc7frames2bit`).
fn pack_xilinx(builddir: &Path, project: &str, part: Option<&BString>) -> Result<(), String> {
    let part = xilinx_part(part)?;
    let db_root = xray_db_root(&part)?;
    let fasm = builddir.join(format!("{project}.fasm"));

    // Run fasm2frames: the FASM goes to frames on stdout, so the file
    // is the child's stdout and only stderr is captured.
    let frames = builddir.join(format!("{project}.frames"));
    let frames_out = std::fs::File::create(&frames)
        .map_err(|err| format!("could not create {frames:?}: {err}"))?;
    let output = match std::process::Command::new("fasm2frames")
        .arg("--part").arg(&part)
        .arg("--db-root").arg(&db_root)
        .arg(&fasm)
        .stdout(Stdio::from(frames_out))
        .output()
    {
        Ok(output) => output,
        Err(err) => return Err(format!("could not run 'fasm2frames': {err}")),
    };
    if !output.status.success() {
        eprintln!("{}", BStr::new(&output.stderr));
        return Err("fasm2frames failed".to_string());
    }
    println!("fasm2frames OK");

    // Run xc7frames2bit
    let project_bin = builddir.join(format!("{project}.bit"));
    let part_file = db_root.join(&part).join("part.yaml");
    let output = match std::process::Command::new("xc7frames2bit")
        .arg("--part_file").arg(&part_file)
        .arg("--part_name").arg(&part)
        .arg("--frm_file").arg(&frames)
        .arg("--output_file").arg(&project_bin)
        .output()
    {
        Ok(output) => output,
        Err(err) => return Err(format!("could not run 'xc7frames2bit': {err}")),
    };
    if !output.status.success() {
        eprintln!("{}", BStr::new(&output.stderr));
        return Err("xc7frames2bit failed".to_string());
    }
    println!("{}", BStr::new(&output.stdout));
    println!("Bitstream written to {}", project_bin.to_string_lossy());

    Ok(())
}

/// The Xilinx `@part` string (`xc7a35tcsg324-1`), which nextpnr-xilinx
/// (chipdb) and the frame tools all need.
fn xilinx_part(part: Option<&BString>) -> Result<String, String> {
    match part {
        Some(part) => Ok(part.to_str_lossy().into_owned()),
        None => Err(
            "Platform is missing @part (nextpnr-xilinx needs a part string like xc7a35tcsg324-1)"
                .to_string(),
        ),
    }
}

/// The prjxray database root for a 7-series part: `PRJXRAY_DB_DIR`
/// plus the part's family directory (`"xc7a35tcsg324-1"` ->
/// `<db>/artix7`).  Requires the part's `part.yaml` to exist there,
/// since both frame tools need it.
fn xray_db_root(part: &str) -> Result<std::path::PathBuf, String> {
    let db = std::env::var("PRJXRAY_DB_DIR").map_err(|_| {
        "PRJXRAY_DB_DIR is not set (point it at the Project X-Ray database root, \
         e.g. as the openXC7 toolchain's export.sh does)"
            .to_string()
    })?;
    let family = xray_family(part)?;
    let part_file = PathBuf::from(&db).join(family).join(part).join("part.yaml");
    if !part_file.exists() {
        return Err(format!(
            "PRJXRAY_DB_DIR ({db:?}) has no {family}/{part}/part.yaml (is it a Project X-Ray database root?)"
        ));
    }
    Ok(PathBuf::from(&db).join(family))
}

/// The prjxray database family directory for a 7-series part
/// (`"xc7a35tcsg324-1"` -> `"artix7"`).
fn xray_family(part: &str) -> Result<&'static str, String> {
    if part.starts_with("xc7a") {
        Ok("artix7")
    } else if part.starts_with("xc7k") {
        Ok("kintex7")
    } else if part.starts_with("xc7s") {
        Ok("spartan7")
    } else if part.starts_with("xc7z") {
        Ok("zynq7")
    } else {
        Err(format!(
            "Unknown 7-series part '{part}' (expected an xc7a/xc7k/xc7s/xc7z part)"
        ))
    }
}

/// The part string minus its trailing speed grade, as nextpnr-xilinx
/// chipdb files are named (`"xc7a35tcsg324-1"` -> `"xc7a35tcsg324"`).
fn chipdb_name(part: &str) -> String {
    let Some((head, tail)) = part.rsplit_once('-') else {
        return part.to_string();
    };
    let tail = tail.strip_suffix('L').unwrap_or(tail);
    if !tail.is_empty() && tail.chars().all(|c| c.is_ascii_digit()) {
        head.to_string()
    } else {
        part.to_string()
    }
}

/// The chipdb file nextpnr-xilinx `--chipdb` wants: the part with the
/// speed-grade suffix stripped, resolved against `NEXTPNR_CHIPDB_DIR`.
/// Both plain (`xc7a35tcsg324.bin`) and `chipdb-` prefixed file names
/// are accepted, matching the chipdb layouts in the wild.
fn chipdb_path(part: &str) -> Result<PathBuf, String> {
    let die_package = chipdb_name(part);
    let dir = std::env::var("NEXTPNR_CHIPDB_DIR").map_err(|_| {
        "NEXTPNR_CHIPDB_DIR is not set (point it at a directory of nextpnr-xilinx \
         chip databases, e.g. one containing xc7a35tcsg324.bin)"
            .to_string()
    })?;
    let dir = PathBuf::from(dir);
    for name in [format!("{die_package}.bin"), format!("chipdb-{die_package}.bin")] {
        let path = dir.join(&name);
        if path.exists() {
            return Ok(path);
        }
    }
    Err(format!(
        "No chipdb for part '{part}' in {dir:?} (expected {die_package}.bin; generate it \
         with nextpnr-xilinx's xilinx_gen.py, or point NEXTPNR_CHIPDB_DIR at the installed \
         chip databases)"
    ))
}

/// The nextpnr `--package` value: the trailing component of `@part`
/// (`"up5k-sg48"` -> `"sg48"`), defaulting to `"sg48"` when absent.
fn package_str(part: Option<&BString>) -> String {
    match part {
        Some(part) => part.to_str_lossy()
            .rsplit('-')
            .next()
            .unwrap_or("sg48")
            .to_string(),
        None => "sg48".to_string(),
    }
}

/// The ice40 chip identifiers nextpnr-ice40 accepts as a `--<chip>`
/// flag (e.g. `--up5k`, `--hx1k`).
const ICE40_CHIPS: &[&str] = &[
    "lp384", "lp1k", "lp4k", "lp8k",
    "hx1k", "hx4k", "hx8k",
    "up3k", "up5k",
    "u1k", "u2k", "u4k",
];

/// The nextpnr `--<chip>` flag name (without the leading `--`),
/// derived from the leading component of `@part`
/// (`"hx1k-tq144"` -> `"hx1k"`), defaulting to `"up5k"` when `@part`
/// is absent. Errors if the leading component is not a chip nextpnr
/// knows about.
fn chip_flag(part: Option<&BString>) -> Result<String, String> {
    let chip = match part {
        Some(part) => part.to_str_lossy()
            .split('-')
            .next()
            .unwrap_or("up5k")
            .to_string(),
        None => "up5k".to_string(),
    };
    if ICE40_CHIPS.contains(&chip.as_str()) {
        Ok(chip)
    } else {
        Err(format!(
            "Unknown ice40 chip '{chip}' in @part (expected one of: {})",
            ICE40_CHIPS.join(", "),
        ))
    }
}

/// The abc9 `-device` family (`hx`/`lp`/`u`) yosys `synth_ice40`
/// optimizes timing for, derived from the `@part` chip the same way
/// `chip_flag` does (including its `up5k` default when `@part` is
/// absent).
fn abc9_device(part: Option<&BString>) -> Result<&'static str, String> {
    match chip_flag(part)? {
        chip if chip.starts_with("hx") => Ok("hx"),
        chip if chip.starts_with("lp") => Ok("lp"),
        _ => Ok("u"),
    }
}

fn glob_sv_files(dir: &Path) -> Vec<std::path::PathBuf> {
    let mut sources: Vec<std::path::PathBuf> = vec![];
    collect_sv_files(dir, &mut sources);
    sources.sort();
    sources
}

fn collect_sv_files(dir: &Path, sources: &mut Vec<std::path::PathBuf>) {
    for entry in std::fs::read_dir(dir).unwrap() {
        let path = std::fs::canonicalize(entry.unwrap().path()).unwrap();
        if path.is_dir() {
            collect_sv_files(&path, sources);
        } else if path.extension().is_some_and(|ext| ext == "sv") {
            sources.push(path);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ice40_dispatches() {
        assert!(matches!(toolchain_for("ice40"), Some(Toolchain::Ice40)));
    }

    #[test]
    fn xilinx_dispatches() {
        assert!(matches!(toolchain_for("xilinx"), Some(Toolchain::Xilinx)));
    }

    #[test]
    fn unknown_family_rejected() {
        for fpga in ["ecp5", "nexus", "gowin", ""] {
            assert!(toolchain_for(fpga).is_none(), "{fpga} should not dispatch");
        }
    }

    #[test]
    fn chipdb_name_strips_speed_grade() {
        assert_eq!(chipdb_name("xc7a35tcsg324-1"), "xc7a35tcsg324");
        assert_eq!(chipdb_name("xc7a100tcsg324-1"), "xc7a100tcsg324");
        assert_eq!(chipdb_name("xc7k325tffg900-2"), "xc7k325tffg900");
        assert_eq!(chipdb_name("xc7a35tcsg324"), "xc7a35tcsg324");
        assert_eq!(chipdb_name("xc7a35tcsg324-1L"), "xc7a35tcsg324");
    }

    #[test]
    fn xray_family_directories() {
        assert_eq!(xray_family("xc7a35tcsg324-1").unwrap(), "artix7");
        assert_eq!(xray_family("xc7a100tcsg324-1").unwrap(), "artix7");
        assert_eq!(xray_family("xc7k325tffg900-2").unwrap(), "kintex7");
        assert_eq!(xray_family("xc7s50csg324-1").unwrap(), "spartan7");
        assert_eq!(xray_family("xc7z020clg484-1").unwrap(), "zynq7");
        assert!(xray_family("xc6slx16csg324").is_err());
    }

    #[test]
    fn xilinx_part_required() {
        let opts = PnrOptions::default();
        assert!(pnr_xilinx(Path::new("/nonexistent"), "arty", None, opts).is_err());
        assert!(pack_xilinx(Path::new("/nonexistent"), "arty", None).is_err());
    }

    #[test]
    fn package_extraction() {
        let up5k = BString::from("up5k-sg48".as_bytes());
        assert_eq!(package_str(Some(&up5k)), "sg48");
        let plain = BString::from("sg48".as_bytes());
        assert_eq!(package_str(Some(&plain)), "sg48");
        assert_eq!(package_str(None), "sg48");
    }

    #[test]
    fn chip_flag_extraction() {
        let up5k = BString::from("up5k-sg48".as_bytes());
        assert_eq!(chip_flag(Some(&up5k)).unwrap(), "up5k");
        let hx1k = BString::from("hx1k-tq144".as_bytes());
        assert_eq!(chip_flag(Some(&hx1k)).unwrap(), "hx1k");
        assert_eq!(chip_flag(None).unwrap(), "up5k");
    }

    #[test]
    fn chip_flag_rejects_unknown_chip() {
        let bogus = BString::from("notachip-sg48".as_bytes());
        assert!(chip_flag(Some(&bogus)).is_err());
    }
}
