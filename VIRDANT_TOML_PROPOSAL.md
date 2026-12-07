# Proposal: a broader redesign of `virdant.toml`

Status: draft
Target: v0.5.0 (the manifest is user-facing; schema changes should land with,
or before, the next release that adds new sections)

## 1. Where we are today

`virdant.toml` is currently minimal, and parsed *ad hoc*: every consumer
opens the file with `toml::Value` and fishes out whatever keys it needs.

Keys actually read today (ground truth: `crates/vir-common/src/lib.rs`):

| Key              | Read by                                   | Notes |
|------------------|-------------------------------------------|-------|
| `[project] name` | `vir new`, `vir run` (icarous), flows     | legacy alias `[package] name` still accepted |
| `[prog] top`     | `vir check`/`build`/`run`/`doc`/flows     | the only key ever read from `[prog]` |
| `[virt] baud`    | `vir run`/`vir poke`                      | CLI `--baud` wins |

Conventions that live *outside* the manifest but behave like configuration:

| Path                    | Meaning                                        | Hardcoded in |
|-------------------------|------------------------------------------------|--------------|
| `src/`                  | source directory; one package per `.vir` file  | `project_db` (no override) |
| `ext/`                  | Verilog bodies for `ext mod`s + data files     | `copy_ext_dir` (no override) |
| `build/`                | all build artifacts                            | callers (no override) |
| `tests/*/test.toml`     | virtue test definitions (separate format)      | `virtue/discovery.rs` |
| memory `@image` paths   | resolved relative to the project root          | `db.set_project_root` |

And nothing at all exists for the external-toolchain stages: `vir synth`
hardcodes the yosys script (`build/script.ys`), `vir pnr` hardcodes the
nextpnr argument list.

### Problems

1. **No single schema.** Three independent `read_*_from` functions, each
   silently tolerant of malformed input. A typo (`[proh] top = ...`) is
   diagnosed nowhere; `[project] name` and `[prog] top` are read by
   different functions with different error styles.
2. **Unknown keys are invisible.** Nothing warns about `[prog] baud` or a
   misspelled section, so mistakes surface as confusing downstream behavior.
3. **Conventions can't be opted out of.** A project that wants sources in
   `rtl/`, or artifacts in `out/`, has no lever.
4. **No toolchain surface.** The synth/pnr stages are black boxes; users
   work around them with wrapper scripts. (Sketched separately below; this
   proposal folds that sketch in.)
5. **Legacy alias creep.** `[package]` compat is inline in one reader;
   deprecation policy ("warn once, when?") is implicit.

## 2. Goals and non-goals

**Goals**

- One typed schema, parsed once, shared by every command (`vir-common`).
- Strict-but-friendly validation: unknown keys are an *error* listing the
  nearest known key ("did you mean `top`?").
- A surface for the whole flow: sources, simulation, synthesis, PnR.
- Backward compatibility: every existing `virdant.toml` keeps working
  unchanged, with warnings only where semantics changed.

**Non-goals**

- Per-target multi-project workspaces (one manifest, many builds). The
  `[prog] top` model — one program per project — stays. Multi-target can be
  revisited later on top of profiles (§4.7).
- Replacing `tests/*/test.toml`. Virtue tests are per-directory and have a
  different lifecycle; folding them into the project manifest would couple
  unrelated things. Out of scope.
- Lockfiles / dependency pinning. Packages are source directories today;
  if external packages arrive, they get their own proposal.

## 3. Parsing strategy

Replace the scattered readers with one struct in `vir-common`:

```rust
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Manifest {
    pub project: Project,
    #[serde(default)]
    pub prog: Option<Prog>,
    #[serde(default)]
    pub virt: Option<Virt>,
    #[serde(default)]
    pub paths: Option<Paths>,
    #[serde(default)]
    pub synth: Option<Synth>,
    #[serde(default)]
    pub pnr: Option<Pnr>,
    #[serde(default)]
    pub profile: BTreeMap<String, Profile>, // §4.7
}
```

- Parsed once per invocation, at manifest discovery time; consumers take
  `&Manifest`.
- `deny_unknown_fields` everywhere, with serde's "unknown field, expected
  one of ..." messages surfaced verbatim. This is the single biggest win:
  typos become immediate, local errors.
- All sections except `[project]` are optional; every field inside them is
  optional unless marked otherwise. The manifest stays three lines for the
  common case.
- Errors are reported as `virdant.toml:<context>` with the offending key
  path, never swallowed. "Tolerating a missing key" becomes a typed
  `Option`, not a silent `.ok()`.

### Compatibility policy

- `Virdant.toml` (capitalized): already deprecated, already warned once per
  process. Keep warning; add "auto-rename" hint text. No further work.
- `[package]` as an alias for `[project]`: keep accepted for one release
  cycle *with a deprecation warning*, then reject with "did you mean
  `[project]`?".

## 4. Proposed schema

A fully-populated manifest, for orientation; every table below it is
optional and defaults are given:

```toml
[project]
name = "hello"            # required
# version = "0.1.0"       # optional, informational; shown by `vir version`/doc footer

[prog]
top = "top::Top"          # required for run/build/flows; checked eagerly

[virt]
baud = 115200             # default 115200
# board = "virt"          # default: from the top module's board selection; "virtvga" override

[paths]
src = "src"               # default "src"
ext = "ext"               # default "ext"
build = "build"           # default "build"

[synth.yosys]
flags = ["-relax"]        # appended to the built-in synth_<family> command
pre  = ["hierarchy -check"]
post = ["stat"]
# script = "yosys/custom.ys"   # full override; conflicts with flags/pre/post

[pnr]
args = ["--placer-heap"]  # appended to every nextpnr invocation, all seeds
# [pnr.ice40]  /  [pnr.xilinx]   # family overrides win over generic args

[profile.release]         # §4.7; invoked as `vir bitstream --profile release`
tries = 8
seed = 1
```

### 4.1 `[project]`

- `name` (required, unchanged) — output file names (`build/<name>.json`).
  Validation moves here: must be a valid file-name component
  (`[A-Za-z_][A-Za-z0-9_-]*`), checked at parse time instead of failing
  later in the flows.
- `version` (optional, default `"0.0.0"`). Purely informational for now
  (doc footer, `vir version`). Cheap to add now, annoying to add later.

### 4.2 `[prog]`

- `top` (required for flows, unchanged) — package-qualified or bare moddef
  name; resolution rules unchanged.
- The `[prog]` table gains no other keys today. It exists so future
  program-level knobs (eg, a default board variant) have an obvious home
  and so the "missing `[prog] top`" diagnostic can name the section.

### 4.3 `[virt]`

- `baud` (optional, default 115200) — as today; CLI `--baud` wins.
- `board` (optional) — `"virt"` or `"virtvga"`. Today this is inferred from
  the top module's `for` clause; the override exists for projects that keep
  one source tree and build for either board. When both the manifest and
  the `for` clause disagree, that is an error, not a silent winner.

### 4.4 `[paths]` — naming the conventions

All three keys are optional and default to the current hardcoded values.
They are interpreted relative to the project root (the manifest directory),
and must be relative; an absolute path is an error.

- `src` — source directory. One package per `.vir` file, stems must be
  valid package names (unchanged rule, unchanged error).
- `ext` — external Verilog directory, mirrored into `build/ext`.
- `build` — artifact directory. Everything that writes under `build/`
  (Verilog, `script.ys`, netlists, nextpnr attempts, docs) honors it.

Notes:

- These are *paths*, not features. They exist because tools (CI, editors,
  language servers) need predictable locations, and because "the project is
  whatever directory holds `virdant.toml`" is the only coupling we want.
- `tests/` is deliberately *not* configurable: virtue discovery is defined
  over the repository, not the project, and moving it would break tutorial
  layout. If a real need appears, it becomes its own proposal.

### 4.5 `[synth]` — yosys hooks

From the earlier sketch, made concrete (see §6 for where it lands in code):

```toml
[synth.yosys]
# Extra flags appended to the built-in synthesis command
# (e.g. synth_ice40 -device hx ... <flags>).
flags = ["-relax", "-nobram"]

# Extra yosys commands, in order:
#   pre  — after `read_verilog`, before the synth command
#   post — after the synth command, before the run ends
pre  = ["hierarchy -check", "proc; flatten"]
post = ["stat", "tee -o build/stats.txt stat"]

# Escape hatch: replace the generated script entirely.
# Mutually exclusive with flags/pre/post (parse-time error).
# Placeholders: {include_dir} {sv_files} {top} {json} {device}
# script = "yosys/custom.ys"
```

- All three arrays are lists of strings; multi-command strings (`"proc;
  flatten"`) are passed through verbatim, exactly as in a `.ys` file.
- `script` placeholders keep the override path usable (yosys cannot glob
  the `.sv` files itself); every placeholder must appear or the script is
  rejected — no silent half-substitution.
- The same schema applies to both families (ice40, xilinx); `{device}` is
  only substituted for ice40 and must not appear in a xilinx project.
- Determinism rule: configuration changes the script, therefore changes the
  build. The generated `build/script.ys` always reflects the final script,
  so a build is reproducible from artifacts alone.

### 4.6 `[pnr]` — nextpnr hooks

```toml
[pnr]
args = ["--placer-heap", "--timing-verbose"]

[pnr.ice40]              # wins over [pnr] args when the family matches
args = ["--placer-heap"]
```

- Arguments are appended *after* Virdant's own flags (`--json`, `--pcf`,
  `--seed`, ...), so a user flag can never shadow a flag Virdant depends
  on; conflicts degrade to nextpnr's own duplicate-arg behavior rather
  than breaking the flow silently.
- Applied to every attempt in a `--tries` loop; per-attempt `--seed` stays
  Virdant-controlled.
- Family subtables (`[pnr.ice40]`, `[pnr.xilinx]`) replace the generic
  `args` when present; they may not introduce other keys.

### 4.7 `[profile.<name>]` — flow presets

A repeatable table giving the pnr-stage knobs a home per "build flavor":

```toml
[profile.release]
tries = 8                 # nextpnr attempts; default 1
seed  = 1                 # base seed; default 1
allow-timing-failure = false

[profile.debug]
tries = 1
```

- Consumed by `vir pnr`/`vir bitstream`/`vir upload` via
  `--profile <name>` (default: no profile, CLI flags win over profile
  values, profile values win over built-in defaults). Precedence:
  CLI > profile > defaults.
- This is intentionally the *only* knob set that is CLI-duplicating; the
  three fields are exactly the existing `PnrOptions`, so the mapping is
  trivial and no new semantics are invented.

## 5. Diagnostics

All manifest errors are collected and reported together, before any tool
runs, in one style:

```console
$ vir check
error: virdant.toml: unknown field `baud`, expected one of `top` for key `prog` at line 4
error: virdant.toml: [pnr.ice40] args[1] must be a string
Check failed
```

- Parse errors include line numbers (serde + `toml` give spans; surface
  them).
- A manifest that parses but fails flow preconditions (missing `top` for
  `vir build`) errors at the same point in the flow it does today — no
  behavior change for partial manifests, only for malformed ones.

## 6. Implementation sketch

1. **`vir-common`: new `manifest.rs`** — the serde structs, a
   `Manifest::load(dir) -> Result<Manifest, String>` replacing
   `project_manifest` + the three `read_*_from` functions (kept as thin
   wrappers during migration, then deleted).
2. **Migrate readers** — `vir/src/vir/main.rs` (`plan_bitstream`),
   `vir/src/run/main.rs`, `vir/src/doc/main.rs`, `vir/src/run/virt.rs`
   switch to the shared struct. `plan_bitstream` additionally reads
   `[synth]`/`[pnr]`/`[profile]` into extended `SynthOptions`/`PnrOptions`.
3. **Thread options through the toolchain** — `run_synth`/`run_pnr` and
   `synth_ice40`/`synth_xilinx`/`pnr_ice40`/`pnr_xilinx` take the options;
   the generated `script.ys` gains the pre/post lines and flags; nextpnr
   args are appended after the built-in flags.
4. **Paths** — `project_db`, `copy_ext_dir`, and the builddir callers take
   the configured paths; `db.set_project_root` continues to receive the
   project root (memory `@image` resolution unchanged).
5. **Tests** — extend the existing per-command fixtures: one project with
   every section, one with each failure mode (unknown key, bad type,
   absolute path, `script` + `flags` conflict), plus a `tests/` case
   asserting `build/script.ys` contains the configured lines.

Steps 1–2 land as one commit (pure refactor, no behavior change);
3–4 can follow independently; 5 accompanies each.

## 7. Compatibility and migration

| Today | Proposed | Migration |
|-------|----------|-----------|
| `[project] name` | same | none |
| `[package] name` | deprecated alias | warning now, hard error next cycle |
| `[prog] top` | same | none |
| `[virt] baud` | same | none |
| `Virdant.toml` | deprecated file name | warning (existing behavior) |
| `src/`, `ext/`, `build/` | `[paths]` defaults | none; override is opt-in |
| hardcoded yosys/nextpnr | `[synth]`/`[pnr]`, all optional | none for existing projects |

No existing manifest breaks. The only behavior change is that malformed
manifests (unknown keys, wrong types) now fail fast with a precise message
instead of being silently ignored.

## 8. Open questions

1. **`[virt] board`** — worth the inference-conflict rule, or keep board
   selection purely in the `for` clause until someone needs the override?
2. **Profiles** — is `--profile` worth it now, or defer until a second
   consumer appears? The schema costs nothing to reserve; the CLI flag and
   precedence rules are the actual commitment.
3. **`[project] version`** — add now or wait for a real consumer?
4. **Yosys `flags` vs `pre`/`post` overlap** — is `flags` worth its own
   key given `pre`/`post` can express anything? (Leaning yes: it's the
   90% case and reads better in TOML.)
5. Should `vir new`'s template grow commented-out examples of the new
   sections, or stay minimal?
