//! Core of the incremental query database: the `Db` struct (query
//! cache, revision counter, dirty-cache, call stack, trace) and
//! `Builder` tracking dependencies during a query build, implementing
//! the `get_or_build` memoization loop.

use std::collections::HashMap;

use super::*;

#[derive(Debug)]
pub struct Db {
    pub(super) rev: usize,
    pub(super) map: Mutex<IndexMap<Query, CachedVal>>,
    // Memoizes `is_dirty(query)` results for the current `rev`. Cleared whenever
    // an input changes (set_packages / set_source).
    pub(super) dirty_cache: Mutex<HashMap<Query, bool>>,
    pub(super) call_stack: Mutex<Vec<Query>>,
    pub(super) trace: Mutex<Vec<TraceElement>>,
    /// The project root — the directory holding `virdant.toml` — when
    /// the tools built this `Db` for a project.  Memory image paths
    /// (`@image`/`@image_hex`) resolve against it.
    /// Not a memoized input: the tools set it once, right after
    /// building the `Db`, before any queries run.  `None` for
    /// root-less flows (the LSP fallback, core-internal tests).
    pub(super) project_root: Option<std::path::PathBuf>,
}

#[derive(Debug, Clone)]
pub(super) struct CachedVal {
    pub(super) val: QueryResult,
    pub(super) rev: usize,
    pub(super) deps: Vec<Query>,
    pub(super) duration: std::time::Duration, // How long the query took to build
}

#[derive(Debug)]
pub(super) struct TraceElement {
    pub(super) query: Query,
    pub(super) level: usize,
    pub(super) cached: bool,
    pub(super) location: std::panic::Location<'static>,
}

impl<'d> Builder<'d> {
    pub fn new(db: &'d Db) -> Builder<'d> {
        Builder {
            db,
            deps: IndexSet::new(),
        }
    }

    pub(super) fn get(&mut self, query: Query, location: std::panic::Location<'static>) -> QueryResult {
        self.deps.insert(query.clone());
        let cached_val = self.db.get_or_build(query, location);
        cached_val.val
    }

    pub fn dump(&self) {
        let stack = self.db.call_stack.lock().unwrap();
        eprintln!("=== Db build stack =====================");
        for (i, query) in stack.iter().enumerate() {
            eprintln!("{}{:?}", "    ".repeat(i), query);
        }
        eprintln!("========================================");
    }

    pub fn db(&self) -> &'d Db {
        self.db
    }
}

/// Time a query build for the trace.  On wasm there is no `Instant`,
/// so the trace records a zero duration.
#[cfg(not(target_arch = "wasm32"))]
fn query_timing<R>(f: impl FnOnce() -> R) -> (R, std::time::Duration) {
    let start = std::time::Instant::now();
    let result = f();
    (result, start.elapsed())
}

#[cfg(target_arch = "wasm32")]
fn query_timing<R>(f: impl FnOnce() -> R) -> (R, std::time::Duration) {
    (f(), std::time::Duration::ZERO)
}

impl Db {
    pub fn new() -> Self {
        Db {
            map: Mutex::new(IndexMap::new()),
            dirty_cache: Mutex::new(HashMap::new()),
            project_root: None,
            rev: 0,
            call_stack: Mutex::new(vec![]),
            trace: Mutex::new(vec![]),
        }
    }

    pub(super) fn get_or_build(&self, query: Query, location: std::panic::Location<'static>) -> CachedVal {
        #[cfg(not(feature = "tracedb"))]
        let _ = location;
        if self.is_dirty(&query) {
            #[cfg(feature = "tracedb")]
            {
                let mut call_stack = self.call_stack.lock().unwrap();
                let level = call_stack.len();
                call_stack.push(query.clone());
                self.trace.lock().unwrap().push(TraceElement {
                    query: query.clone(),
                    level,
                    cached: false,
                    location,
                });
            }
            // Time the query build for the trace.  On wasm there is
            // no `Instant`, so the trace records a zero duration.
            let (mut cached_val, duration) = query_timing(|| query.clone().build(self));
            cached_val.duration = duration;
            #[cfg(feature = "tracedb")]
            self.call_stack.lock().unwrap().pop();
            {
                let mut map = self.map.try_lock().unwrap();
                map.insert(query.clone(), cached_val.clone());
            }
            // The query has just been rebuilt at the current rev; it's now clean.
            self.dirty_cache.lock().unwrap().insert(query.clone(), false);
            cached_val
        } else {
            #[cfg(feature = "tracedb")]
            {
                let level = self.call_stack.lock().unwrap().len();
                self.trace.lock().unwrap().push(TraceElement {
                    query: query.clone(),
                    level,
                    cached: true,
                    location,
                });
            }
            let map = self.map.try_lock().unwrap();
            let cached_val = map.get(&query)
                .unwrap_or_else(|| {
                    panic!("Couldn't find cached value: {query:?}");
                });
            cached_val.clone()
        }
    }

    fn is_dirty(&self, query: &Query) -> bool {
        // Input are never dirty
        if query.is_input() {
            return false;
        }
        let mut dirty_cache = self.dirty_cache.lock().unwrap();
        let map = self.map.try_lock().unwrap();
        Self::is_dirty_inner(query, &map, &mut dirty_cache)
    }

    fn is_dirty_inner(
        query: &Query,
        map: &IndexMap<Query, CachedVal>,
        dirty_cache: &mut HashMap<Query, bool>,
    ) -> bool {
        if let Some(&result) = dirty_cache.get(query) {
            return result;
        }

        let result = 'result: {
            let Some(cached_val) = map.get(query) else {
                // Never built ⇒ dirty.
                break 'result true;
            };
            let cached_rev = cached_val.rev;
            for dep_query in &cached_val.deps {
                if Self::is_dirty_inner(dep_query, map, dirty_cache) {
                    break 'result true;
                }
                if let Some(dep_cached_val) = map.get(dep_query) {
                    if dep_cached_val.rev > cached_rev {
                        break 'result true;
                    }
                }
            }
            false
        };

        dirty_cache.insert(query.clone(), result);
        result
    }

    pub fn dump(&self) {
        use colored::Colorize;
        let trace = self.trace.lock().unwrap();
        println!("=== Db trace ===========================");
        for trace in trace.iter() {
            let indent = "    ".repeat(trace.level);
            let location = format!(
                "{}[{}:{}]",
                trace.location.file(),
                trace.location.line(),
                trace.location.column(),
            ).dimmed();
            let text = if trace.query.is_input() {
                format!("{:?}", trace.query).bright_blue()
            } else if trace.cached {
                format!("{:?}", trace.query).green()
            } else {
                format!("{:?}", trace.query).bright_yellow()
            };
            if trace.cached || trace.query.is_input() {
                println!("{indent}{text} {location}");
            } else {
                let duration = {
                    let map = self.map.try_lock().unwrap();
                    map.get(&trace.query).map(|cv| cv.duration).unwrap_or_default()
                };
                let duration_text = format!("({duration:?})").dimmed();
                println!("{indent}{text} {duration_text} {location}");
            }
        }
        println!("========================================");
    }
}

impl Db {
    /// The project root (the `virdant.toml` directory), when the tools
    /// set one.  Memory image paths resolve against it.
    pub fn project_root(&self) -> Option<&std::path::Path> {
        self.project_root.as_deref()
    }

    /// Set the project root (the `virdant.toml` directory).  Must be
    /// called right after building the `Db`, before any queries.
    pub fn set_project_root(&mut self, root: std::path::PathBuf) {
        self.project_root = Some(root);
    }

    pub fn set_packages(&mut self, packages: PackageTable) {
        self.rev += 1;
        self.dirty_cache.lock().unwrap().clear();

        let query = Query::Packages();
        let val = CachedVal {
            val: QueryResult::Packages(Arc::new(packages)).into(),
            rev: self.rev,
            deps: vec![],
            duration: std::time::Duration::ZERO,
        };

        let mut map = self.map.lock().unwrap();
        if let Some(entry) = map.get_mut(&query) {
            *entry = val;
        } else {
            map.insert(query, val);
        }
    }

    pub fn set_source(&mut self, package: PackageId, source: Source) {
        self.rev += 1;
        self.dirty_cache.lock().unwrap().clear();

        let query = Query::Source(package);
        let val = CachedVal {
            val: QueryResult::Source(source).into(),
            rev: self.rev,
            deps: vec![],
            duration: std::time::Duration::ZERO,
        };

        let mut map = self.map.lock().unwrap();
        if let Some(entry) = map.get_mut(&query) {
            *entry = val;
        } else {
            map.insert(query, val);
        }
    }
}

pub struct Builder<'d> {
    pub(super) db: &'d Db,
    pub(super) deps: IndexSet<Query>,
}
