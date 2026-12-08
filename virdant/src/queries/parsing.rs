//! Thin query implementation building the `Parsing` for a package
//! (tokenizing + LALRPOP parsing), cached so each package is parsed at
//! most once.

use std::sync::Arc;

use crate::db::Builder;
use crate::package::PackageId;
use crate::syntax::parsing::{Parsing, parse};

pub(crate) fn build_parsing(builder: &mut Builder<'_>, package: PackageId) -> Arc<Parsing> {
    let source = builder.get_source(package);
    let parsing = parse(&source);
    Arc::new(parsing)
}
