//! Hub module re-exporting the implementations of database query builders.

pub mod check;
pub mod check_drivers;
pub mod clockcheck;
pub mod check_initial;
pub mod combinational_cycles;
pub mod dependson;
pub mod match_coverage;
pub mod parsing;
pub mod pubcheck;
pub mod symbol_references;
pub mod syntax;
pub mod typecheck;
pub mod typing;

pub(crate) use check::check;
pub(crate) use check_drivers::check_drivers;
pub(crate) use check_initial::check_initial;
pub(crate) use match_coverage::{build_match_coverage, build_missing_match_cases};
pub(crate) use crate::analysis::package::build_package_analysis;
pub(crate) use parsing::build_parsing;
pub(crate) use symbol_references::build_symbol_references;
pub(crate) use syntax::{build_location_region, build_syntax_errors, find_exprroots};
pub(crate) use typecheck::build_typeof;
pub(crate) use typing::{build_expected_type, build_typing_context};
