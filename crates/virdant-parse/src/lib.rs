pub mod token;

pub mod common;
mod diagnostic;
pub mod grammar;
pub mod package;

lalrpop_util::lalrpop_mod!(
    #[allow(clippy::all)]
    grammar_parser,
    "/grammar.rs"
);
