use clap::Parser;

use bstr::BString;

use virdant_parse::common::source::Source;
use virdant_parse::grammar::driver;
use virdant_parse::package::PackageId;

#[derive(Parser)]
#[command(name = "parse-all")]
struct Args {
    #[arg(long)]
    fail: bool,
    #[arg(long)]
    grammar: Option<String>,
    files: Vec<String>,
}

fn main() {
    let args = Args::parse();
    if args.files.is_empty() {
        eprintln!("usage: parse-all [--fail] [--grammar PATH] <file.vir>...");
        std::process::exit(2);
    }

    let (_grammar_path, grammar) = match driver::load_grammar(args.grammar) {
        Ok(loaded) => loaded,
        Err(error) => {
            eprintln!("{error}");
            std::process::exit(1);
        }
    };
    let tables = match driver::build_tables(&grammar) {
        Ok(tables) => tables,
        Err(error) => {
            eprintln!("{error}");
            std::process::exit(1);
        }
    };
    let Some(table) = tables.tables.first() else {
        eprintln!("grammar has no start symbol");
        std::process::exit(1);
    };
    let productions = &tables.productions;

    let expectation = if args.fail { "fail" } else { "pass" };
    let mut unexpected = 0usize;
    let mut failed = 0usize;
    for path in &args.files {
        match behaves_as(table, productions, path, args.fail) {
            Verdict::AsExpected => {}
            Verdict::Unexpected => unexpected += 1,
            Verdict::FailedAsExpected => failed += 1,
        }
    }

    if !args.fail {
        if unexpected == 0 {
            println!(
                "{} file(s) {}: all behaved as expected",
                args.files.len(),
                expectation
            );
        } else {
            println!(
                "{} of {} file(s) did not behave as expected ({}):",
                unexpected,
                args.files.len(),
                expectation
            );
            std::process::exit(1);
        }
    } else if failed == 0 {
        println!("{} file(s) given, none of them failed", args.files.len());
        std::process::exit(1);
    } else {
        println!(
            "{} of {} file(s) failed as expected ({} untight: accepted)",
            failed,
            args.files.len(),
            unexpected
        );
    }
}

enum Verdict {
    AsExpected,
    FailedAsExpected,
    Unexpected,
}

fn behaves_as(
    table: &virdant_parse::grammar::table::Table,
    productions: &[virdant_parse::grammar::table::ProductionData],
    path: &str,
    expect_fail: bool,
) -> Verdict {
    let bytes = match std::fs::read(path) {
        Ok(bytes) => bytes,
        Err(error) => {
            println!("UNEXPECTED {path}: could not read file: {error}");
            return Verdict::Unexpected;
        }
    };
    let source = Source::new(PackageId::new(0), BString::new(bytes));
    let outcome = driver::run(table, productions, &source);
    match (expect_fail, outcome.failure) {
        (false, None) => Verdict::AsExpected,
        (true, Some(_)) => Verdict::FailedAsExpected,
        (false, Some(failure)) => {
            println!(
                "UNEXPECTED {path}: expected pass, failed after {} steps: {failure}",
                outcome.steps
            );
            Verdict::Unexpected
        }
        (true, None) => {
            println!(
                "NOTE {path}: expected fail, accepted after {} steps",
                outcome.steps
            );
            Verdict::Unexpected
        }
    }
}
