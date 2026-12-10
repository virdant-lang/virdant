use std::collections::BTreeSet;

use clap::Parser;

use virdant_parse::grammar::driver;
use virdant_parse::grammar::table::Against;
use virdant_parse::grammar::table::Cell;
use virdant_parse::grammar::table::Name;

#[derive(Parser)]
#[command(name = "grammar-summary")]
struct Args {
    grammar: Option<String>,
}

fn main() {
    let args = Args::parse();
    let (path, grammar) = match driver::load_grammar(args.grammar) {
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

    println!("grammar: {}", path.display());

    for table in &tables.tables {
        let terminals = table.terminals.len().saturating_sub(1);

        let rule_names: BTreeSet<String> = grammar
            .rules
            .iter()
            .map(|rule| rule.name.clone())
            .collect();
        let written_alternatives: usize = grammar
            .rules
            .iter()
            .map(|rule| rule.alternatives.len())
            .sum();
        let expanded_productions = tables
            .productions
            .iter()
            .filter(|production| match &production.lhs {
                Name::Simple(text) => rule_names.contains(text),
                _ => false,
            })
            .count();
        let synthetic_productions = tables.productions.len() - expanded_productions;

        let nonterminals: BTreeSet<String> = tables
            .productions
            .iter()
            .map(|production| production.lhs.display())
            .collect();
        let synthetic_nonterminals = tables
            .productions
            .iter()
            .filter(|production| match &production.lhs {
                Name::Simple(text) => !rule_names.contains(text),
                _ => true,
            })
            .map(|production| production.lhs.display())
            .collect::<BTreeSet<_>>()
            .len();

        let mut shifts = 0usize;
        let mut reduces = 0usize;
        let mut accepts = 0usize;
        for state in &table.states {
            for cells in state.actions.values() {
                for cell in cells {
                    match cell {
                        Cell::Shift(_) => shifts += 1,
                        Cell::Reduce(_) => reduces += 1,
                        Cell::Accept => accepts += 1,
                    }
                }
            }
        }

        let items: usize = table.states.iter().map(|state| state.items.len()).sum();
        let max_items = table
            .states
            .iter()
            .map(|state| state.items.len())
            .max()
            .unwrap_or(0);
        let gotos: usize = table.states.iter().map(|state| state.gotos.len()).sum();

        let shift_reduce = table
            .conflicts
            .iter()
            .filter(|conflict| matches!(conflict.against, Against::Shift { .. }))
            .count();
        let reduce_reduce = table
            .conflicts
            .iter()
            .filter(|conflict| matches!(conflict.against, Against::Reduce { .. }))
            .count();
        let conflicted_states: BTreeSet<usize> = table
            .conflicts
            .iter()
            .map(|conflict| conflict.state)
            .collect();

        println!("start: {}", table.start);
        println!(
            "symbols: {} ({} terminals, {} nonterminals)",
            terminals + nonterminals.len(),
            terminals,
            nonterminals.len()
        );
        println!(
            "  nonterminals: {} written, {} synthetic",
            nonterminals.len() - synthetic_nonterminals,
            synthetic_nonterminals
        );
        println!(
            "productions: {} ({} from {} written alternatives, {} synthetic)",
            tables.productions.len(),
            expanded_productions,
            written_alternatives,
            synthetic_productions
        );
        println!("states: {}", table.states.len());
        println!(
            "items: {} (avg {:.1}/state, max {})",
            items,
            items as f64 / table.states.len().max(1) as f64,
            max_items
        );
        println!("gotos: {}", gotos);
        println!(
            "actions: {} shifts, {} reduces, {} accepts",
            shifts, reduces, accepts
        );
        println!(
            "conflicts: {} shift/reduce, {} reduce/reduce in {} state(s)",
            shift_reduce,
            reduce_reduce,
            conflicted_states.len()
        );
    }
}
