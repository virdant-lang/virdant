use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::path::PathBuf;
use std::rc::Rc;

use serde::Deserialize;
use serde::Serialize;
use serde_json::json;

use lalrpop::{
    Action, FileText, Lr1Result, Lr1State, Lr1Tls, NonterminalString, Production, ReprGrammar,
    Session, Symbol, Token, Tls, build_states, normalize, parse_grammar,
};

use crate::grammar::Alternative;
use crate::grammar::Atom;
use crate::grammar::Grammar;
use crate::grammar::Rule;
use crate::grammar::Item as GrammarItem;
use crate::grammar::Suffix;

pub fn render_table(grammar: &Grammar) -> Result<String, String> {
    let tables = build_tables(grammar)?;
    Ok(render_text(&tables))
}

pub fn render_table_json(grammar: &Grammar) -> Result<String, String> {
    let tables = build_tables(grammar)?;
    serde_json::to_string_pretty(&tables).map_err(|error| format!("{error}"))
}

#[derive(Serialize, Deserialize)]
pub struct Tables {
    pub productions: Vec<ProductionData>,
    pub tables: Vec<Table>,
}

#[derive(Serialize, Deserialize)]
pub struct Table {
    pub start: String,
    pub start_production: usize,
    pub terminals: Vec<String>,
    pub states: Vec<StateData>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub conflicts: Vec<ConflictData>,
}

#[derive(Serialize, Deserialize, Clone)]
pub struct ProductionData {
    pub lhs: Name,
    pub rhs: Vec<SymbolData>,
}

#[derive(Serialize, Deserialize)]
pub struct StateData {
    pub items: Vec<ItemData>,
    pub actions: BTreeMap<String, Vec<Cell>>,
    pub gotos: Vec<GotoData>,
}

#[derive(Serialize, Deserialize)]
pub struct ItemData {
    pub production: usize,
    pub dot: usize,
    #[serde(default)]
    pub lookahead: Vec<String>,
}

#[derive(Serialize, Deserialize, Clone)]
pub struct GotoData {
    pub nonterminal: Name,
    pub state: usize,
}

#[derive(Serialize, Deserialize)]
pub struct ConflictData {
    pub state: usize,
    pub lookahead: Vec<String>,
    pub reduce: usize,
    pub against: Against,
}

#[derive(Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum Against {
    Shift { terminal: String, state: usize },
    Reduce { production: usize },
}

#[derive(Serialize, Deserialize, Clone, PartialEq)]
#[serde(untagged)]
pub enum Name {
    Simple(String),
    Group { symbols: Vec<SymbolData> },
    Repeat { repeat: String, symbol: Box<SymbolData> },
}

#[derive(Serialize, Deserialize, Clone, PartialEq)]
#[serde(untagged)]
pub enum SymbolData {
    Terminal { terminal: String },
    Nonterminal { nonterminal: Name },
}

impl Name {
    pub fn display(&self) -> String {
        match self {
            Name::Simple(text) => text.clone(),
            Name::Group { symbols } => {
                let symbols = symbols.iter().map(render_symbol).collect::<Vec<_>>().join(" ");
                format!("({symbols})")
            }
            Name::Repeat { repeat, symbol } => {
                format!("{}{repeat}", render_symbol(symbol))
            }
        }
    }
}

pub fn render_symbol(symbol: &SymbolData) -> String {
    match symbol {
        SymbolData::Terminal { terminal } => terminal.clone(),
        SymbolData::Nonterminal { nonterminal } => nonterminal.display(),
    }
}

fn name(text: &str) -> Name {
    compound_name(text).unwrap_or_else(|| Name::Simple(text.to_string()))
}

fn symbol_data(symbol: &Symbol) -> SymbolData {
    match symbol {
        Symbol::Terminal(terminal) => SymbolData::Terminal { terminal: terminal.to_string() },
        Symbol::Nonterminal(nonterminal) => {
            SymbolData::Nonterminal { nonterminal: name(&nonterminal.to_string()) }
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Cell {
    Accept,
    Reduce(usize),
    Shift(usize),
}

impl Serialize for Cell {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        match self {
            Cell::Accept => json!({ "accept": true }).serialize(serializer),
            Cell::Reduce(index) => json!({ "reduce": index }).serialize(serializer),
            Cell::Shift(index) => json!({ "shift": index }).serialize(serializer),
        }
    }
}

impl<'de> Deserialize<'de> for Cell {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let value = serde_json::Value::deserialize(deserializer)?;
        if value.get("accept").and_then(serde_json::Value::as_bool) == Some(true) {
            return Ok(Cell::Accept);
        }
        if let Some(reduce) = value.get("reduce").and_then(serde_json::Value::as_u64) {
            return Ok(Cell::Reduce(reduce as usize));
        }
        if let Some(shift) = value.get("shift").and_then(serde_json::Value::as_u64) {
            return Ok(Cell::Shift(shift as usize));
        }
        Err(serde::de::Error::custom("invalid parse-table cell"))
    }
}

fn build_tables(grammar: &Grammar) -> Result<Tables, String> {
    let text = to_lalrpop_text(grammar);
    let ast = parse_grammar(&text).map_err(|error| {
        format!("lalrpop failed to parse the grammar: {error:?}\n\n{text}")
    })?;

    let session = Session::new();

    let repr = normalize(&session, ast).map_err(|error| {
        format!("grammar error ({}..{}): {}", error.span.0, error.span.1, error.message)
    })?;

    let mut productions: Vec<ProductionData> = Vec::new();
    let mut production_indices: HashMap<*const Production, usize> = HashMap::new();
    for data in repr.nonterminals.values() {
        for production in &data.productions {
            production_indices.insert(production as *const Production, productions.len());
            productions.push(ProductionData {
                lhs: name(&production.nonterminal.to_string()),
                rhs: production.symbols.iter().map(symbol_data).collect(),
            });
        }
    }

    let mut tables = Vec::new();
    let file_text = Rc::new(FileText::new(PathBuf::from("grammar.lalrpop"), text));
    let _tls = Tls::install(Rc::new(session), file_text);

    let starts: Vec<(&NonterminalString, &NonterminalString)> =
        repr.start_nonterminals.iter().map(|(user, start)| (user, start)).collect();

    for (user_name, start_name) in starts {
        let _lr1_tls = Lr1Tls::install(repr.terminals.clone());
        let result = build_states(&repr, start_name.clone());
        tables.push(build_table(
            &repr,
            user_name.to_string(),
            start_name,
            &production_indices,
            result,
        ));
    }

    let mut conflict_report = String::new();
    for table in &tables {
        let reduce_reduce: Vec<&ConflictData> = table
            .conflicts
            .iter()
            .filter(|conflict| matches!(conflict.against, Against::Reduce { .. }))
            .collect();
        render_conflicts(&mut conflict_report, &productions, &reduce_reduce);
    }
    if !conflict_report.is_empty() {
        let example = tables
            .iter()
            .find_map(|table| {
                let conflict = table
                    .conflicts
                    .iter()
                    .find(|conflict| matches!(conflict.against, Against::Reduce { .. }))?;
                let Against::Reduce { production: other_index } = &conflict.against else {
                    return None;
                };
                let stream = example_stream(table, conflict.state)?;
                let tokens = stream
                    .iter()
                    .map(|terminal| render_example_token(terminal))
                    .collect::<Vec<_>>()
                    .join(" ");
                Some(format!(
                    "example — this input reaches state {} with both reductions possible:\n\n    {tokens} •\n\nin state {}, on any of the lookaheads shown above:\n\n    reduce [{}] {}\n    reduce [{}] {}\n\n",
                    conflict.state,
                    conflict.state,
                    conflict.reduce,
                    describe_production(&productions[conflict.reduce]),
                    other_index,
                    describe_production(&productions[*other_index]),
                ))
            })
            .unwrap_or_default();
        return Err(format!(
            "ambiguous grammar — reduce/reduce conflicts are resolved arbitrarily and may misparse:\n{conflict_report}{example}\n"
        ));
    }

    Ok(Tables { productions, tables })
}

fn example_stream(table: &Table, target: usize) -> Option<Vec<String>> {
    #[derive(Clone, Copy, PartialEq)]
    enum Edge {
        Shift,
        Goto,
    }
    let mut prev: Vec<Option<(usize, String, Edge)>> = vec![None; table.states.len()];
    let mut queue = std::collections::VecDeque::new();
    queue.push_back(0usize);
    while let Some(state) = queue.pop_front() {
        if state == target {
            break;
        }
        for (terminal, cells) in &table.states[state].actions {
            for cell in cells {
                if let Cell::Shift(next) = cell {
                    if prev[*next].is_none() && *next != 0 {
                        prev[*next] = Some((state, terminal.clone(), Edge::Shift));
                        queue.push_back(*next);
                    }
                }
            }
        }
        for goto in &table.states[state].gotos {
            let label = format!("\u{ab}{}\u{bb}", goto.nonterminal.display());
            if prev[goto.state].is_none() && goto.state != 0 {
                prev[goto.state] = Some((state, label, Edge::Goto));
                queue.push_front(goto.state);
            }
        }
    }
    if prev.get(target)?.is_none() {
        return None;
    }
    let mut stream = Vec::new();
    let mut state = target;
    while let Some((previous, label, _edge)) = &prev[state] {
        stream.push(label.clone());
        state = *previous;
    }
    stream.reverse();
    Some(stream)
}

fn describe_production(production: &ProductionData) -> String {
    let rhs = production
        .rhs
        .iter()
        .map(render_symbol)
        .collect::<Vec<_>>()
        .join(" ");
    let rhs = if rhs.is_empty() { "ε".to_string() } else { rhs };
    format!("{} = {rhs}", production.lhs.display())
}

fn render_example_token(terminal: &str) -> String {
    if terminal.starts_with('\u{ab}') {
        return terminal.to_string();
    }
    match terminal.trim_matches('"') {
        "Ident" => "name".to_string(),
        "Nat" => "0".to_string(),
        "Word" => "0w".to_string(),
        "Str" => "\"text\"".to_string(),
        "DocComment" => "// note".to_string(),
        "DocBang" => "//> note".to_string(),
        text => text.to_string(),
    }
}

fn build_table(
    repr: &ReprGrammar,
    start: String,
    start_name: &NonterminalString,
    production_indices: &HashMap<*const Production, usize>,
    result: Lr1Result<'_>,
) -> Table {
    let start_production = repr.nonterminals[start_name]
        .productions
        .first()
        .map(|production| production_index_of(production_indices, production))
        .expect("start nonterminal has a production");

    let (states, conflicts) = match result {
        Ok(states) => (states, Vec::new()),
        Err(error) => (error.states, error.conflicts),
    };

    let mut terminals: Vec<String> =
        repr.terminals.all.iter().map(|terminal| terminal.to_string()).collect();
    terminals.push("EOF".to_string());

    let states: Vec<StateData> = states
        .iter()
        .map(|state| build_state(state, repr, production_indices))
        .collect();

    let conflicts: Vec<ConflictData> = conflicts
        .iter()
        .map(|conflict| {
            let mut lookahead: Vec<String> =
                conflict.lookahead.iter().map(|token| format_token(&token)).collect();
            sort_tokens(&mut lookahead);
            let against = match &conflict.action {
                Action::Shift(terminal, target) => Against::Shift {
                    terminal: terminal.to_string(),
                    state: target.0,
                },
                Action::Reduce(other) => {
                    Against::Reduce { production: production_index_of(production_indices, other) }
                }
            };
            ConflictData {
                state: conflict.state.0,
                lookahead,
                reduce: production_index_of(production_indices, conflict.production),
                against,
            }
        })
        .collect();

    Table { start, start_production, terminals, states, conflicts }
}

fn build_state(
    state: &Lr1State<'_>,
    repr: &ReprGrammar,
    production_indices: &HashMap<*const Production, usize>,
) -> StateData {
    let mut actions: BTreeMap<String, BTreeSet<Cell>> = BTreeMap::new();
    for (terminal, &target) in &state.shifts {
        actions.entry(terminal.to_string()).or_default().insert(Cell::Shift(target.0));
    }
    for (lookahead, production) in &state.reductions {
        let index = production_indices[&(*production as *const Production)];
        for token in lookahead.iter() {
            let (terminal, cell) = match token {
                Token::Terminal(terminal) => (terminal.to_string(), Cell::Reduce(index)),
                Token::Eof => {
                    let cell = if is_start_production(repr, &production.nonterminal) {
                        Cell::Accept
                    } else {
                        Cell::Reduce(index)
                    };
                    ("EOF".to_string(), cell)
                }
                Token::Error => continue,
            };
            actions.entry(terminal).or_default().insert(cell);
        }
    }

    let actions: BTreeMap<String, Vec<Cell>> = actions
        .into_iter()
        .map(|(terminal, cells)| (terminal, cells.into_iter().collect()))
        .collect();

    let mut gotos: Vec<GotoData> = state
        .gotos
        .iter()
        .map(|(nonterminal, &index)| GotoData {
            nonterminal: name(&nonterminal.to_string()),
            state: index.0,
        })
        .collect();
    gotos.sort_by_key(|goto| goto.nonterminal.display());

    let items: Vec<ItemData> = state
        .items
        .vec
        .iter()
        .map(|item| {
            let mut lookahead: Vec<String> =
                item.lookahead.iter().map(|token| format_token(&token)).collect();
            sort_tokens(&mut lookahead);
            ItemData {
                production: production_indices[&(item.production as *const Production)],
                dot: item.index,
                lookahead,
            }
        })
        .collect();

    StateData { items, actions, gotos }
}

fn render_text(tables: &Tables) -> String {
    let mut output = String::new();
    render_productions(&mut output, &tables.productions);
    for table in &tables.tables {
        render_table_text(&mut output, tables, table);
    }
    output
}

fn render_productions(output: &mut String, productions: &[ProductionData]) {
    output.push_str("Productions:\n");
    for (index, production) in productions.iter().enumerate() {
        let rhs = production.rhs.iter().map(render_symbol).collect::<Vec<_>>().join(" ");
        let lhs = production.lhs.display();
        if rhs.is_empty() {
            output.push_str(&format!("  [{index}] {lhs} = <empty>\n"));
        } else {
            output.push_str(&format!("  [{index}] {lhs} = {rhs}\n"));
        }
    }
    output.push('\n');
}

fn render_table_text(output: &mut String, tables: &Tables, table: &Table) {
    let nonterminal_count = tables
        .productions
        .iter()
        .map(|production| production.lhs.display())
        .collect::<BTreeSet<_>>()
        .len();
    output.push_str(&format!(
        "Table for start symbol {}: {} terminals, {} nonterminals, {} states\n",
        table.start,
        table.terminals.len() - 1,
        nonterminal_count,
        table.states.len(),
    ));

    render_matrix(output, table);
    render_item_details(output, &tables.productions, &table.states);
    render_conflicts(output, &tables.productions, &table.conflicts.iter().collect::<Vec<_>>());
}

fn render_matrix(output: &mut String, table: &Table) {
    let mut goto_columns: BTreeSet<String> = BTreeSet::new();
    for state in &table.states {
        for goto in &state.gotos {
            goto_columns.insert(goto.nonterminal.display());
        }
    }

    let headers: Vec<String> = table
        .terminals
        .iter()
        .cloned()
        .chain(goto_columns.iter().cloned())
        .collect();

    let mut rows: Vec<Vec<String>> = Vec::new();
    for state in &table.states {
        let mut row: Vec<String> = Vec::new();
        for terminal in &table.terminals {
            row.push(render_cell(state.actions.get(terminal)));
        }
        for nonterminal in &goto_columns {
            let cell = state
                .gotos
                .iter()
                .find(|goto| &goto.nonterminal.display() == nonterminal)
                .map(|goto| goto.state.to_string())
                .unwrap_or_default();
            row.push(cell);
        }
        rows.push(row);
    }

    let mut widths: Vec<usize> = headers.iter().map(|header| header.chars().count()).collect();
    for row in &rows {
        for (width, cell) in widths.iter_mut().zip(row) {
            *width = (*width).max(cell.chars().count());
        }
    }
    for width in &mut widths {
        *width = (*width).max(2);
    }

    let label_width = table.states.len().to_string().len().max(5);
    output.push_str("Parse table (shift=sN, reduce=rN, accept=acc, conflicts marked with *):\n");
    output.push_str(&format!("{:>label_width$} |", ""));
    for (width, header) in widths.iter().zip(&headers) {
        output.push_str(&format!(" {header:^width$}"));
    }
    output.push('\n');
    output.push_str(&format!("{:>label_width$} |", ""));
    for width in &widths {
        output.push_str(&format!(" {}", "-".repeat(*width)));
    }
    output.push('\n');
    for (index, row) in rows.iter().enumerate() {
        output.push_str(&format!("{index:>label_width$} |"));
        for (width, cell) in widths.iter().zip(row) {
            output.push_str(&format!(" {cell:^width$}"));
        }
        output.push('\n');
    }
    output.push('\n');
}

fn render_cell(actions: Option<&Vec<Cell>>) -> String {
    let Some(actions) = actions else {
        return String::new();
    };
    let labels: Vec<String> = actions.iter().map(cell_label).collect();
    if labels.len() > 1 {
        format!("{}*", labels.join("/"))
    } else if let Some(label) = labels.first() {
        label.clone()
    } else {
        String::new()
    }
}

fn cell_label(cell: &Cell) -> String {
    match cell {
        Cell::Accept => "acc".to_string(),
        Cell::Reduce(index) => format!("r{index}"),
        Cell::Shift(index) => format!("s{index}"),
    }
}

fn render_item_details(
    output: &mut String,
    productions: &[ProductionData],
    states: &[StateData],
) {
    output.push_str("States:\n");
    for (index, state) in states.iter().enumerate() {
        output.push_str(&format!("\nState {index}:\n"));
        let mut items: Vec<String> =
            state.items.iter().map(|item| render_item(productions, item)).collect();
        items.sort();
        for item in items {
            output.push_str(&format!("  {item}\n"));
        }
    }
    output.push('\n');
}

fn render_item(productions: &[ProductionData], item: &ItemData) -> String {
    let production = &productions[item.production];
    let before = production.rhs[..item.dot]
        .iter()
        .map(render_symbol)
        .collect::<Vec<_>>()
        .join(" ");
    let after = production.rhs[item.dot..]
        .iter()
        .map(render_symbol)
        .collect::<Vec<_>>()
        .join(" ");

    let mut text = format!("{} =", production.lhs.display());
    if !before.is_empty() {
        text.push_str(&format!(" {before}"));
    }
    text.push_str(" (*)");
    if !after.is_empty() {
        text.push_str(&format!(" {after}"));
    }

    if !item.lookahead.is_empty() {
        text.push_str(&format!("    {{ {} }}", item.lookahead.join(", ")));
    }

    text
}

fn render_conflicts(
    output: &mut String,
    productions: &[ProductionData],
    conflicts: &[&ConflictData],
) {
    if conflicts.is_empty() {
        return;
    }

    output.push_str("Conflicts:\n");
    for conflict in conflicts {
        let production = &productions[conflict.reduce];
        let lhs = production.lhs.display();
        let rhs = production.rhs.iter().map(render_symbol).collect::<Vec<_>>().join(" ");
        let lookaheads = conflict.lookahead.join(", ");
        let (kind, action) = match &conflict.against {
            Against::Shift { terminal, state } => {
                ("shift/reduce", format!("shift {terminal} to state {state}"))
            }
            Against::Reduce { production } => {
                let other = &productions[*production];
                (
                    "reduce/reduce",
                    format!(
                        "reduce [{production}] {} = {}",
                        other.lhs.display(),
                        other.rhs.iter().map(render_symbol).collect::<Vec<_>>().join(" "),
                    ),
                )
            }
        };
        output.push_str(&format!(
            "  state {} {kind} on {lookaheads}: [{}] {} = {} vs {action}\n",
            conflict.state,
            conflict.reduce,
            lhs,
            rhs,
        ));
    }
    output.push('\n');
}

fn production_index_of(
    production_indices: &HashMap<*const Production, usize>,
    production: &Production,
) -> usize {
    production_indices[&(production as *const Production)]
}

fn is_start_production(repr: &ReprGrammar, nonterminal: &NonterminalString) -> bool {
    repr.start_nonterminals.values().any(|start| start == nonterminal)
}

fn format_token(token: &Token) -> String {
    match token {
        Token::Eof => "EOF".to_string(),
        Token::Error => "ERROR".to_string(),
        Token::Terminal(terminal) => terminal.to_string(),
    }
}

fn sort_tokens(tokens: &mut [String]) {
    tokens.sort_by_key(|token| {
        let rank = match token.as_str() {
            "EOF" => 1,
            "ERROR" => 2,
            _ => 0,
        };
        (rank, token.clone())
    });
}

struct HiddenAllocator {
    rules: BTreeSet<String>,
    allocated: BTreeSet<String>,
    next: usize,
}

impl HiddenAllocator {
    fn new(rules: &[Rule]) -> HiddenAllocator {
        let rules = rules.iter().map(|rule| rule.name.clone()).collect();
        HiddenAllocator { rules, allocated: BTreeSet::new(), next: 0 }
    }

    fn allocate(&mut self, preferred: String) -> (String, bool) {
        if self.allocated.contains(&preferred) {
            return (preferred, false);
        }
        if !self.rules.contains(&preferred) {
            self.allocated.insert(preferred.clone());
            return (preferred, true);
        }
        loop {
            let fallback = format!("__G{}", self.next);
            self.next += 1;
            if self.allocated.insert(fallback.clone()) {
                return (fallback, true);
            }
        }
    }
}

fn to_lalrpop_text(grammar: &Grammar) -> String {
    let token_names: BTreeSet<&str> = grammar
        .tokens
        .iter()
        .map(|decl| decl.kind.text())
        .collect();
    let mut allocator = HiddenAllocator::new(&grammar.rules);
    let mut hidden: Vec<(String, Vec<Alternative>)> = Vec::new();
    let mut text = String::new();
    text.push_str("grammar;\n");
    for (rule_index, rule) in grammar.rules.iter().enumerate() {
        text.push('\n');
        if rule_index == 0 {
            text.push_str("pub ");
        }
        text.push_str(&rule.name);
        text.push_str(": () = {");
        for alternative in &rule.alternatives {
            text.push_str("\n    ");
            let symbols: Vec<String> = alternative
                .0
                .iter()
                .map(|atom| {
                    render_atom(atom, &token_names, &mut hidden, &mut allocator)
                })
                .collect();
            text.push_str(&symbols.join(" "));
            text.push_str(" => (),");
        }
        text.push_str("\n};\n");
    }
    let mut definitions = String::new();
    let mut index = 0usize;
    while index < hidden.len() {
        let (name, alternatives) = hidden[index].clone();
        index += 1;
        definitions.push('\n');
        definitions.push('`');
        definitions.push_str(&name);
        definitions.push('`');
        definitions.push_str(": () = {");
        for alternative in &alternatives {
            definitions.push_str("\n      ");
            let symbols: Vec<String> = alternative
                .0
                .iter()
                .map(|atom| {
                    render_atom(atom, &token_names, &mut hidden, &mut allocator)
                })
                .collect();
            definitions.push_str(&symbols.join(" "));
            definitions.push_str(" => (),");
        }
        definitions.push_str("\n};\n");
    }
    text.push_str(&definitions);
    text
}

fn render_atom(
    atom: &Atom,
    token_names: &BTreeSet<&str>,
    hidden: &mut Vec<(String, Vec<Alternative>)>,
    allocator: &mut HiddenAllocator,
) -> String {
    let base = match &atom.item {
        GrammarItem::T(text) => format!("\"{}\"", escape_terminal(text)),
        GrammarItem::Nt(name) => {
            if token_names.contains(name.as_str()) {
                format!("\"{}\"", escape_terminal(name))
            } else {
                name.clone()
            }
        }
        GrammarItem::Group(alternatives) => {
            if alternatives.len() == 1 {
                let symbols: Vec<String> = alternatives[0]
                    .0
                    .iter()
                    .map(|atom| render_atom(atom, token_names, hidden, allocator))
                    .collect();
                format!("({})", symbols.join(" "))
            } else {
                let rendered: Vec<String> = alternatives
                .iter()
                .map(|alternative| {
                    alternative
                        .0
                        .iter()
                        .map(|atom| render_atom(atom, token_names, hidden, allocator))
                        .collect::<Vec<_>>()
                        .join(" ")
                })
                .collect();
                let preferred = format!("({})", rendered.join(" | "));
                let (name, fresh) = allocator.allocate(preferred);
                if fresh {
                    hidden.push((name.clone(), alternatives.clone()));
                }
                format!("`{name}`")
            }
        }
    };
    match atom.suffix {
        Some(Suffix::Opt) => format!("{base}?"),
        Some(Suffix::Star) => format!("{base}*"),
        Some(Suffix::Plus) => format!("{base}+"),
        None => base,
    }
}

fn escape_terminal(text: &str) -> String {
    let mut escaped = String::new();
    for ch in text.chars() {
        match ch {
            '\\' => escaped.push_str("\\\\"),
            '"' => escaped.push_str("\\\""),
            _ => escaped.push(ch),
        }
    }
    escaped
}

struct NameParser {
    chars: Vec<char>,
    pos: usize,
}

impl NameParser {
    fn new(text: &str) -> Self {
        NameParser { chars: text.chars().collect(), pos: 0 }
    }

    fn peek(&self) -> Option<char> {
        self.chars.get(self.pos).copied()
    }

    fn next_char(&mut self) -> Option<char> {
        let ch = self.peek()?;
        self.pos += 1;
        Some(ch)
    }

    fn expect(&mut self, expected: char) -> Option<()> {
        if self.peek() == Some(expected) {
            self.pos += 1;
            Some(())
        } else {
            None
        }
    }

    fn skip_spaces(&mut self) {
        while self.peek() == Some(' ') {
            self.pos += 1;
        }
    }

    fn at_end(&self) -> bool {
        self.pos == self.chars.len()
    }

    fn parse_repeat_op(&mut self) -> Option<String> {
        match self.peek() {
            Some(op @ ('?' | '*' | '+')) => {
                self.pos += 1;
                Some(op.to_string())
            }
            _ => None,
        }
    }

    fn parse_ident(&mut self) -> Option<String> {
        let start = self.pos;
        while matches!(self.peek(), Some(ch) if ch.is_ascii_alphanumeric() || ch == '_') {
            self.pos += 1;
        }
        if self.pos == start {
            None
        } else {
            Some(self.chars[start..self.pos].iter().collect())
        }
    }

    fn parse_quoted(&mut self) -> Option<String> {
        self.expect('"')?;
        let mut text = String::from("\"");
        loop {
            match self.next_char()? {
                '"' => {
                    text.push('"');
                    return Some(text);
                }
                '\\' => {
                    text.push('\\');
                    text.push(self.next_char()?);
                }
                ch => text.push(ch),
            }
        }
    }

    fn parse_symbol(&mut self) -> Option<SymbolData> {
        let base = match self.peek()? {
            '(' => SymbolData::Nonterminal {
                nonterminal: Name::Group { symbols: self.parse_group_symbols()? },
            },
            '"' => SymbolData::Terminal { terminal: self.parse_quoted()? },
            ch if ch.is_ascii_alphanumeric() || ch == '_' => SymbolData::Nonterminal {
                nonterminal: Name::Simple(self.parse_ident()?),
            },
            _ => return None,
        };
        match self.parse_repeat_op() {
            Some(repeat) => Some(SymbolData::Nonterminal {
                nonterminal: Name::Repeat { repeat, symbol: Box::new(base) },
            }),
            None => Some(base),
        }
    }

    fn parse_group_symbols(&mut self) -> Option<Vec<SymbolData>> {
        self.expect('(')?;
        let mut symbols = Vec::new();
        loop {
            match self.peek() {
                Some(')') => break,
                Some(' ') if !symbols.is_empty() => {
                    self.skip_spaces();
                    if self.peek() == Some(')') {
                        break;
                    }
                    symbols.push(self.parse_symbol()?);
                }
                Some(_) if symbols.is_empty() => symbols.push(self.parse_symbol()?),
                _ => return None,
            }
        }
        self.expect(')')?;
        Some(symbols)
    }
}

fn compound_name(text: &str) -> Option<Name> {
    let mut parser = NameParser::new(text);
    let symbol = parser.parse_symbol()?;
    if !parser.at_end() {
        return None;
    }
    match symbol {
        SymbolData::Nonterminal {
            nonterminal: nonterminal @ (Name::Group { .. } | Name::Repeat { .. }),
        } => Some(nonterminal),
        _ => None,
    }
}
