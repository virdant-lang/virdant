use std::collections::BTreeMap;
use std::collections::VecDeque;
use std::io::IsTerminal;
use std::io::Read;
use std::io::Write;
use std::path::Path;
use std::process::Command;

use bstr::BStr;
use bstr::ByteSlice;
use serde::Deserialize;

use virdant_parse::common::source::Source;
use virdant_parse::package::PackageId;
use virdant_parse::token::Token;
use virdant_parse::token::tokenize;

const RESET: &str = "\x1b[0m";
const DIM: &str = "\x1b[2m";
const BOLD: &str = "\x1b[1m";
const NODE_COLOR: &str = "\x1b[1;38;5;51;48;5;23m";
const YELLOW: &str = "\x1b[1;38;5;11m";
const ERROR_COLOR: &str = "\x1b[1;38;5;231;48;5;124m";

#[derive(Deserialize)]
struct Tables {
    productions: Vec<ProductionData>,
    tables: Vec<TableData>,
}

#[derive(Deserialize)]
struct TableData {
    states: Vec<StateData>,
}

#[derive(Deserialize)]
struct ProductionData {
    lhs: Name,
    rhs: Vec<SymbolData>,
}

#[derive(Deserialize)]
struct StateData {
    actions: BTreeMap<String, Vec<Cell>>,
    gotos: Vec<GotoData>,
    items: Vec<ItemData>,
}

#[derive(Deserialize)]
struct ItemData {
    production: usize,
    dot: usize,
}

#[derive(Deserialize)]
struct GotoData {
    nonterminal: Name,
    state: usize,
}

#[derive(Deserialize, Clone, Copy)]
#[serde(untagged)]
enum Cell {
    Shift { shift: usize },
    Reduce { reduce: usize },
    #[allow(dead_code)]
    Accept { accept: bool },
}

#[derive(Deserialize, Clone)]
#[serde(untagged)]
enum Name {
    Simple(String),
    Group { symbols: Vec<SymbolData> },
    Repeat { repeat: String, symbol: Box<SymbolData> },
}

#[derive(Deserialize, Clone)]
#[serde(untagged)]
enum SymbolData {
    Terminal { terminal: String },
    Nonterminal { nonterminal: Name },
}

impl Name {
    fn display(&self) -> String {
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

fn render_symbol(symbol: &SymbolData) -> String {
    match symbol {
        SymbolData::Terminal { terminal } => terminal.clone(),
        SymbolData::Nonterminal { nonterminal } => nonterminal.display(),
    }
}

#[derive(Clone)]
struct StreamItem {
    gap: String,
    terminal: String,
    text: String,
    token: Option<Token>,
}

#[derive(Clone)]
struct StackEntry {
    state: usize,
    text: String,
    token: Option<Token>,
    node: bool,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum LastAction {
    Shift,
    Reduce,
    #[allow(dead_code)]
    Unshift,
    Accept,
    None,
}

#[derive(Clone)]
struct Status {
    text: String,
    color: Option<&'static str>,
    last: LastAction,
    step: usize,
}

fn underline(text: &str, enabled: bool) -> String {
    if enabled {
        format!("\x1b[4m{text}\x1b[24m")
    } else {
        text.to_string()
    }
}

fn terminal_name(token: Token, text: &str) -> Option<String> {
    Some(match token {
        Token::Ident => "\"Ident\"".to_string(),
        Token::Nat => "\"Nat\"".to_string(),
        Token::Word => "\"Word\"".to_string(),
        Token::Str => "\"Str\"".to_string(),
        Token::DocComment => "\"DocComment\"".to_string(),
        Token::DocBang => "\"DocBang\"".to_string(),
        Token::Comment | Token::SlashStar | Token::StarSlash | Token::Error => return None,
        _token => format!("\"{text}\""),
    })
}

fn color_for(token: Option<&Token>, text: &str) -> &'static str {
    match token {
        None => "\x1b[2m",
        Some(Token::Ident) => "\x1b[38;5;179;48;5;58m",
        Some(Token::Nat | Token::Word | Token::Str) => "\x1b[38;5;80;48;5;17m",
        Some(Token::DocComment | Token::DocBang) => "\x1b[1;38;5;246;48;5;239m",
        Some(_) => {
            if virdant_parse::token::KEYWORDS.contains(&text) {
                "\x1b[38;5;114;48;5;22m"
            } else if text.len() == 1 && !text.starts_with(|c: char| c.is_ascii_alphanumeric()) {
                "\x1b[38;5;176;48;5;53m"
            } else {
                "\x1b[38;5;250;48;5;240m"
            }
        }
    }
}

struct Piece {
    plain: String,
    colored: String,
}

fn render_stream_item(item: &StreamItem, underline_head: bool) -> Piece {
    let gap = stream_gap(item);
    match &item.token {
        Some(_) => {
            let color = color_for(item.token.as_ref(), &item.text);
            let (first, rest) = item.text.split_at(1);
            let body = format!("\x1b[1m{first}\x1b[22m{rest}");
            Piece {
                plain: format!("{gap}{}", item.text),
                colored: format!("{DIM}{gap}{RESET}{color}{}{RESET}", underline(&body, underline_head)),
            }
        }
        None => Piece {
            plain: format!("{gap}«{}»", item.text),
            colored: format!(
                "{gap}{}{}{RESET}",
                NODE_COLOR,
                underline(&format!("«{}»", item.text), underline_head)
            ),
        },
    }
}

fn plain_color(token: Option<Token>, text: &str, node: bool) -> &'static str {
    if node {
        NODE_COLOR
    } else {
        color_for(token.as_ref(), text)
    }
}

fn term_size() -> (usize, usize) {
    let output = Command::new("stty")
        .args(["-F", "/dev/tty", "size"])
        .output();
    if let Ok(output) = output {
        if output.status.success() {
            let text = String::from_utf8_lossy(&output.stdout);
            let mut parts = text.split_whitespace();
            if let (Some(rows), Some(cols)) = (parts.next(), parts.next()) {
                if let (Ok(rows), Ok(cols)) = (rows.parse(), cols.parse()) {
                    return (rows, cols);
                }
            }
        }
    }
    (24, 80)
}

fn char_take(text: &str, max: usize) -> String {
    text.chars().take(max).collect()
}

const STREAM_SUFFIX_RESERVE: usize = 12;

fn clamp_stream_item(item: &StreamItem, max: usize, underline_head: bool) -> Piece {
    let gap = stream_gap(item);
    let remaining = max.saturating_sub(gap.chars().count()).max(1);
    let text: String = item.text.chars().take(remaining).collect();
    match &item.token {
        Some(_) => {
            let color = color_for(item.token.as_ref(), &item.text);
            let (first, rest) = text.split_at(1);
            let body = format!("\x1b[1m{first}\x1b[22m{rest}…");
            Piece {
                plain: format!("{gap}{text}…"),
                colored: format!("{DIM}{gap}{RESET}{color}{}{RESET}", underline(&body, underline_head)),
            }
        }
        None => Piece {
            plain: format!("{gap}«{text}»…"),
            colored: format!(
                "{gap}{}{}{RESET}",
                NODE_COLOR,
                underline(&format!("«{text}»…"), underline_head)
            ),
        },
    }
}

fn render_stack_line(stack: &[StackEntry], width: usize, last: LastAction) -> String {
    let underline_top = matches!(last, LastAction::Shift | LastAction::Reduce | LastAction::Accept);
    let top_index = stack.len().saturating_sub(1);
    let mut pieces: Vec<Piece> = Vec::new();
    for (index, entry) in stack.iter().enumerate() {
        let color = plain_color(entry.token, &entry.text, entry.node);
        let text = if entry.node { format!("«{}»", entry.text) } else { entry.text.clone() };
        let mark = underline_top && index == top_index;
        pieces.push(Piece {
            plain: format!("[{}] {}", entry.state, text),
            colored: format!(
                "{DIM}[{}]{RESET} {color}{}{RESET}",
                entry.state,
                underline(&text, mark)
            ),
        });
    }
    let mut used = 0usize;
    let mut kept: Vec<usize> = Vec::new();
    for index in (0..pieces.len()).rev() {
        let piece = &pieces[index];
        let separator = if kept.is_empty() { 0 } else { 1 };
        let cost = piece.plain.chars().count() + separator + 2;
        if used + cost > width && !kept.is_empty() {
            break;
        }
        used += cost;
        kept.push(index);
    }
    kept.reverse();
    let truncated = kept.len() < pieces.len();
    if let Some(&top) = kept.last() {
        let others = used - pieces[top].plain.chars().count();
        let budget = width.saturating_sub(others);
        if pieces[top].plain.chars().count() > budget {
            let text = char_take(&pieces[top].plain, budget.saturating_sub(4));
            let color = plain_color(None, &text, true);
            let mark = underline_top && top == top_index;
            let text = format!("{text}…");
            pieces[top] = Piece {
                plain: format!("[?] {text}"),
                colored: format!(
                    "{DIM}[?]{RESET} {color}{}{RESET}",
                    underline(&text, mark)
                ),
            };
        }
    }
    let mut line = String::new();
    if truncated {
        line.push_str(&format!("{DIM}…{RESET} "));
    }
    for (index, piece_index) in kept.iter().enumerate() {
        if index > 0 {
            line.push(' ');
        }
        line.push_str(&pieces[*piece_index].colored);
    }
    let plain_len: usize = kept.iter().map(|index| pieces[*index].plain.chars().count()).sum::<usize>()
        + kept.len().saturating_sub(1)
        + if truncated { 2 } else { 0 };
    if plain_len < width {
        line = format!("{}{}", " ".repeat(width.saturating_sub(plain_len)), line);
    }
    line
}

fn render_stream_line(stream: &VecDeque<StreamItem>, width: usize, last: LastAction) -> String {
    let underline_head = last == LastAction::Unshift;
    let limit = width.saturating_sub(STREAM_SUFFIX_RESERVE);
    let mut line = String::new();
    let mut used = 0usize;
    let mut kept = 0usize;
    for (index, item) in stream.iter().enumerate() {
        let head = index == 0;
        let piece = if head {
            let mut head_item = item.clone();
            head_item.gap = String::new();
            render_stream_item(&head_item, underline_head)
        } else {
            render_stream_item(item, false)
        };
        let cost = piece.plain.chars().count();
        let piece = if cost > limit {
            clamp_stream_item(item, limit, underline_head && head)
        } else {
            piece
        };
        let cost = piece.plain.chars().count();
        if used + cost > limit {
            break;
        }
        used += cost;
        kept += 1;
        line.push_str(&piece.colored);
    }
    let remaining = stream.len() - kept;
    if remaining > 0 {
        line.push_str(&format!(" {DIM}… +{remaining}{RESET}"));
    }
    line
}

struct RawMode;

impl RawMode {
    fn new() -> Option<RawMode> {
        let status = Command::new("stty")
            .args(["-F", "/dev/tty", "raw", "-echo", "opost", "onlcr"])
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .status();
        status.ok().filter(|status| status.success()).map(|_| RawMode)
    }
}

impl Drop for RawMode {
    fn drop(&mut self) {
        let _ = Command::new("stty")
            .args(["-F", "/dev/tty", "cooked", "echo"])
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .status();
    }
}

#[derive(Debug)]
enum Key {
    Right,
    Left,
    Restart,
    Quit,
    Other,
}

struct Snapshot {
    stack: Vec<StackEntry>,
    stream: VecDeque<StreamItem>,
    status: Status,
    done: bool,
}

fn read_key() -> std::io::Result<Key> {
    let mut stdin = std::io::stdin().lock();
    let mut buffer = [0u8; 1];
    stdin.read_exact(&mut buffer)?;
    match buffer[0] {
        b'q' | 0x03 => Ok(Key::Quit),
        b'0' => Ok(Key::Restart),
        b'l' | b'n' | b' ' | 0x0d => Ok(Key::Right),
        0x1b => {
            let mut sequence = [0u8; 2];
            match stdin.read_exact(&mut sequence) {
                Ok(()) if &sequence == b"[C" => Ok(Key::Right),
                Ok(()) if &sequence == b"[D" => Ok(Key::Left),
                Ok(()) => Ok(Key::Other),
                Err(_) => Ok(Key::Quit),
            }
        }
        _ => Ok(Key::Other),
    }
}

fn build_stream(source: &Source) -> Result<VecDeque<StreamItem>, String> {
    let text = source.text();
    let mut stream = VecDeque::new();
    let mut cursor = 0usize;
    for result in tokenize(source) {
        let (start, token, end) = result.map_err(|_| "lexical error".to_string())?;
        let (start, end) = (start.0 as usize, end.0 as usize);
        let token_text = text[start..end].to_str_lossy().into_owned();
        if let Some(terminal) = terminal_name(token, &token_text) {
            stream.push_back(StreamItem {
                gap: gap_text(text, cursor, start),
                terminal,
                text: token_text,
                token: Some(token),
            });
        }
        cursor = end;
    }
    stream.push_back(StreamItem {
        gap: gap_text(text, cursor, text.len()),
        terminal: "EOF".to_string(),
        text: "EOF".to_string(),
        token: None,
    });
    Ok(stream)
}

fn gap_text(text: &BStr, start: usize, end: usize) -> String {
    text[start..end].to_str_lossy().into_owned()
}

fn stream_gap(item: &StreamItem) -> &'static str {
    if item.gap.is_empty() { "" } else { " " }
}

fn render_item(item: &ItemData, productions: &[ProductionData], highlight: bool, max: usize) -> String {
    let production = &productions[item.production];
    let lhs = production.lhs.display();
    let mut symbols: Vec<String> = Vec::new();
    for (index, symbol) in production.rhs.iter().enumerate() {
        if index == item.dot {
            symbols.push("•".to_string());
        }
        symbols.push(render_symbol(symbol));
    }
    if item.dot >= production.rhs.len() {
        symbols.push("•".to_string());
    }
    let plain = char_take(&format!("{lhs} ::= {}", symbols.join(" ")), max);
    if highlight {
        format!("{YELLOW}{plain}{RESET}")
    } else {
        format!("{DIM}{plain}{RESET}")
    }
}

enum NextMove {
    Shift(usize),
    Reduce(usize),
    Accept,
    None,
}

fn next_label(next: &NextMove, productions: &[ProductionData]) -> String {
    match next {
        NextMove::Shift(shift) => format!("shift {shift}"),
        NextMove::Reduce(reduce) => {
            let lhs = productions[*reduce].lhs.display();
            format!("reduce {lhs}")
        }
        NextMove::Accept => "accept".to_string(),
        NextMove::None => "no action".to_string(),
    }
}

fn next_move(
    state: &StateData,
    productions: &[ProductionData],
    lookahead: Option<&StreamItem>,
) -> (NextMove, Vec<usize>) {
    let Some(item) = lookahead else {
        return (NextMove::None, Vec::new());
    };
    let Some(cells) = state.actions.get(&item.terminal) else {
        return (NextMove::None, Vec::new());
    };
    let chosen = cells
        .iter()
        .find(|cell| matches!(cell, Cell::Shift { .. }))
        .copied()
        .or_else(|| cells.first().copied());
    let highlighted = match chosen {
        Some(Cell::Shift { .. }) => state
            .items
            .iter()
            .enumerate()
            .filter(|(_, candidate)| {
                let production = &productions[candidate.production];
                candidate.dot < production.rhs.len()
                    && render_symbol(&production.rhs[candidate.dot]) == item.terminal
            })
            .map(|(index, _)| index)
            .collect(),
        Some(Cell::Reduce { reduce }) => {
            let length = productions[reduce].rhs.len();
            state
                .items
                .iter()
                .enumerate()
                .filter(|(_, candidate)| {
                    candidate.production == reduce && candidate.dot == length
                })
                .map(|(index, _)| index)
                .collect()
        }
        Some(Cell::Accept { .. }) => state
            .items
            .iter()
            .enumerate()
            .filter(|(_, candidate)| candidate.dot == productions[candidate.production].rhs.len())
            .map(|(index, _)| index)
            .collect(),
        None => Vec::new(),
    };
    let next = match chosen {
        Some(Cell::Shift { shift }) => NextMove::Shift(shift),
        Some(Cell::Reduce { reduce }) => NextMove::Reduce(reduce),
        Some(Cell::Accept { .. }) => NextMove::Accept,
        None => NextMove::None,
    };
    (next, highlighted)
}

fn render(
    stack: &[StackEntry],
    productions: &[ProductionData],
    state_index: usize,
    state: &StateData,
    stream: &VecDeque<StreamItem>,
    status: &Status,
    clear: bool,
) {
    let (rows, width) = term_size();
    let width = width.max(20);
    let item_lines = rows.saturating_sub(12).max(1);
    if clear {
        print!("\x1b[2J\x1b[H");
    }
    println!("═══ Stack ═══");
    println!("{}", render_stack_line(stack, width, status.last));
    println!();
    println!("═══ Stream ═══");
    println!("{}", render_stream_line(stream, width, status.last));
    println!();
    println!("═══ State {state_index} ═══");
    let lookahead_item = stream.front();
    let lookahead = lookahead_item.map(|item| item.terminal.clone());
    let (next, highlighted) = next_move(state, productions, lookahead_item);
    let mut display: Vec<usize> = highlighted.clone();
    for index in 0..state.items.len() {
        if !display.contains(&index) {
            display.push(index);
        }
    }
    let mut more_marker = false;
    if state.items.len() > item_lines && highlighted.len() < item_lines {
        display.truncate(item_lines - 1);
        more_marker = true;
    } else {
        display.truncate(item_lines);
    }
    display.sort_unstable();
    for slot in 0..item_lines {
        if more_marker && slot == item_lines - 1 {
            println!("  {DIM}… +{} more items{RESET}", state.items.len() - display.len());
        } else if let Some(&index) = display.get(slot) {
            let highlight = highlighted.contains(&index);
            println!(
                "  {}",
                render_item(&state.items[index], productions, highlight, width.saturating_sub(2))
            );
        } else {
            println!();
        }
    }
    match (&next, lookahead) {
        (NextMove::None, Some(lookahead)) => {
            println!("  next {lookahead} → {ERROR_COLOR}no action{RESET}");
        }
        (next, Some(lookahead)) => {
            let description = next_label(next, productions);
            println!("  next {lookahead} → {YELLOW}{description}{RESET}");
        }
        (_, None) => println!(),
    }
    println!();
    let tag = format!("── step {} ──", status.step);
    let rule = "═".repeat(width.saturating_sub(tag.chars().count() + 1));
    println!("{rule} {DIM}{tag}{RESET}");
    let line = char_take(&status.text, width);
    match status.color {
        Some(color) => println!("{color}{line}{RESET}"),
        None => println!("{line}"),
    }
}

enum Outcome {
    Stepped(String, LastAction),
    Accepted(String),
    Failed(String),
}

fn step(
    table: &TableData,
    productions: &[ProductionData],
    stack: &mut Vec<StackEntry>,
    stream: &mut VecDeque<StreamItem>,
) -> Outcome {
    let state = stack.last().map_or(0, |entry| entry.state);
    let Some(item) = stream.front() else {
        return Outcome::Failed("stream exhausted".to_string());
    };
    let Some(cells) = table.states[state].actions.get(&item.terminal) else {
        let stack_text = stack
            .iter()
            .map(|entry| if entry.node { format!("«{}»", entry.text) } else { entry.text.clone() })
            .collect::<Vec<_>>()
            .join(" ");
        return Outcome::Failed(format!(
            "no action for {} in state {} — stack: {stack_text}",
            item.terminal, state
        ));
    };
    let cell = cells
        .iter()
        .find(|cell| matches!(cell, Cell::Shift { .. }))
        .copied()
        .or_else(|| cells.first().copied())
        .unwrap();
    match cell {
        Cell::Shift { shift } => {
            let item = stream.pop_front().unwrap();
            let description = format!("shift {} → state {}", item.terminal, shift);
            stack.push(StackEntry {
                state: shift,
                text: item.text,
                token: item.token,
                node: false,
            });
            Outcome::Stepped(description, LastAction::Shift)
        }
        Cell::Reduce { reduce } => {
            let production = &productions[reduce];
            let count = production.rhs.len();
            if count > stack.len() {
                return Outcome::Failed(format!(
                    "cannot reduce: stack has {} entries, production needs {count}",
                    stack.len()
                ));
            }
            stack.truncate(stack.len() - count);
            let lhs = production.lhs.display();
            let top = stack.last().map_or(0, |entry| entry.state);
            let goto = table.states[top]
                .gotos
                .iter()
                .find(|goto| goto.nonterminal.display() == lhs)
                .map(|goto| goto.state);
            let Some(goto) = goto else {
                return Outcome::Failed(format!("no goto for {lhs} in state {top}"));
            };
            let rhs = if production.rhs.is_empty() {
                "ε".to_string()
            } else {
                production
                    .rhs
                    .iter()
                    .map(render_symbol)
                    .collect::<Vec<_>>()
                    .join(" ")
            };
            stack.push(StackEntry {
                state: goto,
                text: lhs.clone(),
                token: None,
                node: true,
            });
            let pushes = if count == 0 {
                format!("push «{lhs}»")
            } else {
                format!("pop {count}, push «{lhs}»")
            };
            let description = format!("reduce {lhs} ::= {rhs} → {pushes}, goto state {goto}");
            Outcome::Stepped(description, LastAction::Reduce)
        }
        Cell::Accept { .. } => Outcome::Accepted("accept ✓".to_string()),
    }
}

fn main() {
    let mut args = std::env::args().skip(1);
    let Some(path) = args.next() else {
        eprintln!("usage: parse-watch <file.vir> [grammar.grammar]");
        std::process::exit(1);
    };

    let grammar_path = match args.next() {
        Some(explicit) => explicit,
        None => ["virdant.grammar", "crates/virdant-parse/virdant.grammar"]
            .into_iter()
            .find(|candidate| Path::new(candidate).exists())
            .map(|candidate| candidate.to_string())
            .unwrap_or_else(|| {
                eprintln!(
                    "no virdant.grammar found — pass a grammar path as the second argument"
                );
                std::process::exit(1);
            }),
    };
    let grammar_text = std::fs::read_to_string(&grammar_path)
        .map_err(|error| format!("cannot read {grammar_path}: {error}"))
        .unwrap();
    let grammar_text = virdant_parse::grammar::parse_grammar(&grammar_text)
        .map_err(|error| format!("{error}"))
        .unwrap();
    let table_json = virdant_parse::grammar::table::render_table_json(&grammar_text)
        .map_err(|error| format!("{error}"))
        .unwrap();
    let tables: Tables = serde_json::from_str(&table_json).unwrap();
    let table = &tables.tables[0];

    let (name, text) = Source::load_file(&path);
    let source = Source::new(PackageId::new(0), text);
    let mut stream = match build_stream(&source) {
        Ok(stream) => stream,
        Err(error) => {
            eprintln!("{error} in {}", String::from_utf8_lossy(&name));
            std::process::exit(1);
        }
    };

    let mut stack = vec![StackEntry {
        state: 0,
        text: "▶ start".to_string(),
        token: None,
        node: true,
    }];
    let initial_stack = stack.clone();
    let initial_stream = stream.clone();

    if !std::io::stdin().is_terminal() {
        run_batch(table, &tables.productions, stack, stream);
        return;
    }

    let _raw = RawMode::new();
    let mut status = Status { text: String::new(), color: None, last: LastAction::None, step: 0 };
    let mut done = false;
    let mut history: Vec<Snapshot> = Vec::new();
    loop {
        let state_index = stack.last().map_or(0, |entry| entry.state);
        render(
            &stack,
            &tables.productions,
            state_index,
            &table.states[state_index],
            &stream,
            &status,
            true,
        );
        print!("{DIM}[→] step   [←] undo   [0] restart   [q] quit{RESET}");
        let _ = std::io::stdout().flush();
        match read_key() {
            Ok(Key::Right) => {
                if done {
                    continue;
                }
                history.push(Snapshot {
                    stack: stack.clone(),
                    stream: stream.clone(),
                    status: status.clone(),
                    done,
                });
                status = advance(table, &tables.productions, &mut stack, &mut stream, &mut done);
                status.step = history.len();
            }
            Ok(Key::Left) => {
                match history.pop() {
                    Some(snapshot) => {
                        stack = snapshot.stack;
                        stream = snapshot.stream;
                        status = snapshot.status;
                        done = snapshot.done;
                    }
                    None => {
                        status = Status {
                            text: "nothing to undo".to_string(),
                            color: Some(DIM),
                            last: LastAction::None,
                            step: 0,
                        };
                    }
                }
            }
            Ok(Key::Restart) => {
                stack = initial_stack.clone();
                stream = initial_stream.clone();
                status = Status { text: String::new(), color: None, last: LastAction::None, step: 0 };
                done = false;
                history.clear();
            }
            Ok(Key::Quit) | Err(_) => break,
            Ok(Key::Other) => {}
        }
    }
    println!();
}

fn advance(
    table: &TableData,
    productions: &[ProductionData],
    stack: &mut Vec<StackEntry>,
    stream: &mut VecDeque<StreamItem>,
    done: &mut bool,
) -> Status {
    match step(table, productions, stack, stream) {
        Outcome::Stepped(description, last) => {
            if std::env::var_os("PARSE_WATCH_TRACE").is_some() {
                eprintln!("{description}");
            }
            Status { text: description, color: None, last, step: 0 }
        }
        Outcome::Accepted(description) => {
            *done = true;
            Status { text: description, color: Some(BOLD), last: LastAction::Accept, step: 0 }
        }
        Outcome::Failed(description) => {
            *done = true;
            Status { text: description, color: Some(ERROR_COLOR), last: LastAction::None, step: 0 }
        }
    }
}

fn run_batch(
    table: &TableData,
    productions: &[ProductionData],
    mut stack: Vec<StackEntry>,
    mut stream: VecDeque<StreamItem>,
) {
    let mut status = Status { text: String::new(), color: None, last: LastAction::None, step: 0 };
    let mut done = false;
    let mut count = 0usize;
    loop {
        let state_index = stack.last().map_or(0, |entry| entry.state);
        render(
            &stack,
            productions,
            state_index,
            &table.states[state_index],
            &stream,
            &status,
            false,
        );
        if done {
            break;
        }
        status = advance(table, productions, &mut stack, &mut stream, &mut done);
        count += 1;
        status.step = count;
    }
}
