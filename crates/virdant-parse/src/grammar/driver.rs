use std::collections::VecDeque;
use std::path::PathBuf;

use bstr::BStr;
use bstr::ByteSlice;

use crate::common::source::Source;
use crate::grammar::table::Cell;
use crate::grammar::table::ProductionData;
use crate::grammar::table::SymbolData;
use crate::grammar::table::Table;
use crate::grammar::table::Tables;
use crate::grammar::Grammar;
use crate::token::Token;
use crate::token::tokenize;

#[derive(Clone)]
pub struct StreamItem {
    pub gap: String,
    pub terminal: String,
    pub text: String,
    pub token: Option<Token>,
}

#[derive(Clone)]
pub struct StackEntry {
    pub state: usize,
    pub text: String,
    pub token: Option<Token>,
    pub node: bool,
}

#[derive(Clone, Copy)]
pub enum StepAction {
    Shift,
    Reduce,
}

pub enum StepOutcome {
    Stepped(String, StepAction),
    Accepted(String),
    Failed(String),
}

pub struct RunOutcome {
    pub steps: usize,
    pub failure: Option<String>,
}

const STEP_LIMIT: usize = 1_000_000;
const TOKEN_TEXT_LIMIT: usize = 20;

fn truncate_token_text(text: &str) -> String {
    if text.chars().count() <= TOKEN_TEXT_LIMIT {
        text.to_string()
    } else {
        let mut truncated: String = text.chars().take(TOKEN_TEXT_LIMIT - 1).collect();
        truncated.push('…');
        truncated
    }
}

pub fn load_grammar(explicit: Option<String>) -> Result<(PathBuf, Grammar), String> {
    let path = match explicit {
        Some(explicit) => PathBuf::from(explicit),
        None => ["virdant.grammar", "crates/virdant-parse/virdant.grammar"]
            .into_iter()
            .map(PathBuf::from)
            .find(|path| path.exists())
            .ok_or("no virdant.grammar found — pass a grammar path")?,
    };
    let text = std::fs::read_to_string(&path)
        .map_err(|error| format!("cannot read {}: {error}", path.display()))?;
    let grammar = super::parse_grammar(&text).map_err(|error| error.to_string())?;
    Ok((path, grammar))
}

pub fn build_tables(grammar: &Grammar) -> Result<Tables, String> {
    let json = super::table::render_table_json(grammar)?;
    serde_json::from_str(&json).map_err(|error| format!("{error}"))
}

pub fn terminal_name(token: Token, text: &str) -> Option<String> {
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

fn gap_text(text: &BStr, start: usize, end: usize) -> String {
    text[start..end].to_str_lossy().into_owned()
}

pub fn build_stream(source: &Source) -> Result<VecDeque<StreamItem>, String> {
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
                text: truncate_token_text(&token_text),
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

pub fn step(
    table: &Table,
    productions: &[ProductionData],
    stack: &mut Vec<StackEntry>,
    stream: &mut VecDeque<StreamItem>,
) -> StepOutcome {
    let state = stack.last().map_or(0, |entry| entry.state);
    let Some(item) = stream.front() else {
        return StepOutcome::Failed("stream exhausted".to_string());
    };
    let Some(cells) = table.states[state].actions.get(&item.terminal) else {
        let stack_text = stack
            .iter()
            .map(|entry| {
                if entry.node {
                    format!("«{}»", entry.text)
                } else {
                    entry.text.clone()
                }
            })
            .collect::<Vec<_>>()
            .join(" ");
        return StepOutcome::Failed(format!(
            "no action for {} in state {} — stack: {stack_text}",
            item.terminal, state
        ));
    };
    let cell = cells
        .iter()
        .find(|cell| matches!(cell, Cell::Shift(_)))
        .copied()
        .or_else(|| cells.first().copied())
        .unwrap();
    match cell {
        Cell::Shift(shift) => {
            let item = stream.pop_front().unwrap();
            let description = format!("shift {} → state {}", item.terminal, shift);
            stack.push(StackEntry {
                state: shift,
                text: item.text,
                token: item.token,
                node: false,
            });
            StepOutcome::Stepped(description, StepAction::Shift)
        }
        Cell::Reduce(reduce) => {
            let production = &productions[reduce];
            let count = production.rhs.len();
            if count > stack.len() {
                return StepOutcome::Failed(format!(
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
                return StepOutcome::Failed(format!("no goto for {lhs} in state {top}"));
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
            StepOutcome::Stepped(description, StepAction::Reduce)
        }
        Cell::Accept => StepOutcome::Accepted("accept ✓".to_string()),
    }
}

fn render_symbol(symbol: &SymbolData) -> String {
    match symbol {
        SymbolData::Terminal { terminal } => terminal.clone(),
        SymbolData::Nonterminal { nonterminal } => nonterminal.display(),
    }
}

pub fn run(table: &Table, productions: &[ProductionData], source: &Source) -> RunOutcome {
    let mut stack = vec![StackEntry {
        state: 0,
        text: "▶ start".to_string(),
        token: None,
        node: true,
    }];
    let mut stream = match build_stream(source) {
        Ok(stream) => stream,
        Err(message) => return RunOutcome { steps: 0, failure: Some(message) },
    };
    let mut steps = 0usize;
    loop {
        if steps >= STEP_LIMIT {
            return RunOutcome {
                steps,
                failure: Some(format!("exceeded {STEP_LIMIT} steps")),
            };
        }
        match step(table, productions, &mut stack, &mut stream) {
            StepOutcome::Stepped(_, _) => steps += 1,
            StepOutcome::Accepted(_) => {
                return RunOutcome { steps, failure: None };
            }
            StepOutcome::Failed(message) => {
                return RunOutcome { steps, failure: Some(message) };
            }
        }
    }
}
