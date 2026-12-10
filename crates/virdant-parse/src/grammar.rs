use std::collections::BTreeSet;

use logos::Logos;

pub mod driver;
pub mod table;

#[derive(Clone, Debug, PartialEq)]
pub struct Grammar {
    pub tokens: Vec<TokenDecl>,
    pub rules: Vec<Rule>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum TokenDeclKind {
    Kind(String),
    Literal(String),
}

#[derive(Clone, Debug, PartialEq)]
pub struct TokenDecl {
    pub kind: TokenDeclKind,
    pub span: (usize, usize),
}

impl TokenDeclKind {
    pub fn text(&self) -> &str {
        match self {
            TokenDeclKind::Kind(name) => name,
            TokenDeclKind::Literal(text) => text,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Rule {
    pub name: String,
    pub alternatives: Vec<Alternative>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Alternative(pub Vec<Atom>);

#[derive(Clone, Debug, PartialEq)]
pub struct Atom {
    pub item: Item,
    pub suffix: Option<Suffix>,
    pub span: (usize, usize),
}

#[derive(Clone, Debug, PartialEq)]
pub enum Item {
    T(String),
    Nt(String),
    Group(Vec<Alternative>),
}

#[derive(Copy, Clone, Debug, PartialEq)]
pub enum Suffix {
    Opt,
    Star,
    Plus,
}

#[derive(Clone, Debug, PartialEq)]
pub struct GrammarError {
    pub line: usize,
    pub message: String,
}

pub fn line_of(text: &str, offset: usize) -> usize {
    1 + text
        .as_bytes()
        .iter()
        .take(offset.min(text.len()))
        .filter(|byte| **byte == b'\n')
        .count()
}

impl std::fmt::Display for GrammarError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "grammar error at line {}: {}", self.line, self.message)
    }
}

impl std::error::Error for GrammarError {}

#[derive(Logos, Clone, Debug, PartialEq)]
#[logos(skip r"[ \t\r\n]+", skip(r"//[^\n]*", allow_greedy = true))]
pub enum Tok {
    #[token("token")]
    TokenKw,
    #[regex(r"[a-zA-Z_][a-zA-Z0-9_]*", |lex| lex.slice().to_string())]
    Ident(String),

    #[regex(r#""[^"\n]*""#, |lex| lex.slice()[1..lex.slice().len() - 1].to_string())]
    Str(String),

    #[token(":=")]
    Assign,
    #[token("|")]
    Pipe,
    #[token("?")]
    Question,
    #[token("*")]
    Star,
    #[token("+")]
    Plus,
    #[token("(")]
    LParen,
    #[token(")")]
    RParen,
    #[token(";")]
    Semicolon,
}

pub fn tokenize(text: &str) -> Result<Vec<(usize, Tok, usize)>, GrammarError> {
    let mut tokens = Vec::new();
    let mut lexer = Tok::lexer(text);
    while let Some(item) = lexer.next() {
        match item {
            Ok(tok) => tokens.push((lexer.span().start, tok, lexer.span().end)),
            Err(()) => {
                return Err(GrammarError {
                    line: line_of(text, lexer.span().start),
                    message: "unexpected character".to_string(),
                })
            }
        }
    }
    Ok(tokens)
}

pub fn parse_grammar(text: &str) -> Result<Grammar, GrammarError> {
    let tokens = tokenize(text)?;
    let grammar = crate::grammar_parser::GrammarParser::new()
        .parse(tokens)
        .map_err(|error| {
            let offset = match &error {
                lalrpop_util::ParseError::UnrecognizedToken { token, .. } => token.0,
                lalrpop_util::ParseError::UnrecognizedEof { location, .. } => *location,
                lalrpop_util::ParseError::InvalidToken { location } => *location,
                lalrpop_util::ParseError::ExtraToken { token } => token.0,
                lalrpop_util::ParseError::User { .. } => 0,
            };
            let line = line_of(text, offset);
            let message = match &error {
                lalrpop_util::ParseError::UnrecognizedToken { token, expected } => format!(
                    "unexpected {:?}, expected one of: {}",
                    token.1,
                    expected.join(", ")
                ),
                lalrpop_util::ParseError::UnrecognizedEof { expected, .. } => format!(
                    "unexpected end of input, expected one of: {}",
                    expected.join(", ")
                ),
                lalrpop_util::ParseError::ExtraToken { token } => format!("extra token {token:?}"),
                lalrpop_util::ParseError::InvalidToken { .. } => "invalid token".to_string(),
                lalrpop_util::ParseError::User { error } => format!("{error}"),
            };
            GrammarError { line, message }
        })?;
    grammar.validate(text)?;
    Ok(grammar)
}

impl Grammar {
    pub fn validate(&self, text: &str) -> Result<(), GrammarError> {
        let mut declared: BTreeSet<&str> = BTreeSet::new();
        for decl in &self.tokens {
            let name = decl.kind.text();
            if declared.contains(name) {
                return Err(GrammarError {
                    line: line_of(text, decl.span.0),
                    message: format!("duplicate token declaration {name:?}"),
                });
            }
            declared.insert(name);
        }

        let mut rule_names: BTreeSet<&str> = BTreeSet::new();
        for rule in &self.rules {
            if !rule_names.insert(rule.name.as_str()) {
                return Err(GrammarError {
                    line: line_of(text, 0),
                    message: format!("duplicate rule {:?}", rule.name),
                });
            }
        }

        for decl in &self.tokens {
            let TokenDeclKind::Kind(name) = &decl.kind else {
                continue;
            };
            if rule_names.contains(name.as_str()) {
                return Err(GrammarError {
                    line: line_of(text, decl.span.0),
                    message: format!("token {name:?} conflicts with a rule of the same name"),
                });
            }
        }

        let kind_names: BTreeSet<&str> = self
            .tokens
            .iter()
            .filter_map(|decl| match &decl.kind {
                TokenDeclKind::Kind(name) => Some(name.as_str()),
                TokenDeclKind::Literal(_) => None,
            })
            .collect();

        for rule in &self.rules {
            for alternative in &rule.alternatives {
                for atom in &alternative.0 {
                    self.validate_atom(
                        atom,
                        text,
                        &rule.name,
                        &declared,
                        &kind_names,
                        &rule_names,
                    )?;
                }
            }
        }

        Ok(())
    }

    fn validate_atom(
        &self,
        atom: &Atom,
        source: &str,
        rule_name: &str,
        declared: &BTreeSet<&str>,
        kind_names: &BTreeSet<&str>,
        rule_names: &BTreeSet<&str>,
    ) -> Result<(), GrammarError> {
        match &atom.item {
            Item::T(text) => {
                if !declared.contains(text.as_str()) {
                    return Err(GrammarError {
                        line: line_of(source, atom.span.0),
                        message: format!("undeclared token {text:?} in rule {rule_name:?}"),
                    });
                }
            }
            Item::Nt(name) => {
                if !kind_names.contains(name.as_str()) && !rule_names.contains(name.as_str()) {
                    return Err(GrammarError {
                        line: line_of(source, atom.span.0),
                        message: format!(
                            "undeclared reference {name:?} in rule {rule_name:?}: not a declared token or rule"
                        ),
                    });
                }
            }
            Item::Group(alternatives) => {
                if alternatives.iter().any(|alternative| alternative.0.is_empty()) {
                    return Err(GrammarError {
                        line: line_of(source, atom.span.0),
                        message: format!("empty alternative in group in rule {rule_name:?}"),
                    });
                }
                for alternative in alternatives {
                    for atom in &alternative.0 {
                        self.validate_atom(
                            atom,
                            source,
                            rule_name,
                            declared,
                            kind_names,
                            rule_names,
                        )?;
                    }
                }
            }
        }
        Ok(())
    }
}
