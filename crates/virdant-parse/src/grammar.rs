use logos::Logos;

pub mod table;

#[derive(Clone, Debug, PartialEq)]
pub struct Grammar {
    pub rules: Vec<Rule>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Rule {
    pub name: String,
    pub alternatives: Vec<Alternative>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Alternative(pub Vec<Item>);

#[derive(Clone, Debug, PartialEq)]
pub enum Item {
    T(String),
    Nt(String),
    Opt(Box<Item>),
    Star(Box<Item>),
    Plus(Box<Item>),
    Group(Vec<Item>),
}

#[derive(Copy, Clone, Debug, PartialEq)]
pub enum Suffix {
    Opt,
    Star,
    Plus,
}

#[derive(Clone, Debug, PartialEq)]
pub struct GrammarError {
    pub offset: usize,
    pub message: String,
}

impl std::fmt::Display for GrammarError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "grammar error at byte {}: {}", self.offset, self.message)
    }
}

impl std::error::Error for GrammarError {}

#[derive(Logos, Clone, Debug, PartialEq)]
#[logos(skip r"[ \t\r\n]+", skip(r"//[^\n]*", allow_greedy = true))]
pub enum Tok {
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
                    offset: lexer.span().start,
                    message: "unexpected character".to_string(),
                })
            }
        }
    }
    Ok(tokens)
}

pub fn parse_grammar(text: &str) -> Result<Grammar, GrammarError> {
    let tokens = tokenize(text)?;
    crate::grammar_parser::GrammarParser::new()
        .parse(tokens)
        .map_err(|error| GrammarError {
            offset: 0,
            message: format!("{error:?}"),
        })
}
