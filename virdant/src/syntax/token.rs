//! Logos-based lexer for Virdant: the `Token` enum (literals,
//! punctuation, operators, groupings, keywords), the `KEYWORDS` list,
//! and a `Lexer`/`tokenize` entry point yielding spanned tokens, with
//! unit tests for numeric literal underscore rules.

use logos::Logos;
use logos::SpannedIter;

use crate::common::source::Source;
use crate::common::source::SourceOffset;
use crate::diagnostics::{self, Diagnostic};

#[derive(Clone, Copy, PartialEq, Eq, Default, Debug)]
pub struct TokenError;

#[rustfmt::skip]
#[derive(Logos, Copy, Clone, Debug, PartialEq)]
// Tabs are skipped here rather than lexed as tokens: dropping them
// keeps a stray tab from cascading into parse errors. `parse`
// (syntax/parsing.rs) flags them by scanning the source text instead.
#[logos(skip br"[ \n\t]+", skip br"//[^\n]*", error = TokenError)]
#[repr(u16)]
pub enum Token {
    // Literals
    #[regex(br"[_a-zA-Z][_a-zA-Z0-9]*")]
    Ident = 1,

    // Nat: decimal, binary, or hex literals with optional underscores
    // Underscores can separate digits but not appear consecutively
    #[regex(br"[0-9]([_]?[0-9])*")]
    #[regex(br"0b[0-1]([_]?[0-1])*")]
    #[regex(br"0x[0-9a-fA-F]([_]?[0-9a-fA-F])*")]
    Nat,

    // Docstrings
    #[regex(br"//>[^\n]*")]
    DocComment,
    #[regex(br"//![^\n]*")]
    DocBang,

    // Word: Nat with w<width> suffix (width does NOT allow underscores)
    #[regex(br"[0-9]([_]?[0-9])*w[0-9]+")]
    #[regex(br"0b[0-1]([_]?[0-1])*w[0-9]+")]
    #[regex(br"0x[0-9a-fA-F]([_]?[0-9a-fA-F])*w[0-9]+")]
    Word,

    // String literal: any bytes except `"` and `\` verbatim, or a
    // C-style escape — single-character (`\a \b \e \f \n \r \t \v`,
    // `\\ \' \" \?`), octal (`\0` through `\777`), or hex (`\xNN`,
    // exactly two hex digits).  The escapes are decoded when a string
    // literal's bytes are consumed (see `util::decode_string_escapes`).
    #[regex(br#""([^"\\]|\\[abefnrtv\\'"?]|\\x[0-9a-fA-F]{2}|\\[0-7]{1,3})*""#)]
    Str,

    // Punctuation
    #[token(b";")]   Semi,
    #[token(b".")]   Dot,
    #[token(b"..")]  DotDot,
    #[token(b"::")]  ColonColon,
    #[token(b"=")]   Eq,
    #[token(b"==")]  EqEq,
    #[token(b"!=")]  BangEq,
    #[token(b":=")]  EqColon,
    #[token(b":=:")] EqColoneq,
    #[token(b"#=#")] OpAttach,
    #[token(b"#=")]  OpStrongDriver,
    #[token(b"#-")]  OpWeakDriver,
    #[token(b"<=")]  LtEq,
    #[token(b"=>")]  FatArrow,
    #[token(b"->")]  Arrow,
    #[token(b":")]   Colon,
    #[token(b",")]   Comma,
    #[token(b"$")]   Dollar,
    #[token(b"#")]   Hash,
    #[token(b"@")]   At,
    #[token(b"?")]   Question,

    // Operators
    #[token(b"+")]   Add,
    #[token(b"+.")]  AddCarry,
    #[token(b"-")]   Sub,
    #[token(b"-.")]  SubBorrow,
    #[token(b"<")]   Lt,
    #[token(b">")]   Gt,
    #[token(b">=")]  GtEq,
    #[token(b"&&")]  AndAnd,
    #[token(b"&")]   And,
    #[token(b"||")]  PipePipe,
    #[token(b"|")]   Pipe,
    #[token(b"!")]   Bang,
    #[token(b"~")]   Tilde,
    #[token(b"^")]   Hat,
    #[token(b"^^")]  HatHat,

    // Groupings
    #[token(b"(")]   ParenLeft,
    #[token(b")")]   ParenRight,
    #[token(b"{")]   CurlyLeft,
    #[token(b"}")]   CurlyRight,
    #[token(b"[")]   BracketLeft,
    #[token(b"]")]   BracketRight,

    // Keywords
    #[token(b"pub")]       KwPub,
    #[token(b"export")]    KwExport,
    #[token(b"import")]    KwImport,
    #[token(b"mod")]       KwMod,
    #[token(b"ext")]       KwExt,
    #[token(b"builtin")]   KwBuiltin,
    #[token(b"type")]      KwType,
    #[token(b"union")]     KwUnion,
    #[token(b"struct")]    KwStruct,
    #[token(b"enum")]      KwEnum,
    #[token(b"fn")]        KwFn,
    #[token(b"width")]     KwWidth,
    #[token(b"incoming")]  KwIncoming,
    #[token(b"outgoing")]  KwOutgoing,
    #[token(b"bus")]       KwBus,
    #[token(b"net")]       KwNet,
    #[token(b"tap")]       KwTap,
    #[token(b"reg")]       KwReg,
    #[token(b"memory")]    KwMemory,
    #[token(b"wire")]      KwWire,
    #[token(b"submod")]    KwSubmod,
    #[token(b"on")]        KwOn,
    #[token(b"async")]     KwAsync,
    #[token(b"of")]        KwOf,
    #[token(b"socket")]    KwSocket,
    #[token(b"forward")]   KwForward,
    #[token(b"reverse")]   KwReverse,
    #[token(b"if")]        KwIf,
    #[token(b"it")]        KwIt,
    #[token(b"else")]      KwElse,
    #[token(b"when")]      KwWhen,
    #[token(b"with")]      KwWith,
    #[token(b"match")]     KwMatch,
    #[token(b"let")]       KwLet,
    #[token(b"unused")]    KwUnused,
    #[token(b"initial")]   KwInitial,
    #[token(b"true")]      KwTrue,
    #[token(b"false")]     KwFalse,
    #[token(b"dontcare")]  KwDontcare,
    #[token(b"dyn")]       KwDyn,
    #[token(b"dependson")]  KwDependsOn,
    #[token(b"where")]      KwWhere,
    #[token(b"platform")]  KwPlatform,
    #[token(b"for")]       KwFor,
    #[token(b"default")]   KwDefault,
    #[token(b"self")]      KwSelf,

    // Unused
    #[token(b"/*")]        SlashStar,
    #[token(b"*/")]        StarSlash,

    Error,
}

/// The list of all keyword strings recognized by the lexer.
/// Used by downstream checks (e.g. to reject a package name that
/// collides with a keyword).
pub const KEYWORDS: &[&str] = &[
    "pub", "export", "import", "mod", "ext", "builtin",
    "type", "union", "struct", "enum", "fn",
    "width", "incoming", "outgoing", "bus", "net", "tap",
    "reg", "memory", "wire", "submod", "on", "of",
    "socket", "forward", "reverse",
    "if", "it", "else", "when",
    "match", "let", "unused", "initial",
    "true", "false", "dontcare", "dependson", "where",
    "platform", "for", "default", "self",
];

impl std::fmt::Display for Token {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "{:?}", self)
    }
}

pub struct Lexer<'input> {
    token_stream: SpannedIter<'input, Token>,
    source: &'input Source,
    diagnostics: Vec<Diagnostic>,
}

impl<'input> Lexer<'input> {
    pub fn take_diagnostics(&mut self) -> Vec<Diagnostic> {
        std::mem::take(&mut self.diagnostics)
    }
}

impl<'input> Iterator for Lexer<'input> {
    type Item = Result<(SourceOffset, Token, SourceOffset), TokenError>;

    fn next(&mut self) -> Option<Self::Item> {
        self.token_stream
            .next()
            .map(|(token, span)| {
                let start = SourceOffset(span.start as u32);
                let end = SourceOffset(span.end as u32);
                let token = match token {
                    Ok(token) => token,
                    Err(TokenError) => {
                        let text = self.source.text()[span.start..span.end].to_owned();
                        let diagnostic = Diagnostic::new(
                            self.source.to_region(start, end),
                            diagnostics::SyntaxError {
                                message: format!("Erroneous token: {text:?}").into(),
                            },
                        );
                        self.diagnostics.push(diagnostic);
                        Token::Error
                    }
                };
                Ok((start, token, end))
            })
    }
}

pub fn tokenize<'input>(source: &'input Source) -> Lexer<'input> {
    Lexer {
        token_stream: Token::lexer(source.text()).spanned(),
        source,
        diagnostics: vec![],
    }
}
