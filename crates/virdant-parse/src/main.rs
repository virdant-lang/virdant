use bstr::BStr;
use bstr::ByteSlice;

use clap::Parser;
use serde_json::json;

use virdant_parse::common::source::Source;
use virdant_parse::common::source::SourceOffset;
use virdant_parse::package::PackageId;
use virdant_parse::token::Token;
use virdant_parse::token::tokenize;

#[derive(Parser)]
#[command(name = "virdant-parse")]
struct Args {
    #[command(subcommand)]
    command: Command,
}

#[derive(clap::Subcommand)]
enum Command {
    Tokenize {
        path: String,
        #[arg(long)]
        color: bool,
        #[arg(long)]
        json: bool,
        #[arg(long)]
        strip_comments: bool,
    },
    Grammar {
        path: String,
        #[arg(long)]
        table: bool,
        #[arg(long, requires = "table")]
        json: bool,
    },
}

const RESET: &str = "\x1b[0m";

fn main() {
    let args = Args::parse();

    match args.command {
        Command::Grammar { path, table, json } => {
            let (_name, text) = Source::load_file(&path);
            match virdant_parse::grammar::parse_grammar(text.to_str().unwrap()) {
                Ok(grammar) => {
                    if table {
                        let rendered = if json {
                            virdant_parse::grammar::table::render_table_json(&grammar)
                        } else {
                            virdant_parse::grammar::table::render_table(&grammar)
                        };
                        match rendered {
                            Ok(table) => println!("{table}"),
                            Err(error) => {
                                eprintln!("{error}");
                                std::process::exit(1);
                            }
                        }
                    } else {
                        println!("{grammar:#?}");
                    }
                }
                Err(error) => {
                    eprintln!("{error}");
                    std::process::exit(1);
                }
            }
        }
        Command::Tokenize { path, color, json, strip_comments } => {
            let (_name, text) = Source::load_file(&path);
            let source = Source::new(PackageId::new(0), text);
            let mut lexer = tokenize(&source);
            let tokens = collect_tokens(&mut lexer, strip_comments);
            if json {
                tokenize_json(&source, &tokens);
            } else if color {
                tokenize_color(&source, &tokens);
            } else {
                tokenize_list(&source, &tokens);
            }
            let diagnostics = lexer.take_diagnostics();
            if !diagnostics.is_empty() {
                eprintln!("{} lexical error(s) in {}", diagnostics.len(), path);
                std::process::exit(1);
            }
        }
    }
}

fn line_col(source: &Source, offset: usize) -> (usize, usize) {
    let text = &source.text()[..offset];
    let line = text.iter().filter(|&&byte| byte == b'\n').count() + 1;
    let line_start = text.rfind(b"\n").map_or(0, |index| index + 1);
    (line, offset - line_start + 1)
}

fn collect_tokens(
    lexer: &mut virdant_parse::token::Lexer,
    strip_comments: bool,
) -> Vec<(SourceOffset, Token, SourceOffset)> {
    lexer
        .by_ref()
        .filter_map(|item| item.ok())
        .filter(|(_, token, _)| {
            !(strip_comments && matches!(token, Token::Comment | Token::DocComment | Token::DocBang))
        })
        .collect()
}

fn tokenize_json(source: &Source, tokens: &[(SourceOffset, Token, SourceOffset)]) {
    let tokens = tokens
        .iter()
        .map(|&(start, token, end)| {
            let start = start.0 as usize;
            let end = end.0 as usize;
            let text = source.text()[start..end].to_str_lossy().into_owned();
            let (line, column) = line_col(source, start);
            json!({
                "kind": format!("{token:?}"),
                "text": text,
                "length": end - start,
                "offset": start,
                "linecol": [line, column],
            })
        })
        .collect::<Vec<_>>();
    println!("{}", serde_json::to_string_pretty(&tokens).unwrap());
}

fn tokenize_list(source: &Source, tokens: &[(SourceOffset, Token, SourceOffset)]) {
    for &(start, token, end) in tokens {
        let text = BStr::new(&source.text()[start.0 as usize..end.0 as usize]);
        println!("{:?} {}..{} \x1b[90m{}\x1b[0m", token, start.0, end.0, text);
    }
}

fn tokenize_color(source: &Source, tokens: &[(SourceOffset, Token, SourceOffset)]) {
    let text = source.text();
    let mut cursor = 0usize;
    for &(start, token, end) in tokens {
        let start = start.0 as usize;
        let end = end.0 as usize;
        print!("{}", &text[cursor..start]);
        let token_text = &text[start..end];
        let (first, rest) = token_text.split_at(1);
        print!("{}\x1b[1m{}\x1b[22m{}{RESET}", color_for(token), BStr::new(first), BStr::new(rest));
        cursor = end;
    }
    print!("{}", &text[cursor..]);
}

fn color_for(token: Token) -> &'static str {
    match token {
        Token::Comment => "\x1b[38;5;246;48;5;237m",
        Token::DocComment | Token::DocBang => "\x1b[1;38;5;246;48;5;239m",
        Token::Nat | Token::Word | Token::Str => "\x1b[38;5;80;48;5;17m",
        Token::Ident => "\x1b[38;5;179;48;5;58m",
        Token::Error => "\x1b[1;38;5;231;48;5;124m",
        Token::Add
        | Token::AddCarry
        | Token::Sub
        | Token::SubBorrow
        | Token::Lt
        | Token::LtEq
        | Token::Gt
        | Token::GtEq
        | Token::EqEq
        | Token::BangEq
        | Token::EqColon
        | Token::EqColoneq
        | Token::OpAttach
        | Token::OpStrongDriver
        | Token::OpWeakDriver
        | Token::FatArrow
        | Token::Arrow
        | Token::AndAnd
        | Token::And
        | Token::PipePipe
        | Token::Pipe
        | Token::Bang
        | Token::Tilde
        | Token::Hat
        | Token::HatHat => "\x1b[38;5;176;48;5;53m",
        Token::KwPub
        | Token::KwExport
        | Token::KwImport
        | Token::KwMod
        | Token::KwExt
        | Token::KwBuiltin
        | Token::KwType
        | Token::KwUnion
        | Token::KwStruct
        | Token::KwEnum
        | Token::KwFn
        | Token::KwWidth
        | Token::KwIncoming
        | Token::KwOutgoing
        | Token::KwBus
        | Token::KwNet
        | Token::KwTap
        | Token::KwReg
        | Token::KwMemory
        | Token::KwWire
        | Token::KwSubmod
        | Token::KwOn
        | Token::KwAsync
        | Token::KwOf
        | Token::KwSocket
        | Token::KwForward
        | Token::KwReverse
        | Token::KwIf
        | Token::KwIt
        | Token::KwElse
        | Token::KwWhen
        | Token::KwWith
        | Token::KwMatch
        | Token::KwLet
        | Token::KwUnused
        | Token::KwInitial
        | Token::KwTrue
        | Token::KwFalse
        | Token::KwDontcare
        | Token::KwDyn
        | Token::KwDependsOn
        | Token::KwWhere
        | Token::KwPlatform
        | Token::KwFor
        | Token::KwDefault
        | Token::KwSelf => "\x1b[38;5;114;48;5;22m",
        _ => "\x1b[38;5;250;48;5;240m",
    }
}
