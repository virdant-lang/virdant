//! The `Parsing` structure owning the parsed AST (payloads, spans,
//! parents, child counts, errors) and the interned string table, plus
//! the `parse` entry point running the LALRPOP `PackageParser` and
//! fixing up parent links, with diagnostics, root/`ast_node` lookup,
//! and a positional `at` query.

use bstr::{BStr, BString};
use bstr::ByteSlice as _;

use indexmap::IndexSet;

use crate::common::Id;
use crate::diagnostics::{self, Diagnostic};
use crate::package::PackageId;
use crate::common::source::{LineCol, Region, Source, SourceOffset, Span};
use crate::syntax::ast::{AstNode, AstNodeId};
use crate::syntax::payload::AstNodePayload;
use crate::syntax::parsing::grammar::PackageParser;
use crate::syntax::token::{Token, TokenError, tokenize};

lalrpop_util::lalrpop_mod!(grammar, "/syntax/virdant.rs");

pub type ParseError = lalrpop_util::ErrorRecovery<SourceOffset, Token, TokenError>;

/// A handle to a span recorded during parsing. Grammar actions only see
/// raw byte offsets (`@L`/`@R`): `record_span` stores the offset pair
/// and hands back this id. Payloads (`Ident::span`, `Socket::name_span`)
/// hold a `SpanId` until asked — `Parsing::span` resolves it against the
/// converted table. No line-col conversion happens during the parse;
/// all recorded offsets are converted in one linear sweep at the end.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SpanId(Id);

#[derive(Debug)]
pub struct Parsing {
    pub(super) source: Source,
    pub(super) strings: Vec<BString>,
    pub(super) payloads: Vec<AstNodePayload>,
    /// Node spans, resolved to line-cols by the end-of-parse pass.
    pub(super) spans: Vec<Span>,
    /// Line-col spans for every `SpanId` recorded during the parse.
    /// Payloads (`Ident::span`, `Socket::name_span`) hold `SpanId`s and
    /// resolve through here at query time via `Parsing::span`.
    pub(super) span_table: Vec<Span>,
    pub(super) parents: Vec<AstNodeId>,
    pub(super) num_children: Vec<u16>,
    pub(super) errors: Vec<AstNodeId>,
    pub(super) error_data: Vec<ParseError>,
    pub(super) docstring_diagnostics: Vec<Diagnostic>,
    pub(super) tab_diagnostics: Vec<Diagnostic>,
    pub(super) indentation_diagnostics: Vec<Diagnostic>,
    pub(super) trailing_space_diagnostics: Vec<Diagnostic>,
    pub(super) lex_diagnostics: Vec<Diagnostic>,
}

/// Everything the LALRPOP grammar actions write while parsing. This is
/// parse-local state, owned by `parse` as a local: spans are recorded
/// as raw byte offsets (`span_ranges`/`node_span_ids`) and the whole
/// struct is consumed at the end of the parse, converted to line-cols
/// in one linear pass, and frozen into a `Parsing`.
pub(super) struct ParseState {
    source: Source,
    /// Interned strings, in first-seen order. Doubles as the string
    /// table (`Parsing::strings`) and the O(1) dedup index.
    strings: IndexSet<BString>,
    payloads: Vec<AstNodePayload>,
    num_children: Vec<u16>,
    errors: Vec<AstNodeId>,
    error_data: Vec<ParseError>,
    docstring_diagnostics: Vec<Diagnostic>,
    tab_diagnostics: Vec<Diagnostic>,
    indentation_diagnostics: Vec<Diagnostic>,
    trailing_space_diagnostics: Vec<Diagnostic>,
    /// Per-node span handle, in node order.
    node_span_ids: Vec<SpanId>,
    /// Raw (start, end) byte offsets for every span recorded during the
    /// parse — node spans and payload spans alike. Indexed by `SpanId`.
    span_ranges: Vec<(SourceOffset, SourceOffset)>,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct InternedString {
    package: PackageId,
    id: usize,
}

impl InternedString {
    pub fn package(&self) -> PackageId {
        self.package
    }
}

impl std::fmt::Debug for InternedString {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "InternedString {:?}#{}", self.package, self.id)
    }
}

#[cfg(test)]
#[test]
fn test_parse() {
    let text = b"mod Top {
    incoming inp : Bit;
    outgoing out : Bit;

    out := inp;
}
";
    let table = crate::package::PackageTable::new(vec!["builtin".into(), "top".into()]);
    let source = Source::new(table.id(b"top"[..].into()).unwrap(), text.into());
    let _ = parse(&source);
}

pub fn parse(source: &Source) -> Parsing {
    let mut state = ParseState::new(source);

    // Regions for the pre-scan diagnostics are built directly from the
    // line/column the scan is already tracking — no offset→linecol
    // conversion here. (Those conversions happen once, at the end of
    // the parse, for the spans recorded by the grammar.)
    let linecol_region = |line_no: usize, start_col: usize, end_col: usize| -> Region {
        Region::new(
            source.package(),
            Span::new(LineCol::new(line_no, start_col), LineCol::new(line_no, end_col)),
        )
    };

    // Tabs are skipped by the lexer (see `token.rs`) so a stray tab cannot
    // cascade into parse errors. Scan the raw source and flag each line
    // containing a tab, pointing at its first tab.
    let mut line_has_tab = false;
    let (mut tab_line, mut tab_col) = (1usize, 1usize);
    for (_i, byte) in source.text().iter().enumerate() {
        if *byte == b'\t' {
            if !line_has_tab {
                line_has_tab = true;
                let region = linecol_region(tab_line, tab_col, tab_col + 1);
                let diagnostic = Diagnostic::new(
                    region,
                    diagnostics::FormattingError {
                        message: "Tabs are not allowed in Virdant. Use 4 spaces instead.".into(),
                    },
                );
                state.tab_diagnostics.push(diagnostic);
            }
        }
        if *byte == b'\n' {
            line_has_tab = false;
            tab_line += 1;
            tab_col = 1;
        } else {
            tab_col += 1;
        }
    }

    // Every line containing at least one token must begin with a number of
    // spaces which is a multiple of 4. Blank lines and comment-only lines
    // are exempt. Scan the raw source line by line and flag each offending
    // line, spanning its leading whitespace.
    //
    // The same scan enforces the doc-comment block layout rules. An
    // item doc block is a maximal run of consecutive lines starting
    // with `//>` in the same column. Once a block is open, the next
    // line must be another `//>` line in the same column or a line
    // whose first token is in the block's column — that token line
    // terminates the block and is what the block documents. Blank
    // lines, regular comments, `//!` lines, other columns, and end of
    // file are all errors while an item doc block is open.
    //
    // A `//!` run is a maximal run of consecutive `//!` lines, each of
    // which must be in column 1. `//!` is a suffix of the very start of
    // the file — it prefixes nothing — so nothing is demanded after a
    // `//!` run: a blank line, a regular comment, an item doc line, or
    // a token all simply end it. The one violation is a blank line
    // separating two `//!` lines: it is flagged once the second `//!`
    // line appears, blamed on the blank.
    let mut line_no: usize = 1;
    // Open `//>` doc block: (column, line number, end column).
    let mut item_block: Option<(usize, usize, usize)> = None;
    // Open `//!` package doc run.
    let mut package_open = false;
    // Blank line seen since the last `//!` line, pending: an error iff
    // another `//!` line follows.
    let mut package_blank: Option<(usize, usize)> = None;
    for raw_line in source.text().split_str(b"\n") {
        let line = if raw_line.last() == Some(&b'\r') {
            &raw_line[..raw_line.len() - 1]
        } else {
            raw_line
        };
        let mut spaces = 0;
        while spaces < line.len() && line[spaces] == b' ' {
            spaces += 1;
        }
        let blank = spaces == line.len();
        let comment = !blank && line.len() >= spaces + 2 && &line[spaces..spaces + 2] == b"//";
        if !blank && !comment && spaces % 4 != 0 {
            let region = linecol_region(line_no, 1, spaces + 1);
            let diagnostic = Diagnostic::new(
                region,
                diagnostics::FormattingError {
                    message: "Line must be indented by a multiple of 4 spaces".into(),
                },
            );
            state.indentation_diagnostics.push(diagnostic);
        }

        // Trailing spaces are a warning. Flag each line ending in spaces,
        // spanning the trailing whitespace.
        let mut trailing = 0;
        while trailing < line.len() && line[line.len() - 1 - trailing] == b' ' {
            trailing += 1;
        }
        if trailing > 0 {
            let region = linecol_region(line_no, line.len() - trailing + 1, line.len() + 1);
            let diagnostic = Diagnostic::new(
                region,
                diagnostics::FormattingError {
                    message: "Line should not end with trailing space".into(),
                },
            );
            state.trailing_space_diagnostics.push(diagnostic);
        }

        // A doccomment line (`//>` or `//!`) with text after the marker but
        // no space is malformed. Scan the raw source so the check applies
        // even when parser error recovery swallows the DocComment token
        // without running its grammar action.
        let rest = &line[spaces..];
        let marker_len = if rest.starts_with(b"//>") || rest.starts_with(b"//!") {
            3
        } else {
            0
        };
        if marker_len > 0 && rest.len() > marker_len && rest[marker_len] != b' ' {
            let region = linecol_region(line_no, spaces + 1, line.len() + 1);
            let diagnostic = Diagnostic::new(
                region,
                diagnostics::FormattingError {
                    message: format!(
                        "Doccomment must be followed by a space (or end of line), got {:?}",
                        BStr::new(&rest[..4.min(rest.len())]),
                    ).into(),
                },
            );
            state.docstring_diagnostics.push(diagnostic);
        }

        // Doc-comment block layout checks. A line whose leading whitespace
        // contains a tab has no meaningful column, and is already flagged
        // by the tab check above; skip it to avoid cascading errors.
        let mut lead = 0;
        while lead < line.len() && (line[lead] == b' ' || line[lead] == b'\t') {
            lead += 1;
        }
        if !line[..lead].contains(&b'\t') {
            let doc_marker = if comment {
                if rest.starts_with(b"//>") {
                    Some(b'>')
                } else if rest.starts_with(b"//!") {
                    Some(b'!')
                } else {
                    None
                }
            } else {
                None
            };
            let line_region = linecol_region(line_no, 1, line.len() + 1);
            match doc_marker {
                Some(b'!') => {
                    if spaces != 0 {
                        let region = linecol_region(line_no, 1, spaces + 1);
                        let diagnostic = Diagnostic::new(
                            region,
                            diagnostics::FormattingError {
                                message: "//! must be in column 1".into(),
                            },
                        );
                        state.docstring_diagnostics.push(diagnostic);
                    } else if item_block.is_some() {
                        let diagnostic = Diagnostic::new(
                            line_region,
                            diagnostics::FormattingError {
                                message: "Docstring block mixes //! and //>".into(),
                            },
                        );
                        state.docstring_diagnostics.push(diagnostic);
                    } else {
                        if let Some((blank_line_no, blank_end_col)) = package_blank.take() {
                            let region = linecol_region(blank_line_no, 1, blank_end_col);
                            let diagnostic = Diagnostic::new(
                                region,
                                diagnostics::FormattingError {
                                    message: "Blank line inside docstring block".into(),
                                },
                            );
                            state.docstring_diagnostics.push(diagnostic);
                        }
                        package_open = true;
                    }
                }
                Some(b'>') => {
                    // Nothing is demanded after a `//!` run, so an item
                    // doc line simply ends it.
                    package_open = false;
                    package_blank = None;
                    match item_block {
                        None => {
                            item_block = Some((spaces, line_no, line.len() + 1));
                        }
                        Some((col, _, _)) => {
                            if spaces != col {
                                let diagnostic = Diagnostic::new(
                                    line_region,
                                    diagnostics::FormattingError {
                                        message: "Docstring line does not line up with its docstring block".into(),
                                    },
                                );
                                state.docstring_diagnostics.push(diagnostic);
                            } else {
                                item_block = Some((col, line_no, line.len() + 1));
                            }
                        }
                    }
                }
                None => {
                    if blank {
                        if package_open {
                            package_open = false;
                            package_blank = Some((line_no, line.len() + 1));
                        }
                        if item_block.is_some() {
                            let diagnostic = Diagnostic::new(
                                line_region,
                                diagnostics::FormattingError {
                                    message: "Blank line inside docstring block".into(),
                                },
                            );
                            state.docstring_diagnostics.push(diagnostic);
                        }
                    } else if comment {
                        // A regular comment is inert for the `//!` state:
                        // it neither errors nor settles a pending blank.
                        if item_block.is_some() {
                            let diagnostic = Diagnostic::new(
                                line_region,
                                diagnostics::FormattingError {
                                    message: "Expected docstring line or code in same column, got comment".into(),
                                },
                            );
                            state.docstring_diagnostics.push(diagnostic);
                        }
                    } else {
                        package_open = false;
                        package_blank = None;
                        if let Some((col, _, _)) = item_block.take() {
                            if spaces != col {
                                let diagnostic = Diagnostic::new(
                                    line_region,
                                    diagnostics::FormattingError {
                                        message: "Docstring block must be followed by a token in the same column".into(),
                                    },
                                );
                                state.docstring_diagnostics.push(diagnostic);
                            }
                        }
                    }
                }
                _ => {}
            }
        }
        line_no += 1;
    }

    // An item doc block still open at end of file was never terminated.
    if let Some((_, eof_line_no, eof_end_col)) = item_block {
        let region = linecol_region(eof_line_no, 1, eof_end_col);
        let diagnostic = Diagnostic::new(
            region,
            diagnostics::FormattingError {
                message: "Docstring block must be followed by a token in the same column".into(),
            },
        );
        state.docstring_diagnostics.push(diagnostic);
    }

    let parser = PackageParser::new();
    let mut tokens = tokenize(source);

    let parse_result = parser.parse(&mut state, tokens.by_ref());
    let lex_diagnostics = tokens.take_diagnostics();
    parse_result.unwrap();

    // Fix parents
    let mut parents: Vec<AstNodeId> = (0..state.payloads.len())
        .map(|i| AstNodeId(i.try_into().unwrap()))
        .collect();
    {
        let mut stack: Vec<AstNodeId> = Vec::with_capacity(state.payloads.len());
        for i in 0..state.payloads.len() {
            let ast_node_id = AstNodeId(i.try_into().unwrap());

            let num_children = state.num_children[i];
            for _ in 0..num_children {
                let child_ast_node_id = stack.pop().unwrap();
                parents[child_ast_node_id.index()] = ast_node_id;
            }

            stack.push(ast_node_id);
        }
    }

    // Convert every recorded span offset to line-cols in one linear
    // pass. All spans recorded during the parse (nodes and payload
    // spans alike) live in `state.span_ranges` as raw byte offsets;
    // `to_linecols` counting-sorts them and sweeps the text once, so
    // conversion is O(text + spans) instead of rescanning the text
    // per span (which made parsing quadratic in file size).
    let mut offsets = Vec::with_capacity(2 * state.span_ranges.len());
    for (ll, rr) in &state.span_ranges {
        offsets.push(*ll);
        offsets.push(*rr);
    }
    let linecols = source.to_linecols(offsets);
    let span_table: Vec<Span> = (0..state.span_ranges.len())
        .map(|i| Span::new(linecols[2 * i], linecols[2 * i + 1]))
        .collect();
    let spans: Vec<Span> = state
        .node_span_ids
        .iter()
        .map(|span_id| span_table[span_id.0 as usize])
        .collect();

    let parsing = Parsing {
        source: source.clone(),
        strings: state.strings.into_iter().collect(),
        payloads: state.payloads,
        spans,
        span_table,
        parents,
        num_children: state.num_children,
        errors: state.errors,
        error_data: state.error_data,
        docstring_diagnostics: state.docstring_diagnostics,
        tab_diagnostics: state.tab_diagnostics,
        indentation_diagnostics: state.indentation_diagnostics,
        trailing_space_diagnostics: state.trailing_space_diagnostics,
        lex_diagnostics,
    };
    parsing
}

impl ParseState {
    fn new(source: &Source) -> ParseState {
        ParseState {
            source: source.clone(),
            strings: IndexSet::new(),
            payloads: vec![],
            num_children: vec![],
            errors: vec![],
            error_data: vec![],
            docstring_diagnostics: vec![],
            tab_diagnostics: vec![],
            indentation_diagnostics: vec![],
            trailing_space_diagnostics: vec![],
            node_span_ids: vec![],
            span_ranges: vec![],
        }
    }

    fn package(&self) -> PackageId {
        self.source.package()
    }

    fn add_node(&mut self, payload: AstNodePayload, span_id: SpanId, num_children: u16) -> AstNodeId {
        let ast_node_id = AstNodeId(self.payloads.len().try_into().unwrap());
        self.payloads.push(payload);
        self.node_span_ids.push(span_id);
        self.num_children.push(num_children);
        ast_node_id
    }

    fn add_error_node(&mut self, span_id: SpanId, error: ParseError) -> AstNodeId {
        let payload = AstNodePayload::Error;
        let ast_node_id = AstNodeId(self.payloads.len().try_into().unwrap());
        self.payloads.push(payload);
        self.node_span_ids.push(span_id);
        self.num_children.push(0);
        self.errors.push(ast_node_id);
        self.error_data.push(error);
        ast_node_id
    }

    /// Record a span as raw byte offsets — no line-col conversion here.
    /// Grammar actions call this for every node and payload span; the
    /// offsets are converted all at once at the end of `parse`.
    fn record_span(&mut self, ll: SourceOffset, rr: SourceOffset) -> SpanId {
        let id = SpanId(self.span_ranges.len() as Id);
        self.span_ranges.push((ll, rr));
        id
    }

    fn intern(&mut self, ll: SourceOffset, rr: SourceOffset) -> InternedString {
        let text = self.text_between(ll, rr);
        let package = self.package();
        // `get_index_of` borrows the source slice directly, so no
        // allocation happens on a hit.
        let string_id = match self.strings.get_index_of(text) {
            Some(string_id) => string_id,
            None => self.strings.insert_full(text.to_owned()).0,
        };
        InternedString {
            package,
            id: string_id,
        }
    }

    /// The source text between two raw byte offsets — usable during the
    /// parse, before spans are converted to line-cols.
    fn text_between(&self, ll: SourceOffset, rr: SourceOffset) -> &BStr {
        BStr::new(&self.source.text()[ll.0 as usize..rr.0 as usize])
    }

    fn string(&self, s: InternedString) -> &BStr {
        assert_eq!(self.package(), s.package);
        let string = self.strings.get_index(s.id).unwrap();
        BStr::new(string)
    }
}

impl Parsing {
    pub fn package(&self) -> PackageId {
        self.source.package()
    }

    /// The line-col span for a span recorded during the parse. Only
    /// meaningful once `parse` has run its conversion pass.
    pub fn span(&self, id: SpanId) -> Span {
        self.span_table[id.0 as usize]
    }

    pub fn text(&self, span: Span) -> &BStr {
        let text = &self.source[span];
        BStr::new(text)
    }

    // TODO check to make sure string table is deduplicated
    pub fn string(&self, s: InternedString) -> &BStr {
        assert_eq!(self.package(), s.package);
        BStr::new(&self.strings[s.id])
    }

    pub fn root(&self) -> AstNode<'_> {
        let root_node_id = AstNodeId((self.payloads.len() - 1) as Id);
        self.ast_node(root_node_id)
    }

    pub fn ast_node(&self, ast_node_id: AstNodeId) -> AstNode<'_> {
        let payload = self.payloads[ast_node_id.index()].clone();
        let _span = self.spans[ast_node_id.index()];

        let parent_id = self.parents[ast_node_id.index()];
        let parent = if parent_id == ast_node_id {
            None
        } else {
            Some(parent_id)
        };

        AstNode {
            id: ast_node_id,
            payload,
            parent,
            parsing: self,
        }
    }

    pub fn errors(&self) -> Vec<(AstNode<'_>, ParseError)> {
        let mut errors = vec![];

        for (error_id, error_data) in self.errors.iter().zip(self.error_data.iter().cloned()) {
            errors.push((self.ast_node(*error_id), error_data));
        }
        errors
    }

    pub fn diagnostics(&self) -> Vec<Diagnostic> {
        let mut diagnostics = vec![];
        diagnostics.extend(self.docstring_diagnostics.clone());
        diagnostics.extend(self.tab_diagnostics.clone());
        diagnostics.extend(self.indentation_diagnostics.clone());
        diagnostics.extend(self.trailing_space_diagnostics.clone());
        diagnostics.extend(self.lex_diagnostics.clone());
        for (error, error_data) in self.errors() {
            let (message, region) = match error_data.error {
                lalrpop_util::ParseError::UnrecognizedToken { token, expected } => {
                    let (start, _token, end) = token;
                    let region = self.source.to_region(start, end);
                    let expected_tokens = expected.into_iter().map(|t| t.to_string()).collect::<Vec<_>>().join(" ");
                    let token_str = BStr::new(&self.source[region.span()]);
                    let message = format!("Unexpected token: \"{token_str}\". Expected: {expected_tokens}").into();
                    (message, region)
                }
                lalrpop_util::ParseError::InvalidToken { location:_ } => {
                    let region = Region::new(self.package(), error.span());
                    let message = "Invalid token".into();
                    (message, region)
                }
                lalrpop_util::ParseError::UnrecognizedEof { location:_, expected: _ } => {
                    let region = Region::new(self.package(), error.span());
                    let message = "Unexpected end of file".into();
                    (message, region)
                }
                lalrpop_util::ParseError::ExtraToken { token: _ } => {
                    let region = Region::new(self.package(), error.span());
                    let message = "Expected end of file".into();
                    (message, region)
                }
                lalrpop_util::ParseError::User { error: _ } => unreachable!(),
            };
            let diagnostic = Diagnostic::new(
                region,
                diagnostics::SyntaxError {
                    message,
                },
            );
            diagnostics.push(diagnostic);
        }
        diagnostics
    }

    pub fn at(&self, linecol: LineCol) -> Option<AstNodeId> {
        let mut result: Option<AstNodeId> = None;

        for (i, span) in self.spans.iter().enumerate() {
            if span.contains(linecol) {
                let ast_node_id = AstNodeId(i.try_into().unwrap());
                if let Some(current) = &result {
                    if self.spans[current.index()].contains_span(*span) {
                        result = Some(ast_node_id);
                    }
                } else {
                    result = Some(ast_node_id);
                }
            }
        }

        result
    }

    pub fn dump(&self) {
        let root_node_id = AstNodeId((self.payloads.len() - 1) as Id);
        self.dump_level(root_node_id, 0);
    }

    fn dump_level(&self, ast_node_id: AstNodeId, _level: usize) {
        let node = self.ast_node(ast_node_id);
        node.dump();
    }

    pub fn summary(&self) -> String {
        format!("[Parsing: \"{:?}\" with {} nodes and {} errors]", self.source.package(), self.payloads.len(), self.errors.len())
    }
}
