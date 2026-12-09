use bstr::BString;
use indexmap::IndexMap;

use crate::analysis::symbols::{Symbol, SymbolKind};
use crate::common::WordValue;
use crate::db::Builder;
use crate::diagnostics::{self, Diagnostic, DiagnosticPayload};
use crate::diagnostics::EnumPartiallySpecified;
use crate::diagnostics::EnumPayloadEnumerant;
use crate::syntax::payload::AstNodePayload;

pub(super) fn check(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    check_duplicate_enum_values(builder, items, diagnostics);
    check_enum_partially_specified(builder, items, diagnostics);
    check_enum_payload_enumerants(builder, items, diagnostics);
    check_enum_unknown_width(builder, items, diagnostics);
}

fn check_duplicate_enum_values(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    let symboltable = builder.get_symboltable();
    for item in items {
        if item.kind != SymbolKind::EnumDef {
            continue;
        }
        let typedef = builder.get_typedef(item.id());
        let mut first: IndexMap<WordValue, (BString, crate::common::source::Region)> = IndexMap::new();
        let mut already_reported: std::collections::HashSet<WordValue> = std::collections::HashSet::new();
        for (enumerant_id, value) in &typedef.enumerant_values {
            let enumerant_symbol = symboltable.symbol(*enumerant_id);
            if let Some((_prev_name, prev_region)) = first.get(value) {
                if already_reported.insert(*value) {
                    diagnostics.push(Diagnostic::new(
                        prev_region.clone(),
                        diagnostics::DuplicateEnumValue {
                            enum_name: item.name().to_owned(),
                            value: *value,
                        },
                    ));
                }
            } else {
                let parsing = builder.get_parsing(enumerant_symbol.package());
                let enumerant_node = parsing.ast_node(enumerant_symbol.location().ast_node_id());
                first.insert(*value, (enumerant_symbol.name().to_owned(), enumerant_node.region()));
            }
        }
    }
}

fn check_enum_payload_enumerants(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::EnumDef {
            continue;
        }
        let parsing = builder.get_parsing(item.package());
        let enumdef_node = parsing.ast_node(item.location().ast_node_id());
        for enumerant_node in enumdef_node.children() {
            let AstNodePayload::Enumerant(enumerant) = enumerant_node.payload() else { continue; };
            let has_params = enumerant_node
                .children()
                .into_iter()
                .any(|child| child.is_param());
            if has_params {
                diagnostics.push(Diagnostic::new(
                    enumerant_node.region(),
                    DiagnosticPayload::EnumPayloadEnumerant(EnumPayloadEnumerant {
                        enum_name: item.name().to_owned(),
                        enumerant_name: parsing.string(enumerant.name).to_owned(),
                    }),
                ));
            }
        }
    }
}

fn check_enum_partially_specified(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::EnumDef {
            continue;
        }
        let parsing = builder.get_parsing(item.package());
        let enumdef_node = parsing.ast_node(item.location().ast_node_id());
        let mut any_specified = false;
        let mut any_missing = false;
        for enumerant_node in enumdef_node.children() {
            let AstNodePayload::Enumerant(_) = enumerant_node.payload() else { continue; };
            if enumerant_node.children().into_iter().any(|child| child.is_expr()) {
                any_specified = true;
            } else {
                any_missing = true;
            }
        }
        if any_specified && any_missing {
            diagnostics.push(Diagnostic::new(
                enumdef_node.region(),
                DiagnosticPayload::EnumPartiallySpecified(EnumPartiallySpecified {
                    enum_name: item.name().to_owned(),
                }),
            ));
        }
    }
}

fn check_enum_unknown_width(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::EnumDef {
            continue;
        }
        let typedef = builder.get_typedef(item.id());
        if typedef.width.is_none() {
            let parsing = builder.get_parsing(item.package());
            let enumdef_node = parsing.ast_node(item.location().ast_node_id());
            diagnostics.push(Diagnostic::new(
                enumdef_node.region(),
                DiagnosticPayload::EnumUnknownWidth,
            ));
        }
    }
}
