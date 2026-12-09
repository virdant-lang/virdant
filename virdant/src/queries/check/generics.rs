use bstr::ByteSlice;

use crate::analysis::symbols::{Symbol, SymbolKind};
use crate::db::Builder;
use crate::diagnostics::{self, Diagnostic};
use crate::syntax::payload::AstNodePayload;

pub(super) fn check(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    check_generic_param_kinds(builder, items, diagnostics);
    check_ext_mod_generics(builder, items, diagnostics);
}

fn check_generic_param_kinds(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        let parsing = builder.get_parsing(item.package());
        let item_node = parsing.ast_node(item.location().ast_node_id());
        let Some(generics_node) = crate::types::typedef::generics_decl_of(&item_node) else {
            continue;
        };
        for param_node in generics_node.children() {
            let AstNodePayload::KindParam(_kind_param) = param_node.payload() else { continue };
            let AstNodePayload::Kind(kind) = param_node.child(0).payload() else { continue };
            let kind_name = parsing.string(kind.name);
            if !matches!(kind_name.as_bytes(), b"Type" | b"Nat") {
                diagnostics.push(Diagnostic::new(
                    param_node.region(),
                    diagnostics::UnknownKind {
                        kind: kind_name.to_owned(),
                    },
                ));
            }
        }
    }
}

fn check_ext_mod_generics(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::ModDef {
            continue;
        }
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());
        let AstNodePayload::ModDef(moddef) = node.payload() else { continue };
        if !moddef.is_ext {
            continue;
        }
        let Some(decl) = crate::types::typedef::generics_decl_of(&node) else {
            continue;
        };
        diagnostics.push(Diagnostic::new(
            decl.region(),
            diagnostics::ExtModGenerics {
                item: item.fqn().to_owned(),
            },
        ));
    }
}
