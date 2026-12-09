use bstr::BString;

use crate::analysis::symbols::{Symbol, SymbolKind};
use crate::db::Builder;
use crate::diagnostics::{self, Diagnostic};
use crate::syntax::ast::item_children;
use crate::syntax::payload::AstNodePayload;

pub(super) fn check(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::Platform {
            continue;
        }
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());
        for child in item_children(&node) {
            let AstNodePayload::Component(component) = child.payload() else { continue };
            let declared = match component.kind {
                crate::common::ComponentKind::OutgoingWire => "wire",
                crate::common::ComponentKind::OutgoingReg => "reg",
                _ => continue,
            };
            diagnostics.push(Diagnostic::new(
                child.region(),
                diagnostics::PlatformWireRegPort {
                    port: parsing.string(component.name.text).to_owned(),
                    declared: BString::from(declared),
                },
            ));
        }
    }
}
