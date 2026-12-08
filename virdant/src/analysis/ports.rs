use std::sync::Arc;

use bstr::BString;

use crate::analysis::element::ElementKind;
use crate::analysis::symbols::{SymbolId, SymbolKind};
use crate::common::{ComponentKind, Flow, PortDir};
use crate::db::Builder;
use crate::types::Type;

#[derive(Debug, Clone)]
pub struct Port {
    pub path: BString,
    pub dir: PortDir,
    pub typ: Option<Type>,
}

pub(crate) fn build_ports_of(builder: &mut Builder, symbol_id: SymbolId) -> Arc<Vec<Port>> {
    let mut ports = vec![];

    let symboltable = builder.get_symboltable();
    let symbol = symboltable.symbol(symbol_id);

    if !matches!(symbol.kind(), SymbolKind::ModDef | SymbolKind::Platform) {
        return Arc::new(ports);
    }

    let element_analysis = builder.get_element_analysis(symbol_id);

    for &child in element_analysis.children_of(element_analysis.root()) {
        let Some(element) = element_analysis.element(child) else {
            continue;
        };
        match element.kind() {
            ElementKind::Submodule => {}
            ElementKind::Socket => {
                for &channel in element_analysis.children_of(child) {
                    let Some(channel_element) = element_analysis.component(channel) else {
                        continue;
                    };
                    let dir = match channel_element.flow() {
                        Flow::Source => PortDir::Input,
                        Flow::Sink => PortDir::Output,
                        _ => continue,
                    };
                    ports.push(Port {
                        path: element_analysis.path_string(channel),
                        dir,
                        typ: channel_element.typ().cloned(),
                    });
                }
            }
            ElementKind::Component => {
                let kind = element.component_kind();
                if !kind.is_port() {
                    continue;
                }
                let dir = match kind {
                    ComponentKind::Incoming => PortDir::Input,
                    ComponentKind::Outgoing
                    | ComponentKind::OutgoingWire
                    | ComponentKind::OutgoingReg => PortDir::Output,
                    ComponentKind::Bus => PortDir::Bidir,
                    _ => continue,
                };
                ports.push(Port {
                    path: element_analysis.path_string(child),
                    dir,
                    typ: element.typ().cloned(),
                });
            }
            ElementKind::Root => {}
        }
    }

    Arc::new(ports)
}
