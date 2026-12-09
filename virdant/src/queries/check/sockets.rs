use bstr::BString;
use bstr::ByteSlice;

use crate::analysis::element::{fold_self, resolve_it_path_to_owned};
use crate::analysis::symbols::{Symbol, SymbolId, SymbolKind};
use crate::db::Builder;
use crate::diagnostics::{self, Diagnostic};

pub(super) fn check(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    let item_ids: Vec<SymbolId> = items
        .iter()
        .filter(|item| item.kind == SymbolKind::ModDef)
        .map(|item| item.id())
        .collect();
    for item in item_ids {
        let location = builder.get_symboltable().symbol(item).location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());
        check_connection_nodes(builder, item, &node, None, diagnostics);
    }
}

fn check_connection_nodes(
    builder: &mut Builder,
    item: SymbolId,
    node: &crate::syntax::ast::AstNode<'_>,
    it_context: Option<&bstr::BStr>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    use crate::syntax::payload::AstNodePayload;

    match node.payload() {
        AstNodePayload::BidirectionalDriver => {
            let parsing = node.parsing();
            let lhs = node.child(0);
            let rhs = node.child(1);
            let lhs_path = lhs
                .path()
                .map(|p| resolve_it_path_to_owned(parsing.string(p), it_context));
            let rhs_path = rhs
                .path()
                .map(|p| resolve_it_path_to_owned(parsing.string(p), it_context));
            if let (Some(lhs_path), Some(rhs_path)) = (lhs_path, rhs_path) {
                let element_analysis = builder.get_element_analysis(item);
                let lhs_component = element_analysis
                    .resolve_dotted(lhs_path.as_bstr())
                    .and_then(|id| element_analysis.component(id));
                let rhs_component = element_analysis
                    .resolve_dotted(rhs_path.as_bstr())
                    .and_then(|id| element_analysis.component(id));
                let is_net = |component: &Option<&crate::analysis::element::Element>| {
                    component
                        .map(|component| component.component_kind().is_net())
                        .unwrap_or(false)
                };
                if is_net(&lhs_component) && is_net(&rhs_component) {
                    let lhs_typ = lhs_component.and_then(|component| component.typ().cloned());
                    let rhs_typ = rhs_component.and_then(|component| component.typ().cloned());
                    if let (Some(lhs_typ), Some(rhs_typ)) = (lhs_typ, rhs_typ) {
                        if lhs_typ != rhs_typ {
                            diagnostics.push(Diagnostic::new(
                                node.region(),
                                diagnostics::WrongType {
                                    expected: crate::types::render::render_type_in_package(
                                        builder.db(),
                                        node.region().package(),
                                        &lhs_typ,
                                    )
                                    .into(),
                                    actual: crate::types::render::render_type_in_package(
                                        builder.db(),
                                        node.region().package(),
                                        &rhs_typ,
                                    )
                                    .into(),
                                },
                            ));
                        }
                    }
                }
                let lhs_socket = resolve_mono_socket(builder, item, lhs_path.as_bstr());
                let rhs_socket = resolve_mono_socket(builder, item, rhs_path.as_bstr());
                if let (Some(lhs_socket), Some(rhs_socket)) = (lhs_socket, rhs_socket) {
                    if lhs_socket.socketdef != rhs_socket.socketdef
                        || lhs_socket.args != rhs_socket.args
                    {
                        diagnostics.push(Diagnostic::new(
                            node.region(),
                            diagnostics::SocketConnectMismatch {
                                lhs: lhs_socket.rendered,
                                rhs: rhs_socket.rendered,
                            },
                        ));
                    }
                }
            }
            return;
        }
        AstNodePayload::Submodule(submodule) => {
            let parsing = node.parsing();
            let name = parsing.string(submodule.name.text);
            let new_context = match it_context {
                Some(ctx) => {
                    let mut joined = bstr::BString::from(ctx);
                    joined.push(b'.');
                    joined.extend_from_slice(name);
                    joined
                }
                None => bstr::BString::from(name),
            };
            for child in node.children() {
                if matches!(child.payload(), AstNodePayload::It) {
                    let block = &child.children()[0];
                    for stmt in block.children() {
                        check_connection_nodes(builder, item, &stmt, Some(new_context.as_bstr()), diagnostics);
                    }
                }
            }
            return;
        }
        _ => {}
    }

    for child in node.children() {
        check_connection_nodes(builder, item, &child, it_context, diagnostics);
    }
}

pub(crate) struct MonoSocket {
    socketdef: SymbolId,
    args: Vec<crate::types::Type>,
    rendered: BString,
}

pub(crate) fn resolve_mono_socket(
    builder: &mut Builder,
    item: SymbolId,
    path: &bstr::BStr,
) -> Option<MonoSocket> {
    use crate::syntax::payload::AstNodePayload;
    use crate::types::substitute::substitute;

    let path = fold_self(path);
    let segments: Vec<&[u8]> = path.split(|b| *b == b'.').collect();
    let (socket_name, instance_segments) = segments.split_last()?;

    let symboltable = builder.get_symboltable();

    let mut current_moddef = item;
    let mut env: Vec<crate::types::Type> = vec![];
    for instance_name in instance_segments {
        let location = symboltable.symbol(current_moddef).location();
        let parsing = builder.get_parsing(location.package());
        let def_node = parsing.ast_node(location.ast_node_id());
        let sub_stmt = def_node.children().into_iter().find(|stmt| {
            matches!(
                stmt.payload(),
                AstNodePayload::Submodule(submodule)
                    if parsing.string(submodule.name.text) == *instance_name
            )
        })?;
        let (target_symbol, written_args) =
            crate::types::typedef::instantiation_target(builder, &sub_stmt)?;
        env = written_args
            .iter()
            .map(|arg| substitute(arg, &env))
            .collect();
        current_moddef = target_symbol.id();
    }

    let location = symboltable.symbol(current_moddef).location();
    let parsing = builder.get_parsing(location.package());
    let def_node = parsing.ast_node(location.ast_node_id());
    let socket_stmt = def_node.children().into_iter().find(|stmt| {
        matches!(
            stmt.payload(),
            AstNodePayload::Socket(socket) if parsing.string(socket.name) == socket_name
        )
    })?;
    let (socket_symbol, written_args) =
        crate::types::typedef::instantiation_target(builder, &socket_stmt)?;
    let args: Vec<crate::types::Type> = written_args
        .iter()
        .map(|arg| substitute(arg, &env))
        .collect();

    let params = crate::types::typedef::params_of_item(builder, &socket_symbol);
    let rendered = crate::types::render::render_mono_item_in_package(
        builder.db(),
        symboltable.symbol(current_moddef).location().package(),
        socket_symbol.id(),
        &params,
        &args,
    );

    Some(MonoSocket {
        socketdef: socket_symbol.id(),
        args,
        rendered: rendered.into(),
    })
}
