use bstr::BString;
use bstr::ByteSlice;
use indexmap::IndexMap;

use crate::analysis::annotations::{memory_style_annotation, MemoryStyle};
use crate::analysis::memory_image::{self, memory_image_annotation, MemoryImage, MemoryImageKind};
use crate::analysis::symbols::{Symbol, SymbolKind};
use crate::db::Builder;
use crate::diagnostics::{self, Diagnostic};

pub(super) fn check(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    check_memory_images(builder, items, diagnostics);
    check_memory_styles(builder, items, diagnostics);
}

fn check_memory_images(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind() != SymbolKind::ModDef {
            continue;
        }
        let element_analysis = builder.get_element_analysis(item.id());
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        for id in element_analysis.components() {
            let component = element_analysis.component(id).unwrap();
            if component.component_kind() != crate::common::ComponentKind::Memory {
                continue;
            }
            let Some(depth) = component.depth() else { continue };
            let Some((kind, image_arg, arg_region)) =
                memory_image_annotation(
                    &parsing,
                    &parsing.ast_node(component.location().ast_node_id()),
                )
            else {
                continue;
            };
            let elem_width = match component.typ() {
                Some(crate::types::Type::Word(width)) => *width,
                _ => continue,
            };
            if elem_width > 64 {
                diagnostics.push(Diagnostic::new(
                    arg_region,
                    diagnostics::MemoryImageNotSupported {
                        component: element_analysis.path_string(id),
                        reason: format!(
                            "element widths above 64 bits are not supported for images in v1 (Word[{elem_width}])"
                        ).into(),
                    },
                ));
                continue;
            }
            let image = MemoryImage::resolve(
                builder.db().project_root(),
                kind,
                image_arg.as_bstr(),
            );
            let image_bytes: bstr::BString = match image.bytes() {
                Ok(bytes) => bytes,
                Err(_) => continue,
            };
            let words = match kind {
                MemoryImageKind::Hex => {
                    let text = String::from_utf8_lossy(&image_bytes);
                    match memory_image::parse_hex_image(&text, elem_width) {
                        Ok(words) => words,
                        Err(reason) => {
                            diagnostics.push(Diagnostic::new(
                                arg_region,
                                diagnostics::MemoryImageNotSupported {
                                    component: element_analysis.path_string(id),
                                    reason: reason.into(),
                                },
                            ));
                            continue;
                        }
                    }
                }
                MemoryImageKind::Raw
                | MemoryImageKind::Inline => {
                    match memory_image::parse_raw_image(&image_bytes, elem_width) {
                        Some(words) => words,
                        None => {
                            diagnostics.push(Diagnostic::new(
                                arg_region,
                                diagnostics::MemoryImageNotSupported {
                                    component: element_analysis.path_string(id),
                                    reason: "raw binary images need an element width of at most 64 bits in v1"
                                        .into(),
                                },
                            ));
                            continue;
                        }
                    }
                }
            };
            if words.len() as u32 > depth {
                diagnostics.push(Diagnostic::new(
                    arg_region,
                    diagnostics::MemoryImageTooLong {
                        component: element_analysis.path_string(id),
                        path: image_arg,
                        depth,
                    },
                ));
            }
        }
    }
}

fn check_memory_styles(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind() != SymbolKind::ModDef {
            continue;
        }
        let element_analysis = builder.get_element_analysis(item.id());
        let dependency_graph = builder.get_dependency_graph(item.id());
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let mut paths: IndexMap<crate::analysis::element::ElementId, BString> =
            IndexMap::new();
        for id in element_analysis.components() {
            paths.insert(id, element_analysis.path_string(id));
        }
        for id in element_analysis.components() {
            let component = element_analysis.component(id).unwrap();
            if component.component_kind() != crate::common::ComponentKind::Memory {
                continue;
            }
            let Some((value, arg_region)) = memory_style_annotation(
                &parsing,
                &parsing.ast_node(component.location().ast_node_id()),
            ) else {
                continue;
            };
            let Some(style) = MemoryStyle::from_annotation_value(value.as_bstr()) else {
                diagnostics.push(Diagnostic::new(
                    arg_region,
                    diagnostics::MemoryStyleInvalid {
                        component: element_analysis.path_string(id),
                        value,
                    },
                ));
                continue;
            };
            if style != MemoryStyle::Block {
                continue;
            }
            let memory_id = id;
            let readers: Vec<BString> = dependency_graph
                .edges()
                .iter()
                .flat_map(|(reader, edges)| {
                    edges
                        .iter()
                        .filter(|edge| {
                            edge.dependee == memory_id
                                && edge.kind == crate::analysis::dependency::EdgeKind::Combinational
                        })
                        .map(move |_| *reader)
                })
                .map(|reader| paths.get(&reader).cloned().unwrap_or_else(|| BString::from("?")))
                .collect();
            if !readers.is_empty() {
                diagnostics.push(Diagnostic::new(
                    arg_region,
                    diagnostics::MemoryStyleBlockAsyncRead {
                        component: element_analysis.path_string(id),
                        readers,
                    },
                ));
            }
        }
    }
}
