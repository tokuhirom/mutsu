//! The node a name of the scope `Str.AST` is called in makes (#24929). The
//! conversion knows the names of the parsed source and reads any other
//! qualified name as a call; rakudo's parse finds it in the calling scope:
//!
//! - `O::I`, a type there, is a `Type::Simple` (a bare `O` is a `Term::Name`);
//! - `O::c`, a constant or an enum value there, is a `Term::Name`;
//! - so is the stash `O::` of a package there (the operand of `O::<x>`).

use super::super::{RakuAstClass as C, RakuAstFieldValue, RakuAstNode};
use super::{Scopes, installed, type_node_name};
use crate::rakuast::ItemView;
use crate::rakuast::declared_routines::{is_bareword_field, is_source_bareword};
use crate::rakuast::name_parts::{NameShape, is_empty_part, name_from_parts, name_shape};

/// The package `O::I` whose stash the name `O::I::` of `node` asks for.
// Cost: O(k), k = parts of the name.
pub(super) fn stash_package(node: &RakuAstNode) -> Option<String> {
    let field = node
        .fields
        .iter()
        .find(|f| f.name == Some("name") || f.name.is_none())?;
    let RakuAstFieldValue::Node(name) = &field.value else {
        return None;
    };
    let ItemView::RakuAst(name) = name.view() else {
        return None;
    };
    let RakuAstFieldValue::List(parts) = &name.fields.first()?.value else {
        return None;
    };
    let (last, stem) = parts.split_last()?;
    if stem.is_empty() || !is_empty_part(last) {
        return None;
    }
    match name_shape(&name_from_parts(stem.to_vec())) {
        Some(NameShape::Identifier(name)) => Some(name),
        _ => None,
    }
}

/// Give `node` the class rakudo's parse has for a name of the calling scope.
// Cost: O(d + k), d = scope depth, k = length of the name, plus the probes of
// the calling scope for a qualified name the tree does not declare.
pub(super) fn retype(node: &mut RakuAstNode, scopes: &Scopes) {
    if !scopes.keep_shape || !matches!(node.class, C::TermName | C::CallName) {
        return;
    }
    // Any other `Call::Name` is a call written with parentheses, or a stash.
    let is_name = node.class == C::TermName || is_source_bareword(node);
    let class = if let Some(package) = stash_package(node) {
        ((scopes.outer)(&package)).then_some(C::TermName)
    } else if !is_name {
        None
    } else {
        type_node_name(node)
            .filter(|name| {
                crate::qualified::is_qualified_str(name)
                    && scopes.find(name).is_none()
                    && installed::find(name, scopes).is_none()
                    && !crate::core_type_names::contains(name)
            })
            .and_then(|name| {
                if (scopes.imported_type)(&name) {
                    Some(C::TypeSimple)
                } else {
                    (scopes.outer)(&name).then_some(C::TermName)
                }
            })
    };
    let Some(class) = class else {
        return;
    };
    node.class = class;
    node.fields.retain(|field| !is_bareword_field(field));
    for field in &mut node.fields {
        field.name = None;
    }
}
