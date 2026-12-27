//! The members the unit's packages hold (`M::C`, `M::E::a`), which a qualified
//! name finds through its package, wherever in the unit the package stands: a
//! `Declaration::ResolvedConstant`, as rakudo 2026.12 has it (#24929).

use std::collections::HashMap;

use super::super::{RakuAstClass as C, RakuAstFieldValue, RakuAstNode};
use super::declared_scope::{enum_members, resolved_constant, type_value, value_of};
use super::{Scopes, leaf, package_name, type_node_name};
use crate::rakuast::{Item, ItemView};
use crate::symbol::Symbol;

/// The members of every package of the tree, by full name. A package counts
/// among those of the package around it.
// Cost: O(n), n = nodes of the tree.
pub(super) fn members(root: &RakuAstNode) -> HashMap<String, Item> {
    let mut found = HashMap::new();
    collect(root, "", &mut found);
    found
}

/// The member `name` denotes at the node being walked: the path starts at a
/// package of an enclosing one, or of the unit.
// Cost: O(d * k), d = enclosing packages, k = length of the name.
pub(super) fn find(name: &str, scopes: &Scopes) -> Option<Item> {
    if scopes.installed.is_empty() || !crate::qualified::is_qualified_str(name) {
        return None;
    }
    (0..=scopes.packages.len()).rev().find_map(|depth| {
        let prefix = scopes.packages[..depth].join("::");
        scopes.installed.get(&joined(&prefix, name)).cloned()
    })
}

// Cost: O(k), k = length of the names.
fn joined(package: &str, name: &str) -> String {
    if package.is_empty() {
        name.to_string()
    } else {
        format!("{package}::{name}")
    }
}

// Cost: O(n), n = nodes of the subtree.
fn collect(node: &RakuAstNode, package: &str, found: &mut HashMap<String, Item>) {
    let mut visit = |child: &Item| {
        let ItemView::RakuAst(held) = child.view() else {
            return;
        };
        let ours = leaf(held, "scope").is_none_or(|scope| scope == "our" || scope == "unit");
        match held.class {
            C::Class | C::Role | C::Grammar | C::Module | C::Package => {
                if let Some(name) = package_name(held) {
                    let full = joined(package, &name);
                    if ours {
                        let value = Item::package(Symbol::intern(&full));
                        found.insert(full.clone(), resolved_constant(value));
                    }
                    collect(held, &full, found);
                    return;
                }
            }
            C::TypeEnum | C::TypeSubset | C::VarDeclarationConstant if ours => {
                install(child, held, package, found);
            }
            _ => {}
        }
        collect(held, package, found);
    };
    for field in &node.fields {
        match &field.value {
            RakuAstFieldValue::Node(child) => visit(child),
            RakuAstFieldValue::List(items) => items.iter().for_each(&mut visit),
            _ => {}
        }
    }
}

/// The names the `our` declaration `held` puts in `package`.
// Cost: O(v), v = members of an enum.
fn install(child: &Item, held: &RakuAstNode, package: &str, found: &mut HashMap<String, Item>) {
    let name = match held.class {
        C::VarDeclarationConstant => leaf(held, "name"),
        _ => type_node_name(held),
    }
    .filter(|name| !name.is_empty());
    if let Some(name) = &name
        && let Some(value) = type_value(name, package, child, held)
    {
        found.insert(joined(package, name), resolved_constant(value));
    }
    if held.class != C::TypeEnum {
        return;
    }
    for member in enum_members(held) {
        let Some(value) = value_of(&member, child).map(resolved_constant) else {
            continue;
        };
        if let Some(name) = &name {
            let enum_type = joined(package, name);
            found.insert(joined(&enum_type, &member), value.clone());
        }
        found.insert(joined(package, &member), value);
    }
}
