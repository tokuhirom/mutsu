//! The scope stack of a `RakuAST::Resolver` (#17501): what a resolver that
//! pushed the unit's scope nodes (`push-scope`) resolves a lexical name to, and
//! the resolution `IMPL-BEGIN` / `IMPL-CHECK` give a node built at CHECK time.

use std::collections::{HashMap, HashSet};

use super::super::{RakuAstClass as C, RakuAstFieldValue, RakuAstNode};
use super::{Scopes, declared_variable, external, external_setting, hoist, opens_scope, walk};
use crate::rakuast::{Item, ItemView};

/// The declarations a scope node makes in its own scope (not in the scopes
/// nested in it): its subs and packages, and its variables and parameters,
/// each by the name it declares (`$x`, `&f`, `Pkg`). What a resolver that
/// pushed `scope` finds there (`RakuAST::Resolver.resolve-lexical`, #17501).
// Cost: O(size of the scope's own statements, not counting nested scopes).
fn scope_declarations(scope: &RakuAstNode) -> HashMap<String, Item> {
    let noop = |_: &str| false;
    let mut scopes = Scopes {
        keep_shape: false,
        parameter_type: None,
        scopes: vec![HashMap::new()],
        declared_routine: &noop,
        imported: &noop,
        imported_type: &noop,
        shadowed: &noop,
        outer: &noop,
        parameterize_role: &|_| false,
        outer_term: &|_| false,
        installed: HashMap::new(),
        packages: Vec::new(),
        package_kinds: Vec::new(),
        whatever_args: vec![0],
        anonymous_subsets: 0,
        multi_candidates: HashMap::new(),
        scope_candidates: HashMap::new(),
        dispatchers: HashSet::new(),
        hidden: Vec::new(),
    };
    hoist(scope, &mut scopes);
    declare_variables(scope, &mut scopes);
    scopes.scopes.pop().unwrap_or_default()
}

/// Register the variables and parameters `node` declares, not descending into
/// the scopes nested in it. (The routines its `use` statements import are
/// declared by `hoist`, which the unit's own resolution shares.)
// Cost: O(size of the subtree, not counting nested scopes).
fn declare_variables(node: &RakuAstNode, scopes: &mut Scopes) {
    let mut visit = |child: &Item| {
        let ItemView::RakuAst(held) = child.view() else {
            return;
        };
        if matches!(held.class, C::VarDeclarationSimple | C::ParameterTargetVar)
            && let Some(name) = declared_variable(held)
        {
            scopes.declare(name, child.clone());
        }
        if !opens_scope(held.class) {
            declare_variables(held, scopes);
        }
    };
    for field in &node.fields {
        match &field.value {
            RakuAstFieldValue::Node(child) => visit(child),
            RakuAstFieldValue::List(items) => items.iter().for_each(&mut visit),
            _ => {}
        }
    }
}

/// Resolve every lookup of `node`, a tree built at CHECK time, against the
/// declarations of the scopes a resolver pushed (`outer`, outermost first):
/// what `IMPL-BEGIN` / `IMPL-CHECK` do for a node not parsed with its unit.
// Cost: as [`annotate`], plus the declarations of `outer`.
fn annotate_in(
    node: &mut RakuAstNode,
    outer: Vec<HashMap<String, Item>>,
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
) {
    let mut scopes = Scopes {
        keep_shape: false,
        parameter_type: None,
        scopes: outer,
        // A node built at CHECK time is not a unit: no routine of it is hoisted.
        declared_routine: &|_| false,
        imported,
        imported_type,
        shadowed: &|_| false,
        outer: &|_| false,
        parameterize_role: &|_| false,
        outer_term: &|_| false,
        installed: HashMap::new(),
        packages: Vec::new(),
        package_kinds: Vec::new(),
        whatever_args: vec![0],
        anonymous_subsets: 0,
        multi_candidates: HashMap::new(),
        scope_candidates: HashMap::new(),
        dispatchers: HashSet::new(),
        hidden: Vec::new(),
    };
    scopes.scopes.push(HashMap::new());
    walk(node, &mut scopes);
}

/// The resolution of a lexical `name` (with its sigil) no pushed scope
/// declares: an imported routine, a routine or type of the setting, or a
/// block's implicit `$_` / `$/` / `$!`.
// Cost: O(1) plus the import probe.
fn resolve_outside_scopes(
    name: &str,
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
) -> Option<Item> {
    if matches!(name, "$_" | "$/" | "$!") {
        return super::declared_scope::special_variable(name, false);
    }
    if let Some(routine) = name.strip_prefix('&') {
        if crate::builtin_functions::is_builtin_function(routine) {
            return external_setting(routine);
        }
        return imported(routine)
            .then(|| external("RakuAST::Declaration::Import", name))
            .flatten();
    }
    if name.starts_with(|c: char| c.is_alphabetic() || c == '_') {
        if crate::core_type_names::contains(name) {
            return external("RakuAST::Declaration::External::Constant", name);
        }
        return imported_type(name)
            .then(|| external("RakuAST::Declaration::Import", name))
            .flatten();
    }
    None
}

/// `$resolver.resolve-lexical($name)` with `scopes` pushed (outermost first):
/// the declaration of `name` in the innermost scope that declares it, else an
/// import or the setting's. `None` when nothing declares it.
// Cost: O(s * k), s = pushed scopes, k = size of a scope's own statements.
pub fn resolve_lexical(
    scopes: &[Item],
    name: &str,
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
) -> Option<Item> {
    for scope in scopes.iter().rev() {
        if let ItemView::RakuAst(node) = scope.view()
            && let Some(found) = scope_declarations(node).remove(name)
        {
            return Some(found);
        }
    }
    resolve_outside_scopes(name, imported, imported_type)
}

/// `$node.IMPL-BEGIN($resolver, $context)` / `IMPL-CHECK`: resolve the
/// lookups of `node` against the declarations of `scopes`, in place.
// Cost: O(n * d) plus the declarations of `scopes`, n = nodes of `node`.
pub fn resolve_node_in(
    node: &Item,
    scopes: &[Item],
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
) {
    let ItemView::RakuAst(held) = node.view() else {
        return;
    };
    let outer = scopes
        .iter()
        .filter_map(|scope| match scope.view() {
            ItemView::RakuAst(scope) => Some(scope_declarations(scope)),
            _ => None,
        })
        .collect::<Vec<HashMap<String, Item>>>();
    let mut annotated = RakuAstNode::clone(held);
    annotate_in(&mut annotated, outer, imported, imported_type);
    node.replace_node(annotated);
}
