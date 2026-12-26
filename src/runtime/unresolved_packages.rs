//! The compile-time refusals of the packages a unit declares: a stub that
//! nothing defines (`class A { ... }`), `X::Package::Stubbed`, and a class
//! that names itself as its parent, `X::Inheritance::SelfInherit` (#24281).
//!
//! What this pass cannot tell from the unit alone (a name declared twice, a
//! core type's name) is judged when the declaration runs
//! (`check_unresolved_stubs`, `registration_class_parents.rs`).

use super::*;
use crate::ast::stub::is_stub_package_body;
use crate::ast_visit::{Visit, walk_stmt};

/// The packages of a unit, by the last part of their names.
#[derive(Default)]
struct UnitPackages<'ast> {
    /// The stubs, as written, in source order.
    stubs: Vec<&'ast str>,
    /// How often each name is declared with a body.
    defined: HashMap<&'ast str, usize>,
    /// The classes that list their own name as a parent.
    own_parents: Vec<&'ast str>,
    /// The types a class inherits from or does.
    parents: HashSet<&'ast str>,
}

/// The last part of a package's name.
// Cost: O(n), n = the length of `name`.
fn last_part(name: &str) -> &'static str {
    crate::qualified::unqualified_part(Symbol::intern(name)).as_str()
}

impl<'ast> Visit<'ast> for UnitPackages<'ast> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::ClassDecl {
                name,
                name_expr: None,
                parents,
                body,
                ..
            } => {
                self.declare(name.as_str(), body);
                self.parents.extend(parents.iter().map(|parent| last_part(parent)));
                if parents.iter().any(|parent| parent == name.as_str()) {
                    self.own_parents.push(name.as_str());
                }
            }
            Stmt::Package { name, body, .. } => self.declare(name.as_str(), body),
            Stmt::DoesDecl { name, .. } => {
                self.parents.insert(last_part(name.as_str()));
            }
            Stmt::RoleDecl { name, .. } => {
                *self.defined.entry(last_part(name.as_str())).or_default() += 1;
            }
            _ => {}
        }
        walk_stmt(self, stmt);
    }
}

impl<'ast> UnitPackages<'ast> {
    // Cost: O(n), n = the length of `name`.
    fn declare(&mut self, name: &'ast str, body: &[Stmt]) {
        if is_stub_package_body(body) {
            self.stubs.push(name);
        } else {
            *self.defined.entry(last_part(name)).or_default() += 1;
        }
    }
}

/// Refuses a unit with a stub nothing defines, or a class that is its own
/// parent.
// Cost: O(n), n = size of the unit's AST.
pub(crate) fn check_unresolved_packages(stmts: &[Stmt]) -> Result<(), RuntimeError> {
    let mut packages = UnitPackages::default();
    packages.visit_stmts(stmts);
    for name in &packages.own_parents {
        let once = packages.defined.get(last_part(name)) == Some(&1);
        if once && !crate::compile_shared::is_builtin_type(name) {
            let mut attrs = ValueMap::default();
            attrs.insert("name".to_string(), Value::str(name.to_string()));
            let message = format!("'{name}' cannot inherit from itself.");
            attrs.insert("message".to_string(), Value::str(message));
            return Err(RuntimeError::typed("X::Inheritance::SelfInherit", attrs));
        }
    }
    // A class of a stub is refused as such where it is declared, earlier.
    if packages.stubs.iter().any(|name| packages.parents.contains(last_part(name))) {
        return Ok(());
    }
    let mut unresolved: Vec<String> = packages
        .stubs
        .iter()
        .filter(|name| !packages.defined.contains_key(last_part(name)))
        .map(|name| crate::value::user_facing_type_name(name).into_owned())
        .collect();
    if unresolved.is_empty() {
        return Ok(());
    }
    unresolved.sort();
    unresolved.dedup();
    Err(super::run_dist::stubbed_packages_error(unresolved))
}
