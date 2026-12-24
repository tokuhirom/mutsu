//! Which free variables of a nested body mean an enclosing `my`, in a unit that
//! also declares a package variable of the name.
//!
//! A routine of a package names the package's `our $x` by its bare name, which
//! the VM resolves through the package (`vm_our_package_vars`). In
//! `module M { my $q = 3; { our $q = 5 }; sub g { $q } }` the nearest
//! declaration around `g` is the `my`, and only the compiler knows that: it
//! records the name in `CompiledCode::my_over_our` and the VM then leaves
//! the package variable alone (#23622).

use super::Compiler;
use crate::ast::Stmt;
use crate::ast_visit::{Visit, walk_stmt};
use crate::symbol::Symbol;
use std::collections::HashSet;
use std::sync::Arc;

/// The names a unit declares with `our`, at any depth.
// Cost: O(n), n = size of the unit's AST.
pub fn unit_our_names(stmts: &[Stmt]) -> HashSet<String> {
    let mut scan = Scan::default();
    for stmt in stmts {
        scan.visit_stmt(stmt);
    }
    scan.names
}

#[derive(Default)]
struct Scan {
    names: HashSet<String>,
}

impl<'ast> Visit<'ast> for Scan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::VarDecl {
            name, is_our: true, ..
        } = stmt
        {
            self.names.insert(name.clone());
        }
        walk_stmt(self, stmt);
    }
}

/// The variables a class body declares at its own level. They belong to no
/// scope frame, since each statement of the body compiles alone.
#[derive(Default, Clone)]
pub struct ClassBodyNames {
    lexical: HashSet<String>,
    package: HashSet<String>,
}

impl ClassBodyNames {
    // Cost: O(n), n = statements at the body's own level.
    fn of(body: &[Stmt]) -> Self {
        let mut names = Self::default();
        for stmt in crate::ast::scope_members(body) {
            if let Stmt::VarDecl { name, is_our, .. } = stmt {
                let own = if *is_our {
                    &mut names.package
                } else {
                    &mut names.lexical
                };
                own.insert(name.clone());
            }
        }
        names
    }
}

impl Compiler {
    /// Compile the parts of a class body with `f`, its own declarations known
    /// to `inherit_my_over_our`.
    // Cost: O(n) as `ClassBodyNames::of`, plus `f`.
    pub(super) fn within_class_body_names<R>(
        &mut self,
        body: &[Stmt],
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let unit_has_our = self.unit_our_names.as_ref().is_some_and(|n| !n.is_empty());
        let own = unit_has_our.then(|| ClassBodyNames::of(body));
        let saved = std::mem::replace(&mut self.class_body_names, own);
        let result = f(self);
        self.class_body_names = saved;
        result
    }

    /// Note the unit's `our` names, once: a nested body's compiler was handed
    /// its unit's.
    // Cost: as `unit_our_names` the first time, then O(1).
    pub(super) fn note_unit_our_names(&mut self, stmts: &[Stmt]) {
        if self.unit_our_names.is_none() {
            self.unit_our_names = Some(Arc::new(unit_our_names(stmts)));
        }
    }

    /// Hand a nested body's compiler the unit's `our` names, and those of them
    /// whose nearest declaration around the body is not an `our`.
    // Cost: O(o * s), o = names the unit declares `our`, s = open scopes.
    pub(super) fn inherit_my_over_our(&self, sub: &mut Compiler) {
        sub.unit_our_names.clone_from(&self.unit_our_names);
        let Some(names) = self.unit_our_names.as_ref().filter(|n| !n.is_empty()) else {
            return;
        };
        sub.my_over_our = names
            .iter()
            .filter(|name| {
                if let Some(body) = &self.class_body_names {
                    if body.package.contains(*name) {
                        return false;
                    }
                    if body.lexical.contains(*name) {
                        return true;
                    }
                }
                match self
                    .local_scopes
                    .iter()
                    .rev()
                    .find(|frame| frame.declares(name))
                {
                    Some(frame) => !frame.declares_our(name),
                    None => self.my_over_our.contains(*name),
                }
            })
            .cloned()
            .collect();
    }

    /// The names the innermost scope declares with `my` while the unit declares
    /// a package variable of the name somewhere.
    // Cost: O(o), o = names the unit declares `our`.
    pub(super) fn scope_my_beside_our(&self) -> Vec<String> {
        let (Some(names), Some(frame)) = (&self.unit_our_names, self.local_scopes.last()) else {
            return Vec::new();
        };
        let mut own: Vec<String> = names
            .iter()
            .filter(|name| frame.declares(name) && !frame.declares_our(name))
            .cloned()
            .collect();
        own.sort_unstable();
        own
    }

    /// Fill `CompiledCode::my_over_our`.
    // Cost: O(m log m), m = the names; O(1) for most units.
    pub(super) fn record_my_over_our(&mut self) {
        if self.my_over_our.is_empty() {
            return;
        }
        let mut names: Vec<&String> = self.my_over_our.iter().collect();
        names.sort_unstable();
        self.code.my_over_our = names.into_iter().map(|n| Symbol::intern(n)).collect();
    }

    /// Before a declaration of `name`: when the slot it would take over from a
    /// scope that has ended belongs to a variable of the other kind (`my`
    /// against `our`), leave that slot to it. What a store to a slot does
    /// beyond the slot follows from `CompiledCode::our_locals`, so one slot
    /// cannot be both (`{ my $q = 3 }; our $q = 5`).
    // Cost: O(s + o), s = open scopes, o = `our` slots of the chunk.
    pub(super) fn keep_my_and_our_slots_apart(&mut self, name: &str, is_our: bool) {
        let Some(&slot) = self.local_map.get(name) else {
            return;
        };
        if self.declared_slots.contains(&slot)
            && self
                .code
                .our_locals
                .iter()
                .any(|(s, _)| *s == slot as usize)
                != is_our
            && !self
                .local_scopes
                .iter()
                .any(|frame| frame.contains_key(name))
        {
            self.local_map.remove(name);
        }
    }
}
