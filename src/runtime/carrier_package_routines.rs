//! The routines that hide an imported one of their name from the code of a
//! regex: `use M; grammar G { sub f { 3 }; token TOP { a { say f } } }` calls
//! the grammar's `f` where `M` exports one too.

use super::Interpreter;
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmts};
use crate::symbol::Symbol;

/// The names a piece of code calls routines by.
struct CalledNames(Vec<Symbol>);

impl<'ast> Visit<'ast> for CalledNames {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::BareWord(name) = expr {
            self.0.push(Symbol::intern(name));
        }
        walk_expr(self, expr);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if matches!(kind, NameKind::Call | NameKind::UserRoutineCall) {
            self.0.push(Symbol::intern(name));
        }
    }
}

impl Interpreter {
    /// `around`, the routines whose bindings a regex literal holds, and those
    /// that `body`, code of the regex, calls and the literal's package
    /// declares as plain ones.
    // Cost: O(n) hash probes, n = size of `body`; O(1) in `GLOBAL`.
    pub(super) fn carrier_package_routines(&self, body: &[Stmt], around: &[Symbol]) -> Vec<Symbol> {
        let mut routines = around.to_vec();
        let Some(package) = self.env().get_sym(Self::regex_package_key()) else {
            return routines;
        };
        let package = package.to_string_value();
        if Symbol::intern(&package) == crate::symbol::wk::global_package() {
            return routines;
        }
        let mut called = CalledNames(Vec::new());
        walk_stmts(&mut called, body);
        let registry = self.types.routines();
        routines.extend(called.0.into_iter().filter(|name| {
            super::dispatch_key::qualified_lookup(&package, name.as_str())
                .is_some_and(|key| registry.functions.contains_key(&key))
        }));
        routines
    }
}
