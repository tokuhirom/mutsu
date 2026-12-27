//! What a `use` puts in its scope against what the scope declares: `use Test;
//! class Test { }` (#25116).

use super::redeclared_type::DeclaredType;
use super::{Ctx, ScopeDiagnostic};
use crate::ast::Stmt;

impl Ctx {
    /// Records the names that `stmt`, a `use` or a `need`, installs in the
    /// innermost scope, and refuses one that the scope has declared.
    // Cost: O(n), n = the names.
    pub(super) fn note_imported_names(&mut self, stmt: &Stmt) {
        let (module, tags) = match stmt {
            Stmt::Use {
                module,
                tags,
                condition: None,
                ..
            } => (module, Some(tags.as_slice())),
            Stmt::Need { module } => (module, None),
            _ => return,
        };
        if self.repeats_declaration {
            return;
        }
        for installed in crate::parser::installed_by(module, tags) {
            let name = installed.name;
            let term = self.has_lexical_term(&name);
            let Some(scope) = self.own_scope_mut() else {
                return;
            };
            let own = scope.types.get(&name);
            // A stub that the scope has is still completed by its own type.
            if own.is_some_and(DeclaredType::is_stub) {
                continue;
            }
            let declared = own.is_some();
            let known = scope
                .imported
                .insert(name.clone(), installed.role)
                .is_some();
            if known || self.found.is_some() {
                continue;
            }
            if term {
                self.refuse_term_and_type(&name);
            } else if declared {
                let at = self.statement.is_some().then_some(self.statement.from);
                self.found = Some(ScopeDiagnostic::RedeclaredSymbol(name, self.line, at));
            }
        }
    }

    /// Whether a `use` has put `name` in the innermost scope, where the type
    /// `now` cannot be declared any more.
    // Cost: O(1) expected.
    pub(super) fn is_imported_type(&self, name: &str, now: &DeclaredType) -> bool {
        self.imported_name(name)
            .is_some_and(|role| !(role && now.is_role()))
    }

    /// Whether the name a `use` has put in the innermost scope is a role;
    /// `None` when it has put no such name there.
    // Cost: O(1) expected.
    pub(super) fn imported_name(&self, name: &str) -> Option<bool> {
        self.own_scope()?.imported.get(name).copied()
    }
}
