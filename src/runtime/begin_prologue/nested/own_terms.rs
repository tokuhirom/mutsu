//! The sigilless names a `BEGIN` body (or a routine it calls) binds itself:
//! a `\a` parameter of a block or routine in it, a `my \x` declaration, and
//! the routine name of a `my &f` declaration (which `f(...)` calls). A term or
//! callee the body names that is one of them is the body's own, not one of
//! its unit.

use crate::ast::{ParamDef, Stmt};
use crate::ast_visit::{Visit, walk_param, walk_stmt};

/// The sigilless names `body` binds anywhere in it.
// Cost: O(n), n = size of `body`.
pub(super) fn sigilless_bindings(body: &[Stmt]) -> Vec<String> {
    let mut found = OwnTerms(Vec::new());
    for stmt in body {
        found.visit_stmt(stmt);
    }
    found.0
}

struct OwnTerms(Vec<String>);

impl OwnTerms {
    // Cost: O(k), k = names found so far.
    fn note(&mut self, name: &str) {
        if !self.0.iter().any(|known| known == name) {
            self.0.push(name.to_string());
        }
    }
}

impl<'ast> Visit<'ast> for OwnTerms {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::VarDecl { name, marks, .. } = stmt {
            if marks.sigilless_decl {
                self.note(name);
            } else if let Some(routine) = name.strip_prefix('&') {
                self.note(routine);
            }
        }
        walk_stmt(self, stmt);
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        if param.sigilless && !param.name.is_empty() {
            self.note(&param.name);
        }
        walk_param(self, param);
    }
}
