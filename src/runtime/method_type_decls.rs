//! Which classes and roles have a method whose body declares a type.
//!
//! A `my class X {}` or `my subset X` inside a method registers under the package current when
//! the declaration runs, and Rakudo names it after the enclosing package
//! (`Q::X`). Method dispatch only anchors `current_package` to the owner class
//! in a few cases (class-scoped subs, package lexicals, ...), so an owner with a
//! nested-type-declaring method must be recorded for it to anchor as well.

use crate::ast::Stmt;
use crate::ast_visit::{Visit, walk_stmt};
use crate::opcode::CompiledMethodDecl;

/// Finds a class, role or subset declaration anywhere in a statement tree.
struct FindsTypeDecl {
    found: bool,
}

impl<'ast> Visit<'ast> for FindsTypeDecl {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        if matches!(
            stmt,
            Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } | Stmt::SubsetDecl { .. }
        ) {
            self.found = true;
            return;
        }
        walk_stmt(self, stmt);
    }
}

/// Whether any of `methods` declares a class, role or subset in its body.
// Cost: O(n), n = total size of the method bodies' ASTs.
pub(crate) fn methods_declare_types(methods: &[CompiledMethodDecl]) -> bool {
    let mut finder = FindsTypeDecl { found: false };
    for method in methods {
        for stmt in &method.body {
            finder.visit_stmt(stmt);
        }
    }
    finder.found
}
