//! One declaration site for a `my class` or `my role` stub and its definition.
//!
//! `my class C {...}; my class C { my class In { }; method m { In.new } }`
//! declares one class in two statements. The run time registers it under the
//! stub's storage name (`C\0<decl-id>`, ADR-0047), while the compiler names
//! what the body declares (`C\0<decl-id>::In\0…`) after the definition's own
//! site. This pass gives the definition the stub's site, so both agree.

use std::collections::HashMap;

use crate::ast::Stmt;
use crate::ast_visit::{VisitMut, walk_stmt_mut, walk_stmts_mut};
use crate::symbol::Symbol;

/// The `my` classes and roles of one statement list that are stubs so far, by name,
/// with the stub's site.
pub(super) type OpenStubs = HashMap<Symbol, u64>;

/// Whether `stmt` is the stub of a `my` class, grammar or role.
// Cost: O(1) for any other statement, else O(m), m = markers in its body.
pub(super) fn is_lexical_stub(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::ClassDecl { is_lexical: true, decl_id: 1.., body, .. }
        | Stmt::RoleDecl { is_lexical: true, decl_id: 1.., body, .. }
            if crate::ast::stub::is_stub_body(body)
    )
}

/// Give each definition in `stmts` that completes a stub the stub's site.
/// `open` holds the stubs of the same list the statements before left open,
/// and is brought up to date.
// Cost: O(n), n = size of `stmts`.
pub(super) fn share(open: &mut OpenStubs, stmts: &mut [Stmt]) {
    let mut pass = StubSites {
        lists: vec![std::mem::take(open)],
    };
    for stmt in stmts {
        pass.visit_stmt_mut(stmt);
    }
    *open = pass.lists.swap_remove(0);
}

struct StubSites {
    /// The open statement lists, innermost last.
    lists: Vec<OpenStubs>,
}

impl VisitMut for StubSites {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        self.lists.push(OpenStubs::new());
        walk_stmts_mut(self, body);
        self.lists.pop();
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        // A traited declaration is wrapped with its metadata, in the same list.
        if let crate::ast::sequence!(inner) = stmt {
            for stmt in inner {
                self.visit_stmt_mut(stmt);
            }
            return;
        }
        let stub = is_lexical_stub(stmt);
        if let Stmt::ClassDecl {
            name,
            is_lexical: true,
            decl_id: decl_id @ 1..,
            ..
        }
        | Stmt::RoleDecl {
            name,
            is_lexical: true,
            decl_id: decl_id @ 1..,
            ..
        } = stmt
            && let Some(list) = self.lists.last_mut()
        {
            if stub {
                list.entry(*name).or_insert(*decl_id);
            } else if let Some(site) = list.remove(name) {
                *decl_id = site;
            }
        }
        walk_stmt_mut(self, stmt);
    }
}
