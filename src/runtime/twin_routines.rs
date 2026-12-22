//! Routines whose declarations are the same text on the same line.
//!
//! A compiled body is filed under its routine's name and the fingerprint of
//! its declaration, and the run-time dispatch finds it again by recomputing
//! that fingerprint. The fingerprint covers the body's line markers, so two
//! declarations of the same text are told apart by their lines. That fails for
//! two on one line, and for the copy a lifted `BEGIN` declares of a routine of
//! its scope (`begin_prologue::nested`): both would share one compiled body,
//! although each may call a routine only its own block declares
//! (`{ my sub h { 5 }; multi g { h() } }; { my sub h { 6 }; multi g { h() } }`,
//! #23108).
//!
//! So each further declaration gets its line marker repeated at the head of
//! its body, once more than the previous one: nothing runs differently, and
//! its fingerprint is its own.

use crate::ast::{SrcSpan, Stmt, function_body_fingerprint};
use crate::ast_visit::{Visit, VisitMut, walk_stmt, walk_stmt_mut};
use crate::symbol::Symbol;
use std::collections::{HashMap, HashSet};

/// The names more than one `sub` of the unit is declared under.
#[derive(Default)]
struct Repeated {
    seen: HashSet<Symbol>,
    repeated: HashSet<Symbol>,
}

impl<'ast> Visit<'ast> for Repeated {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::SubDecl { name, .. } = stmt
            && !self.seen.insert(*name)
        {
            self.repeated.insert(*name);
        }
        walk_stmt(self, stmt);
    }
}

struct Separate {
    names: HashSet<Symbol>,
    /// How many declarations had the name and fingerprint so far.
    declared: HashMap<(Symbol, u64), usize>,
    /// The line of the statements being walked.
    line: i64,
}

impl VisitMut for Separate {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if let Stmt::SetLine(line, _) = stmt {
            self.line = *line;
        }
        let line = self.line;
        // The routines inside go first: their markers are part of this one's
        // fingerprint.
        walk_stmt_mut(self, stmt);
        let Stmt::SubDecl {
            name,
            params,
            param_defs,
            body,
            ..
        } = stmt
        else {
            return;
        };
        if !self.names.contains(name) || super::registration::is_stub_routine_body(body) {
            return;
        }
        let fingerprint = function_body_fingerprint(params, param_defs, body);
        let earlier = self.declared.entry((*name, fingerprint)).or_insert(0);
        let copies = *earlier;
        *earlier += 1;
        if copies == 0 {
            return;
        }
        let marker = body
            .iter()
            .find_map(|stmt| match stmt {
                Stmt::SetLine(line, span) => Some(Stmt::SetLine(*line, *span)),
                _ => None,
            })
            .unwrap_or(Stmt::SetLine(line, SrcSpan::NONE));
        body.splice(0..0, std::iter::repeat_n(marker, copies));
    }
}

/// Give every `sub` of a unit whose text and line another one has a
/// fingerprint of its own.
// Cost: O(n), n = size of the unit's AST; the declarations are hashed only when
// two have the same name.
pub(super) fn separate(stmts: &mut [Stmt]) {
    let mut repeated = Repeated::default();
    for stmt in stmts.iter() {
        repeated.visit_stmt(stmt);
    }
    if repeated.repeated.is_empty() {
        return;
    }
    let mut pass = Separate {
        names: repeated.repeated,
        declared: HashMap::new(),
        line: 0,
    };
    for stmt in stmts.iter_mut() {
        pass.visit_stmt_mut(stmt);
    }
}
