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
//!
//! A lifted `BEGIN` that takes its routine as an object (`&wp.wrap(...)`) may
//! change it, and the change belongs to the declaration: that copy and the
//! routine stay one.
//!
//! The units of two `EVAL`s run in one interpreter and both start at line 1,
//! so their routines meet the same way. A routine that an `EVAL`'d unit
//! declares inside a block or another routine carries its unit's fingerprint
//! in such a marker ([`separate_in_eval`]).

use crate::ast::{Expr, PhaserKind, SrcSpan, Stmt, function_body_fingerprint};
use crate::ast_visit::{Visit, VisitMut, walk_expr, walk_stmt, walk_stmt_mut};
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

/// The names a `BEGIN` body reads as `&name`.
#[derive(Default)]
struct CodeObjects(HashSet<Symbol>);

impl<'ast> Visit<'ast> for CodeObjects {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::CodeVar(name) = expr {
            self.0.insert(Symbol::intern(name));
        }
        walk_expr(self, expr);
    }
}

struct Separate {
    names: HashSet<Symbol>,
    /// The routines the `BEGIN` being walked takes as objects.
    begin_objects: HashSet<Symbol>,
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
        if let Stmt::Phaser {
            kind: PhaserKind::Begin,
            body,
            ..
        } = stmt
        {
            let mut objects = CodeObjects::default();
            for stmt in body.iter() {
                objects.visit_stmt(stmt);
            }
            let outer = std::mem::replace(&mut self.begin_objects, objects.0);
            walk_stmt_mut(self, stmt);
            self.begin_objects = outer;
            return;
        }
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
        if !self.names.contains(name)
            || self.begin_objects.contains(name)
            || super::registration::is_stub_routine_body(body) {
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
        begin_objects: HashSet::new(),
        declared: HashMap::new(),
        line: 0,
    };
    for stmt in stmts.iter_mut() {
        pass.visit_stmt_mut(stmt);
    }
}

/// Marks each `sub` nested in a block or routine with the unit it is in.
struct MarkUnit {
    unit: Option<i64>,
    /// How many blocks and routines are around the statements being walked.
    depth: usize,
    line: i64,
    found: bool,
}

impl VisitMut for MarkUnit {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if let Stmt::SetLine(line, _) = stmt {
            self.line = *line;
            return;
        }
        let line = self.line;
        self.depth += 1;
        walk_stmt_mut(self, stmt);
        self.depth -= 1;
        let Stmt::SubDecl { body, .. } = stmt else {
            return;
        };
        if self.depth == 0 || super::registration::is_stub_routine_body(body) {
            return;
        }
        self.found = true;
        let Some(unit) = self.unit else {
            return;
        };
        // The routine's own line stays the first and the last one set. It is
        // read off the body, which a lifted `BEGIN`'s copy shares.
        let line = body
            .iter()
            .find_map(|stmt| match stmt {
                Stmt::SetLine(line, _) => Some(*line),
                _ => None,
            })
            .unwrap_or(line);
        let marker = |line| Stmt::SetLine(line, SrcSpan::NONE);
        body.splice(0..0, [marker(line), marker(unit), marker(line)]);
    }
}

/// [`separate`] for the unit of an `EVAL`: its nested routines are also told
/// apart from those another `EVAL`'d text declares.
// Cost: O(n), n = size of the unit's AST; it is hashed only when it declares a
// nested `sub`.
pub(super) fn separate_in_eval(stmts: &mut [Stmt]) {
    let mut pass = MarkUnit {
        unit: None,
        depth: 0,
        line: 0,
        found: false,
    };
    for stmt in stmts.iter_mut() {
        pass.visit_stmt_mut(stmt);
    }
    if pass.found {
        let unit = function_body_fingerprint(&[], &[], stmts);
        pass.unit = Some((unit & 0x7fff_ffff) as i64);
        for stmt in stmts.iter_mut() {
            pass.visit_stmt_mut(stmt);
        }
    }
    separate(stmts);
}
