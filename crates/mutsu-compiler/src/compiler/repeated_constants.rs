//! A package constant that a nested scope declares again (`constant c = 1;
//! { constant c = 2 }`, #25029).
//!
//! Each declaration is the constant of its scope, and the package holds the
//! last one that ran. The package's store cannot answer for the name then, so
//! both are compiled as `my constant`, whose readers find it by scope, and
//! stored in the package besides.

use super::Compiler;
use super::core_named_types::opens_package;
use crate::ast::{ConstantSigil, Stmt};
use crate::ast_visit::{Visit, VisitMut, walk_stmt, walk_stmt_mut};
use crate::opcode::OpCode;
use crate::value::Value;
use std::collections::HashSet;

/// `name` with the sigil it is declared with: `$c` and `c` are two constants.
// Cost: O(|name|).
fn spelled(name: &str, sigil: ConstantSigil) -> String {
    format!("{}{name}", sigil.as_str())
}

#[derive(Default)]
struct Scan {
    /// The package constants declared so far in the scopes around the
    /// statement.
    in_scope: Vec<String>,
    out: HashSet<String>,
}

impl<'ast> Visit<'ast> for Scan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let crate::ast::sequence!(body) = stmt {
            for stmt in body {
                self.visit_stmt(stmt);
            }
            return;
        }
        if opens_package(stmt) {
            // Its constants are another package's.
            let around = std::mem::take(&mut self.in_scope);
            walk_stmt(self, stmt);
            self.in_scope = around;
        } else {
            let mark = self.in_scope.len();
            walk_stmt(self, stmt);
            self.in_scope.truncate(mark);
        }
        // An exported one is imported from the package's store.
        if let Stmt::VarDecl {
            name,
            is_our: true,
            is_export: false,
            constant: Some(sigil),
            ..
        } = stmt
        {
            let name = spelled(name, *sigil);
            if self.in_scope.contains(&name) {
                self.out.insert(name);
            } else {
                self.in_scope.push(name);
            }
        }
    }
}

/// The package constants of `stmts` that a scope inside their own declares
/// again.
// Cost: O(n * c), n = size of `stmts`, c = package constants in scope.
fn repeated_constants(stmts: &[Stmt]) -> HashSet<String> {
    let mut scan = Scan::default();
    for stmt in stmts {
        scan.visit_stmt(stmt);
    }
    scan.out
}

/// Rewrites the declarations of the constants it holds.
struct Lexicalize(HashSet<String>);

impl VisitMut for Lexicalize {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if let Stmt::VarDecl {
            name,
            is_our,
            is_export: false,
            constant: Some(sigil),
            marks,
            ..
        } = stmt
            && *is_our
            && self.0.contains(&spelled(name, *sigil))
        {
            *is_our = false;
            marks.in_package_too = true;
        }
        walk_stmt_mut(self, stmt);
    }
}

/// Make each package constant that several nested scopes of `stmts` declare a
/// `my constant`, which [`Compiler::compile_repeated_constant`] stores in the
/// package too. The BEGIN prologue takes a unit apart, so it asks for this
/// while the declarations are still together.
// Cost: as `repeated_constants`.
pub fn make_repeated_constants_lexical(stmts: &mut [Stmt]) {
    let repeated = repeated_constants(stmts);
    if !repeated.is_empty() {
        lexicalize(stmts, repeated);
    }
}

// Cost: O(n), n = size of `stmts`.
fn lexicalize(stmts: &mut [Stmt], repeated: HashSet<String>) {
    let mut pass = Lexicalize(repeated);
    for stmt in stmts {
        pass.visit_stmt_mut(stmt);
    }
}

/// [`make_repeated_constants_lexical`] on a copy; `None` when there is no such
/// constant.
// Cost: as `repeated_constants`; with such a constant also a copy of `stmts`.
pub(super) fn as_lexical(stmts: &[Stmt]) -> Option<Vec<Stmt>> {
    let repeated = repeated_constants(stmts);
    if repeated.is_empty() {
        return None;
    }
    let mut out = stmts.to_vec();
    lexicalize(&mut out, repeated);
    Some(out)
}

impl Compiler {
    /// Compile the package constant `stmt` as one of its scope, and store it in
    /// the package.
    // Cost: O(n), n = size of `stmt` (it is copied).
    pub(super) fn compile_repeated_constant(
        &mut self,
        stmt: &Stmt,
        name: &str,
        sigil: Option<ConstantSigil>,
    ) {
        let mut own = stmt.clone();
        if let Stmt::VarDecl { marks, .. } = &mut own {
            marks.in_package_too = false;
        }
        self.compile_stmt_inner(&own);
        let storage = crate::term_names::decl_storage_name(name, sigil);
        if let Some(&slot) = self.local_map.get(&storage) {
            let key = self.qualify_our_storage_name(name, &storage);
            let name_idx = self.code.add_constant(Value::str(key));
            self.code.emit(OpCode::GetLocal(slot));
            self.code.emit(OpCode::PublishHidingConstant { name_idx });
        }
    }
}
