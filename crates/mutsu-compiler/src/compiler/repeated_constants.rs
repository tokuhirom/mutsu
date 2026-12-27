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
    /// Those of the scanned package that a nested scope declares again.
    out: HashSet<String>,
    /// Whether a package further in has such a constant.
    nested: bool,
}

/// What [`Scan`] finds in the package that `stmt` opens.
// Cost: O(n * c), n = size of `stmt`, c = package constants in scope.
fn scan_package(stmt: &Stmt) -> Scan {
    let mut scan = Scan::default();
    walk_stmt(&mut scan, stmt);
    scan
}

impl<'ast> Visit<'ast> for Scan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if matches!(stmt, crate::ast::sequence!(_)) {
            // Its declarations are those of the list it stands in.
            walk_stmt(self, stmt);
            return;
        }
        if opens_package(stmt) {
            // Its constants are another package's.
            let inner = scan_package(stmt);
            self.nested |= inner.nested || !inner.out.is_empty();
        } else {
            let mark = self.in_scope.len();
            walk_stmt(self, stmt);
            self.in_scope.truncate(mark);
        }
        // A nested `my` one takes the name from the package's as well.
        if let Stmt::VarDecl {
            name,
            is_our: false,
            constant: Some(sigil),
            ..
        } = stmt
        {
            let name = spelled(name, *sigil);
            if self.in_scope.contains(&name) {
                self.out.insert(name);
            }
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
/// again, and whether a package in `stmts` has some of its own.
// Cost: O(n * c), n = size of `stmts`, c = package constants in scope.
fn repeated_constants(stmts: &[Stmt]) -> Scan {
    let mut scan = Scan::default();
    for stmt in stmts {
        scan.visit_stmt(stmt);
    }
    scan
}

/// Rewrites the declarations of the constants it holds, those of the package
/// being walked.
struct Lexicalize(HashSet<String>);

impl VisitMut for Lexicalize {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if opens_package(stmt) {
            // A constant of the same name there is another one.
            let around = std::mem::replace(&mut self.0, scan_package(stmt).out);
            walk_stmt_mut(self, stmt);
            self.0 = around;
            return;
        }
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
    if repeated.nested || !repeated.out.is_empty() {
        lexicalize(stmts, repeated.out);
    }
}

// Cost: O(n * d), n = size of `stmts`, d = depth of nested packages.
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
    if !repeated.nested && repeated.out.is_empty() {
        return None;
    }
    let mut out = stmts.to_vec();
    lexicalize(&mut out, repeated.out);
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
        self.publish_repeated_constant(name, sigil);
    }

    /// Store the constant `name`, just compiled as one of its scope, in the
    /// package.
    // Cost: O(|name|).
    pub(super) fn publish_repeated_constant(&mut self, name: &str, sigil: Option<ConstantSigil>) {
        let storage = crate::term_names::decl_storage_name(name, sigil);
        if let Some(&slot) = self.local_map.get(&storage) {
            let key = self.qualify_our_storage_name(name, &storage);
            let name_idx = self.code.add_constant(Value::str(key));
            self.code.emit(OpCode::GetLocal(slot));
            self.code.emit(OpCode::PublishHidingConstant { name_idx });
        }
    }
}
