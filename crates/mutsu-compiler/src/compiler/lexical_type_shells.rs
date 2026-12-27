//! Lexical types ahead of the place that declares them (#25215).
//!
//! A `my class` or `my role` is a compile-time declaration: its scope knows the
//! type before the declaration's own code runs, and also when that code never
//! runs. mutsu registers it where it is written. Where the scope can tell the
//! difference, a declaration-only shell of the type (see
//! [`Compiler::hoist_type_decl_shells`]) registers ahead of a statement:
//!
//! - a declaration that is a term of an operator, a ternary or a loop's
//!   condition (`my $r = (0 && my role R { })`): ahead of that statement;
//! - a declaration that follows code, when routines declared behind it mention
//!   the type (`my $x = g(); my class C { }; sub g { C.new }`): ahead of the
//!   first statement that runs code.

use super::Compiler;
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt};

/// Which declaration-only registration of a class or role
/// [`Compiler::emit_type_decl_shell`] emits.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum TypeShell {
    /// The forward reference of a type its scope declares further on.
    Forward,
    /// That of a declaration nested in code (`Stmt::NestedTypeShells`), the
    /// compile-time composition (`HoistedShell::Nested`).
    Nested,
    /// The same, registered as the scope that declares the type is entered.
    Entry,
}

/// Finds the lexical types a statement declares in a term that may not run, or
/// that runs in a scope of its own, without entering the blocks nested in it.
struct TermTypes {
    conditional: bool,
    found: Vec<Stmt>,
}

impl TermTypes {
    // Cost: that of `walk`.
    fn conditionally(&mut self, walk: impl FnOnce(&mut Self)) {
        let saved = std::mem::replace(&mut self.conditional, true);
        walk(self);
        self.conditional = saved;
    }
}

impl<'ast> Visit<'ast> for TermTypes {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } => {
                if self.conditional && is_shellable(stmt) {
                    self.found.push(stmt.clone());
                }
            }
            Stmt::While { cond, .. } => self.conditionally(|v| v.visit_expr(cond)),
            Stmt::Loop {
                cond: Some(cond), ..
            } => self.conditionally(|v| v.visit_expr(cond)),
            Stmt::SubDecl { .. }
            | Stmt::MethodDecl { .. }
            | Stmt::ProtoDecl { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::Package { .. }
            | Stmt::Phaser { .. }
            | Stmt::Loop { .. } => {}
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Binary { .. } | Expr::Ternary { .. } => {
                self.conditionally(|v| walk_expr(v, expr));
            }
            _ => walk_expr(self, expr),
        }
    }

    // A nested block declares its types in its own scope.
    fn visit_stmts(&mut self, _body: &'ast [Stmt]) {}
}

/// Whether a subtree mentions the type `name`, also as `Name::Part`.
struct Mentions<'a> {
    name: &'a str,
    found: bool,
}

impl<'ast> Visit<'ast> for Mentions<'_> {
    fn visit_name(&mut self, name: &str, _kind: NameKind) {
        self.found |= name
            .strip_prefix(self.name)
            .is_some_and(|rest| rest.is_empty() || rest.starts_with([':', '[', '(']));
    }
}

/// Whether `stmt` declares a lexical type a shell can stand for: not a stub,
/// and with a name that is written out.
// Cost: O(1) for a role, O(s) for a class, s = statements of a stub body.
fn is_shellable(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::ClassDecl {
            is_lexical: true,
            is_unit: false,
            name_expr: None,
            body,
            marks,
            ..
        } => !marks.anon && !Compiler::is_stub_class_body(body),
        Stmt::RoleDecl {
            is_lexical: true,
            marks,
            body,
            ..
        } => !marks.anon && !Compiler::is_stub_class_body(body),
        _ => false,
    }
}

/// The name a type declaration writes.
// Cost: O(1).
fn declared_name(stmt: &Stmt) -> Option<&'static str> {
    match stmt {
        Stmt::ClassDecl { name, .. } | Stmt::RoleDecl { name, .. } => Some(name.as_str()),
        _ => None,
    }
}

impl Compiler {
    /// Files the shells of the lexical types of the scope `stmts` with the
    /// statements they register ahead of (see the module documentation);
    /// [`Self::emit_lexical_type_shells`] emits them.
    // Cost: O(n), n = size of the scope's own expressions, plus O(t * b) when
    // types are declared behind code, t = those types, b = size of the scope
    // with its nested bodies.
    pub(super) fn plan_lexical_type_shells(&mut self, stmts: &[Stmt]) {
        // What an earlier scope whose statements stood at these addresses
        // (a copy that is gone) left unused is not of this one.
        let own = stmts.as_ptr_range();
        let own = own.start.addr()..own.end.addr();
        self.lexical_type_shells
            .retain(|(addr, _)| !own.contains(addr));
        for stmt in stmts {
            let mut terms = TermTypes {
                conditional: false,
                found: Vec::new(),
            };
            terms.visit_stmt(stmt);
            for decl in terms.found {
                self.file_type_shell(stmt, decl);
            }
        }
        let Some(first_code) = stmts.iter().position(|s| {
            !s.is_marker() && !Self::runs_no_user_code(s) && !Self::stmt_is_inert_prefix(s)
        }) else {
            return;
        };
        // With an `ENTER` phaser the scope's types all have a shell.
        if !stmts[first_code..].iter().any(is_shellable) || Self::has_enter_phaser(stmts) {
            return;
        }
        // From the last declaration back: a type is needed by the routines
        // declared behind it and by the needed types behind it.
        let mut needing: Vec<&Stmt> = Vec::new();
        let mut needed: Vec<&Stmt> = Vec::new();
        for (at, stmt) in stmts.iter().enumerate().skip(first_code).rev() {
            if matches!(stmt, Stmt::SubDecl { .. }) {
                needing.push(stmt);
                continue;
            }
            let Some(name) = declared_name(stmt).filter(|_| is_shellable(stmt)) else {
                continue;
            };
            let mentioned = |among: &mut dyn Iterator<Item = &Stmt>| {
                let mut mentions = Mentions { name, found: false };
                among.for_each(|other| mentions.visit_stmt(other));
                mentions.found
            };
            // Code ahead of the declaration that writes the name means the
            // type of a scope further out.
            if mentioned(&mut needing.iter().copied()) && !mentioned(&mut stmts[..at].iter()) {
                needing.push(stmt);
                needed.push(stmt);
            }
        }
        for decl in needed.into_iter().rev() {
            self.file_type_shell(&stmts[first_code], decl.clone());
        }
    }

    /// Has the shell of `decl` register ahead of `before`.
    // Cost: O(p), p = shells that are filed and not emitted yet.
    fn file_type_shell(&mut self, before: &Stmt, decl: Stmt) {
        let at = std::ptr::from_ref(before).addr();
        match self
            .lexical_type_shells
            .iter_mut()
            .find(|(addr, _)| *addr == at)
        {
            Some((_, shells)) => shells.push(decl),
            None => self.lexical_type_shells.push((at, vec![decl])),
        }
    }

    /// Emits the shells filed ahead of `stmt`.
    // Cost: O(1) with none filed; else O(p) plus the size of the shells.
    pub(super) fn emit_lexical_type_shells(&mut self, stmt: &Stmt) {
        if self.lexical_type_shells.is_empty() {
            return;
        }
        let at = std::ptr::from_ref(stmt).addr();
        let Some(found) = self
            .lexical_type_shells
            .iter()
            .position(|(addr, _)| *addr == at)
        else {
            return;
        };
        let (_, shells) = self.lexical_type_shells.swap_remove(found);
        for shell in &shells {
            self.emit_type_decl_shell(shell, TypeShell::Entry);
        }
    }
}
