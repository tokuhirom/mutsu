//! Whether a program's nested parse-time `BEGIN` could keep a routine of its
//! scopes past its run (#20166). The loader installs those routines for the
//! run only and takes them out again after it; a `BEGIN` that keeps one
//! (stores `&name`, hands it on, or makes a closure that calls it) stays in
//! the prologue.

use super::*;
use crate::ast::{Expr, Stmt};

/// The `Routine` methods whose result is a plain value that holds no routine
/// object: reading one of a scope routine keeps nothing past the run.
const VALUE_METHODS: &[&str] = &[
    "name",
    "arity",
    "count",
    "is_dispatcher",
    "is-wrapped",
    "multi",
    "onlystar",
    "soft",
    "yada",
    "file",
    "line",
    "gist",
    "raku",
    "perl",
    "Str",
    "WHICH",
    "defined",
    "DEFINITE",
    "Bool",
    "elems",
    "Numeric",
    "Int",
];

/// The `Routine` methods that only read it and return something that may
/// still hold the routine (its candidates, its signature): harmless only when
/// a method of [`VALUE_METHODS`] then reduces the result to a plain value.
const ROUTINE_READS: &[&str] = &["candidates", "dispatchees", "signature"];

/// Whether `expr` is `&name` read through a chain of read-only methods that
/// ends in a plain value (`&f.candidates.elems`, `&f.signature.raku`,
/// `&f.name`), with no arguments anywhere in the chain.
// Cost: O(d), d = length of the method chain.
fn plain_value_read(expr: &Expr) -> bool {
    fn reads_routine(expr: &Expr) -> bool {
        match expr {
            Expr::CodeVar(_) => true,
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                ..
            } => args.is_empty() && ROUTINE_READS.contains(&name.resolve().as_str()) && reads_routine(target),
            _ => false,
        }
    }
    matches!(
        expr,
        Expr::MethodCall { target, name, args, modifier: None, .. }
            if args.is_empty()
                && VALUE_METHODS.contains(&name.resolve().as_str())
                && reads_routine(target)
    )
}

impl Interpreter {
    /// Whether `body`, a nested `BEGIN`'s, could keep one of `subs`, routines
    /// of its scopes it installs for its run only, past the run: it takes
    /// `&name` as a value, or makes a closure that calls one (#20166). A call
    /// through the code object (`&name(...)`) and a read-only method chain
    /// that ends in a plain value (`&name.candidates.elems`) outside a
    /// closure keep nothing, as a plain call does not.
    // Cost: O(n), n = size of `body`.
    pub(super) fn keeps_scope_routine(body: &[Stmt], subs: &[String]) -> bool {
        struct Keeps<'a> {
            subs: &'a [String],
            closures: usize,
            found: bool,
        }
        impl Keeps<'_> {
            fn named(&self, name: &str) -> bool {
                self.subs.iter().any(|sub| sub == name)
            }
        }
        impl<'ast> crate::ast_visit::Visit<'ast> for Keeps<'_> {
            fn visit_stmt(&mut self, stmt: &'ast Stmt) {
                let closure = matches!(stmt, Stmt::SubDecl { .. });
                self.closures += usize::from(closure);
                if !self.found {
                    crate::ast_visit::walk_stmt(self, stmt);
                }
                self.closures -= usize::from(closure);
            }
            fn visit_expr(&mut self, expr: &'ast Expr) {
                match expr {
                    Expr::CodeVar(name) if self.named(name) => self.found = true,
                    Expr::Call { name, .. } if self.closures > 0 && self.named(&name.resolve()) => {
                        self.found = true;
                    }
                    // `&name(...)` outside a closure: the call's result, as
                    // `name(...)`.
                    Expr::CallOn { target, args } if self.closures == 0 && matches!(target.as_ref(), Expr::CodeVar(_)) => {
                        for arg in args {
                            self.visit_expr(arg);
                        }
                        return;
                    }
                    // A plain value read off `&name`: the chain has no
                    // arguments, so nothing else is in it.
                    _ if self.closures == 0 && plain_value_read(expr) => return,
                    _ => {}
                }
                let closure = matches!(
                    expr,
                    Expr::Block(_)
                        | Expr::AnonSub { .. }
                        | Expr::AnonSubParams { .. }
                        | Expr::Lambda { .. }
                        | Expr::WhateverCurry(..)
                );
                self.closures += usize::from(closure);
                if !self.found {
                    crate::ast_visit::walk_expr(self, expr);
                }
                self.closures -= usize::from(closure);
            }
        }
        let mut keeps = Keeps {
            subs,
            closures: 0,
            found: false,
        };
        for stmt in body {
            crate::ast_visit::Visit::visit_stmt(&mut keeps, stmt);
        }
        keeps.found
    }
}
