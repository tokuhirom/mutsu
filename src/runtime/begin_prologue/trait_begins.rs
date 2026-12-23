//! A nested routine's user traits run at BEGIN time (#22290).
//!
//! Rakudo applies `trait_mod:<is>` to a routine once, while compiling its
//! declaration. A top-level `sub` is hoisted into the unit prologue, so its
//! traits already run before the mainline. A `sub` declared in a nested block
//! registers only when the block is entered, and ran its traits then, on
//! every entry. A registry that a trait fills (Test::Fuzz's `is fuzzed`) was
//! still empty for code that ran before the block.
//!
//! So this pass puts a `BEGIN` holding a copy of the declaration right before
//! each nested `sub` that carries a trait a user `trait_mod:<is>` may handle.
//! The nested-BEGIN lift runs that copy in the prologue, where its
//! registration runs the traits and records what they left. The registrations at block entry
//! replay that record instead of running the traits again
//! (`Interpreter::replay_nested_sub_traits`). A `BEGIN` the lift leaves in
//! place still runs ahead of the declaration, which then replays its record.
//!
//! The body of a `BEGIN` runs at BEGIN time already, so a `sub` in one needs
//! no `BEGIN` of its own: it would run the traits a second time (#23108).
//!
//! Package and role bodies are not searched: a role-body sub has its own
//! once-only record (#18097), and a class body runs at its declaration.

use crate::ast::{Expr, PhaserKind, Stmt};
use crate::ast_visit::{
    Visit, VisitMut, walk_expr, walk_expr_mut, walk_stmt_mut, walk_stmts_mut,
};

struct TraitBegins;

/// Whether a routine trait may be a user `trait_mod:<is>`'s (the built-in
/// ones are applied by the registration itself).
// Cost: O(1).
fn user_trait(name: &str) -> bool {
    !name.starts_with("__")
        && !crate::ast::will_complain::is_entry(name)
        && !name.starts_with("DEPRECATED")
        && !matches!(
            name,
            "default"
                | "hidden-from-USAGE"
                | "cached"
                | "implementation-detail"
                | "test-assertion"
                | "export"
                | "rw"
                | "raw"
                | "pure"
                | "nodal"
                | "assoc"
                | "equiv"
                | "tighter"
                | "looser"
        )
}

/// The routine a `BEGIN` body declares last to run its user traits, as
/// [`add_trait_begins`] writes one. The traits run on the routine object:
/// nothing calls its body there.
// Cost: O(t), t = traits on the declaration.
pub(super) fn traited_sub(body: &[Stmt]) -> Option<&Stmt> {
    body.last().filter(|stmt| {
        matches!(stmt, Stmt::SubDecl { name_expr: None, custom_traits, .. }
            if custom_traits.iter().any(|(t, _)| user_trait(t)))
    })
}

/// The routines the trait arguments name as `&name`.
// Cost: O(n), n = size of the trait argument expressions.
fn trait_arg_code_vars(traits: &[(String, Option<Expr>)]) -> Vec<String> {
    struct Codes(Vec<String>);
    impl<'ast> Visit<'ast> for Codes {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if let Expr::CodeVar(name) = expr {
                if !self.0.contains(name) {
                    self.0.push(name.clone());
                }
                return;
            }
            walk_expr(self, expr);
        }
    }
    let mut codes = Codes(Vec::new());
    for arg in traits.iter().filter_map(|(_, arg)| arg.as_ref()) {
        codes.visit_expr(arg);
    }
    codes.0
}

/// A read of each variable the trait arguments name, as statements.
// Cost: O(n), n = size of the trait argument expressions.
fn trait_arg_reads(traits: &[(String, Option<Expr>)]) -> Vec<Stmt> {
    struct Vars(Vec<Expr>, Vec<(char, String)>);
    impl<'ast> Visit<'ast> for Vars {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            let key = match expr {
                Expr::Var(name) => ('$', name),
                Expr::ArrayVar(name) => ('@', name),
                Expr::HashVar(name) => ('%', name),
                _ => return walk_expr(self, expr),
            };
            if !self.1.iter().any(|(s, n)| *s == key.0 && n == key.1) {
                self.1.push((key.0, key.1.clone()));
                self.0.push(expr.clone());
            }
        }
    }
    let mut vars = Vars(Vec::new(), Vec::new());
    for arg in traits.iter().filter_map(|(_, arg)| arg.as_ref()) {
        vars.visit_expr(arg);
    }
    vars.0.into_iter().map(Stmt::Expr).collect()
}

impl VisitMut for TraitBegins {
    // Cost: O(n), n = statements of the list and their subtrees.
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        walk_stmts_mut(self, body);
        let mut i = 0;
        while i < body.len() {
            if let Stmt::SubDecl {
                name_expr: None,
                custom_traits,
                ..
            } = &body[i]
                && custom_traits.iter().any(|(t, _)| user_trait(t))
            {
                // A copy of the declaration: naming `&name` instead would
                // make the routine a lexical the enclosing frame captures,
                // whose slot a later trait mixin never reaches. The trait
                // arguments' variables are read ahead of it, so the lift sees
                // them (a scan of the declaration does not reach its traits).
                // A `&name` argument naming a routine declared beside this one
                // (`sub lib() {...}; sub f() is native(&lib) {*}` in a sub
                // body) gets a copy of that declaration too: the routine only
                // exists once its block is entered, and rakudo hands the
                // trait the compile-time code object (SSH::LibSSH, #22453).
                let siblings: Vec<Stmt> = trait_arg_code_vars(custom_traits)
                    .iter()
                    .filter_map(|code| {
                        body.iter().find(|stmt| {
                            // One with user traits of its own is not copied:
                            // its traits run once, in its own BEGIN.
                            matches!(stmt, Stmt::SubDecl { name, name_expr: None, custom_traits, .. }
                                if name.as_str() == code.as_str()
                                    && !custom_traits.iter().any(|(t, _)| user_trait(t)))
                        })
                    })
                    .cloned()
                    .collect();
                let mut begin_body = siblings;
                begin_body.extend(trait_arg_reads(custom_traits));
                begin_body.push(body[i].clone());
                let begin = Stmt::Phaser {
                    kind: PhaserKind::Begin,
                    body: begin_body,
                    condition: None,
                    end_index: None,
                    spans: None,
                    bare: false,
                    scope: 0,
                };
                body.insert(i, begin);
                i += 1;
            }
            i += 1;
        }
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        match stmt {
            Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } | Stmt::Package { .. } => {}
            Stmt::Phaser {
                kind: PhaserKind::Begin,
                ..
            } => {}
            _ => walk_stmt_mut(self, stmt),
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if !matches!(
            expr,
            Expr::PhaserExpr {
                kind: PhaserKind::Begin,
                ..
            }
        ) {
            walk_expr_mut(self, expr);
        }
    }
}

/// Add the BEGIN-time trait runs for the nested routines of a unit's
/// top-level statements (not for the top-level routines themselves, which
/// the prologue declares already).
// Cost: O(n), n = size of the unit's AST outside package bodies.
pub(super) fn add_trait_begins(stmts: &mut [Stmt]) {
    let mut pass = TraitBegins;
    for stmt in stmts.iter_mut() {
        pass.visit_stmt_mut(stmt);
    }
}
