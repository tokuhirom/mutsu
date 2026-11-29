//! Whether a topic `for` loop may read `$_` through a slot of its own while
//! still binding the env's `_` per item (#19293).
//!
//! A topic loop whose body might observe its topic's container keeps `$_` in
//! the env (`for_topic_alias` decides the slot-only case), so every `$_` in
//! the body was a by-name lookup: `for ^N { Point.new(x => $_) }` paid an env
//! walk per read, plus a by-name `WrapVarRef` for the named argument. When the
//! loop iterates a range literal, each item is a fresh immutable value, not a
//! container of a source: there is nothing an alias could reveal. The loop can
//! then mirror each item into a fresh slot the body reads (`ForLoopSpec::
//! topic_local`, the mechanism a frame's own `$_` slot already uses), and keep
//! binding the env's `_` for anything that reads the topic by name (a callee's
//! `CALLER::<$_>`).
//!
//! The mirror is only coherent while nothing writes the topic behind the
//! slot's back, so the body must not assign, bind or `my`-declare `$_`, and
//! must not create a closure (a code object made in one iteration and run in
//! another would read the slot, not that iteration's binding) nor rebind the
//! topic itself (`given`, `with`, a nested `for`, `~~`, `andthen`, `s///`),
//! which binds the env's `_` without the slot. The body is checked against an
//! allow-list of statement forms for that reason.

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::token_kind::TokenKind;

/// Whether `iterable` is a range literal (`^N`, `a..b`, `a..^b`, `a^..b`,
/// `a^..^b`), whose items are values rather than containers.
// Cost: O(1).
pub(crate) fn iterable_is_range_literal(iterable: &Expr) -> bool {
    let mut expr = iterable;
    while let Expr::Grouped(inner) = expr {
        expr = inner;
    }
    matches!(
        expr,
        Expr::Binary {
            op: TokenKind::DotDot
                | TokenKind::DotDotCaret
                | TokenKind::CaretDotDot
                | TokenKind::CaretDotDotCaret,
            ..
        }
    )
}

/// Whether `body`, the statements of a topic `for` block, leaves its topic
/// alone: no write, bind or declaration of `$_` and no closure anywhere in it.
// Cost: O(n), n = AST nodes of the body.
pub(crate) fn topic_mirror_coherent(body: &[Stmt]) -> bool {
    if super::for_topic_alias::param_rebound(body, "_") {
        return false;
    }
    let mut scan = MirrorScan { ok: true };
    for stmt in body {
        scan.visit_stmt(stmt);
        if !scan.ok {
            return false;
        }
    }
    true
}

struct MirrorScan {
    ok: bool,
}

fn is_topic(expr: &Expr) -> bool {
    matches!(expr, Expr::Var(name) if name == "_")
}

impl<'ast> Visit<'ast> for MirrorScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.ok {
            return;
        }
        // An allow-list: a statement that rebinds the topic itself (`given`,
        // `with`, a nested or modifier `for`, `when`) would bind the env's
        // `_` without the mirror slot, and declarations make code objects.
        let allowed = match stmt {
            Stmt::SetLine(..)
            | Stmt::Expr(_)
            | Stmt::Say(_)
            | Stmt::Put(_)
            | Stmt::Print(_)
            | Stmt::Note(_)
            | Stmt::Next(_)
            | Stmt::Last(_)
            | Stmt::Block(_)
            | Stmt::SyntheticBlock(_) => true,
            Stmt::If {
                binding_var: None, ..
            } => true,
            Stmt::Assign { name, .. } | Stmt::VarDecl { name, .. } => name != "_",
            _ => false,
        };
        if allowed {
            walk_stmt(self, stmt);
        } else {
            self.ok = false;
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.ok {
            return;
        }
        match expr {
            Expr::AssignExpr { name, .. } if name == "_" => self.ok = false,
            Expr::CompoundAssign { target, .. } if is_topic(target) => self.ok = false,
            Expr::Unary { op, expr: e, .. } | Expr::PostfixOp { op, expr: e }
                if matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus) && is_topic(e) =>
            {
                self.ok = false
            }
            Expr::Block(_)
            | Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. } => self.ok = false,
            // Forms that topicalize their right side or rewrite `$_`.
            Expr::Binary { op, .. }
                if matches!(
                    op,
                    TokenKind::SmartMatch
                        | TokenKind::AndThen
                        | TokenKind::OrElse
                        | TokenKind::NotAndThen
                ) =>
            {
                self.ok = false
            }
            Expr::Subst { .. } | Expr::Transliterate { .. } => self.ok = false,
            _ => walk_expr(self, expr),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn for_parts(src: &str) -> (Expr, Vec<Stmt>) {
        let stmts = crate::parser::parse_program(src).expect("parse").0;
        for stmt in stmts {
            if let Stmt::For { iterable, body, .. } = stmt {
                return (iterable, body);
            }
        }
        panic!("no for loop in {src}");
    }

    fn mirrors(src: &str) -> bool {
        let (iterable, body) = for_parts(src);
        iterable_is_range_literal(&iterable) && topic_mirror_coherent(&body)
    }

    #[test]
    fn range_loops_reading_the_topic_mirror() {
        assert!(mirrors("for ^10 { f($_) }"));
        assert!(mirrors("for 1..3 { $o.m(x => $_, y => $_ * 2) }"));
        assert!(mirrors("for 'a'..'c' { say $_.uc }"));
    }

    #[test]
    fn writes_closures_and_other_sources_do_not() {
        assert!(!mirrors("for ^3 { $_ = 1 }"));
        assert!(!mirrors("for ^3 { $_++ }"));
        assert!(!mirrors("for ^3 { my $_ = 2 }"));
        assert!(!mirrors("for ^3 { push @c, { $_ } }"));
        assert!(!mirrors("for ^3 { push @c, -> { 1 } }"));
        assert!(!mirrors("for @a { f($_) }"));
        assert!(!mirrors("for (1, 2) { f($_) }"));
        assert!(!mirrors("for ^2 { with 5 { f($_) } }"));
        assert!(!mirrors("for ^2 { given 5 { f($_) } }"));
        assert!(!mirrors("for ^2 { f($_) for 1, 2 }"));
        assert!(!mirrors("for ^2 { if $x ~~ 3 { f($_) } }"));
        assert!(!mirrors("for ^2 { s/a/b/ }"));
    }
}
