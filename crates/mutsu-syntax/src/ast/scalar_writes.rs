//! Whether a block may write a scalar by name.
//!
//! A pointy parameter without `is rw`, `is copy` or `is raw` is read-only. The
//! statements that bind one as an ordinary scalar of the surrounding frame
//! (`if COND -> $x`, `while COND -> $x`) ask this, and bind it in the form
//! that refuses a write only for a block that may contain one.

use super::var_marks::Redeclares;
use super::{Expr, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt};
use crate::token_kind::TokenKind;

struct ScalarWrites<'a> {
    name: &'a str,
    found: bool,
}

impl ScalarWrites<'_> {
    /// Whether `expr` is the scalar, a list that holds it as an item, or a
    /// conditional that may answer it.
    // Cost: O(i), i = items of the list, nested lists included.
    fn hands_out(&self, expr: &Expr) -> bool {
        let mut pending = vec![expr];
        while let Some(expr) = pending.pop() {
            match expr.peel_parens() {
                Expr::Var(name) | Expr::BareWord(name) if name == self.name => return true,
                Expr::ArrayLiteral(items) => pending.extend(items),
                Expr::Ternary {
                    then_expr,
                    else_expr,
                    ..
                } => pending.extend([&**then_expr, &**else_expr]),
                _ => {}
            }
        }
        false
    }

    /// Whether `expr`, the target of an assignment through an expression
    /// (`($x, $y) = ...`, `($x // $y) = ...`), reads the scalar anywhere.
    // Cost: O(n), n = AST nodes of `expr`.
    fn mentions(&self, expr: &Expr) -> bool {
        struct Mentions<'a>(&'a str, bool);
        impl<'ast> Visit<'ast> for Mentions<'_> {
            fn visit_name(&mut self, name: &str, kind: NameKind) {
                self.1 |= matches!(kind, NameKind::Var) && name == self.0;
            }
        }
        let mut mentions = Mentions(self.name, false);
        mentions.visit_expr(expr);
        mentions.1
    }
}

impl<'ast> Visit<'ast> for ScalarWrites<'_> {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.found |= match expr {
            Expr::CompoundAssign { target, .. }
            | Expr::PostfixOp {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr: target,
            }
            | Expr::Unary {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr: target,
                ..
            } => self.hands_out(target),
            Expr::LvalueCall { args, .. } => args.first().is_some_and(|arg| self.mentions(arg)),
            // `$x ~~ s/a/b/` and `$x ~~ tr/a/b/`.
            Expr::Binary {
                left,
                op: TokenKind::SmartMatch,
                right,
                ..
            } => {
                matches!(
                    right.peel_parens(),
                    Expr::Subst { .. } | Expr::Transliterate { .. }
                ) && self.hands_out(left)
            }
            // `@a[0] := $x`: the element is another name for the scalar.
            Expr::IndexBindValue(source) => self.hands_out(source),
            Expr::HyperOp { op, left, .. } => op.ends_with('=') && self.hands_out(left),
            _ => false,
        };
        if !self.found {
            walk_expr(self, expr);
        }
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.found |= match stmt {
            // Another name for the scalar, or a topic that is it.
            Stmt::VarDecl { expr, bind, .. } if bind.is_some() => self.hands_out(expr),
            // `my $x = 5` where `$x` is a parameter of the block assigns to it.
            Stmt::VarDecl {
                name,
                marks,
                has_initializer: true,
                ..
            } => marks.redeclares != Redeclares::No && name == self.name,
            Stmt::Assign {
                expr,
                op: super::AssignOp::Bind,
                ..
            } => self.hands_out(expr),
            Stmt::For { iterable, .. } => self.hands_out(iterable),
            Stmt::Given { topic, .. } => self.hands_out(topic),
            _ => false,
        };
        if !self.found {
            walk_stmt(self, stmt);
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.found |=
            matches!(kind, NameKind::AssignTarget | NameKind::TempTarget) && name == self.name;
    }
}

/// Whether `body` may write the scalar `name`, given with or without its `$`:
/// by assigning, binding or stepping it, by editing it in place (`s///`), or
/// through another name it gives it (`my $y := $x`, `for $x { }`). Nested
/// blocks are included. An `@`, `%` or `&` name is no scalar.
// Cost: O(n), n = AST nodes of the body (an assignment target is read twice).
pub fn writes_scalar(body: &[Stmt], name: &str) -> bool {
    if name.starts_with(['@', '%', '&']) {
        return false;
    }
    let mut writes = ScalarWrites {
        name: name.trim_start_matches('$'),
        found: false,
    };
    for stmt in body {
        writes.visit_stmt(stmt);
    }
    writes.found
}
