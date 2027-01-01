//! Which `*@x` and `*%x` parameters have a body that may observe whether the
//! elements are containers (#23118, #23158).
//!
//! Rakudo's `*@x` holds the bare values when a call passes only values without
//! a container (`f(1)`), so the body cannot assign an element. mutsu puts a
//! read-only cell in each element of such a slurpy, which costs an allocation
//! per element, so the binder does it only for a parameter marked here. The
//! scan answers "exposed" for every use it does not know to be a plain read.

use super::{Expr, ParamDef, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::token_kind::TokenKind;

/// Methods of a slurpy that only read its elements and answer a new value.
const READING_METHODS: [&str; 13] = [
    "elems", "end", "join", "sum", "gist", "Str", "raku", "Bool", "Int", "Numeric", "min", "max",
    "keys",
];

/// Collects the names, with their sigil, of the `@` and `%` variables with a
/// use that is not a plain read.
#[derive(Default)]
struct Exposed {
    names: Vec<String>,
    /// The `%` variables slipped into a call or list (`|%h`).
    slipped: Vec<String>,
}

/// The `@` or `%` variable `expr` reads, itself or one of its elements, with the
/// subscript of the latter.
// Cost: O(1).
fn slurpy_read(expr: &Expr) -> Option<Option<&Expr>> {
    match expr {
        Expr::ArrayVar(_) | Expr::HashVar(_) => Some(None),
        Expr::Index { target, index, .. }
            if matches!(target.as_ref(), Expr::ArrayVar(_) | Expr::HashVar(_)) =>
        {
            Some(Some(index))
        }
        _ => None,
    }
}

/// Whether the operator reads its operands' values and keeps no operand.
// Cost: O(1).
fn reads_operands(op: &TokenKind) -> bool {
    matches!(
        op,
        TokenKind::Plus
            | TokenKind::Minus
            | TokenKind::Star
            | TokenKind::StarStar
            | TokenKind::Slash
            | TokenKind::Percent
            | TokenKind::Tilde
            | TokenKind::Question
            | TokenKind::Bang
            | TokenKind::EqEq
            | TokenKind::BangEq
            | TokenKind::Lt
            | TokenKind::Lte
            | TokenKind::Gt
            | TokenKind::Gte
    )
}

impl Exposed {
    /// Visit an operand whose container the parent never hands on: a slurpy
    /// read there exposes nothing, but its subscript is an ordinary
    /// expression.
    fn visit_read_operand(&mut self, expr: &Expr) {
        match slurpy_read(expr) {
            Some(Some(index)) => self.visit_expr(index),
            Some(None) => {}
            None => self.visit_expr(expr),
        }
    }
}

impl<'ast> Visit<'ast> for Exposed {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::ArrayVar(name) => self.names.push(format!("@{name}")),
            Expr::HashVar(name) => self.names.push(format!("%{name}")),
            // `|%h` hands the entries to another call, which binds them.
            Expr::Unary {
                op: TokenKind::Pipe,
                expr,
                ..
            } if let Expr::HashVar(name) = expr.as_ref() => {
                self.slipped.push(format!("%{name}"));
            }
            Expr::Binary {
                left, op, right, ..
            } if reads_operands(op) => {
                self.visit_read_operand(left);
                self.visit_read_operand(right);
            }
            Expr::Unary { op, expr, .. } if reads_operands(op) => self.visit_read_operand(expr),
            Expr::StringInterpolation(parts) => {
                for part in parts {
                    self.visit_read_operand(part);
                }
            }
            Expr::MethodCall {
                target, name, args, ..
            } if args.is_empty() && name.with_str(|n| READING_METHODS.contains(&n)) => {
                self.visit_read_operand(target);
            }
            _ => walk_expr(self, expr),
        }
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::Say(args) | Stmt::Print(args) | Stmt::Put(args) | Stmt::Note(args) = stmt {
            for arg in args {
                self.visit_read_operand(arg);
            }
            return;
        }
        // `temp %h<k> = 9` spells its variable by name.
        if let Stmt::Let { name, .. } = stmt
            && name.starts_with(['@', '%'])
        {
            self.names.push(name.clone());
        }
        walk_stmt(self, stmt);
    }
}

/// Whether `pd` is a `*@x` or `*%x` that rakudo may fill with bare values: `+@x` and
/// `**@x` always make containers, and `is copy` / `is rw` bind something else.
/// A `*%x is raw` is filled like a plain one.
// Cost: O(1).
fn fills_with_bare_values(pd: &ParamDef) -> bool {
    pd.slurpy
        && !pd.double_slurpy
        && !pd.onearg
        && !pd.sigilless
        && (pd.traits.is_empty()
            || pd.name.starts_with('%') && pd.traits.iter().all(|name| name == "raw"))
        && pd.name.starts_with(['@', '%'])
}

/// Set [`ParamDef::elems_exposed`] and [`ParamDef::elems_slipped`] on each `*@x` and `*%x` of `params` whose elements
/// `body` may write or hand out, and the former on each plain positional
/// parameter whose elements it writes.
// Cost: O(b + p), b = size of the body, p = parameter count; O(p) without
// such a parameter.
pub fn mark_exposed_slurpies(params: &mut [ParamDef], body: &[Stmt]) {
    super::element_writes::mark_written_elements(params, body);
    if !params.iter().any(holds_bare_slurpy) {
        return;
    }
    let mut exposed = Exposed::default();
    for stmt in body {
        exposed.visit_stmt(stmt);
    }
    let mut pending: Vec<&mut ParamDef> = params.iter_mut().collect();
    while let Some(pd) = pending.pop() {
        if fills_with_bare_values(pd) {
            // A name in another position (an assignment target, a
            // `for` source name) is a `String` field the expression walk does not
            // reach, but such a write replaces the whole array.
            pd.elems_exposed = exposed.names.contains(&pd.name);
            pd.elems_slipped = exposed.slipped.contains(&pd.name);
        }
        pending.extend(pd.sub_signature.iter_mut().flatten());
    }
}

/// [`fills_with_bare_values`] for `pd` or a parameter of its sub-signature.
// Cost: O(p), p = the parameters of nested sub-signatures.
fn holds_bare_slurpy(pd: &ParamDef) -> bool {
    fills_with_bare_values(pd) || pd.sub_signature.iter().flatten().any(holds_bare_slurpy)
}

/// Whether `body`, a method's, may write or hand out an element of `%_`.
// Cost: O(b), b = size of the body.
pub fn exposes_implicit_named(body: &[Stmt]) -> bool {
    let mut exposed = Exposed::default();
    for stmt in body {
        exposed.visit_stmt(stmt);
    }
    exposed.names.iter().any(|name| name == "%_")
}

/// Set the marks of [`mark_exposed_slurpies`] on the implicit `*%_` among
/// `params`, a method's, whose parser never sees the parameter. `observed` is
/// false when the compiled body is known not to name `%_`.
// Cost: O(p), p = parameters; O(b) more for an observed `%_`, b = size of the
// body.
pub fn mark_implicit_named(params: &mut [ParamDef], body: &[Stmt], observed: bool) {
    if !observed {
        return;
    }
    let Some(pd) = params
        .iter_mut()
        .find(|pd| pd.name == "%_" && fills_with_bare_values(pd))
    else {
        return;
    };
    let mut exposed = Exposed::default();
    for stmt in body {
        exposed.visit_stmt(stmt);
    }
    pd.elems_exposed = exposed.names.iter().any(|name| name == "%_");
    pd.elems_slipped = exposed.slipped.iter().any(|name| name == "%_");
}
