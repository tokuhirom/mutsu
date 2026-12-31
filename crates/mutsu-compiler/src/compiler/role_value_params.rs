//! The value parameters of a role in its methods.
//!
//! `role R[$k] { method m { $k = 3 } }`: the composition hands each method the
//! value of `$k` by name, and a parameter without `is copy` is read-only there.
//! A method that stores to such a name starts with the mark a routine's own
//! read-only parameter gets; the other methods pay nothing.

use crate::ast::{Expr, ParamDef, ReadonlyKind, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmts};
use crate::token_kind::TokenKind;

/// The role declaration `stmt` with the read-only marks at the front of the
/// methods that need them; `None` when none does.
// Cost: O(p * n), p = read-only `$` parameters of the role, n = size of the body;
// O(p) for a role without one.
pub(super) fn with_readonly_marks(stmt: &Stmt) -> Option<Stmt> {
    let Stmt::RoleDecl {
        type_param_defs,
        body,
        ..
    } = stmt
    else {
        return None;
    };
    let names: Vec<&str> = type_param_defs
        .iter()
        .filter(|param| is_readonly_scalar(param))
        .map(|param| param.name.as_str())
        .collect();
    if names.is_empty() {
        return None;
    }
    let marks: Vec<(usize, Vec<Stmt>)> = body
        .iter()
        .enumerate()
        .filter_map(|(at, stmt)| {
            let marks = marks_of(stmt, &names);
            (!marks.is_empty()).then_some((at, marks))
        })
        .collect();
    if marks.is_empty() {
        return None;
    }
    let mut marked = stmt.clone();
    if let Stmt::RoleDecl { body, .. } = &mut marked {
        for (at, marks) in marks {
            if let Some(Stmt::MethodDecl { body, .. }) = body.get_mut(at) {
                body.splice(0..0, marks);
            }
        }
    }
    Some(marked)
}

/// The marks of the role parameters `names` that the method `stmt` stores to.
// Cost: O(p * n), p = names, n = size of the method.
fn marks_of(stmt: &Stmt, names: &[&str]) -> Vec<Stmt> {
    let Stmt::MethodDecl {
        param_defs, body, ..
    } = stmt
    else {
        return Vec::new();
    };
    names
        .iter()
        // The method's own parameter hides the role's.
        .filter(|name| !param_defs.iter().any(|param| param.name == **name))
        .filter(|name| stores_to(name, body))
        .map(|name| Stmt::MarkReadonly((*name).to_string(), ReadonlyKind::Alias))
        .collect()
}

/// Whether `param` is a `$` parameter a store is refused on.
// Cost: O(t), t = traits of the parameter.
fn is_readonly_scalar(param: &ParamDef) -> bool {
    !param.sigilless
        && param
            .name
            .starts_with(|first: char| first.is_alphabetic() || first == '_')
        && !param
            .traits
            .iter()
            .any(|name| matches!(name.as_str(), "copy" | "rw" | "raw"))
}

/// Whether a statement of `body` stores to the variable `$name`. A block in it
/// with a parameter of that name (`-> $k is copy { $k = 5 }`) may be what the
/// store means, so then the answer is no.
// Cost: O(n), n = size of the body.
fn stores_to(name: &str, body: &[Stmt]) -> bool {
    let mut finder = Stores {
        name,
        found: false,
        hidden: false,
    };
    walk_stmts(&mut finder, body);
    finder.found && !finder.hidden
}

struct Stores<'n> {
    name: &'n str,
    found: bool,
    hidden: bool,
}

impl<'ast> Visit<'ast> for Stores<'_> {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::PostfixOp {
            op: TokenKind::PlusPlus | TokenKind::MinusMinus,
            expr: target,
        }
        | Expr::Unary {
            op: TokenKind::PlusPlus | TokenKind::MinusMinus,
            expr: target,
            ..
        } = expr
            && matches!(target.peel_parens(), Expr::Var(name) if name == self.name)
        {
            self.found = true;
        }
        walk_expr(self, expr);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if name != self.name {
            return;
        }
        match kind {
            NameKind::AssignTarget | NameKind::TempTarget => self.found = true,
            NameKind::Param | NameKind::BlockParam => self.hidden = true,
            _ => {}
        }
    }
}
