//! The order in which a class body's statements run against its declarations.
//!
//! Rakudo declares every attribute of a class while it compiles the body and
//! runs the body's statements afterwards, so `class C { my $one = C.new; has
//! $.v = 5 }` makes a complete object. Registration walks one list of ops in
//! which both kinds stand in source order; this pass moves the statements that
//! can make an object of the class behind the declarations.
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::opcode::ClassBodyOp;
use crate::symbol::Symbol;
use std::collections::HashSet;

/// Move the first statement of `ops` that can make an object of the class
/// written as `name`, and every statement after it, behind the last attribute or role
/// the body declares. Declarations keep their places: an attribute's type may
/// be a class the body declares above it.
// Cost: O(n), n = size of the class body.
pub(super) fn run_statements_after_attributes(
    ops: &mut Vec<ClassBodyOp>,
    body: &[Stmt],
    name: Symbol,
) {
    let mut makers = Makers {
        name: name.resolve(),
        short: crate::qualified::last_segment(name).resolve(),
        subs: HashSet::new(),
    };
    makers.add_subs(ops);
    // `my $.one = C.new` stores its value when the declaration is reached.
    let shared: HashSet<(Symbol, char)> = crate::ast::scope_members(body)
        .filter_map(|stmt| match stmt {
            Stmt::HasDecl {
                name,
                sigil,
                is_my,
                is_our,
                default: Some(_),
                ..
            } if (*is_my || *is_our) && makers.found_in(stmt) => Some((*name, *sigil)),
            _ => None,
        })
        .collect();
    let runs = |op: &ClassBodyOp| match op {
        ClassBodyOp::Attr { name, sigil } => shared.contains(&(*name, *sigil)),
        _ => statement_of(op).is_some(),
    };
    let Some(last_declared) = ops.iter().rposition(|op| {
        matches!(op, ClassBodyOp::Attr { .. } | ClassBodyOp::Does { .. }) && !runs(op)
    }) else {
        return;
    };
    let Some(first) = ops[..last_declared].iter().position(|op| match op {
        ClassBodyOp::Attr { .. } => runs(op),
        _ => statement_of(op).is_some_and(|stmt| makers.found_in(stmt)),
    }) else {
        return;
    };
    let tail = ops.split_off(first);
    let mut statements = Vec::new();
    let mut line = None;
    for op in tail {
        if is_line(&op) {
            // The line belongs to whichever op follows it.
            line = Some(op);
            continue;
        }
        let to = if runs(&op) {
            &mut statements
        } else {
            &mut *ops
        };
        to.extend(line.take());
        to.push(op);
    }
    ops.append(&mut statements);
    ops.extend(line);
}

// Cost: O(1).
fn is_line(op: &ClassBodyOp) -> bool {
    matches!(
        op,
        ClassBodyOp::Other {
            raw: Stmt::SetLine(..),
            ..
        }
    )
}

/// The statement of `op` when it runs with the body rather than declares
/// something: a variable with its initializer, an expression, a block.
// Cost: O(1).
fn statement_of(op: &ClassBodyOp) -> Option<&Stmt> {
    let ClassBodyOp::Other {
        raw,
        may_change_class: false,
        is_compile_time_phaser: false,
        ..
    } = op
    else {
        return None;
    };
    matches!(
        raw,
        Stmt::VarDecl { constant: None, .. }
            | Stmt::DestructureGroup { .. }
            | Stmt::BindGroup(_)
            | Stmt::Assign { .. }
            | Stmt::Expr(_)
            | Stmt::Call { .. }
            | Stmt::Say(_)
            | Stmt::Put(_)
            | Stmt::Print(_)
            | Stmt::Note(_)
            | Stmt::Block(_)
            | Stmt::If { .. }
            | Stmt::For { .. }
            | Stmt::While { .. }
            | Stmt::Loop { .. }
            | Stmt::Given { .. }
    )
    .then_some(raw)
}

/// What makes an object of the class being declared: its name, `::?CLASS` /
/// `$?CLASS`, and a `sub` of the body that uses one of them.
struct Makers {
    name: String,
    short: String,
    subs: HashSet<Symbol>,
}

impl Makers {
    /// Collect the subs of the body that name the class, in source order: a
    /// sub that calls a later one of them is not followed.
    // Cost: O(n), n = size of the body's subs.
    fn add_subs(&mut self, ops: &[ClassBodyOp]) {
        for op in ops {
            if let ClassBodyOp::ClassSub { name, raw, .. } = op
                && self.found_in(raw)
            {
                self.subs.insert(*name);
            }
        }
    }

    /// Whether `stmt` names the class or calls one of the subs.
    // Cost: O(n), n = size of `stmt`.
    fn found_in(&self, stmt: &Stmt) -> bool {
        let mut find = FindMaker {
            makers: self,
            found: false,
        };
        walk_stmt(&mut find, stmt);
        find.found
    }
}

/// The walk of [`Makers::found_in`].
struct FindMaker<'a> {
    makers: &'a Makers,
    found: bool,
}

impl<'ast> Visit<'ast> for FindMaker<'_> {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.found |= match expr {
            Expr::BareWord(name) => {
                *name == self.makers.short
                    || *name == self.makers.name
                    || self.makers.subs.contains(&Symbol::intern(name))
            }
            Expr::Var(name) => name == "?CLASS",
            Expr::Call { name, .. } => self.makers.subs.contains(name),
            _ => false,
        };
        if !self.found {
            walk_expr(self, expr);
        }
    }
}
