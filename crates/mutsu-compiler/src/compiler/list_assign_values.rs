//! List assignment whose targets take single values, `($a, $b) = ($b, $a)`,
//! `(@a[0], %h<k>) = f()`: no target keeps the rest of the list, so its first
//! values are all that is read (#25478).
//!
//! The values are read before any target is written, straight off the stack.
//! With nothing but `$` variables on the left they stay there; otherwise they
//! wait in a slot of the frame, which the targets subscript.

use super::Compiler;
use super::list_assign_slices::{SizedTargets, Takes};
use crate::ast::Expr;
use crate::opcode::{ListAssignStep, OpCode};
use crate::token_kind::TokenKind;

impl SizedTargets {
    /// Whether the source sizes every target and none takes the rest.
    // Cost: O(n), n = targets.
    pub(super) fn takes_values_only(&self) -> bool {
        !self.has_run_time_width() && self.takes.iter().all(|takes| *takes == Takes::Values)
    }
}

impl Compiler {
    /// `($a, $b) = RHS` in sink context, `names` the targets. The values of
    /// the right-hand side go from the stack into the variables.
    // Cost: O(n), n = nodes of the right-hand side plus the targets.
    pub(super) fn assign_list_to_scalars(&mut self, names: &[&str], rhs: &Expr) {
        let count = names.len() as u32;
        let step = if let Some(items) = self.value_items(rhs, names.len()) {
            for item in items {
                self.compile_expr(item);
            }
            ListAssignStep::Settle(count)
        } else {
            self.compile_list_assign_source(rhs);
            ListAssignStep::Spread(count)
        };
        self.code.emit(OpCode::ListAssignStep(step));
        for name in names {
            self.emit_assign_local_or_name(name);
            self.code.emit(OpCode::Pop);
        }
    }

    /// Read the first `count` values of the right-hand side `rhs` into a slot
    /// of the frame. Answers the name of the variable that has it.
    // Cost: O(n), n = nodes of the right-hand side.
    pub(super) fn store_list_assign_values(&mut self, rhs: &Expr, count: usize) -> String {
        if let Some(items) = self.value_items(rhs, count) {
            for item in items {
                self.compile_expr(item);
            }
            self.code.emit(OpCode::MakeArray(count as u32));
        } else {
            self.compile_list_assign_source(rhs);
        }
        self.code
            .emit(OpCode::ListAssignStep(ListAssignStep::Values(count as u32)));
        self.tmp_counter += 1;
        let name = format!("__mutsu_list_values_{}", self.tmp_counter);
        let slot = self.alloc_local(&name);
        self.code.emit(OpCode::SetLocal(slot));
        name
    }

    /// Compile the right-hand side of a list assignment to the list the
    /// targets take their values from.
    // Cost: O(n), n = nodes of the right-hand side.
    pub(super) fn compile_list_assign_source(&mut self, rhs: &Expr) {
        self.compile_expr(rhs);
        // The assignment iterates a Seq, which consumes it; a comma list or
        // a literal is never one.
        if !matches!(rhs, Expr::ArrayLiteral(_) | Expr::Literal(_)) {
            self.code.emit(OpCode::ConsumeReifiedSeq);
        }
        // `($a, $b) = 5`: a value that does not iterate is a one-element
        // list, a hash the list of its pairs.
        if !matches!(rhs, Expr::ArrayLiteral(_)) {
            self.code.emit(OpCode::ListAssignRhs);
        }
    }

    /// The items of `rhs` when it is a comma list of `count` items that give
    /// one value each: the list itself is then never built. `None` where a
    /// `my &infix:<,>` is visible. (A comma routine lists the targets too, so
    /// one that only reorders its operands changes nothing here.)
    // Cost: O(n), n = items.
    fn value_items<'e>(&self, rhs: &'e Expr, count: usize) -> Option<&'e [Expr]> {
        let Expr::ArrayLiteral(items) = rhs.peel_parens() else {
            return None;
        };
        (items.len() == count
            && items.iter().all(gives_one_value)
            && self.lexical_infix_named(",").is_none())
        .then_some(items)
    }
}

/// The names of `targets` when all are `$` variables.
// Cost: O(n), n = targets.
pub(super) fn plain_scalars(targets: &[Expr]) -> Option<Vec<&str>> {
    targets
        .iter()
        .map(|target| match target {
            Expr::Var(name) => Some(name.as_str()),
            _ => None,
        })
        .collect()
}

/// Whether `item` is an operand, or an infix of two. Such an item gives one
/// value; a variable that holds a `Slip` is seen to at run time.
// Cost: O(1).
fn gives_one_value(item: &Expr) -> bool {
    match item {
        Expr::Binary {
            left, op, right, ..
        } => {
            // `$u andthen $v` is an empty Slip where `$u` is undefined.
            !matches!(
                op,
                TokenKind::AndThen | TokenKind::OrElse | TokenKind::NotAndThen
            ) && is_operand(left)
                && is_operand(right)
        }
        item => is_operand(item),
    }
}

/// A literal, a `$` variable, or an element of a variable under such an index.
// Cost: O(1).
fn is_operand(item: &Expr) -> bool {
    let leaf = |e: &Expr| matches!(e, Expr::Literal(_) | Expr::Var(_));
    match item {
        Expr::Index { target, index, .. } => {
            (matches!(&**target, Expr::ArrayVar(_) | Expr::HashVar(_)) || leaf(target))
                && leaf(index)
        }
        item => leaf(item),
    }
}
