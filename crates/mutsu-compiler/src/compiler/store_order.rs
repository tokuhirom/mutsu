//! The order in which a store below more than one subscript evaluates its
//! operands (#24340).
//!
//! `%h{f}{g} = v` evaluates `f`, `g` and `v` in that order, so that `v` may
//! change what `f` read. The store opcodes take the value from below the
//! subscripts. Where the order can be seen, the operands are evaluated in
//! source order and then turned around on the stack ([`OpCode::ReverseTop`]).

use crate::ast::Expr;
use crate::opcode::OpCode;

use super::Compiler;

impl Compiler {
    /// Leave `[value, outermost subscript, ..., innermost]` on the stack for
    /// `ROOT{inner[0]}{inner[1]}...{outer} = value`; `emit_value` compiles
    /// `value`.
    // Cost: O(n), n = size of the operands, plus compiling them.
    pub(super) fn compile_chained_store_operands(
        &mut self,
        inner: &[&Expr],
        outer: &Expr,
        value: &Expr,
        emit_value: impl FnOnce(&mut Self),
    ) {
        let late_outer = self.is_late_subscript(outer, value);
        let order_shows = !inner.iter().all(|index| self.subscript_keeps(index, value))
            || !(late_outer || self.subscript_keeps(outer, value));
        if !order_shows {
            emit_value(self);
            self.compile_expr(outer);
            for index in inner.iter().rev() {
                self.compile_expr(index);
            }
            return;
        }
        for index in inner {
            self.compile_expr(index);
        }
        if late_outer {
            emit_value(self);
            self.compile_expr(outer);
            self.code.emit(OpCode::ReverseTop(2));
        } else {
            self.compile_expr(outer);
            emit_value(self);
        }
        self.code.emit(OpCode::ReverseTop(inner.len() as u32 + 2));
    }

    /// Leave `[index, value]` on the stack for `ROOT{index} = value`.
    // Cost: O(n), n = size of the operands, plus compiling them.
    pub(super) fn compile_element_store_operands(
        &mut self,
        index: &Expr,
        value: &Expr,
        emit_value: impl FnOnce(&mut Self),
    ) {
        if self.is_late_subscript(index, value) && !self.subscript_keeps(index, value) {
            emit_value(self);
            self.compile_expr(index);
            self.code.emit(OpCode::ReverseTop(2));
        } else {
            self.compile_expr(index);
            emit_value(self);
        }
    }

    /// Whether a store of `value` at `index` reads the subscript once `value`
    /// ran: rakudo passes a variable as its container, and `=` reads it when it
    /// stores, so `%h{$i} = $i++` stores at the new `$i`. `OP=` has read the
    /// element by then.
    // Cost: O(d), d = depth of `value`'s left operands.
    fn is_late_subscript(&self, index: &Expr, value: &Expr) -> bool {
        matches!(index.peel_parens(), Expr::Var(name) if !name.starts_with("__mutsu_"))
            && !reads_element_at(value, index)
    }

    /// Leave `[value, prefix[0], ..., dimensions[0], ...]` on the stack, the
    /// order a store through `;` dimensions takes.
    // Cost: O(n), n = size of the operands, plus compiling them.
    pub(super) fn compile_dimension_store_operands(
        &mut self,
        prefix: &[&Expr],
        dimensions: &[Expr],
        value: &Expr,
        emit_value: impl FnOnce(&mut Self),
    ) {
        let indices = || prefix.iter().copied().chain(dimensions);
        let order_shows = !prefix
            .iter()
            .all(|index| self.subscript_keeps(index, value))
            || !dimensions.iter().all(|index| {
                self.is_late_subscript(index, value) || self.subscript_keeps(index, value)
            });
        if !order_shows {
            emit_value(self);
            for index in indices() {
                self.compile_expr(index);
            }
            return;
        }
        for index in indices() {
            self.compile_expr(index);
        }
        emit_value(self);
        let count = (prefix.len() + dimensions.len()) as u32;
        self.code.emit(OpCode::ReverseTop(count + 1));
        self.code.emit(OpCode::ReverseTop(count));
    }
}

/// Whether `value` is what `ROOT{index} OP= rhs` stores: an operator over the
/// element at `index` itself.
// Cost: O(d), d = depth of the left operands.
fn reads_element_at(value: &Expr, index: &Expr) -> bool {
    let Expr::Var(name) = index.peel_parens() else {
        return false;
    };
    let mut left = value;
    loop {
        left = match left {
            Expr::Binary { left, .. } | Expr::InfixFunc { left, .. } => left,
            Expr::Unary { expr, .. } | Expr::Grouped(expr) => expr,
            Expr::Index { index, .. } => {
                return matches!(index.as_ref(), Expr::Var(read) if read == name);
            }
            _ => return false,
        };
    }
}
