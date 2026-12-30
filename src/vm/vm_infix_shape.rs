//! The structural half of a runtime infix operator: the meta-operator layers
//! wrapped around its leaf.
//!
//! [`Interpreter::eval_reduction_operator_values`] used to re-derive that
//! structure from the operator's spelling on every call — and the call is *per
//! element*: once per pair of a `Z`/`X`/hyper, once per fold step of a
//! reduction. [`crate::compiled_operator::InfixShape::lower`] now decodes it
//! once and [`Interpreter::eval_infix_shape`] walks the decoded layers, so
//! descending into a `Z+`'s inner `+` for the next element is a slice bump
//! rather than another parse.
//!
//! The leaf itself (the operator tables, the coercion bridges, the user-infix
//! fallback) stays in `vm_dispatch_helpers.rs`.

use super::*;
use crate::compiled_operator::{InfixRef, InfixShape, MetaLayer};

/// Whether the infix `op` answers an operand, or one built of its operands,
/// without looking at the elements of either.
// Cost: O(1).
fn hands_on_operands(op: &str) -> bool {
    matches!(
        op,
        "," | "=>"
            | "="
            | "=:="
            | "==="
            | "&&"
            | "||"
            | "//"
            | "^^"
            | "and"
            | "or"
            | "xor"
            | "andthen"
            | "notandthen"
            | "orelse"
            | "&"
            | "|"
            | "^"
    )
}

/// Whether the core infix `op` sees its operands themselves, not only their
/// values: it compares the containers, or its value is one of the operands.
// Cost: O(1).
fn answers_or_compares_operands(op: &str) -> bool {
    matches!(
        op,
        "!=:="
            | "=:="
            | "=>"
            | ","
            | "="
            | "//"
            | "||"
            | "&&"
            | "^^"
            | "or"
            | "and"
            | "xor"
            | "andthen"
            | "notandthen"
            | "orelse"
            | "min"
            | "max"
    )
}

impl Interpreter {
    /// The left operand an assignment metaoperator gives `op`: `left`, or for
    /// an undefined one what `op` answers for no arguments.
    // Cost: O(1).
    pub(super) fn assign_start(
        &mut self,
        op: InfixRef<'_>,
        left: &Value,
    ) -> Result<Value, RuntimeError> {
        if op.split_first().is_some() || !super::vm_arith_ops::is_meta_assign_undefined(left) {
            return Ok(left.clone());
        }
        let leaf = op.canonical();
        if let Some(start) = runtime::reduction_identity_opt(leaf) {
            return Ok(start);
        }
        let name = if leaf.contains(['<', '>']) {
            format!("infix:«{leaf}»")
        } else {
            format!("infix:<{leaf}>")
        };
        if matches!(leaf, "div" | "mod") || self.user_infix_override(&name) {
            return super::vm_arith_ops::seed_meta_assign_identity(
                Value::NIL,
                Some(crate::token_kind::MetaAssignIdentity::TooFewPositionals),
            );
        }
        Err(RuntimeError::no_zero_arg_meaning(&name))
    }

    /// Apply an infix operator, given as its source spelling, to two values.
    ///
    /// The spelling is decoded once here; a caller with an element loop should
    /// lower it itself and call [`Interpreter::eval_infix_shape`] instead, so
    /// the decode does not run per element.
    pub(super) fn eval_reduction_operator_values(
        &mut self,
        op: &str,
        left: &Value,
        right: &Value,
    ) -> Result<Value, RuntimeError> {
        let shape = InfixShape::lower(op);
        self.eval_infix_shape(shape.as_ref(), left, right)
    }

    /// Read the operands of the infix `op` that are a Seq nothing has read yet
    /// (`[~] @a.map({...}), 5`): the operator looks at their elements through
    /// pure code, which would find none. An operator that hands on or compares
    /// the operand itself, and a user's, leaves it unread.
    // Cost: O(1) unless an operand is a Seq, or a list under `~`; then O(n),
    // n = its elements, plus reading it.
    fn read_operands_of_infix(
        &mut self,
        op: &str,
        operands: [&Value; 2],
    ) -> Result<(), RuntimeError> {
        for operand in operands {
            let joined = op == "~" && operand.as_list_items().is_some();
            if !joined && !operand.with_deref(Value::holds_seq_body) {
                continue;
            }
            if hands_on_operands(op) || self.user_infix_override(op) {
                return Ok(());
            }
            let operand = operand.deref_container();
            self.read_unread_seq(&operand)?;
            if op == "~" {
                self.reify_nested_map_grep_for_read(&operand)?;
            }
        }
        Ok(())
    }

    /// Apply an already-decoded infix operator to two values, peeling one
    /// meta-operator layer per recursion.
    pub(super) fn eval_infix_shape(
        &mut self,
        op: InfixRef<'_>,
        left: &Value,
        right: &Value,
    ) -> Result<Value, RuntimeError> {
        let Some((layer, inner)) = op.split_first() else {
            self.read_operands_of_infix(op.canonical(), [left, right])?;
            // A `Proxy` item of an operand list is read, as an operand of the
            // plain infix is. A user's operator binds its own parameters.
            if (left.is_proxy_value() || right.is_proxy_value())
                && !matches!(op.canonical(), "=:=" | "=>" | "," | "=")
                && !self.user_infix_override(op.canonical())
            {
                let left = self.auto_fetch_proxy(left)?;
                let right = self.auto_fetch_proxy(right)?;
                return self.eval_infix_leaf(op, &left, &right);
            }
            // So is the container a list holds for `$x` or `@a[0]`, unless
            // the operator compares it or answers one of its operands.
            if (left.is_container_ref() || right.is_container_ref())
                && !answers_or_compares_operands(op.canonical())
                && !self.user_infix_override(op.canonical())
            {
                return self.eval_infix_leaf(op, &left.deref_container(), &right.deref_container());
            }
            let result = self.eval_infix_leaf(op, left, right)?;
            return self.decont_user_infix_result(
                op.canonical(),
                left,
                std::slice::from_ref(right),
                result,
            );
        };
        match layer {
            // The hyper that stores does so at its leaves (`hyper_store_pair`).
            MetaLayer::Store => self.eval_infix_shape(inner, left, right),
            MetaLayer::Assign => {
                let start = self.assign_start(inner, left)?;
                self.eval_infix_shape(inner, &start, right)
            }
            // `R op`: apply the inner operator with the operands swapped.
            MetaLayer::Reverse => self.eval_infix_shape(inner, right, left),
            // `!op` (`X!~~`): the inner operator's result, negated.
            MetaLayer::Negate => {
                let value = self.eval_infix_shape(inner, left, right)?;
                Ok(Value::truth(!value.truthy()))
            }
            // A bare `Z` zips two lists into tuples (used by `[Z]`). When the
            // left elements are already lists (from a prior `Z` fold), flatten
            // them so `[Z] (a,b,c),(d,e,f),(g,h,i)` produces `(a d g)`,
            // `(b e h)`, `(c f i)`.
            MetaLayer::ZipTuple => {
                let left_list = runtime::value_to_list(left);
                let right_list = runtime::value_to_list(right);
                let len = left_list.len().min(right_list.len());
                let mut results = Vec::with_capacity(len);
                for i in 0..len {
                    let mut tuple = match left_list[i].view() {
                        ValueView::Array(items, kind) if !kind.is_itemized() => items.to_vec(),
                        _ => vec![left_list[i].clone()],
                    };
                    tuple.push(right_list[i].clone());
                    results.push(Value::array(tuple));
                }
                // Like the plain `Z` infix, the reduction yields a Seq (raku:
                // `([Z] ...).WHAT` is `(Seq)`, `.raku` shows the `.Seq` suffix).
                Ok(Value::seq(results))
            }
            // `Z op`: zip two lists element-wise with the inner operator.
            MetaLayer::Zip => {
                let left_list = runtime::value_to_list(left);
                let right_list = runtime::value_to_list(right);
                let len = left_list.len().min(right_list.len());
                let mut results = Vec::with_capacity(len);
                for i in 0..len {
                    results.push(self.eval_infix_shape(inner, &left_list[i], &right_list[i])?);
                }
                Ok(Value::seq(results))
            }
            // `>>op<<`, `>>op>>`, `<<op<<`, `<<op>>`: apply the inner operator
            // element-wise to two lists.
            MetaLayer::Hyper {
                dwim_left,
                dwim_right,
            } => {
                // The one hyper implementation (`HyperOp`'s): hashes, Pairs,
                // nested lists, quanthashes and the non-dwimmy length check.
                self.hyper_op_pair(inner, left, right, dwim_left, dwim_right)
            }
        }
    }

    /// What a short-circuit operator answers for operands of which one is a
    /// junction: it reads the junction's own truth (or definedness) and hands
    /// one operand back, so `(0|2) X&& 5` is `(5)`. `None` for an operator
    /// that threads.
    // Cost: O(j), j = the junctions' eigenstates.
    pub(crate) fn short_circuit_choice(
        &mut self,
        op: &str,
        left: &Value,
        right: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let takes_left = match op {
            "&&" | "and" => !self.eval_truthy_result(left)?,
            "||" | "or" => self.eval_truthy_result(left)?,
            "//" => runtime::types::value_is_defined(left),
            "^^" | "xor" => {
                let left_holds = self.eval_truthy_result(left)?;
                if left_holds && self.eval_truthy_result(right)? {
                    return Ok(Some(Value::NIL));
                }
                left_holds
            }
            // These answer a `Bool` of the two operands' truths.
            "?&" | "?|" | "?^" => {
                let (l, r) = (
                    self.eval_truthy_result(left)?,
                    self.eval_truthy_result(right)?,
                );
                return Ok(Some(Value::truth(match op {
                    "?&" => l && r,
                    "?|" => l || r,
                    _ => l != r,
                })));
            }
            _ => return Ok(None),
        };
        Ok(Some(if takes_left { left } else { right }.clone()))
    }
}
