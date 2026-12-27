//! `[+] |e` and `[*] |e` in a compiled body (ADR-22989): the fold of a plain
//! List's or Array's numbers, with no slip and no operand list made.

use super::vm_method_kernel_value::{self as kv, KV};
use super::vm_spec_ops::SOp;
use super::*;

/// The fold that body op `at` starts and the number of body ops it takes:
/// `SlipPositionals` if any, `MakeListSlip`, the check that no import binds the
/// operator, and the `Reduction`.
// Cost: O(1).
pub(super) fn reduce_shape(body: &CompiledCode, at: usize) -> Option<(SOp, usize)> {
    let (slip, rest) = match body.ops.get(at..)? {
        [OpCode::SlipPositionals, OpCode::MakeListSlip(0), rest @ ..] => (2, rest),
        // `|@!f`: nothing named to put aside.
        [OpCode::MakeListSlip(0), rest @ ..] => (1, rest),
        _ => return None,
    };
    let (import, spec) = match rest {
        [OpCode::Reduction(spec), ..] => (None, spec),
        [
            OpCode::LexImportBuiltinOp { .. },
            OpCode::Reduction(spec),
            ..,
        ] => (Some(u16::try_from(at + slip).ok()?), spec),
        _ => return None,
    };
    let spec = body.reduction_spec(*spec);
    if spec.scan || spec.negate || spec.shortcircuit || spec.reverse {
        return None;
    }
    let op = match spec.base.as_str() {
        "+" => b'+',
        "*" => b'*',
        _ => return None,
    };
    let width = slip + 1 + usize::from(import.is_some());
    Some((SOp::ReduceSlip { op, import }, width))
}

/// `[op] |list` over plain Ints and Nums. `None` for a list the slip would
/// read otherwise, any other element, or a sum that leaves the word.
// Cost: O(n), n = elements.
fn reduce(op: u8, list: &Value) -> Option<Value> {
    let list = list.deref_container();
    let ValueView::Array(items, _) = list.view() else {
        return None;
    };
    let items = super::vm_list_assign_contents::private_source(&items);
    if items.is_lazy() || items.composition.is_composed() {
        return None;
    }
    let number = |v: &Value| match KV::of(v)? {
        n @ (KV::I(_) | KV::F(_)) => Some(n),
        _ => None,
    };
    let mut items = items.iter();
    let Some(first) = items.next() else {
        return Some(Value::int(i64::from(op == b'*')));
    };
    let mut acc = number(first)?;
    for v in items {
        acc = kv::arith(op, &acc, &number(v)?)?;
    }
    Some(acc.into_value())
}

impl Interpreter {
    /// `SOp::ReduceSlip` on the operand `list`.
    // Cost: O(n), n = elements.
    #[inline(never)]
    pub(super) fn spec_reduce_slip(
        &self,
        body: &CompiledCode,
        (op, import): (u8, Option<u16>),
        list: &Value,
    ) -> Option<Value> {
        if let Some(at) = import {
            let OpCode::LexImportBuiltinOp {
                chain_idx,
                name_idx,
            } = body.ops.get(usize::from(at))?
            else {
                return None;
            };
            if !self.spec_no_op_import(body, (*chain_idx, *name_idx)) {
                return None;
            }
        }
        reduce(op, list)
    }
}

/// The elements of `left xx count` of a plain scalar and an `Int`: `count`
/// times the value. `None` for operands or counts that need
/// the general operator.
// Cost: O(n), n = the count, at most `REPEAT_EAGER_LIMIT`.
pub(super) fn plain_repeat(left: &Value, count: &Value) -> Option<Vec<Value>> {
    let count = usize::try_from(count.as_int()?.max(0)).ok()?;
    if count > Interpreter::REPEAT_EAGER_LIMIT
        || left.is_nil()
        || !left.is_inert_scalar_store_payload()
        || matches!(left.view(), ValueView::Slip(_))
    {
        return None;
    }
    Some(vec![left.clone(); count])
}
