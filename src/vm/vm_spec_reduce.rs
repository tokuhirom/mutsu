//! `[+] e`, `[+] |e` and the same with `[*]`, `[max]`, `[min]`, `[~]`, `[&&]`
//! and `[||]` in a compiled body (ADR-22989): the fold of a plain List's or
//! Array's numbers (or, for `[~]`, `[&&]` and `[||]`, plain scalars), with no
//! slip and no operand list made.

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
        rest @ [OpCode::LexImportBuiltinOp { .. } | OpCode::Reduction(_), ..] => (0, rest),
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
    // (`[+] $x` is the number of one item.)
    if slip == 0 && spec.item_operand {
        return None;
    }
    if spec.scan || spec.negate || spec.shortcircuit || spec.reverse {
        return None;
    }
    let op = match spec.base.as_str() {
        "+" => b'+',
        "*" => b'*',
        "max" => b'>',
        "min" => b'<',
        "~" => b'~',
        "&&" => b'&',
        "||" => b'|',
        _ => return None,
    };
    let width = slip + 1 + usize::from(import.is_some());
    let slip = slip > 0;
    Some((SOp::Reduce { op, import, slip }, width))
}

/// `[&&] e` and `[||] e`: the first element whose truth settles it, else the
/// last one. The operand may be one plain scalar, itself a list of one
/// (`[&&] @l.map(...) && $n > 1` applies to the whole condition).
// Cost: O(n), n = elements.
fn first_settling(op: u8, list: &Value) -> Option<Value> {
    let truth = |v: &Value| (!v.is_nil() && plain_scalar(v)).then(|| v.truthy());
    if truth(list).is_some() {
        return Some(list.clone());
    }
    let list = list.deref_container();
    let ValueView::Array(items, _) = list.view() else {
        return None;
    };
    let items = super::vm_list_assign_contents::private_source(&items);
    if items.is_lazy() || items.composition.is_composed() {
        return None;
    }
    let mut last = None;
    for item in items.iter() {
        let item = item.deref_container();
        let settled = truth(&item)? == (op == b'|');
        last = Some(item);
        if settled {
            break;
        }
    }
    Some(last.unwrap_or(Value::truth(op == b'&')))
}

/// Whether `v` is a string or a number of a built-in type.
// Cost: O(1).
fn plain_scalar(v: &Value) -> bool {
    v.is_str_value() || v.builtin_scalar_type().is_some()
}

/// `[op] |list`, or `[op] list` without `slip`, over plain Ints and Nums. `None` for a list the slip would
/// read otherwise, any other element, or a sum that leaves the word.
// Cost: O(n), n = elements.
fn reduce(op: u8, slip: bool, list: &Value) -> Option<Value> {
    // Without the `|`, what a `$` container holds is one item.
    if !slip && list.is_container_ref() {
        return None;
    }
    let list = list.deref_container();
    let itemized = matches!(list.view(), ValueView::Array(_, kind) if kind.is_itemized());
    if !slip && itemized {
        return None;
    }
    if matches!(op, b'&' | b'|') {
        return first_settling(op, &list);
    }
    let ValueView::Array(items, _) = list.view() else {
        return None;
    };
    let items = super::vm_list_assign_contents::private_source(&items);
    if items.is_lazy() || items.composition.is_composed() {
        return None;
    }
    if op == b'~' {
        // Joined, which spells and composes each part as `~` does.
        let parts: Vec<Value> = items.iter().map(Value::deref_container).collect();
        parts.iter().all(plain_scalar).then_some(())?;
        let parts = Value::real_array(parts);
        return crate::builtins::native_method_0arg(&parts, crate::sym!("join"))?.ok();
    }
    let number = |v: &Value| match KV::of(v)? {
        n @ (KV::I(_) | KV::F(_)) => Some(n),
        _ => None,
    };
    let mut items = items.iter();
    let Some(first) = items.next() else {
        // (The most of nothing is a warning's or an infinity's to say.)
        if matches!(op, b'<' | b'>') {
            return None;
        }
        return Some(Value::int(i64::from(op == b'*')));
    };
    let mut acc = number(first)?;
    if matches!(op, b'<' | b'>') {
        let wanted = match op {
            b'>' => std::cmp::Ordering::Greater,
            _ => std::cmp::Ordering::Less,
        };
        for v in items {
            let v = number(v)?;
            // Of one kind only, so that equal ones are the same value.
            let order = match (&v, &acc) {
                (KV::I(a), KV::I(b)) => a.cmp(b),
                (KV::F(a), KV::F(b))
                    if *a != 0.0 || a.is_sign_negative() == b.is_sign_negative() =>
                {
                    a.partial_cmp(b)?
                }
                _ => return None,
            };
            if order == wanted {
                acc = v;
            }
        }
        // (A lone NaN, too, is the operator's own to answer.)
        return match acc {
            KV::F(f) if f.is_nan() => None,
            acc => Some(acc.into_value()),
        };
    }
    for v in items {
        acc = kv::arith(op, &acc, &number(v)?)?;
    }
    Some(acc.into_value())
}

impl Interpreter {
    /// `SOp::Reduce` on the operand `list`.
    // Cost: O(n), n = elements.
    #[inline(never)]
    pub(super) fn spec_reduce(
        &self,
        body: &CompiledCode,
        (op, import, slip): (u8, Option<u16>, bool),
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
        reduce(op, slip, list)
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
