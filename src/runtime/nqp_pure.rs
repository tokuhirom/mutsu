//! The evaluation half of the pure `nqp::` value ops: the op table itself
//! (`NqpPure`, `by_name`, `pure_op`) is `mutsu_core::nqp_pure`, which the
//! compiler reads too (ADR-22524 D3).

pub(crate) use crate::nqp_pure::{NqpPure, Operand, pure_op};
use crate::value::Value;

/// Evaluate `op` directly from `args` when the operands are already native.
///
/// `None` means "this call site is not the proved shape" and the caller keeps
/// the general path — it is NOT a fallback *inside* the op: the same [`eval`]
/// runs either way, only reached through the argument-list protocol that
/// normalizes the operands first.
#[inline]
pub(crate) fn try_eval_native(op: NqpPure, args: &[Value]) -> Option<Value> {
    if args.len() != op.arity() {
        return None;
    }
    let ready = match op.operand() {
        // `as_int`/`as_num` are pure tag probes that answer only for an exact
        // `Int`/`Num` payload. Everything the general path would have to
        // normalize first — a `VarRef` wrapper, a `ContainerRef`, a
        // `HashEntryRef`, a `Proxy`, a `Str` that coerces, a `BigInt` that
        // saturates — fails them and keeps that path.
        Operand::Int => args.iter().all(|v| v.as_int().is_some()),
        Operand::Num => args
            .iter()
            .all(|v| v.as_num().is_some() || v.as_int().is_some()),
    };
    ready.then(|| eval(op, args))
}

/// The one implementation of each of these ops, shared with the string-keyed
/// table in [`crate::runtime::nqp_ops`].
pub(crate) fn eval(op: NqpPure, args: &[Value]) -> Value {
    use crate::runtime::nqp_native as n;
    // Cost: every arm O(1) (native int/num arithmetic).
    match op {
        NqpPure::AddI => Value::int(n::add_i(iarg(args, 0), iarg(args, 1))),
        NqpPure::SubI => Value::int(n::sub_i(iarg(args, 0), iarg(args, 1))),
        NqpPure::MulI => Value::int(n::mul_i(iarg(args, 0), iarg(args, 1))),
        NqpPure::NegI => Value::int(n::neg_i(iarg(args, 0))),
        NqpPure::AbsI => Value::int(n::abs_i(iarg(args, 0))),
        NqpPure::BitOrI => Value::int(iarg(args, 0) | iarg(args, 1)),
        NqpPure::BitAndI => Value::int(iarg(args, 0) & iarg(args, 1)),
        NqpPure::BitXorI => Value::int(iarg(args, 0) ^ iarg(args, 1)),
        NqpPure::BitNegI => Value::int(!iarg(args, 0)),
        NqpPure::ShlI => Value::int(n::shl_i(iarg(args, 0), iarg(args, 1))),
        NqpPure::ShrI => Value::int(n::shr_i(iarg(args, 0), iarg(args, 1))),
        NqpPure::IsEqI => bool_int(iarg(args, 0) == iarg(args, 1)),
        NqpPure::IsNeI => bool_int(iarg(args, 0) != iarg(args, 1)),
        NqpPure::IsLtI => bool_int(iarg(args, 0) < iarg(args, 1)),
        NqpPure::IsLeI => bool_int(iarg(args, 0) <= iarg(args, 1)),
        NqpPure::IsGtI => bool_int(iarg(args, 0) > iarg(args, 1)),
        NqpPure::IsGeI => bool_int(iarg(args, 0) >= iarg(args, 1)),
        NqpPure::CmpI => Value::int(n::cmp_i(iarg(args, 0), iarg(args, 1))),
        NqpPure::NotI => bool_int(iarg(args, 0) == 0),
        NqpPure::AddN => Value::num(narg(args, 0) + narg(args, 1)),
        NqpPure::SubN => Value::num(narg(args, 0) - narg(args, 1)),
        NqpPure::MulN => Value::num(narg(args, 0) * narg(args, 1)),
        NqpPure::DivN => Value::num(narg(args, 0) / narg(args, 1)),
        NqpPure::NegN => Value::num(-narg(args, 0)),
        NqpPure::AbsN => Value::num(narg(args, 0).abs()),
        NqpPure::IsEqN => bool_int(narg(args, 0) == narg(args, 1)),
        NqpPure::IsNeN => bool_int(narg(args, 0) != narg(args, 1)),
        NqpPure::IsLtN => bool_int(narg(args, 0) < narg(args, 1)),
        NqpPure::IsLeN => bool_int(narg(args, 0) <= narg(args, 1)),
        NqpPure::IsGtN => bool_int(narg(args, 0) > narg(args, 1)),
        NqpPure::IsGeN => bool_int(narg(args, 0) >= narg(args, 1)),
        NqpPure::CmpN => Value::int(n::cmp_n(narg(args, 0), narg(args, 1))),
        NqpPure::IsNanOrInf => bool_int({
            let n = narg(args, 0);
            n.is_nan() || n.is_infinite()
        }),
    }
}

/// A missing operand reads as 0, exactly as the general table's own `iarg`
/// did — an `nqp::` op never rejects an arity.
#[inline]
fn iarg(args: &[Value], i: usize) -> i64 {
    args.get(i).map(native_int_operand).unwrap_or(0)
}

/// An `nqp::*_i` operand as the 64-bit register MoarVM would hold. A value
/// in `uint64` range above `int64` (a `uint64` variable holding
/// `0xFFFF_FFFF_FFFF_FFFF`) is that unsigned word, so it reads as its bit
/// pattern (`-1`): Bits' `bitcnt(uint64)` is a SWAR popcount over
/// `bitshiftr_i`/`sub_i`. Every other value converts as `to_int` does.
// Cost: O(1).
fn native_int_operand(v: &Value) -> i64 {
    use num_traits::ToPrimitive;
    if let crate::value::ValueView::BigInt(n) = v.deref_container().view()
        && let Some(word) = n.to_u64()
    {
        return word as i64;
    }
    crate::runtime::to_int(v)
}

#[inline]
fn narg(args: &[Value], i: usize) -> f64 {
    args.get(i).map(|v| v.to_f64()).unwrap_or(0.0)
}

/// `nqp::` comparison ops answer a native int, not a `Bool`.
#[inline]
fn bool_int(b: bool) -> Value {
    Value::int(i64::from(b))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The direct path declines every operand shape the general path would
    /// have had to normalize first.
    #[test]
    fn non_native_operands_decline() {
        let op = NqpPure::AddI;
        assert!(try_eval_native(op, &[Value::int(1), Value::int(2)]).is_some());
        // Wrong arity.
        assert!(try_eval_native(op, &[Value::int(1)]).is_none());
        assert!(try_eval_native(op, &[Value::int(1), Value::int(2), Value::int(3)]).is_none());
        // A `Str` that the general path would coerce.
        assert!(try_eval_native(op, &[Value::int(1), Value::str("2".to_string())]).is_none());
        // A `Num` is not an `_i` operand.
        assert!(try_eval_native(op, &[Value::int(1), Value::num(2.0)]).is_none());
        // An `Int` IS a `_n` operand.
        assert!(try_eval_native(NqpPure::AddN, &[Value::int(1), Value::num(2.0)]).is_some());
    }

    #[test]
    fn native_results_match_the_bodies() {
        let two = [Value::int(7), Value::int(3)];
        assert_eq!(eval(NqpPure::AddI, &two).as_int(), Some(10));
        assert_eq!(eval(NqpPure::SubI, &two).as_int(), Some(4));
        assert_eq!(eval(NqpPure::CmpI, &two).as_int(), Some(1));
        assert_eq!(eval(NqpPure::IsEqI, &two).as_int(), Some(0));
        assert_eq!(eval(NqpPure::NotI, &[Value::int(0)]).as_int(), Some(1));
        // Wrapping, not panicking, on the native-int edge (debug builds).
        assert_eq!(
            eval(NqpPure::AddI, &[Value::int(i64::MAX), Value::int(1)]).as_int(),
            Some(i64::MIN)
        );
        assert_eq!(
            eval(NqpPure::IsNanOrInf, &[Value::num(f64::NAN)]).as_int(),
            Some(1)
        );
    }
}
