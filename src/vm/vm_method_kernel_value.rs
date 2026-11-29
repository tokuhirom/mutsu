//! The values a method kernel computes on (`vm_method_kernel`), and the
//! built-in operators it applies to them.
//!
//! A kernel value is a machine `Int` or `Num`, or a plain `Str` value. Every
//! operator here is the built-in operator's own answer on such operands, or
//! `None` where the generic path would do something a kernel cannot (widen to
//! a big integer, dispatch a coercion), so the kernel bails and the call runs
//! on its frame.

use super::*;

/// One value on a kernel's stack.
#[derive(Debug, Clone)]
pub(super) enum KV {
    /// A plain `Int` that fits a machine word.
    I(i64),
    /// A `Num`.
    F(f64),
    /// A plain `Str` value (the `Str` tag itself: no subclass instance, no
    /// allomorph, no container).
    S(Value),
}

impl KV {
    /// A plain `Int` (one that fits a machine word), `Num` or `Str`, through
    /// one container.
    // Cost: O(1).
    pub(super) fn of(v: &Value) -> Option<KV> {
        match v.as_container_ref() {
            Some(cell) => Self::of_plain(&cell.load()),
            None => Self::of_plain(v),
        }
    }

    // Cost: O(1).
    fn of_plain(v: &Value) -> Option<KV> {
        if let Some(n) = v.as_int() {
            Some(KV::I(n))
        } else if let Some(f) = v.as_num() {
            Some(KV::F(f))
        } else if v.is_str_value() {
            Some(KV::S(v.clone()))
        } else {
            None
        }
    }

    /// The value as the generic path would have it.
    // Cost: O(1).
    pub(super) fn into_value(self) -> Value {
        match self {
            KV::I(v) => Value::int(v),
            KV::F(f) => Value::num(f),
            KV::S(s) => s,
        }
    }
}

/// `a op b` (`+ - *`) as the built-in operator answers it on plain numbers;
/// `None` for a `Str` operand (the generic path coerces it) or when an `Int`
/// result would overflow (the generic path widens it).
// Cost: O(1).
pub(super) fn arith(op: u8, a: &KV, b: &KV) -> Option<KV> {
    Some(match (a, b) {
        (KV::I(x), KV::I(y)) => KV::I(match op {
            b'+' => x.checked_add(*y)?,
            b'-' => x.checked_sub(*y)?,
            b'*' => x.checked_mul(*y)?,
            _ => return None,
        }),
        (KV::S(_), _) | (_, KV::S(_)) => return None,
        (x, y) => {
            let (x, y) = (as_f64(x)?, as_f64(y)?);
            KV::F(match op {
                b'+' => x + y,
                b'-' => x - y,
                b'*' => x * y,
                _ => return None,
            })
        }
    })
}

/// `a ** k` for a constant `k`: an `Int` base only, `None` on overflow.
// Cost: O(log k).
pub(super) fn pow_const(a: &KV, k: i64) -> Option<KV> {
    match a {
        KV::I(v) => Some(KV::I(v.checked_pow(u32::try_from(k).ok()?)?)),
        _ => None,
    }
}

// Cost: O(1).
fn as_f64(n: &KV) -> Option<f64> {
    match n {
        KV::I(v) => Some(*v as f64),
        KV::F(f) => Some(*f),
        KV::S(_) => None,
    }
}

/// `.sqrt` of a number through the shared numeric routine.
// Cost: O(1).
pub(super) fn sqrt(n: &KV) -> Option<KV> {
    if matches!(n, KV::S(_)) {
        return None;
    }
    match crate::builtins::arith::sqrt_numeric(&n.clone().into_value())?.view() {
        ValueView::Num(f) => Some(KV::F(f)),
        _ => None,
    }
}

/// `a ~ b ~ ...` over `pieces` (at least two plain operands, left to right):
/// one join through `str_prim::Joiner::join_plain_pieces`, the routine the
/// interpolation op's plain-piece path calls, when every piece is a `Str` or
/// an `Int`; otherwise (a `Num` piece) the pieces folded through
/// `str_prim::concat`, the `~` operator's plain-operand routine
/// (`Interpreter::infix_concat`). Both give the per-`~` text. The caller has
/// checked the operator gates that path checks. The pieces are consumed.
// Cost: O(t), t = bytes of the result.
pub(super) fn concat_n(pieces: &mut [KV]) -> KV {
    if let Some(joined) = crate::builtins::str_prim::Joiner::join_plain_pieces(pieces) {
        return KV::S(joined);
    }
    let mut iter = pieces
        .iter_mut()
        .map(|p| std::mem::replace(p, KV::I(0)).into_value());
    let first = iter.next().unwrap_or(Value::NIL);
    KV::S(iter.fold(first, |acc, b| crate::builtins::str_prim::concat(acc, &b)))
}

impl crate::builtins::str_prim::PlainPiece for KV {
    // Cost: O(1).
    fn piece(&self) -> Option<crate::builtins::str_prim::Piece<'_>> {
        use crate::builtins::str_prim::Piece;
        match self {
            KV::I(i) => Some(Piece::Int(*i)),
            KV::S(v) => Some(Piece::Val(v)),
            KV::F(_) => None,
        }
    }

    // Cost: O(1).
    fn take_unique_flat(&mut self) -> Option<std::sync::Arc<crate::value::StrBody>> {
        match self {
            KV::S(v) => v.take_unique_flat(),
            _ => None,
        }
    }
}
