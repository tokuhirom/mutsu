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

/// A kernel number: the numeric half of [`KV`], `Copy`, for the numeric
/// lane (`vm_method_kernel_num`) and the operators both lanes share.
#[derive(Debug, Clone, Copy)]
pub(super) enum Num {
    /// A plain `Int` that fits a machine word.
    I(i64),
    /// A `Num`.
    F(f64),
}

impl Num {
    /// A plain `Int` (one that fits a machine word) or `Num`, through one
    /// container; `None` for anything else, a `Str` included.
    // Cost: O(1).
    pub(super) fn of(v: &Value) -> Option<Num> {
        match v.as_container_ref() {
            Some(cell) => Self::of_plain(&cell.load()),
            None => Self::of_plain(v),
        }
    }

    // Cost: O(1).
    fn of_plain(v: &Value) -> Option<Num> {
        if let Some(n) = v.as_int() {
            Some(Num::I(n))
        } else {
            v.as_num().map(Num::F)
        }
    }

    /// The value as the generic path would have it.
    // Cost: O(1).
    pub(super) fn into_value(self) -> Value {
        match self {
            Num::I(v) => Value::int(v),
            Num::F(f) => Value::num(f),
        }
    }

    // Cost: O(1).
    pub(super) fn kv(self) -> KV {
        match self {
            Num::I(v) => KV::I(v),
            Num::F(f) => KV::F(f),
        }
    }

    // Cost: O(1).
    fn as_f64(self) -> f64 {
        match self {
            Num::I(v) => v as f64,
            Num::F(f) => f,
        }
    }
}

impl KV {
    /// The numeric half, or `None` for a `Str`.
    // Cost: O(1).
    pub(super) fn as_num(&self) -> Option<Num> {
        match self {
            KV::I(v) => Some(Num::I(*v)),
            KV::F(f) => Some(Num::F(*f)),
            KV::S(_) => None,
        }
    }
}

/// `a op b` (`+ - *`) as the built-in operator answers it on plain numbers;
/// `None` for a `Str` operand (the generic path coerces it) or when an `Int`
/// result would overflow (the generic path widens it).
// Cost: O(1).
pub(super) fn arith(op: u8, a: &KV, b: &KV) -> Option<KV> {
    num_arith(op, a.as_num()?, b.as_num()?).map(Num::kv)
}

/// [`arith`] on two numbers: the one implementation both kernel lanes use.
// Cost: O(1).
#[inline]
pub(super) fn num_arith(op: u8, a: Num, b: Num) -> Option<Num> {
    Some(match (a, b) {
        (Num::I(x), Num::I(y)) => Num::I(match op {
            b'+' => x.checked_add(y)?,
            b'-' => x.checked_sub(y)?,
            b'*' => x.checked_mul(y)?,
            _ => return None,
        }),
        (x, y) => {
            let (x, y) = (x.as_f64(), y.as_f64());
            Num::F(match op {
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
    num_pow_const(a.as_num()?, k).map(Num::kv)
}

/// [`pow_const`] on a number.
// Cost: O(log k).
#[inline]
pub(super) fn num_pow_const(a: Num, k: i64) -> Option<Num> {
    match a {
        Num::I(v) => Some(Num::I(v.checked_pow(u32::try_from(k).ok()?)?)),
        Num::F(_) => None,
    }
}

/// `.sqrt` of a number through the shared numeric routine.
// Cost: O(1).
pub(super) fn sqrt(n: &KV) -> Option<KV> {
    Some(num_sqrt(n.as_num()?).kv())
}

/// [`sqrt`] on a number: `arith::sqrt_real`, the routine `sqrt_numeric`
/// answers an `Int` or a `Num` with.
// Cost: O(1).
#[inline]
pub(super) fn num_sqrt(n: Num) -> Num {
    Num::F(crate::builtins::arith::sqrt_real(n.as_f64()))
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
