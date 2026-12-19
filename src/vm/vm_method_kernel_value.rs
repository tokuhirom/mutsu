//! The values a method kernel computes on (`vm_method_kernel`), and the
//! built-in operators it applies to them.
//!
//! A kernel value is a machine `Int` or `Num`, a plain `Str` value, a `Bool`,
//! or an undefined built-in value (`Nil`, a built-in type object such as an
//! unset `Str` attribute's), or a plain object passed through untouched
//! (`method parent { $!parent }`, `method me { self }`). Every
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
    /// A `Bool`: a truth test's or a comparison's answer, or a `Bool` read.
    B(bool),
    /// `Nil` or a built-in type object (`Str`, `Any`, ...): undefined, false,
    /// and refused by every operator but the truth tests and `.defined`.
    /// A user type object is not one: its class could declare `defined` or
    /// `Bool`.
    U(Value),
    /// A plain object `Instance` (no lazy `Match`), a type object that is
    /// not a built-in one (`U`), or a code object: passed through to the
    /// result. Every operator bails on it, since its class may declare a
    /// coercion; a truth test and `.defined` answer it only when its class
    /// can declare neither `Bool` nor `defined`
    /// (`Interpreter::kernel_object_answer`), and bail otherwise.
    O(Value),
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
        if let Some(b) = v.as_bool() {
            Some(KV::B(b))
        } else if let Some(n) = v.as_int() {
            Some(KV::I(n))
        } else if let Some(f) = v.as_num() {
            Some(KV::F(f))
        } else if v.is_str_value() {
            Some(KV::S(v.clone()))
        } else if v.is_nil() || v.type_object_shape().is_some() {
            Some(KV::U(v.clone()))
        } else if v.plain_instance_class().is_some() || v.is_package_value() {
            Some(KV::O(v.clone()))
        } else if v.match_lazy_class_sym().is_some() {
            // The view below would materialize a lazy Match's capture tree.
            None
        } else if matches!(v.view(), ValueView::Sub(_)) {
            Some(KV::O(v.clone()))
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
            KV::S(s) | KV::U(s) | KV::O(s) => s,
            KV::B(b) => Value::truth(b),
        }
    }

    /// The value's truth, as `.Bool` answers it for these built-in values:
    /// a `Str` is false only when empty (`"0"` is true), a number when zero,
    /// an undefined value always; `None` for an object, whose class may
    /// declare `Bool` (`Interpreter::kernel_truthy` answers it).
    // Cost: O(1).
    pub(super) fn truthy(&self) -> Option<bool> {
        Some(match self {
            KV::I(v) => *v != 0,
            // `NaN` is true, as `NaN != 0e0`.
            KV::F(f) => *f != 0.0,
            KV::S(s) => s.as_str().is_some_and(|s| !s.is_empty()),
            KV::B(b) => *b,
            KV::U(_) => false,
            KV::O(_) => return None,
        })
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
            KV::S(_) | KV::B(_) | KV::U(_) | KV::O(_) => None,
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
pub(super) fn concat_n(pieces: &mut [KV]) -> Option<KV> {
    // A `Bool` stringifies through its enum and an undefined value warns:
    // the generic path's business.
    if pieces
        .iter()
        .any(|p| matches!(p, KV::B(_) | KV::U(_) | KV::O(_)))
    {
        return None;
    }
    if let Some(joined) = crate::builtins::str_prim::Joiner::join_plain_pieces(pieces) {
        return Some(KV::S(joined));
    }
    let mut iter = pieces
        .iter_mut()
        .map(|p| std::mem::replace(p, KV::I(0)).into_value());
    let first = iter.next().unwrap_or(Value::NIL);
    Some(KV::S(iter.fold(first, |acc, b| {
        crate::builtins::str_prim::concat(acc, &b)
    })))
}

impl crate::builtins::str_prim::PlainPiece for KV {
    // Cost: O(1).
    fn piece(&self) -> Option<crate::builtins::str_prim::Piece<'_>> {
        use crate::builtins::str_prim::Piece;
        match self {
            KV::I(i) => Some(Piece::Int(*i)),
            KV::S(v) => Some(Piece::Val(v)),
            KV::F(_) | KV::B(_) | KV::U(_) | KV::O(_) => None,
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

/// A numeric comparison (`== != < <= > >=`) the kernel runs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum NumCmp {
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
}

/// `a op b` as the built-in numeric comparison answers it on two plain
/// numbers: two `Int`s exactly, otherwise both as `Num` (the operator's
/// bridge for a mixed pair, `NaN` comparing false except under `!=`).
/// `None` for any other operand (a `Str` numifies, an undefined value warns,
/// a `Bool` is an enum): the generic path decides those.
// Cost: O(1).
pub(super) fn num_cmp(op: NumCmp, a: &KV, b: &KV) -> Option<KV> {
    let holds = match (a.as_num()?, b.as_num()?) {
        (Num::I(x), Num::I(y)) => match op {
            NumCmp::Eq => x == y,
            NumCmp::Ne => x != y,
            NumCmp::Lt => x < y,
            NumCmp::Le => x <= y,
            NumCmp::Gt => x > y,
            NumCmp::Ge => x >= y,
        },
        (x, y) => {
            let (x, y) = (x.as_f64(), y.as_f64());
            match op {
                NumCmp::Eq => x == y,
                NumCmp::Ne => x != y,
                NumCmp::Lt => x < y,
                NumCmp::Le => x <= y,
                NumCmp::Gt => x > y,
                NumCmp::Ge => x >= y,
            }
        }
    };
    Some(KV::B(holds))
}

/// `a eq b` (`ne` when `negate`) on two plain `Str`s, through
/// `str_prim::str_eq` as the operator's plain-operand path
/// (`plain_str_cmp_on_stack`); `None` for any other operand (a number
/// stringifies, an undefined value warns).
// Cost: O(p), p = common prefix; O(1) when the lengths differ.
pub(super) fn str_eq(a: &KV, b: &KV, negate: bool) -> Option<KV> {
    let (KV::S(a), KV::S(b)) = (a, b) else {
        return None;
    };
    let eq = crate::builtins::str_prim::str_eq(a.as_str()?, b.as_str()?);
    Some(KV::B(eq != negate))
}

/// Prefix `-` on a plain number: `None` for `-(Int min)` (the generic path
/// widens it) and for any other operand.
// Cost: O(1).
pub(super) fn negate(a: &KV) -> Option<KV> {
    match a.as_num()? {
        Num::I(v) => Some(KV::I(v.checked_neg()?)),
        Num::F(f) => Some(KV::F(-f)),
    }
}
