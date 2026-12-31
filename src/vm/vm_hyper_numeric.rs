//! Hyper arithmetic over plain lists of numbers (#23859).
//!
//! [`Interpreter::hyper_op_pair`] asks every element what it is and looks the
//! operator up again for each pair. When both operands are a `List` or an
//! `Array` of `Int`s, `Num`s and `Rat`s (or one is such a number) and the
//! operator is core arithmetic or a core comparison, none of that can change
//! the answer: the operator is decided once here and applied in one loop.

use super::*;
use crate::builtins::arith::{arith_add, arith_div, arith_mul, arith_sub};
use crate::compiled_operator::InfixRef;
use crate::value::ArrayKind;

/// Pair count for two ordinary operands without a trailing Whatever.
/// Leave empty sides and length errors to the general hyper walker.
// Cost: O(1).
pub(super) fn hyper_pair_count(
    (l, l_listy): (usize, bool),
    (r, r_listy): (usize, bool),
    dwim: (bool, bool),
) -> Option<usize> {
    if !(l_listy || r_listy) || l == 0 || r == 0 {
        return None;
    }
    match dwim {
        (false, false) if l == r => Some(l),
        (false, true) if l_listy || r == 1 => Some(l),
        (true, false) if r_listy || l == 1 => Some(r),
        (true, true) => Some(l.max(r)),
        _ => None,
    }
}

/// The operators the loop applies itself.
#[derive(Clone, Copy)]
enum NumericOp {
    Add,
    Sub,
    Mul,
    Div,
    Lt,
    Le,
    Gt,
    Ge,
    Eq,
    Ne,
}

impl NumericOp {
    // Cost: O(1).
    fn of(op: &str) -> Option<Self> {
        Some(match op {
            "+" => Self::Add,
            "-" => Self::Sub,
            "*" => Self::Mul,
            "/" => Self::Div,
            "<" => Self::Lt,
            "<=" => Self::Le,
            ">" => Self::Gt,
            ">=" => Self::Ge,
            "==" => Self::Eq,
            "!=" => Self::Ne,
            _ => return None,
        })
    }

    /// The operator on two numbers; `None` leaves the pair to the general
    /// path (an operand of another type, a zero divisor).
    // Cost: O(1) for machine numbers.
    #[inline]
    fn apply(self, left: &Value, right: &Value) -> Option<Value> {
        if let (Some(a), Some(b)) = (left.as_num(), right.as_num()) {
            return self.of_nums(a, b);
        }
        if let (Some(a), Some(b)) = (left.as_int(), right.as_int()) {
            let direct = match self {
                Self::Add => a.checked_add(b).map(Value::int),
                Self::Sub => a.checked_sub(b).map(Value::int),
                Self::Mul => a.checked_mul(b).map(Value::int),
                Self::Div => None,
                _ => Some(Value::truth(self.compare(&a, &b))),
            };
            if direct.is_some() {
                return direct;
            }
        }
        if !is_plain_number(left) || !is_plain_number(right) {
            return None;
        }
        // An overflow, a Rat, or two types: the operator's own function.
        match self {
            Self::Add => arith_add(left.clone(), right.clone()).ok(),
            Self::Sub => Some(arith_sub(left.clone(), right.clone())),
            Self::Mul => Some(arith_mul(left.clone(), right.clone())),
            Self::Div if right.truthy() => arith_div(left.clone(), right.clone()).ok(),
            _ => None,
        }
    }

    // Cost: O(1).
    #[inline]
    fn of_nums(self, a: f64, b: f64) -> Option<Value> {
        Some(match self {
            Self::Add => Value::num(a + b),
            Self::Sub => Value::num(a - b),
            Self::Mul => Value::num(a * b),
            Self::Div if b == 0.0 => return None,
            Self::Div => Value::num(a / b),
            _ => Value::truth(self.compare(&a, &b)),
        })
    }

    /// A comparison operator's answer; the arithmetic ones never ask.
    // Cost: O(1).
    #[inline]
    fn compare<T: PartialOrd>(self, a: &T, b: &T) -> bool {
        match self {
            Self::Lt => a < b,
            Self::Le => a <= b,
            Self::Gt => a > b,
            Self::Ge => a >= b,
            Self::Ne => a != b,
            _ => a == b,
        }
    }
}

// Cost: O(1).
#[inline]
pub(super) fn is_plain_number(v: &Value) -> bool {
    v.as_int().is_some() || v.as_num().is_some() || v.as_rat_parts().is_some()
}

/// The elements of a plain `List` or `Array`; `None` for anything else, an
/// itemized or lazy one included.
// Cost: O(1).
macro_rules! with_operand {
    ($value:expr, |$items:ident, $listy:ident| $body:expr) => {
        match $value.view() {
            ValueView::Array(data, ArrayKind::List | ArrayKind::Array) => {
                let ($items, $listy): (&[Value], bool) = (&data[..], true);
                $body
            }
            _ if is_plain_number($value) => {
                let ($items, $listy): (&[Value], bool) = (std::slice::from_ref($value), false);
                $body
            }
            _ => None,
        }
    };
}

impl Interpreter {
    /// `left >>op<< right` for plain lists of numbers, or `None` when any part
    /// of it needs [`Interpreter::hyper_op_pair`]: another type of operand or
    /// element, a user's operator, operands whose lengths do not go together.
    // Cost: O(n) operator applications, n = elements of the result.
    pub(super) fn hyper_numeric_lists(
        &mut self,
        op: InfixRef<'_>,
        left: &Value,
        right: &Value,
        dwim_left: bool,
        dwim_right: bool,
    ) -> Option<Value> {
        NumericOp::of(op.as_plain()?)?;
        let dwim = (dwim_left, dwim_right);
        let results = with_operand!(left, |ls, l_listy| with_operand!(right, |rs, r_listy| {
            self.hyper_numeric_elements(op, (ls, l_listy), (rs, r_listy), dwim)
        }))?;
        Some(self.hyper_list_result(left, right, results))
    }

    /// The results of `left >>op<< right` over the elements of two operands,
    /// each with whether it is a list; `None` as [`Self::hyper_numeric_lists`].
    // Cost: O(n) operator applications, n = elements of the result.
    pub(super) fn hyper_numeric_elements(
        &mut self,
        op: InfixRef<'_>,
        (ls, l_listy): (&[Value], bool),
        (rs, r_listy): (&[Value], bool),
        dwim: (bool, bool),
    ) -> Option<Vec<Value>> {
        let numeric = NumericOp::of(op.as_plain()?)?;
        let len = hyper_pair_count((ls.len(), l_listy), (rs.len(), r_listy), dwim)?;
        let infix = crate::compiled_operator::infix_names(op.canonical()).infix;
        if self.plain_infix_override(infix.as_str())
            || crate::value::container_lock::multi_mutator_threads_live()
        {
            return None;
        }
        let mut results = Vec::with_capacity(len);
        for (l, r) in ls.iter().cycle().zip(rs.iter().cycle()).take(len) {
            // An element some Seq shares (`$s = @a.sort`) sits in its cell.
            results.push(if l.is_container_ref() || r.is_container_ref() {
                numeric.apply(&l.deref_container(), &r.deref_container())?
            } else {
                numeric.apply(l, r)?
            });
        }
        Some(results)
    }

    /// [`Self::hyper_numeric_lists`] when an operand is itemized or read out
    /// of an element's container (`%h<a> <<+>> @b`): the lists they hold, and
    /// a result itemized as `exec_hyper_op` itemizes it.
    // Cost: as `hyper_numeric_lists`.
    pub(super) fn hyper_numeric_items(
        &mut self,
        op: InfixRef<'_>,
        left: &Value,
        right: &Value,
        dwim_left: bool,
        dwim_right: bool,
    ) -> Option<Value> {
        use super::vm_hyper_ops::{deitemize_hyper_operand, is_itemized_operand, is_listy};
        let held = |v: &Value| {
            let in_container = v.is_container_ref() && !v.is_proxy_value();
            in_container || is_itemized_operand(v)
        };
        NumericOp::of(op.as_plain()?)?;
        if !held(left) && !held(right) {
            return None;
        }
        let item_left = is_itemized_operand(left);
        let item_right = is_itemized_operand(right);
        let left = deitemize_hyper_operand(left);
        let right = deitemize_hyper_operand(right);
        let result = self.hyper_numeric_lists(op, &left, &right, dwim_left, dwim_right)?;
        Some(if item_left || (!is_listy(&left) && item_right) {
            Self::itemize_value(result)
        } else {
            result
        })
    }
}
