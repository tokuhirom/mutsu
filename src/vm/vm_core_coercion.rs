//! A coercing parameter (`Int() $x`, `Str() $s`) given a plain value of
//! another core type: the conversion runs no user code and cannot fail for the
//! values listed in [`converts`], so the light call and the method binders do
//! it as they bind, where the general binder took ~14k instructions
//! (ADR-23784). Every other value (a string that is no plain integer, a `NaN`,
//! an allomorph, an object) is the general binder's.

use super::*;
use crate::opcode::FastParamType;
use crate::opcode::inline_param_admission::InlineParamAdmission;

/// Whether `s` is an integer literal a machine integer holds: a sign and at
/// most 18 ASCII digits.
// Cost: O(1), at most 19 bytes are read.
fn is_small_decimal(s: &str) -> bool {
    let digits = s.strip_prefix(['-', '+']).unwrap_or(s).as_bytes();
    (1..=18).contains(&digits.len()) && digits.iter().all(u8::is_ascii_digit)
}

/// Whether [`converted`] answers for a parameter that `admission` describes
/// and the plain value `val`.
// Cost: O(1).
pub(super) fn converts(admission: InlineParamAdmission, val: &Value) -> bool {
    use FastParamType as T;
    let InlineParamAdmission::Identity(kind) = admission else {
        return false;
    };
    match (kind, val.descalarize().view()) {
        (T::Int | T::Num | T::Numeric | T::Real, ValueView::Str(s)) => is_small_decimal(&s),
        // Below 2**53 the whole part is exact.
        (T::Int, ValueView::Num(n)) => n.abs() < 9_007_199_254_740_992.0,
        (T::Int | T::Num, ValueView::Rat(_, d)) => d != 0,
        (T::Num, ValueView::Int(_)) => true,
        (T::Str, ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Num(_)) => true,
        (T::Str, ValueView::Rat(_, d)) => d != 0,
        (T::Bool, ValueView::Int(_) | ValueView::Str(_) | ValueView::Num(_)) => true,
        _ => false,
    }
}

/// The value a parameter that `admission` describes binds for `val`, when
/// [`converts`] says so.
// Cost: O(n), n = the length of the string read or written.
pub(super) fn converted(admission: InlineParamAdmission, val: &Value) -> Option<Value> {
    use FastParamType as T;
    let InlineParamAdmission::Identity(kind) = admission else {
        return None;
    };
    if !converts(admission, val) {
        return None;
    }
    let target = match kind {
        T::Int => "Int",
        T::Num => "Num",
        T::Str => "Str",
        T::Numeric | T::Real => "Int",
        T::Bool => return Some(Value::truth(val.descalarize().truthy())),
        _ => return None,
    };
    Some(crate::runtime::types::coerce_value(
        target,
        val.descalarize().clone(),
    ))
}

impl Interpreter {
    /// Convert the argument `stack[at]` of the parameter `param_idx` of `cf`,
    /// a [`crate::opcode::FastParamCheck::Nominal`] one the light gate
    /// admitted, when the parameter coerces it.
    // Cost: O(k), k = the constraint's length, plus the conversion.
    pub(super) fn convert_light_arg(&mut self, cf: &CompiledFunction, param_idx: usize, at: usize) {
        let Some(admission) = cf
            .param_defs
            .get(param_idx)
            .and_then(|pd| pd.type_constraint.as_deref())
            .and_then(InlineParamAdmission::of)
        else {
            return;
        };
        let Some(arg) = self.stack.get(at) else {
            return;
        };
        let value = converted(admission, &super::vm_call_light::arg_binding_value(arg));
        if let Some(value) = value {
            self.stack[at] = value;
        }
    }

    /// [`Self::convert_light_arg`] for every argument `stack[base..]`.
    // Cost: O(p) for a routine with no such parameter, p = parameters.
    pub(super) fn convert_light_args(&mut self, cf: &CompiledFunction, base: usize) {
        let given = self.stack.len() - base;
        for i in 0..cf.param_fast_types.len().min(given) {
            if super::vm_call_light_nominal::is_nominal_param(cf, i) {
                self.convert_light_arg(cf, i, base + i);
            }
        }
    }
}
