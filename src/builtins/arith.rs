//! Arithmetic operator implementations: facade re-exporting themed submodules.
//!
//! Split from the original monolithic `arith.rs`. Each submodule owns a
//! cohesive group of free functions; this facade preserves every public
//! function's original visibility through explicit named re-exports so
//! external callers (`arith::<name>`) keep working unchanged.

use crate::value::{Value, ValueView};
use num_traits::Zero;

mod add_sub;
mod int_ops;
pub(crate) mod moment;
mod mul_div_mod;
mod pow_negate;
mod product;
pub(crate) mod range;
mod rat;
mod succ;
mod temporal;

// Core arithmetic operators — re-exported pub(crate) to match original visibility.
pub(crate) use add_sub::{arith_add, arith_sub, make_instant};
pub(crate) use mul_div_mod::{arith_div, arith_mod, arith_mod_op, arith_mul};
pub(crate) use pow_negate::{arith_negate, arith_pow};
pub(crate) use temporal::make_duration_from_value;

// The one implementation of each integer operator and of succ/pred
// (ADR-0118), shared by the VM opcodes, the reduction fold and the methods.
pub(crate) use int_ops::{
    BitOp, bool_bitop, int_abs, int_abs_value, int_bitneg, int_bitop, int_cmp, int_div, int_gcd,
    int_lcm, int_mod_i64, int_negate, int_operand, int_shift_left, int_shift_right, int_to_base,
};
pub(crate) use product::int_product;
pub(crate) use succ::{value_pred, value_succ};

/// `.sqrt` of a real number as a machine float: the one routine every form
/// of `sqrt` on an `Int`, `Num` or rational answers with (`sqrt_numeric`, the
/// method kernels' `Num` lane).
// Cost: O(1).
#[inline]
pub(crate) fn sqrt_real(x: f64) -> f64 {
    x.sqrt()
}

// Cost: O(1).
fn is_complex(value: &Value) -> bool {
    matches!(value.view(), ValueView::Complex(..))
}

// Cost: O(1) for fixed-width numeric inputs; O(d) for BigRat, d = numerator
// and denominator limb count, due to the conversion to f64.
pub(crate) fn sqrt_numeric(value: &Value) -> Option<Value> {
    use crate::builtins::math_prim;
    match value.view() {
        ValueView::Int(i) => Some(math_prim::sqrt(i as f64)),
        ValueView::BigInt(_) | ValueView::Bool(_) => Some(math_prim::sqrt(value.to_f64())),
        ValueView::Num(f) => Some(math_prim::sqrt(f)),
        ValueView::Rat(n, d) | ValueView::FatRat(n, d) if d != 0 => {
            Some(math_prim::sqrt(crate::value::rat_to_f64(n, d)))
        }
        ValueView::BigRat(n, d) if !d.is_zero() => {
            Some(math_prim::sqrt(crate::value::bigrat_to_f64(n, d)))
        }
        ValueView::Complex(r, i) => {
            let mag = (r * r + i * i).sqrt();
            let re = ((mag + r) / 2.0).sqrt();
            let im = i.signum() * ((mag - r) / 2.0).sqrt();
            Some(Value::complex(re, im))
        }
        ValueView::Mixin(inner, _) if crate::value::types::is_built_in_number(inner) => {
            sqrt_numeric(inner)
        }
        _ => None,
    }
}

// Helpers used by external callers (vm/, runtime/).
#[cfg(feature = "jit")]
pub(crate) use rat::kernel_rat_parts;
pub(crate) use rat::{
    RatOp, big_int_add, big_int_mul, big_int_sub, exact_round_scaled, plain_rat_pair,
    plain_rat_small, real_to_rat,
};
pub(crate) use temporal::{
    beside_operand, datetime_as_instant, datetime_as_num, instance_datetime_parts,
    instance_duration_raw_value, instance_instant_value, is_duration, is_temporal_operand,
    make_duration_real, make_duration_value, posix_to_tai, tai_from_posix, tai_rat,
};
