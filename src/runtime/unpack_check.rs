//! `__mutsu_unpack_check`: does a value fit a pointy block's sub-signature?
//! See `mutsu_syntax::unpack_check`, which builds the call.

use super::*;
use crate::unpack_check::{PAIR_PARTS, TAKES_ALL, UNBOUNDED};

/// Whether a pattern of unconstrained parameters that takes `min` to `max`
/// positionals certainly takes `value`; `false` leaves it to the binder.
// Cost: O(e), e = elements of a list `value`.
fn plainly_fits(value: &Value, min: i64, max: i64) -> bool {
    match value.view() {
        ValueView::Array(data, kind) if max >= TAKES_ALL && !kind.is_lazy() => {
            let _guard =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, value);
            let count = data.items().len() as i64;
            count >= min
                && (max < 0 || count <= max)
                && (max == TAKES_ALL
                    || !data
                        .items()
                        .iter()
                        .any(|v| matches!(v.view(), ValueView::Pair(..))))
        }
        ValueView::Pair(..) | ValueView::ValuePair(..) => max == PAIR_PARTS,
        _ => false,
    }
}

impl Interpreter {
    /// Bind `value` to the sub-signature in a scratch scope and raise what
    /// that raises.
    // Cost: O(e) for a list of e elements and a pattern of plain variables,
    // otherwise the cost of the bind.
    pub(super) fn builtin_unpack_check(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let [value, sig, min, max] = args else {
            return Err(RuntimeError::new(
                "__mutsu_unpack_check expects a value, a signature and two counts",
            ));
        };
        let value = value.unwrap_varref().deref_container();
        let bound = |v: &Value| v.as_int().unwrap_or(UNBOUNDED);
        if plainly_fits(&value, bound(min), bound(max)) {
            return Ok(Value::NIL);
        }
        let defs = crate::value::signature::extract_sig_info(sig)
            .and_then(|info| info.param_defs)
            .ok_or_else(|| RuntimeError::new("__mutsu_unpack_check expects a Signature"))?;
        let saved = self.env.clone();
        let fits = types::bind_sub_signature_from_value(self, &defs, &value);
        self.env = saved;
        fits.map(|()| Value::NIL).map_err(|mut error| {
            // The arity wording names the routine, which a pointy block has not.
            if error.message.contains(" positionals passed;") {
                error.message = error
                    .message
                    .replacen("positionals passed;", "positionals passed to '<anon>';", 1)
                    .into();
            }
            error
        })
    }
}
