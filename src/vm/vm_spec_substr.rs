//! `$s.substr($from, $chars)` in a compiled body: on a plain string and plain
//! integers it is the method table's row for `Str`, whose guards such
//! operands answer by their tags alone.

use super::vm_method_site_lane::{payload_matches, payload_row};
use super::*;
use crate::builtins::method_table::Receiver;
use crate::value::DispatchShape;

impl Interpreter {
    /// The answer to the `substr` call at `code.ops[ip]` on `operands`, the
    /// receiver and its arguments, once the site remembers the built-in row
    /// for them. `None` leaves the call to `spec_scalar_row_args`, which fills
    /// the site's memo.
    // Cost: O(1) amortized, the string's index being cached: the result
    // shares the receiver's buffer.
    pub(super) fn spec_substr(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        operands: &[Value],
    ) -> Option<Value> {
        let (target, args) = operands.split_first()?;
        let (from, chars) = match args {
            [from] => (from, None),
            [from, chars] => (from, Some(chars)),
            _ => return None,
        };
        if !target.is_str_value()
            || !args.iter().all(|a| a.as_int().is_some_and(|i| i >= 0))
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || self.types.wrap_chains_may_reach(target)
            || !super::vm_method_site_static::method_site_static_ok(code, ip)
        {
            return None;
        }
        let (OpCode::CallMethodMut {
            name_idx,
            modifier_idx: None,
            quoted: false,
            named_spec_idx: None,
            ..
        }
        | OpCode::CallMethod {
            name_idx,
            modifier_idx: None,
            quoted: false,
            ..
        }) = code.ops.get(ip)?
        else {
            return None;
        };
        let generation = self.types.registry_write_generation();
        let payload =
            code.method_sites
                .cached(code.constants.len(), *name_idx as usize, generation)?;
        if !payload_matches(payload, Receiver::instance(DispatchShape::Str), args.len()) {
            return None;
        }
        payload_row(payload)?;
        let v = crate::builtins::substr::native_substr_slice(target, from, chars)?.ok()?;
        crate::vm::vm_stats::record_method_dispatch();
        self.dispatch.method_dispatch_pure = true;
        Some(v)
    }
}
