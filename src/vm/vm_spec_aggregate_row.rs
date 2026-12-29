//! A built-in method of a plain Array, List or Hash in a compiled body
//! (ADR-22989): `@!l.join(',')`, `%!h.keys`, `@l.head(2)`.
//!
//! The answer is the one the method-site lane (`vm_method_site_lane`) gives
//! the frame's own call. Only a row the site already remembers as pure is run:
//! it calls no user code and changes nothing, so when it declines, the frame
//! makes the call from the start. The first call of a site is the frame's,
//! which fills the site's memo.

use super::vm_method_site_lane::payload_row;
use super::vm_spec_exec::SpecStack;
use super::*;
use crate::builtins::method_table;

impl Interpreter {
    /// Replace the receiver and `n` arguments on top of `stack` with the
    /// answer to the call at `code.ops[ip]`. `None`, with `stack` as it was,
    /// leaves the call to the frame.
    // Cost: O(1) plus the row's handler.
    pub(super) fn spec_aggregate_row(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        n: usize,
        stack: &mut SpecStack,
    ) -> Option<()> {
        if !super::vm_method_site_static::method_site_static_ok(code, ip) {
            return None;
        }
        let (name_idx, arity, target_name_idx) = match *code.ops.get(ip)? {
            OpCode::CallMethodMut {
                name_idx,
                arity,
                target_name_idx,
                named_spec_idx: None,
                ..
            } => (name_idx, arity, Some(target_name_idx)),
            OpCode::CallMethod {
                name_idx, arity, ..
            } => (name_idx, arity, None),
            _ => return None,
        };
        let target = stack.peek(n)?;
        if arity as usize != n
            || !matches!(target.view(), ValueView::Hash(_) | ValueView::Array(..))
        {
            return None;
        }
        let payload = code.method_sites.cached(
            code.constants.len(),
            name_idx as usize,
            self.types.registry_write_generation(),
        )?;
        let row = method_table::row(payload_row(payload)?);
        if !row.is_pure() || row.flags.contains(method_table::RowFlags::EFFECTS) {
            return None;
        }
        // Other threads restructure the container under its lock.
        let guard = crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
        let base = self.stack.len();
        self.stack.extend(stack.top(n + 1)?.iter().cloned());
        let answer = self.site_lane_answer(code, ip, name_idx, arity, target_name_idx);
        self.stack.truncate(base);
        drop(guard);
        // (An error reports, and a warning settles, on the frame's path.)
        let v = answer?.result.ok()?;
        crate::vm::vm_stats::record_method_dispatch();
        self.dispatch.method_dispatch_pure = true;
        stack.truncate(stack.len.checked_sub(n)?);
        stack.set_top(Self::hllize_value(v))
    }
}
