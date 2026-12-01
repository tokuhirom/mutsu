//! `nqp::push_s(@out, VALUE)` onto a captured `str` array, in one dispatch.
//!
//! A routine nested in the one that declares `my str @out` (JSON::Fast's
//! `jsonify` and `pretty-*` inside `to-json`) reads the array as a free
//! variable, so each append compiles to
//!
//! ```text
//! GetLexFree{@out}         ; push a clone of the array the slot's cell holds
//! LoadConst(Str)           ; or GetLexFree{$scalar}: the string to append
//! NqpOp{push_s, 2}         ; append, leaving the string as the result
//! SinkPop*                 ; usually: drop the result
//! ```
//!
//! The array handle is cloned onto the stack only to be dropped again by the
//! append: two reference-count round trips of a GC node (with the cycle
//! collector's drop bookkeeping) plus three more dispatches, per string
//! appended. JSON::Fast appends three or more strings per value it encodes.
//!
//! When the `GetLexFree` arm sees this run, [`Interpreter::try_push_s_lexfree`]
//! appends through the array the slot's cell holds, borrowed under the cell's
//! own lock (`Value::with_deref`), so no handle is cloned or dropped. It
//! answers only when every op would take the fast path it takes on its own:
//! both free-variable reads are served from their filled slots under the same
//! guards (`GetLexFree`), the value is a `Str` (a constant, or a scalar's
//! content), and the array is a plain `array[str]` list store
//! (`push_s_onto_list_store`, the same condition and the same append). The
//! effects that path has besides the append are applied in the same order:
//! the `NqpOp` arm's source-line sync, the callsite-line clear and dispatch
//! tally, and the sink's own source-line sync. The `use fatal` check has
//! nothing to explode on: neither operand is a `Failure`. Anything else
//! declines before touching any state, and the ops run one at a time.
//!
//! Evaluation order is unchanged: the value operand is a constant or a plain
//! read, so nothing runs between the two reads that could rebind either
//! variable.

use super::*;
use crate::opcode::LexFreeKind;

impl Interpreter {
    /// Run a `GetLexFree{@out}; LoadConst|GetLexFree; NqpOp{push_s}` run
    /// starting at `ip`, with an optional sink after it; the ip after the
    /// run, or `None` (with no state touched) when any op would leave its
    /// fast path.
    // Cost: O(1) amortized (one append).
    #[inline(never)]
    pub(super) fn try_push_s_lexfree(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        name_idx: u32,
        ip: usize,
    ) -> Option<usize> {
        static PUSH_S: std::sync::OnceLock<Option<u16>> = std::sync::OnceLock::new();
        let push_s = (*PUSH_S.get_or_init(|| crate::runtime::nqp_op_ids::nqp_op_id("push_s")))?;
        let &OpCode::NqpOp { id, arity: 2 } = code.ops.get(ip + 2)? else {
            return None;
        };
        if id != push_s || !crate::vm::vm_op_diag::per_op_diagnostics_known_off() {
            return None;
        }
        // The string: a `Str` constant, or a free scalar served from its slot.
        let val = match *code.ops.get(ip + 1)? {
            OpCode::LoadConst(c) => {
                let v = code.constants.get(c as usize)?;
                v.is_str_value().then(|| v.clone())?
            }
            OpCode::GetLexFree {
                slot: vslot,
                name_idx: vname,
                kind: LexFreeKind::Scalar,
            } => {
                let v = self.lex_free_filled_read(code, vslot, vname, LexFreeKind::Scalar)?;
                if !v.is_str_value() {
                    return None;
                }
                v
            }
            _ => return None,
        };
        // The array, read where `GetLexFree` would read it, without a clone.
        if !self.lex_free_slot_served(code, slot, name_idx, LexFreeKind::Array) {
            return None;
        }
        let appended = self.locals.get(slot as usize)?.with_deref(|target| {
            if !Self::lex_free_servable(target, LexFreeKind::Array)
                || !target.as_array_data().is_some_and(|data| {
                    !data.has_native_backing()
                        && data.declared_type.as_deref() == Some("array[str]")
                })
            {
                return None;
            }
            crate::runtime::nqp_backing::with_list_data_mut(target, |data| data.push(val.clone()))
        });
        appended?;
        // What the `NqpOp` arm and `exec_nqp_push_typed_op` do around the append.
        self.sync_source_line(code, ip + 2);
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        match code.ops.get(ip + 3) {
            // `exec_sink_pop_at` on a built-in scalar: sync the line, drop it.
            Some(OpCode::SinkPop(..) | OpCode::SinkPopCall(_) | OpCode::SinkPopKeepProxy(..)) => {
                self.sync_source_line(code, ip + 3);
                Some(ip + 4)
            }
            _ => {
                self.stack.push(val);
                Some(ip + 3)
            }
        }
    }
}
